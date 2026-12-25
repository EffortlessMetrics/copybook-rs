#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Require successful GitHub Actions evidence on the exact release commit (#1180).

Only authenticated Actions API responses are evidence. The protected tag and
release_preflight.py separately authorize and bind the candidate inputs.
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys

from release_assets import TARGETS


# The release policy requires every non-advisory ci.yml job, including every
# matrix leg. CI Quick's testExpected alone also accepts a skipped test.
SYSTEMS = ("ubuntu-latest", "macos-latest", "windows-latest")
CI_JOBS = {
    "Rustfmt", "Clippy", "Security Checks", "Determinism Smoke", "Governance + BDD Smoke",
    "RDW iterator tests", "Code Coverage", "Documentation", "Strict Comments Mode",
    "Exit code mapping (ubuntu-latest)", "Exit code mapping (windows-latest)",
    *(f"Build Examples ({os}, stable)" for os in SYSTEMS),
    *(f"Test Suite ({os}, {rust}{feature})"
      for os in SYSTEMS for rust in ("1.98.0", "stable", "beta") for feature in ("", ", audit")),
}
REQUIRED = {
    ".github/workflows/ci-quick.yml": {"changes", "test", "testExpected"},
    ".github/workflows/ci.yml": CI_JOBS,
    ".github/workflows/changelog.yml": {"Classify changelog requirement", "Validate Changie"},
    ".github/workflows/publish-plan-check.yml": {"Publish Plan Check"},
    ".github/workflows/publish-dry-run.yml": {
        "Archive matrix", "Publish Dry Run", *(f"Native archive ({target})" for target in TARGETS),
    },
}


class Rejected(Exception):
    """Required evidence is missing, inconsistent, or unsuccessful."""


def positive_id(value: object) -> int:
    if type(value) is not int or value <= 0:
        raise Rejected("invalid Actions identifier or attempt")
    return value


def rows(repo: str, endpoint: str, key: str) -> list[dict]:
    """Reject incomplete pagination, including a truncated search result."""
    path = f"repos/{repo}/actions/{endpoint}"
    path += "&per_page=100" if "?" in path else "?per_page=100"
    result = subprocess.run(
        ["gh", "api", "--hostname", "github.com", "--paginate", "--slurp", path],
        capture_output=True, timeout=60, check=False,
    )
    if result.returncode:
        # Avoid echoing arbitrary API responses or authentication diagnostics.
        raise Rejected(f"GitHub Actions {key} unavailable (gh exit {result.returncode})")
    pages = json.loads(result.stdout)
    if not isinstance(pages, list) or not pages:
        raise Rejected(f"invalid {key} response")
    items = []
    for page in pages:
        if not isinstance(page, dict) or not isinstance(page.get(key), list):
            raise Rejected(f"invalid {key} page")
        items.extend(page[key])
    if any(type(page.get("total_count")) is not int or page["total_count"] != len(items)
           for page in pages):
        raise Rejected(f"incomplete {key} response")
    if not all(isinstance(item, dict) for item in items):
        raise Rejected(f"invalid {key} entry")
    if len({positive_id(item["id"]) for item in items}) != len(items):
        raise Rejected(f"duplicate {key} identity")
    return items


def workflow_ids(repo: str) -> dict[str, int]:
    """Resolve GitHub's workflow IDs from the expected files, never check titles."""
    sources = {}
    for workflow in rows(repo, "workflows", "workflows"):
        path = workflow["path"]
        if path in REQUIRED:
            if path in sources or workflow["state"] != "active":
                raise Rejected(f"{path}: ambiguous or inactive workflow")
            sources[path] = workflow["id"]
    if missing := REQUIRED.keys() - sources.keys():
        raise Rejected(f"missing workflow source: {', '.join(sorted(missing))}")
    return sources


def latest(repo: str, sha: str, sources: dict[str, int]) -> dict[str, tuple[int, int]]:
    runs = rows(repo, f"runs?branch=main&head_sha={sha}", "workflow_runs")
    selected = {}
    for path, workflow_id in sources.items():
        candidates = []
        for run in runs:
            if run["event"] not in {"push", "workflow_dispatch"}:
                continue
            if run["workflow_id"] != workflow_id and run["path"] != path:
                continue
            if (positive_id(run["workflow_id"]) != workflow_id or run["path"] != path
                    or run["head_sha"] != sha or run["head_branch"] != "main"
                    or run["repository"]["full_name"].casefold() != repo.casefold()
                    or run["head_repository"]["full_name"].casefold() != repo.casefold()):
                raise Rejected(f"{path}: wrong source, repository, branch, or commit")
            candidates.append(run)
        if not candidates:
            raise Rejected(f"{path}: missing push or dispatch on main at {sha}")
        run = max(candidates, key=lambda item: positive_id(item["run_number"]))
        if sum(item["run_number"] == run["run_number"] for item in candidates) != 1:
            raise Rejected(f"{path}: ambiguous latest run")
        if run["status"] != "completed" or run["conclusion"] != "success":
            raise Rejected(f"{path}: latest run {run['id']} has not succeeded")
        selected[path] = run["id"], positive_id(run["run_attempt"])
    return selected


def verify(repo: str, sha: str) -> dict:
    if not re.fullmatch(r"[A-Za-z0-9-]+/[A-Za-z0-9_.-]+", repo) or repo.split("/")[1] in {".", ".."}:
        raise Rejected("expected an owner/repository slug")
    if not re.fullmatch(r"[0-9a-f]{40}", sha):
        raise Rejected("expected a full commit SHA")
    sources = workflow_ids(repo)
    selected = latest(repo, sha, sources)
    evidence = {}
    for path, (run_id, attempt) in selected.items():
        # Never fill a missing job with an earlier attempt's success.
        jobs = rows(repo, f"runs/{run_id}/attempts/{attempt}/jobs", "jobs")
        seen = set()
        for job in jobs:
            name = job["name"]
            if name not in REQUIRED[path]:
                continue
            if (name in seen or positive_id(job["run_id"]) != run_id or job["head_sha"] != sha
                    or positive_id(job.get("run_attempt", attempt)) != attempt
                    or job["status"] != "completed" or job["conclusion"] != "success"):
                raise Rejected(f"{path}: {name} failed, duplicated, or bound to the wrong run")
            seen.add(name)
        if missing := REQUIRED[path] - seen:
            raise Rejected(f"{path}: missing jobs in attempt {attempt}: {', '.join(sorted(missing))}")
        evidence[path] = {"workflow_id": sources[path], "run_id": run_id, "attempt": attempt}
    if latest(repo, sha, sources) != selected:
        raise Rejected("a new run or attempt started during verification")
    return {"repository": repo, "sha": sha, "workflows": evidence}


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", required=True)
    parser.add_argument("--sha", required=True)
    args = parser.parse_args(argv)
    try:
        print(json.dumps(verify(args.repo, args.sha), sort_keys=True))
    except Rejected as error:
        print(f"release readiness rejected: {error}", file=sys.stderr)
        return 1
    except (OSError, subprocess.SubprocessError, ValueError, KeyError, TypeError, AttributeError):
        print("release readiness rejected: malformed or unavailable GitHub evidence", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
