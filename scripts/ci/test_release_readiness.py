#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Offline tests for the hosted gate before publication (#1180)."""

from __future__ import annotations

import contextlib
import io
import json
from pathlib import Path
import subprocess
import unittest
from unittest.mock import Mock, patch

from release_assets import TARGETS
from release_readiness import main


REPO = "EffortlessMetrics/copybook-rs"
SHA = "a" * 40
BASE = f"repos/{REPO}/actions/"
RUNS = f"runs?branch=main&head_sha={SHA}&per_page=100"
ROOT = Path(__file__).resolve().parents[2]


def fixture_jobs() -> dict[str, list[str]]:
    # The matrix labels mirror main CI run 49625664865. The default feature
    # produces no trailing comma. The advisory check is intentionally absent.
    ci = [
        "Rustfmt", "Clippy", "Documentation", "Code Coverage", "Strict Comments Mode",
        "Security Checks", "Governance + BDD Smoke", "RDW iterator tests", "Determinism Smoke",
        "Exit code mapping (windows-latest)", "Exit code mapping (ubuntu-latest)",
    ]
    for system in ("ubuntu-latest", "windows-latest", "macos-latest"):
        ci.append(f"Build Examples ({system}, stable)")
        for toolchain in ("stable", "beta", "1.98.0"):
            ci.extend([f"Test Suite ({system}, {toolchain})", f"Test Suite ({system}, {toolchain}, audit)"])
    return {
        "ci-quick": ["changes", "test", "testExpected"],
        "ci": ci,
        "changelog": ["Classify changelog requirement", "Validate Changie"],
        "publish-plan-check": ["Publish Plan Check"],
        "publish-dry-run": [
            "Publish Dry Run", "Archive matrix", *(f"Native archive ({triple})" for triple in TARGETS),
        ],
    }


def response(key: str, items: list[dict]) -> list[dict]:
    # Exercise pagination even for small responses.
    return [{"total_count": len(items), key: page} for page in (items[:2], items[2:]) if page]


class ReadinessTests(unittest.TestCase):
    def setUp(self):
        self.payloads = {}
        self.workflows, self.runs, self.jobs = {}, {}, {}
        for index, (source, names) in enumerate(fixture_jobs().items(), start=1):
            path = f".github/workflows/{source}.yml"
            self.workflows[source] = {"id": index, "path": path, "state": "active"}
            run = {
                "id": 100 + index, "workflow_id": index, "path": path,
                "event": "workflow_dispatch" if source.startswith("publish") else "push",
                "head_branch": "main", "head_sha": SHA, "run_number": 14, "run_attempt": 2,
                "repository": {"full_name": REPO}, "head_repository": {"full_name": REPO},
                "status": "completed", "conclusion": "success",
            }
            self.runs[source] = run
            jobs = [
                {"id": job_id, "name": name, "run_id": run["id"], "head_sha": SHA,
                 "run_attempt": 2, "status": "completed", "conclusion": "success"}
                for job_id, name in enumerate(names, start=1)
            ]
            self.jobs[source] = jobs
            self.payloads[f"runs/{run['id']}/attempts/2/jobs?per_page=100"] = response("jobs", jobs)
        self.payloads["workflows?per_page=100"] = response("workflows", list(self.workflows.values()))
        self.payloads[RUNS] = response("workflow_runs", list(self.runs.values()))

    def api(self, command, **kwargs):
        self.assertEqual(command[:-1], ["gh", "api", "--hostname", "github.com", "--paginate", "--slurp"])
        self.assertTrue(command[-1].startswith(BASE))
        data = self.payloads[command[-1].removeprefix(BASE)]
        return subprocess.CompletedProcess(command, 0, json.dumps(data).encode())

    def exercise(self, *, ready=False, api=None, repo=REPO, sha=SHA):
        # Simulate the workflow dependency. test_release_path.py verifies that
        # the actual publish job needs readiness and exercises its shell steps.
        publish = Mock()
        out, err = io.StringIO(), io.StringIO()
        with patch("release_readiness.subprocess.run", side_effect=api or self.api), \
                contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            status = main(["--repo", repo, "--sha", sha])
            if status == 0:
                publish()
        if ready:
            self.assertEqual(status, 0, err.getvalue())
            publish.assert_called_once_with()
            record = json.loads(out.getvalue())
            self.assertEqual(record["sha"], SHA)
            self.assertEqual(len(record["workflows"]), len(self.workflows))
            for source, run in self.runs.items():
                self.assertEqual(record["workflows"][run["path"]], {
                    "workflow_id": self.workflows[source]["id"],
                    "run_id": run["id"], "attempt": 2,
                })
        else:
            publish.assert_not_called()
            self.assertEqual(status, 1)
            self.assertEqual(out.getvalue(), "")
            self.assertNotIn("private diagnostic", err.getvalue())

    def test_exact_push_and_manual_runs_and_resume(self):
        self.exercise(ready=True)
        self.exercise(ready=True)

    def test_older_failure_does_not_override_newer_success(self):
        older = dict(self.runs["ci"], id=999, run_number=13, conclusion="failure")
        self.payloads[RUNS] = response("workflow_runs", [*self.runs.values(), older])
        self.exercise(ready=True)

    def test_scheduled_run_does_not_supersede_a_main_push(self):
        scheduled = dict(self.runs["ci"], id=999, run_number=15, event="schedule", conclusion="failure")
        self.payloads[RUNS] = response("workflow_runs", [scheduled, *self.runs.values()])
        self.exercise(ready=True)

    def test_green_older_run_does_not_replace_latest(self):
        for status, conclusion in [("completed", "failure"), ("completed", "cancelled"), ("queued", None)]:
            newer = dict(self.runs["ci"], id=99, run_number=15, status=status, conclusion=conclusion)
            self.payloads[RUNS] = response("workflow_runs", [newer, *self.runs.values()])
            self.exercise()

    def test_wrong_source_or_sha(self):
        for changes in [
            {"workflow_id": 999}, {"path": ".github/workflows/impostor.yml"}, {"head_sha": "f" * 40},
            {"head_branch": "feature"}, {"event": "pull_request"}, {"event": "schedule"},
            {"repository": {"full_name": "another/project"}},
            {"head_repository": {"full_name": "someone/fork"}}, {"run_attempt": 0},
        ]:
            with self.subTest(changes=changes), patch.dict(self.runs["ci"], changes):
                self.exercise()

    def test_inactive_workflow_or_missing_run(self):
        with patch.dict(self.workflows["ci"], state="disabled_manually"):
            self.exercise()
        self.payloads[RUNS] = response("workflow_runs", list(self.runs.values())[:-1])
        self.exercise()

    def test_every_required_job_is_checked_even_in_a_green_run(self):
        for jobs in self.jobs.values():
            for job in jobs:
                with self.subTest(job=job["name"]), patch.dict(job, conclusion="skipped"):
                    self.exercise()

    def test_missing_or_duplicated_matrix_leg(self):
        jobs = self.jobs["ci"]
        self.payloads["runs/102/attempts/2/jobs?per_page=100"] = response("jobs", jobs[:-1])
        self.exercise()
        self.payloads["runs/102/attempts/2/jobs?per_page=100"] = response(
            "jobs", [*jobs, dict(jobs[0], id=999)]
        )
        self.exercise()

    def test_wrong_attempt_job_or_failed_job(self):
        for changes in [
            {"run_attempt": 1}, {"run_id": 999}, {"head_sha": "f" * 40}, {"status": "in_progress"},
            {"conclusion": "cancelled"}, {"conclusion": "failure"}, {"conclusion": None},
        ]:
            with self.subTest(changes=changes), patch.dict(self.jobs["ci-quick"][1], changes):
                self.exercise()

    def test_api_unavailable_or_invalid(self):
        self.exercise(api=OSError("private diagnostic"))
        self.exercise(api=subprocess.TimeoutExpired("gh", 60))
        for code, data in [(1, b"private diagnostic"), (0, b"not json"), (0, b"[]")]:
            self.exercise(api=lambda *a, **kw: subprocess.CompletedProcess(a, code, data))
        self.payloads[RUNS].pop()
        self.exercise()

    def test_changed_attempt_during_observation(self):
        def rerun(command, **kwargs):
            result = self.api(command, **kwargs)
            if command[-1] == BASE + RUNS:
                self.runs["ci"]["run_attempt"] += 1
            return result

        self.exercise(api=rerun)

    def test_reject_bad_inputs_before_api(self):
        self.exercise(repo="org/../other")
        self.exercise(sha=SHA[:7])

    def test_dry_run_cannot_check_out_an_unrelated_tag(self):
        workflow = (ROOT / ".github/workflows/publish-dry-run.yml").read_text(encoding="utf-8")
        self.assertNotIn("inputs.tag", workflow)
        self.assertIn("name: Native archive (${{ matrix.triple }})", workflow)


if __name__ == "__main__":
    unittest.main()
