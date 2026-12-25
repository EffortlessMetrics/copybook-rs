#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Bind a release tag to the approved candidate (#1180).

The approval travels in the annotated `v*` tag itself: `record` prints the tag
message for the reviewed commit, and `verify` checks the pushed tag against the
checked-out source before anything is published. Only the roles allowed by the
`release-tags` ruleset can create that tag, so the message needs no extra
secret, and it cannot name its commit by accident: tagging any other commit
contradicts `Approved-Commit`.

`verify` without `--plan` checks tag, commit, mainline ancestry, version,
lockfile and clean source, and prints `commit=` and `rustc=` lines for
GITHUB_OUTPUT. With `--plan` and `--rustc` it also checks the generated publish
plan and the effective compiler; that is the last gate before the registry
credential is exposed.

Exit codes: 0 = approved, 1 = rejected or evidence unavailable.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import subprocess
import sys
import tomllib
from pathlib import Path

TAG_RE = re.compile(r"v(\d+\.\d+\.\d+(?:-[0-9A-Za-z.-]+)?)")
RUSTC_RE = re.compile(r"rustc (\d+\.\d+\.\d+) ")
FIELDS = {
    "Approved-Commit": r"[0-9a-f]{40}",
    "Approved-Version": r"\d+\.\d+\.\d+(?:-[0-9A-Za-z.-]+)?",
    "Approved-Plan-SHA256": r"[0-9a-f]{64}",
    "Approved-Lock-SHA256": r"[0-9a-f]{64}",
    "Approved-Rustc": r"\d+\.\d+\.\d+",
}


class Rejected(Exception):
    """The candidate is not approved, or the evidence cannot be read."""


def git(*args: str) -> bytes:
    proc = subprocess.run(["git", *args], capture_output=True, check=False)
    if proc.returncode != 0:
        detail = proc.stderr.decode("utf-8", "replace").strip()
        raise Rejected(f"git {' '.join(args)} failed: {detail}")
    return proc.stdout


def git_line(*args: str) -> str:
    return git(*args).decode("utf-8").strip()


def source_facts(mainline: str) -> dict[str, str]:
    """Identity of the checked-out source, read from the commit itself."""
    # Tracked files only: `cargo publish` rejects untracked package files.
    changed = git_line("status", "--porcelain", "--untracked-files=no")
    if changed:
        raise Rejected(f"tracked files differ from the commit:\n{changed}")
    head = git_line("rev-parse", "HEAD")
    ancestry = subprocess.run(
        ["git", "merge-base", "--is-ancestor", head, mainline],
        capture_output=True,
        check=False,
    )
    if ancestry.returncode != 0:
        raise Rejected(f"commit {head} is not on {mainline}")
    manifest = tomllib.loads(git("show", "HEAD:Cargo.toml").decode("utf-8"))
    return {
        "Approved-Commit": head,
        "Approved-Version": manifest["workspace"]["package"]["version"],
        "Approved-Lock-SHA256": hashlib.sha256(git("show", "HEAD:Cargo.lock")).hexdigest(),
    }


def build_facts(plan_path: str, rustc_version: str, version: str) -> dict[str, str]:
    """Identity of the publish plan and the effective compiler."""
    # A plan redirected on Windows may carry CRLF; its identity must not.
    raw = Path(plan_path).read_bytes().replace(b"\r\n", b"\n")
    plan = json.loads(raw)
    if not isinstance(plan, list) or not plan:
        raise Rejected("publish plan is empty")
    for entry in plan:
        if entry["version"] != version:
            raise Rejected(f"plan has {entry['package']}@{entry['version']}, want {version}")
    release = RUSTC_RE.match(rustc_version)
    if release is None:
        raise Rejected(f"not a stable rustc version: {rustc_version!r}")
    if release.group(1) != "1.98.1":
        raise Rejected("compiler differs from the 1.98.1 Publish Dry Run toolchain")
    return {
        "Approved-Plan-SHA256": hashlib.sha256(raw).hexdigest(),
        "Approved-Rustc": release.group(1),
    }


def approval(tag: str) -> dict[str, str]:
    """Read the approved identities from the annotated tag message."""
    ref = f"refs/tags/{tag}"
    if git_line("cat-file", "-t", ref) != "tag":
        raise Rejected(f"{tag} is not an annotated tag, so it carries no approval")
    message = git("for-each-ref", "--format=%(contents)", ref).decode("utf-8")
    approved = {}
    for field, pattern in FIELDS.items():
        values = re.findall(rf"^{field}:(.*)$", message, re.MULTILINE)
        if len(values) != 1:
            raise Rejected(f"{tag} must state {field} exactly once, found {len(values)}")
        value = values[0].strip()
        if not re.fullmatch(pattern, value):
            raise Rejected(f"{tag} has a malformed {field}: {value!r}")
        approved[field] = value
    return approved


def record(args: argparse.Namespace) -> None:
    facts = source_facts(args.mainline)
    facts |= build_facts(args.plan, args.rustc, facts["Approved-Version"])
    print(f"copybook-rs v{facts['Approved-Version']}\n")
    for field in FIELDS:
        print(f"{field}: {facts[field]}")


def verify(args: argparse.Namespace) -> None:
    tag_version = TAG_RE.fullmatch(args.tag)
    if tag_version is None:
        raise Rejected(f"malformed tag {args.tag!r}, want vMAJOR.MINOR.PATCH[-prerelease]")
    approved = approval(args.tag)
    facts = source_facts(args.mainline)
    if tag_version.group(1) != facts["Approved-Version"]:
        raise Rejected(f"{args.tag} does not match workspace version {facts['Approved-Version']}")
    if git_line("rev-parse", f"refs/tags/{args.tag}^{{commit}}") != facts["Approved-Commit"]:
        raise Rejected(f"{args.tag} does not point at the checked-out commit")
    if args.plan is not None:
        facts |= build_facts(args.plan, args.rustc, facts["Approved-Version"])
    for field, actual in facts.items():
        if approved[field] != actual:
            raise Rejected(f"{field} is {approved[field]}, but this build has {actual}")
        print(f"verified {field}: {actual}", file=sys.stderr)
    if args.plan is None:
        print(f"commit={approved['Approved-Commit']}")
        print(f"rustc={approved['Approved-Rustc']}")


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(description="Bind a release tag to its approved candidate.")
    parser.add_argument("--mainline", default="origin/main", help="ref that must contain the commit")
    commands = parser.add_subparsers(required=True)
    record_parser = commands.add_parser("record", help="print the tag message for HEAD")
    record_parser.add_argument("--plan", required=True, help="publish plan JSON")
    record_parser.add_argument("--rustc", required=True, help="output of `rustc --version`")
    record_parser.set_defaults(run=record)
    verify_parser = commands.add_parser("verify", help="check a tag against HEAD")
    verify_parser.add_argument("--tag", required=True)
    verify_parser.add_argument("--plan", help="publish plan JSON")
    verify_parser.add_argument("--rustc", help="output of `rustc --version`")
    verify_parser.set_defaults(run=verify)
    args = parser.parse_args(argv)
    if (args.plan is None) != (args.rustc is None):
        parser.error("--plan and --rustc go together")
    # LF on every platform: the output becomes a tag message or GITHUB_OUTPUT.
    sys.stdout.reconfigure(newline="\n")
    try:
        args.run(args)
    except (Rejected, OSError, ValueError, KeyError, TypeError) as error:
        print(f"release preflight REJECTED: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
