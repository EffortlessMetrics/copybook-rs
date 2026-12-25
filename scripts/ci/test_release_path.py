#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Executable tests for the tag-driven release path (#1100, #1180).

The `run:` scripts are taken from publish.yml and executed under bash against
a throwaway repository. cargo, rustc, gh and curl are stubs that log their
calls, so no test can reach a registry or GitHub. Most rejections assert that
`cargo publish` was never called, not merely that a step turned red.
"""

from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tarfile
import zipfile
import tempfile
import textwrap
import tomllib
import unittest
from pathlib import Path

from bash_support import BASH, bash_path
from docs_availability import check_plan
from release_assets import TARGETS, names as archive_names

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts" / "ci"
WORKFLOW = (ROOT / ".github" / "workflows" / "publish.yml").read_text(encoding="utf-8")
JOBS = dict(re.findall(r"(?ms)^  ([a-z-]+):\n(.*?)(?=^  [a-z-]+:\n|\Z)", WORKFLOW.split("\njobs:\n")[1]))
TRIPLES = [
    "x86_64-unknown-linux-gnu",
    "aarch64-apple-darwin",
    "x86_64-apple-darwin",
    "x86_64-pc-windows-msvc",
]
IDENTITY = "Validate release tag identity"
VERIFY = "Verify the approved candidate"
PUBLISH = "Publish all crates in dependency order"
RUSTC = "rustc 1.98.1 (48a229cea 2026-09-01)"


def steps(job: str) -> list[str]:
    return re.split(r"(?m)^    - (?=\S)", JOBS[job].split("    steps:\n", 1)[1])[1:]


def step(job: str, name: str) -> str:
    found = [block for block in steps(job) if block.startswith(f"name: {name}\n")]
    if len(found) != 1:
        raise AssertionError(f"{job} must have exactly one step {name!r}")
    return found[0]


def script(job: str, name: str, **expressions: str) -> str:
    """The step's bash script with its ${{ }} expressions filled in."""
    body = textwrap.dedent(step(job, name).split("      run: |\n", 1)[1])
    for expression, value in expressions.items():
        body = body.replace("${{ " + expression.replace("__", ".") + " }}", value)
    if "${{" in body:
        raise AssertionError(f"unfilled expression in {name!r}")
    return body


def write_stub(directory: Path, name: str, body: str) -> None:
    path = directory / name
    path.write_text(f"#!/usr/bin/env bash\n{body}\n", encoding="utf-8", newline="\n")
    path.chmod(0o755)


@unittest.skipUnless(BASH, "bash is required")
class ReleaseCase(unittest.TestCase):
    def setUp(self) -> None:
        temp = tempfile.TemporaryDirectory(ignore_cleanup_errors=True)
        self.addCleanup(temp.cleanup)
        self.tmp = Path(temp.name)
        self.stubs = self.tmp / "stubs"
        self.stubs.mkdir()
        self.calls = self.tmp / "calls.log"
        self.calls.touch()
        # Windows Python writes CRLF to pipes; the runner's does not.
        python = Path(sys.executable).as_posix()
        for name in ("python", "python3"):
            write_stub(self.stubs, name, f'set -o pipefail\n"{python}" "$@" | tr -d "\\r"')

    def run_script(self, body: str, cwd: Path, **env: str) -> subprocess.CompletedProcess[str]:
        """Run like Actions does for `shell: bash`, or the Linux default."""
        environment = dict(os.environ)
        environment.pop("RUSTUP_TOOLCHAIN", None)
        environment.update(
            PATH=bash_path(self.stubs),
            CALLS=self.calls.as_posix(),
            RELEASE_TAG="v0.9.0",
            GITHUB_WORKSPACE=cwd.as_posix(),
            GITHUB_REPOSITORY="example/repo",
            **env,
        )
        file = self.tmp / "step.sh"
        file.write_text(body, encoding="utf-8", newline="\n")
        return subprocess.run(
            [BASH, "-eo", "pipefail", file.as_posix()],
            cwd=cwd,
            env=environment,
            capture_output=True,
            text=True,
            encoding="utf-8",
            errors="replace",
            check=False,
        )

    def called(self, prefix: str) -> list[str]:
        return [line for line in self.calls.read_text().splitlines() if line.startswith(prefix)]


class PublishGateTests(ReleaseCase):
    """Tag identity, final verification and publication, run in workflow order."""

    def setUp(self) -> None:
        super().setUp()
        self.origin = self.tmp / "origin.git"
        self.repo = self.tmp / "repo"
        self.index = self.tmp / "index"
        self.index.mkdir()
        # Not in the repository, so it survives commits and never looks dirty.
        self.plan = self.tmp / "publish-plan.json"
        self.write_plan("demo-core", "demo-cli")
        self.rustc = RUSTC
        self.git("init", "-q", "--bare", "-b", "main", self.origin.as_posix(), cwd=self.tmp)
        self.git("init", "-q", "-b", "main", self.repo.as_posix(), cwd=self.tmp)
        self.git("remote", "add", "origin", self.origin.as_posix())
        (self.repo / "scripts" / "ci").mkdir(parents=True)
        for name in ("release_preflight.py", "crates_index_ready.sh"):
            shutil.copy(SCRIPTS / name, self.repo / "scripts" / "ci" / name)
        self.write("Cargo.toml", '[workspace]\n[workspace.package]\nversion = "0.9.0"\n')
        self.write("Cargo.lock", "version = 4\n")
        self.write(".gitignore", "target/\n__pycache__/\n")
        self.commit("candidate")

        write_stub(self.stubs, "rustc", 'echo "${FAKE_RUSTC}"')
        write_stub(self.stubs, "sleep", 'echo "sleep $*" >> "${CALLS}"')
        write_stub(
            self.stubs,
            "curl",
            # The URL ends in the package name.
            'cat "${INDEX}/${!###*/}" 2>/dev/null || exit 22',
        )
        write_stub(
            self.stubs,
            "cargo",
            textwrap.dedent(
                """\
                echo "cargo $*" >> "${CALLS}"
                package="${!#}"
                case "$1" in
                  publish)
                    if [ -f "${INDEX}/${package}" ]; then
                      echo "error: crate ${package}@0.9.0 already exists on crates.io index" >&2
                      exit 101
                    fi
                    printf '{"name":"%s","vers":"0.9.0","yanked":false,"cksum":"%064d"}\\n' "${package}" 0 \\
                      > "${INDEX}/${package}"
                    ;;
                  package)
                    mkdir -p target/package
                    printf 'source of %s' "${package}" > "target/package/${package}-0.9.0.crate"
                    ;;
                  *) exit 99 ;;
                esac"""
            ),
        )

    def git(self, *args: str, cwd: Path | None = None) -> str:
        identity = ["-c", "user.name=ci-test", "-c", "user.email=ci-test@example.com"]
        settings = ["-c", "tag.gpgSign=false", "-c", "commit.gpgSign=false", "-c", "core.autocrlf=false"]
        return subprocess.run(
            ["git", *identity, *settings, *args],
            cwd=cwd or self.repo,
            capture_output=True,
            text=True,
            check=True,
        ).stdout.strip()

    def write(self, name: str, text: str) -> None:
        (self.repo / name).write_text(text, encoding="utf-8", newline="\n")

    def write_plan(self, *packages: str, version: str = "0.9.0") -> None:
        entries = [{"package": package, "version": version} for package in packages]
        self.plan.write_text(json.dumps(entries), encoding="utf-8", newline="\n")

    def commit(self, message: str, push: bool = True) -> None:
        self.git("add", "-A")
        self.git("commit", "-q", "--allow-empty", "-m", message)
        if push:
            self.git("push", "-q", "origin", "HEAD:main")

    def approval(self) -> str:
        """The tag message, built here rather than with the tool under test."""
        lock = (self.repo / "Cargo.lock").read_bytes()
        return "\n".join(
            [
                "copybook-rs v0.9.0",
                "",
                f"Approved-Commit: {self.git('rev-parse', 'HEAD')}",
                "Approved-Version: 0.9.0",
                f"Approved-Plan-SHA256: {hashlib.sha256(self.plan.read_bytes()).hexdigest()}",
                f"Approved-Lock-SHA256: {hashlib.sha256(lock).hexdigest()}",
                "Approved-Rustc: 1.98.1",
                "",
            ]
        )

    def tag(self, message: str, name: str = "v0.9.0") -> None:
        self.git("tag", "-a", name, "-m", message)
        self.git("push", "-q", "origin", f"refs/tags/{name}")

    def run_release(self, between: str = "") -> subprocess.CompletedProcess[str]:
        """Run the gate steps and publication, stopping at the first failure.

        `between` stands for the build and test steps that run in the middle.
        """
        output = self.tmp / "github-output"
        output.write_text("")
        plan = self.plan.as_posix()
        env = {
            "FAKE_RUSTC": self.rustc,
            "INDEX": self.index.as_posix(),
            "GITHUB_OUTPUT": output.as_posix(),
            "PLAN_JSON": plan,
        }
        bodies = [
            script("publish", IDENTITY),
            between,
            script("publish", VERIFY),
            script(
                "publish",
                PUBLISH,
                **{
                    "steps__publish-plan__outputs__plan_json": plan,
                    "steps__publish-plan__outputs__plan_count": str(len(json.loads(self.plan.read_text()))),
                },
            ),
        ]
        for body in bodies:
            result = self.run_script(body, self.repo, **env)
            if result.returncode != 0:
                break
        self.output = output.read_text()
        return result

    def assert_rejected(self, reason: str, between: str = "") -> None:
        result = self.run_release(between)
        self.assertNotEqual(result.returncode, 0, result.stdout)
        self.assertIn(reason, result.stderr)
        self.assertEqual(self.called("cargo"), [], "nothing may reach the registry")

    def test_approved_candidate_publishes_in_order(self) -> None:
        self.tag(self.approval())
        result = self.run_release()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.called("cargo publish"),
            ["cargo publish --locked -p demo-core", "cargo publish --locked -p demo-cli"],
        )
        self.assertEqual(
            self.output, f"commit={self.git('rev-parse', 'HEAD')}\nrustc=1.98.1\n"
        )

    def test_record_writes_the_message_that_verify_accepts(self) -> None:
        result = subprocess.run(
            [sys.executable, str(SCRIPTS / "release_preflight.py"),
             "record", "--plan", str(self.plan), "--rustc", RUSTC],
            cwd=self.repo, capture_output=True, text=True, check=False,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, self.approval())

    def test_main_may_move_on_after_approval(self) -> None:
        self.tag(self.approval())
        candidate = self.git("rev-parse", "HEAD")
        self.commit("later work")
        self.git("checkout", "-q", candidate)
        result = self.run_release()
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_tag_without_approval(self) -> None:
        self.tag("copybook-rs v0.9.0")
        self.assert_rejected("must state Approved-Commit exactly once")

    def test_lightweight_tag(self) -> None:
        self.git("tag", "v0.9.0")
        self.git("push", "-q", "origin", "refs/tags/v0.9.0")
        self.assert_rejected("not an annotated tag")

    def test_ambiguous_or_malformed_approval(self) -> None:
        for change, reason in (
            (self.approval() + f"Approved-Commit: {'0' * 40}\n", "exactly once, found 2"),
            (self.approval().replace("Approved-Rustc: 1.98.1", "Approved-Rustc: stable"), "malformed"),
        ):
            with self.subTest(reason):
                self.git("tag", "-f", "-a", "v0.9.0", "-m", change)
                self.git("push", "-qf", "origin", "refs/tags/v0.9.0")
                self.assert_rejected(reason)

    def test_tag_on_another_commit(self) -> None:
        approved = self.approval()
        self.commit("not reviewed")
        self.tag(approved)
        self.assert_rejected("Approved-Commit is")

    def test_tag_moved_off_the_approved_checkout(self) -> None:
        """The approval matches the checkout, but the tag names another commit."""
        approved = self.approval()
        candidate = self.git("rev-parse", "HEAD")
        self.commit("not reviewed")
        self.tag(approved)
        self.git("checkout", "-q", candidate)
        self.assert_rejected("does not point at the checked-out commit")

    def test_commit_not_on_main(self) -> None:
        self.commit("side branch", push=False)
        self.tag(self.approval())
        self.assert_rejected("is not on origin/main")

    def test_version_mismatch(self) -> None:
        self.write("Cargo.toml", '[workspace]\n[workspace.package]\nversion = "0.9.1"\n')
        self.commit("bump")
        self.tag(self.approval())
        self.assert_rejected("does not match workspace version 0.9.1")

    def test_changed_plan(self) -> None:
        self.tag(self.approval())
        self.write_plan("demo-core", "demo-cli", "demo-extra")
        self.assert_rejected("Approved-Plan-SHA256 is")

    def test_plan_with_another_version(self) -> None:
        self.write_plan("demo-core", version="0.8.1")
        self.tag(self.approval())
        self.assert_rejected("demo-core@0.8.1")

    def test_wrong_lock_digest(self) -> None:
        lock = hashlib.sha256(b"version = 4\n").hexdigest()
        self.tag(self.approval().replace(lock, "0" * 64))
        self.assert_rejected("Approved-Lock-SHA256 is")

    def test_build_that_updates_the_lockfile(self) -> None:
        self.tag(self.approval())
        self.assert_rejected("tracked files differ", between="echo '# new' >> Cargo.lock")

    def test_another_compiler(self) -> None:
        self.tag(self.approval())
        self.rustc = "rustc 1.99.0 (000000000 2026-10-15)"
        self.assert_rejected("compiler differs from the 1.98.1 Publish Dry Run toolchain")

    def published(self, package: str, source: str) -> None:
        checksum = hashlib.sha256(source.encode()).hexdigest()
        line = json.dumps({"name": package, "vers": "0.9.0", "yanked": False, "cksum": checksum}, separators=(",", ":"))
        (self.index / package).write_text(line + "\n", newline="\n")

    def test_resume_skips_a_crate_from_the_same_source(self) -> None:
        self.tag(self.approval())
        self.published("demo-core", "source of demo-core")
        result = self.run_release()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("demo-core@0.9.0 already published from this source", result.stdout)
        self.assertIn("cargo publish --locked -p demo-cli", self.called("cargo"))

    def test_resume_stops_on_a_crate_from_other_source(self) -> None:
        self.tag(self.approval())
        self.published("demo-core", "something else")
        result = self.run_release()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("was not built from this source", result.stderr)
        self.assertNotIn("cargo publish --locked -p demo-cli", self.called("cargo"))


class SmokeIdentityTests(ReleaseCase):
    def setUp(self) -> None:
        super().setUp()
        self.receipt = self.tmp / "receipt.json"
        write_stub(self.stubs, "rustc", "echo rustc")
        # Stop at --help so no facade build or live installation is needed.
        write_stub(self.stubs, "copybook", 'test "$1" = --version || exit 44\necho "copybook $FAKE_VERSION"')
        write_stub(self.stubs, "cargo", 'test "$1" = install || exit 99\nmkdir -p "$5/bin"\ncp "$FAKE_BIN" "$5/bin/copybook"')

    def smoke(self, version: str, operator: bool) -> subprocess.CompletedProcess[str]:
        binary = (self.stubs / "copybook").as_posix()
        return self.run_script(
            f'bash "{(SCRIPTS / "release_smoke.sh").as_posix()}" v0.9.0',
            self.tmp, RELEASE_SMOKE_DEPS="local", RELEASE_SMOKE_ADVISORY="0",
            RECEIPT_OUT=self.receipt.as_posix(), FAKE_BIN=binary, FAKE_VERSION=version,
            COPYBOOK_CLI_BIN=binary if operator else "",
        )

    def test_rejects_stale_operator_binary(self) -> None:
        result = self.smoke("0.9.01", True)
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("expected copybook 0.9.0, got copybook 0.9.01", result.stderr)

    def test_local_dependencies_are_workspace_assisted_with_installed_cli(self) -> None:
        result = self.smoke("0.9.0", False)
        self.assertEqual(result.returncode, 44, result.stderr)
        receipt = json.loads(self.receipt.read_bytes())
        self.assertEqual(receipt["execution_kind"], "workspace-assisted (local dependencies)")
        self.assertEqual(receipt["mode"], "local")
        self.assertFalse(receipt["completed"])


class CompletionTests(ReleaseCase):
    """Release notes, archives and the final success message."""

    def gh_stub(self, assets: list[str]) -> None:
        listing = self.tmp / "assets"
        listing.write_text("".join(f"{asset}\n" for asset in assets), newline="\n")
        write_stub(
            self.stubs,
            "gh",
            'echo "gh $*" >> "${CALLS}"\n'
            f'if [[ " $* " == *" --json assets "* ]]; then cat "{listing.as_posix()}"; fi\n'
            'if [[ " $* " == *" --json isDraft "* ]]; then echo true; fi',
        )

    def test_finalizer_precedes_notification(self) -> None:
        self.assertIn("release_assets.py finish", step("notify-success", "Require every binary asset on the release"))
        self.assertIn("attached-binaries", JOBS["notify-success"])
        self.assertNotIn("--clobber", WORKFLOW)
        self.assertIn("--draft --verify-tag", step("github-release", "Create GitHub Release"))

    def test_release_notes_name_every_archive(self) -> None:
        self.gh_stub([])
        evidence = self.tmp / "evidence"
        evidence.mkdir()
        (self.tmp / "publish-plan.json").write_text('[{"package": "copybook-cli"}]')
        (evidence / "acceptance-receipt-v0.9.0.json").write_text('{"status": "completed"}')
        (evidence / "docs-availability-v0.9.0.json").write_text('{"overall": "ready"}')
        body = script(
            "github-release",
            "Create GitHub Release",
            github__repository="example/repo",
            runner__temp=self.tmp.as_posix(),
        )
        result = self.run_script(body, self.tmp)
        self.assertEqual(result.returncode, 0, result.stderr)
        notes = (self.tmp / "release-notes.md").read_text(encoding="utf-8")
        self.assertIn("`copybook-0.9.0-<triple>.tar.gz`", notes)
        self.assertNotIn("{", notes)
        for triple in TRIPLES:
            self.assertIn(f"`{triple}`", notes)

    def test_archive_carries_binary_and_license_texts(self) -> None:
        for triple in TRIPLES:
            filename, binary = archive_names("0.9.0", triple)
            with self.subTest(triple):
                (self.tmp / binary).write_bytes(b"binary")
                command = " ".join(
                    ["bash", f'"{(SCRIPTS / "package_binaries.sh").as_posix()}"', "v0.9.0", triple, "."]
                )
                result = self.run_script(command, self.tmp)
                self.assertEqual(result.returncode, 0, result.stderr)
                path = self.tmp / filename
                if filename.endswith(".zip"):
                    with zipfile.ZipFile(path) as archive:
                        names = archive.namelist()
                        self.assertEqual(archive.read("LICENSE"), (ROOT / "LICENSE").read_bytes())
                else:
                    with tarfile.open(path) as archive:
                        names = archive.getnames()
                        self.assertEqual(archive.extractfile("LICENSE").read(), (ROOT / "LICENSE").read_bytes())
                self.assertEqual(
                    sorted(names),
                    sorted([binary, "README.md", "LICENSE", "COPYING", "THIRD_PARTY_NOTICES.md"]),
                )


class WorkflowWiringTests(unittest.TestCase):
    """Conditions that only Actions evaluates, so they cannot be executed here."""

    def test_gate_precedes_publication_unconditionally(self) -> None:
        names = [block.split("\n", 1)[0].removeprefix("name: ") for block in steps("publish")]
        self.assertEqual(names.index(VERIFY) + 1, names.index(PUBLISH))
        self.assertLess(names.index(IDENTITY), names.index("Preflight checks"))
        for block in steps("publish"):
            self.assertNotRegex(block, r"(?m)^      (if|continue-on-error):")
        self.assertNotRegex(JOBS["publish"], r"(?m)^    (if|continue-on-error):")

    def test_only_the_publish_step_sees_the_registry_token(self) -> None:
        self.assertEqual(WORKFLOW.count("secrets."), 1)
        self.assertIn("secrets.CARGO_REGISTRY_TOKEN", step("publish", PUBLISH))

    def test_smoke_is_rehearsed_before_publication(self) -> None:
        names = [block.split("\n", 1)[0].removeprefix("name: ") for block in steps("publish")]
        rehearsal = "Rehearse the registry smoke against the release build"
        self.assertLess(names.index(rehearsal), names.index(PUBLISH))
        block = step("publish", rehearsal)
        # Registry mode cannot resolve a version that is not published yet.
        self.assertRegex(block, r"(?m)^        RELEASE_SMOKE_DEPS: local$")
        self.assertIn("COPYBOOK_CLI_BIN: ${{ github.workspace }}/target/release/copybook\n", block)
        self.assertRegex(block, r'(?m)^      run: bash scripts/ci/release_smoke\.sh "\$\{RELEASE_TAG\}"$')

    def test_every_workspace_cargo_command_is_locked(self) -> None:
        commands = re.findall(r"(?m)^.*\bcargo (?:build|test|run|publish|package)\b.*$", WORKFLOW)
        self.assertGreaterEqual(len(commands), 7)
        for command in commands:
            self.assertIn("--locked", command)

    def test_binaries_use_bash_and_the_approved_commit(self) -> None:
        job = JOBS["release-binaries"]
        self.assertIn("    defaults:\n      run:\n        shell: bash\n", job)
        self.assertIsNone(re.search(r"(?m)^      shell:", job))
        self.assertIn("ref: ${{ needs.publish.outputs.commit }}", job)
        self.assertCountEqual(TARGETS, TRIPLES)
        self.assertIn("fromJSON(needs.publish.outputs.matrix)", job)
        self.assertIn("release_assets.py matrix", JOBS["publish"])
        self.assertIn("needs: readiness", JOBS["publish"])
        self.assertIn("ref: ${{ needs.readiness.outputs.commit }}", JOBS["publish"])
        for name in ("smoke-test", "smoke-test-experimental", "registry-docs", "github-release",
                     "release-binaries", "attached-binaries", "notify-success"):
            self.assertIn("ref: ${{ needs.publish.outputs.commit }}", JOBS[name], name)
        for name in ("release-binaries", "attached-binaries"):
            self.assertIn("actions/setup-python@", JOBS[name])
            self.assertIn("python-version: '3.12'", JOBS[name])
        self.assertIn("release_readiness.py", JOBS["readiness"])

    def test_binaries_use_the_approved_compiler_and_leave_the_source_clean(self) -> None:
        # No later step compares the compiler of the binaries with the approval.
        install = step("release-binaries", "Install the approved toolchain")
        self.assertIn("APPROVED_RUSTC: ${{ needs.publish.outputs.rustc }}\n", install)
        self.assertRegex(install, r'(?m)^        rustup toolchain install "\$\{APPROVED_RUSTC\}" ')
        self.assertRegex(
            install, r'(?m)^        echo "RUSTUP_TOOLCHAIN=\$\{APPROVED_RUSTC\}" >> "\$\{GITHUB_ENV\}"$'
        )
        self.assertEqual(JOBS["release-binaries"].count("RUSTUP_TOOLCHAIN"), 1)
        build = step("release-binaries", "Build release CLI binary")
        self.assertNotIn("cargo +", build)
        self.assertRegex(build, r"(?m)^        cargo build .*\n        git diff --exit-code$")

    def test_success_waits_for_the_binaries(self) -> None:
        job = JOBS["notify-success"]
        needs = re.search(r"(?m)^    needs: \[(.*)\]$", job).group(1).split(", ")
        self.assertIn("release-binaries", needs)
        self.assertIn("    if: success()\n", job)


class DocsIngestionTests(unittest.TestCase):
    """docs.rs answers 404 for a new version until it has ingested the release."""

    def check(self, missing_polls: int, packages: tuple[str, ...] = ("demo",)):
        slept: list[float] = []

        def fetch(url: str, _timeout: float):
            if "/crate/" in url and len(slept) < missing_polls:
                return 404, None
            return 200, f"{url}/demo/"

        plan = [{"package": package, "version": "0.9.0"} for package in packages]
        with tempfile.TemporaryDirectory() as tmp:
            result = check_plan(plan, fetch, Path(tmp), 5.0, 100.0, "https://docs.rs", 30.0, slept.append)
        return result, slept

    def test_late_crate_page_is_waited_out(self) -> None:
        result, slept = self.check(3)
        self.assertEqual(result["overall"], "ready")
        self.assertEqual(slept, [30.0, 30.0, 30.0])

    def test_wait_is_bounded_for_the_whole_plan(self) -> None:
        result, slept = self.check(1000, ("one", "two", "three"))
        self.assertEqual(result["overall"], "failed")
        self.assertEqual(slept, [30.0, 30.0, 30.0, 10.0])


class PackagePlanTests(ReleaseCase):
    def test_patch_overrides_are_valid_toml_paths(self) -> None:
        """Windows manifest paths have backslashes, which are TOML escapes."""
        packages = ["demo-core", "demo-cli"]
        workspace = self.tmp / "ws"
        subprocess.run(["git", "init", "-q", str(workspace)], check=True)
        metadata = {
            "target_directory": str(workspace / "target"),
            "packages": [
                {"name": name, "manifest_path": str(workspace / "crates" / name / "Cargo.toml")}
                for name in packages
            ],
        }
        (self.tmp / "metadata.json").write_text(json.dumps(metadata))
        (self.tmp / "plan.json").write_text(
            json.dumps([{"package": name, "version": "0.9.0"} for name in packages])
        )
        # Python on Windows cannot run a bash stub, so replace its subprocess
        # result by running the stub through bash.
        stub = self.stubs / "cargo"
        write_stub(
            self.stubs,
            "cargo",
            textwrap.dedent(
                f"""\
                case "$1" in
                  run) cat "{(self.tmp / 'plan.json').as_posix()}" ;;
                  metadata) cat "{(self.tmp / 'metadata.json').as_posix()}" ;;
                  package) printf '%s\\n' "$@" >> "${{CALLS}}" ;;
                esac"""
            ),
        )
        if os.name == "nt":
            (self.tmp / "sitecustomize.py").write_text(
                "import subprocess\n"
                "original = subprocess.check_output\n"
                "def check_output(command, **kwargs):\n"
                f"    return original([{BASH!r}, {stub.as_posix()!r}, *command[1:]], **kwargs)\n"
                "subprocess.check_output = check_output\n"
            )
        result = self.run_script(
            f'bash "{(SCRIPTS / "package-plan.sh").as_posix()}"', workspace, PYTHONPATH=str(self.tmp)
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        overrides = [tomllib.loads(line)["patch"]["crates-io"] for line in self.called("patch.")]
        self.assertEqual(
            overrides,
            [
                {"demo-cli": {"path": (workspace / "crates" / "demo-cli").as_posix()}},
                {"demo-core": {"path": (workspace / "crates" / "demo-core").as_posix()}},
            ],
        )


if __name__ == "__main__":
    unittest.main()
