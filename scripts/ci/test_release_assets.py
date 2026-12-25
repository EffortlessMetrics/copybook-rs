#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Offline packaging, interrupted upload and finalization tests."""
import json
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest
from unittest.mock import patch
from zipfile import ZipFile

import release_assets as assets


class ArchiveTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.d = Path(tmp.name)
        self.version = "0.9.0"
        self.plan = [{"package": "example", "version": self.version}]
        (self.d / "publish-plan.json").write_text(json.dumps(self.plan))
        fixtures = {p.name: assets.digest(p) for p in assets.FIXTURES}
        fixtures["corpus/nontail_odo.cpy"] = assets.digest(assets.ROOT / "fixtures/corpus/nontail_odo.cpy")
        self.accepted = {"schema": "copybook-acceptance-receipt/1", "execution_kind": "registry-only",
                         "completed": True, "release": {"tag": "v0.9.0", "version": self.version}, "status": "completed",
                         "fixtures": fixtures, "mode": "registry",
                         "executable": {"version": "copybook 0.9.0", "sha256": "a" * 64},
                         "publish_plan_sha256": assets.digest(self.d / "publish-plan.json"),
                         "probes": ["ok"], "comparisons": ["ok"]}
        self.docs = {"schema": "copybook-docs-availability/1", "overall": "ready",
                     "crates": [dict(self.plan[0], status="docs-built", crate_page="ok")]}
        for triple in assets.TARGETS:
            _, binary = assets.names(self.version, triple)
            (self.d / binary).write_bytes(b"fixture binary")
            archive = assets.package(self.d, self.version, triple, self.d)
            self.triple = triple
            self.archive = archive
            self.receipt = self.d / f"smoke-{triple}.json"
            self.receipt.write_text(json.dumps({
                "target": triple, "version": self.version, "attached": True,
                "archive_sha256": assets.digest(archive),
                "executable_sha256": assets.digest(self.d / binary),
                "fixtures": {p.name: assets.digest(p) for p in assets.FIXTURES},
            }))
        assets.collect(self.d, self.version)

    def finish(self):
        return assets.complete(self.d, self.version, self.plan, self.accepted, self.docs)

    def test_success_requires_every_archive_and_native_result(self):
        self.assertEqual(len(self.finish()), 4)
        for path in [self.receipt, self.archive, self.d / (self.archive.name + ".sha256"), self.d / "SHA256SUMS"]:
            content = path.read_bytes()
            path.unlink()
            with self.assertRaises(FileNotFoundError):
                self.finish()
            path.write_bytes(content)
        original = json.loads(self.receipt.read_bytes())
        for change in [dict(attached=False), dict(version="0.8.1"), dict(archive_sha256="wrong"), dict(executable_sha256="b" * 64), dict(fixtures={})]:
            self.receipt.write_text(json.dumps(dict(original, **change)))
            with self.assertRaises(ValueError):
                self.finish()

    def test_remote_download_cannot_supply_native_reports(self):
        calls = []
        client = lambda *args: calls.append(args)
        assets.download_evidence(self.d, self.version, client)
        self.assertEqual(len(calls), 1)
        patterns = calls[0][5::2]
        self.assertIn("SHA256SUMS", patterns)
        self.assertEqual(len(patterns), 12)
        self.assertFalse(any("smoke-" in name or "*" in name for name in patterns))
        self.receipt.unlink()
        with self.assertRaisesRegex(ValueError, "missing native report"):
            assets.download_evidence(self.d, self.version, client)
        self.assertEqual(len(calls), 1)

    def test_bad_hash_and_missing_notice(self):
        self.archive.write_bytes(b"corrupt")
        with self.assertRaisesRegex(ValueError, "checksum"):
            self.finish()
        with ZipFile(self.archive, "w") as z:
            z.writestr("copybook.exe", b"x")
        (self.d / (self.archive.name + ".sha256")).write_text(assets.checksum(self.archive))
        with self.assertRaisesRegex(ValueError, "inventory"):
            self.finish()

    def test_incomplete_docs_and_invalid_registry_receipts(self):
        for state in ["incomplete", "failed", "unknown"]:
            self.docs["overall"] = state
            with self.assertRaises(ValueError):
                self.finish()
        self.docs["overall"] = "ready"
        original = self.accepted
        for change in [dict(completed=False), dict(status="failed"), dict(execution_kind="workspace-assisted"),
                       dict(probes=[]), dict(comparisons=[]), dict(release={"tag": "v0.8.1", "version": "0.9.0"}),
                       dict(publish_plan_sha256="stale"), dict(fixtures={}), dict(mode="local"),
                       dict(executable={"version": "copybook 0.8.1", "sha256": "0" * 64})]:
            self.accepted = dict(original, **change)
            with self.assertRaises(ValueError):
                self.finish()

    def test_native_smoke_fails_on_wrong_version_process_failure_or_value(self):
        for effects in [["copybook 0.8.1"], [subprocess.CalledProcessError(1, "copybook")],
                        ["copybook 0.9.0", "{}", "ok", '{"fields":{}}']]:
            with patch.object(subprocess, "check_output", side_effect=effects):
                with self.assertRaises((ValueError, subprocess.CalledProcessError)):
                    assets.smoke(self.d, self.version, self.triple, attached=True)

    def test_resume_uses_retained_assets_and_rejects_conflicts(self):
        remote = self.d / "remote"
        remote.mkdir()
        writes = []

        def client(action, tag, *args):
            if action == "view":
                return "\n".join(p.name for p in remote.iterdir())
            if action == "upload":
                writes.append(Path(args[0]).name)
                shutil.copy(args[0], remote)
            elif action == "download":
                shutil.copy(remote / args[1], args[3])
            else:
                self.fail(f"unexpected {action}")

        assets.retain("v0.9.0", [self.archive], client)
        assets.retain("v0.9.0", [self.archive, self.receipt], client)
        self.assertEqual(writes, [self.archive.name, self.receipt.name])
        (remote / self.archive.name).write_bytes(b"other build")
        with self.assertRaisesRegex(ValueError, "conflict"):
            assets.retain("v0.9.0", [self.archive], client)
        self.assertEqual(len(writes), 2)


if __name__ == "__main__":
    unittest.main()
