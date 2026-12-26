#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Tests for the changelog classifier (scripts/ci/changelog_gate.py).

Each case mirrors one row of the #993 acceptance matrix.
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path
from unittest.mock import patch


ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts" / "ci"))

from changelog_gate import classify  # noqa: E402


VALID = "kind: fixed\nbody: some user-facing note\n"
BAD_KIND = "kind: frobnicate\nbody: some note\n"
NO_BODY = "kind: fixed\n"


def files(*pairs: str) -> list[tuple[str, str]]:
    return [("A" if p[0] == "+" else "D", p[1:]) for p in pairs]


class ChangelogGateTests(unittest.TestCase):
    def test_prod_source_without_note_fails(self) -> None:
        passing, reasons = classify(files("+crates/copybook-core/src/lib.rs"))
        self.assertFalse(passing)
        self.assertTrue(any("production changes" in r for r in reasons))

    def test_prod_source_with_valid_note_passes(self) -> None:
        passing, _ = classify(
            files(
                "+crates/copybook-core/src/lib.rs",
                "+.changes/unreleased/fixed-thing.yaml",
            ),
            read_fragment=lambda p: VALID,
        )
        self.assertTrue(passing)

    def test_lockfile_only_without_note_fails(self) -> None:
        passing, _ = classify(files("+Cargo.lock"))
        self.assertFalse(passing)

    def test_readme_only_passes(self) -> None:
        passing, _ = classify(files("+crates/copybook-core/README.md"))
        self.assertTrue(passing)

    def test_integration_test_only_passes(self) -> None:
        passing, _ = classify(files("+crates/copybook-core/tests/deep.rs"))
        self.assertTrue(passing)

    def test_mixed_prod_and_test_without_note_fails(self) -> None:
        passing, _ = classify(
            files("+crates/copybook-core/src/lib.rs", "+crates/copybook-core/tests/deep.rs")
        )
        self.assertFalse(passing)

    def test_prod_deletion_without_note_fails(self) -> None:
        passing, reasons = classify(files("-crates/copybook-core/src/old.rs"))
        self.assertFalse(passing)
        self.assertTrue(any("deletion" in r for r in reasons))

    def test_prod_rename_without_note_fails(self) -> None:
        # Renames arrive expanded as delete+add by the driver.
        passing, _ = classify(
            files("-crates/copybook-core/src/old.rs", "+crates/copybook-core/src/new.rs")
        )
        self.assertFalse(passing)

    def test_deleted_fragment_fails(self) -> None:
        passing, _ = classify(files("-.changes/unreleased/fixed-thing.yaml"))
        self.assertFalse(passing)

    def test_malformed_fragment_fails(self) -> None:
        passing, reasons = classify(
            files(
                "+crates/copybook-core/src/lib.rs",
                "+.changes/unreleased/fixed-thing.yaml",
            ),
            read_fragment=lambda p: BAD_KIND,
        )
        self.assertFalse(passing)
        self.assertTrue(any("malformed" in r for r in reasons))

    def test_bodyless_fragment_fails(self) -> None:
        passing, _ = classify(
            files("+.changes/unreleased/fixed-thing.yaml"),
            read_fragment=lambda p: NO_BODY,
        )
        # No production changes, but the present fragment is malformed.
        self.assertFalse(passing)

    def test_historical_version_edit_alone_is_exempt(self) -> None:
        passing, _ = classify(files("+.changes/v0.8.0.md"))
        self.assertTrue(passing)

    def test_release_prep_passes_without_fragment(self) -> None:
        passing, reasons = classify(
            files(
                "+.changes/v0.8.1.md",
                "-.changes/unreleased/fixed-a.yaml",
                "-.changes/unreleased/added-b.yaml",
                "+CHANGELOG.md",
                "+Cargo.toml",
                "+Cargo.lock",
                "+README.md",
            )
        )
        self.assertTrue(passing, reasons)
        self.assertTrue(any("release preparation" in r for r in reasons))

    def test_release_prep_with_source_changes_still_needs_note(self) -> None:
        passing, _ = classify(
            files(
                "+.changes/v0.8.1.md",
                "-.changes/unreleased/fixed-a.yaml",
                "+crates/copybook-core/src/lib.rs",
            )
        )
        self.assertFalse(passing)

    def test_docs_only_passes(self) -> None:
        passing, _ = classify(files("+docs/foo.md", "+tools/x.sh", "+.github/w.yml"))
        self.assertTrue(passing)

    def test_schema_change_without_note_fails(self) -> None:
        passing, _ = classify(files("+schemas/x.json"))
        self.assertFalse(passing)


class LateBatchTests(unittest.TestCase):
    """Use real Changie rendering, with both Git endpoints supplied as fixtures."""

    target = ".changes/v0.9.0.md"
    rustdoc = ".changes/unreleased/fixed-rustdoc-module-links.yaml"
    record = ".changes/unreleased/fixed-090-record-integrity.yaml"
    before = "## [0.9.0] — 2026-12-13\n\n### Fixed\n\n- Earlier fix.\n"
    docs_note = (
        "- Restore the codec documentation build on Rust 1.101 by using unambiguous "
        "links to the diagnosis finding and manifest stability constant.\n"
    )
    record_note = (
        "- **Record integrity**. Preserve implied decimals in COMP, negative zoned signs ending in zero, "
        "repeated overlay offsets and unedited raw RDW frames. Read RDW headers and records across buffer "
        "boundaries. Refuse unsafe output replacement, invalid JSON types and over-precision numeric values.\n"
    )

    def setUp(self) -> None:
        self.pending: list[str] = []
        self.changes = [
            ("D", self.rustdoc), ("D", self.record),
            ("M", self.target), ("M", "CHANGELOG.md"),
        ]
        self.after = self.before + self.docs_note + self.record_note
        self.blobs = {
            ("base", "Cargo.toml"): '[workspace.package]\nversion = "0.9.0"\n',
            ("base", ".changie.yaml"): (ROOT / ".changie.yaml").read_text(encoding="utf-8"),
            ("base", self.target): self.before,
            ("base", self.rustdoc): (
                "kind: fixed\nbody: >-\n"
                "  Restore the codec documentation build on Rust 1.101 by using unambiguous\n"
                "  links to the diagnosis finding and manifest stability constant.\n"
                "time: 2026-12-25T20:08:00Z\n"
            ),
            ("base", self.record): (
                "kind: fixed\nbody: >-\n"
                "  **Record integrity**. Preserve implied decimals in COMP, negative zoned signs ending in zero,\n"
                "  repeated overlay offsets and unedited raw RDW frames. Read RDW headers and records across buffer\n"
                "  boundaries. Refuse unsafe output replacement, invalid JSON types and over-precision numeric values.\n"
                "time: 2026-12-25T15:27:00-05:00\n"
            ),
        }

    def check_batch(self, batch: str, *, merged: str | None = None) -> tuple[bool, list[str]]:
        self.blobs["tip", self.target] = batch
        self.blobs["tip", "CHANGELOG.md"] = "# Changelog\n\n" + (batch if merged is None else merged)
        with (
            patch("changelog_gate._read_at", side_effect=lambda rev, path: self.blobs[rev, path]),
            patch("changelog_gate._pending", return_value=self.pending),
        ):
            return classify(self.changes, base="base", head="tip")

    def test_consumes_both_folded_fragments_into_existing_batch(self) -> None:
        passing, reasons = self.check_batch(self.after)
        self.assertTrue(passing, reasons)
        self.assertIn("verified 2", reasons[0])

    def test_no_loss_duplication_or_reclassification(self) -> None:
        for batch in [
            self.before + self.docs_note,
            self.before + self.record_note,
            self.before + self.docs_note * 2,
            self.after.replace("- Earlier fix.\n", ""),
            self.before + "### Added\n" + self.docs_note + self.record_note,
            self.before + "### Fixed\n" + self.docs_note + self.record_note,
            self.before + "<!--\n" + self.docs_note + "-->\n" + self.record_note,
        ]:
            with self.subTest(batch=batch):
                self.assertFalse(self.check_batch(batch)[0])

    def test_retains_a_wrapped_curated_bullet(self) -> None:
        wrapped = self.before + "- Curated fix that\n  wraps onto a second line.\n"
        self.blobs["base", self.target] = wrapped
        additions = self.docs_note + self.record_note
        passing, reasons = self.check_batch(wrapped + additions)
        self.assertTrue(passing, reasons)
        # The continuation is part of the note, so losing or editing it fails.
        for changed in [
            wrapped.replace("  wraps onto a second line.\n", ""),
            wrapped.replace("second line", "third line"),
        ]:
            self.assertFalse(self.check_batch(changed + additions)[0])

    def test_existing_bullet_is_not_proof_of_an_addition(self) -> None:
        self.blobs["base", self.target] = self.before + self.record_note
        self.assertFalse(self.check_batch(self.after)[0])

    def test_requires_both_base_fragments_and_current_merged_changelog(self) -> None:
        self.assertFalse(self.check_batch(self.after, merged=self.before)[0])
        del self.blobs["base", self.record]
        self.assertFalse(self.check_batch(self.after)[0])

    def test_rejects_mixed_product_changes(self) -> None:
        self.changes.append(("M", "crates/copybook-codec/src/lib.rs"))
        self.assertFalse(self.check_batch(self.after)[0])

    def test_rejects_an_untouched_unreleased_note(self) -> None:
        self.changes.remove(("D", self.rustdoc))
        self.pending.append(self.rustdoc)
        self.assertFalse(self.check_batch(self.before + self.record_note)[0])

    def test_added_version_cannot_exempt_existing_batch(self) -> None:
        self.changes.append(("A", ".changes/v0.8.2.md"))
        self.assertFalse(self.check_batch(self.before)[0])

    def test_rejects_historical_batch(self) -> None:
        self.changes.remove(("M", self.target))
        self.changes.append(("M", ".changes/v0.8.1.md"))
        self.assertFalse(self.check_batch(self.after)[0])


if __name__ == "__main__":
    unittest.main()
