#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Decide whether a change set needs a changie fragment (#993).

This is the single classifier for the changelog lane: it consumes real
changed-path/status data (git name-status letters, renames expanded to
delete+add by the driver) and reports a pass/fail decision with actionable
reasons. Statuses: A (added), M (modified), D (deleted), T (type-changed).

Policy, derived from the repository layout:

- Product (needs a note): crates/*/src/**, crates/*/Cargo.toml,
  crates/*/build.rs, schemas/**, root Cargo.toml, and every Cargo.lock
  (a dependency/security change must not disappear behind a lockfile-only
  diff). Deletions and renames of product paths stay product changes.
- Exempt (never needs a note): crate integration tests and benches
  (crates/**/tests/**, crates/**/benches/**), READMEs and other markdown,
  docs/**, tools/**, .github/**, fixtures/**, test-data/**, fuzz/**,
  examples/**, deploy/**, grafana/**. Mixed product+exempt changes stay
  product changes.
- Fragments: an added/modified `.changes/unreleased/*` file must parse as a
  fragment with a known kind and a non-empty body. Deleted fragments,
  malformed fragments, and missing fragments fail. Editing an unrelated
  historical `.changes/v*.md` file neither satisfies nor (alone) fails.
- Release preparation: an ADDED `.changes/v*.md` whose deletions are all
  consumed unreleased fragments, with no source/schema changes, passes
  through the changie batch/merge proof instead of a fragment.
- A prepared workspace release may absorb late fragments in a separate
  non-product change. Render the deleted fragments from the base commit
  and require exactly those additional bullets in the current batch.
"""

from __future__ import annotations

import argparse
import subprocess
import sys
import tempfile
from collections import Counter
from pathlib import Path

KNOWN_KINDS = ("added", "changed", "deprecated", "removed", "fixed", "security")

PRODUCT_SUFFIXES = ("Cargo.toml", "Cargo.lock", "build.rs")


def _is_product(path: str) -> bool:
    if path == "Cargo.toml" or path == "Cargo.lock" or path.endswith("/Cargo.lock"):
        return True
    if path.startswith("crates/"):
        rest = path[len("crates/"):]
        if "/tests/" in rest or rest.startswith("tests/"):
            return False
        if "/benches/" in rest or rest.startswith("benches/"):
            return False
        basename = rest.rsplit("/", 1)[-1]
        if basename == "README.md" or basename.startswith("README"):
            return False
        if rest.endswith(".md"):
            return False
        if "/src/" in rest or rest.startswith("src/"):
            return True
        if basename in PRODUCT_SUFFIXES:
            return True
        return True
    if path.startswith("schemas/"):
        return True
    return False


def parse_fragment(body: str) -> tuple[bool, str]:
    """Validate a fragment body. Returns (valid, reason)."""
    try:
        import yaml  # type: ignore[import-not-in-requirements]
    except ImportError:
        yaml = None  # type: ignore[assignment]
    if yaml is not None:
        try:
            data = yaml.safe_load(body)
        except Exception as exc:  # noqa: BLE001 - any parse failure is invalid
            return False, f"fragment does not parse as YAML: {exc}"
        if not isinstance(data, dict):
            return False, "fragment must be a YAML mapping"
        kind = data.get("kind")
        note = data.get("body")
        if kind not in KNOWN_KINDS:
            return False, f"fragment kind {kind!r} is not a known changie kind"
        if not isinstance(note, str) or not note.strip():
            return False, "fragment body must be a non-empty string"
        return True, ""
    # Minimal fallback when PyYAML is unavailable: require kind/body keys.
    if "kind:" not in body or "body:" not in body:
        return False, "fragment must declare kind and body"
    return True, ""


def _read_at(revision: str, path: str) -> str:
    return subprocess.check_output(
        ["git", "show", "--end-of-options", f"{revision}:{path}"], encoding="utf-8"
    )


def _pending(revision: str) -> list[str]:
    """Find unconsumed notes, including ones absent from the diff."""
    paths = subprocess.check_output(
        ["git", "ls-tree", "-r", "--name-only", "-z", "--end-of-options", revision,
         "--", ".changes/unreleased/"],
        encoding="utf-8",
    )
    return [p for p in paths.split("\0") if p and p != ".changes/unreleased/.gitkeep"]


def _bullets(batch: str) -> Counter[tuple[str, str]]:
    """Keep section and multiplicity. Changie's changeFormat is '- {{.Body}}'.

    Curated notes may wrap a bullet onto indented lines, which stay part of it.
    """
    result: Counter[tuple[str, str]] = Counter()
    heading = bullet = ""
    sections = iter(f"### {kind.title()}" for kind in KNOWN_KINDS)
    for i, line in enumerate(batch.splitlines()):
        if not line or (i == 0 and line.startswith("## ")):
            bullet = ""
            continue
        if line.startswith("### "):
            if line not in sections:
                raise ValueError(f"unknown, duplicate or out-of-order change kind: {line}")
            heading, bullet = line, ""
        elif heading and line.startswith("- ") and line[2:].strip():
            bullet = line
            result[heading, bullet] += 1
        elif bullet and line.startswith("  ") and line.strip():
            result[heading, bullet] -= 1
            bullet += "\n" + line
            result[heading, bullet] += 1
        else:
            raise ValueError("expected a change kind or a nonempty bullet")
    return +result


def _late_batch(
    changes: list[tuple[str, str]], deleted: list[str], base: str, head: str
) -> str:
    """Check a late batch against both Git endpoints. Fail closed on unavailable proof."""
    # Python 3.10 lacks tomllib. Only this check needs it.
    import tomllib

    version = tomllib.loads(_read_at(base, "Cargo.toml"))["workspace"]["package"]["version"]
    target = f".changes/v{version}.md"
    expected = {("M", target), ("M", "CHANGELOG.md")}
    expected.update(("D", path) for path in deleted)
    notes = {
        (s, p) for s, p in changes
        if p.startswith(".changes/") or p in {"CHANGELOG.md", ".changie.yaml"}
    }
    if expected != notes:
        raise ValueError(f"expected only deleted fragments, {target} and CHANGELOG.md in release notes")
    if _pending(head):
        raise ValueError("late release preparation must consume all pending fragments")
    before = _read_at(base, target)
    after = _read_at(head, target)
    if not after.startswith(f"## [{version}] — ") or after.rstrip() not in _read_at(head, "CHANGELOG.md"):
        raise ValueError(f"CHANGELOG.md must contain the updated {target}")

    # Render only the deleted base blobs, not any remaining fragments in the
    # checkout. Use the same pinned Changie and formatting as the merge job.
    with tempfile.TemporaryDirectory() as temp:
        root = Path(temp)
        (root / ".changie.yaml").write_text(_read_at(base, ".changie.yaml"), encoding="utf-8")
        pending = root / ".changes" / "unreleased"
        pending.mkdir(parents=True)
        for path in deleted:
            if Path(path).suffix != ".yaml" or path != f".changes/unreleased/{Path(path).name}":
                raise ValueError(f"not a release fragment: {path}")
            (pending / Path(path).name).write_text(_read_at(base, path), encoding="utf-8")
        rendered = subprocess.check_output(
            ["changie", "batch", f"v{version}", "--dry-run"], cwd=root, encoding="utf-8"
        )
    additions = _bullets(rendered)
    if additions.total() != len(deleted):
        raise ValueError("expected one Changie bullet per deleted fragment")
    if _bullets(before) + additions != _bullets(after):
        raise ValueError(f"{target} must retain prior bullets and add each deleted fragment under its kind")
    return f"verified {len(deleted)} late fragment(s) in {target} and CHANGELOG.md"


def classify(
    changes: list[tuple[str, str]],
    read_fragment: object = None,
    *,
    base: str | None = None,
    head: str = "HEAD",
) -> tuple[bool, list[str]]:
    """Decide (passing, reasons) for [(status, path)] with statuses A/M/D/T.

    `read_fragment`, when given, is a callable(path) -> body used to validate
    added/modified unreleased fragments. Without it, added/modified fragments
    are accepted structurally (presence only).
    """
    reasons: list[str] = []
    product = sorted({p for s, p in changes if _is_product(p)})
    added_versions = sorted(
        p
        for s, p in changes
        if s == "A" and p.startswith(".changes/v") and p.endswith(".md")
    )
    deleted_unreleased = sorted(
        p
        for s, p in changes
        if s == "D" and p.startswith(".changes/unreleased/")
    )
    other_deletions = sorted(
        p
        for s, p in changes
        if s == "D"
        and not p.startswith(".changes/unreleased/")
        and not (p.startswith(".changes/v") and p.endswith(".md"))
    )
    present_fragments = sorted(
        p
        for s, p in changes
        if s in {"A", "M"} and p.startswith(".changes/unreleased/")
    )

    failures: list[str] = []
    valid_fragments = 0
    for path in present_fragments:
        if read_fragment is not None:
            try:
                body = read_fragment(path)  # type: ignore[operator]
            except OSError as exc:
                failures.append(f"fragment {path} is not readable: {exc}")
                continue
            valid, why = parse_fragment(body)
            if not valid:
                failures.append(f"fragment {path} is malformed: {why}")
                continue
        valid_fragments += 1

    if other_deletions:
        # Deletions outside the fragment/version flow are product deletions
        # unless every one of them is exempt by classification.
        non_exempt = sorted(p for p in other_deletions if _is_product(p))
        if non_exempt and not product:
            product = non_exempt
        if non_exempt:
            reasons.append(f"production deletions: {', '.join(non_exempt)}")

    if deleted_unreleased and added_versions and any(
        status == "M" and path.startswith(".changes/v") and path.endswith(".md")
        for status, path in changes
    ):
        return False, ["cannot both add a release and amend a prepared release while consuming fragments"]

    if deleted_unreleased and not added_versions:
        if base and not product and not other_deletions and not present_fragments:
            try:
                return True, [_late_batch(changes, deleted_unreleased, base, head)]
            except (ImportError, KeyError, OSError, ValueError, subprocess.CalledProcessError) as exc:
                return False, [f"could not verify late release notes: {exc}"]
        failures.append(
            "unreleased fragments deleted without a replacement note: "
            + ", ".join(deleted_unreleased)
        )

    if product:
        reasons.append(f"production changes: {', '.join(product)}")
        # Release preparation reconciles through the changie proof instead.
        if added_versions and not any(
            _is_product(p)
            for s, p in changes
            if p.startswith("crates/") or p.startswith("schemas/")
        ):
            non_fragment_deletions = [
                p
                for s, p in changes
                if s == "D" and not p.startswith(".changes/unreleased/")
            ]
            if not non_fragment_deletions:
                return True, [
                    f"release preparation ({', '.join(added_versions)}); "
                    "notes reconcile through the changie batch/merge proof"
                ]
        if valid_fragments == 0 and not failures:
            failures.append(
                "production changes require an added/modified unreleased fragment"
            )
        elif valid_fragments > 0 and not failures:
            return True, reasons + [f"noted in {valid_fragments} fragment(s)"]
        return False, reasons + failures

    if failures:
        return False, failures
    return True, ["no production changes; no fragment required"]


def main(argv: list[str]) -> int:
    """CLI driver: reads git name-status lines on stdin, exits 0/1.

    Rename entries (`R100\\told\\tnew`) expand to a delete plus an add so a
    renamed production file stays a product change and a renamed-away
    fragment still fails.
    """
    parser = argparse.ArgumentParser(description="Classify changelog requirements")
    parser.add_argument("--base", help="Git base revision for late release notes")
    parser.add_argument("--head", default="HEAD", help="Git head revision for late release notes")
    args = parser.parse_args(argv)
    changes: list[tuple[str, str]] = []
    for line in sys.stdin:
        line = line.rstrip("\n")
        if not line.strip():
            continue
        parts = line.split("\t")
        status = parts[0].strip()
        if status.startswith("R") and len(parts) == 3:
            changes.append(("D", parts[1].strip()))
            changes.append(("A", parts[2].strip()))
            continue
        if len(parts) != 2 or not status or not parts[1].strip():
            print(f"error: malformed change line: {line!r}", file=sys.stderr)
            return 2
        changes.append((status, parts[1].strip()))
    passing, reasons = classify(changes, base=args.base, head=args.head)
    for reason in reasons:
        print(("ok: " if passing else "error: ") + reason, file=sys.stderr if not passing else sys.stdout)
    return 0 if passing else 1


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
