#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Build, verify and accept the four release archives (#1100)."""
from __future__ import annotations

import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tarfile
import tempfile
import zipfile

ROOT = Path(__file__).resolve().parents[2]
TARGETS = {
    "x86_64-unknown-linux-gnu": "ubuntu-latest",
    "aarch64-apple-darwin": "macos-latest",
    "x86_64-apple-darwin": "macos-15-intel",
    "x86_64-pc-windows-msvc": "windows-latest",
}
NOTICES = ("README.md", "LICENSE", "COPYING", "THIRD_PARTY_NOTICES.md")
FIXTURES = (ROOT / "fixtures/copybooks/simple.cpy", ROOT / "fixtures/data/simple.bin")


def require(condition, message):
    if not condition:
        raise ValueError(message)


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def names(version, triple):
    require(triple in TARGETS, f"unexpected target {triple}")
    require(re.fullmatch(r"\d+\.\d+\.\d+(?:-[\w.-]+)?", version), "invalid version")
    windows = triple.endswith("windows-msvc")
    suffix = "zip" if windows else "tar.gz"
    return f"copybook-{version}-{triple}.{suffix}", "copybook.exe" if windows else "copybook"


def checksum(archive):
    return f"{digest(archive)}  {archive.name}\n"


def package(directory, version, triple, bindir):
    name, binary = names(version, triple)
    paths = [bindir / binary, *(ROOT / doc for doc in NOTICES)]
    directory.mkdir(exist_ok=True, parents=True)
    archive = directory / name
    if name.endswith(".zip"):
        with zipfile.ZipFile(archive, "w") as z:
            for path in paths:
                z.writestr(zipfile.ZipInfo(path.name), path.read_bytes(), zipfile.ZIP_DEFLATED)
    else:
        with gzip.GzipFile(str(archive), "wb", mtime=0) as out, tarfile.open(fileobj=out, mode="w") as tar:
            for path in paths:
                meta = tarfile.TarInfo(path.name)
                meta.size = path.stat().st_size
                meta.mode = 0o755 if path.name == binary else 0o644
                with path.open("rb") as source:
                    tar.addfile(meta, source)
    (directory / (name + ".sha256")).write_text(checksum(archive), newline="\n")
    return archive


def inspect(directory, version, triple, stage=None, *, expected_executable=None):
    name, binary = names(version, triple)
    archive = directory / name
    expected = sorted([binary, *NOTICES])
    line = checksum(archive)
    require((directory / (name + ".sha256")).read_text() == line, f"bad checksum for {name}")
    # Never extract arbitrary archive names, symlinks or device nodes.
    is_zip = name.endswith(".zip")
    with (zipfile.ZipFile(archive) if is_zip else tarfile.open(archive, "r:gz")) as src:
        if is_zip:
            members = src.namelist()
        else:
            members = src.getnames()
            require(all(m.isfile() for m in src), "non-file in release archive")
            require(src.getmember(binary).mode & 0o111, "missing executable bit")
        require(sorted(members) == expected, f"incorrect inventory for {name}")
        for item in expected:
            data = src.read(item) if is_zip else src.extractfile(item).read()
            require(data, f"empty {item}")
            if item != binary:
                require(data == (ROOT / item).read_bytes(), f"unexpected {item} in {name}")
            elif expected_executable is not None:
                require(hashlib.sha256(data).hexdigest() == expected_executable, f"wrong executable for {name}")
            elif stage:
                exe = stage / binary
                exe.write_bytes(data)
                exe.chmod(0o755)
    return line


def smoke(directory, version, triple, *, attached=False):
    with tempfile.TemporaryDirectory() as temp:
        stage = Path(temp)
        line = inspect(directory, version, triple, stage)
        if attached:
            sums = (directory / "SHA256SUMS").read_text().splitlines(keepends=True)
            require(sums.count(line) == 1, "aggregate checksum mismatch")
        exe = stage / names(version, triple)[1]
        for fixture in FIXTURES:
            shutil.copyfile(fixture, stage / fixture.name)

        def run(*args):
            return subprocess.check_output([exe, *args], cwd=stage, text=True, timeout=60)

        require(run("--version").strip() == f"copybook {version}", "unexpected CLI version")
        json.loads(run("explain", "CBKE501", "--format", "json"))
        run("doctor", "simple.cpy", "simple.bin")
        record = json.loads(run("decode", "simple.cpy", "simple.bin", "--format", "fixed",
                                "--codepage", "cp037", "--output", "-"))
        expected = {"CUSTOMER-ID": "123456", "CUSTOMER-NAME": "John Smith".ljust(30),
                    "ACCOUNT-BALANCE": "12345.67", "LAST-ACTIVITY-DATE": "20230915", "STATUS-CODE": "A"}
        require(record["fields"] == expected, "demo conversion differs from expected values")
        return {"target": triple, "version": version, "archive_sha256": line.split()[0],
                "executable_sha256": digest(exe), "attached": attached,
                "fixtures": {p.name: digest(p) for p in FIXTURES}}


def collect(directory, version):
    lines = [inspect(directory, version, triple) for triple in TARGETS]
    (directory / "SHA256SUMS").write_text("".join(lines), newline="\n")


def gh(*args):
    return subprocess.check_output(["gh", "release", *args], text=True)


def retain(tag, paths, client=gh):
    """An existing asset must be byte-identical, including on a resumed run."""
    existing = set(client("view", tag, "--json", "assets", "--jq", ".assets[].name").splitlines())
    for path in paths:
        if path.name not in existing:
            client("upload", tag, str(path))
        with tempfile.TemporaryDirectory() as temp:
            client("download", tag, "--pattern", path.name, "--dir", temp)
            require(digest(Path(temp) / path.name) == digest(path), f"asset conflict: {path.name}")


def download_evidence(directory, version, client=gh):
    """Only the native jobs may supply smoke reports, never a draft asset."""
    tag = "v" + version
    evidence = [directory / "publish-plan.json", directory / f"acceptance-receipt-{tag}.json",
                directory / f"docs-availability-{tag}.json"]
    expected = ["SHA256SUMS", *(p.name for p in evidence)]
    for triple in TARGETS:
        require((directory / f"smoke-{triple}.json").is_file(), f"missing native report for {triple}")
        archive, _ = names(version, triple)
        expected.extend([archive, archive + ".sha256"])
    args = [arg for name in expected for arg in ("--pattern", name)]
    client("download", tag, "--dir", str(directory), *args)
    return evidence


def complete(directory, version, plan, acceptance, docs):
    fixtures = {p.name: digest(p) for p in FIXTURES}
    fixtures["corpus/nontail_odo.cpy"] = digest(ROOT / "fixtures/corpus/nontail_odo.cpy")
    require(acceptance["schema"] == "copybook-acceptance-receipt/1"
            and acceptance["mode"] == "registry" and acceptance["release"]["tag"] == "v" + version
            and acceptance["executable"]["version"] == "copybook " + version
            and re.fullmatch("[0-9a-f]{64}", acceptance["executable"]["sha256"])
            and acceptance["publish_plan_sha256"] == digest(directory / "publish-plan.json")
            and acceptance["fixtures"] == fixtures
            and acceptance["release"]["version"] == version and acceptance["completed"] is True
            and acceptance["execution_kind"] == "registry-only" and acceptance["status"] == "completed"
            and acceptance["probes"] and acceptance["comparisons"], "incomplete registry acceptance")
    require(docs["schema"] == "copybook-docs-availability/1" and docs["overall"] == "ready",
            "documentation unavailable or contradicted")
    require(plan and sorted((p["package"], p["version"]) for p in plan)
            == sorted((p["package"], p["version"]) for p in docs["crates"])
            and all(p["version"] == version and p["crate_page"] == "ok"
                    and (p["status"] == "docs-built" or
                         (p["status"] == "not-applicable" and p["expected_docs"] is False))
                    for p in docs["crates"]), "docs inventory mismatch")
    targets = []
    expected = ""
    for triple in TARGETS:
        report = json.loads((directory / f"smoke-{triple}.json").read_bytes())
        require(re.fullmatch("[0-9a-f]{64}", report["executable_sha256"]), "invalid native executable hash")
        line = inspect(directory, version, triple, expected_executable=report["executable_sha256"])
        expected += line
        require(report["target"] == triple and report["version"] == version and report["attached"] is True
                and report["archive_sha256"] == line.split()[0]
                and report["fixtures"] == {p.name: digest(p) for p in FIXTURES},
                f"missing or mismatched native acceptance for {triple}")
        targets.append(report)
    require((directory / "SHA256SUMS").read_text() == expected, "incomplete SHA256SUMS")
    return targets


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["matrix", "package", "smoke", "stage", "attached", "finish"])
    parser.add_argument("--dir", type=Path, default=Path.cwd())
    parser.add_argument("--version", default=os.getenv("RELEASE_TAG", "").removeprefix("v"))
    parser.add_argument("--triple", choices=TARGETS)
    parser.add_argument("--bindir", type=Path)
    args = parser.parse_args()
    d, version, triple = args.dir.resolve(), args.version.removeprefix("v"), args.triple
    if args.action == "matrix":
        print(json.dumps({"include": [{"triple": t, "runner": r} for t, r in TARGETS.items()]}))
        return
    tag = "v" + version
    if args.action == "package":
        print(package(d, version, triple, args.bindir))
    elif args.action == "smoke":
        print(json.dumps(smoke(d, version, triple)))
    elif args.action == "stage":
        collect(d, version)
        retain(tag, [*sorted(d.glob("copybook-*")), d / "SHA256SUMS",
                     d / f"acceptance-receipt-{tag}.json", d / f"docs-availability-{tag}.json",
                     d / "publish-plan.json"])
    elif args.action == "attached":
        report = smoke(d, version, triple, attached=True)
        (d / f"smoke-{triple}.json").write_text(json.dumps(report, indent=2))
    elif args.action == "finish":
        evidence = download_evidence(d, version)
        require(digest(evidence[0]) == os.environ["PLAN_SHA256"], "unexpected release plan")
        targets = complete(d, version, *(json.loads(p.read_bytes()) for p in evidence))
        report = {"schema": "copybook-release-completion/1", "tag": tag, "targets": targets,
                  "commit": os.environ["SOURCE_COMMIT"], "rustc": os.environ["APPROVED_RUSTC"],
                  "lock_sha256": digest(ROOT / "Cargo.lock"), "features": "default",
                  "evidence": {p.name: digest(p) for p in evidence}}
        receipt = d / f"completion-{tag}.json"
        receipt.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n")
        retain(tag, [receipt])
        gh("edit", tag, "--draft=false")


if __name__ == "__main__":
    main()
