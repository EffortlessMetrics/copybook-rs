// SPDX-License-Identifier: AGPL-3.0-or-later
//! `verify`, `inspect` and `doctor` must honour the inputs they are given:
//! short records, profiles, manifests and feature-flag config files.

#![allow(clippy::expect_used, clippy::unwrap_used)]

use assert_cmd::{assert::Assert, cargo::cargo_bin_cmd};
use predicates::str::contains;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// ID X(4) at 0, FILLER X(100) at 4, AMT 9(4) at 104: LRECL 108.
const WIDE_CPY: &str = "       01  R.\n           05  ID-X   PIC X(4).\n           05  FILLER PIC X(100).\n           05  AMT    PIC 9(4).\n";
/// A 5-byte text record.
const TEXT_CPY: &str = "       01  R.\n           05  NAME   PIC X(5).\n";
/// CNT 9(2) then 1 to 20 four-byte elements.
const ODO_CPY: &str = "       01  R.\n           05  CNT    PIC 9(2).\n           05  ITEM   PIC X(4) OCCURS 1 TO 20 DEPENDING ON CNT.\n";

struct Scratch(TempDir);

impl Scratch {
    fn new() -> Self {
        Self(tempfile::tempdir().expect("tempdir"))
    }

    fn file(&self, name: &str, contents: impl AsRef<[u8]>) -> PathBuf {
        let path = self.0.path().join(name);
        std::fs::write(&path, contents).expect("write scratch file");
        path
    }

    fn path(&self, name: &str) -> PathBuf {
        self.0.path().join(name)
    }
}

/// Run `copybook` in `dir`, isolated from ambient configuration.
fn copybook(dir: &Scratch, args: &[&str]) -> Assert {
    cargo_bin_cmd!("copybook")
        .current_dir(dir.0.path())
        .env_remove("COPYBOOK_DIALECT")
        .env_remove("RUST_LOG")
        .args(args)
        .assert()
}

fn stdout(assert: &Assert) -> String {
    String::from_utf8(assert.get_output().stdout.clone()).expect("UTF-8 stdout")
}

fn profile(kind: &str, codepage: &str, unmappable: &str) -> String {
    format!(
        "schema_version = 2\n\n[source]\ndialect = \"normative\"\n\n[framing]\nkind = \"{kind}\"\nreserved_bytes = \"lenient\"\n\n[representation]\ncodepage = \"{codepage}\"\n\n[decode]\nunmappable = \"{unmappable}\"\njson_numbers = \"lossless\"\n\n[encode]\nunmappable = \"error\"\n\n[limits]\nmaximum_record_length = 32760\nmaximum_errors = 100\n"
    )
}

/// Prefix `payload` with its 4-byte RDW (length excludes the header).
fn rdw(payload: &[u8]) -> Vec<u8> {
    let length = u16::try_from(payload.len()).expect("short test payload");
    let mut record = length.to_be_bytes().to_vec();
    record.extend_from_slice(&[0, 0]);
    record.extend_from_slice(payload);
    record
}

fn read_json(path: &Path) -> serde_json::Value {
    serde_json::from_slice(&std::fs::read(path).expect("read JSON")).expect("valid JSON")
}

#[test]
fn verify_reports_a_record_that_ends_far_before_the_failing_field() {
    let dir = Scratch::new();
    dir.file("w.cpy", WIDE_CPY);
    let mut full = b"0002".to_vec();
    full.extend_from_slice(&[b' '; 100]);
    full.extend_from_slice(b"0042");
    let mut data = rdw(b"0001ABCDEF");
    data.extend(rdw(&full));
    dir.file("short.rdw", data);

    copybook(
        &dir,
        &[
            "verify",
            "w.cpy",
            "short.rdw",
            "--format",
            "rdw",
            "--codepage",
            "ascii",
            "--report",
            "rep.json",
        ],
    )
    .code(3)
    .stdout(contains("Records Total: 2"))
    .stdout(contains("Errors: 1"));

    let report = read_json(&dir.path("rep.json"));
    assert_eq!(report["errors_total"], 1);
    assert_eq!(report["errors"][0]["index"], 0);
    // "0001ABCDEF": the window falls back to the bytes that exist.
    assert_eq!(report["errors"][0]["hex"], "30303031414243444546");
}

#[test]
fn verify_applies_the_profile_unmappable_policy_like_decode() {
    let dir = Scratch::new();
    dir.file("t.cpy", TEXT_CPY);
    // CP037 "AB", NUL (not text), "CD".
    dir.file("t.bin", [0xC1, 0xC2, 0x00, 0xC3, 0xC4]);
    dir.file("replace.toml", profile("fixed", "cp037", "replace"));
    dir.file("error.toml", profile("fixed", "cp037", "error"));

    copybook(
        &dir,
        &[
            "decode",
            "t.cpy",
            "t.bin",
            "--profile",
            "replace.toml",
            "--output",
            "o.jsonl",
        ],
    )
    .code(0);
    copybook(
        &dir,
        &["verify", "t.cpy", "t.bin", "--profile", "replace.toml"],
    )
    .code(0)
    .stdout(contains("Status: PASS"));
    copybook(
        &dir,
        &["verify", "t.cpy", "t.bin", "--profile", "error.toml"],
    )
    .code(3)
    .stdout(contains("CBKC301"));
}

#[test]
fn drafted_profile_accepts_the_rdw_file_it_was_drafted_from() {
    let dir = Scratch::new();
    dir.file("o.cpy", ODO_CPY);
    // The default sample is three records; the longest one is the fourth.
    let mut data = Vec::new();
    for count in [1_usize, 2, 3, 8, 2] {
        let mut payload = format!("{count:02}").into_bytes();
        payload.extend(b"ABCD".repeat(count));
        data.extend(rdw(&payload));
    }
    dir.file("o.rdw", data);

    copybook(
        &dir,
        &[
            "doctor",
            "o.cpy",
            "o.rdw",
            "--format",
            "rdw",
            "--codepage",
            "ascii",
            "--emit-profile",
            "d.toml",
        ],
    )
    .code(0)
    .stderr(contains("need review"));
    let drafted = std::fs::read_to_string(dir.path("d.toml")).expect("draft written");
    assert!(
        drafted.contains("maximum_record_length = 32760"),
        "{drafted}"
    );
    // Three 4-byte elements, the 2-byte count and the 4-byte header.
    assert!(
        drafted.contains("# REVIEW limits.maximum_record_length=32760")
            && drafted.contains("largest sampled record was 18 bytes"),
        "{drafted}"
    );

    copybook(
        &dir,
        &[
            "decode",
            "o.cpy",
            "o.rdw",
            "--profile",
            "d.toml",
            "--output",
            "o.jsonl",
        ],
    )
    .code(0);
    let decoded = std::fs::read_to_string(dir.path("o.jsonl")).expect("decoded output");
    assert_eq!(decoded.lines().count(), 5);
}

#[test]
fn emit_profile_keeps_an_existing_file_unless_told_to_replace_it() {
    let dir = Scratch::new();
    dir.file("t.cpy", TEXT_CPY);
    dir.file("t.bin", b"HELLOWORLD");
    dir.file("t.toml", "# reviewed by hand\n");
    let doctor = [
        "doctor",
        "t.cpy",
        "t.bin",
        "--format",
        "fixed",
        "--codepage",
        "ascii",
        "--emit-profile",
        "t.toml",
    ];

    copybook(&dir, &doctor)
        .code(3)
        .stderr(contains("refusing to overwrite existing profile"))
        .stderr(contains("--overwrite-profile"))
        .stderr(contains("subcode=404"));
    assert_eq!(
        std::fs::read_to_string(dir.path("t.toml")).unwrap(),
        "# reviewed by hand\n"
    );

    let mut replace = doctor.to_vec();
    replace.push("--overwrite-profile");
    copybook(&dir, &replace).code(0);
    let drafted = std::fs::read_to_string(dir.path("t.toml")).unwrap();
    assert!(drafted.contains("maximum_record_length = 5"), "{drafted}");
}

/// Run a healthy fixed-length `doctor --emit-profile <target>`.
fn emit_profile(dir: &Scratch, target: &str, extra: &[&str]) -> Assert {
    dir.file("t.cpy", TEXT_CPY);
    dir.file("t.bin", b"HELLOWORLD");
    let mut args = vec![
        "doctor",
        "t.cpy",
        "t.bin",
        "--format",
        "fixed",
        "--codepage",
        "ascii",
        "--emit-profile",
        target,
    ];
    args.extend_from_slice(extra);
    copybook(dir, &args)
}

#[test]
fn overwriting_a_profile_updates_the_file_in_place() {
    let dir = Scratch::new();
    let target = dir.file("t.toml", "# old\n".repeat(1000));
    std::fs::hard_link(&target, dir.path("alias.toml")).expect("hard link");

    emit_profile(&dir, "t.toml", &["--overwrite-profile"]).code(0);

    let drafted = std::fs::read_to_string(&target).unwrap();
    assert!(!drafted.contains("# old"), "{drafted}");
    // A rename would have left the other name on the old contents.
    assert_eq!(
        std::fs::read_to_string(dir.path("alias.toml")).unwrap(),
        drafted
    );
}

#[cfg(unix)]
#[test]
fn emitted_profile_permissions_follow_the_umask_and_the_target() {
    use std::os::unix::fs::PermissionsExt;

    let mode = |path: &Path| std::fs::metadata(path).unwrap().permissions().mode() & 0o777;
    let dir = Scratch::new();
    let ordinary = dir.file("ordinary.txt", "x");

    emit_profile(&dir, "t.toml", &[]).code(0);
    assert_eq!(mode(&dir.path("t.toml")), mode(&ordinary));

    let shared = dir.file("shared.toml", "# old\n");
    std::fs::set_permissions(&shared, std::fs::Permissions::from_mode(0o664)).unwrap();
    std::os::unix::fs::symlink("shared.toml", dir.path("link.toml")).unwrap();
    emit_profile(&dir, "link.toml", &["--overwrite-profile"]).code(0);
    assert_eq!(mode(&shared), 0o664);
    assert!(dir.path("link.toml").is_symlink());
    assert!(
        std::fs::read_to_string(&shared)
            .unwrap()
            .contains("maximum_record_length = 5")
    );
}

#[cfg(unix)]
#[test]
fn emit_profile_does_not_write_through_a_dangling_symlink() {
    let dir = Scratch::new();
    std::os::unix::fs::symlink("absent.toml", dir.path("link.toml")).unwrap();
    emit_profile(&dir, "link.toml", &[]).code(3);
    assert!(!dir.path("absent.toml").exists());
}

#[test]
fn inspect_layout_report_resolves_its_profile() {
    let dir = Scratch::new();
    dir.file("t.cpy", TEXT_CPY);
    dir.file("p.toml", profile("rdw", "cp500", "error"));
    dir.file("bad.toml", "schema_version = 2\nno_such_key = 1\n");

    let report = copybook(&dir, &["inspect", "t.cpy", "--profile", "p.toml"]).code(0);
    assert!(
        stdout(&report).contains("Codepage: CP500"),
        "{}",
        stdout(&report)
    );
    // Without a profile the report still needs no framing.
    copybook(&dir, &["inspect", "t.cpy"])
        .code(0)
        .stdout(contains("Codepage: CP037"));

    for (extra, subcode) in [
        (&["--profile", "missing.toml"][..], "subcode=405"),
        (&["--profile", "bad.toml"][..], "subcode=403"),
        (
            &["--profile", "p.toml", "--codepage", "cp037"][..],
            "subcode=402",
        ),
        (
            &["--profile", "p.toml", "--format", "fixed"][..],
            "subcode=402",
        ),
        (
            &[
                "--profile",
                "p.toml",
                "--format",
                "fixed",
                "--emit-manifest",
                "m.json",
            ][..],
            "subcode=402",
        ),
    ] {
        let mut args = vec!["inspect", "t.cpy"];
        args.extend_from_slice(extra);
        copybook(&dir, &args).code(3).stderr(contains(subcode));
    }
    assert!(!dir.path("m.json").exists());
}

#[test]
fn manifest_queries_refuse_flags_the_manifest_already_binds() {
    let dir = Scratch::new();
    dir.file("t.cpy", TEXT_CPY);
    dir.file("p.toml", profile("rdw", "ascii", "error"));
    copybook(
        &dir,
        &[
            "inspect",
            "t.cpy",
            "--profile",
            "p.toml",
            "--emit-manifest",
            "m.json",
        ],
    )
    .code(0);

    let query = ["inspect", "--manifest", "m.json", "--payload-byte", "0"];
    copybook(&dir, &query)
        .code(0)
        .stdout(contains("State: owned"));
    for extra in [
        &["--codepage", "cp500"][..],
        &["--format", "vb"][..],
        &["--dialect", "0"][..],
        &["--strict"][..],
        &["--strict-comments"][..],
    ] {
        let mut args = query.to_vec();
        args.extend_from_slice(extra);
        copybook(&dir, &args)
            .code(3)
            .stderr(contains(format!("{} contradicts --manifest", extra[0])))
            .stderr(contains("subcode=407"));
    }
}

#[test]
fn manifest_bundle_identity_matches_the_library_convention() {
    use copybook::core::source_bundle::SourceBundle;

    let dir = Scratch::new();
    dir.file("t.cpy", TEXT_CPY);
    dir.file("p.toml", profile("fixed", "ascii", "error"));
    copybook(
        &dir,
        &[
            "inspect",
            "t.cpy",
            "--profile",
            "p.toml",
            "--emit-manifest",
            "m.json",
        ],
    )
    .code(0);
    let manifest = read_json(&dir.path("m.json"));
    let bundle = &manifest["inputs"]["bundle"];
    assert_eq!(bundle["root_unit"], "t.cpy");
    let expected = SourceBundle::single("t.cpy", TEXT_CPY.as_bytes()).expect("bundle");
    assert_eq!(bundle["fingerprint"], expected.fingerprint());
}

#[test]
fn feature_flags_config_accepts_the_documented_toml_and_json() {
    let dir = Scratch::new();
    dir.file("t.cpy", TEXT_CPY);
    // The document printed by `copybook --help`.
    dir.file(
        "f.toml",
        "[feature_flags]\nenabled = [\"renames_r4_r6\", \"verbose_logging\"]\ndisabled = [\"lru_cache\"]\n",
    );
    dir.file(
        "f.json",
        r#"{"feature_flags": {"enabled": ["renames_r4_r6", "verbose_logging"], "disabled": ["lru_cache"]}}"#,
    );
    let listed = |config: &str| {
        let assert = copybook(
            &dir,
            &[
                "--feature-flags-config",
                config,
                "--list-features",
                "parse",
                "t.cpy",
            ],
        )
        .code(0);
        stdout(&assert)
    };
    let from_toml = listed("f.toml");
    assert_eq!(from_toml, listed("f.json"));
    let state = |name: &str| {
        from_toml
            .lines()
            .find(|line| line.contains(name))
            .unwrap_or_default()
            .to_string()
    };
    assert!(state("renames_r4_r6").contains("(enabled"), "{from_toml}");
    assert!(state("verbose_logging").contains("(enabled"), "{from_toml}");
    assert!(state("lru_cache").contains("(disabled"), "{from_toml}");

    dir.file("broken.toml", "[feature_flags\nenabled = 1\n");
    copybook(
        &dir,
        &["--feature-flags-config", "broken.toml", "parse", "t.cpy"],
    )
    .failure()
    .stderr(contains("expected JSON or TOML format"))
    .stderr(contains("as TOML:"));
}
