// SPDX-License-Identifier: AGPL-3.0-or-later
//! xtask library for testing
//!
//! Exposes testable modules

use anyhow::Result;
use sha2::{Digest as _, Sha256};
use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
    time::SystemTime,
};

pub mod architecture;
pub mod perf;
pub mod publish;

/// Archived full-scope receipt written by `scripts/ci/qualification-receipt.sh`.
///
/// Diagnostic `--profile ci` runs write `target/nextest/ci/junit.xml` and can
/// overwrite each other. Docs qualification requires this archived copy
/// alongside the inventory from the same run.
pub const QUALIFICATION_RECEIPT: &str = "target/qualification/junit.xml";

#[derive(Default, Debug, Clone)]
pub struct Counts {
    pub passed: u64,
    pub failed: u64,
    pub skipped: u64,
}

fn junit_xml_paths() -> [PathBuf; 3] {
    [
        Path::new(QUALIFICATION_RECEIPT).to_path_buf(),
        Path::new("target/nextest/junit.xml").to_path_buf(),
        Path::new("target/nextest/ci/junit.xml").to_path_buf(),
    ]
}

/// Return the active nextest junit report location for diagnostic summaries.
///
/// PR insights can use a live report. The docs gate requires the archive.
///
/// # Errors
///
/// Returns an error if no expected junit report path exists.
#[inline]
pub fn junit_xml_path() -> Result<PathBuf> {
    let candidates = junit_xml_paths();
    let primary = candidates[0].display().to_string();
    let secondary = candidates[1].display().to_string();
    let tertiary = candidates[2].display().to_string();

    candidates
        .iter()
        .find(|path| path.exists())
        .cloned()
        .ok_or_else(|| {
            anyhow::anyhow!(
                "No junit.xml found (run `bash scripts/ci/qualification-receipt.sh`; \
                 expected {primary}, {secondary}, or {tertiary})"
            )
        })
}

/// Parse nextest `JUnit` XML and return test counts.
///
/// Counts are derived from `<testcase>` elements so skipped tests reported by
/// `junit.report-skipped` are visible. Suite attributes are a fallback for
/// synthetic receipts without testcase children.
///
/// # Errors
///
/// Returns an error if the `JUnit` XML file is missing or malformed.
#[inline]
pub fn counts() -> Result<Counts> {
    let junit_path = junit_xml_path()?;
    let xml_content = fs::read_to_string(junit_path)?;
    junit_counts(&xml_content)
}

/// Parse `JUnit` XML counts from a string.
///
/// # Errors
///
/// Returns an error if the XML is malformed.
#[inline]
pub fn junit_counts(junit_xml: &str) -> Result<Counts> {
    let doc = roxmltree::Document::parse(junit_xml)?;

    let mut c = Counts::default();
    let mut saw_testcase = false;
    for node in doc.descendants().filter(|n| n.has_tag_name("testcase")) {
        saw_testcase = true;
        if node.children().any(|child| child.has_tag_name("skipped")) {
            c.skipped += 1;
        } else if node
            .children()
            .any(|child| child.has_tag_name("failure") || child.has_tag_name("error"))
        {
            c.failed += 1;
        } else {
            c.passed += 1;
        }
    }

    if saw_testcase {
        return Ok(c);
    }

    for node in doc.descendants().filter(|n| n.has_tag_name("testsuite")) {
        let tests = attr(node, "tests");
        let failures = attr(node, "failures") + attr(node, "errors");
        let skipped = attr(node, "skipped");

        c.failed += failures;
        c.skipped += skipped;
        c.passed += tests.saturating_sub(failures + skipped);
    }

    Ok(c)
}

fn attr(node: roxmltree::Node<'_, '_>, key: &str) -> u64 {
    node.attribute(key)
        .and_then(|s| s.parse().ok())
        .unwrap_or(0)
}

/// Source roots whose `.rs`/manifest/lock files can change the test inventory
/// a receipt claims to prove (#992).
const TEST_SOURCE_ROOTS: [&str; 4] = ["crates", "tests", "tools", "examples"];

/// Material fixture roots whose bytes feed the qualification suite. A receipt
/// must not certify a tree after a copybook, binary record, or schema changed.
const TEST_FIXTURE_ROOTS: [&str; 3] = ["fixtures", "test-data", "schemas"];

/// Root build/test inputs outside the crate roots. Lockfiles under the source
/// roots (satellite examples) are collected with them.
const TEST_BUILD_INPUTS: [&str; 6] = [
    "Cargo.toml",
    "Cargo.lock",
    ".config/nextest.toml",
    "rust-toolchain.toml",
    "proptest.toml",
    "deny.toml",
];

/// Workspace root resolved from this crate's manifest, not the process CWD.
fn repository_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .map_or_else(|| PathBuf::from("."), Path::to_path_buf)
}

/// True for files under a source root that can affect a test build or run.
fn is_test_source_file(path: &Path) -> bool {
    path.extension().is_some_and(|ext| ext == "rs")
        || path
            .file_name()
            .is_some_and(|name| name == "Cargo.toml" || name == "Cargo.lock")
}

/// Newest modification time of any test input: source files, material
/// fixtures, workspace/satellite manifests, and test/build configuration.
///
/// # Errors
///
/// Returns an error when a root cannot be walked or a file time is unreadable.
#[inline]
pub fn newest_test_source_mtime() -> Result<SystemTime> {
    fn visit(dir: &Path, newest: &mut SystemTime, source_only: bool) -> Result<()> {
        for entry in fs::read_dir(dir)? {
            let entry = entry?;
            let path = entry.path();
            let file_type = entry.file_type()?;
            if file_type.is_dir() {
                if path.file_name().is_some_and(|name| name != "target") {
                    visit(&path, newest, source_only)?;
                }
            } else if file_type.is_file() && (!source_only || is_test_source_file(&path)) {
                *newest = (*newest).max(fs::metadata(&path)?.modified()?);
            }
        }
        Ok(())
    }

    let root = repository_root();
    let mut newest = SystemTime::UNIX_EPOCH;
    for name in TEST_SOURCE_ROOTS {
        let dir = root.join(name);
        if dir.is_dir() {
            visit(&dir, &mut newest, true)?;
        }
    }
    for name in TEST_FIXTURE_ROOTS {
        let dir = root.join(name);
        if dir.is_dir() {
            visit(&dir, &mut newest, false)?;
        }
    }
    for name in TEST_BUILD_INPUTS {
        let path = root.join(name);
        if path.is_file() {
            newest = newest.max(fs::metadata(path)?.modified()?);
        }
    }
    Ok(newest)
}

/// Describe receipt staleness for `docs sync-tests` output (#992).
///
/// Returns a warning naming the rerun command when the receipt predates
/// the newest test source, and `None` when the receipt is at least as
/// fresh. This reports; it never refuses a sync.
#[must_use]
#[inline]
pub fn stale_receipt_warning(
    receipt_mtime: SystemTime,
    newest_source_mtime: SystemTime,
    rerun_command: &str,
) -> Option<String> {
    if newest_source_mtime > receipt_mtime {
        Some(format!(
            "WARNING: junit receipt predates the newest test source; counts may certify unexecuted tests. Rerun: {rerun_command}"
        ))
    } else {
        None
    }
}

/// Render the gate refusal for a stale receipt (#992).
///
/// Returns the failure report naming the receipt identity and the exact
/// rerun/sync commands when the receipt predates the newest test source,
/// and `None` when the receipt is at least as fresh. Gates must refuse;
/// only `sync-tests` may warn and continue.
#[must_use]
#[inline]
pub fn stale_gate_report(
    receipt_display: &str,
    receipt_sha256: &str,
    receipt_mtime: SystemTime,
    newest_source_mtime: SystemTime,
    rerun_command: &str,
    sync_command: &str,
) -> Option<String> {
    if newest_source_mtime > receipt_mtime {
        Some(format!(
            "test-status evidence is stale: junit receipt {receipt_display} (sha256:{receipt_sha256}) predates the newest test source, so its counts cannot certify the current tests\n\
             regenerate the receipt with:\n\
               {rerun_command}\n\
             then sync the docs with:\n\
               {sync_command}"
        ))
    } else {
        None
    }
}

/// Test inventory a junit receipt claims to prove, as `binary::test` ids.
///
/// Skipped `<testcase>` entries are excluded: `junit.report-skipped` emits
/// ignored tests, which are not part of the runnable inventory.
#[must_use]
#[inline]
pub fn receipt_test_ids(junit_xml: &str) -> BTreeSet<String> {
    let mut ids = BTreeSet::new();
    let Ok(doc) = roxmltree::Document::parse(junit_xml) else {
        return ids;
    };
    for node in doc.descendants().filter(|n| n.has_tag_name("testcase")) {
        if node.children().any(|child| child.has_tag_name("skipped")) {
            continue;
        }
        if let (Some(class), Some(name)) = (node.attribute("classname"), node.attribute("name")) {
            ids.insert(format!("{class}::{name}"));
        }
    }
    ids
}

/// Runnable and ignored test ids from `cargo nextest list --message-format json`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TestInventory {
    pub runnable: BTreeSet<String>,
    pub ignored: BTreeSet<String>,
}

impl TestInventory {
    /// Number of tests nextest reports as skipped (ignored) for this scope.
    #[must_use]
    #[inline]
    pub fn ignored_count(&self) -> u64 {
        u64::try_from(self.ignored.len()).unwrap_or(u64::MAX)
    }
}

/// Parse the currently runnable and ignored test inventory from
/// `cargo nextest list --message-format json`.
///
/// # Errors
///
/// Returns an error for missing or malformed suite or testcase data.
#[inline]
pub fn listed_test_inventory(nextest_list_json: &str) -> Result<TestInventory> {
    parse_test_inventory(&serde_json::from_str(nextest_list_json)?)
}

/// Require the native platform used by the Ubuntu docs-truth job (#1195).
/// Read the producer's nextest metadata, even when syncing on a different OS.
///
/// # Errors
///
/// Returns an error for a missing or incompatible platform, a cross-target
/// build, or an inconsistent inventory.
#[inline]
pub fn qualification_test_inventory(nextest_list_json: &str) -> Result<TestInventory> {
    let list: serde_json::Value = serde_json::from_str(nextest_list_json)?;
    let host = list
        .pointer("/rust-build-meta/platforms/host/platform/triple")
        .and_then(serde_json::Value::as_str);
    let targets = list
        .pointer("/rust-build-meta/platforms/targets")
        .and_then(serde_json::Value::as_array);
    if host != Some("x86_64-unknown-linux-gnu") || !targets.is_some_and(Vec::is_empty) {
        anyhow::bail!(
            "docs-truth requires a native Ubuntu x86_64-unknown-linux-gnu inventory (host: {}); \
             run `bash scripts/ci/qualification-receipt.sh` on Ubuntu",
            host.unwrap_or("unknown")
        );
    }
    let inventory = parse_test_inventory(&list)?;
    let total = inventory.runnable.len() + inventory.ignored.len();
    if list.get("test-count").and_then(serde_json::Value::as_u64) != Some(u64::try_from(total)?) {
        anyhow::bail!("qualification inventory test-count does not match its {total} test IDs");
    }
    Ok(inventory)
}

fn parse_test_inventory(parsed: &serde_json::Value) -> Result<TestInventory> {
    let mut inventory = TestInventory {
        runnable: BTreeSet::new(),
        ignored: BTreeSet::new(),
    };
    let Some(suites) = parsed.get("rust-suites").and_then(|s| s.as_object()) else {
        anyhow::bail!("missing nextest rust-suites");
    };
    for (suite, info) in suites {
        let Some(cases) = info.get("testcases").and_then(|c| c.as_object()) else {
            anyhow::bail!("missing nextest testcases for {suite}");
        };
        for (name, meta) in cases {
            let id = format!("{suite}::{name}");
            let ignored = meta
                .get("ignored")
                .and_then(serde_json::Value::as_bool)
                .ok_or_else(|| anyhow::anyhow!("missing or invalid ignored flag for {id}"))?;
            if ignored {
                inventory.ignored.insert(id);
            } else {
                inventory.runnable.insert(id);
            }
        }
    }
    Ok(inventory)
}

/// Currently runnable test inventory from `cargo nextest list
/// --message-format json`, as `binary::test` ids. Ignored tests are excluded.
///
/// # Errors
///
/// Returns an error for missing or malformed suite or testcase data.
#[inline]
pub fn listed_test_ids(nextest_list_json: &str) -> Result<BTreeSet<String>> {
    Ok(listed_test_inventory(nextest_list_json)?.runnable)
}

/// Validate that a receipt covers exactly the current qualification scope.
///
/// Returns `None` when the receipt's runnable test set equals the current
/// workspace inventory. A partial `-p <crate>` receipt, a receipt from a
/// different workspace scope, or a receipt predating added/removed tests all
/// produce an actionable error instead of certifying the wrong tests.
#[must_use]
#[inline]
pub fn qualification_scope_error(
    receipt_ids: &BTreeSet<String>,
    current: &TestInventory,
) -> Option<String> {
    if receipt_ids.is_empty() {
        return Some(
            "junit receipt has no runnable tests; run `bash scripts/ci/qualification-receipt.sh` on Ubuntu"
                .into(),
        );
    }
    if receipt_ids == &current.runnable {
        return None;
    }

    let missing = current.runnable.difference(receipt_ids).count();
    let unexpected = receipt_ids.difference(&current.runnable).count();
    let missing_examples = current
        .runnable
        .difference(receipt_ids)
        .take(3)
        .cloned()
        .collect::<Vec<_>>()
        .join(", ");
    let unexpected_examples = receipt_ids
        .difference(&current.runnable)
        .take(3)
        .cloned()
        .collect::<Vec<_>>()
        .join(", ");

    Some(format!(
        "junit receipt does not cover the current qualification scope: \
         {missing} missing and {unexpected} unexpected test(s)\n\
         missing examples: {missing_examples}\n\
         unexpected examples: {unexpected_examples}\n\
         regenerate the full-scope receipt with `bash scripts/ci/qualification-receipt.sh`"
    ))
}

/// Every file whose bytes define the tested candidate.
///
/// `source_only` roots contribute build inputs; fixture roots contribute all
/// bytes, including binary records and JSON schemas.
fn candidate_files() -> Result<Vec<PathBuf>> {
    fn collect(dir: &Path, paths: &mut Vec<PathBuf>, source_only: bool) -> Result<()> {
        for entry in fs::read_dir(dir)? {
            let entry = entry?;
            let path = entry.path();
            let file_type = entry.file_type()?;
            if file_type.is_dir() {
                if path.file_name().is_some_and(|name| name != "target") {
                    collect(&path, paths, source_only)?;
                }
            } else if file_type.is_file() && (!source_only || is_test_source_file(&path)) {
                paths.push(path);
            }
        }
        Ok(())
    }

    let root = repository_root();
    let mut paths = Vec::new();
    for name in TEST_SOURCE_ROOTS {
        let dir = root.join(name);
        if dir.is_dir() {
            collect(&dir, &mut paths, true)?;
        }
    }
    for name in TEST_FIXTURE_ROOTS {
        let dir = root.join(name);
        if dir.is_dir() {
            collect(&dir, &mut paths, false)?;
        }
    }
    for name in TEST_BUILD_INPUTS {
        let path = root.join(name);
        if path.is_file() {
            paths.push(path);
        }
    }
    Ok(paths)
}

/// Stable identity for the tested tree.
///
/// Hashes test source (`.rs`, `Cargo.toml`, and `Cargo.lock` under the source
/// roots), every material fixture under `fixtures/`, `test-data/`, and
/// `schemas/`, plus workspace manifests, toolchain/nextest/proptest/deny
/// configuration. Documentation and the test-status block itself are excluded,
/// so writing the block does not change the identity it records.
///
/// # Errors
///
/// Returns an error if a candidate input cannot be read.
#[inline]
pub fn candidate_identity() -> Result<String> {
    let root = repository_root();
    let paths = candidate_files()?;

    // Normalize separators before sorting so Windows and Unix hash the same
    // file order and relative names, not just the same bytes.
    let mut entries: Vec<(String, PathBuf)> = paths
        .into_iter()
        .map(|path| {
            let relative = path.strip_prefix(&root).unwrap_or(&path);
            (relative.to_string_lossy().replace('\\', "/"), path)
        })
        .collect();
    entries.sort_by(|left, right| left.0.cmp(&right.0));
    entries.dedup_by(|left, right| left.0 == right.0);

    let mut hasher = Sha256::new();
    for (relative, path) in entries {
        hash_candidate_entry(&mut hasher, &relative, fs::read(&path)?);
    }
    Ok(format!("{:x}", hasher.finalize()))
}

/// Hash one candidate input after path-appropriate text normalization.
fn hash_candidate_entry(hasher: &mut Sha256, relative: &str, bytes: Vec<u8>) {
    let bytes = normalize_candidate_bytes(relative, bytes);
    hasher.update(relative.as_bytes());
    hasher.update([0]);
    hasher.update(u64::try_from(bytes.len()).unwrap_or(u64::MAX).to_le_bytes());
    hasher.update(&bytes);
}

/// Normalize CRLF only for known text inputs; binary fixture bytes are hashed
/// exactly so records differing by `0D 0A` versus `0A` stay distinct.
fn normalize_candidate_bytes(relative: &str, bytes: Vec<u8>) -> Vec<u8> {
    if is_text_candidate_input(relative) {
        normalize_crlf(bytes)
    } else {
        bytes
    }
}

fn is_text_candidate_input(relative: &str) -> bool {
    matches!(
        Path::new(relative)
            .extension()
            .and_then(|ext| ext.to_str())
            .map(str::to_ascii_lowercase)
            .as_deref(),
        Some(
            "rs" | "toml"
                | "lock"
                | "json"
                | "jsonl"
                | "cpy"
                | "txt"
                | "md"
                | "yaml"
                | "yml"
                | "cbl"
                | "cob"
        )
    )
}

/// Normalize CRLF to LF so text candidate inputs are checkout-independent.
fn normalize_crlf(bytes: Vec<u8>) -> Vec<u8> {
    if !bytes.contains(&b'\r') {
        return bytes;
    }
    let mut normalized = Vec::with_capacity(bytes.len());
    let mut index = 0;
    while index < bytes.len() {
        if bytes[index] == b'\r' && bytes.get(index + 1) == Some(&b'\n') {
            normalized.push(b'\n');
            index += 2;
        } else {
            normalized.push(bytes[index]);
            index += 1;
        }
    }
    normalized
}

#[cfg(test)]
mod tests {
    use super::{
        candidate_files, candidate_identity, hash_candidate_entry, is_text_candidate_input,
        junit_counts, listed_test_ids, listed_test_inventory, newest_test_source_mtime,
        normalize_candidate_bytes, normalize_crlf, qualification_scope_error, receipt_test_ids,
        repository_root, stale_gate_report, stale_receipt_warning,
    };
    use sha2::{Digest as _, Sha256};
    use std::time::{Duration, SystemTime};

    #[test]
    fn stale_receipt_warning_fires_only_for_older_receipts() {
        let receipt = SystemTime::UNIX_EPOCH + Duration::from_secs(100);
        let older_source = SystemTime::UNIX_EPOCH + Duration::from_secs(50);
        let newer_source = SystemTime::UNIX_EPOCH + Duration::from_secs(150);
        assert!(
            stale_receipt_warning(receipt, older_source, "rerun").is_none(),
            "fresh receipt must not warn"
        );
        assert!(
            stale_receipt_warning(receipt, receipt, "rerun").is_none(),
            "same-time receipt must not warn"
        );
        let warning = stale_receipt_warning(receipt, newer_source, "rerun-cmd")
            .expect("stale receipt must warn");
        assert!(warning.contains("rerun-cmd"), "{warning}");
    }

    #[test]
    fn stale_gate_report_refuses_only_older_receipts() {
        let receipt = SystemTime::UNIX_EPOCH + Duration::from_secs(100);
        let older_source = SystemTime::UNIX_EPOCH + Duration::from_secs(50);
        let newer_source = SystemTime::UNIX_EPOCH + Duration::from_secs(150);
        assert!(
            stale_gate_report("junit.xml", "abc", receipt, older_source, "rerun", "sync").is_none(),
            "fresh receipt must pass the gate"
        );
        assert!(
            stale_gate_report("junit.xml", "abc", receipt, receipt, "rerun", "sync").is_none(),
            "same-time receipt must pass the gate"
        );
        let report = stale_gate_report(
            "junit.xml",
            "deadbeef",
            receipt,
            newer_source,
            "rerun-cmd",
            "sync-cmd",
        )
        .expect("stale receipt must fail the gate");
        for needle in ["stale", "junit.xml", "deadbeef", "rerun-cmd", "sync-cmd"] {
            assert!(
                report.contains(needle),
                "report must contain {needle}: {report}"
            );
        }
    }

    #[test]
    fn receipt_and_listed_test_ids_agree_on_runnable_set() {
        // #992: inventory comparison must skip ignored tests (present in
        // `nextest list`, absent from the junit receipt).
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<testsuites>
  <testsuite name="a" tests="2" failures="0" errors="0" skipped="0">
    <testcase classname="pkg::suite_a" name="one"/>
    <testcase classname="pkg::suite_a" name="two"/>
  </testsuite>
</testsuites>"#;
        let json = r#"{"rust-suites": {"pkg::suite_a": {"testcases": {"one": {"ignored": false}, "two": {"ignored": false}, "wip": {"ignored": true}}}}}"#;
        let receipt = receipt_test_ids(xml);
        let listed = listed_test_ids(json).expect("list parse must succeed");
        assert_eq!(receipt, listed);
    }

    #[test]
    fn listed_test_ids_detect_added_or_removed_tests() {
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<testsuites><testsuite name="a" tests="1" failures="0" errors="0" skipped="0">
<testcase classname="pkg::suite_a" name="one"/>
</testsuite></testsuites>"#;
        let json = r#"{"rust-suites": {"pkg::suite_a": {"testcases": {"one": {"ignored": false}, "two": {"ignored": false}}}}}"#;
        let receipt = receipt_test_ids(xml);
        let listed = listed_test_ids(json).expect("list parse must succeed");
        assert_ne!(receipt, listed, "added test must change the inventory");
    }

    #[test]
    fn junit_counts_reports_skipped_testcases() {
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<testsuites><testsuite name="a" tests="2" failures="0" errors="0">
<testcase classname="pkg::suite_a" name="one"/>
<testcase classname="pkg::suite_a" name="ignored"><skipped/></testcase>
</testsuite></testsuites>"#;
        let counts = junit_counts(xml).expect("synthetic junit must parse");
        assert_eq!(counts.passed, 1);
        assert_eq!(counts.skipped, 1);
        assert_eq!(counts.failed, 0);
    }

    #[test]
    fn junit_counts_falls_back_to_suite_attributes() {
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<testsuites><testsuite name="a" tests="3" failures="1" errors="0" skipped="1"/></testsuites>"#;
        let counts = junit_counts(xml).expect("suite-only junit must parse");
        assert_eq!(counts.passed, 1);
        assert_eq!(counts.failed, 1);
        assert_eq!(counts.skipped, 1);
    }

    #[test]
    fn qualification_scope_accepts_full_receipt_with_reported_skips() {
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<testsuites><testsuite name="a" tests="2">
<testcase classname="pkg::suite_a" name="one"/>
<testcase classname="pkg::suite_a" name="ignored"><skipped/></testcase>
</testsuite></testsuites>"#;
        let json = r#"{"rust-suites": {"pkg::suite_a": {"testcases": {"one": {"ignored": false}, "ignored": {"ignored": true}}}}}"#;
        let inventory = listed_test_inventory(json).expect("list parse must succeed");
        assert_eq!(inventory.ignored_count(), 1);
        assert!(
            qualification_scope_error(&receipt_test_ids(xml), &inventory).is_none(),
            "full receipt with a reported ignored test must match the runnable scope"
        );
    }

    #[test]
    fn qualification_scope_rejects_partial_receipt() {
        let xml = r#"<?xml version="1.0" encoding="UTF-8"?>
<testsuites><testsuite name="pkg::suite_a" tests="1">
<testcase classname="pkg::suite_a" name="one"/>
</testsuite></testsuites>"#;
        let json = r#"{"rust-suites": {"pkg::suite_a": {"testcases": {"one": {"ignored": false}, "two": {"ignored": false}}}}}"#;
        let inventory = listed_test_inventory(json).expect("list parse must succeed");
        let error = qualification_scope_error(&receipt_test_ids(xml), &inventory)
            .expect("partial receipt must be rejected");
        assert!(error.contains("1 missing"), "{error}");
        assert!(error.contains("pkg::suite_a::two"), "{error}");
        assert!(error.contains("qualification-receipt.sh"), "{error}");
    }

    #[test]
    fn candidate_identity_is_a_full_sha256() {
        let id = candidate_identity().expect("git candidate identity must resolve");
        assert!(id.len() == 64, "expected a full sha256 id, got {id}");
        assert!(id.chars().all(|c| c.is_ascii_hexdigit()), "{id}");
    }

    #[test]
    fn candidate_files_cover_fixtures_and_build_inputs() {
        let root = repository_root();
        let paths: Vec<String> = candidate_files()
            .expect("candidate input walk must succeed")
            .iter()
            .map(|path| {
                path.strip_prefix(&root)
                    .unwrap_or(path)
                    .to_string_lossy()
                    .replace('\\', "/")
            })
            .collect();
        for expected in [
            "fixtures/copybooks/simple.cpy",
            "fixtures/data/simple.bin",
            "test-data/fixed_test_data.bin",
            "schemas/resolved-manifest.json",
            "examples/kafka_pipeline/Cargo.lock",
            "Cargo.lock",
            ".config/nextest.toml",
            "proptest.toml",
            "deny.toml",
        ] {
            assert!(
                paths.iter().any(|path| path == expected),
                "candidate identity must cover {expected}"
            );
        }
        assert!(
            !paths.iter().any(|path| path == "docs/REPORT.md"),
            "documentation is not a test input"
        );
    }

    #[test]
    fn candidate_hash_normalizes_crlf() {
        assert_eq!(normalize_crlf(b"a\r\nb".to_vec()), b"a\nb");
        assert_eq!(normalize_crlf(b"a\rb".to_vec()), b"a\rb");
        assert_eq!(normalize_crlf(b"plain\n".to_vec()), b"plain\n");
    }

    #[test]
    fn candidate_hash_distinguishes_binary_records_but_normalizes_text() {
        assert_eq!(
            normalize_candidate_bytes("fixtures/data/record.bin", b"\r\n".to_vec()),
            b"\r\n"
        );
        assert_ne!(
            normalize_candidate_bytes("fixtures/data/record.bin", b"\r\n".to_vec()),
            normalize_candidate_bytes("fixtures/data/record.bin", b"\n".to_vec())
        );
        let mut crlf = Sha256::new();
        hash_candidate_entry(&mut crlf, "fixtures/data/record.bin", b"\r\n".to_vec());
        let mut lf = Sha256::new();
        hash_candidate_entry(&mut lf, "fixtures/data/record.bin", b"\n".to_vec());
        assert_ne!(crlf.finalize(), lf.finalize());

        assert_eq!(
            normalize_candidate_bytes("fixtures/copybooks/sample.cpy", b"a\r\nb".to_vec()),
            normalize_candidate_bytes("fixtures/copybooks/sample.cpy", b"a\nb".to_vec())
        );
        assert!(is_text_candidate_input(
            "schemas/interpretation-profile.json"
        ));
        assert!(!is_text_candidate_input("test-data/large_test_data.bin"));
        assert!(!is_text_candidate_input("test-data/test_filler_behavior"));
    }

    #[test]
    fn newest_test_source_mtime_sees_workspace_sources() {
        let newest = newest_test_source_mtime().expect("source walk must succeed in the workspace");
        assert!(
            newest > SystemTime::UNIX_EPOCH,
            "walk must find workspace sources"
        );
        assert!(
            newest <= SystemTime::now() + Duration::from_secs(5),
            "mtime cannot be in the future"
        );
    }
}
