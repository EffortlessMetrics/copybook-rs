// SPDX-License-Identifier: AGPL-3.0-or-later
use anyhow::{Context as _, Result, bail};
use copybook_core::support_matrix;
use sha2::Digest as _;
use std::{fs, path::Path};

/// Runnable test inventory captured with the archived qualification receipt.
const QUALIFICATION_INVENTORY: &str = "target/qualification/inventory.json";

/// Runnable test inventory from the archived qualification run.
///
/// The qualification script captures `cargo nextest list --message-format
/// json` immediately after the canonical run. Reading it here avoids building
/// test binaries while `xtask` itself is running (on Windows, `cargo nextest
/// list --workspace` would try to replace the running `xtask.exe`).
fn archived_test_inventory() -> Result<TestInventory> {
    let path = Path::new(QUALIFICATION_INVENTORY);
    let json = fs::read_to_string(path).with_context(|| {
        format!(
            "missing qualification inventory {}; run `{JUNIT_RECEIPT_COMMAND}` on Ubuntu",
            path.display()
        )
    })?;
    qualification_test_inventory(&json).context("parsing qualification inventory")
}
use xtask::publish::{PlanFormat, run_plan};
use xtask::{
    Counts, QUALIFICATION_RECEIPT, TestInventory, architecture, candidate_identity,
    newest_test_source_mtime, perf, qualification_scope_error, qualification_test_inventory,
    receipt_test_ids, stale_gate_report, stale_receipt_warning,
};

mod corpus;
mod docs_verify;
mod pr_insights;

fn main() -> Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let arg_refs = args
        .iter()
        .map(std::string::String::as_str)
        .collect::<Vec<_>>();

    match arg_refs.as_slice() {
        ["architecture", "check"] => architecture::run_check(),
        ["architecture", "report"] => architecture::run_report(false),
        ["architecture", "report", "--format", "json"] => architecture::run_report(true),
        ["architecture", "debt-generate"] => architecture::run_debt_generate(),
        ["docs", "sync-tests"] => sync(),
        ["docs", "verify-tests"] => verify(),
        ["docs", "verify-all"] => docs_verify::run(),
        ["docs", "verify-record-pipeline"] => docs_verify::verify_record_pipeline_command(),
        ["docs", "sync-record-pipeline"] => docs_verify::sync_record_pipeline_command(),
        ["docs", "verify-stable-errors"] => docs_verify::verify_stable_error_registry_command(),
        ["docs", "verify-scenario-ledger"] => docs_verify::verify_scenario_ledger_command(),
        ["advise", "sync-projection"] => docs_verify::sync_advise_projection_command(),
        ["explain", "sync-knowledge"] => docs_verify::sync_explain_knowledge_command(),
        ["docs", "verify-corpus"] => docs_verify::verify_corpus_command(),
        ["corpus", "receipt", rest @ ..] => corpus::run_receipt(rest),
        ["docs", "verify-support-matrix"] => verify_support_matrix(),
        ["docs", "freeze", "contracts"] => docs_verify::run_freeze_contract_checks(),
        ["docs", "contracts", "generate"] => docs_verify::run_contracts_command(),
        ["perf"] => perf::run(false, None),
        ["perf", "--enforce"] => perf::run(true, None),
        ["perf", "--out-dir", out_dir] => perf::run(false, Some(out_dir)),
        ["perf", "--enforce", "--out-dir", out_dir] => perf::run(true, Some(out_dir)),
        ["perf", "--summarize-last" | "--summarize"] => perf_summarize_last(),
        ["publish", "plan", rest @ ..] => publish_plan(rest),
        ["pr-insights"] => pr_insights::generate_summary(),
        _ => {
            usage();
            Ok(())
        }
    }
}

fn publish_plan(args: &[&str]) -> Result<()> {
    let mut format = PlanFormat::Plain;
    let mut check_only = false;

    let mut i = 0;
    while i < args.len() {
        match args[i] {
            "--check" => {
                check_only = true;
            }
            "--format" => {
                let Some(value) = args.get(i + 1) else {
                    bail!("Missing value for --format. Expected: plain or json.");
                };
                format = match *value {
                    "plain" => PlanFormat::Plain,
                    "json" => PlanFormat::Json,
                    other => {
                        bail!("Unknown format '{other}'. Expected: plain or json.");
                    }
                };
                i += 1;
            }
            other => {
                bail!(
                    "Unknown publish plan argument '{other}'. Expected: --check and optional --format <plain|json>."
                );
            }
        }
        i += 1;
    }

    run_plan(format, check_only)
}

fn usage() {
    eprintln!(
        "Usage: cargo run -p xtask -- [architecture|docs|perf|publish|pr-insights] <subcommand>\n\
         \n\
         architecture check                  Validate package roles, dependency direction, registry fields, and exact debt\n\
         architecture report                 Print the package ownership and dependency report\n\
         architecture report --format json   Print the report as JSON\n\
         architecture debt-generate          Explicitly regenerate the exact debt baseline\n\
         docs sync-tests                     Sync test status from the Ubuntu qualification archive\n\
         docs verify-tests                   Verify test status is in sync\n\
         docs verify-all                     Verify all source-of-truth documentation invariants\n\
         docs verify-record-pipeline         Verify fixed/RDW evidence registry anchors\n\
         docs sync-record-pipeline           Refresh the fixed/RDW evidence content digest\n\
         docs verify-stable-errors            Verify stable error taxonomy registry\n\
         docs verify-scenario-ledger          Verify scenario ledger anchors and row contract\n\
         docs freeze contracts               Verify freeze-sensitive contracts (strict, API surface contract guard)\n\
         docs contracts generate             Regenerate stable contract manifest baseline\n\
         docs verify-corpus                   Verify governed corpus manifest metadata and fingerprints
         corpus receipt --fixture <id> --out <path>   Write a payload-free local validation receipt
         docs verify-support-matrix          Verify support matrix registry -> docs\n\
         perf                                Run perf benchmark runner\n\
         perf --enforce                      Run perf with SLO enforcement\n\
         perf --out-dir <path>               Run perf with custom output directory\n\
         perf --summarize-last               Summarize latest perf.json with SLO comparison\n\
         publish plan [--format <plain|json>] [--check]  Print and validate the role-aware publish plan\n\
         pr-insights                         Generate PR insights report (nextest + perf)"
    );
}

fn block(c: &Counts, candidate: &str) -> String {
    let p = c.passed;
    let s = c.skipped;
    let candidate = &candidate[..candidate.len().min(16)];
    // Emit only fields the junit receipts actually prove and that are stable
    // across a fresh run. The receipt sha256 changes with every JUnit
    // timestamp/uuid, so it belongs in gate diagnostics, not this block.
    // Roundtrip/negative counts and leak absence have no receipt source (leak
    // absence is explicitly NOT_PROVEN, see #776), so they must not appear.
    format!(
        "**conformance:** {p}/{p}  \u{2022} **skipped:** {s}<br>\n\
         **candidate:** `sha256:{candidate}`<br>\n\
         _Source: CI receipts (nextest/junit). This block is updated automatically._"
    )
}

const TEST_STATUS_PATHS: [&str; 2] = ["README.md", "docs/REPORT.md"];

struct ReceiptEvidence {
    path: std::path::PathBuf,
    sha256: String,
    counts: Counts,
    candidate: String,
}

fn receipt_failure_error(counts: &Counts) -> Option<String> {
    (counts.failed > 0).then(|| {
        format!(
            "junit receipt reports {} failed test(s); qualification evidence must come from a clean full-scope run",
            counts.failed
        )
    })
}

/// Load the active receipt and refuse it unless it covers the current
/// workspace qualification scope and reports the current ignored-test count.
fn load_receipt_evidence() -> Result<ReceiptEvidence> {
    let path = Path::new(QUALIFICATION_RECEIPT).to_path_buf();
    let bytes = fs::read(&path).with_context(|| {
        format!("reading {QUALIFICATION_RECEIPT}; run `{JUNIT_RECEIPT_COMMAND}` on Ubuntu")
    })?;
    let sha256 = format!("{:x}", sha2::Sha256::digest(&bytes));
    let xml = String::from_utf8(bytes).context("reading junit receipt as UTF-8")?;
    let counts = xtask::junit_counts(&xml).context("parsing qualification junit")?;
    if let Some(error) = receipt_failure_error(&counts) {
        bail!("{error}");
    }
    let inventory = archived_test_inventory()?;
    let ids = receipt_test_ids(&xml);
    if let Some(error) = qualification_scope_error(&ids, &inventory) {
        bail!("{error}");
    }
    if counts.passed != u64::try_from(ids.len())? {
        bail!("junit receipt contains duplicate or unidentified runnable tests");
    }
    if counts.skipped != inventory.ignored_count() {
        bail!(
            "junit receipt reports {} skipped test(s) but the current scope has {} ignored test(s); \
             regenerate it with `bash scripts/ci/qualification-receipt.sh` \
             (nextest >= 0.9.143 with junit.report-skipped enabled)",
            counts.skipped,
            inventory.ignored_count()
        );
    }
    Ok(ReceiptEvidence {
        path,
        sha256,
        counts,
        candidate: candidate_identity()?,
    })
}

fn replace_in_file(path: &str, new_block: &str) -> Result<()> {
    let content = fs::read_to_string(path)?;

    // Find the TEST_STATUS section and replace it
    let re = regex::Regex::new(r"(?s)<!-- TEST_STATUS:BEGIN -->.*?<!-- TEST_STATUS:END -->")?;

    let replacement = format!("<!-- TEST_STATUS:BEGIN -->\n{new_block}\n<!-- TEST_STATUS:END -->");

    let new_content = re.replace(&content, replacement.as_str());
    fs::write(path, new_content.as_ref())?;

    Ok(())
}

fn sync() -> Result<()> {
    let evidence = load_receipt_evidence()?;
    let b = block(&evidence.counts, &evidence.candidate);

    // Only update files that carry the marker: the block was removed from the
    // README front page, and sync must not reintroduce it.
    for path in TEST_STATUS_PATHS {
        let content = fs::read_to_string(path)?;
        if content.contains("<!-- TEST_STATUS:BEGIN -->") {
            replace_in_file(path, &b)?;
        }
    }

    // Report whether the receipt may be stale (#992): a sync off an old
    // receipt would certify unexecuted tests.
    let receipt_mtime = fs::metadata(&evidence.path)?.modified()?;
    let newest_source = newest_test_source_mtime()?;
    println!(
        "\u{2713} Synced test status where the marker is present (receipt: {}; candidate: sha256:{})",
        evidence.path.display(),
        &evidence.candidate[..evidence.candidate.len().min(12)]
    );
    if let Some(warning) =
        stale_receipt_warning(receipt_mtime, newest_source, JUNIT_RECEIPT_COMMAND)
    {
        println!("{warning}");
    }
    Ok(())
}

/// Regenerates the archived `JUnit` receipt `docs verify-tests` reads.
const JUNIT_RECEIPT_COMMAND: &str = "bash scripts/ci/qualification-receipt.sh";

/// Rewrites the test-status blocks from the current `JUnit` receipt.
const TEST_STATUS_SYNC_COMMAND: &str = "cargo run -p xtask -- docs sync-tests";

/// Render the actionable failure report for an out-of-sync test-status block.
///
/// Prints the expected block plus the exact receipt identity and remedy
/// commands so a contributor never has to guess the hand-sync (#933).
fn test_status_mismatch_report(
    path: &str,
    expected: &str,
    receipt: &Path,
    receipt_sha256: &str,
) -> String {
    format!(
        "{path} test-status out of sync\n\
         expected block:\n\
         {expected}\n\
         receipt: {} (sha256:{receipt_sha256})\n\
         regenerate the receipt with:\n\
           {JUNIT_RECEIPT_COMMAND}\n\
         then sync the docs with:\n\
           {TEST_STATUS_SYNC_COMMAND}",
        receipt.display()
    )
}

fn verify() -> Result<()> {
    let evidence = load_receipt_evidence()?;
    let expected = block(&evidence.counts, &evidence.candidate);
    // #992: a gate must refuse a stale receipt even when its counts still
    // agree with the docs; only `sync-tests` may warn and continue.
    // The archived receipt is generated after the sources, so stale mtimes
    // mean it cannot certify the current tests.
    let receipt_mtime = fs::metadata(&evidence.path)?.modified()?;
    if let Some(report) = stale_gate_report(
        &evidence.path.display().to_string(),
        &evidence.sha256,
        receipt_mtime,
        newest_test_source_mtime()?,
        JUNIT_RECEIPT_COMMAND,
        TEST_STATUS_SYNC_COMMAND,
    ) {
        bail!("{report}");
    }

    for path in TEST_STATUS_PATHS {
        let content = fs::read_to_string(path)?;
        if !content.contains("<!-- TEST_STATUS:BEGIN -->") {
            continue;
        }
        if !content.contains(&expected) {
            bail!(
                "{}",
                test_status_mismatch_report(path, &expected, &evidence.path, &evidence.sha256)
            );
        }
    }

    println!("\u{2713} Test status is in sync");
    Ok(())
}

/// Expected status marker for a registry [`support_matrix::SupportStatus`].
///
/// The registry is authoritative for feature status (#656 Phase G); each
/// governed doc row renders one of these markers in its Status column.
fn status_marker(status: support_matrix::SupportStatus) -> &'static str {
    match status {
        support_matrix::SupportStatus::Supported => "✅",
        support_matrix::SupportStatus::Partial => "⚠️",
        support_matrix::SupportStatus::Planned => "🔄",
        support_matrix::SupportStatus::NotPlanned => "❌",
        // SupportStatus is non_exhaustive: unknown future variants map to a
        // marker no row carries, forcing an explicit verifier update.
        _ => "❓",
    }
}

/// True for Markdown table separator rows (`|---|---|`, with optional colons).
fn is_separator_line(line: &str) -> bool {
    let trimmed = line.trim();
    if !trimmed.starts_with('|') || !trimmed.ends_with('|') {
        return false;
    }
    let cells: Vec<&str> = trimmed
        .split('|')
        .map(str::trim)
        .filter(|cell| !cell.is_empty())
        .collect();
    !cells.is_empty()
        && cells.iter().all(|cell| {
            let inner = cell.trim_matches(':');
            inner.len() >= 3 && inner.chars().all(|c| c == '-')
        })
}

/// Split a Markdown table line into trimmed cells.
///
/// Returns `None` for non-table lines and separator rows (`|---|---|`).
/// Interior empty cells are dropped, so callers must only use the result on
/// dense tables (no `||` gaps); every governed support-matrix table is dense.
fn table_cells(line: &str) -> Option<Vec<String>> {
    let trimmed = line.trim();
    if !trimmed.starts_with('|') || !trimmed.ends_with('|') {
        return None;
    }
    let cells: Vec<String> = trimmed
        .split('|')
        .map(str::trim)
        .filter(|cell| !cell.is_empty())
        .map(str::to_owned)
        .collect();
    if cells.is_empty() {
        return None;
    }
    let is_separator = cells.iter().all(|cell| {
        let inner = cell.trim_matches(':');
        inner.len() >= 3 && inner.chars().all(|c| c == '-')
    });
    if is_separator { None } else { Some(cells) }
}

/// Verify registry features against the governed `Feature|Status` doc tables.
///
/// A table is governed when its header row has `Feature` and `Status` cells;
/// the Status column index is derived from that header. Each registry feature
/// must have exactly one governed body row carrying its `` (`id`) `` marker,
/// and that row's Status cell must contain the registry status marker.
///
/// Returns one error line per drifted feature (`missing:`, `duplicate:`, or
/// `status:` prefixed). Pure over the doc text so checker changes carry
/// accept/reject fixtures (unit tests at the bottom of this file).
fn verify_support_matrix_content(
    doc: &str,
    features: &[support_matrix::FeatureSupport],
) -> Vec<String> {
    // Collect (status column index, body rows) for every governed table.
    let mut governed: Vec<(usize, Vec<Vec<String>>)> = Vec::new();
    let mut current: Option<(usize, Vec<Vec<String>>)> = None;
    let flush = |current: &mut Option<(usize, Vec<Vec<String>>)>,
                 governed: &mut Vec<(usize, Vec<Vec<String>>)>| {
        if let Some(table) = current.take() {
            governed.push(table);
        }
    };
    for line in doc.lines() {
        // Separator rows (`|---|---|`) belong to the current table: skip them
        // without flushing, or the header's own separator would end the table
        // before any body row is collected.
        if is_separator_line(line) {
            continue;
        }
        let Some(cells) = table_cells(line) else {
            flush(&mut current, &mut governed);
            continue;
        };
        let header_status = cells
            .iter()
            .position(|cell| cell == "Status")
            .filter(|_| cells.iter().any(|cell| cell == "Feature"));
        if let Some(status_idx) = header_status {
            flush(&mut current, &mut governed);
            current = Some((status_idx, Vec::new()));
        } else if let Some((_, rows)) = current.as_mut() {
            rows.push(cells);
        }
        // Cells before any governed header are ignored.
    }
    flush(&mut current, &mut governed);

    let mut errors = Vec::new();
    for feature in features {
        let id =
            serde_plain::to_string(&feature.id).unwrap_or_else(|_| format!("{:?}", feature.id));
        let row_marker = format!("(`{id}`)");
        let mut matches: Vec<(usize, &[String])> = Vec::new();
        for (status_idx, rows) in &governed {
            for row in rows {
                if row.iter().any(|cell| cell.contains(&row_marker)) {
                    matches.push((*status_idx, row));
                }
            }
        }
        if matches.is_empty() {
            errors.push(format!(
                "missing: `{id}` is in the registry but has no governed row"
            ));
        } else if matches.len() > 1 {
            errors.push(format!(
                "duplicate: `{id}` has {} governed rows; keep exactly one",
                matches.len()
            ));
        } else {
            let (status_idx, row) = matches[0];
            let marker = status_marker(feature.status);
            let agrees = row
                .get(status_idx)
                .is_some_and(|cell| cell.contains(marker));
            if !agrees {
                errors.push(format!(
                    "status: `{id}`: registry says {:?} (expected marker {marker} in the Status column)",
                    feature.status
                ));
            }
        }
    }
    errors
}

fn verify_support_matrix() -> Result<()> {
    let doc_path = "docs/reference/COBOL_SUPPORT_MATRIX.md";
    let doc_content = fs::read_to_string(doc_path)?;

    let errors = verify_support_matrix_content(&doc_content, support_matrix::all_features());
    if !errors.is_empty() {
        bail!(
            "Support matrix drift detected!\n\
             The registry is authoritative for feature status (#656 Phase G).\n\
             These {doc_path} rows disagree:\n  - {}\n\n\
             Align the governed rows with the registry: exactly one row per \
             feature, with the Status column carrying the registry marker.",
            errors.join("\n  - ")
        );
    }

    println!(
        "\u{2713} Support matrix registry \u{2194} docs in sync ({} features verified)",
        support_matrix::all_features().len()
    );
    Ok(())
}

fn perf_summarize_last() -> Result<()> {
    // Try to find the latest perf.json, preferring scripts/bench/perf.json (canonical)
    let canonical = Path::new("scripts/bench/perf.json");
    let perf_path = if canonical.exists() {
        canonical.to_path_buf()
    } else {
        // Try to find the latest in target/benchmarks/
        let benchmarks_dir = Path::new("target/benchmarks");
        if !benchmarks_dir.exists() {
            bail!("No perf.json found. Run benchmarks first:\n  bash scripts/bench.sh");
        }

        // Find the most recent timestamp directory
        let mut dirs: Vec<_> = fs::read_dir(benchmarks_dir)?
            .filter_map(Result::ok)
            .filter(|e| e.path().is_dir())
            .collect();

        if dirs.is_empty() {
            bail!("No benchmark runs found in target/benchmarks/");
        }

        // Sort by name (which should be timestamps)
        dirs.sort_by_key(std::fs::DirEntry::path);

        // Try to find perf.json in the latest directory
        let Some(latest_entry) = dirs.last() else {
            anyhow::bail!(
                "No benchmark receipt directories found under {}",
                benchmarks_dir.display()
            )
        };
        let latest_dir = &latest_entry.path();
        let latest_perf = latest_dir.join("perf.json");

        if !latest_perf.exists() {
            bail!(
                "No perf.json found in latest benchmark run: {}",
                latest_dir.display()
            );
        }

        latest_perf
    };

    // Parse the JSON using pure function
    let json_content = fs::read_to_string(perf_path)?;
    let snapshot = perf::parse_perf_receipt(&json_content)?;

    // Evaluate SLO compliance
    let status = perf::evaluate_slo(&snapshot);

    // Emit formatted summary
    let summary = perf::format_slo_summary(&snapshot, &status);
    println!("{summary}");

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use copybook_core::support_matrix::{FeatureId, FeatureSupport, SupportStatus};

    const HEADER: &str = "| Feature | Status | Test Evidence | Notes |\n|---------|--------|---------------|-------|\n";

    fn feature(id: FeatureId, status: SupportStatus) -> FeatureSupport {
        FeatureSupport {
            id,
            name: "fixture",
            description: "fixture",
            status,
            doc_ref: None,
        }
    }

    fn check(doc: &str, id: FeatureId, status: SupportStatus) -> Vec<String> {
        verify_support_matrix_content(doc, std::slice::from_ref(&feature(id, status)))
    }

    #[test]
    fn status_marker_mapping() {
        assert_eq!(status_marker(SupportStatus::Supported), "✅");
        assert_eq!(status_marker(SupportStatus::Partial), "⚠️");
        assert_eq!(status_marker(SupportStatus::Planned), "🔄");
        assert_eq!(status_marker(SupportStatus::NotPlanned), "❌");
    }

    #[test]
    fn mismatch_report_carries_expected_block_receipt_and_remedy() {
        let report = test_status_mismatch_report(
            "docs/REPORT.md",
            "**conformance:** 9045/9045",
            Path::new("target/nextest/ci/junit.xml"),
            "deadbeef",
        );
        for needle in [
            "docs/REPORT.md",
            "**conformance:** 9045/9045",
            "target/nextest/ci/junit.xml",
            "deadbeef",
            "scripts/ci/qualification-receipt.sh",
            "cargo run -p xtask -- docs sync-tests",
        ] {
            assert!(
                report.contains(needle),
                "mismatch report must contain {needle}"
            );
        }
    }

    #[test]
    fn test_status_block_carries_candidate_identity() {
        let counts = Counts {
            passed: 9447,
            failed: 0,
            skipped: 6,
        };
        let block = block(&counts, "c2d2f97012cd92b33e321401e51940df047590e7");
        for needle in [
            "**conformance:** 9447/9447",
            "**skipped:** 6",
            "sha256:c2d2f97012cd92b3",
        ] {
            assert!(
                block.contains(needle),
                "block must contain {needle}: {block}"
            );
        }
        assert!(
            !block.contains("**receipt:**"),
            "receipt identity must not enter the reproducible docs block"
        );
    }

    #[test]
    fn accept_supported_row() {
        let doc =
            format!("{HEADER}| Edited PIC (`edited-pic`) | ✅ Fully Supported | `e1.rs` | masks |");
        assert!(
            check(&doc, FeatureId::EditedPic, SupportStatus::Supported).is_empty(),
            "matching Status marker must verify"
        );
    }

    #[test]
    fn accept_partial_row_with_emoji_in_notes() {
        // Notes-column emoji must not disturb the Status-column agreement.
        let doc = format!(
            "{HEADER}| Nested ODO (`nested-odo`) | ⚠️ Partially Supported (O1-O4) | `o1.rs` | O1-O4✅ supported; O5-O6🚫 rejected |"
        );
        assert!(
            check(&doc, FeatureId::NestedOdo, SupportStatus::Partial).is_empty(),
            "notes emoji must not break Partial agreement"
        );
    }

    #[test]
    fn reject_supported_registry_change_masked_by_notes_emoji() {
        // Devin review on #896: flipping the registry to Supported while the
        // row still renders ⚠️ must fail even though the notes contain ✅.
        let doc = format!(
            "{HEADER}| Nested ODO (`nested-odo`) | ⚠️ Partially Supported (O1-O4) | `o1.rs` | O1-O4✅ supported; O5-O6🚫 rejected |"
        );
        let errors = check(&doc, FeatureId::NestedOdo, SupportStatus::Supported);
        assert_eq!(errors.len(), 1, "expected one status error, got {errors:?}");
        assert!(
            errors[0].starts_with("status:"),
            "expected a status error, got {:?}",
            errors[0]
        );
    }

    #[test]
    fn reject_marker_only_in_evidence_column() {
        // The expected marker in Evidence (not Status) is still drift.
        let doc = format!(
            "{HEADER}| ODO (`occurs-depending`) | ✅ Fully Supported | ⚠️ tail-only run `odo.rs` | driver checks |"
        );
        let errors = check(&doc, FeatureId::OccursDepending, SupportStatus::Partial);
        assert_eq!(
            errors.len(),
            1,
            "evidence-column marker must not satisfy the Status check, got {errors:?}"
        );
        assert!(errors[0].starts_with("status:"));
    }

    #[test]
    fn reject_mismatched_marker() {
        let doc = format!(
            "{HEADER}| SIGN SEPARATE (`sign-separate`) | ✅ Fully Supported | `s.rs` | unconditional |"
        );
        let errors = check(&doc, FeatureId::SignSeparate, SupportStatus::Partial);
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert!(errors[0].starts_with("status:"));
    }

    #[test]
    fn reject_missing_row() {
        let doc = format!("{HEADER}| Unrelated | ✅ Supported | `u.rs` | - |");
        let errors = check(&doc, FeatureId::Level88Conditions, SupportStatus::Supported);
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert!(errors[0].starts_with("missing:"));
    }

    #[test]
    fn reject_duplicate_rows() {
        let doc = format!(
            "{HEADER}| Level-88 (`level-88`) | ✅ Fully Supported | `a.rs` | - |\n| Level-88 bis (`level-88`) | ✅ Fully Supported | `b.rs` | - |"
        );
        let errors = check(&doc, FeatureId::Level88Conditions, SupportStatus::Supported);
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert!(errors[0].starts_with("duplicate:"));
    }

    #[test]
    fn ignores_ungoverned_tables() {
        // An id row in a table without a Feature|Status header is not governed.
        let doc = "| Scenario | Detail |\n|---|---|\n| Nested (`nested-odo`) | ✅ |\n";
        let errors = check(doc, FeatureId::NestedOdo, SupportStatus::Supported);
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert!(errors[0].starts_with("missing:"));
    }

    #[test]
    fn duplicate_across_governed_tables_is_rejected() {
        let row = "| Nested ODO (`nested-odo`) | ⚠️ Partial | `o.rs` | - |";
        let doc = format!("{HEADER}{row}\n\nSome prose.\n\n{HEADER}{row}");
        let errors = check(&doc, FeatureId::NestedOdo, SupportStatus::Partial);
        assert_eq!(errors.len(), 1, "got {errors:?}");
        assert!(errors[0].starts_with("duplicate:"));
    }

    #[test]
    fn receipts_with_failed_tests_are_rejected() {
        let clean = Counts {
            passed: 1,
            failed: 0,
            skipped: 0,
        };
        assert!(receipt_failure_error(&clean).is_none());
        let failed = Counts {
            passed: 1,
            failed: 1,
            skipped: 0,
        };
        let error = receipt_failure_error(&failed).expect("failed receipt must be rejected");
        assert!(error.contains("1 failed test"), "{error}");
    }
}
