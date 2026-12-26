// SPDX-License-Identifier: AGPL-3.0-or-later
//! Tests for xtask automation tool: task discovery, argument parsing,
//! help text, SLO evaluation, and perf receipt handling.

#![allow(clippy::expect_used)]
#![allow(clippy::unwrap_used)]
#![allow(clippy::float_cmp)]

use copybook_bench::{
    COMP3_CI_FLOOR_MIBPS as COMP3_SLO_MIBPS, DISPLAY_FLOOR_MIBPS as DISPLAY_SLO_MIBPS,
};
use xtask::perf::{PerfSnapshot, SloStatus, evaluate_slo, format_slo_summary, parse_perf_receipt};
/// Helper to get the xtask binary path via the non-deprecated macro.
fn xtask_bin() -> std::path::PathBuf {
    assert_cmd::cargo::cargo_bin!("xtask").to_path_buf()
}

// ====================================================================
// Task discovery and listing
// ====================================================================

/// The xtask binary exists and can be located via cargo.
#[test]
fn xtask_binary_exists() {
    let bin = xtask_bin();
    assert!(bin.exists(), "xtask binary not found at {}", bin.display());
}

/// Running xtask with no arguments prints usage and exits successfully.
#[test]
fn no_args_prints_usage_and_succeeds() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");

    // No-args should succeed (exit 0) and print usage to stderr
    assert!(output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("Usage:"),
        "expected usage text, got: {stderr}"
    );
}

/// Usage text lists all known subcommands.
#[test]
fn usage_lists_docs_sync_tests() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("docs sync-tests"));
}

#[test]
fn usage_lists_docs_verify_tests() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("docs verify-tests"));
}

#[test]
fn usage_lists_docs_verify_support_matrix() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("docs verify-support-matrix"));
}

#[test]
fn usage_lists_docs_verify_record_pipeline() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("docs verify-record-pipeline"));
}

#[test]
fn usage_lists_docs_verify_stable_errors() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("docs verify-stable-errors"));
}

#[test]
fn usage_lists_docs_contracts_generate() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("docs contracts generate"));
}

#[test]
fn usage_lists_perf() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("perf "));
}

#[test]
fn usage_lists_perf_enforce() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("perf --enforce"));
}

#[test]
fn usage_lists_perf_summarize_last() {
    let output = std::process::Command::new(xtask_bin())
        .output()
        .expect("failed to run xtask");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("perf --summarize-last"));
}

// ====================================================================
// Valid task name parsing (via binary invocation)
// ====================================================================

/// Unknown subcommand does not panic — exits cleanly with usage.
#[test]
fn unknown_subcommand_no_panic() {
    let output = std::process::Command::new(xtask_bin())
        .args(["not-a-real-subcommand"])
        .output()
        .expect("failed to run xtask");

    // Should succeed (prints usage) — not crash
    assert!(output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("Usage:"));
}

/// Unknown nested subcommand does not panic.
#[test]
fn unknown_nested_subcommand_no_panic() {
    let output = std::process::Command::new(xtask_bin())
        .args(["docs", "not-a-real-subcommand"])
        .output()
        .expect("failed to run xtask");

    assert!(output.status.success());
}

/// Empty string argument does not panic.
#[test]
fn empty_arg_no_panic() {
    let output = std::process::Command::new(xtask_bin())
        .args([""])
        .output()
        .expect("failed to run xtask");

    assert!(output.status.success());
}

/// Multiple unknown arguments do not panic.
#[test]
fn multiple_unknown_args_no_panic() {
    let output = std::process::Command::new(xtask_bin())
        .args(["foo", "bar", "baz", "--quux"])
        .output()
        .expect("failed to run xtask");

    assert!(output.status.success());
}

// Exercise the real sync and verification commands in an isolated checkout.
const JUNIT: &str =
    r#"<testsuites><testsuite><testcase classname="example" name="one"/></testsuite></testsuites>"#;

fn native_inventory() -> serde_json::Value {
    serde_json::json!({
        "rust-build-meta": {"platforms": {
            "host": {"platform": {"triple": "x86_64-unknown-linux-gnu"}},
            "targets": []
        }},
        "test-count": 1,
        "rust-suites": {"example": {"testcases": {"one": {"ignored": false}}}}
    })
}

fn check_docs_archive(
    xml: Option<&str>,
    inventory: Option<&str>,
    error: Option<&str>,
) -> anyhow::Result<()> {
    use std::{fs, process::Command};

    let temp = tempfile::tempdir()?;
    let root = temp.path();
    let archive = root.join("target/qualification");
    let report = root.join("docs/REPORT.md");
    fs::create_dir_all(&archive)?;
    fs::create_dir_all(root.join("docs"))?;
    fs::write(root.join("README.md"), "No test status here")?;
    let unsynced = "<!-- TEST_STATUS:BEGIN -->\n<!-- TEST_STATUS:END -->";
    fs::write(&report, unsynced)?;
    if let Some(xml) = xml {
        fs::write(archive.join("junit.xml"), xml)?;
    } else {
        // A matching diagnostic receipt must never replace a missing archive.
        fs::create_dir_all(root.join("target/nextest/ci"))?;
        fs::write(root.join("target/nextest/ci/junit.xml"), JUNIT)?;
    }
    if let Some(inventory) = inventory {
        fs::write(archive.join("inventory.json"), inventory)?;
    }
    for action in ["sync-tests", "verify-tests"] {
        let output = Command::new(xtask_bin())
            .current_dir(root)
            .args(["docs", action])
            .output()?;
        let stderr = String::from_utf8_lossy(&output.stderr);
        if let Some(reason) = error {
            assert!(
                !output.status.success(),
                "{action} should fail with {reason}"
            );
            assert!(stderr.contains(reason), "{action}: {stderr}");
            assert_eq!(fs::read_to_string(&report)?, unsynced);
        } else {
            assert!(output.status.success(), "{action}: {stderr}");
            assert!(fs::read_to_string(&report)?.contains("**conformance:** 1/1"));
        }
    }
    Ok(())
}

#[test]
fn docs_commands_check_platform_even_when_test_ids_match() -> anyhow::Result<()> {
    use serde_json::json;
    let native = native_inventory();
    check_docs_archive(Some(JUNIT), Some(&native.to_string()), None)?;
    let windows = "x86_64-pc-windows-msvc";
    for (pointer, value) in [
        (
            "/rust-build-meta/platforms/host/platform/triple",
            json!(windows),
        ),
        (
            "/rust-build-meta/platforms/targets",
            json!([{"platform": {"triple": windows}}]),
        ),
        ("/rust-build-meta", json!(null)),
    ] {
        let mut changed = native.clone();
        *changed.pointer_mut(pointer).expect("valid fixture path") = value;
        check_docs_archive(Some(JUNIT), Some(&changed.to_string()), Some("Ubuntu"))?;
    }
    Ok(())
}

#[test]
fn docs_commands_reject_invalid_archives_before_writing() -> anyhow::Result<()> {
    use serde_json::json;
    let mut empty = native_inventory();
    empty["rust-suites"] = json!({});
    empty["test-count"] = json!(0);
    check_docs_archive(
        Some(r#"<testsuites tests="0"/>"#),
        Some(&empty.to_string()),
        Some("no runnable tests"),
    )?;
    check_docs_archive(Some(JUNIT), None, Some("missing qualification inventory"))?;
    check_docs_archive(
        Some(JUNIT),
        Some("{"),
        Some("parsing qualification inventory"),
    )?;
    let native = native_inventory().to_string();
    check_docs_archive(None, Some(&native), Some("target/qualification/junit.xml"))?;
    for (xml, reason) in [
        ("<testsuites>".to_owned(), "parsing qualification junit"),
        (
            JUNIT.replace("/>", "><failure/></testcase>"),
            "1 failed test",
        ),
        (
            JUNIT.replace("/>", r#"/><testcase classname="example" name="one"/>"#),
            "duplicate or unidentified",
        ),
        (JUNIT.replace("one", "other"), "1 missing and 1 unexpected"),
    ] {
        check_docs_archive(Some(&xml), Some(&native), Some(reason))?;
    }
    Ok(())
}

/// `docs verify-scenario-ledger` records that it performs inventory
/// validation, not test execution (#981).
#[test]
fn scenario_ledger_verify_states_inventory_only() {
    let output = std::process::Command::new(xtask_bin())
        .args(["docs", "verify-scenario-ledger"])
        .output()
        .expect("failed to run xtask");

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("scenario ledger verified"));
    assert!(
        stdout.contains("inventory validation only"),
        "verify output must record the inventory-vs-execution distinction, got: {stdout}"
    );
}

// ====================================================================
// Perf receipt parsing — flat format
// ====================================================================

#[test]
fn parse_flat_receipt_ok() {
    let json = r#"{"display_mibps": 205.0, "comp3_mibps": 58.0}"#;
    let snap = parse_perf_receipt(json).unwrap();
    assert_eq!(snap.display_mibps, 205.0);
    assert_eq!(snap.comp3_mibps, 58.0);
}

#[test]
fn parse_nested_receipt_ok() {
    let json = r#"{"summary": {"display_mibps": 100.0, "comp3_mibps": 50.0}}"#;
    let snap = parse_perf_receipt(json).unwrap();
    assert_eq!(snap.display_mibps, 100.0);
    assert_eq!(snap.comp3_mibps, 50.0);
}

/// Flat keys win over nested (flat is tried first).
#[test]
fn parse_receipt_flat_takes_precedence() {
    let json = r#"{"display_mibps": 300.0, "comp3_mibps": 70.0, "summary": {"display_mibps": 100.0, "comp3_mibps": 20.0}}"#;
    let snap = parse_perf_receipt(json).unwrap();
    assert_eq!(snap.display_mibps, 300.0);
    assert_eq!(snap.comp3_mibps, 70.0);
}

#[test]
fn parse_receipt_missing_display_errs() {
    let json = r#"{"comp3_mibps": 58.0}"#;
    assert!(parse_perf_receipt(json).is_err());
}

#[test]
fn parse_receipt_missing_comp3_errs() {
    let json = r#"{"display_mibps": 200.0}"#;
    assert!(parse_perf_receipt(json).is_err());
}

#[test]
fn parse_receipt_malformed_json_errs() {
    assert!(parse_perf_receipt("{invalid").is_err());
}

#[test]
fn parse_receipt_empty_string_errs() {
    assert!(parse_perf_receipt("").is_err());
}

#[test]
fn parse_receipt_negative_display_errs() {
    let json = r#"{"display_mibps": -1.0, "comp3_mibps": 50.0}"#;
    assert!(parse_perf_receipt(json).is_err());
}

#[test]
fn parse_receipt_negative_comp3_errs() {
    let json = r#"{"display_mibps": 100.0, "comp3_mibps": -1.0}"#;
    assert!(parse_perf_receipt(json).is_err());
}

#[test]
fn parse_receipt_zero_values_ok() {
    let json = r#"{"display_mibps": 0.0, "comp3_mibps": 0.0}"#;
    let snap = parse_perf_receipt(json).unwrap();
    assert_eq!(snap.display_mibps, 0.0);
    assert_eq!(snap.comp3_mibps, 0.0);
}

// ====================================================================
// SLO evaluation
// ====================================================================

#[test]
fn slo_pass_when_both_above_threshold() {
    let snap = PerfSnapshot {
        display_mibps: DISPLAY_SLO_MIBPS + 10.0,
        comp3_mibps: COMP3_SLO_MIBPS + 10.0,
    };
    assert_eq!(evaluate_slo(&snap), SloStatus::Pass);
}

#[test]
fn slo_pass_at_exact_threshold() {
    let snap = PerfSnapshot {
        display_mibps: DISPLAY_SLO_MIBPS,
        comp3_mibps: COMP3_SLO_MIBPS,
    };
    assert_eq!(evaluate_slo(&snap), SloStatus::Pass);
}

#[test]
fn slo_fail_when_display_below() {
    let snap = PerfSnapshot {
        display_mibps: DISPLAY_SLO_MIBPS - 1.0,
        comp3_mibps: COMP3_SLO_MIBPS + 10.0,
    };
    assert!(matches!(evaluate_slo(&snap), SloStatus::Fail { .. }));
}

#[test]
fn slo_fail_when_comp3_below() {
    let snap = PerfSnapshot {
        display_mibps: DISPLAY_SLO_MIBPS + 10.0,
        comp3_mibps: COMP3_SLO_MIBPS - 1.0,
    };
    assert!(matches!(evaluate_slo(&snap), SloStatus::Fail { .. }));
}

#[test]
fn slo_fail_when_both_below() {
    let snap = PerfSnapshot {
        display_mibps: 10.0,
        comp3_mibps: 5.0,
    };
    assert!(matches!(evaluate_slo(&snap), SloStatus::Fail { .. }));
}

#[test]
fn slo_fail_returns_negative_deltas() {
    let snap = PerfSnapshot {
        display_mibps: DISPLAY_SLO_MIBPS / 2.0,
        comp3_mibps: COMP3_SLO_MIBPS / 2.0,
    };
    match evaluate_slo(&snap) {
        SloStatus::Fail {
            display_delta_pct,
            comp3_delta_pct,
        } => {
            assert!(display_delta_pct < 0.0);
            assert!(comp3_delta_pct < 0.0);
        }
        SloStatus::Pass => panic!("expected Fail"),
    }
}

// ====================================================================
// SLO summary formatting
// ====================================================================

#[test]
fn format_summary_pass_contains_checkmark() {
    let snap = PerfSnapshot {
        display_mibps: 200.0,
        comp3_mibps: 60.0,
    };
    let status = evaluate_slo(&snap);
    let summary = format_slo_summary(&snap, &status);
    assert!(summary.contains("✓"));
}

#[test]
fn format_summary_fail_contains_warning() {
    let snap = PerfSnapshot {
        display_mibps: 10.0,
        comp3_mibps: 5.0,
    };
    let status = evaluate_slo(&snap);
    let summary = format_slo_summary(&snap, &status);
    assert!(summary.contains("⚠"));
}

#[test]
fn format_summary_contains_slo_thresholds() {
    let snap = PerfSnapshot {
        display_mibps: 100.0,
        comp3_mibps: 50.0,
    };
    let status = evaluate_slo(&snap);
    let summary = format_slo_summary(&snap, &status);
    assert!(summary.contains(&format!("{DISPLAY_SLO_MIBPS}")));
    assert!(summary.contains(&format!("{COMP3_SLO_MIBPS}")));
}

#[test]
fn format_summary_shows_positive_delta_with_plus() {
    let snap = PerfSnapshot {
        display_mibps: 200.0,
        comp3_mibps: 80.0,
    };
    let status = evaluate_slo(&snap);
    let summary = format_slo_summary(&snap, &status);
    assert!(summary.contains('+'));
}

// ====================================================================
// SLO constants are reasonable
// ====================================================================

#[test]
#[allow(clippy::assertions_on_constants)]
fn display_slo_is_positive() {
    assert!(DISPLAY_SLO_MIBPS > 0.0);
}

#[test]
#[allow(clippy::assertions_on_constants)]
fn comp3_slo_is_positive() {
    assert!(COMP3_SLO_MIBPS > 0.0);
}

#[test]
#[allow(clippy::assertions_on_constants)]
fn display_slo_greater_than_comp3() {
    assert!(DISPLAY_SLO_MIBPS > COMP3_SLO_MIBPS);
}

// ====================================================================
// PerfSnapshot equality
// ====================================================================

#[test]
fn perf_snapshot_eq() {
    let a = PerfSnapshot {
        display_mibps: 100.0,
        comp3_mibps: 50.0,
    };
    let b = PerfSnapshot {
        display_mibps: 100.0,
        comp3_mibps: 50.0,
    };
    assert_eq!(a, b);
}

#[test]
fn perf_snapshot_ne() {
    let a = PerfSnapshot {
        display_mibps: 100.0,
        comp3_mibps: 50.0,
    };
    let b = PerfSnapshot {
        display_mibps: 100.0,
        comp3_mibps: 60.0,
    };
    assert_ne!(a, b);
}

#[test]
fn perf_snapshot_clone() {
    let a = PerfSnapshot {
        display_mibps: 42.0,
        comp3_mibps: 24.0,
    };
    let b = a.clone();
    assert_eq!(a, b);
}

#[test]
fn perf_snapshot_debug() {
    let snap = PerfSnapshot {
        display_mibps: 100.0,
        comp3_mibps: 50.0,
    };
    let dbg = format!("{snap:?}");
    assert!(dbg.contains("PerfSnapshot"));
    assert!(dbg.contains("100"));
}

#[test]
fn slo_status_debug() {
    let pass = SloStatus::Pass;
    assert!(format!("{pass:?}").contains("Pass"));

    let fail = SloStatus::Fail {
        display_delta_pct: -10.0,
        comp3_delta_pct: -5.0,
    };
    assert!(format!("{fail:?}").contains("Fail"));
}

// ====================================================================
// perf --summarize-last with missing receipt
// ====================================================================

#[test]
fn summarize_last_fails_when_no_receipt_exists() {
    let temp = tempfile::TempDir::new().unwrap();
    let output = std::process::Command::new(xtask_bin())
        .args(["perf", "--summarize-last"])
        .current_dir(temp.path())
        .output()
        .expect("failed to run xtask");

    // Should fail because no perf.json exists
    assert!(!output.status.success());
}

// ====================================================================
// `just preflight` aggregator coverage
// ====================================================================

/// Every xtask sync --check mode must be reachable from `just preflight`
/// so contributors get the full check-mode lane in one local command.
#[test]
fn preflight_recipe_covers_every_check_mode() {
    let justfile = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../justfile");
    let raw = std::fs::read_to_string(&justfile).expect("failed to read workspace justfile");
    // Windows checkouts use CRLF; normalize so recipe parsing is identical
    // on every platform.
    let source = raw.replace("\r\n", "\n");
    let preflight = source
        .split("\npreflight:\n")
        .nth(1)
        .expect("justfile must define a preflight recipe");
    // Bound the recipe body at the next top-level recipe (a line starting
    // at column zero that is not a comment, blank, or indented command).
    let mut body = String::new();
    for line in preflight.lines() {
        if !body.is_empty()
            && !line.starts_with(char::is_whitespace)
            && !line.trim().is_empty()
            && !line.trim_start().starts_with('#')
        {
            break;
        }
        body.push_str(line);
        body.push('\n');
    }
    for check in [
        "docs verify-all",
        "architecture check",
        "docs freeze contracts",
        "publish plan --check",
    ] {
        assert!(
            body.contains(check),
            "just preflight must run `xtask {check}`"
        );
    }
}

/// A static-only `just preflight` must name exactly what execution
/// evidence it has not established (#992): a green preflight is not
/// test-execution proof.
#[test]
fn preflight_recipe_names_unestablished_execution_evidence() {
    let justfile = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../justfile");
    let raw = std::fs::read_to_string(&justfile).expect("failed to read workspace justfile");
    let source = raw.replace("\r\n", "\n");
    let preflight = source
        .split("\npreflight:\n")
        .nth(1)
        .expect("justfile must define a preflight recipe");
    assert!(
        preflight.contains("static-only"),
        "preflight must declare its static-only scope"
    );
    assert!(
        preflight.contains("no test-execution evidence"),
        "preflight must state it establishes no test-execution evidence"
    );
    assert!(
        preflight.contains("cargo nextest run"),
        "preflight must name the command that produces test-execution evidence"
    );
}

/// `just preflight` must report every independent failure in one run
/// instead of stopping at the first (#992).
#[test]
fn preflight_recipe_aggregates_failures() {
    let justfile = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../justfile");
    let raw = std::fs::read_to_string(&justfile).expect("failed to read workspace justfile");
    let source = raw.replace("\r\n", "\n");
    let preflight = source
        .split("\npreflight:\n")
        .nth(1)
        .expect("justfile must define a preflight recipe");
    assert!(
        preflight.contains("failures+=("),
        "preflight must collect failures instead of stopping at the first"
    );
    assert!(
        preflight.contains("exit 1"),
        "preflight must exit nonzero when any step fails"
    );
}

/// The pinned toolchain keeps `cargo fmt` identical locally and in CI.
#[test]
fn toolchain_pin_matches_fmt_policy() {
    let pin = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../rust-toolchain.toml");
    let source = std::fs::read_to_string(&pin).expect("failed to read rust-toolchain.toml");
    assert!(
        source.contains("channel = \"1.98\""),
        "rust-toolchain.toml must pin channel 1.98, got:\n{source}"
    );
}
