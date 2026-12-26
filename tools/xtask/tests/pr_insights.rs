// SPDX-License-Identifier: AGPL-3.0-or-later
//! Exercise the same comment and step summary produced by pr-insights.yml.

use anyhow::Result;
use std::{fs, process::Command};

const CHECKOUT: &str = "0123456789abcdef0123456789abcdef01234567";

fn report(receipt: Option<&str>, sha: Option<&str>, with_tests: bool) -> Result<String> {
    let workspace = tempfile::tempdir()?;
    let root = workspace.path();
    if let Some(json) = receipt {
        fs::create_dir_all(root.join("scripts/bench"))?;
        fs::write(root.join("scripts/bench/perf.json"), json)?;
    }
    if with_tests {
        fs::create_dir_all(root.join("target/nextest/ci"))?;
        fs::write(
            root.join("target/nextest/ci/junit.xml"),
            r#"<testsuite tests="5" failures="1" skipped="2"/>"#,
        )?;
    }
    let summary = root.join("summary.md");
    fs::write(&summary, "Earlier step\n")?;
    let mut command = Command::new(assert_cmd::cargo::cargo_bin!("xtask"));
    command
        .arg("pr-insights")
        .current_dir(root)
        .env("GITHUB_STEP_SUMMARY", &summary)
        .env_remove("GITHUB_SHA");
    if let Some(sha) = sha {
        command.env("GITHUB_SHA", sha);
    }
    assert!(command.status()?.success());
    let comment = fs::read_to_string(root.join("pr_comment.md"))?;
    assert_eq!(
        fs::read_to_string(summary)?,
        format!("Earlier step\n{comment}")
    );
    assert!(comment.contains("DevEx Automated PR Insights"));
    for claim in ["Performance Delta", "MiB/s", "All SLOs met", "SLOs not met"] {
        assert!(!comment.contains(claim), "{comment}");
    }
    assert!(comment.contains("No verified performance measurements"));
    Ok(comment)
}

fn legacy_receipt(commit: &str) -> String {
    serde_json::json!({
        "commit": commit, "status": "measured",
        "display_mibps": 3000.0, "comp3_mibps": 25.0,
        "benchmarks": [
            {"name": "slo_validation/display_heavy_slo_80mbps"},
            {"name": "slo_validation/comp3_heavy_slo_40mbps"}
        ]
    })
    .to_string()
}

#[test]
fn stale_or_abbreviated_receipts_are_historical_only() -> Result<()> {
    for id in ["abcdef0123456789abcdef0123456789abcdef01", "01234567"] {
        let comment = report(Some(&legacy_receipt(id)), Some(CHECKOUT), true)?;
        assert!(comment.contains("Historical reference only"));
        assert!(comment.contains(id));
        assert!(comment.contains("**Passed**: 2\n- **Failed**: 1\n- **Skipped**: 2"));
    }
    let short = legacy_receipt("01234567");
    assert!(report(Some(&short), Some("01234567"), true)?.contains("Historical reference only"));
    Ok(())
}

#[test]
fn matching_the_workflow_sha_cannot_validate_the_workloads() -> Result<()> {
    let receipt = legacy_receipt(CHECKOUT);
    let comment = report(Some(&receipt), Some(CHECKOUT), true)?;
    assert!(comment.contains("matches the workflow commit"));
    assert!(!comment.contains("Historical reference"));
    assert!(!report(Some(&receipt), None, true)?.contains("matches the workflow commit"));
    Ok(())
}

#[test]
fn missing_evidence_still_produces_a_report() -> Result<()> {
    let comment = report(None, Some(CHECKOUT), true)?;
    assert!(comment.contains("**Failed**: 1"));
    assert!(report(None, None, false)?.contains("Could not load test results"));
    assert!(comment.contains("No performance receipt"));
    Ok(())
}

#[test]
fn invalid_receipt_metadata_is_never_copied_into_markdown() -> Result<()> {
    for bad in [
        "{",
        "{}",
        &format!(r#"["{CHECKOUT}"]"#),
        &format!(r#"{{"commit":"abcdef0","commit":"{CHECKOUT}"}}"#),
        &legacy_receipt("ABCD1234"),
        &legacy_receipt("abcd1234\nEOF\nforged"),
    ] {
        let comment = report(Some(bad), Some(CHECKOUT), true)?;
        assert!(comment.contains("invalid"));
        assert!(!comment.contains("forged"));
    }
    Ok(())
}
