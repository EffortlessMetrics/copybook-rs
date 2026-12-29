// SPDX-License-Identifier: AGPL-3.0-or-later
//! CLI executable proofs for governed VB corpus fixtures (#1013).

#![allow(clippy::expect_used)]
#![allow(clippy::unwrap_used)]

mod test_utils;

use assert_cmd::cargo::cargo_bin_cmd;
use predicates::str::contains;
use std::fs;
use tempfile::TempDir;
use test_utils::{TestResult, fixture_path, path_to_str};

const FILE_REJECTION_EXIT: i32 = 4;

#[test]
fn cli_corpus_vb_multi_independent_decodes_three_records() -> TestResult<()> {
    let temp_dir = TempDir::new()?;
    let output = temp_dir.path().join("out.jsonl");
    let copybook = fixture_path("corpus/vary.cpy")?;
    let records = fixture_path("corpus/vb_multi_independent.bin")?;

    let mut cmd = cargo_bin_cmd!("copybook");
    cmd.args([
        "decode",
        path_to_str(&copybook)?,
        path_to_str(&records)?,
        "--output",
        path_to_str(&output)?,
        "--format",
        "vb",
        "--codepage",
        "ascii",
    ]);
    cmd.assert().success();

    let text = fs::read_to_string(&output)?;
    assert!(text.contains("\"V-FIELD\":\"ABCDEF\""));
    assert!(text.contains("\"V-FIELD\":\"GHIJKL\""));
    assert!(text.contains("\"V-FIELD\":\"MNOPQR\""));
    Ok(())
}

#[test]
fn cli_corpus_vb_varied_matches_golden_prefix() -> TestResult<()> {
    let temp_dir = TempDir::new()?;
    let output = temp_dir.path().join("out.jsonl");
    let copybook = fixture_path("corpus/vary.cpy")?;
    let records = fixture_path("corpus/vb_varied_two_blocks.bin")?;
    let golden = fs::read_to_string(fixture_path("corpus/vb_varied_two_blocks.golden.jsonl")?)?;

    let mut cmd = cargo_bin_cmd!("copybook");
    cmd.args([
        "decode",
        path_to_str(&copybook)?,
        path_to_str(&records)?,
        "--output",
        path_to_str(&output)?,
        "--format",
        "vb",
        "--codepage",
        "ascii",
    ]);
    cmd.assert().failure().code(FILE_REJECTION_EXIT);
    assert_eq!(fs::read_to_string(&output)?.trim_end(), golden.trim_end());
    Ok(())
}

#[test]
fn cli_corpus_rejected_vb_truncated_bdw_exits_cbkf223() -> TestResult<()> {
    let temp_dir = TempDir::new()?;
    let output = temp_dir.path().join("out.jsonl");
    let copybook = fixture_path("corpus/vary.cpy")?;
    let records = fixture_path("corpus/vb_truncated_bdw.bin")?;

    let mut cmd = cargo_bin_cmd!("copybook");
    cmd.args([
        "decode",
        path_to_str(&copybook)?,
        path_to_str(&records)?,
        "--output",
        path_to_str(&output)?,
        "--format",
        "vb",
        "--codepage",
        "ascii",
    ]);
    cmd.assert()
        .failure()
        .code(FILE_REJECTION_EXIT)
        .stderr(contains("CBKF223"));
    Ok(())
}

#[test]
fn cli_corpus_rejected_vb_rdw_beyond_block_exits_cbkf224() -> TestResult<()> {
    let temp_dir = TempDir::new()?;
    let output = temp_dir.path().join("out.jsonl");
    let copybook = fixture_path("corpus/vary.cpy")?;
    let records = fixture_path("corpus/vb_rdw_beyond_block.bin")?;

    let mut cmd = cargo_bin_cmd!("copybook");
    cmd.args([
        "decode",
        path_to_str(&copybook)?,
        path_to_str(&records)?,
        "--output",
        path_to_str(&output)?,
        "--format",
        "vb",
        "--codepage",
        "ascii",
    ]);
    cmd.assert()
        .failure()
        .code(FILE_REJECTION_EXIT)
        .stderr(contains("CBKF224"));
    Ok(())
}
