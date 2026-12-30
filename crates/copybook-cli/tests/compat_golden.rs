// SPDX-License-Identifier: AGPL-3.0-or-later
//! Golden JSON fixtures for `copybook compat` classifications (#1099).

mod cli_output;

use anyhow::{Context, Result, ensure};
use cli_output::Workdir;
use sha2::{Digest, Sha256};
use std::fs;
use std::path::{Path, PathBuf};

fn fixture_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../fixtures/compat")
}

fn golden_path(name: &str) -> PathBuf {
    fixture_root().join("golden").join(name)
}

fn run_json(dir: &Workdir, base: &Path, head: &Path, expected_exit: i32) -> Result<String> {
    run_json_with_args(dir, base, head, expected_exit, &[])
}

fn run_json_with_args(
    dir: &Workdir,
    base: &Path,
    head: &Path,
    expected_exit: i32,
    extra: &[&str],
) -> Result<String> {
    let base = base.to_string_lossy();
    let head = head.to_string_lossy();
    let mut args = vec!["compat", &base, &head, "--format", "json"];
    args.extend_from_slice(extra);
    let run = dir.run(&args);
    ensure!(
        run.code == expected_exit,
        "compat exited {} instead of {expected_exit}: {} {}",
        run.code,
        run.stderr,
        run.stdout
    );
    ensure!(
        run.stdout.ends_with('\n'),
        "compat JSON must end with a trailing newline"
    );
    Ok(run.stdout)
}

fn assert_matches_golden_bytes(stdout: &str, golden_file: &str) -> Result<()> {
    let expected = fs::read_to_string(golden_path(golden_file))
        .with_context(|| format!("read golden {}", golden_path(golden_file).display()))?;
    ensure!(
        stdout == expected,
        "compat JSON diverged from {golden_file} (byte compare)"
    );
    Ok(())
}

#[test]
fn compat_golden_compatible() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(&dir, &root.join("base.cpy"), &root.join("head_same.cpy"), 0)?;
    assert_matches_golden_bytes(&stdout, "compatible.json")
}

#[test]
fn compat_golden_incompatible_blocked_scenario() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(&dir, &root.join("base.cpy"), &root.join("head_odo.cpy"), 3)?;
    assert_matches_golden_bytes(&stdout, "incompatible_blocked.json")
}

#[test]
fn compat_golden_incompatible_breaking_layout() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(
        &dir,
        &root.join("base.cpy"),
        &root.join("head_resized.cpy"),
        3,
    )?;
    assert_matches_golden_bytes(&stdout, "incompatible_breaking.json")
}

#[test]
fn compat_golden_additive_redefines() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(
        &dir,
        &root.join("base.cpy"),
        &root.join("head_redefines.cpy"),
        0,
    )?;
    assert_matches_golden_bytes(&stdout, "additive.json")
}

#[test]
fn compat_golden_inconclusive_invalid_base() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(
        &dir,
        &root.join("base_invalid.cpy"),
        &root.join("base.cpy"),
        2,
    )?;
    assert_matches_golden_bytes(&stdout, "inconclusive.json")
}

#[test]
fn compat_golden_semantic_retype() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(
        &dir,
        &root.join("base.cpy"),
        &root.join("head_semantic.cpy"),
        3,
    )?;
    assert_matches_golden_bytes(&stdout, "semantic.json")
}

#[test]
fn compat_golden_risky_scenario_regression() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(
        &dir,
        &root.join("base.cpy"),
        &root.join("head_risky.cpy"),
        0,
    )?;
    assert_matches_golden_bytes(&stdout, "risky.json")
}

#[test]
fn compat_golden_cosmetic_scenario_improvement() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let stdout = run_json(
        &dir,
        &root.join("base.cpy"),
        &root.join("head_level88.cpy"),
        0,
    )?;
    assert_matches_golden_bytes(&stdout, "cosmetic.json")
}

#[test]
fn compat_json_is_byte_stable_across_two_invocations() -> Result<()> {
    let dir = Workdir::new();
    let root = fixture_root();
    let first = run_json(&dir, &root.join("base.cpy"), &root.join("head_odo.cpy"), 3)?;
    let second = run_json(&dir, &root.join("base.cpy"), &root.join("head_odo.cpy"), 3)?;
    ensure!(
        first == second,
        "compat JSON must be byte-identical across runs"
    );
    let mut hasher = Sha256::new();
    hasher.update(first.as_bytes());
    let digest = format!("{:x}", hasher.finalize());
    ensure!(
        digest == "e22b1ff5ffcf768d40787fdd5ce38ba2908dc2226de967de579d6236abd7ec08",
        "unexpected compat JSON digest: {digest}"
    );
    Ok(())
}
