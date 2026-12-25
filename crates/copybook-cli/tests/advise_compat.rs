// SPDX-License-Identifier: AGPL-3.0-or-later
//! Advisory verdicts and the corresponding compatibility policy.

mod cli_output;

use anyhow::{Context, Result, ensure};
use cli_output::Workdir;
use serde_json::Value;
use std::fmt::Write as _;

fn report(dir: &Workdir, args: &[&str], expected_exit: i32) -> Result<Value> {
    let run = dir.run(&[args, &["--format", "json"]].concat());
    ensure!(
        run.code == expected_exit,
        "{args:?} exited {} instead of {expected_exit}: {} {}",
        run.code,
        run.stderr,
        run.stdout
    );
    Ok(serde_json::from_str(&run.stdout)?)
}

#[test]
fn repeated_fields_leave_room_for_a_later_renames_scenario() -> Result<()> {
    let dir = Workdir::new();
    let mut fields = String::from("       01 REC.\n");
    for number in 1..=70 {
        writeln!(fields, "           05 F{number:03} PIC X.")?;
    }
    dir.write("base.cpy", &fields);
    fields.push_str("           66 AL RENAMES F001 THRU F003.\n");
    dir.write("head.cpy", fields);
    let base = report(&dir, &["support", "--advise", "base.cpy"], 0)?;
    ensure!(base.get("verdict").is_some_and(|v| v == "supported"));
    ensure!(
        base.pointer("/truncation/scenarios_considered")
            .is_some_and(|v| v == 1)
    );
    ensure!(
        base.pointer("/truncation/evidence_dropped")
            .and_then(Value::as_u64)
            == Some(67)
    );
    let changes = report(
        &dir,
        &["compat", "base.cpy", "head.cpy", "--fail-on", "any"],
        3,
    )?;
    ensure!(
        changes
            .pointer("/changes/0/scenario_id")
            .is_some_and(|v| v == "struct.renames.r1_r3")
    );
    ensure!(changes.pointer("/changes/0/regression") == Some(&Value::Bool(true)));
    ensure!(changes.pointer("/changes/0/breaking") == Some(&Value::Bool(false)));
    report(&dir, &["compat", "base.cpy", "head.cpy"], 0)?;
    let removed = report(
        &dir,
        &["compat", "head.cpy", "base.cpy", "--fail-on", "any"],
        0,
    )?;
    ensure!(removed.pointer("/changes/0/regression") == Some(&Value::Bool(false)));
    Ok(())
}

#[test]
fn precision_above_the_packed_codec_limit_is_rejected() -> Result<()> {
    let dir = Workdir::new();
    let supported = "       01 REC.\n           05 A PIC S9(18) COMP-3.\n";
    dir.write("c.cpy", supported);
    let advise = ["support", "--advise", "c.cpy"];
    report(&dir, &advise, 0)?;
    dir.write(
        "c.cpy",
        format!("{supported}           05 B PIC S9(17)V99 COMP-3.\n"),
    );
    let result = report(&dir, &advise, 3)?;
    ensure!(result.get("verdict").is_some_and(|v| v == "rejected"));
    let rows = result
        .get("scenarios")
        .and_then(Value::as_array)
        .context("scenarios")?;
    ensure!(rows.iter().any(|row| {
        row.get("error_identity")
            .is_some_and(|id| id == "CBKD401_COMP3_INVALID_NIBBLE")
    }));
    Ok(())
}

#[test]
fn implied_decimal_comp_has_direct_binary_ledger_evidence() -> Result<()> {
    let dir = Workdir::new();
    dir.write(
        "c.cpy",
        "       01 REC.\n           05 AMT PIC S9(5)V99 COMP.\n",
    );
    let result = report(&dir, &["support", "--advise", "c.cpy"], 0)?;
    ensure!(
        result
            .pointer("/scenarios/0/scenario_id")
            .is_some_and(|id| id == "struct.field.binary_int")
    );
    let refs = result
        .pointer("/scenarios/0/evidence_refs")
        .and_then(Value::as_array)
        .context("binary evidence")?;
    ensure!(
        refs.iter()
            .filter_map(Value::as_str)
            .any(|evidence| evidence.ends_with("::scaled_binary_matches_big_endian_storage"))
    );
    Ok(())
}

#[test]
fn vb_does_not_inherit_evidence_for_fixed_or_rdw_constructs() -> Result<()> {
    let dir = Workdir::new();
    dir.write(
        "c.cpy",
        "       01 R.\n           05 N COMP-1.\n           05 M REDEFINES N COMP-1.\n",
    );
    let result = report(
        &dir,
        &["support", "--advise", "c.cpy", "--record-format", "vb"],
        3,
    )?;
    ensure!(
        result
            .get("verdict")
            .is_some_and(|v| v == "partial-unknown")
    );
    let rows = result
        .get("scenarios")
        .and_then(Value::as_array)
        .context("scenarios")?;
    ensure!(rows.len() == 2);
    for row in rows {
        ensure!(row.get("status").is_some_and(|status| status == "unknown"));
        ensure!(
            row.get("limitation_or_remediation")
                .and_then(Value::as_str)
                .is_some_and(|note| note.contains("vb"))
        );
    }
    Ok(())
}

#[test]
fn compat_json_names_both_record_lengths() -> Result<()> {
    let dir = Workdir::new();
    dir.write("base.cpy", "       01 REC.\n           05 A PIC X(2).\n");
    dir.write("head.cpy", "       01 REC.\n           05 A PIC X(5).\n");
    let args = ["compat", "base.cpy", "head.cpy"];
    let changed = report(&dir, &args, 3)?;
    ensure!(changed.get("base_lrecl").is_some_and(|v| v == 2));
    ensure!(changed.get("head_lrecl").is_some_and(|v| v == 5));
    dir.write("head.cpy", "       01 REC.\n           05 A PIC XXX(.\n");
    let invalid = report(&dir, &args, 3)?;
    ensure!(invalid.get("base_lrecl") == Some(&Value::Null));
    ensure!(invalid.get("head_lrecl") == Some(&Value::Null));
    Ok(())
}
