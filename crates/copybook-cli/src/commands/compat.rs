// SPDX-License-Identifier: AGPL-3.0-or-later
//! Compat command implementation.

use crate::commands::support::OutputFormat;
use crate::commands::support_advise::{analyze_copybook, parse_resolved_schema};
use crate::exit_codes::ExitCode;
use crate::write_stdout_all;
use copybook::core::compat_compare::{CompatReport, CompatVerdict, FailOnPolicy, compare_compat};
use copybook::core::schema_diff::{SchemaDiff, diff_schemas};
use copybook::core::{Dialect, FeatureFlags};
use std::fmt::Write as _;
use std::path::Path;

#[derive(Clone, Copy, Debug, clap::ValueEnum, PartialEq, Eq)]
pub enum FailOn {
    Breaking,
    Any,
}

const fn fail_on_policy(fail_on: FailOn) -> FailOnPolicy {
    match fail_on {
        FailOn::Breaking => FailOnPolicy::Breaking,
        FailOn::Any => FailOnPolicy::Any,
    }
}

#[allow(clippy::too_many_arguments)]
pub fn run(
    base: &Path,
    head: &Path,
    record_format: &str,
    codepage: &str,
    dialect: Dialect,
    fail_on: FailOn,
    output: OutputFormat,
    feature_flags: &FeatureFlags,
) -> anyhow::Result<ExitCode> {
    let base_result = analyze_copybook(base, record_format, codepage, dialect, feature_flags)?;
    let head_result = analyze_copybook(head, record_format, codepage, dialect, feature_flags)?;

    let schema_diff = match (
        parse_resolved_schema(base, dialect, feature_flags),
        parse_resolved_schema(head, dialect, feature_flags),
    ) {
        (Ok(base_schema), Ok(head_schema)) => Some(diff_schemas(&base_schema, &head_schema)),
        _ => None,
    };

    let report = compare_compat(
        &base_result,
        &head_result,
        schema_diff.as_ref(),
        fail_on_policy(fail_on),
    );
    render(&report, schema_diff.as_ref(), output)?;
    Ok(verdict_exit(report.verdict))
}

fn verdict_exit(verdict: CompatVerdict) -> ExitCode {
    match verdict {
        CompatVerdict::Compatible => ExitCode::Ok,
        CompatVerdict::Incompatible => ExitCode::Encode,
        CompatVerdict::Inconclusive => ExitCode::Data,
    }
}

fn render(
    report: &CompatReport,
    schema_diff: Option<&SchemaDiff>,
    output: OutputFormat,
) -> anyhow::Result<()> {
    match output {
        OutputFormat::Table => render_table(report, schema_diff)?,
        OutputFormat::Json => {
            let mut rendered = report.to_json_pretty();
            rendered.push('\n');
            write_stdout_all(rendered.as_bytes()).map_err(anyhow::Error::from)?;
        }
    }
    Ok(())
}

fn render_table(report: &CompatReport, schema_diff: Option<&SchemaDiff>) -> anyhow::Result<()> {
    let mut out = String::new();
    let verdict_str = match report.verdict {
        CompatVerdict::Compatible => "compatible",
        CompatVerdict::Incompatible => "incompatible",
        CompatVerdict::Inconclusive => "inconclusive",
    };
    let _ = writeln!(out, "compat verdict: {verdict_str}");
    if report.changes.is_empty() {
        let _ = writeln!(out, "no scenario changed between base and head");
    } else {
        for change in &report.changes {
            let kind = if change.breaking {
                "breaking"
            } else if change.regression {
                "regression"
            } else {
                "improvement"
            };
            let _ = writeln!(
                out,
                "  {}: {:?} -> {:?} (rank {} -> {}, {kind})",
                change.scenario_id, change.base, change.head, change.base_rank, change.head_rank,
            );
        }
    }
    match schema_diff {
        None => {
            let _ = writeln!(out, "no comparable record layout");
        }
        Some(diff) if diff.changes.is_empty() && !diff.lrecl_changed() => {
            let _ = writeln!(out, "record layout unchanged");
        }
        Some(diff) => {
            if diff.lrecl_changed() {
                let _ = writeln!(
                    out,
                    "  record length: {:?} -> {:?} (breaking)",
                    diff.base_lrecl, diff.head_lrecl,
                );
            }
            for change in &report.schema_changes {
                let kind = if change.breaking { "breaking" } else { "added" };
                let _ = writeln!(
                    out,
                    "  field {}: {:?} -> {:?} bytes at {:?} -> {:?} ({kind})",
                    change.field,
                    change.base_len,
                    change.head_len,
                    change.base_offset,
                    change.head_offset,
                );
            }
        }
    }
    write_stdout_all(out.as_bytes()).map_err(anyhow::Error::from)?;
    Ok(())
}
