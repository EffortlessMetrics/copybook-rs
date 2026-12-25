// SPDX-License-Identifier: AGPL-3.0-or-later
//! Encode command implementation

use crate::exit_codes::ExitCode;
use crate::utils::{
    ParseOptionsConfig, SummaryIssueCountStyle, append_processing_summary, append_record_failures,
    determine_exit_code, effective_error_policy, log_strict_comments, parse_projected_schema,
    run_with_output,
};
use crate::{write_stderr_all, write_stdout_all};
use anyhow::{Context as _, bail};
use copybook::codec::{Codepage, EncodeOptions, FloatFormat, RecordFormat, TextTerminator};
use std::fmt::Write as _;
use std::path::Path;
use tracing::info;

/// Configuration options for the encode command
#[allow(clippy::struct_excessive_bools)]
pub struct EncodeCliOptions<'a> {
    pub format: RecordFormat,
    pub codepage: Codepage,
    pub use_raw: bool,
    pub bwz_encode: bool,
    pub strict: bool,
    pub max_errors: Option<u64>,
    pub fail_fast: bool,
    pub threads: usize,
    pub coerce_numbers: bool,
    pub strict_comments: bool,
    pub zoned_encoding_override: Option<copybook::codec::ZonedEncodingFormat>,
    pub float_format: FloatFormat,
    pub text_terminator: TextTerminator,
    pub dialect: copybook::core::dialect::Dialect,
    pub select: &'a [String],
    pub execution_policy: copybook::codec::ExecutionPolicy,
    pub on_encode_unmappable: copybook::codec::UnmappablePolicy,
}

#[allow(clippy::too_many_lines)]
pub fn run(
    copybook: &Path,
    input: &Path,
    output: &Path,
    options: &EncodeCliOptions,
    feature_flags: &copybook::core::FeatureFlags,
) -> anyhow::Result<ExitCode> {
    info!("Encoding JSONL file: {:?}", input);

    log_strict_comments(options.strict_comments);

    let codepage = options.codepage.to_string();
    let working_schema = parse_projected_schema(
        copybook,
        &ParseOptionsConfig {
            strict: options.strict,
            strict_comments: options.strict_comments,
            codepage: &codepage,
            emit_filler: false,
            dialect: options.dialect,
        },
        options.select,
        feature_flags,
    )?;

    let error_policy =
        effective_error_policy(options.strict, options.fail_fast, options.max_errors);

    let encode_options = EncodeOptions::new()
        .with_format(options.format)
        .with_codepage(options.codepage)
        .with_use_raw(options.use_raw)
        .with_bwz_encode(options.bwz_encode)
        .with_strict_mode(error_policy.strict_mode)
        .with_max_errors(error_policy.max_errors)
        .with_threads(options.threads)
        .with_coerce_numbers(options.coerce_numbers)
        .with_zoned_encoding_override(options.zoned_encoding_override)
        .with_unmappable_policy(options.on_encode_unmappable)
        .with_float_format(options.float_format)
        .with_text_terminator(options.text_terminator);

    // A stopped run holds only a prefix of the data. Never publish it over
    // an earlier complete file, even when the error limit exceeds one.
    let stopped = |summary: &copybook::codec::RunSummary| {
        summary.has_errors()
            && (error_policy.strict_mode
                || error_policy
                    .max_errors
                    .is_some_and(|limit| summary.records_with_errors >= limit))
    };
    let Some((summary, write_to_stdout)) = run_with_output(
        input,
        output,
        |input_file, output_writer| {
            Ok(copybook::codec::encode_jsonl_to_file_with_policy(
                &working_schema,
                input_file,
                output_writer,
                &encode_options,
                options.execution_policy,
            )?)
        },
        |summary| !stopped(summary),
    )?
    else {
        return Ok(ExitCode::Ok);
    };

    // Print comprehensive summary (only when not writing to stdout)
    if !write_to_stdout {
        let mut summary_output = String::new();
        append_processing_summary(
            &mut summary_output,
            "Encode",
            &summary,
            SummaryIssueCountStyle {
                show_zero_counts: false,
                repeat_nonzero_counts: false,
            },
        )?;
        write_stdout_all(summary_output.as_bytes())?;
    }

    // Report which records failed and why, not just how many.
    let mut failure_output = String::new();
    append_record_failures(&mut failure_output, &summary)?;
    if let Some(first) = summary.failures.first() {
        // Encode failures live on the JSON side, so occurrence mode does not
        // apply: point at the identity explanation, which names the code,
        // the fix, and nothing it cannot establish.
        let _ = writeln!(
            failure_output,
            "  Explain a failure: copybook explain {}",
            first.error.code(),
        );
    }
    if stopped(&summary) && !write_to_stdout {
        failure_output.push_str("No output file was written.\n");
    }
    if !failure_output.is_empty() {
        write_stderr_all(failure_output.as_bytes())?;
    }

    // Provide detailed feedback about encode status
    if summary.records_processed == 0 && summary.records_with_errors > 0 {
        let mut err_output = String::new();
        err_output.push('\n');
        writeln!(
            &mut err_output,
            "ERROR: No records were successfully encoded."
        )?;
        writeln!(
            &mut err_output,
            "Consider checking your input data format and copybook compatibility."
        )?;
        write_stderr_all(err_output.as_bytes())?;
    } else if summary.records_with_errors > 0 && !stopped(&summary) {
        let mut err_output = String::new();
        err_output.push('\n');
        writeln!(
            &mut err_output,
            "WARNING: {} records failed to encode but were skipped in lenient mode.",
            summary.records_with_errors
        )?;
        write_stderr_all(err_output.as_bytes())?;
    }

    // The first bad record is fatal when the run stops there. Nothing was published.
    //
    // `map_error_to_exit_code` derives the process exit code from the CBK* prefix it
    // finds in the error chain, and `parse_prefix_from_str` only inspects the message's
    // *first* whitespace-delimited token. A message that opens with prose therefore
    // carries no recoverable family and falls through to `ExitCode::Internal`, telling
    // the user their bad input was a bug in copybook-rs. Lead with the stable code.
    if error_policy.strict_mode && summary.has_errors() {
        if let Some(first) = summary.failures.first() {
            return Err(first.error.clone()).with_context(|| {
                format!(
                    "{} (record {})\n  Explain a failure: copybook explain {}",
                    first.error,
                    first.record_index,
                    first.error.code()
                )
            });
        }
        bail!(
            "{}: encoding failed with {} error(s)",
            ExitCode::Encode.tag(),
            summary.records_with_errors
        );
    }

    if stopped(&summary) {
        write_stderr_all(b"Encoding stopped at the configured error limit.\n")?;
    } else {
        info!("Encode completed");
    }

    // Return appropriate exit code based on normative specification
    Ok(determine_exit_code(&summary, ExitCode::Encode))
}
