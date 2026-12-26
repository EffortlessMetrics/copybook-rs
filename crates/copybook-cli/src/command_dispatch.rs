// SPDX-License-Identifier: AGPL-3.0-or-later
//! Subcommand routing for the copybook CLI.
//!
//! Keeping this match out of `main` makes process lifecycle, diagnostics, and
//! feature setup independent from per-command argument adaptation.

use crate::cli_config::effective_dialect;
use crate::exit_codes::{ExitCode, ExitCodeContext};
use crate::utils::{effective_error_policy, same_file};
use crate::{Commands, commands};
use anyhow::anyhow;
use copybook::core::{ErrorCode, FeatureFlags};
use std::convert::TryFrom;

type CommandOutcome = (anyhow::Result<ExitCode>, &'static str);

/// Render a `--profile` load/resolution failure as structured diagnostics.
///
/// Profile problems are invalid run configuration (validation failure,
/// exit 3), never an internal error: the operator must edit the flag or
/// the profile so they agree.
fn profile_failure(
    op: &'static str,
    error: &crate::profile_inputs::ProfileInputError,
) -> CommandOutcome {
    let message = match error {
        crate::profile_inputs::ProfileInputError::Conflict(_) => {
            format!("{error} (edit the profile or the corresponding command flag so they agree)")
        }
        _ => error.to_string(),
    };
    refuse(op, error.subcode(), &message)
}

/// Refuse a run whose inputs, flags, or environment cannot be honoured: a
/// validation exit, never a silent default or an internal error.
///
/// The message goes to stderr directly as well as through tracing, because
/// `RUST_LOG` can filter the diagnostic out and must not leave a silent exit 3.
fn refuse(op: &'static str, subcode: u16, message: &str) -> CommandOutcome {
    let _ = crate::write_stderr_all(format!("{message}\n").as_bytes());
    let diagnostics = crate::ExitDiagnostics::new(
        ExitCode::Encode,
        message,
        op,
        "", // op_stage will be overridden by emit_exit_diagnostics_stage
        tracing::Level::ERROR,
        ExitCode::Encode.as_i32(),
    )
    .with_subcode(Some(subcode));
    crate::emit_exit_diagnostics_stage(&diagnostics, crate::Stage::Execute);
    (Ok(ExitCode::Encode), op)
}

/// Refuse a command whose output path is one of the files it reads:
/// publishing the output would destroy the only copy of the source.
fn refuse_overwriting_input(command: &Commands) -> Option<CommandOutcome> {
    let (op, output, inputs) = match command {
        Commands::Parse {
            copybook, output, ..
        } => ("parse", output.as_ref(), [Some(copybook), None, None]),
        Commands::Inspect {
            copybook,
            emit_manifest,
            profile,
            ..
        } => (
            "inspect",
            emit_manifest.as_ref(),
            [copybook.as_ref(), None, profile.as_ref()],
        ),
        Commands::Decode {
            copybook,
            input,
            output,
            profile,
            ..
        } => (
            "decode",
            Some(output),
            [Some(copybook), Some(input), profile.as_ref()],
        ),
        Commands::Encode {
            copybook,
            input,
            output,
            profile,
            ..
        } => (
            "encode",
            Some(output),
            [Some(copybook), Some(input), profile.as_ref()],
        ),
        Commands::Verify {
            copybook,
            input,
            report,
            profile,
            ..
        } => (
            "verify",
            report.as_ref(),
            [Some(copybook), Some(input), profile.as_ref()],
        ),
        Commands::Doctor {
            copybook,
            input,
            emit_profile,
            ..
        } => (
            "doctor",
            emit_profile.as_ref(),
            [Some(copybook), input.as_ref(), None],
        ),
        _ => return None,
    };
    let output = output?;
    let role = ["copybook", "input file", "profile"]
        .into_iter()
        .zip(inputs)
        .find_map(|(role, input)| same_file(output, input?).then_some(role))?;
    Some(refuse(
        op,
        crate::subcode::EMIT_TARGET_REFUSED,
        &format!(
            "refusing to write {}: it is the {role} this run reads",
            output.display()
        ),
    ))
}

/// Give a character-conversion failure (`CBKC301`) the exit code the command
/// uses for bad records. The same code marks bad data on decode and bad input
/// on encode, so its family has no exit code of its own.
fn classify_unmappable(error: anyhow::Error, exit: ExitCode) -> anyhow::Error {
    let unmappable = error.chain().any(|cause| {
        cause
            .downcast_ref::<copybook::core::Error>()
            .is_some_and(|core| core.code() == ErrorCode::CBKC301_INVALID_EBCDIC_BYTE)
    });
    if unmappable {
        ExitCodeContext::attach(error, exit)
    } else {
        error
    }
}

pub(crate) fn run_command(
    command: Commands,
    strict_policy: bool,
    feature_flags: &FeatureFlags,
    verbose: bool,
) -> CommandOutcome {
    if let Some(outcome) = refuse_overwriting_input(&command) {
        return outcome;
    }
    match command {
        command @ Commands::Parse { .. } => run_parse_command(command, feature_flags),
        command @ Commands::Inspect { .. } => run_inspect_command(command, feature_flags),
        command @ Commands::Decode { .. } => {
            run_decode_command(command, strict_policy, feature_flags)
        }
        command @ Commands::Encode { .. } => run_encode_command(command, feature_flags),
        #[cfg(feature = "audit")]
        command @ Commands::Audit { .. } => run_audit_command(command, feature_flags),
        command @ Commands::Verify { .. } => run_verify_command(command, feature_flags),
        Commands::Support { mut args } => {
            // Only advice evaluates a dialect; the matrix has none to resolve.
            if args.advise.is_some() {
                match effective_dialect(args.dialect) {
                    Ok(dialect) => args.dialect = Some(dialect),
                    Err(error) => {
                        return refuse("support", crate::subcode::ENV_INVALID, &error.to_string());
                    }
                }
            }
            (commands::support::run(&args, feature_flags), "support")
        }
        Commands::Determinism { command } => run_determinism_command(&command, feature_flags),
        command @ Commands::Doctor { .. } => run_doctor_command(command, verbose),
        command @ Commands::Explain { .. } => run_explain_command(command, feature_flags),
        Commands::Compat {
            base,
            head,
            record_format,
            codepage,
            dialect,
            fail_on,
            format,
        } => {
            let dialect = match effective_dialect(dialect) {
                Ok(dialect) => dialect,
                Err(error) => {
                    return refuse("compat", crate::subcode::ENV_INVALID, &error.to_string());
                }
            };
            (
                commands::compat::run(
                    &base,
                    &head,
                    &record_format.to_string(),
                    &codepage.to_string(),
                    dialect.into(),
                    fail_on,
                    format,
                    feature_flags,
                ),
                "compat",
            )
        }
    }
}

fn dispatch_mismatch(operation: &'static str) -> CommandOutcome {
    (
        Err(anyhow!(
            "internal command dispatch mismatch for {operation}"
        )),
        operation,
    )
}

fn run_doctor_command(command: Commands, verbose: bool) -> CommandOutcome {
    let Commands::Doctor {
        copybook,
        input,
        format,
        codepage,
        sample,
        json,
        strict_comments,
        dialect,
        emit_profile,
        overwrite_profile,
    } = command
    else {
        return dispatch_mismatch("doctor");
    };
    // A drafted profile is hand-reviewed afterwards, so rerunning doctor must
    // not replace that review. Refuse before diagnosing; publication itself
    // is no-clobber too.
    if let Some(path) = &emit_profile
        && !overwrite_profile
        && std::fs::symlink_metadata(path).is_ok()
    {
        return refuse(
            "doctor",
            crate::subcode::EMIT_TARGET_REFUSED,
            &format!(
                "refusing to overwrite existing profile {}; pass --overwrite-profile to replace it",
                path.display()
            ),
        );
    }

    let resolved = match crate::cli_config::effective_dialect(dialect) {
        Ok(dialect) => dialect,
        Err(error) => return refuse("doctor", crate::subcode::ENV_INVALID, &error.to_string()),
    };
    (
        commands::doctor::run(
            &copybook,
            input,
            format,
            codepage,
            sample,
            json,
            strict_comments,
            resolved,
            verbose,
            emit_profile.map(|path| commands::doctor::ProfileEmission {
                path,
                overwrite: overwrite_profile,
            }),
            dialect,
        ),
        "doctor",
    )
}

fn run_explain_command(command: Commands, feature_flags: &FeatureFlags) -> CommandOutcome {
    let Commands::Explain {
        code,
        format,
        copybook,
        input,
        record,
        record_format,
        codepage,
        strict,
        strict_comments,
        dialect,
    } = command
    else {
        return dispatch_mismatch("explain");
    };

    let resolved = match crate::cli_config::effective_dialect(dialect) {
        Ok(dialect) => dialect,
        Err(error) => return refuse("explain", crate::subcode::ENV_INVALID, &error.to_string()),
    };
    (
        commands::explain::run(&commands::explain::ExplainArgs {
            code,
            format,
            copybook,
            input,
            record,
            record_format,
            codepage,
            strict,
            strict_comments,
            dialect: copybook::core::dialect::Dialect::from(resolved),
            feature_flags,
        }),
        "explain",
    )
}

fn run_parse_command(command: Commands, feature_flags: &FeatureFlags) -> CommandOutcome {
    let Commands::Parse {
        copybook,
        output,
        strict,
        strict_comments,
        dialect,
    } = command
    else {
        return dispatch_mismatch("parse");
    };

    let effective_dialect = match effective_dialect(dialect) {
        Ok(dialect) => dialect,
        Err(error) => return refuse("parse", crate::subcode::ENV_INVALID, &error.to_string()),
    };
    (
        commands::parse::run(
            &copybook,
            output,
            strict,
            strict_comments,
            effective_dialect,
            feature_flags,
        ),
        "parse",
    )
}

fn run_inspect_command(command: Commands, feature_flags: &FeatureFlags) -> CommandOutcome {
    let Commands::Inspect {
        copybook,
        codepage,
        strict,
        strict_comments,
        dialect,
        profile,
        emit_manifest,
        overwrite_manifest,
        query:
            commands::inspect::InspectQueryArgs {
                format,
                manifest,
                payload_byte,
                field,
                output,
                input,
                record,
            },
    } = command
    else {
        return dispatch_mismatch("inspect");
    };

    // `--manifest` alone also enters query validation: without a selector the
    // contradiction fails closed instead of silently running the layout
    // report that ignores the manifest. `--input`/`--record` likewise enter
    // query validation: record selection without a selector must not
    // silently answer nothing.
    if payload_byte.is_some()
        || field.is_some()
        || manifest.is_some()
        || input.is_some()
        || record.is_some()
    {
        return run_inspect_query_command(
            copybook.as_ref(),
            profile.as_ref(),
            manifest.as_ref(),
            payload_byte,
            field,
            output,
            input.as_ref(),
            record,
            format,
            codepage,
            strict,
            strict_comments,
            dialect,
            emit_manifest.as_ref(),
            feature_flags,
        );
    }

    // `--output` renders queries only: the layout report and manifest
    // emission have no machine rendering, so a non-default value without a
    // selector is a contradiction, never a silent default.
    if output != commands::inspect::InspectQueryFormat::Human {
        return refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "--output json needs an ownership query: pass --payload-byte <N> or --field <PATH>",
        );
    }

    let Some(copybook) = copybook else {
        return refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "inspect needs COPYBOOK; ownership queries take --manifest instead",
        );
    };

    if let Some(manifest_path) = emit_manifest {
        return run_inspect_emit_manifest(
            &copybook,
            format,
            codepage,
            strict,
            strict_comments,
            dialect,
            profile.as_ref(),
            &manifest_path,
            overwrite_manifest,
            feature_flags,
        );
    }

    run_inspect_layout(
        &copybook,
        format,
        codepage,
        strict,
        strict_comments,
        dialect,
        profile.as_ref(),
        feature_flags,
    )
}

/// Render the layout report over the same resolved inputs as every other
/// inspect mode: a given profile is loaded, validated and applied.
#[allow(clippy::too_many_arguments)]
fn run_inspect_layout(
    copybook: &std::path::PathBuf,
    format: Option<copybook::codec::RecordFormat>,
    codepage: Option<copybook::codec::Codepage>,
    strict: bool,
    strict_comments: bool,
    dialect: Option<crate::DialectPreference>,
    profile: Option<&std::path::PathBuf>,
    feature_flags: &FeatureFlags,
) -> CommandOutcome {
    let loaded = match crate::profile_inputs::load_profile(profile.map(std::path::PathBuf::as_path))
    {
        Ok(loaded) => loaded,
        Err(error) => return profile_failure("inspect", &error),
    };
    // The layout report uses no framing, so a profile-less run needs no
    // `--format`; with a profile, an explicit `--format` must still agree.
    let layout_format = if loaded.is_some() {
        format
    } else {
        Some(copybook::codec::RecordFormat::Fixed)
    };
    let common = match crate::profile_inputs::resolve_common(
        layout_format,
        codepage,
        dialect,
        None,
        loaded.as_ref(),
    ) {
        Ok(common) => common,
        Err(error) => return profile_failure("inspect", &error),
    };
    (
        commands::inspect::run(
            copybook,
            common.codepage,
            strict,
            strict_comments,
            common.dialect,
            feature_flags,
        ),
        "inspect",
    )
}

/// Ownership query mode: answer one static or record-specific field/byte
/// question.
///
/// Exactly one selector (`--payload-byte` or `--field`) and exactly one
/// input (`--manifest` or `COPYBOOK`) is required; every other combination
/// is a contradiction, never a silent default. Manifest-backed queries read
/// no copybook and no record data; source-backed queries build the manifest
/// through the same constructor emission uses, so both inputs agree.
/// `--input` with `--record` answers inside one decoded record instead:
/// ODO tables clamp to that record's actual counts, and the answer echoes
/// the record it interpreted. Query refusals (unknown or ambiguous paths,
/// unusable record counts) render structured diagnostics with an `Encode`
/// (validation) exit. `--emit-manifest` stays a separate run so the layout
/// report never mixes into a query answer.
#[allow(clippy::too_many_arguments)]
fn run_inspect_query_command(
    copybook: Option<&std::path::PathBuf>,
    profile: Option<&std::path::PathBuf>,
    manifest_path: Option<&std::path::PathBuf>,
    payload_byte: Option<u32>,
    field: Option<String>,
    output: commands::inspect::InspectQueryFormat,
    input: Option<&std::path::PathBuf>,
    record: Option<u64>,
    record_format: Option<copybook::codec::RecordFormat>,
    codepage: Option<copybook::codec::Codepage>,
    strict: bool,
    strict_comments: bool,
    dialect: Option<crate::DialectPreference>,
    emit_manifest: Option<&std::path::PathBuf>,
    feature_flags: &FeatureFlags,
) -> CommandOutcome {
    let selector = match select_ownership_query(payload_byte, field) {
        Ok(selector) => selector,
        Err(outcome) => return outcome,
    };
    if emit_manifest.is_some() {
        return refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "--emit-manifest and ownership queries are separate runs: emit first, then query the file",
        );
    }
    // Record selection needs both sides and a decode schema: `--manifest`
    // binds no schema, so record queries run source-backed through COPYBOOK.
    let selection = match check_record_selection(input, record, manifest_path) {
        Ok(selection) => selection,
        Err(outcome) => return outcome,
    };
    let source = match resolve_query_input(
        manifest_path,
        copybook,
        profile,
        record_format,
        codepage,
        strict,
        strict_comments,
        dialect,
        feature_flags,
    ) {
        Ok(source) => source,
        Err(outcome) => return outcome,
    };
    // Record selection decodes through the source schema with the resolved
    // framing, so it runs source-backed only: the validation above already
    // refused `--manifest` with `--input`/`--record`. A record that fails
    // to decode still answers over static bounds with the refusal
    // attached, plus a human-only pointer at its `explain` occurrence.
    let (report, hint) = match (source, selection) {
        (QueryInput::Manifest(manifest), None) => {
            match commands::inspect::answer_query(&manifest, selector) {
                Ok(report) => (report, None),
                Err(refusal) => return query_refusal("inspect", refusal),
            }
        }
        (QueryInput::Source(built), None) => {
            match commands::inspect::answer_query(&built.manifest, selector) {
                Ok(report) => (report, None),
                Err(refusal) => return query_refusal("inspect", refusal),
            }
        }
        (QueryInput::Manifest(_), Some(_)) => {
            return refuse(
                "inspect",
                crate::subcode::QUERY_CONTRADICTION,
                "--manifest contradicts --input/--record: record queries decode through COPYBOOK",
            );
        }
        (QueryInput::Source(built), Some((input_path, index))) => {
            match answer_selected_record(&built, selector, input_path, index) {
                Ok(answered) => answered,
                Err(outcome) => return outcome,
            }
        }
    };
    render_query_report(output, &report, hint.as_deref())
}

/// Answer one ownership query inside a selected record: decoded records
/// answer over their actual ODO presence, records that failed to decode
/// answer over static bounds with the refusal attached plus a human-only
/// pointer at the runnable `explain` occurrence for the record.
fn answer_selected_record(
    built: &SourceManifest,
    selector: commands::inspect::OwnershipSelector,
    input_path: &std::path::Path,
    index: u64,
) -> Result<(copybook::codec::ownership::OwnershipReport, Option<String>), CommandOutcome> {
    let selected = match commands::inspect::select_record(
        &built.manifest,
        &built.schema,
        &built.options,
        built.policy,
        input_path,
        index,
    ) {
        Ok(selected) => selected,
        Err(failure) => return Err(record_selection_failure("inspect", failure)),
    };
    match selected {
        commands::inspect::SelectedRecord::Decoded { index, presence } => {
            match commands::inspect::answer_query_in_record(
                &built.manifest,
                selector,
                &presence,
                index,
            ) {
                Ok(report) => Ok((report, None)),
                Err(refusal) => Err(query_refusal("inspect", refusal)),
            }
        }
        commands::inspect::SelectedRecord::Undecoded {
            index,
            record_len,
            note,
        } => {
            let code = note.code.clone();
            match commands::inspect::answer_query_undecoded(
                &built.manifest,
                selector,
                index,
                record_len,
                note,
            ) {
                Ok(report) => {
                    let command = commands::explain::explain_command(
                        &code,
                        &commands::explain::ExplainReplay {
                            copybook: &built.copybook,
                            input: input_path,
                            record: Some(index),
                            format: built.options.format,
                            codepage: built.options.codepage,
                            strict: built.options.strict_mode,
                            strict_comments: built.strict_comments,
                            dialect: built.dialect,
                        },
                    );
                    Ok((report, Some(format!("See: {command}"))))
                }
                Err(refusal) => Err(query_refusal("inspect", refusal)),
            }
        }
    }
}

/// Resolve where an ownership query answers from: exactly one of
/// `--manifest` or `COPYBOOK`, never both, never neither. Manifest-backed
/// queries read no copybook and refuse interpretation flags, because the
/// manifest already binds those inputs; source-backed queries build the
/// manifest through the same constructor emission uses, so both inputs agree.
#[allow(clippy::too_many_arguments)]
fn resolve_query_input(
    manifest_path: Option<&std::path::PathBuf>,
    copybook: Option<&std::path::PathBuf>,
    profile: Option<&std::path::PathBuf>,
    record_format: Option<copybook::codec::RecordFormat>,
    codepage: Option<copybook::codec::Codepage>,
    strict: bool,
    strict_comments: bool,
    dialect: Option<crate::DialectPreference>,
    feature_flags: &FeatureFlags,
) -> Result<QueryInput, CommandOutcome> {
    match (manifest_path, copybook) {
        (Some(_), Some(_)) => Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "--manifest reads no copybook: pass exactly one query input",
        )),
        (None, None) => Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "inspect query needs --manifest or COPYBOOK",
        )),
        (Some(path), None) => {
            if profile.is_some() {
                return Err(refuse(
                    "inspect",
                    crate::subcode::QUERY_CONTRADICTION,
                    "--profile contradicts --manifest: the manifest already binds its reviewed inputs",
                ));
            }
            let bound_flag = [
                ("--format", record_format.is_some()),
                ("--codepage", codepage.is_some()),
                ("--dialect", dialect.is_some()),
                ("--strict", strict),
                ("--strict-comments", strict_comments),
            ]
            .into_iter()
            .find_map(|(flag, given)| given.then_some(flag));
            if let Some(flag) = bound_flag {
                return Err(refuse(
                    "inspect",
                    crate::subcode::QUERY_CONTRADICTION,
                    &format!(
                        "{flag} contradicts --manifest: the manifest already binds its reviewed inputs"
                    ),
                ));
            }
            match load_query_manifest(path) {
                Ok(manifest) => Ok(QueryInput::Manifest(Box::new(manifest))),
                Err(error) => Err(error),
            }
        }
        (None, Some(path)) => {
            if path.as_os_str() == "-" {
                return Err(refuse(
                    "inspect",
                    crate::subcode::QUERY_CONTRADICTION,
                    "inspect query needs a copybook file; stdin has no stable source identity",
                ));
            }
            let source = QuerySource {
                copybook: path,
                profile,
                record_format,
                codepage,
                strict,
                strict_comments,
                dialect,
            };
            match build_query_manifest(&source, feature_flags) {
                Ok(built) => Ok(QueryInput::Source(Box::new(built))),
                Err(outcome) => Err(outcome),
            }
        }
    }
}

/// A validated record selection: `--input` with a 1-based `--record`, or
/// neither for a static query. Half a selection, a zero index, and
/// `--manifest` with record selection are contradictions, never silent
/// static answers: numbering matches decode's 1-based `record_index`, and
/// `--manifest` binds no decode schema.
fn check_record_selection<'a>(
    input: Option<&'a std::path::PathBuf>,
    record: Option<u64>,
    manifest_path: Option<&std::path::PathBuf>,
) -> Result<Option<(&'a std::path::PathBuf, u64)>, CommandOutcome> {
    match (input, record) {
        (None, None) => Ok(None),
        (Some(_), Some(0)) => Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "--record needs a 1-based record number within --input",
        )),
        (Some(_), None) => Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "--input needs --record <N>: record queries answer inside one selected record",
        )),
        (None, Some(_)) => Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "--record needs --input <FILE>: record queries answer inside one selected record",
        )),
        (Some(path), Some(index)) => {
            if manifest_path.is_some() {
                return Err(refuse(
                    "inspect",
                    crate::subcode::QUERY_CONTRADICTION,
                    "--manifest contradicts --input/--record: record queries decode through COPYBOOK",
                ));
            }
            Ok(Some((path, index)))
        }
    }
}

/// Render one answered ownership query for the requested output format.
///
/// The failure pointer rides human output only: machine answers carry the
/// note's code and message, never local paths.
fn render_query_report(
    output: commands::inspect::InspectQueryFormat,
    report: &copybook::codec::ownership::OwnershipReport,
    hint: Option<&str>,
) -> CommandOutcome {
    let mut rendered = match output {
        commands::inspect::InspectQueryFormat::Human => {
            commands::inspect::render_human_report(report)
        }
        commands::inspect::InspectQueryFormat::Json => {
            match commands::inspect::render_json_report(report) {
                Ok(json) => json,
                Err(error) => return (Err(error), "inspect"),
            }
        }
    };
    if output == commands::inspect::InspectQueryFormat::Human
        && let Some(pointer) = hint
    {
        rendered.push_str(pointer);
        rendered.push('\n');
    }
    match crate::write_stdout_all(rendered.as_bytes()) {
        Ok(()) => (Ok(crate::ExitCode::Ok), "inspect"),
        Err(error) => (Err(anyhow!(error)), "inspect"),
    }
}

/// Exactly one ownership selector: `--payload-byte` or `--field`, never
/// both, never neither.
fn select_ownership_query(
    payload_byte: Option<u32>,
    field: Option<String>,
) -> Result<commands::inspect::OwnershipSelector, CommandOutcome> {
    use commands::inspect::OwnershipSelector;
    match (payload_byte, field) {
        (Some(_), Some(_)) => Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "inspect query needs exactly one of --payload-byte <N> or --field <PATH>",
        )),
        (Some(byte), None) => Ok(OwnershipSelector::PayloadByte(byte)),
        (None, Some(path)) => Ok(OwnershipSelector::FieldPath(path)),
        (None, None) => Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "inspect query needs --payload-byte <N> or --field <PATH>",
        )),
    }
}

/// Source-backed query inputs: a copybook resolved through the same
/// layers as emission, so source queries answer what manifests contain.
struct QuerySource<'a> {
    copybook: &'a std::path::PathBuf,
    profile: Option<&'a std::path::PathBuf>,
    record_format: Option<copybook::codec::RecordFormat>,
    codepage: Option<copybook::codec::Codepage>,
    strict: bool,
    strict_comments: bool,
    dialect: Option<crate::DialectPreference>,
}

/// Resolved source-backed query inputs: the manifest answers static queries,
/// and the schema plus decode options decodes the selected record for
/// record-specific ones. Both come from one resolution, so record answers
/// interpret exactly what decode reports under the same reviewed inputs:
/// framing, codepage, strict mode, decode options, and execution policy.
struct SourceManifest {
    /// Manifest answering the query.
    manifest: copybook::codec::resolved_manifest::ResolvedManifest,
    /// Schema decoding the selected record.
    schema: copybook::core::Schema,
    /// Resolved decode options for record iteration and decoding.
    options: copybook::codec::DecodeOptions,
    /// Resolved execution policy for record framing.
    policy: copybook::codec::ExecutionPolicy,
    /// Copybook file the interpretation resolves from, for human-only
    /// failure pointers that must never enter machine output.
    copybook: std::path::PathBuf,
    /// Whether inline comments were disabled for the run.
    strict_comments: bool,
    /// Resolved ODO `min_count` interpretation, replayed by failure
    /// pointers because `explain` defaults it independently.
    dialect: copybook::core::dialect::Dialect,
}

/// Where an ownership query answers from: a bound manifest document, or a
/// freshly resolved source interpretation. Both sides ride behind boxes:
/// the manifest binds the full layout and the source side additionally
/// carries the schema and decode policy.
enum QueryInput {
    /// Pre-generated manifest document; reads no copybook and no records.
    Manifest(Box<copybook::codec::resolved_manifest::ResolvedManifest>),
    /// Resolved source interpretation; also decodes record selections.
    Source(Box<SourceManifest>),
}

/// Build the manifest for a source-backed ownership query.
fn build_query_manifest(
    source: &QuerySource<'_>,
    feature_flags: &FeatureFlags,
) -> Result<SourceManifest, CommandOutcome> {
    if source.copybook.as_os_str() == "-" {
        return Err(refuse(
            "inspect",
            crate::subcode::QUERY_CONTRADICTION,
            "inspect query needs a copybook file; stdin has no stable source identity",
        ));
    }
    let loaded = match crate::profile_inputs::load_profile(
        source.profile.map(std::path::PathBuf::as_path),
    ) {
        Ok(loaded) => loaded,
        Err(error) => return Err(profile_failure("inspect", &error)),
    };
    let common = match crate::profile_inputs::resolve_common(
        source.record_format,
        source.codepage,
        source.dialect,
        None,
        loaded.as_ref(),
    ) {
        Ok(common) => common,
        Err(error) => return Err(profile_failure("inspect", &error)),
    };
    // Record selection decodes with the same policy decode runs under:
    // `--strict` enables strict mode (inspect carries no `--fail-fast`),
    // the profile supplies framing strictness, the record bound, and the
    // decode-only options. Defaults preserve the direct (profile-less)
    // behavior by construction.
    let strict_mode =
        crate::utils::effective_error_policy(source.strict, false, common.max_errors.value)
            .strict_mode;
    let decode_only = match crate::profile_inputs::resolve_decode(None, None, loaded.as_ref()) {
        Ok(decode_only) => decode_only,
        Err(error) => return Err(profile_failure("inspect", &error)),
    };
    let policy = match crate::profile_inputs::resolve_policy(loaded.as_ref(), strict_mode) {
        Ok(policy) => policy,
        Err(error) => {
            return Err(profile_failure(
                "inspect",
                &crate::profile_inputs::ProfileInputError::Invalid {
                    path: source
                        .profile
                        .map_or("<profile>".to_string(), |path| path.display().to_string()),
                    message: error.to_string(),
                },
            ));
        }
    };
    let options = copybook::codec::DecodeOptions::new()
        .with_format(common.format)
        .with_codepage(common.codepage)
        .with_strict_mode(strict_mode)
        .with_json_number_mode(decode_only.json_number.value)
        .with_unmappable_policy(decode_only.unmappable.value);
    match commands::inspect::build_manifest(
        source.copybook,
        &common,
        loaded.as_ref(),
        source.strict,
        source.strict_comments,
        feature_flags,
    ) {
        Ok((manifest, schema)) => Ok(SourceManifest {
            manifest,
            schema,
            options,
            policy,
            copybook: source.copybook.clone(),
            strict_comments: source.strict_comments,
            dialect: common.dialect,
        }),
        Err(error) => Err((Err(error), "inspect")),
    }
}

/// A refused ownership answer. Dispatch renders it as structured
/// diagnostics with an `Encode` (validation) exit: unknown and ambiguous
/// paths name the fix, and record-only refusals name the missing count or
/// the per-occurrence selection they need instead of guessing.
fn query_refusal(op: &'static str, refusal: commands::inspect::QueryRefusal) -> CommandOutcome {
    use commands::inspect::QueryRefusal as Refusal;
    match refusal {
        Refusal::UnknownField { query } => refuse(
            op,
            crate::subcode::QUERY_UNANSWERABLE,
            &format!(
                "unknown field path '{query}': no field, alias, or condition matches \
                 (short names must name exactly one entry)"
            ),
        ),
        Refusal::AmbiguousField { query, candidates } => refuse(
            op,
            crate::subcode::QUERY_UNANSWERABLE,
            &format!(
                "ambiguous field path '{query}': {} (qualify the full dotted path)",
                candidates.join(", ")
            ),
        ),
        Refusal::MissingRecordCount { table } => refuse(
            op,
            crate::subcode::QUERY_UNANSWERABLE,
            &format!(
                "no record count for ODO table '{table}': counts come from the decoded \
                 record, never from guessing"
            ),
        ),
        Refusal::NestedOdoTable { table } => refuse(
            op,
            crate::subcode::QUERY_UNANSWERABLE,
            &format!(
                "nested ODO table '{table}' needs per-occurrence selection: each ancestor \
                 occurrence holds its own array"
            ),
        ),
    }
}

/// A record selection that cannot be answered. Dispatch renders it as
/// structured diagnostics with an `Encode` (validation) exit: unreadable
/// inputs name the file, short inputs name their length, and unusable
/// counts reuse the query-refusal rendering. Records that fail to decode
/// are not failures: they answer over static bounds with the decoder's
/// refusal attached.
fn record_selection_failure(
    op: &'static str,
    failure: commands::inspect::RecordSelectionFailure,
) -> CommandOutcome {
    use commands::inspect::RecordSelectionFailure as Failure;
    match failure {
        Failure::Unreadable { detail } => {
            refuse(op, crate::subcode::QUERY_INPUT_UNREADABLE, &detail)
        }
        Failure::NoSuchRecord { index, available } => refuse(
            op,
            crate::subcode::QUERY_UNANSWERABLE,
            &format!("record {index}: input holds only {available} records"),
        ),
        Failure::Refused(refusal) => query_refusal(op, refusal),
    }
}

/// Load a manifest document for a manifest-backed ownership query, mapping
/// unreadable files and invalid documents to their guardrail subcodes.
fn load_query_manifest(
    path: &std::path::PathBuf,
) -> Result<copybook::codec::resolved_manifest::ResolvedManifest, CommandOutcome> {
    // Refuse oversize documents before allocating: `from_json` enforces the
    // same bound after the read, so this pre-check only moves the rejection
    // ahead of the allocation. A missing file still falls through to the
    // unreadable refusal below.
    if path.metadata().is_ok_and(|meta| {
        meta.len() > copybook::codec::resolved_manifest::MAX_MANIFEST_BYTES as u64
    }) {
        return Err(refuse(
            "inspect",
            crate::subcode::MANIFEST_INVALID,
            &format!(
                "manifest {} exceeds the {}-byte manifest bound",
                path.display(),
                copybook::codec::resolved_manifest::MAX_MANIFEST_BYTES
            ),
        ));
    }
    let Ok(bytes) = std::fs::read(path) else {
        return Err(refuse(
            "inspect",
            crate::subcode::MANIFEST_UNREADABLE,
            &format!("cannot read manifest {}", path.display()),
        ));
    };
    match copybook::codec::resolved_manifest::ResolvedManifest::from_json(&bytes) {
        Ok(manifest) => Ok(manifest),
        Err(error) => Err(refuse(
            "inspect",
            crate::subcode::MANIFEST_INVALID,
            &format!("cannot parse manifest {}: {error}", path.display()),
        )),
    }
}

/// Inspect with manifest emission: resolve the reviewed inputs with provenance
/// and emit the layout report plus the manifest file.
///
/// Generation never replaces an existing file unless `overwrite` was passed,
/// and never writes a partial manifest: the target guards run before any
/// resolution work, and failures leave no file behind.
#[allow(clippy::too_many_arguments)]
fn run_inspect_emit_manifest(
    copybook: &std::path::PathBuf,
    format: Option<copybook::codec::RecordFormat>,
    codepage: Option<copybook::codec::Codepage>,
    strict: bool,
    strict_comments: bool,
    dialect: Option<crate::DialectPreference>,
    profile: Option<&std::path::PathBuf>,
    manifest_path: &std::path::PathBuf,
    overwrite: bool,
    feature_flags: &copybook::core::FeatureFlags,
) -> CommandOutcome {
    if copybook.as_os_str() == "-" {
        return profile_failure(
            "inspect",
            &crate::profile_inputs::ProfileInputError::Missing {
                message:
                    "--emit-manifest requires a copybook file; stdin has no stable source identity"
                        .to_string(),
            },
        );
    }
    if manifest_path.as_os_str() == "-" {
        return refuse(
            "inspect",
            crate::subcode::EMIT_TARGET_REFUSED,
            "--emit-manifest requires a file path; '-' would mix the manifest with the layout report on stdout",
        );
    } // symlink_metadata (not exists) so a dangling symlink target also refuses
    // cleanly here; anything appearing afterwards still cannot be replaced
    // because publication itself is no-clobber.
    if !overwrite && std::fs::symlink_metadata(manifest_path).is_ok() {
        return refuse(
            "inspect",
            crate::subcode::EMIT_TARGET_REFUSED,
            &format!(
                "refusing to overwrite existing manifest {}; pass --overwrite-manifest to replace it",
                manifest_path.display()
            ),
        );
    }
    if profile.is_none() {
        return profile_failure(
            "inspect",
            &crate::profile_inputs::ProfileInputError::Missing {
                message: "--emit-manifest requires --profile".to_string(),
            },
        );
    }
    let loaded = match crate::profile_inputs::load_profile(profile.map(std::path::PathBuf::as_path))
    {
        Ok(loaded) => loaded,
        Err(error) => return profile_failure("inspect", &error),
    };
    let common = match crate::profile_inputs::resolve_common(
        format,
        codepage,
        dialect,
        None,
        loaded.as_ref(),
    ) {
        Ok(common) => common,
        Err(error) => return profile_failure("inspect", &error),
    };
    (
        commands::inspect::run_with_manifest(
            copybook,
            &common,
            loaded.as_ref(),
            strict,
            strict_comments,
            feature_flags,
            &commands::inspect::ManifestEmission {
                manifest_path,
                overwrite,
            },
        ),
        "inspect",
    )
}

/// Resolve the profile for a determinism comparison and run it.
///
/// The comparison consumes the same resolution as the operating commands
/// (explicit flag, then profile, then ambient environment, then product
/// default), so repeated decode/encode/round-trip runs prove exactly what
/// `decode`/`encode` would run. Determinism carries no `--dialect` or
/// `--max-errors` flags: dialect falls back through profile, environment,
/// and default, and the single-record comparison performs no multi-record
/// error budgeting.
fn run_determinism_command(
    command: &commands::determinism::DeterminismCommand,
    feature_flags: &FeatureFlags,
) -> CommandOutcome {
    let common = commands::determinism::common_args(command);
    let loaded = match crate::profile_inputs::load_profile(common.profile.as_deref()) {
        Ok(loaded) => loaded,
        Err(error) => return profile_failure("determinism", &error),
    };
    let resolved = match crate::profile_inputs::resolve_common(
        common.format,
        common.codepage,
        None, // No --dialect flag: profile, ambient environment, then default.
        None, // No --max-errors flag: a single-record comparison budgets nothing.
        loaded.as_ref(),
    ) {
        Ok(resolved) => resolved,
        Err(error) => return profile_failure("determinism", &error),
    };
    let decode_only =
        match crate::profile_inputs::resolve_decode(common.json_number, None, loaded.as_ref()) {
            Ok(decode_only) => decode_only,
            Err(error) => return profile_failure("determinism", &error),
        };
    let encode_only = match crate::profile_inputs::resolve_encode(loaded.as_ref()) {
        Ok(encode_only) => encode_only,
        Err(error) => return profile_failure("determinism", &error),
    };
    let profile_path = common
        .profile
        .as_ref()
        .map_or("<profile>".to_string(), |path| path.display().to_string());
    // Same inputs as the operating commands' own error-policy computation:
    // determinism carries no --strict/--fail-fast/--max-errors flags, so
    // the direct strict mode is unconditionally false and only a bound
    // profile can supply reviewed framing and record policy.
    let strict_mode = effective_error_policy(false, false, None).strict_mode;
    let execution_policy = match crate::profile_inputs::resolve_policy(loaded.as_ref(), strict_mode)
    {
        Ok(policy) => policy,
        Err(error) => {
            return profile_failure(
                "determinism",
                &crate::profile_inputs::ProfileInputError::Invalid {
                    path: profile_path.clone(),
                    message: error.to_string(),
                },
            );
        }
    };
    let fingerprint = match &loaded {
        Some(profile) => match profile.fingerprint() {
            Ok(fingerprint) => Some(fingerprint),
            Err(error) => {
                return profile_failure(
                    "determinism",
                    &crate::profile_inputs::ProfileInputError::Invalid {
                        path: profile_path,
                        message: error.to_string(),
                    },
                );
            }
        },
        None => None,
    };
    let inputs = commands::determinism::DeterminismInputs {
        format: resolved.format,
        codepage: resolved.codepage,
        dialect: resolved.dialect,
        json_number: decode_only.json_number.value,
        decode_unmappable: decode_only.unmappable.value,
        encode_unmappable: encode_only.unmappable.value,
        execution_policy,
        profile_fingerprint: fingerprint,
    };
    (
        commands::determinism::run(command, &inputs, feature_flags),
        "determinism",
    )
}

fn run_decode_command(
    command: Commands,
    strict_policy: bool,
    feature_flags: &FeatureFlags,
) -> CommandOutcome {
    let Commands::Decode {
        copybook,
        input,
        output,
        profile,
        format,
        codepage,
        json_number,
        strict,
        max_errors,
        fail_fast,
        emit_filler,
        emit_meta,
        emit_raw,
        on_decode_unmappable,
        threads,
        strict_comments,
        preserve_zoned_encoding,
        preferred_zoned_encoding: preferred_zoned_encoding_cli,
        float_format,
        dialect,
        select,
    } = command
    else {
        return dispatch_mismatch("decode");
    };

    let loaded = match crate::profile_inputs::load_profile(profile.as_deref()) {
        Ok(loaded) => loaded,
        Err(error) => return profile_failure("decode", &error),
    };
    let common = match crate::profile_inputs::resolve_common(
        format,
        codepage,
        dialect,
        max_errors,
        loaded.as_ref(),
    ) {
        Ok(common) => common,
        Err(error) => return profile_failure("decode", &error),
    };
    let decode_only = match crate::profile_inputs::resolve_decode(
        json_number,
        on_decode_unmappable,
        loaded.as_ref(),
    ) {
        Ok(decode_only) => decode_only,
        Err(error) => return profile_failure("decode", &error),
    };
    // Same inputs as `decode::run`'s own error-policy computation, so the
    // direct (profile-less) policy agrees with the run by construction.
    let strict_mode =
        effective_error_policy(strict, fail_fast, common.max_errors.value).strict_mode;
    let execution_policy = match crate::profile_inputs::resolve_policy(loaded.as_ref(), strict_mode)
    {
        Ok(policy) => policy,
        Err(error) => {
            return profile_failure(
                "decode",
                &crate::profile_inputs::ProfileInputError::Invalid {
                    path: profile
                        .as_ref()
                        .map_or("<profile>".to_string(), |path| path.display().to_string()),
                    message: error.to_string(),
                },
            );
        }
    };
    (
        commands::decode::run(&commands::decode::DecodeArgs {
            copybook: &copybook,
            input: &input,
            output: &output,
            format: common.format,
            codepage: common.codepage,
            json_number: decode_only.json_number.value,
            strict,
            max_errors: common.max_errors.value,
            fail_fast,
            emit_filler,
            emit_meta,
            emit_raw,
            on_decode_unmappable: decode_only.unmappable.value,
            threads,
            strict_comments,
            preserve_zoned_encoding,
            preferred_zoned_encoding: preferred_zoned_encoding_cli.into(),
            float_format,
            strict_policy,
            execution_policy,
            dialect: common.dialect,
            select: &select,
            feature_flags,
        })
        .map_err(|error| classify_unmappable(error, ExitCode::Data)),
        "decode",
    )
}

fn run_encode_command(command: Commands, feature_flags: &FeatureFlags) -> CommandOutcome {
    let Commands::Encode {
        copybook,
        input,
        output,
        profile,
        format,
        codepage,
        use_raw,
        bwz_encode,
        strict,
        max_errors,
        fail_fast,
        no_fail_fast,
        threads,
        coerce_numbers,
        strict_comments,
        zoned_encoding_override,
        float_format,
        text_terminator,
        dialect,
        select,
    } = command
    else {
        return dispatch_mismatch("encode");
    };

    let loaded = match crate::profile_inputs::load_profile(profile.as_deref()) {
        Ok(loaded) => loaded,
        Err(error) => return profile_failure("encode", &error),
    };
    let common = match crate::profile_inputs::resolve_common(
        format,
        codepage,
        dialect,
        max_errors,
        loaded.as_ref(),
    ) {
        Ok(common) => common,
        Err(error) => return profile_failure("encode", &error),
    };
    let encode_only = match crate::profile_inputs::resolve_encode(loaded.as_ref()) {
        Ok(encode_only) => encode_only,
        Err(error) => return profile_failure("encode", &error),
    };
    // Same inputs as `encode::run`'s own error-policy computation, so the
    // direct (profile-less) policy agrees with the run by construction.
    let strict_mode =
        effective_error_policy(strict, fail_fast || !no_fail_fast, common.max_errors.value)
            .strict_mode;
    let execution_policy = match crate::profile_inputs::resolve_policy(loaded.as_ref(), strict_mode)
    {
        Ok(policy) => policy,
        Err(error) => {
            return profile_failure(
                "encode",
                &crate::profile_inputs::ProfileInputError::Invalid {
                    path: profile
                        .as_ref()
                        .map_or("<profile>".to_string(), |path| path.display().to_string()),
                    message: error.to_string(),
                },
            );
        }
    };
    (
        commands::encode::run(
            &copybook,
            &input,
            &output,
            &commands::encode::EncodeCliOptions {
                format: common.format,
                codepage: common.codepage,
                use_raw,
                bwz_encode,
                strict,
                max_errors: common.max_errors.value,
                execution_policy,
                // Stopping on the first failure is the default, so only `--no-fail-fast`
                // changes anything. clap rejects the two together, so this cannot be
                // ambiguous.
                fail_fast: fail_fast || !no_fail_fast,
                threads,
                coerce_numbers,
                strict_comments,
                zoned_encoding_override,
                float_format,
                text_terminator,
                dialect: common.dialect,
                select: &select,
                on_encode_unmappable: encode_only.unmappable.value,
            },
            feature_flags,
        )
        .map_err(|error| classify_unmappable(error, ExitCode::Encode)),
        "encode",
    )
}

#[cfg(feature = "audit")]
fn run_audit_command(command: Commands, feature_flags: &FeatureFlags) -> CommandOutcome {
    let Commands::Audit { audit_command } = command else {
        return dispatch_mismatch("audit");
    };

    let runtime = match tokio::runtime::Runtime::new() {
        Ok(runtime) => runtime,
        Err(err) => return (Err(anyhow!(err)), "audit"),
    };
    (
        runtime
            .block_on(commands::audit::run(audit_command, feature_flags))
            .map_err(|err| anyhow!(err)),
        "audit",
    )
}

fn run_verify_command(command: Commands, feature_flags: &FeatureFlags) -> CommandOutcome {
    let Commands::Verify {
        copybook,
        input,
        report,
        profile,
        format,
        codepage,
        strict,
        max_errors,
        sample,
        strict_comments,
        dialect,
        select,
    } = command
    else {
        return dispatch_mismatch("verify");
    };

    let loaded = match crate::profile_inputs::load_profile(profile.as_deref()) {
        Ok(loaded) => loaded,
        Err(error) => return profile_failure("verify", &error),
    };
    let common = match crate::profile_inputs::resolve_common(
        format,
        codepage,
        dialect,
        max_errors,
        loaded.as_ref(),
    ) {
        Ok(common) => common,
        Err(error) => return profile_failure("verify", &error),
    };
    // Verify has no `--on-decode-unmappable` flag, but a profile that decode
    // accepts must mean the same thing here.
    let decode_only = match crate::profile_inputs::resolve_decode(None, None, loaded.as_ref()) {
        Ok(decode_only) => decode_only,
        Err(error) => return profile_failure("verify", &error),
    };
    // Verify's strict mode is the flag itself, matching `verify::run`.
    let execution_policy = match crate::profile_inputs::resolve_policy(loaded.as_ref(), strict) {
        Ok(policy) => policy,
        Err(error) => {
            return profile_failure(
                "verify",
                &crate::profile_inputs::ProfileInputError::Invalid {
                    path: profile
                        .as_ref()
                        .map_or("<profile>".to_string(), |path| path.display().to_string()),
                    message: error.to_string(),
                },
            );
        }
    };
    // Verify keeps its historical default budget of 10 when neither a flag
    // nor a profile sets one.
    let value = common.max_errors.value.unwrap_or(10);
    let Ok(normalized_max_errors) = u32::try_from(value) else {
        return (
            Err(anyhow!(
                "--max-errors must be between 0 and {} (received {value})",
                u32::MAX
            )),
            "verify",
        );
    };

    let opts = commands::verify::VerifyOptions {
        format: common.format,
        codepage: common.codepage,
        strict,
        max_errors: normalized_max_errors,
        sample: sample.unwrap_or(5),
        strict_comments,
        execution_policy,
        on_decode_unmappable: decode_only.unmappable.value,
        dialect: common.dialect,
        select: &select,
    };
    (
        commands::verify::run(&copybook, &input, report, &opts, feature_flags),
        "verify",
    )
}
