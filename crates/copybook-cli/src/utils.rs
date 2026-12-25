// SPDX-License-Identifier: AGPL-3.0-or-later
//! Utility functions for CLI operations

use crate::exit_codes::ExitCode;
use copybook::codec::RunSummary;
use copybook::core::{
    Error as CoreError, ErrorCode, FeatureFlags, ParseOptions, Schema,
    parse_copybook_with_feature_flags,
};
use std::fmt::Write as FmtWrite;
use std::fs;
use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};
use tempfile::NamedTempFile;
use tracing::{debug, info};

/// Effective error handling derived from CLI `strict`, `max_errors`, and `fail_fast` flags.
pub struct ErrorPolicy {
    pub strict_mode: bool,
    pub max_errors: Option<u64>,
}

/// Normalize strict/error-limit flags shared by encode and decode commands.
#[must_use]
pub const fn effective_error_policy(
    strict: bool,
    fail_fast: bool,
    max_errors: Option<u64>,
) -> ErrorPolicy {
    ErrorPolicy {
        strict_mode: strict || fail_fast,
        max_errors: if fail_fast { Some(1) } else { max_errors },
    }
}

/// Emit the common strict-comments informational trace used by CLI commands.
pub fn log_strict_comments(strict_comments: bool) {
    if strict_comments {
        info!("Inline comments (*>) disabled (COBOL-85 compatibility)");
    }
}

/// Read, parse, and optionally project a copybook schema.
///
/// This consolidates the parse/projection pipeline shared by commands that
/// transform data using a copybook.
///
/// # Errors
///
/// Returns an error when the copybook cannot be read, parsed, or projected.
pub fn parse_projected_schema(
    copybook: &Path,
    config: &ParseOptionsConfig,
    select_args: &[String],
    feature_flags: &FeatureFlags,
) -> anyhow::Result<Schema> {
    let copybook_text = read_input_or_stdin(InputRole::Copybook, copybook)?;
    let parse_options = build_parse_options(config);
    // #656 Phase D: CLI-resolved flags passed explicitly; no global state.
    let schema = parse_copybook_with_feature_flags(&copybook_text, &parse_options, feature_flags)?;
    apply_field_projection(schema, select_args)
}

/// Parse --select arguments (supports comma-separated and multiple flags)
///
/// This function handles both comma-separated field names in a single argument
/// and multiple --select flags, returning a deduplicated list of field names.
///
/// # Examples
///
/// ```ignore
/// // From "--select FIELD1,FIELD2"
/// let args = vec!["FIELD1,FIELD2".to_string()];
/// assert_eq!(parse_selectors(&args), vec!["FIELD1", "FIELD2"]);
///
/// // From "--select FIELD1 --select FIELD2"
/// let args = vec!["FIELD1".to_string(), "FIELD2".to_string()];
/// assert_eq!(parse_selectors(&args), vec!["FIELD1", "FIELD2"]);
/// ```
pub fn parse_selectors(select_args: &[String]) -> Vec<String> {
    use std::collections::BTreeSet;
    select_args
        .iter()
        .flat_map(|s| s.split(','))
        .map(|s| s.trim().to_string())
        .filter(|s| !s.is_empty())
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect()
}

/// Apply field projection to a schema if selectors are provided
///
/// Returns the original schema if no selectors are provided, or a projected
/// schema containing only the selected fields (and their dependencies like
/// ODO counters).
///
/// # Errors
///
/// Returns an error if projection fails (e.g., field not found, invalid ODO
/// dependency).
pub fn apply_field_projection(schema: Schema, select_args: &[String]) -> anyhow::Result<Schema> {
    if select_args.is_empty() {
        return Ok(schema);
    }

    let selectors = parse_selectors(select_args);
    info!(
        "Applying field projection with {} selectors",
        selectors.len()
    );
    copybook::core::project_schema(&schema, &selectors).map_err(|err| {
        // Keep the typed error in the chain: its family decides the exit code.
        let message =
            format!("Failed to apply field projection with selectors {selectors:?}: {err}");
        anyhow::Error::new(err).context(message)
    })
}

/// Configuration for building `ParseOptions` from CLI arguments
pub struct ParseOptionsConfig<'a> {
    pub strict: bool,
    pub strict_comments: bool,
    pub codepage: &'a str,
    pub emit_filler: bool,
    pub dialect: copybook::core::dialect::Dialect,
}

/// Build `ParseOptions` from CLI configuration
///
/// This consolidates the common pattern of building `ParseOptions` across
/// different CLI commands.
pub fn build_parse_options(config: &ParseOptionsConfig) -> ParseOptions {
    ParseOptions {
        strict_comments: config.strict_comments,
        strict: config.strict,
        codepage: config.codepage.to_string(),
        emit_filler: config.emit_filler,
        allow_inline_comments: !config.strict_comments,
        dialect: config.dialect,
    }
}

/// Whether an output path names an existing file that the run also reads.
///
/// Both sides are resolved first, so `./data.bin`, a symlink, or different
/// case on a case-insensitive filesystem still counts as the same file.
/// Devices are not files that writing would destroy, and `-` is stdout.
pub fn same_file(output: &Path, input: &Path) -> bool {
    output != Path::new("-")
        && fs::canonicalize(output).is_ok_and(|output| {
            output.is_file() && fs::canonicalize(input).is_ok_and(|input| input == output)
        })
}

/// Stdout that remembers whether its reader went away.
struct StdoutStream {
    stdout: io::StdoutLock<'static>,
    consumer_closed: bool,
}

impl StdoutStream {
    fn note<T>(&mut self, result: io::Result<T>) -> io::Result<T> {
        self.consumer_closed |= result.as_ref().is_err_and(crate::is_consumer_closed);
        result
    }
}

impl Write for StdoutStream {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        let result = self.stdout.write(buf);
        self.note(result)
    }

    fn flush(&mut self) -> io::Result<()> {
        let result = self.stdout.flush();
        self.note(result)
    }
}

/// Run a streaming transformation, writing either to stdout (`-`) or atomically to a file.
///
/// A file target is only replaced when `publish` accepts the result; otherwise
/// the output is discarded and the target stays as it was.
///
/// Returns the result and whether it went to stdout, or `None` when the stdout
/// reader closed the pipe: the consumer has all it wants, so the run stops
/// early without being a failure.
///
/// # Errors
///
/// Returns an error when input cannot be opened, the transformation fails, or the
/// output cannot be written.
pub fn run_with_output<T, F, P>(
    input: &Path,
    output: &Path,
    process: F,
    publish: P,
) -> anyhow::Result<Option<(T, bool)>>
where
    F: FnOnce(fs::File, &mut dyn Write) -> anyhow::Result<T>,
    P: FnOnce(&T) -> bool,
{
    let input_file =
        fs::File::open(input).map_err(|e| file_read_error(InputRole::Input, input, &e))?;

    if output == Path::new("-") {
        let mut stream = StdoutStream {
            stdout: io::stdout().lock(),
            consumer_closed: false,
        };
        let result = process(input_file, &mut stream).and_then(|value| {
            stream.flush()?;
            Ok((value, true))
        });
        if stream.consumer_closed {
            return Ok(None);
        }
        return result.map(Some);
    }

    let value = write_output(output, |writer| process(input_file, writer), publish)?;
    Ok(Some((value, false)))
}

/// Controls how issue counts are printed in a processing summary.
#[derive(Clone, Copy)]
pub struct SummaryIssueCountStyle {
    pub show_zero_counts: bool,
    pub repeat_nonzero_counts: bool,
}

/// Append the standard encode/decode processing summary to `output`.
///
/// # Errors
///
/// Returns a formatting error if writing to the provided string fails.
pub fn append_processing_summary(
    output: &mut String,
    title: &str,
    summary: &RunSummary,
    issue_style: SummaryIssueCountStyle,
) -> std::fmt::Result {
    writeln!(output, "=== {title} Summary ===")?;
    writeln!(output, "Records processed: {}", summary.records_processed)?;
    if issue_style.show_zero_counts || summary.records_with_errors > 0 {
        writeln!(
            output,
            "Records with errors: {}",
            summary.records_with_errors
        )?;
    }
    if issue_style.show_zero_counts || summary.warnings > 0 {
        writeln!(output, "Warnings: {}", summary.warnings)?;
    }
    writeln!(output, "Processing time: {}ms", summary.processing_time_ms)?;
    writeln!(output, "Bytes processed: {}", summary.bytes_processed)?;
    writeln!(output, "Throughput: {:.2} MB/s", summary.throughput_mbps)?;

    if issue_style.repeat_nonzero_counts {
        if summary.has_warnings() {
            writeln!(output, "Warnings: {}", summary.warnings)?;
        }
        if summary.has_errors() {
            writeln!(
                output,
                "Records with errors: {}",
                summary.records_with_errors
            )?;
        }
    }

    Ok(())
}

/// Append the record failures a run captured, so the operator can see which
/// records failed and why instead of only how many.
///
/// Writes nothing when the run recorded no failures. The codec retains the
/// first `MAX_CAPTURED_FAILURES`; any beyond that are reported as a remainder.
pub fn append_record_failures(output: &mut String, summary: &RunSummary) -> std::fmt::Result {
    if summary.failures.is_empty() {
        return Ok(());
    }

    writeln!(output)?;
    writeln!(output, "Failed records:")?;
    for failure in &summary.failures {
        writeln!(output, "  {failure}")?;
    }

    let remaining = summary.undisclosed_failure_count();
    if remaining > 0 {
        writeln!(output, "  ... and {remaining} more")?;
    }

    Ok(())
}

/// Atomically write data to a file using temporary file + rename
///
/// This ensures that the output file is either completely written or not present at all,
/// preventing partial writes from being visible to other processes.
///
/// # Errors
///
/// Returns an error if the temporary file cannot be created, written to, or renamed.
pub fn atomic_write<P: AsRef<Path>, F>(path: P, write_fn: F) -> io::Result<()>
where
    F: FnOnce(&mut dyn Write) -> io::Result<()>,
{
    write_output(path.as_ref(), write_fn, |()| true)
}

/// Write an output file through a sibling temporary file, replacing `path`
/// only when `write_fn` succeeds and `publish` accepts its result.
///
/// Devices and pipes hold no content to protect and must not be replaced by a
/// regular file, so they are written directly.
fn write_output<T, E, F, P>(path: &Path, write_fn: F, publish: P) -> Result<T, E>
where
    E: From<io::Error>,
    F: FnOnce(&mut dyn Write) -> Result<T, E>,
    P: FnOnce(&T) -> bool,
{
    if is_device(path) {
        debug!("Writing directly to device: {path:?}");
        let mut device = fs::OpenOptions::new().write(true).open(path)?;
        let value = write_fn(&mut device)?;
        device.flush()?;
        return Ok(value);
    }

    let target = follow_links(path);
    let mut temp_file = temp_file_beside(&target)?;

    debug!("Writing to temporary file: {:?}", temp_file.path());

    // Write data to temporary file
    let value = write_fn(&mut temp_file)?;
    if !publish(&value) {
        return Ok(value);
    }

    // Ensure all data is written to disk
    temp_file.flush()?;
    temp_file.as_file().sync_all()?;

    // An overwritten file keeps its mode, as it would with a shell redirection.
    #[cfg(unix)]
    if let Ok(existing) = fs::metadata(&target) {
        temp_file
            .as_file()
            .set_permissions(existing.permissions())?;
    }

    // Atomically rename temporary file to target
    debug!("Renaming {:?} to {:?}", temp_file.path(), target);
    temp_file.persist(&target).map_err(|error| error.error)?;

    Ok(value)
}

/// Whether `path` is an existing device or pipe such as `/dev/null`.
///
/// Windows cannot report metadata for its device names (`NUL`), so there any
/// failure other than a missing or inaccessible file means a device.
fn is_device(path: &Path) -> bool {
    match fs::metadata(path) {
        Ok(metadata) => !metadata.is_file() && !metadata.is_dir(),
        Err(error) => {
            cfg!(windows)
                && !matches!(
                    error.kind(),
                    io::ErrorKind::NotFound | io::ErrorKind::PermissionDenied
                )
        }
    }
}

/// Resolve symlinks, so that writing through a link updates its target. The
/// target need not exist.
fn follow_links(path: &Path) -> PathBuf {
    // The depth at which Linux gives up on a chain of links.
    const MAX_LINKS: usize = 40;

    let mut target = path.to_path_buf();
    for _ in 0..MAX_LINKS {
        let Ok(next) = fs::read_link(&target) else {
            break;
        };
        target = target.parent().unwrap_or(Path::new("")).join(next);
    }
    target
}

/// Stage beside the target for same-filesystem publication. Keep the
/// tempfile default (0600 or stricter on Unix), including for a new path.
/// Conversion outputs may contain complete source records.
fn temp_file_beside(target: &Path) -> io::Result<NamedTempFile> {
    NamedTempFile::new_in(target.parent().unwrap_or(Path::new(".")))
}

/// Atomically write data to a file that must not already exist.
///
/// Like [`atomic_write`], the payload lands in a sibling temporary file that
/// is synced before publication, so readers never observe a partial file.
/// Unlike [`atomic_write`], publication uses a hard link instead of a rename:
/// the link fails when the target already exists (including a dangling
/// symlink, which existence checks miss) and wins no race against a
/// concurrent creator, so the no-overwrite contract holds even when the
/// target appears after the caller looked. The temporary file is removed
/// either way.
///
/// # Errors
///
/// Returns an error if the temporary file cannot be created, written to, or
/// synced, or if the target already exists when the link is published (the
/// latter surfaces as [`ErrorKind::AlreadyExists`](io::ErrorKind::AlreadyExists)).
pub fn atomic_write_new<P: AsRef<Path>, F>(path: P, write_fn: F) -> io::Result<()>
where
    F: FnOnce(&mut dyn Write) -> io::Result<()>,
{
    let path = path.as_ref();

    let mut temp_file = temp_file_beside(path)?;

    debug!("Writing to temporary file: {:?}", temp_file.path());

    // Write data to temporary file
    write_fn(&mut temp_file)?;

    // Ensure all data is written to disk
    temp_file.flush()?;
    temp_file.as_file().sync_all()?;

    // Publish atomically without replacing: hard links fail when the target
    // exists instead of silently destroying it.
    debug!("Linking {:?} to {:?}", temp_file.path(), path);
    std::fs::hard_link(temp_file.path(), path)?;

    Ok(())
}

/// Create a temporary file path for atomic operations
///
/// This generates a temporary file name in the same directory as the target file
/// with a .tmp suffix and random component.
#[cfg(test)]
#[allow(clippy::expect_used)]
#[allow(clippy::unwrap_used)]
fn temp_path_for(target: &Path) -> PathBuf {
    let mut temp_name = target
        .file_name()
        .unwrap_or_else(|| std::ffi::OsStr::new("output"))
        .to_os_string();
    temp_name.push(".tmp");

    if let Some(parent) = target.parent() {
        parent.join(temp_name)
    } else {
        PathBuf::from(temp_name)
    }
}
/// Determine the exit code of a completed run.
///
/// Warnings alone succeed. Otherwise the most severe family among all record
/// failures decides, as it does for fatal errors. `failure_code` covers
/// families without an exit code of their own.
pub fn determine_exit_code(summary: &RunSummary, failure_code: ExitCode) -> ExitCode {
    if !summary.has_errors() {
        return ExitCode::Ok;
    }
    summary
        .failed_families
        .iter()
        .map(|family| ExitCode::from_family_prefix(family).unwrap_or(failure_code))
        .max_by_key(|code| code.precedence())
        .unwrap_or(failure_code)
}

/// Read file content from path or stdin if path is "-"
///
/// This function provides portable stdin support by accepting "-" as a special path.
/// When the path is "-", it reads from stdin instead of a file.
///
/// # Errors
///
/// Returns an error if the file cannot be read or if stdin reading fails.
/// Describe a file the user named on the command line, so a failure to open it can
/// say *which* file and *which* argument it came from.
#[derive(Clone, Copy)]
pub enum InputRole {
    /// The `<COPYBOOK>` positional argument.
    Copybook,
    /// The `<INPUT>` positional argument (data or JSONL).
    Input,
}

impl InputRole {
    const fn label(self) -> &'static str {
        match self {
            InputRole::Copybook => "copybook",
            InputRole::Input => "input file",
        }
    }
}

/// Turn a file-open/read failure into a `CBKF001_FILE_READ_ERROR` naming the path.
///
/// A bare `io::Error` reaching the top level prints as an unattributed
/// "No such file or directory (os error 2)" and, carrying no CBK* family, maps to
/// `ExitCode::Internal` — reporting a mistyped path as a bug in copybook-rs.
pub fn file_read_error(role: InputRole, path: &Path, error: &io::Error) -> CoreError {
    CoreError::new(
        ErrorCode::CBKF001_FILE_READ_ERROR,
        format!(
            "failed to read {} '{}': {error}",
            role.label(),
            path.display()
        ),
    )
}

/// Read a user-named file (or stdin for `-`), attributing any failure to the path.
///
/// # Errors
///
/// Returns [`ErrorCode::CBKF001_FILE_READ_ERROR`] naming the path and the argument
/// it came from when the file cannot be read.
pub fn read_input_or_stdin(role: InputRole, path: &Path) -> Result<String, CoreError> {
    read_file_or_stdin(path).map_err(|error| file_read_error(role, path, &error))
}

pub fn read_file_or_stdin<P: AsRef<Path>>(path: P) -> io::Result<String> {
    let path = path.as_ref();

    if path == Path::new("-") {
        debug!("Reading from stdin");
        let mut buffer = String::new();
        io::stdin().read_to_string(&mut buffer)?;
        Ok(buffer)
    } else {
        debug!("Reading from file: {:?}", path);
        std::fs::read_to_string(path)
    }
}

/// Print the identity-form explain hint for a fatal failure: the exact
/// `explain` command for the stable code. Copybook-side commands (parse,
/// inspect) use this shape; data-side failures point at occurrence mode
/// instead, because their context lives in binary records.
pub fn print_identity_hint(code: &str) {
    let _ = crate::write_stderr_all(
        format!("  Explain a failure: copybook explain {code}\n").as_bytes(),
    );
}

#[cfg(test)]
#[allow(clippy::expect_used)]
#[allow(clippy::unwrap_used)]
mod tests {
    use super::*;
    use anyhow::Result;
    use std::fs;
    use tempfile::tempdir;

    #[test]
    fn test_atomic_write_success() -> Result<()> {
        let temp_dir = tempdir()?;
        let target_path = temp_dir.path().join("test.txt");

        atomic_write(&target_path, |writer| {
            writer.write_all(b"Hello, world!")?;
            #[cfg(unix)]
            {
                use std::os::unix::fs::PermissionsExt as _;
                let staged = fs::read_dir(temp_dir.path())?
                    .next()
                    .ok_or_else(|| io::Error::other("missing staged file"))??;
                if staged.metadata()?.permissions().mode() & 0o077 != 0 {
                    return Err(io::Error::other(
                        "staged output grants group or other access",
                    ));
                }
            }
            Ok(())
        })?;

        let content = fs::read_to_string(&target_path)?;
        anyhow::ensure!(content == "Hello, world!");
        Ok(())
    }

    #[test]
    fn test_atomic_write_failure_leaves_no_file() -> Result<()> {
        let temp_dir = tempdir()?;
        let target_path = temp_dir.path().join("test.txt");

        let result = atomic_write(&target_path, |_writer| {
            Err(io::Error::other("Simulated error"))
        });

        assert!(result.is_err());
        assert!(!target_path.exists());
        Ok(())
    }

    #[test]
    fn test_atomic_write_new_writes_fresh_target() -> Result<()> {
        let temp_dir = tempdir()?;
        let target_path = temp_dir.path().join("test.txt");

        let result = atomic_write_new(&target_path, |writer| writer.write_all(b"Hello, world!"));

        assert!(result.is_ok());
        let content = fs::read_to_string(&target_path)?;
        assert_eq!(content, "Hello, world!");
        Ok(())
    }

    #[test]
    fn test_atomic_write_new_refuses_existing_target() -> Result<()> {
        let temp_dir = tempdir()?;
        let target_path = temp_dir.path().join("test.txt");
        fs::write(&target_path, b"original")?;

        let result = atomic_write_new(&target_path, |writer| writer.write_all(b"replacement"));

        let error = result.expect_err("existing target refuses");
        assert_eq!(error.kind(), io::ErrorKind::AlreadyExists);
        let content = fs::read_to_string(&target_path)?;
        assert_eq!(content, "original");
        Ok(())
    }

    #[test]
    #[cfg(unix)]
    fn test_atomic_write_new_refuses_dangling_symlink() -> Result<()> {
        let temp_dir = tempdir()?;
        let target_path = temp_dir.path().join("test.txt");
        std::os::unix::fs::symlink("nowhere", &target_path)?;

        let result = atomic_write_new(&target_path, |writer| writer.write_all(b"replacement"));

        let error = result.expect_err("dangling symlink refuses");
        assert_eq!(error.kind(), io::ErrorKind::AlreadyExists);
        assert!(fs::symlink_metadata(&target_path)?.is_symlink());
        Ok(())
    }

    #[test]
    fn test_determine_exit_code() {
        let mut summary = RunSummary {
            warnings: 1,
            ..RunSummary::default()
        };
        assert_eq!(determine_exit_code(&summary, ExitCode::Data), ExitCode::Ok);

        // A family without its own exit code takes the command's.
        let unmappable = CoreError::new(ErrorCode::CBKC301_INVALID_EBCDIC_BYTE, "bad byte");
        summary.note_failure(1, &unmappable);
        assert_eq!(
            determine_exit_code(&summary, ExitCode::Encode),
            ExitCode::Encode
        );

        // The most severe family wins, whatever the order.
        let framing = CoreError::new(ErrorCode::CBKF221_RDW_UNDERFLOW, "short record");
        let number = CoreError::new(ErrorCode::CBKD411_ZONED_BAD_SIGN, "bad sign");
        summary.note_failure(2, &framing);
        summary.note_failure(3, &number);
        assert_eq!(
            determine_exit_code(&summary, ExitCode::Data),
            ExitCode::Format
        );
    }

    #[test]
    fn test_effective_error_policy() {
        let lenient = effective_error_policy(false, false, Some(25));
        assert!(!lenient.strict_mode);
        assert_eq!(lenient.max_errors, Some(25));

        let fail_fast = effective_error_policy(false, true, Some(25));
        assert!(fail_fast.strict_mode);
        assert_eq!(fail_fast.max_errors, Some(1));

        let strict = effective_error_policy(true, false, None);
        assert!(strict.strict_mode);
        assert_eq!(strict.max_errors, None);
    }

    #[test]
    fn test_append_processing_summary_styles() -> Result<()> {
        let summary = RunSummary {
            records_processed: 3,
            records_with_errors: 1,
            warnings: 2,
            processing_time_ms: 42,
            bytes_processed: 2048,
            throughput_mbps: 1.5,
            ..RunSummary::default()
        };

        let mut encode_summary = String::new();
        append_processing_summary(
            &mut encode_summary,
            "Encode",
            &summary,
            SummaryIssueCountStyle {
                show_zero_counts: false,
                repeat_nonzero_counts: false,
            },
        )?;
        assert!(encode_summary.contains("=== Encode Summary ==="));
        assert_eq!(encode_summary.matches("Warnings: 2").count(), 1);
        assert_eq!(encode_summary.matches("Records with errors: 1").count(), 1);

        let mut decode_summary = String::new();
        append_processing_summary(
            &mut decode_summary,
            "Decode",
            &summary,
            SummaryIssueCountStyle {
                show_zero_counts: true,
                repeat_nonzero_counts: true,
            },
        )?;
        assert!(decode_summary.contains("=== Decode Summary ==="));
        assert_eq!(decode_summary.matches("Warnings: 2").count(), 2);
        assert_eq!(decode_summary.matches("Records with errors: 1").count(), 2);
        Ok(())
    }

    #[test]
    fn test_append_processing_summary_zero_counts() -> Result<()> {
        let summary = RunSummary {
            records_processed: 3,
            processing_time_ms: 42,
            bytes_processed: 2048,
            throughput_mbps: 1.5,
            ..RunSummary::default()
        };

        let mut encode_summary = String::new();
        append_processing_summary(
            &mut encode_summary,
            "Encode",
            &summary,
            SummaryIssueCountStyle {
                show_zero_counts: false,
                repeat_nonzero_counts: false,
            },
        )?;
        assert!(!encode_summary.contains("Warnings: 0"));
        assert!(!encode_summary.contains("Records with errors: 0"));

        let mut decode_summary = String::new();
        append_processing_summary(
            &mut decode_summary,
            "Decode",
            &summary,
            SummaryIssueCountStyle {
                show_zero_counts: true,
                repeat_nonzero_counts: true,
            },
        )?;
        assert_eq!(decode_summary.matches("Warnings: 0").count(), 1);
        assert_eq!(decode_summary.matches("Records with errors: 0").count(), 1);
        Ok(())
    }

    #[test]
    fn test_temp_path_for() {
        let target = Path::new("/path/to/output.jsonl");
        let temp = temp_path_for(target);
        assert_eq!(temp, Path::new("/path/to/output.jsonl.tmp"));

        let target = Path::new("output.jsonl");
        let temp = temp_path_for(target);
        assert_eq!(temp, Path::new("output.jsonl.tmp"));
    }
}
