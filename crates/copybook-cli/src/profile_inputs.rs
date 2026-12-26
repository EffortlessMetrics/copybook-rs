// SPDX-License-Identifier: AGPL-3.0-or-later
//! Interpretation-profile input resolution for CLI operations.
//!
//! Resolve each field from the command flag, reviewed profile (`--profile`),
//! ambient environment or product default. A flag that disagrees with the
//! profile is a contradiction. See
//! [`copybook::codec::options::resolve`] for the layer ordering.

use crate::cli_config::DialectPreference;
use copybook::codec::options::profile::{InterpretationProfile, MAX_PROFILE_BYTES, ReservedPolicy};
use copybook::codec::options::resolve::{ConflictError, OptionSource, Resolved, resolve_field};
use copybook::codec::{
    Codepage, ExecutionPolicy, JsonNumberMode, PolicyError, RecordFormat, UnmappablePolicy,
};
use copybook::core::dialect::Dialect;
use std::io::Read as _;
use std::path::Path;

/// Profile keys a flag conflict names. The corresponding command flag is the
/// same concept in flag spelling (`framing.kind` is `--format`,
/// `representation.codepage` is `--codepage`, `decode.json_numbers` is `--json-number`,
/// `decode.unmappable` is `--on-decode-unmappable`, `source.dialect` is
/// `--dialect`, `limits.maximum_errors` is `--max-errors`); the full mapping
/// lives in `docs/CLI_REFERENCE.md`.
const FORMAT_PROFILE_KEY: &str = "framing.kind";
const CODEPAGE_PROFILE_KEY: &str = "representation.codepage";
const JSON_NUMBERS_PROFILE_KEY: &str = "decode.json_numbers";
const UNMAPPABLE_PROFILE_KEY: &str = "decode.unmappable";
const ENCODE_UNMAPPABLE_PROFILE_KEY: &str = "encode.unmappable";
const DIALECT_PROFILE_KEY: &str = "source.dialect";
const MAX_ERRORS_PROFILE_KEY: &str = "limits.maximum_errors";

/// Effective framing and policy inputs shared by profile-aware operations.
///
/// Keep the selected layer alongside each value until dispatch. The layout
/// manifest binds framing, codepage, dialect and the record bound. The error
/// budget belongs to the operation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct ResolvedCommonInputs {
    /// Effective record framing.
    pub format: RecordFormat,
    /// Layer that supplied [`Self::format`].
    pub format_source: OptionSource,
    /// Effective character encoding.
    pub codepage: Codepage,
    /// Layer that supplied [`Self::codepage`].
    pub codepage_source: OptionSource,
    /// Effective ODO `min_count` interpretation.
    pub dialect: Dialect,
    /// Layer that supplied [`Self::dialect`].
    pub dialect_source: OptionSource,
    /// Selected error budget, before strict or fail-fast policy. A default
    /// `None` leaves the command's own fallback intact (e.g. 10 examples
    /// for verify), distinct from an explicit limit of zero.
    pub max_errors: Resolved<Option<u64>>,
    /// Effective record bound with provenance (`None` when the run is
    /// uncapped: no profile supplies `limits.maximum_record_length`).
    pub record_bound: Option<Resolved<u64>>,
}

/// Build the execution policy for a run: reviewed profile values when a
/// profile is present, otherwise legacy direct behavior under the effective
/// strict mode.
///
/// # Errors
///
/// Returns [`PolicyError`] when a reviewed record bound is zero or exceeds
/// the profile schema maximum. The profile parser already rejects both, so
/// this only fires for programmatically built profiles; callers fail before
/// I/O rather than run uncapped.
pub(crate) fn resolve_policy(
    profile: Option<&InterpretationProfile>,
    strict_mode: bool,
) -> Result<ExecutionPolicy, PolicyError> {
    match profile {
        Some(resolved) => ExecutionPolicy::reviewed(
            resolved.framing.reserved_bytes == ReservedPolicy::Strict,
            resolved.limits.maximum_record_length,
        ),
        None => Ok(ExecutionPolicy::direct(strict_mode)),
    }
}

/// Effective decode-only inputs covered by the profile.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct ResolvedDecodeInputs {
    /// Effective JSON number representation.
    pub json_number: Resolved<JsonNumberMode>,
    /// Effective unmappable-character policy.
    pub unmappable: Resolved<UnmappablePolicy>,
}

/// A `--profile` failure: unreadable/invalid document, a flag conflict, or a
/// missing required value. Dispatch renders this as structured diagnostics
/// with an `Encode` (validation) exit, never as an internal error.
#[derive(Debug)]
pub(crate) enum ProfileInputError {
    /// The profile file cannot be read.
    Unreadable { path: String, message: String },
    /// The profile file is not valid TOML or fails validation.
    Invalid { path: String, message: String },
    /// An explicit flag disagrees with the profile value.
    Conflict(ConflictError),
    /// A required value is missing and no layer supplies it.
    Missing { message: String },
    /// An environment input names no known value.
    Env(crate::cli_config::DialectEnvError),
}

impl std::fmt::Display for ProfileInputError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Unreadable { path, message } => {
                write!(formatter, "cannot read profile {path}: {message}")
            }
            Self::Invalid { path, message } => {
                write!(formatter, "invalid profile {path}: {message}")
            }
            Self::Conflict(conflict) => write!(formatter, "{conflict}"),
            Self::Missing { message, .. } => write!(formatter, "{message}"),
            Self::Env(error) => write!(formatter, "{error}"),
        }
    }
}

impl ProfileInputError {
    /// Machine sub-code for structured diagnostics (`4xx` policy range).
    pub(crate) fn subcode(&self) -> u16 {
        match self {
            Self::Unreadable { .. } => crate::subcode::PROFILE_UNREADABLE,
            Self::Invalid { .. } | Self::Missing { .. } => crate::subcode::PROFILE_INVALID,
            Self::Conflict(_) => crate::subcode::PROFILE_CONFLICT,
            Self::Env(_) => crate::subcode::ENV_INVALID,
        }
    }
}

/// Load an interpretation profile, or `None` when no `--profile` was given.
///
/// The file is read once into a single explicitly bounded snapshot: a
/// metadata pre-check refuses obviously oversize files before allocating,
/// and the read itself is capped at one byte past [`MAX_PROFILE_BYTES`] so
/// the post-read length check stays authoritative even if the file grows
/// between the check and the read. The same snapshot feeds parsing, and
/// profile identity (the canonical fingerprint) derives from the parsed
/// profile, so the path is never read a second time.
///
/// # Errors
///
/// Returns [`ProfileInputError::Unreadable`] when the file cannot be read
/// and [`ProfileInputError::Invalid`] when the snapshot exceeds
/// [`MAX_PROFILE_BYTES`], is not valid UTF-8, or fails profile validation.
pub(crate) fn load_profile(
    path: Option<&Path>,
) -> Result<Option<InterpretationProfile>, ProfileInputError> {
    let Some(path) = path else {
        return Ok(None);
    };
    let display = path.display().to_string();
    // Refuse oversize documents before allocating: the bounded read below
    // enforces the same bound after the read, so this pre-check only moves
    // the rejection ahead of the allocation. A missing file still falls
    // through to the unreadable error below.
    if let Ok(metadata) = path.metadata()
        && metadata.len() > MAX_PROFILE_BYTES
    {
        let found = metadata.len();
        return Err(ProfileInputError::Invalid {
            path: display,
            message: format!(
                "profile document is {found} bytes, exceeding the limit of {MAX_PROFILE_BYTES}"
            ),
        });
    }
    let file = std::fs::File::open(path).map_err(|error| ProfileInputError::Unreadable {
        path: display.clone(),
        message: error.to_string(),
    })?;
    let mut snapshot = Vec::new();
    file.take(MAX_PROFILE_BYTES + 1)
        .read_to_end(&mut snapshot)
        .map_err(|error| ProfileInputError::Unreadable {
            path: display.clone(),
            message: error.to_string(),
        })?;
    // `take` caps the snapshot at one byte past the bound, so this length
    // always fits in a `u64`; on failure report the bound as exceeded
    // rather than reaching for a panicking conversion.
    let found = u64::try_from(snapshot.len()).unwrap_or(u64::MAX);
    if found > MAX_PROFILE_BYTES {
        return Err(ProfileInputError::Invalid {
            path: display.clone(),
            message: format!(
                "profile document is {found} bytes, exceeding the limit of {MAX_PROFILE_BYTES}"
            ),
        });
    }
    let text = String::from_utf8(snapshot).map_err(|error| ProfileInputError::Invalid {
        path: display.clone(),
        message: error.to_string(),
    })?;
    InterpretationProfile::parse(&text)
        .map_err(|error| ProfileInputError::Invalid {
            path: display,
            message: error.to_string(),
        })
        .map(Some)
}

/// Ambient `COPYBOOK_DIALECT` input, if set.
///
/// # Errors
///
/// Returns [`ProfileInputError::Env`] when the variable is set but names no
/// known dialect: an invalid value is rejected explicitly, never a silent
/// default.
fn dialect_env() -> Result<Option<Dialect>, ProfileInputError> {
    crate::cli_config::parse_dialect_env(std::env::var_os(crate::cli_config::DIALECT_ENV_VAR))
        .map(|option| option.map(Dialect::from))
        .map_err(ProfileInputError::Env)
}

/// Resolve the inputs shared by profile-aware operations.
///
/// `format` has no product default: without a profile it must come from the
/// flag (clap enforces this via `required_unless_present`). `max_errors`
/// likewise has no default on decode (`None` means unlimited).
///
/// # Errors
///
/// Returns [`ProfileInputError::Conflict`] on flag/profile disagreement or
/// [`ProfileInputError::Missing`] when framing is unavailable.
#[allow(clippy::too_many_arguments)]
pub(crate) fn resolve_common(
    format_flag: Option<RecordFormat>,
    codepage_flag: Option<Codepage>,
    dialect_flag: Option<DialectPreference>,
    max_errors_flag: Option<u64>,
    profile: Option<&InterpretationProfile>,
) -> Result<ResolvedCommonInputs, ProfileInputError> {
    let profile_format = profile.map(|profile| RecordFormat::from(profile.framing.kind));
    let (format, format_source) = match (format_flag, profile_format) {
        (Some(flag), Some(_)) if Some(flag) != profile_format => {
            return Err(ProfileInputError::Conflict(ConflictError {
                field: FORMAT_PROFILE_KEY,
                profile_value: profile_format.map_or_else(String::new, |format| format.to_string()),
                flag_value: flag.to_string(),
            }));
        }
        (Some(flag), _) => (flag, OptionSource::Flag),
        (None, Some(from_profile)) => (from_profile, OptionSource::Profile),
        (None, None) => {
            return Err(ProfileInputError::Missing {
                message: "--format is required when no profile supplies framing".to_string(),
            });
        }
    };

    let codepage = resolve_field(
        CODEPAGE_PROFILE_KEY,
        codepage_flag,
        profile.map(|profile| profile.representation.codepage),
        None,
        Codepage::CP037,
    )
    .map_err(ProfileInputError::Conflict)?;

    // The environment is consulted only when neither the flag nor the
    // profile supplies a dialect: a higher-precedence value wins without
    // forcing an unrelated invalid `COPYBOOK_DIALECT` to abort the run.
    let profile_dialect = profile.map(|profile| Dialect::from(profile.source.dialect));
    let env_dialect = if dialect_flag.is_none() && profile_dialect.is_none() {
        dialect_env()?
    } else {
        None
    };
    let dialect = resolve_field(
        DIALECT_PROFILE_KEY,
        dialect_flag.map(Dialect::from),
        profile_dialect,
        env_dialect,
        Dialect::Normative,
    )
    .map_err(ProfileInputError::Conflict)?;

    let profile_max_errors = profile.map(|profile| profile.limits.maximum_errors);
    let max_errors = match (max_errors_flag, profile_max_errors) {
        (Some(flag), Some(from_profile)) if flag != from_profile => {
            return Err(ProfileInputError::Conflict(ConflictError {
                field: MAX_ERRORS_PROFILE_KEY,
                profile_value: from_profile.to_string(),
                flag_value: flag.to_string(),
            }));
        }
        (Some(flag), _) => Resolved {
            value: Some(flag),
            source: OptionSource::Flag,
        },
        (None, Some(from_profile)) => Resolved {
            value: Some(from_profile),
            source: OptionSource::Profile,
        },
        (None, None) => Resolved {
            value: None,
            source: OptionSource::Default,
        },
    };

    let record_bound = profile.map(|profile| Resolved {
        value: profile.limits.maximum_record_length,
        source: OptionSource::Profile,
    });

    Ok(ResolvedCommonInputs {
        format_source,
        format,
        codepage_source: codepage.source,
        codepage: codepage.value,
        dialect_source: dialect.source,
        dialect: dialect.value,
        max_errors,
        record_bound,
    })
}

/// Resolve the decode-only inputs covered by the profile.
///
/// # Errors
///
/// Returns [`ProfileInputError::Conflict`] on flag/profile disagreement.
pub(crate) fn resolve_decode(
    json_number_flag: Option<JsonNumberMode>,
    unmappable_flag: Option<UnmappablePolicy>,
    profile: Option<&InterpretationProfile>,
) -> Result<ResolvedDecodeInputs, ProfileInputError> {
    let json_number = resolve_field(
        JSON_NUMBERS_PROFILE_KEY,
        json_number_flag,
        profile.map(|profile| profile.decode.json_numbers),
        None,
        JsonNumberMode::Lossless,
    )
    .map_err(ProfileInputError::Conflict)?;

    let unmappable = resolve_field(
        UNMAPPABLE_PROFILE_KEY,
        unmappable_flag,
        profile.map(|profile| profile.decode.unmappable),
        None,
        UnmappablePolicy::Error,
    )
    .map_err(ProfileInputError::Conflict)?;

    Ok(ResolvedDecodeInputs {
        json_number,
        unmappable,
    })
}

/// Effective encode-only inputs covered by the profile.
///
/// There is no `--on-encode-unmappable` flag, so the profile value or the
/// direct default (`error`) always wins; the key exists so the resolved
/// write policy carries provenance instead of a silent default.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct ResolvedEncodeInputs {
    /// Effective write-side unmappable-character policy.
    pub unmappable: Resolved<UnmappablePolicy>,
}

pub(crate) fn resolve_encode(
    profile: Option<&InterpretationProfile>,
) -> Result<ResolvedEncodeInputs, ProfileInputError> {
    let unmappable = resolve_field(
        ENCODE_UNMAPPABLE_PROFILE_KEY,
        None,
        profile.map(|profile| profile.encode.unmappable),
        None,
        UnmappablePolicy::Error,
    )
    .map_err(ProfileInputError::Conflict)?;

    Ok(ResolvedEncodeInputs { unmappable })
}

#[cfg(test)]
mod tests {
    use super::*;
    use copybook::codec::options::profile::FramingKind;

    const PROFILE_TOML: &str = "schema_version = 1\n[source]\ndialect = \"zero-tolerant\"\n[framing]\nkind = \"rdw\"\nreserved_bytes = \"strict\"\n[decode]\ncodepage = \"cp037\"\nunmappable = \"error\"\njson_numbers = \"lossless\"\n[limits]\nmaximum_record_length = 32760\nmaximum_errors = 100\n";

    fn profile() -> InterpretationProfile {
        InterpretationProfile::parse(PROFILE_TOML).expect("test profile parses")
    }

    #[test]
    fn profile_supplies_every_layer_when_no_flags_given() {
        let profile = profile();
        let common = resolve_common(None, None, None, None, Some(&profile)).unwrap();
        assert_eq!(common.format, RecordFormat::RDW);
        assert_eq!(common.codepage, Codepage::CP037);
        assert_eq!(common.dialect, Dialect::ZeroTolerant);
        assert_eq!(common.max_errors.value, Some(100));
        assert_eq!(common.max_errors.source, OptionSource::Profile);

        let policy = resolve_policy(Some(&profile), false).unwrap();
        assert!(policy.reserved_strict());
        assert_eq!(policy.maximum_record_length(), Some(32760));

        let decode = resolve_decode(None, None, Some(&profile)).unwrap();
        assert_eq!(decode.json_number.value, JsonNumberMode::Lossless);
        assert_eq!(decode.json_number.source, OptionSource::Profile);
        assert_eq!(decode.unmappable.value, UnmappablePolicy::Error);
        assert_eq!(decode.unmappable.source, OptionSource::Profile);
    }

    #[test]
    fn equal_flag_and_profile_values_agree() {
        let profile = profile();
        let common = resolve_common(
            Some(RecordFormat::RDW),
            Some(Codepage::CP037),
            None,
            Some(100),
            Some(&profile),
        )
        .unwrap();
        assert_eq!(common.format, RecordFormat::RDW);
        assert_eq!(common.max_errors.value, Some(100));
        assert_eq!(common.max_errors.source, OptionSource::Flag);
    }

    #[test]
    fn matching_decode_flags_take_precedence_field_by_field() {
        let profile = profile();
        let json_flag =
            resolve_decode(Some(JsonNumberMode::Lossless), None, Some(&profile)).unwrap();
        assert_eq!(json_flag.json_number.value, JsonNumberMode::Lossless);
        assert_eq!(json_flag.json_number.source, OptionSource::Flag);
        assert_eq!(json_flag.unmappable.source, OptionSource::Profile);

        let policy_flag =
            resolve_decode(None, Some(UnmappablePolicy::Error), Some(&profile)).unwrap();
        assert_eq!(policy_flag.unmappable.value, UnmappablePolicy::Error);
        assert_eq!(policy_flag.unmappable.source, OptionSource::Flag);
        assert_eq!(policy_flag.json_number.source, OptionSource::Profile);
    }

    #[test]
    fn zero_error_budget_retains_its_source() {
        let mut profile = profile();
        profile.limits.maximum_errors = 0;
        let reviewed = resolve_common(None, None, None, None, Some(&profile)).unwrap();
        assert_eq!(reviewed.max_errors.value, Some(0));
        assert_eq!(reviewed.max_errors.source, OptionSource::Profile);

        let direct = resolve_common(
            Some(RecordFormat::Fixed),
            None,
            Some(DialectPreference::N),
            Some(0),
            None,
        )
        .unwrap();
        assert_eq!(direct.max_errors.value, Some(0));
        assert_eq!(direct.max_errors.source, OptionSource::Flag);
    }

    #[test]
    fn disagreeing_decode_flags_report_the_conflicting_profile_key() {
        let profile = profile();
        for (number, policy, key) in [
            (Some(JsonNumberMode::Native), None, "decode.json_numbers"),
            (None, Some(UnmappablePolicy::Replace), "decode.unmappable"),
        ] {
            let error =
                resolve_decode(number, policy, Some(&profile)).expect_err("conflicting flag");
            assert_eq!(error.subcode(), crate::subcode::PROFILE_CONFLICT);
            assert!(
                matches!(error, ProfileInputError::Conflict(conflict) if conflict.field == key)
            );
        }
    }

    #[test]
    fn disagreeing_format_flag_conflicts() {
        let profile = profile();
        let error = resolve_common(Some(RecordFormat::Fixed), None, None, None, Some(&profile))
            .expect_err("fixed flag vs rdw profile must conflict");
        assert!(matches!(error, ProfileInputError::Conflict(_)));
        assert_eq!(error.subcode(), crate::subcode::PROFILE_CONFLICT);
        let message = error.to_string();
        assert!(
            message.contains("rdw"),
            "message names profile value: {message}"
        );
        assert!(
            message.contains("fixed"),
            "message names flag value: {message}"
        );
    }

    #[test]
    fn disagreeing_max_errors_flag_conflicts() {
        let profile = profile();
        let error = resolve_common(None, None, None, Some(5), Some(&profile))
            .expect_err("max-errors 5 vs profile 100 must conflict");
        assert!(matches!(error, ProfileInputError::Conflict(_)));
        let message = error.to_string();
        assert!(
            message.contains("100"),
            "message names profile value: {message}"
        );
    }

    #[test]
    fn no_profile_falls_back_to_flags_and_defaults() {
        let common = resolve_common(
            Some(RecordFormat::Fixed),
            None,
            Some(DialectPreference::N),
            None,
            None,
        )
        .unwrap();
        assert_eq!(common.format, RecordFormat::Fixed);
        assert_eq!(common.codepage, Codepage::CP037);
        assert_eq!(common.dialect, Dialect::Normative);
        assert_eq!(common.max_errors.value, None);
        assert_eq!(common.max_errors.source, OptionSource::Default);

        assert!(!resolve_policy(None, false).unwrap().reserved_strict());
        assert!(resolve_policy(None, true).unwrap().reserved_strict());

        let decode = resolve_decode(Some(JsonNumberMode::Native), None, None).unwrap();
        assert_eq!(decode.json_number.value, JsonNumberMode::Native);
        assert_eq!(decode.json_number.source, OptionSource::Flag);
        assert_eq!(decode.unmappable.value, UnmappablePolicy::Error);
        assert_eq!(decode.unmappable.source, OptionSource::Default);

        let decode = resolve_decode(None, Some(UnmappablePolicy::Replace), None).unwrap();
        assert_eq!(decode.json_number.value, JsonNumberMode::Lossless);
        assert_eq!(decode.json_number.source, OptionSource::Default);
        assert_eq!(decode.unmappable.value, UnmappablePolicy::Replace);
        assert_eq!(decode.unmappable.source, OptionSource::Flag);
    }

    #[test]
    fn missing_format_without_profile_is_an_error() {
        let error = resolve_common(None, None, None, None, None)
            .expect_err("no framing from any layer must fail");
        assert!(matches!(error, ProfileInputError::Missing { .. }));
    }

    #[test]
    fn lenient_profile_leaves_reserved_lenient() {
        let text = PROFILE_TOML.replace(
            "reserved_bytes = \"strict\"",
            "reserved_bytes = \"lenient\"",
        );
        let profile = InterpretationProfile::parse(&text).expect("lenient profile parses");
        let common = resolve_common(None, None, None, None, Some(&profile)).unwrap();
        assert_eq!(common.format, RecordFormat::RDW);
        assert!(
            !resolve_policy(Some(&profile), false)
                .unwrap()
                .reserved_strict()
        );
    }

    #[test]
    fn framing_kind_vb_resolves() {
        let text = PROFILE_TOML.replace("kind = \"rdw\"", "kind = \"vb\"");
        let profile = InterpretationProfile::parse(&text).expect("vb profile parses");
        assert_eq!(profile.framing.kind, FramingKind::Vb);
        let common = resolve_common(None, None, None, None, Some(&profile)).unwrap();
        assert_eq!(common.format, RecordFormat::Vb);
    }

    #[test]
    fn unreadable_profile_path_errors() {
        let error = load_profile(Some(Path::new("/nonexistent/profile.toml")))
            .expect_err("missing file must fail");
        assert!(matches!(error, ProfileInputError::Unreadable { .. }));
        assert_eq!(error.subcode(), crate::subcode::PROFILE_UNREADABLE);
    }

    #[test]
    fn invalid_profile_toml_errors() {
        let dir = std::env::temp_dir().join(format!(
            "copybook-profile-invalid-test-{}.toml",
            std::process::id()
        ));
        std::fs::write(&dir, "schema_version = 1\n[framing]\nkind = \"nonsense\"\n").unwrap();
        let error = load_profile(Some(&dir)).expect_err("unknown framing kind must fail");
        assert!(matches!(error, ProfileInputError::Invalid { .. }));
        let _ = std::fs::remove_file(&dir);
    }

    fn write_bounded_fixture(name: &str, bytes: &[u8]) -> std::path::PathBuf {
        let path = std::env::temp_dir().join(format!(
            "copybook-profile-bound-test-{}-{name}",
            std::process::id()
        ));
        std::fs::write(&path, bytes).expect("write bounded profile fixture");
        path
    }

    /// Pad the valid base document with a TOML comment to an exact size.
    fn padded_profile(total_len: usize) -> String {
        let pad = total_len - PROFILE_TOML.len() - 3;
        format!("{PROFILE_TOML}# {}\n", "x".repeat(pad))
    }

    #[test]
    fn profile_at_byte_cap_loads_from_the_single_snapshot() {
        let cap: usize =
            usize::try_from(MAX_PROFILE_BYTES).expect("profile byte cap fits in usize");
        let text = padded_profile(cap);
        assert_eq!(text.len(), cap);
        let path = write_bounded_fixture("at-cap.toml", text.as_bytes());
        let loaded = load_profile(Some(&path)).expect("cap-size profile loads");
        let expected = InterpretationProfile::parse(&text).expect("cap-size profile parses");
        assert_eq!(loaded, Some(expected));
        // Identity derives from the parsed snapshot, never from a second
        // read of the path: the loaded fingerprint matches a direct parse
        // of the same bytes.
        assert_eq!(
            loaded
                .as_ref()
                .expect("profile loaded")
                .fingerprint()
                .expect("loaded profile fingerprints"),
            InterpretationProfile::parse(&text)
                .expect("parses")
                .fingerprint()
                .expect("parsed profile fingerprints"),
        );
        let _ = std::fs::remove_file(&path);
    }

    #[test]
    fn profile_one_past_byte_cap_is_rejected() {
        let cap: usize =
            usize::try_from(MAX_PROFILE_BYTES).expect("profile byte cap fits in usize");
        let text = padded_profile(cap + 1);
        assert_eq!(
            u64::try_from(text.len()).expect("fixture fits in u64"),
            MAX_PROFILE_BYTES + 1
        );
        let path = write_bounded_fixture("past-cap.toml", text.as_bytes());
        let error = load_profile(Some(&path)).expect_err("cap+1 profile must fail");
        assert!(matches!(error, ProfileInputError::Invalid { .. }));
        assert_eq!(error.subcode(), crate::subcode::PROFILE_INVALID);
        let message = error.to_string();
        assert!(
            message.contains(&MAX_PROFILE_BYTES.to_string()),
            "message names the bound: {message}"
        );
        let _ = std::fs::remove_file(&path);
    }

    /// Version 2 profile with distinct, non-default read and write policies.
    const ENCODE_PROFILE_TOML: &str = "schema_version = 2\n[source]\ndialect = \"normative\"\n[framing]\nkind = \"fixed\"\nreserved_bytes = \"lenient\"\n[representation]\ncodepage = \"cp037\"\n[decode]\nunmappable = \"skip\"\njson_numbers = \"native\"\n[encode]\nunmappable = \"replace\"\n[limits]\nmaximum_record_length = 32760\nmaximum_errors = 100\n";

    #[test]
    fn profile_preserves_distinct_decode_and_encode_policies() {
        let profile = InterpretationProfile::parse(ENCODE_PROFILE_TOML).expect("parses");
        let decode = resolve_decode(None, None, Some(&profile)).expect("resolves");
        assert_eq!(decode.json_number.value, JsonNumberMode::Native);
        assert_eq!(decode.json_number.source, OptionSource::Profile);
        assert_eq!(decode.unmappable.value, UnmappablePolicy::Skip);
        assert_eq!(decode.unmappable.source, OptionSource::Profile);
        let encode = resolve_encode(Some(&profile)).expect("resolves");
        assert_eq!(encode.unmappable.value, UnmappablePolicy::Replace);
        assert_eq!(encode.unmappable.source, OptionSource::Profile);
    }

    #[test]
    fn resolve_encode_distinguishes_profile_error_from_default() {
        let resolved = resolve_encode(None).expect("resolves");
        assert_eq!(resolved.unmappable.value, UnmappablePolicy::Error);
        assert_eq!(resolved.unmappable.source, OptionSource::Default);

        let profile = InterpretationProfile::product_defaults();
        let reviewed = resolve_encode(Some(&profile)).expect("resolves");
        assert_eq!(reviewed.unmappable.value, UnmappablePolicy::Error);
        assert_eq!(reviewed.unmappable.source, OptionSource::Profile);
    }
}
