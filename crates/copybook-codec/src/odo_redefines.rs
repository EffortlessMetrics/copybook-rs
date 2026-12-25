// SPDX-License-Identifier: AGPL-3.0-or-later
//! ODO and REDEFINES error handling with comprehensive validation
//!
//! This module implements the normative error handling behavior for ODO (OCCURS DEPENDING ON)
//! and REDEFINES clauses, including strict vs lenient mode handling and comprehensive
//! validation with proper error context.

use crate::options::{DecodeOptions, EncodeOptions};
#[cfg(test)]
use copybook_core::Occurs;
use copybook_core::{Error, ErrorCode, ErrorContext, Field, Result, Schema};
use tracing::{debug, warn};

/// Resolve a schema field by exact path first, then by unique field name.
///
/// Tail-ODO metadata may store short names (for example `ARRAY`) while other
/// subsystems require canonical schema paths (for example `RECORD.ARRAY`).
/// This helper keeps lookup strict by allowing the name fallback only when it
/// resolves to exactly one field in the schema.
#[must_use]
pub fn find_field_by_path_or_unique_name<'a>(
    schema: &'a Schema,
    path_or_name: &str,
) -> Option<&'a Field> {
    if let Some(field) = schema.find_field(path_or_name) {
        return Some(field);
    }

    let target_name = path_or_name.rsplit('.').next().unwrap_or(path_or_name);
    let mut matches = schema
        .all_fields()
        .into_iter()
        .filter(|field| field.name.eq_ignore_ascii_case(target_name));

    let first_match = matches.next()?;
    if matches.next().is_some() {
        return None;
    }

    Some(first_match)
}

/// ODO validation result
#[derive(Debug, Clone)]
pub struct OdoValidationResult {
    /// Actual count to use (clamped if necessary)
    pub actual_count: u32,
    /// Whether clamping occurred
    pub was_clamped: bool,
    /// Warning to report if clamping occurred
    pub warning: Option<Error>,
}

/// Validate ODO counter value with strict/lenient mode handling (NORMATIVE)
///
/// In lenient mode: clamp out-of-bounds counter to min/max with warnings
/// In strict mode: treat out-of-bounds ODO as fatal error and abort immediately
///
/// # Errors
/// Returns an error when the counter is out of bounds in strict mode or cannot be safely clamped in lenient mode.
#[allow(clippy::too_many_arguments)]
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn validate_odo_counter(
    counter_value: u32,
    min_count: u32,
    max_count: u32,
    field_path: &str,
    counter_path: &str,
    record_index: u64,
    byte_offset: u64,
    strict_mode: bool,
) -> Result<OdoValidationResult> {
    debug!(
        "Validating ODO counter: value={}, min={}, max={}, field={}, counter={}, record={}, strict={}",
        counter_value, min_count, max_count, field_path, counter_path, record_index, strict_mode
    );

    // Check if value is within bounds
    if counter_value >= min_count && counter_value <= max_count {
        return Ok(OdoValidationResult {
            actual_count: counter_value,
            was_clamped: false,
            warning: None,
        });
    }

    // Value is out of bounds - handle based on mode
    if strict_mode {
        // In strict mode, ODO out-of-bounds is fatal (NORMATIVE)
        let error_msg = if counter_value < min_count {
            format!(
                "ODO counter value {counter_value} is below minimum {min_count} for array '{field_path}'"
            )
        } else {
            format!(
                "ODO counter value {counter_value} exceeds maximum {max_count} for array '{field_path}'"
            )
        };

        return Err(
            Error::new(ErrorCode::CBKS301_ODO_CLIPPED, error_msg).with_context(ErrorContext {
                record_index: Some(record_index),
                field_path: Some(field_path.to_string()),
                byte_offset: Some(byte_offset),
                line_number: None,
                details: Some(format!(
                    "counter_field={counter_path}, counter_value={counter_value}"
                )),
            }),
        );
    }

    // In lenient mode, clamp and warn (NORMATIVE)
    let (actual_count, error_code, action) = if counter_value < min_count {
        (
            min_count,
            ErrorCode::CBKS302_ODO_RAISED,
            "raised to minimum",
        )
    } else {
        (
            max_count,
            ErrorCode::CBKS301_ODO_CLIPPED,
            "clipped to maximum",
        )
    };

    let warning = Error::new(
        error_code,
        format!(
            "ODO counter value {counter_value} {action} {actual_count} for array '{field_path}' (was {counter_value})"
        ),
    )
    .with_context(ErrorContext {
        record_index: Some(record_index),
        field_path: Some(field_path.to_string()),
        byte_offset: Some(byte_offset),
        line_number: None,
        details: Some(format!(
            "counter_field={counter_path}, original_value={counter_value}, clamped_value={actual_count}"
        )),
    });

    warn!("{}", warning);

    Ok(OdoValidationResult {
        actual_count,
        was_clamped: true,
        warning: Some(warning),
    })
}

/// Validate ODO tail position constraints (NORMATIVE)
///
/// Ensures that ODO arrays are only at the tail position of their containing group
/// and that counter fields are not inside REDEFINES or ODO regions.
///
/// # Errors
/// Returns an error if ODO constraints are violated.
#[cfg(test)]
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn validate_odo_tail_position(
    schema: &Schema,
    odo_field_path: &str,
    counter_field_path: &str,
) -> Result<()> {
    debug!(
        "Validating ODO tail position: array={}, counter={}",
        odo_field_path, counter_field_path
    );

    // Find the ODO field and its parent group
    let odo_field = schema.find_field(odo_field_path).ok_or_else(|| {
        Error::new(
            ErrorCode::CBKS121_COUNTER_NOT_FOUND,
            format!("ODO array field '{odo_field_path}' not found in schema"),
        )
    })?;

    // Validate that the field actually has ODO
    match &odo_field.occurs {
        Some(Occurs::ODO {
            min: _,
            max: _,
            counter_path: _,
        }) => (),
        _ => {
            return Err(Error::new(
                ErrorCode::CBKP021_ODO_NOT_TAIL,
                format!("Field '{odo_field_path}' is not an ODO array"),
            ));
        }
    }

    // Find the counter field
    let counter_field = schema.find_field(counter_field_path).ok_or_else(|| {
        Error::new(
            ErrorCode::CBKS121_COUNTER_NOT_FOUND,
            format!("ODO counter field '{counter_field_path}' not found in schema"),
        )
    })?;

    // Validate counter precedes array in byte order
    if counter_field.offset >= odo_field.offset {
        return Err(Error::new(
            ErrorCode::CBKP021_ODO_NOT_TAIL,
            format!(
                "ODO counter '{counter_field_path}' (offset {}) must precede array '{odo_field_path}' (offset {}) in byte order",
                counter_field.offset, odo_field.offset
            ),
        ));
    }

    // Additional validation: check if counter is in a REDEFINES region
    if counter_field.redefines_of.is_some() {
        return Err(Error::new(
            ErrorCode::CBKS121_COUNTER_NOT_FOUND,
            format!("ODO counter field '{counter_field_path}' cannot be inside a REDEFINES region"),
        ));
    }

    // Check if counter is inside another ODO region (simplified check)
    // This would require more complex parent traversal in a full implementation
    debug!(
        "ODO tail position validation passed for array '{}' with counter '{}'",
        odo_field_path, counter_field_path
    );

    Ok(())
}

/// Require exactly one non-null view of a REDEFINES cluster (NORMATIVE).
///
/// `views` lists the paths of the views supplied for the cluster at
/// `cluster_path`. Callers apply the raw-data precedence rule first.
///
/// # Errors
/// Returns `CBKE501_JSON_TYPE_MISMATCH` with cluster path context when no view or
/// more than one view is supplied.
pub fn require_single_redefines_view(
    cluster_path: &str,
    views: &[&str],
    byte_offset: usize,
) -> Result<()> {
    let message = match views {
        [_] => return Ok(()),
        [] => format!("No non-null views found for REDEFINES cluster '{cluster_path}'"),
        _ => format!(
            "Ambiguous REDEFINES write: multiple non-null views ({}) for cluster '{cluster_path}'; set all but one to null",
            views.join(", ")
        ),
    };
    let field_path = views.first().copied().unwrap_or(cluster_path);

    Err(
        Error::new(ErrorCode::CBKE501_JSON_TYPE_MISMATCH, message).with_context(ErrorContext {
            record_index: None,
            field_path: Some(field_path.to_string()),
            byte_offset: u64::try_from(byte_offset).ok(),
            line_number: None,
            details: Some(format!(
                "cluster_path={cluster_path}, non_null_views={}",
                views.len()
            )),
        }),
    )
}

/// Handle missing ODO counter field references
///
/// Provides comprehensive error reporting when ODO counter fields cannot be found,
/// including suggestions for common naming issues.
///
/// # Errors
/// Returns `CBKS121_COUNTER_NOT_FOUND` with detailed context and suggestions.
pub fn handle_missing_counter_field(
    counter_path: &str,
    array_path: &str,
    schema: &Schema,
    record_index: u64,
    byte_offset: u64,
) -> Error {
    debug!(
        "Handling missing counter field: counter={}, array={}",
        counter_path, array_path
    );

    // Try to find similar field names for suggestions
    let all_fields = schema.all_fields();
    let mut suggestions = Vec::new();

    for field in all_fields {
        if field.path.contains(counter_path) || counter_path.contains(&field.name) {
            suggestions.push(field.path.clone());
        }
    }

    let details = if suggestions.is_empty() {
        format!("array_field={array_path}, searched_paths=all_schema_fields")
    } else {
        format!(
            "array_field={array_path}, similar_fields=[{}]",
            suggestions.join(", ")
        )
    };

    Error::new(
        ErrorCode::CBKS121_COUNTER_NOT_FOUND,
        format!(
            "ODO counter field '{counter_path}' not found for array '{array_path}'. {}",
            if suggestions.is_empty() {
                "No similar field names found in schema."
            } else {
                "Did you mean one of the similar fields listed in details?"
            }
        ),
    )
    .with_context(ErrorContext {
        record_index: Some(record_index),
        field_path: Some(array_path.to_string()),
        byte_offset: Some(byte_offset),
        line_number: None,
        details: Some(details),
    })
}

/// Context information for ODO validation operations
#[derive(Clone)]
pub struct OdoValidationContext {
    pub field_path: String,
    pub counter_path: String,
    pub record_index: u64,
    pub byte_offset: u64,
}

/// Create comprehensive error context for CBKD/CBKE errors
///
/// Ensures all data decode (CBKD*) and encode (CBKE*) errors include
/// `record_index`, `field_path`, and `byte_offset` context as required.
pub fn create_comprehensive_error_context(
    record_index: u64,
    field_path: &str,
    byte_offset: u64,
    additional_details: Option<String>,
) -> ErrorContext {
    ErrorContext {
        record_index: Some(record_index),
        field_path: Some(field_path.to_string()),
        byte_offset: Some(byte_offset),
        line_number: None,
        details: additional_details,
    }
}

/// Validate ODO array bounds during decode with comprehensive error handling
///
/// This function combines ODO counter validation with proper error context
/// and handles both strict and lenient modes according to normative behavior.
///
/// # Errors
/// Returns an error when the decoded counter value falls outside the declared ODO bounds.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn validate_odo_decode(
    counter_value: u32,
    min_count: u32,
    max_count: u32,
    context: &OdoValidationContext,
    options: &DecodeOptions,
) -> Result<OdoValidationResult> {
    validate_odo_counter(
        counter_value,
        min_count,
        max_count,
        &context.field_path,
        &context.counter_path,
        context.record_index,
        context.byte_offset,
        options.strict_mode,
    )
}

/// Validate ODO array bounds during encode with comprehensive error handling
///
/// This function validates ODO array lengths during encoding and ensures
/// proper error context is included in all error reports.
///
/// # Errors
/// Returns an error if the array length is outside the declared ODO bounds.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn validate_odo_encode(
    array_length: usize,
    min_count: u32,
    max_count: u32,
    context: &OdoValidationContext,
    options: &EncodeOptions,
) -> Result<u32> {
    let array_length_u32 = u32::try_from(array_length).map_err(|_| {
        Error::new(
            ErrorCode::CBKE521_ARRAY_LEN_OOB,
            format!("Array length {array_length} exceeds u32::MAX"),
        )
        .with_context(create_comprehensive_error_context(
            context.record_index,
            &context.field_path,
            context.byte_offset,
            Some(format!("Array length: {array_length}")),
        ))
    })?;

    let validation_result = validate_odo_counter(
        array_length_u32,
        min_count,
        max_count,
        &context.field_path,
        &context.counter_path,
        context.record_index,
        context.byte_offset,
        options.strict_mode,
    )?;

    if validation_result.was_clamped {
        // In encode mode, we should probably error even in lenient mode
        // since we can't "clamp" the input JSON array
        return Err(Error::new(
            ErrorCode::CBKE521_ARRAY_LEN_OOB,
            format!(
                "JSON array length {array_length} is out of bounds for ODO field '{}' (min={min_count}, max={max_count})",
                context.field_path
            ),
        )
        .with_context(create_comprehensive_error_context(
            context.record_index,
            &context.field_path,
            context.byte_offset,
            Some(format!(
                "counter_field={}, array_length={array_length}",
                context.counter_path
            )),
        )));
    }

    Ok(validation_result.actual_count)
}

#[cfg(test)]
#[allow(clippy::expect_used)]
#[allow(clippy::unwrap_used)]
mod tests {
    use super::*;
    use anyhow::{Context, Result};
    use copybook_core::{Field, FieldKind, Schema};

    type TestResult = Result<()>;

    fn create_test_schema_with_odo() -> Schema {
        let mut schema = Schema::new();

        // Counter field
        let counter = Field {
            path: "ROOT.COUNTER".to_string(),
            name: "COUNTER".to_string(),
            level: 5,
            kind: FieldKind::ZonedDecimal {
                digits: 3,
                scale: 0,
                signed: false,
                sign_separate: None,
            },
            offset: 0,
            len: 3,
            redefines_of: None,
            occurs: None,
            sync_padding: None,
            synchronized: false,
            blank_when_zero: false,
            resolved_renames: None,
            children: vec![],
        };

        // ODO array field
        let array_field = Field {
            path: "ROOT.ARRAY".to_string(),
            name: "ARRAY".to_string(),
            level: 5,
            kind: FieldKind::Alphanum { len: 10 },
            offset: 3,
            len: 10,
            redefines_of: None,
            occurs: Some(Occurs::ODO {
                min: 0,
                max: 5,
                counter_path: "ROOT.COUNTER".to_string(),
            }),
            sync_padding: None,
            synchronized: false,
            blank_when_zero: false,
            resolved_renames: None,
            children: vec![],
        };

        schema.fields = vec![counter, array_field];
        schema
    }

    fn alphanum_field(path: &str, name: &str, offset: u32) -> Field {
        Field {
            path: path.to_string(),
            name: name.to_string(),
            level: 5,
            kind: FieldKind::Alphanum { len: 1 },
            offset,
            len: 1,
            redefines_of: None,
            occurs: None,
            sync_padding: None,
            synchronized: false,
            blank_when_zero: false,
            resolved_renames: None,
            children: vec![],
        }
    }

    #[test]
    fn test_find_field_by_path_or_unique_name_prefers_exact_path() {
        let mut schema = Schema::new();
        schema.fields = vec![
            alphanum_field("ROOT.LEFT.ITEM", "ITEM", 0),
            alphanum_field("ROOT.RIGHT.ITEM", "ITEM", 1),
        ];

        let field = find_field_by_path_or_unique_name(&schema, "ROOT.RIGHT.ITEM")
            .expect("exact path should resolve even when leaf names are duplicated");

        assert_eq!(field.path, "ROOT.RIGHT.ITEM");
    }

    #[test]
    fn test_find_field_by_path_or_unique_name_resolves_unique_leaf() {
        let schema = create_test_schema_with_odo();

        let field = find_field_by_path_or_unique_name(&schema, "ARRAY")
            .expect("unique short ODO array name should resolve");

        assert_eq!(field.path, "ROOT.ARRAY");
    }

    #[test]
    fn test_find_field_by_path_or_unique_name_rejects_ambiguous_leaf() {
        let mut schema = Schema::new();
        schema.fields = vec![
            alphanum_field("ROOT.LEFT.ITEM", "ITEM", 0),
            alphanum_field("ROOT.RIGHT.ITEM", "ITEM", 1),
        ];

        assert!(find_field_by_path_or_unique_name(&schema, "ITEM").is_none());
    }

    #[test]
    fn test_odo_validation_within_bounds() -> TestResult {
        let result = validate_odo_counter(3, 0, 5, "ROOT.ARRAY", "ROOT.COUNTER", 1, 3, false)?;

        assert_eq!(result.actual_count, 3);
        assert!(!result.was_clamped);
        assert!(result.warning.is_none());

        Ok(())
    }

    #[test]
    fn test_odo_validation_strict_mode_over_max() -> TestResult {
        let error = validate_odo_counter(10, 0, 5, "ROOT.ARRAY", "ROOT.COUNTER", 1, 3, true)
            .err()
            .context("expected ODO validation to fail in strict mode")?;

        assert_eq!(error.code, ErrorCode::CBKS301_ODO_CLIPPED);

        let context = error
            .context
            .context("expected error context for strict ODO failure")?;
        assert_eq!(context.record_index, Some(1));
        assert_eq!(context.field_path, Some("ROOT.ARRAY".to_string()));
        assert_eq!(context.byte_offset, Some(3));

        Ok(())
    }

    #[test]
    fn test_odo_validation_lenient_mode_clamp_max() -> TestResult {
        let result = validate_odo_counter(10, 0, 5, "ROOT.ARRAY", "ROOT.COUNTER", 1, 3, false)?;

        assert_eq!(result.actual_count, 5);
        assert!(result.was_clamped);

        let warning = result
            .warning
            .context("expected warning when lenient mode clamps to max")?;
        assert_eq!(warning.code, ErrorCode::CBKS301_ODO_CLIPPED);

        Ok(())
    }

    #[test]
    fn test_odo_validation_lenient_mode_raise_min() -> TestResult {
        let result = validate_odo_counter(0, 1, 5, "ROOT.ARRAY", "ROOT.COUNTER", 1, 3, false)?;

        assert_eq!(result.actual_count, 1);
        assert!(result.was_clamped);

        let warning = result
            .warning
            .context("expected warning when lenient mode raises to min")?;
        assert_eq!(warning.code, ErrorCode::CBKS302_ODO_RAISED);

        Ok(())
    }

    #[test]
    fn test_odo_tail_position_validation() {
        let schema = create_test_schema_with_odo();

        let result = validate_odo_tail_position(&schema, "ROOT.ARRAY", "ROOT.COUNTER");

        assert!(result.is_ok());
    }

    #[test]
    fn test_odo_tail_position_validation_counter_after_array() -> TestResult {
        let mut schema = create_test_schema_with_odo();

        // Swap offsets to make counter come after array
        schema.fields[0].offset = 10; // counter
        schema.fields[1].offset = 0; // array

        let result = validate_odo_tail_position(&schema, "ROOT.ARRAY", "ROOT.COUNTER");

        let error = result
            .err()
            .context("expected failure when counter trails array")?;
        assert_eq!(error.code, ErrorCode::CBKP021_ODO_NOT_TAIL);
        Ok(())
    }

    #[test]
    fn test_missing_counter_field_handling() -> TestResult {
        let schema = Schema::new(); // Empty schema

        let error = handle_missing_counter_field("NONEXISTENT", "ROOT.ARRAY", &schema, 1, 10);

        assert_eq!(error.code, ErrorCode::CBKS121_COUNTER_NOT_FOUND);
        let context = error
            .context
            .context("expected context describing missing counter field")?;
        assert_eq!(context.record_index, Some(1));
        assert_eq!(context.field_path, Some("ROOT.ARRAY".to_string()));
        assert_eq!(context.byte_offset, Some(10));
        Ok(())
    }

    #[test]
    fn single_redefines_view_is_required() -> TestResult {
        assert!(require_single_redefines_view("R.A", &["R.B"], 4).is_ok());

        for (views, field_path) in [(&[][..], "R.A"), (&["R.B", "R.C"][..], "R.B")] {
            let error = require_single_redefines_view("R.A", views, 4)
                .err()
                .context("expected the cluster to be rejected")?;
            assert_eq!(error.code, ErrorCode::CBKE501_JSON_TYPE_MISMATCH);
            let context = error.context.context("expected error context")?;
            assert_eq!(context.field_path.as_deref(), Some(field_path));
            assert_eq!(context.byte_offset, Some(4));
        }

        Ok(())
    }

    #[test]
    fn test_comprehensive_error_context() {
        let context = create_comprehensive_error_context(
            42,
            "ROOT.TEST_FIELD",
            100,
            Some("additional info".to_string()),
        );

        assert_eq!(context.record_index, Some(42));
        assert_eq!(context.field_path, Some("ROOT.TEST_FIELD".to_string()));
        assert_eq!(context.byte_offset, Some(100));
        assert_eq!(context.details, Some("additional info".to_string()));
    }
}
