// SPDX-License-Identifier: AGPL-3.0-or-later
//! Schema-aware RDW framing integration.
//!
//! `copybook-rdw` owns byte-stream framing only. Schema-derived minimum
//! payload validation belongs here, at the codec integration boundary.

use crate::lib_api::{last_odo_array, storage_end};
use copybook_core::{Field, FieldKind, Occurs, Schema};
use copybook_error::{Error, ErrorCode, ErrorContext, Result};

/// Validate a zero-length RDW payload against schema-derived fixed bytes.
///
/// This is intentionally kept outside `copybook-rdw`: the minimum payload is
/// derived from schema/layout semantics rather than RDW framing.
///
/// # Errors
/// Returns `CBKF221_RDW_UNDERFLOW` when the schema requires non-zero bytes.
#[must_use = "handle the RDW validation result"]
#[inline]
pub fn validate_zero_length_record(schema: &Schema, record_index: u64) -> Result<()> {
    let minimum_payload_len = schema_fixed_prefix(schema);
    if minimum_payload_len == 0 {
        return Ok(());
    }

    Err(Error::new(
        ErrorCode::CBKF221_RDW_UNDERFLOW,
        format!(
            "Zero-length RDW record invalid: schema requires minimum {minimum_payload_len} bytes"
        ),
    )
    .with_context(ErrorContext {
        record_index: Some(record_index),
        field_path: None,
        byte_offset: None,
        line_number: None,
        details: Some("Zero-length record with non-zero schema prefix".to_string()),
    }))
}

/// Validate an RDW or VB payload length against a fixed-length schema.
///
/// Bulk decode, [`crate::RecordIterator`], occurrence explanation, and
/// diagnosis share this guard, and callers that pair
/// [`crate::RecordIterator::read_raw_record`] with their own decode step must
/// apply it too. Without it a truncated payload decodes with short or missing
/// trailing fields. Fixed and text payloads always hold `lrecl_fixed` bytes,
/// so the guard accepts them.
///
/// The ODO decoder checks the active length of a final table. A subsequent
/// level-01 record starts after its maximum allocation, so a short table
/// cannot excuse missing bytes in later selected fields.
///
/// # Errors
/// Returns `CBKF221_RDW_UNDERFLOW` naming `record_index` when the payload is
/// shorter than the schema allows.
#[must_use = "handle the payload length validation result"]
#[inline]
pub fn validate_payload_length(
    schema: &Schema,
    record_index: u64,
    payload_len: usize,
) -> Result<()> {
    let Some(schema_lrecl) = schema.lrecl_fixed else {
        return Ok(());
    };
    if payload_len >= schema_lrecl as usize {
        return Ok(());
    }
    let required = if schema.tail_odo.is_none() {
        schema_lrecl
    } else {
        let table_end = last_odo_array(&schema.fields).map(storage_end);
        if table_end == Some(u64::from(schema_lrecl)) {
            return Ok(());
        }
        let selected_end = selected_fields_end(&schema.fields, table_end);
        if table_end.is_some_and(|end| end >= u64::from(selected_end)) {
            // A projection may have omitted all subsequent records.
            return Ok(());
        }
        selected_end
    };
    if payload_len >= required as usize {
        return Ok(());
    }
    Err(Error::new(
        ErrorCode::CBKF221_RDW_UNDERFLOW,
        format!("RDW payload too short: {payload_len} bytes, schema requires {required} bytes"),
    )
    .with_record(record_index))
}

#[inline]
fn schema_fixed_prefix(schema: &Schema) -> u32 {
    if let Some(offset) = first_odo_offset(schema) {
        return offset;
    }
    if schema.tail_odo.is_some() {
        return selected_fields_end(&schema.fields, None);
    }
    schema
        .lrecl_fixed
        .unwrap_or_else(|| record_end(&schema.fields))
}

fn first_odo_offset(schema: &Schema) -> Option<u32> {
    let mut offset = None;
    find_first_odo_offset(&schema.fields, &mut offset);
    offset
}

/// End of the selected storage in a layout with a variable table.
///
/// Group lengths are ignored because a projected group keeps its original
/// extent, which can include the array. An overlay can span a selected
/// variable table. A view beyond it, or selected without the table, must
/// have its own bytes.
fn selected_fields_end(fields: &[Field], table_end: Option<u64>) -> u32 {
    fields
        .iter()
        .filter(|field| {
            field.redefines_of.is_none()
                || table_end.is_none_or(|end| u64::from(field.offset) >= end)
        })
        .map(|field| match (&field.kind, &field.occurs) {
            (FieldKind::Condition { .. } | FieldKind::Renames { .. }, _) => 0,
            (FieldKind::Group, None) => selected_fields_end(&field.children, table_end),
            (_, occurs) => {
                let count = match occurs {
                    Some(Occurs::Fixed { count }) => *count,
                    Some(Occurs::ODO { min, .. }) => *min,
                    None => 1,
                };
                field.offset.saturating_add(field.len.saturating_mul(count))
            }
        })
        .max()
        .unwrap_or(0)
}

fn find_first_odo_offset(fields: &[Field], current: &mut Option<u32>) {
    for field in fields {
        if let Some(Occurs::ODO { .. }) = &field.occurs {
            let offset = field.offset;
            match current {
                Some(existing) if offset < *existing => *current = Some(offset),
                None => *current = Some(offset),
                _ => {}
            }
        }

        if !field.children.is_empty() {
            find_first_odo_offset(&field.children, current);
        }
    }
}

fn record_end(fields: &[Field]) -> u32 {
    fields.iter().fold(0, |max_end, field| {
        let child_end = record_end(&field.children);
        max_end
            .max(field.offset.saturating_add(field.len))
            .max(child_end)
    })
}

#[cfg(test)]
mod tests {
    use super::validate_zero_length_record;
    use copybook_core::{Field, FieldKind, Occurs, Schema, TailODO};
    use copybook_error::ErrorCode;

    #[test]
    fn zero_length_payload_is_allowed_without_schema_prefix() {
        validate_zero_length_record(&Schema::new(), 1).unwrap();
    }

    #[test]
    fn zero_length_payload_rejects_fixed_schema_prefix() {
        let schema = Schema {
            lrecl_fixed: Some(10),
            ..Schema::new()
        };

        let error = validate_zero_length_record(&schema, 4).unwrap_err();

        assert_eq!(error.code, ErrorCode::CBKF221_RDW_UNDERFLOW);
        assert_eq!(
            error
                .context
                .as_ref()
                .and_then(|context| context.record_index),
            Some(4)
        );
    }

    #[test]
    fn zero_length_payload_rejects_odo_fixed_prefix() {
        let mut counter = Field::with_kind(
            5,
            "CTR".to_string(),
            FieldKind::BinaryInt {
                bits: 16,
                signed: false,
            },
        );
        counter.offset = 0;
        counter.len = 2;

        let mut array = Field::with_kind(5, "ARR".to_string(), FieldKind::Alphanum { len: 1 });
        array.offset = 2;
        array.len = 1;
        array.occurs = Some(Occurs::ODO {
            min: 0,
            max: 5,
            counter_path: "CTR".to_string(),
        });

        let schema = Schema {
            fields: vec![counter, array],
            tail_odo: Some(TailODO {
                counter_path: "CTR".to_string(),
                min_count: 0,
                max_count: 5,
                array_path: "ARR".to_string(),
            }),
            ..Schema::new()
        };

        let error = validate_zero_length_record(&schema, 2).unwrap_err();

        assert_eq!(error.code, ErrorCode::CBKF221_RDW_UNDERFLOW);
        assert!(error.message.contains("minimum 2 bytes"));
    }
}
