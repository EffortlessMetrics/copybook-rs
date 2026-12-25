// SPDX-License-Identifier: AGPL-3.0-or-later
//! Core decode / encode API for COBOL binary data.
//!
//! | Function | Direction | Scope |
//! |----------|-----------|-------|
//! | [`decode_record`] | Binary → JSON | Single record |
//! | [`encode_record`] | JSON → Binary | Single record |
//! | [`decode_file_to_jsonl`] | Binary → JSONL | Whole file |
//! | [`encode_jsonl_to_file`] | JSONL → Binary | Whole file |
#![allow(clippy::missing_inline_in_public_items)]

use crate::file::dispatch::check_text_payload;
use crate::options::{
    DecodeOptions, EncodeOptions, ExecutionPolicy, RecordFormat, ZonedEncodingFormat,
};
use crate::zoned_overpunch::ZeroSignPolicy;
use base64::Engine;
use copybook_core::{Error, ErrorCode, Result, Schema};
use serde_json::Value;
use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::convert::TryFrom;
use std::io::{BufRead, BufReader, Read, Write};
use std::sync::Arc;
use tracing::info;

mod envelope;
mod run_summary;
mod telemetry;
mod warnings;

use envelope::{RecordMetadata, build_json_envelope};
pub use run_summary::{MAX_CAPTURED_FAILURES, RecordFailure, RunSummary};
pub use warnings::increment_warning_counter;
use warnings::{reset_warning_counter, warning_count};

const MAX_WORKERS: usize = 64;

#[derive(Clone, Copy)]
enum RawCapture {
    Record,
    RecordRdw,
}

impl RawCapture {
    const fn as_str(self) -> &'static str {
        match self {
            Self::Record => "record",
            Self::RecordRdw => "record+rdw",
        }
    }
}

struct RawRecord {
    b64: String,
    capture: RawCapture,
}

fn parse_raw_rdw_frame(frame: &[u8]) -> Result<(u16, &[u8])> {
    let (raw_header, raw_payload) = frame.split_at_checked(4).ok_or_else(|| {
        Error::new(
            ErrorCode::CBKF102_RECORD_LENGTH_INVALID,
            format!(
                "Raw RDW record is {} bytes; expected at least a 4-byte header",
                frame.len()
            ),
        )
    })?;
    let header_bytes: [u8; 4] = raw_header.try_into().map_err(|_| {
        Error::new(
            ErrorCode::CBKF102_RECORD_LENGTH_INVALID,
            "Raw RDW record does not contain a complete 4-byte header",
        )
    })?;
    let header = copybook_rdw::RdwHeader::from_bytes(header_bytes);
    let declared_payload_len = usize::from(header.length());
    if declared_payload_len != raw_payload.len() {
        return Err(Error::new(
            ErrorCode::CBKF102_RECORD_LENGTH_INVALID,
            format!(
                "Raw RDW header declares {declared_payload_len} payload bytes, but {} bytes follow",
                raw_payload.len()
            ),
        ));
    }
    Ok((header.reserved(), raw_payload))
}

fn validate_captured_raw_rdw(frame: &[u8], expected_payload: &[u8]) -> Result<()> {
    let (_, raw_payload) = parse_raw_rdw_frame(frame)?;
    if raw_payload != expected_payload {
        return Err(Error::new(
            ErrorCode::CBKF102_RECORD_LENGTH_INVALID,
            "Raw RDW payload does not match the decoded record payload",
        ));
    }
    Ok(())
}

fn captured_raw_record(
    data: &[u8],
    supplied_raw: Option<&[u8]>,
    mode: crate::options::RawMode,
    format: crate::options::RecordFormat,
) -> Result<Option<RawRecord>> {
    let (bytes, capture) = match mode {
        crate::options::RawMode::Off | crate::options::RawMode::Field => return Ok(None),
        crate::options::RawMode::Record => (data, RawCapture::Record),
        crate::options::RawMode::RecordRDW => {
            let frame = supplied_raw.ok_or_else(|| {
                Error::new(
                    ErrorCode::CBKF102_RECORD_LENGTH_INVALID,
                    "RawMode::RecordRDW requires an RDW header plus payload",
                )
            })?;
            // VB captures use the inclusive-length rule; ordinary RDW
            // captures keep the payload-length rule. The two must not mix.
            if format == crate::options::RecordFormat::Vb {
                let (_, raw_payload) = parse_vb_raw_rdw_frame(frame)?;
                if raw_payload != data {
                    return Err(Error::new(
                        ErrorCode::CBKF222_BDW_LENGTH_INVALID,
                        "Raw VB payload does not match the decoded record payload",
                    ));
                }
            } else {
                validate_captured_raw_rdw(frame, data)?;
            }
            (frame, RawCapture::RecordRdw)
        }
    };
    Ok(Some(RawRecord {
        b64: base64::engine::general_purpose::STANDARD.encode(bytes),
        capture,
    }))
}

/// Decode one fixed-size COBOL record into the public JSON envelope.
///
/// This uses the supplied schema and decode options, returning the same
/// envelope shape as the streaming decode APIs for a single record.
///
/// # Errors
/// Returns an error if `data` cannot be decoded according to `schema` and
/// `options`, including field conversion errors, invalid record lengths, or
/// unsupported encoding combinations.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn decode_record(schema: &Schema, data: &[u8], options: &DecodeOptions) -> Result<Value> {
    decode_record_with_raw_data(schema, data, options, None, 0)
}

/// High-performance decode using reusable scratch buffers
///
/// This optimized version reuses memory buffers across calls to minimize allocations,
/// providing significant performance improvements for high-throughput scenarios.
///
/// # Arguments
///
/// * `schema` - The parsed copybook schema
/// * `data` - The binary record data
/// * `options` - Decoding options
/// * `scratch` - Reusable scratch buffers for optimization
///
/// # Examples
///
/// ```
/// use copybook_core::parse_copybook;
/// use copybook_codec::{decode_record_with_scratch, DecodeOptions};
/// use copybook_codec::runtime::ScratchBuffers;
/// use copybook_codec::options::{Codepage, RecordFormat};
///
/// let schema = parse_copybook("01 FLD PIC X(5).").unwrap();
/// let options = DecodeOptions::new()
///     .with_codepage(Codepage::ASCII)
///     .with_format(RecordFormat::Fixed);
/// let mut scratch = ScratchBuffers::new();
///
/// // Decode multiple records reusing the same scratch buffers
/// for record_data in [b"AAAAA", b"BBBBB", b"CCCCC"] {
///     let json = decode_record_with_scratch(&schema, record_data, &options, &mut scratch).unwrap();
///     assert!(json["fields"]["FLD"].is_string());
/// }
/// ```
///
/// # Errors
/// Returns an error if the data cannot be decoded according to the schema.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn decode_record_with_scratch(
    schema: &Schema,
    data: &[u8],
    options: &DecodeOptions,
    scratch: &mut crate::memory::ScratchBuffers,
) -> Result<Value> {
    decode_record_with_scratch_and_raw(schema, data, options, None, 0, None, scratch)
}

/// Decode a record with optional raw data and scratch buffers for maximum performance
fn decode_record_with_scratch_and_raw(
    schema: &Schema,
    data: &[u8],
    options: &DecodeOptions,
    raw_data: Option<&[u8]>,
    record_index: u64,
    record_offset: Option<u64>,
    scratch: &mut crate::memory::ScratchBuffers,
) -> Result<Value> {
    use serde_json::Map;

    let mut fields_map = Map::new();
    let mut encoding_acc = Vec::new();
    let record_raw = captured_raw_record(data, raw_data, options.emit_raw, options.format)?;

    process_fields_recursive_with_scratch(
        DecodeFields::all(&schema.fields),
        schema,
        data,
        &mut fields_map,
        options,
        scratch,
        record_index,
        &mut encoding_acc,
    )?;

    Ok(build_json_envelope(
        fields_map,
        schema,
        options,
        record_index,
        &RecordMetadata {
            length: data.len(),
            offset: record_offset,
        },
        record_raw,
        encoding_acc,
    ))
}

/// Decode a record with optional raw data for RDW format
///
/// # Errors
/// Returns an error if field decoding fails or the raw payload is inconsistent with the schema.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn decode_record_with_raw_data(
    schema: &Schema,
    data: &[u8],
    options: &DecodeOptions,
    raw_data_with_header: Option<&[u8]>,
    record_index: u64,
) -> Result<Value> {
    decode_record_with_raw_data_at_offset(
        schema,
        data,
        options,
        raw_data_with_header,
        record_index,
        None,
    )
}

fn decode_record_with_raw_data_at_offset(
    schema: &Schema,
    data: &[u8],
    options: &DecodeOptions,
    raw_data_with_header: Option<&[u8]>,
    record_index: u64,
    record_offset: Option<u64>,
) -> Result<Value> {
    use serde_json::Map;

    // Validate whole-record framing before field decoding so a malformed
    // RecordRDW capture cannot be masked by an unrelated field error.
    let record_raw =
        captured_raw_record(data, raw_data_with_header, options.emit_raw, options.format)?;

    let mut fields_map = Map::new();
    let mut scratch_buffers: Option<crate::memory::ScratchBuffers> = None;
    let mut encoding_acc = Vec::new();

    process_fields_recursive(
        DecodeFields::all(&schema.fields),
        schema,
        data,
        &mut fields_map,
        options,
        &mut scratch_buffers,
        record_index,
        &mut encoding_acc,
    )?;

    Ok(build_json_envelope(
        fields_map,
        schema,
        options,
        record_index,
        &RecordMetadata {
            length: data.len(),
            offset: record_offset,
        },
        record_raw,
        encoding_acc,
    ))
}

/// Recursively process schema fields to decode record data into a JSON map.
///
/// Iterates through the schema hierarchy, handling groups, scalars, and
/// conditional logic (ODO, REDEFINES).
#[allow(clippy::too_many_arguments)]
fn process_fields_recursive(
    fields: DecodeFields<'_>,
    schema: &Schema,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    scratch_buffers: &mut Option<crate::memory::ScratchBuffers>,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<()> {
    let filler_groups = process_object_fields(
        fields,
        schema,
        data,
        json_obj,
        options,
        scratch_buffers,
        record_index,
        encoding_acc,
    )?;
    insert_filler_group_fields(json_obj, filler_groups, encoding_acc);
    Ok(())
}

/// Decode the fields of one JSON object, returning the FILLER groups whose
/// named fields still have to be added to it.
#[allow(clippy::too_many_arguments, clippy::too_many_lines)]
fn process_object_fields(
    scope: DecodeFields<'_>,
    schema: &Schema,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    scratch_buffers: &mut Option<crate::memory::ScratchBuffers>,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<Vec<FillerGroupFields>> {
    use copybook_core::FieldKind;

    let mut deferred_group_views = Vec::new();
    let mut filler_groups = Vec::new();
    let fields = scope.fields;

    for field in fields {
        if !options.emit_filler && is_omitted_filler(field, fields) {
            continue;
        }

        match (&field.kind, &field.occurs) {
            (_, Some(occurs)) => {
                process_array_field(
                    field,
                    occurs,
                    data,
                    json_obj,
                    options,
                    scope,
                    schema,
                    scratch_buffers,
                    record_index,
                    encoding_acc,
                )
                .map_err(|error| with_field_identity(error, field))?;
            }
            (FieldKind::Group, None) if field.level > 1 => {
                let is_flattened_view = is_flattened_group_view(field, fields);
                if field.redefines_of.is_some() && !is_flattened_view {
                    // Group-over-group views are not emitted, so their bytes
                    // must not be able to fail the record either.
                    continue;
                }
                let mut group_obj = serde_json::Map::new();
                let metadata_start = encoding_acc.len();
                process_fields_recursive(
                    scope.group_children(field, options),
                    schema,
                    data,
                    &mut group_obj,
                    options,
                    scratch_buffers,
                    record_index,
                    encoding_acc,
                )
                .map_err(|error| with_field_identity(error, field))?;
                let emit_group_object = options.emit_filler || !is_filler_field(field);
                if is_flattened_view {
                    insert_decoded_group_fields(
                        json_obj,
                        &group_obj,
                        &mut encoding_acc[metadata_start..],
                    );
                    if emit_group_object {
                        deferred_group_views.push((json_field_name(field), group_obj));
                    }
                } else if emit_group_object {
                    insert_decoded_field(
                        json_obj,
                        &json_field_name(field),
                        Value::Object(group_obj),
                    );
                } else {
                    filler_groups.push(FillerGroupFields {
                        fields: group_obj,
                        metadata: metadata_start..encoding_acc.len(),
                    });
                }
            }
            (FieldKind::Group, None) => {
                filler_groups.extend(
                    process_object_fields(
                        scope.group_children(field, options),
                        schema,
                        data,
                        json_obj,
                        options,
                        scratch_buffers,
                        record_index,
                        encoding_acc,
                    )
                    .map_err(|error| with_field_identity(error, field))?,
                );
            }
            (FieldKind::Renames { .. }, None) => {
                let alias = decode_renames_alias(field, fields, data, options)
                    .map_err(|error| with_field_identity(error, field))?;
                insert_decoded_field(json_obj, &field.name, alias);
            }
            _ => {
                process_scalar_field_standard(
                    field,
                    data,
                    json_obj,
                    options,
                    scratch_buffers,
                    record_index,
                    encoding_acc,
                )
                .map_err(|error| with_field_identity(error, field))?;
            }
        }
    }

    for (name, group_obj) in deferred_group_views {
        insert_decoded_field(json_obj, &name, Value::Object(group_obj));
    }

    Ok(filler_groups)
}

/// Decoded named fields of a FILLER group.
///
/// They join the enclosing JSON object after its own fields, so a field nested
/// in FILLER never takes the key of a field declared directly in the object.
struct FillerGroupFields {
    fields: serde_json::Map<String, Value>,
    /// The group's entries in the zoned-encoding accumulator.
    metadata: std::ops::Range<usize>,
}

fn insert_filler_group_fields(
    json_obj: &mut serde_json::Map<String, Value>,
    filler_groups: Vec<FillerGroupFields>,
    encoding_acc: &mut [(String, ZonedEncodingFormat)],
) {
    for group in filler_groups {
        insert_decoded_group_fields(json_obj, &group.fields, &mut encoding_acc[group.metadata]);
    }
}

/// Attach field identity to a decode error that lacks it, as an atomic
/// pair: the field path names the field, the offset anchors it to the
/// field's record-relative start. Errors that already name a field keep
/// their own (possibly more precise) identity; outer group levels never
/// overwrite an inner field's claim.
fn with_field_identity(
    error: copybook_core::Error,
    field: &copybook_core::Field,
) -> copybook_core::Error {
    if error
        .context
        .as_ref()
        .and_then(|context| context.field_path.as_ref())
        .is_some()
    {
        return error;
    }
    error
        .with_field(field.path.clone())
        .with_offset(u64::from(field.offset))
}

/// Insert a decoded field without overwriting an earlier colliding view.
///
/// Flattened REDEFINES children share the enclosing JSON map with their
/// siblings. Preserve every view in traversal order using the repository's
/// deterministic duplicate-name convention.
fn insert_decoded_field(json_obj: &mut serde_json::Map<String, Value>, name: &str, value: Value) {
    let _ = insert_decoded_field_with_key(json_obj, name, value);
}

/// Flatten a decoded group while keeping field raw sidecars paired with their
/// emitted collision key.
fn insert_decoded_group_fields(
    json_obj: &mut serde_json::Map<String, Value>,
    group_fields: &serde_json::Map<String, Value>,
    encoding_metadata: &mut [(String, ZonedEncodingFormat)],
) {
    let mut emitted_keys = Vec::new();
    let mut metadata_used = vec![false; encoding_metadata.len()];
    for (name, value) in group_fields {
        if let Some(field_name) = name.strip_suffix("_raw_b64")
            && let Some((_, emitted_key)) = emitted_keys
                .iter()
                .rev()
                .find(|(original, _)| original == field_name)
        {
            json_obj.insert(format!("{emitted_key}_raw_b64"), value.clone());
            continue;
        }

        let emitted_key = insert_decoded_field_with_key(json_obj, name, value.clone())
            .unwrap_or_else(|| name.clone());
        if let Some((metadata_index, (metadata_name, _))) = encoding_metadata
            .iter_mut()
            .enumerate()
            .find(|(index, (metadata_name, _))| !metadata_used[*index] && metadata_name == name)
        {
            metadata_used[metadata_index] = true;
            metadata_name.clone_from(&emitted_key);
        }
        if !name.ends_with("_raw_b64") {
            emitted_keys.push((name.clone(), emitted_key));
        }
    }
}

/// Insert a decoded field and return the key actually emitted into the map.
fn insert_decoded_field_with_key(
    json_obj: &mut serde_json::Map<String, Value>,
    name: &str,
    value: Value,
) -> Option<String> {
    match json_obj.entry(name.to_owned()) {
        serde_json::map::Entry::Vacant(entry) => {
            entry.insert(value);
            return None;
        }
        serde_json::map::Entry::Occupied(_) => {}
    }

    let (base_name, has_duplicate_suffix) = duplicate_name_base(name);
    let mut candidate = if has_duplicate_suffix && json_obj.contains_key(base_name) {
        base_name.to_owned()
    } else {
        name.to_owned()
    };
    let mut suffix = 2;
    while json_obj.contains_key(&candidate) {
        candidate = format!("{base_name}__dup{suffix}");
        suffix += 1;
    }
    json_obj.insert(candidate.clone(), value);
    Some(candidate)
}

/// Return the unsuffixed schema name for a conventional `__dupN` key.
fn duplicate_name_base(name: &str) -> (&str, bool) {
    let Some((base, suffix)) = name.rsplit_once("__dup") else {
        return (name, false);
    };
    let Ok(number) = suffix.parse::<usize>() else {
        return (name, false);
    };
    if base.is_empty() || number < 2 {
        return (name, false);
    }
    (base, true)
}

/// Optimized field processing with scratch buffers for COMP-3 performance
/// CRITICAL PERFORMANCE OPTIMIZATION - reduces string allocations by 90%+
#[allow(clippy::too_many_arguments)]
fn process_fields_recursive_with_scratch(
    fields: DecodeFields<'_>,
    schema: &Schema,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    scratch: &mut crate::memory::ScratchBuffers,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<()> {
    let filler_groups = process_object_fields_with_scratch(
        fields,
        schema,
        data,
        json_obj,
        options,
        scratch,
        record_index,
        encoding_acc,
    )?;
    insert_filler_group_fields(json_obj, filler_groups, encoding_acc);
    Ok(())
}

/// Decode the fields of one JSON object, returning the FILLER groups whose
/// named fields still have to be added to it.
#[allow(clippy::too_many_arguments)]
fn process_object_fields_with_scratch(
    scope: DecodeFields<'_>,
    schema: &Schema,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    scratch: &mut crate::memory::ScratchBuffers,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<Vec<FillerGroupFields>> {
    use copybook_core::FieldKind;

    let mut deferred_group_views = Vec::new();
    let mut filler_groups = Vec::new();
    let fields = scope.fields;

    for field in fields {
        if !options.emit_filler && is_omitted_filler(field, fields) {
            continue;
        }

        match (&field.kind, &field.occurs) {
            (_, Some(occurs)) => {
                process_array_field_with_scratch(
                    field,
                    occurs,
                    data,
                    json_obj,
                    options,
                    scope,
                    schema,
                    scratch,
                    record_index,
                    encoding_acc,
                )?;
            }
            (FieldKind::Group, None) if field.level > 1 => {
                let is_flattened_view = is_flattened_group_view(field, fields);
                if field.redefines_of.is_some() && !is_flattened_view {
                    // Group-over-group views are not emitted, so their bytes
                    // must not be able to fail the record either.
                    continue;
                }
                let mut group_obj = serde_json::Map::new();
                let metadata_start = encoding_acc.len();
                process_fields_recursive_with_scratch(
                    scope.group_children(field, options),
                    schema,
                    data,
                    &mut group_obj,
                    options,
                    scratch,
                    record_index,
                    encoding_acc,
                )?;
                let emit_group_object = options.emit_filler || !is_filler_field(field);
                if is_flattened_view {
                    insert_decoded_group_fields(
                        json_obj,
                        &group_obj,
                        &mut encoding_acc[metadata_start..],
                    );
                    if emit_group_object {
                        deferred_group_views.push((json_field_name(field), group_obj));
                    }
                } else if emit_group_object {
                    insert_decoded_field(
                        json_obj,
                        &json_field_name(field),
                        Value::Object(group_obj),
                    );
                } else {
                    filler_groups.push(FillerGroupFields {
                        fields: group_obj,
                        metadata: metadata_start..encoding_acc.len(),
                    });
                }
            }
            (FieldKind::Group, None) => {
                filler_groups.extend(process_object_fields_with_scratch(
                    scope.group_children(field, options),
                    schema,
                    data,
                    json_obj,
                    options,
                    scratch,
                    record_index,
                    encoding_acc,
                )?);
            }
            (FieldKind::Renames { .. }, None) => {
                let alias = decode_renames_alias(field, fields, data, options)?;
                insert_decoded_field(json_obj, &field.name, alias);
            }
            _ => {
                process_scalar_field_with_scratch(
                    field,
                    data,
                    json_obj,
                    options,
                    scratch,
                    record_index,
                    encoding_acc,
                )?;
            }
        }
    }

    for (name, group_obj) in deferred_group_views {
        insert_decoded_field(json_obj, &name, Value::Object(group_obj));
    }

    Ok(filler_groups)
}

/// Process a single scalar field using the standard (non-scratch) decode path.
///
/// # Arguments
/// * `field` - The scalar field metadata
/// * `data` - The raw record data bytes
/// * `json_obj` - The JSON map to populate
/// * `options` - Decoding configuration
#[inline]
#[allow(clippy::too_many_arguments)]
fn process_scalar_field_standard(
    field: &copybook_core::Field,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    scratch_buffers: &mut Option<crate::memory::ScratchBuffers>,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<()> {
    let field_start = field.offset as usize;

    if field_start > data.len() {
        return Err(Error::new(
            ErrorCode::CBKD301_RECORD_TOO_SHORT,
            format!(
                "Field '{name}' starts beyond record boundary",
                name = field.name
            ),
        ));
    }

    let field_end = data.len().min(field_start + field.len as usize);

    if field_start >= field_end {
        return Ok(());
    }

    let field_data = &data[field_start..field_end];
    let value = decode_scalar_field_value_standard(field, field_data, options, scratch_buffers)
        .map_err(|error| add_zoned_overflow_context(error, field, record_index))?;

    let name = json_field_name(field);
    let emitted_key = insert_decoded_field_with_key(json_obj, &name, value);

    // Metadata must follow the key emitted by collision-aware insertion.
    if options.preserve_zoned_encoding {
        let metadata_key = emitted_key.as_deref().unwrap_or(&name);
        collect_zoned_encoding_info(field, metadata_key, field_data, options, encoding_acc);
    }

    // Emit field-level raw bytes when RawMode::Field is active
    if matches!(options.emit_raw, crate::options::RawMode::Field) {
        let raw_key = emitted_key.map_or_else(
            || format!("{}_raw_b64", json_field_name(field)),
            |key| format!("{key}_raw_b64"),
        );
        let raw_b64 = base64::engine::general_purpose::STANDARD.encode(field_data);
        json_obj.insert(raw_key, Value::String(raw_b64));
    }

    Ok(())
}

/// Process a single scalar field using optimized scratch buffers.
///
/// This path is optimized for high-throughput processing and minimizes allocations.
#[inline]
fn process_scalar_field_with_scratch(
    field: &copybook_core::Field,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    scratch: &mut crate::memory::ScratchBuffers,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<()> {
    let field_start = field.offset as usize;
    let mut field_end = field_start + field.len as usize;

    if field_start > data.len() {
        return Err(Error::new(
            ErrorCode::CBKD301_RECORD_TOO_SHORT,
            format!(
                "Field '{name}' starts beyond record boundary",
                name = field.name
            ),
        ));
    }

    if options.format.is_variable() {
        field_end = field_end.min(data.len());
    }

    if field_start >= field_end {
        return Ok(());
    }

    if field_end > data.len() {
        return Err(Error::new(
            ErrorCode::CBKD301_RECORD_TOO_SHORT,
            format!(
                "Field '{name}' at offset {offset} with length {length} exceeds data length {data_len}",
                name = field.name,
                offset = field.offset,
                length = field.len,
                data_len = data.len()
            ),
        ));
    }

    let field_data = &data[field_start..field_end];
    let value = decode_scalar_field_value_with_scratch(field, field_data, options, scratch)
        .map_err(|error| add_zoned_overflow_context(error, field, record_index))?;

    let name = json_field_name(field);
    let emitted_key = insert_decoded_field_with_key(json_obj, &name, value);

    // Metadata must follow the key emitted by collision-aware insertion.
    if options.preserve_zoned_encoding {
        let metadata_key = emitted_key.as_deref().unwrap_or(&name);
        collect_zoned_encoding_info(field, metadata_key, field_data, options, encoding_acc);
    }

    // Emit field-level raw bytes when RawMode::Field is active
    if matches!(options.emit_raw, crate::options::RawMode::Field) {
        let raw_key = emitted_key.map_or_else(
            || format!("{}_raw_b64", json_field_name(field)),
            |key| format!("{key}_raw_b64"),
        );
        let raw_b64 = base64::engine::general_purpose::STANDARD.encode(field_data);
        json_obj.insert(raw_key, Value::String(raw_b64));
    }

    Ok(())
}

#[inline]
fn add_zoned_overflow_context(
    error: Error,
    field: &copybook_core::Field,
    record_index: u64,
) -> Error {
    if error.code == ErrorCode::CBKD410_ZONED_OVERFLOW {
        error
            .with_record(record_index)
            .with_field(field.path.clone())
            .with_offset(u64::from(field.offset))
    } else {
        error
    }
}

/// Process an array field (with OCCURS clause)
#[allow(clippy::too_many_arguments)]
fn process_array_field(
    field: &copybook_core::Field,
    occurs: &copybook_core::Occurs,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    siblings: DecodeFields<'_>,
    schema: &Schema,
    scratch_buffers: &mut Option<crate::memory::ScratchBuffers>,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<()> {
    use copybook_core::FieldKind;

    let count = resolve_array_count(
        field,
        occurs,
        data,
        options,
        siblings.fields,
        schema,
        &mut ArrayScratch::Optional(scratch_buffers),
        record_index,
    )?;

    let element_size = field.len as usize;
    let array_start = field.offset as usize;
    let total_array_size = element_size * count as usize;
    let array_end = array_start + total_array_size;

    // Check if we have enough data for all array elements
    if array_end > data.len() {
        return Err(Error::new(
            ErrorCode::CBKD301_RECORD_TOO_SHORT,
            format!(
                "Array '{}' requires {} bytes but only {} bytes available",
                field.name,
                total_array_size,
                data.len().saturating_sub(array_start)
            ),
        )
        .with_field(field.path.clone())
        .with_offset(first_missing_element_offset(field, data.len())));
    }

    // Collect this array's metadata separately so its final collision-aware
    // JSON key can be applied after the array value is inserted.
    let array_metadata_start = encoding_acc.len();

    // Process array elements
    let mut array_values = Vec::new();
    let capture_raw = matches!(options.emit_raw, crate::options::RawMode::Field)
        && !matches!(field.kind, FieldKind::Group | FieldKind::Condition { .. });
    let mut raw_values = capture_raw.then(|| Vec::with_capacity(count as usize));
    for i in 0..count {
        let element_start = array_start + (i as usize * element_size);
        let element_end = element_start + element_size;

        let element_value = match &field.kind {
            FieldKind::Group => {
                // For group fields, create a modified field with adjusted offsets for this element
                let mut element_obj = serde_json::Map::new();
                let element_base_offset = u32::try_from(element_start).map_err(|_| {
                    Error::new(
                        ErrorCode::CBKD301_RECORD_TOO_SHORT,
                        format!("Array element offset {element_start} exceeds supported range"),
                    )
                })?;
                let adjusted_children =
                    adjust_field_offsets(&field.children, element_base_offset, field.offset);
                process_fields_recursive(
                    DecodeFields::uncovered(&adjusted_children, siblings.covered_end),
                    schema,
                    data,
                    &mut element_obj,
                    options,
                    scratch_buffers,
                    record_index,
                    encoding_acc,
                )?;
                Value::Object(element_obj)
            }
            FieldKind::Condition { values } => condition_value(values, "CONDITION_ARRAY"),
            _ => {
                let element_data = &data[element_start..element_end];
                if let Some(raw_values) = raw_values.as_mut() {
                    raw_values.push(Value::String(
                        base64::engine::general_purpose::STANDARD.encode(element_data),
                    ));
                }
                let val = decode_scalar_field_value_standard(
                    field,
                    element_data,
                    options,
                    scratch_buffers,
                )
                .map_err(|error| {
                    // Anchor the failure to this element, not to the array start.
                    add_zoned_overflow_context(error, field, record_index)
                        .with_field(field.path.clone())
                        .with_offset(element_start as u64)
                })?;
                if options.preserve_zoned_encoding {
                    collect_array_zoned_encoding_info(field, element_data, options, encoding_acc);
                }
                val
            }
        };

        array_values.push(element_value);
    }

    let emitted_key = insert_decoded_array_field(
        json_obj,
        field,
        array_values,
        encoding_acc,
        array_metadata_start,
    );
    insert_decoded_array_raw_sidecar(json_obj, field, emitted_key, raw_values);
    Ok(())
}

/// Process an array field with scratch buffers for COMP-3 optimization
#[allow(clippy::too_many_arguments)]
fn process_array_field_with_scratch(
    field: &copybook_core::Field,
    occurs: &copybook_core::Occurs,
    data: &[u8],
    json_obj: &mut serde_json::Map<String, Value>,
    options: &DecodeOptions,
    siblings: DecodeFields<'_>,
    schema: &Schema,
    scratch: &mut crate::memory::ScratchBuffers,
    record_index: u64,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) -> Result<()> {
    use copybook_core::FieldKind;
    use serde_json::Value;

    let count = resolve_array_count(
        field,
        occurs,
        data,
        options,
        siblings.fields,
        schema,
        &mut ArrayScratch::Direct(scratch),
        record_index,
    )?;

    let element_size = field.len as usize;
    let array_start = field.offset as usize;
    let total_array_size = element_size * count as usize;
    let array_end = array_start + total_array_size;

    if array_end > data.len() {
        return Err(Error::new(
            ErrorCode::CBKD301_RECORD_TOO_SHORT,
            format!(
                "Array field '{}' with {} elements at offset {} requires {} bytes but record has {}",
                field.name,
                count,
                array_start,
                total_array_size,
                data.len().saturating_sub(array_start)
            ),
        )
        .with_field(field.path.clone())
        .with_offset(first_missing_element_offset(field, data.len())));
    }

    let array_metadata_start = encoding_acc.len();
    let mut array_values = Vec::new();
    let capture_raw = matches!(options.emit_raw, crate::options::RawMode::Field)
        && !matches!(field.kind, FieldKind::Group | FieldKind::Condition { .. });
    let mut raw_values = capture_raw.then(|| Vec::with_capacity(count as usize));

    for i in 0..count {
        let element_offset = array_start + (i as usize * element_size);
        let element_data = &data[element_offset..element_offset + element_size];

        let element_value = match &field.kind {
            FieldKind::Group => {
                // For group arrays, each element should be an object with child fields
                let mut group_obj = serde_json::Map::new();

                // Rebase every child to this element, matching the standard
                // traversal so scratch and non-scratch decoding see the same
                // bytes for each repeated group element.
                let element_offset_u32 = u32::try_from(element_offset).map_err(|_| {
                    Error::new(
                        ErrorCode::CBKD301_RECORD_TOO_SHORT,
                        format!("Array element offset {element_offset} exceeds supported range"),
                    )
                })?;
                let adjusted_children =
                    adjust_field_offsets(&field.children, element_offset_u32, field.offset);

                process_fields_recursive_with_scratch(
                    DecodeFields::uncovered(&adjusted_children, siblings.covered_end),
                    schema,
                    data,
                    &mut group_obj,
                    options,
                    scratch,
                    record_index,
                    encoding_acc,
                )?;
                Value::Object(group_obj)
            }
            FieldKind::Condition { values } => condition_value(values, "CONDITION_ARRAY"),
            _ => {
                if let Some(raw_values) = raw_values.as_mut() {
                    raw_values.push(Value::String(
                        base64::engine::general_purpose::STANDARD.encode(element_data),
                    ));
                }
                let val =
                    decode_scalar_field_value_with_scratch(field, element_data, options, scratch)
                        .map_err(|error| add_zoned_overflow_context(error, field, record_index))?;
                if options.preserve_zoned_encoding {
                    collect_array_zoned_encoding_info(field, element_data, options, encoding_acc);
                }
                val
            }
        };

        array_values.push(element_value);
    }

    let emitted_key = insert_decoded_array_field(
        json_obj,
        field,
        array_values,
        encoding_acc,
        array_metadata_start,
    );
    insert_decoded_array_raw_sidecar(json_obj, field, emitted_key, raw_values);
    Ok(())
}

/// Record-relative offset of the first array element that a payload of
/// `available` bytes does not hold in full.
fn first_missing_element_offset(field: &copybook_core::Field, available: usize) -> u64 {
    let start = u64::from(field.offset);
    let present = (available as u64).saturating_sub(start);
    let partial = present.checked_rem(u64::from(field.len)).unwrap_or(0);
    start + present - partial
}

/// Scratch storage available while an array's element count is resolved
enum ArrayScratch<'a> {
    Optional(&'a mut Option<crate::memory::ScratchBuffers>),
    Direct(&'a mut crate::memory::ScratchBuffers),
}

#[allow(clippy::too_many_arguments)]
fn resolve_array_count(
    field: &copybook_core::Field,
    occurs: &copybook_core::Occurs,
    data: &[u8],
    options: &DecodeOptions,
    siblings: &[copybook_core::Field],
    schema: &Schema,
    scratch: &mut ArrayScratch<'_>,
    record_index: u64,
) -> Result<u32> {
    match occurs {
        copybook_core::Occurs::Fixed { count } => Ok(*count),
        copybook_core::Occurs::ODO {
            min,
            max,
            counter_path,
        } => {
            let scratch = match scratch {
                ArrayScratch::Optional(slot) => {
                    slot.get_or_insert_with(crate::memory::ScratchBuffers::new)
                }
                ArrayScratch::Direct(value) => value,
            };
            let counter_field =
                find_counter_field(counter_path, &field.path, siblings, &schema.fields)?;
            let counter_value = read_counter_field(
                counter_field,
                counter_path,
                data,
                options,
                scratch,
                record_index,
            )
            .map_err(|error| with_field_identity(error, counter_field))?;
            let validation_context = crate::odo_redefines::OdoValidationContext {
                field_path: field.path.clone(),
                counter_path: counter_path.clone(),
                record_index,
                byte_offset: u64::from(counter_field.offset),
            };
            let validation = crate::odo_redefines::validate_odo_decode(
                counter_value,
                *min,
                *max,
                &validation_context,
                options,
            )?;
            if let Some(warning) = validation.warning {
                tracing::warn!("{}", warning);
                increment_warning_counter();
            }
            Ok(validation.actual_count)
        }
    }
}

/// Find the counter of an ODO array in the group nearest to the array.
///
/// The counter may be declared in any enclosing group or elsewhere in the
/// record. Core rejects ODO inside OCCURS, so record offsets need no rebasing.
fn find_counter_field<'a>(
    counter_path: &str,
    array_path: &str,
    siblings: &'a [copybook_core::Field],
    record_fields: &'a [copybook_core::Field],
) -> Result<&'a copybook_core::Field> {
    if let Ok(counter) = find_field_by_path(siblings, counter_path) {
        return Ok(counter);
    }
    let mut enclosing_path = array_path;
    while let Some((parent_path, _)) = enclosing_path.rsplit_once('.') {
        if let Ok(parent) = find_field_by_path(record_fields, parent_path)
            && let Ok(counter) = find_field_by_path(&parent.children, counter_path)
        {
            return Ok(counter);
        }
        enclosing_path = parent_path;
    }
    find_field_by_path(record_fields, counter_path)
}

/// Read the value of a counter field for ODO arrays
fn read_counter_field(
    counter_field: &copybook_core::Field,
    counter_path: &str,
    data: &[u8],
    options: &DecodeOptions,
    scratch: &mut crate::memory::ScratchBuffers,
    record_index: u64,
) -> Result<u32> {
    let field_start = counter_field.offset as usize;
    let field_end = field_start + counter_field.len as usize;

    if field_end > data.len() {
        return Err(Error::new(
            ErrorCode::CBKD301_RECORD_TOO_SHORT,
            format!("Counter field '{counter_path}' extends beyond record"),
        ));
    }

    let field_data = &data[field_start..field_end];

    // Decode the counter value based on its type
    match &counter_field.kind {
        copybook_core::FieldKind::ZonedDecimal {
            digits,
            scale,
            signed,
            sign_separate,
        } => {
            let count = if let Some(sign_sep) = sign_separate {
                let decimal = crate::numeric::decode_zoned_decimal_sign_separate(
                    field_data,
                    *digits,
                    *scale,
                    sign_sep,
                    options.codepage,
                )?;
                decimal_counter_to_u32(&decimal, counter_path)?
            } else {
                let decimal_str = crate::numeric::decode_zoned_decimal_to_string_with_scratch(
                    field_data,
                    *digits,
                    *scale,
                    *signed,
                    options.codepage,
                    counter_field.blank_when_zero,
                    scratch,
                )
                .map_err(|error| add_zoned_overflow_context(error, counter_field, record_index))?;
                decimal_str.parse::<u32>().map_err(|_| {
                    Error::new(
                        ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                        format!("ODO counter '{counter_path}' has invalid value: {decimal_str}"),
                    )
                })?
            };

            Ok(count)
        }
        copybook_core::FieldKind::BinaryInt { bits, signed } => {
            let int_value = crate::numeric::decode_binary_int(field_data, *bits, *signed)?;
            if int_value < 0 {
                return Err(Error::new(
                    ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                    format!("ODO counter '{counter_path}' has negative value: {int_value}"),
                ));
            }
            Ok(u32::try_from(int_value).map_err(|_| {
                Error::new(
                    ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                    format!("ODO counter '{counter_path}' exceeds supported range: {int_value}"),
                )
            })?)
        }
        copybook_core::FieldKind::PackedDecimal {
            digits,
            scale,
            signed,
        } => {
            let decimal_str = crate::numeric::decode_packed_decimal_to_string_with_scratch(
                field_data, *digits, *scale, *signed, scratch,
            )?;
            let count = decimal_str.parse::<u32>().map_err(|_| {
                Error::new(
                    ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                    format!("ODO counter '{counter_path}' has invalid value: {decimal_str}"),
                )
            })?;
            Ok(count)
        }
        _ => Err(Error::new(
            ErrorCode::CBKS121_COUNTER_NOT_FOUND,
            format!("ODO counter '{counter_path}' has unsupported type"),
        )),
    }
}

/// Find a field by its path in the field hierarchy
fn find_field_by_path<'a>(
    fields: &'a [copybook_core::Field],
    path: &str,
) -> Result<&'a copybook_core::Field> {
    for field in fields {
        if field.path == path || field.name == path {
            return Ok(field);
        }
        // Search in children recursively
        if let Ok(found) = find_field_by_path(&field.children, path) {
            return Ok(found);
        }
    }

    Err(Error::new(
        ErrorCode::CBKS121_COUNTER_NOT_FOUND,
        format!("ODO counter field '{path}' not found"),
    ))
}

/// Adjust field offsets for array element processing
/// Adjust field offsets for array element processing.
///
/// Recalculates field offsets relative to a base offset (e.g., when processing
/// an OCCURS group element).
fn adjust_field_offsets(
    fields: &[copybook_core::Field],
    base_offset: u32,
    source_base_offset: u32,
) -> Vec<copybook_core::Field> {
    fields
        .iter()
        .map(|field| {
            let mut adjusted_field = field.clone();
            // Rebasing must not change the offset a FILLER key is named after.
            if let Cow::Owned(name) = json_field_name(field) {
                adjusted_field.name = name;
            }
            let relative_offset = field.offset.saturating_sub(source_base_offset);
            adjusted_field.offset = base_offset.saturating_add(relative_offset);
            if !adjusted_field.children.is_empty() {
                adjusted_field.children =
                    adjust_field_offsets(&adjusted_field.children, base_offset, source_base_offset);
            }
            adjusted_field
        })
        .collect()
}

/// Check if a field is a FILLER field (should usually be omitted from JSON).
#[inline]
fn is_filler_field(field: &copybook_core::Field) -> bool {
    field.name.eq_ignore_ascii_case("FILLER") || field.name.starts_with("_filler_")
}

/// Whether the parser left the field without a name of its own.
fn has_placeholder_name(field: &copybook_core::Field) -> bool {
    field.name.eq_ignore_ascii_case("FILLER")
        || (field.name.starts_with("_filler_0")
            && duplicate_name_base(&field.name).0 == "_filler_0")
}

/// The JSON key of a field: its name, or `_filler_<offset>` for a FILLER item.
fn json_field_name(field: &copybook_core::Field) -> Cow<'_, str> {
    if has_placeholder_name(field) {
        Cow::Owned(format!("_filler_{:08}", field.offset))
    } else {
        Cow::Borrowed(&field.name)
    }
}

/// Whether the field is FILLER and nothing inside it has a name either.
fn is_unnamed_storage(field: &copybook_core::Field) -> bool {
    is_filler_field(field)
        && field.children.iter().all(|child| {
            matches!(child.kind, copybook_core::FieldKind::Condition { .. })
                || is_unnamed_storage(child)
        })
}

/// Compare whole spans, including tables. Two u32 factors and an offset fit
/// in u64 even for a programmatic schema larger than the address space.
pub(crate) fn storage_end(field: &copybook_core::Field) -> u64 {
    let count = match field.occurs {
        Some(copybook_core::Occurs::Fixed { count }) => count,
        Some(copybook_core::Occurs::ODO { max, .. }) => max,
        None => 1,
    };
    u64::from(field.offset) + u64::from(field.len) * u64::from(count)
}

/// A projected owner cannot stand in for the bytes it no longer describes.
fn filler_owner<'a>(
    view: &copybook_core::Field,
    siblings: &'a [copybook_core::Field],
) -> Option<&'a copybook_core::Field> {
    if view.redefines_of.is_none() || !is_filler_field(view) {
        return None;
    }
    siblings.iter().find(|owner| {
        owner.redefines_of.is_none()
            && shares_redefined_storage(owner, view)
            && !is_trimmed_group(owner)
    })
}

/// Skip a named FILLER view only when the owner covers its entire extent.
fn is_omitted_filler(field: &copybook_core::Field, siblings: &[copybook_core::Field]) -> bool {
    is_unnamed_storage(field)
        || filler_owner(field, siblings)
            .is_some_and(|owner| storage_end(owner) >= storage_end(field))
}

/// A group can straddle the end of the storage already decoded through a
/// FILLER view's owner. Carry that boundary into nested groups without
/// copying or changing the schema.
#[derive(Clone, Copy)]
struct DecodeFields<'a> {
    fields: &'a [copybook_core::Field],
    covered_end: Option<u64>,
}

impl<'a> DecodeFields<'a> {
    fn all(fields: &'a [copybook_core::Field]) -> Self {
        Self {
            fields,
            covered_end: None,
        }
    }

    fn group_children(self, field: &'a copybook_core::Field, options: &DecodeOptions) -> Self {
        if options.emit_filler {
            return Self::all(&field.children);
        }
        let covered_end = self
            .covered_end
            .max(filler_owner(field, self.fields).map(storage_end));
        Self::uncovered(&field.children, covered_end)
    }

    fn uncovered(mut fields: &'a [copybook_core::Field], covered_end: Option<u64>) -> Self {
        if let Some(end) = covered_end {
            // Covered bytes need not fit the alternative picture. Leave any
            // spanning field intact so encode can verify its shared prefix.
            while let Some((child, rest)) = fields.split_first()
                && storage_end(child) <= end
            {
                fields = rest;
            }
        }
        Self {
            fields,
            covered_end,
        }
    }
}

/// Where the storage redefined by `view` starts. SYNCHRONIZED can place the view
/// itself later.
fn redefined_offset(view: &copybook_core::Field) -> u32 {
    view.offset
        .saturating_sub(view.sync_padding.map_or(0, u32::from))
}

/// Whether the REDEFINES item `view` covers the same storage as its sibling
/// `other`: the field it redefines, or another view of that field.
fn shares_redefined_storage(other: &copybook_core::Field, view: &copybook_core::Field) -> bool {
    use copybook_core::FieldKind;

    let start = redefined_offset(view);
    !matches!(
        other.kind,
        FieldKind::Condition { .. } | FieldKind::Renames { .. }
    ) && (other.offset == start || other.redefines_of.is_some() && redefined_offset(other) == start)
}

/// Decode a level-66 alias as text.
///
/// The alias is `null` when it covers packed, binary or floating-point storage,
/// whose bytes are not characters; the aliased fields carry those values.
fn decode_renames_alias(
    field: &copybook_core::Field,
    siblings: &[copybook_core::Field],
    data: &[u8],
    options: &DecodeOptions,
) -> Result<Value> {
    let Some(resolved) = &field.resolved_renames else {
        return Err(Error::new(
            ErrorCode::CBKD101_INVALID_FIELD_TYPE,
            format!(
                "RENAMES field '{name}' has no resolved metadata",
                name = field.name
            ),
        ));
    };

    let alias_start = resolved.offset as usize;
    let alias_end = alias_start + resolved.length as usize;
    let alias_data = data.get(alias_start..alias_end).ok_or_else(|| {
        Error::new(
            ErrorCode::CBKD301_RECORD_TOO_SHORT,
            format!(
                "RENAMES field '{name}' at offset {offset} with length {length} exceeds data length {data_len}",
                name = field.name,
                offset = resolved.offset,
                length = resolved.length,
                data_len = data.len()
            ),
        )
    })?;

    if alias_covers_non_text(siblings, resolved, false) {
        return Ok(Value::Null);
    }
    crate::charset::ebcdic_to_utf8(alias_data, options.codepage, options.on_decode_unmappable)
        .map(Value::String)
}

/// Whether a member of the alias holds storage that is not DISPLAY text.
fn alias_covers_non_text(
    fields: &[copybook_core::Field],
    alias: &copybook_core::schema::ResolvedRenames,
    inside_member: bool,
) -> bool {
    use copybook_core::FieldKind;

    let alias_end = alias.offset.saturating_add(alias.length);
    fields.iter().any(|field| {
        // FILLER items can share a path, so a member must also lie in the range.
        let is_member = inside_member
            || ((alias.offset..alias_end).contains(&field.offset)
                && alias.members.contains(&field.path));
        match field.kind {
            FieldKind::Group => alias_covers_non_text(&field.children, alias, is_member),
            FieldKind::PackedDecimal { .. }
            | FieldKind::BinaryInt { .. }
            | FieldKind::BinaryDecimal { .. }
            | FieldKind::FloatSingle
            | FieldKind::FloatDouble => is_member,
            FieldKind::Alphanum { .. }
            | FieldKind::ZonedDecimal { .. }
            | FieldKind::EditedNumeric { .. }
            | FieldKind::Condition { .. }
            | FieldKind::Renames { .. } => false,
        }
    })
}

/// Collect zoned encoding format info for a field when preservation is enabled.
///
/// Detects the encoding format (ASCII vs EBCDIC) from the raw field data
/// and pushes it to the accumulator for later emission as `_encoding_metadata`.
#[inline]
fn collect_zoned_encoding_info(
    field: &copybook_core::Field,
    emitted_key: &str,
    field_data: &[u8],
    options: &DecodeOptions,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) {
    if let copybook_core::FieldKind::ZonedDecimal { digits, signed, .. } = &field.kind
        && let Ok((_, Some(info))) = crate::numeric::decode_zoned_decimal_with_encoding(
            field_data,
            *digits,
            0, // scale doesn't affect encoding detection
            *signed,
            options.codepage,
            field.blank_when_zero,
            true,
        )
        && !info.has_mixed_encoding
    {
        encoding_acc.push((emitted_key.to_owned(), info.detected_format));
    }
}

/// Convert a numeric string to a JSON value respecting [`JsonNumberMode`].
///
/// In `Lossless` mode the decimal string is returned as-is (`Value::String`).
/// In `Native` mode the string becomes a JSON number when every JSON reader
/// gets the exact value back from an IEEE 754 double. Otherwise it is kept.
fn numeric_string_to_value(s: String, options: &DecodeOptions) -> Value {
    use crate::options::JsonNumberMode;

    let number = match options.json_number_mode {
        JsonNumberMode::Lossless => None,
        JsonNumberMode::Native => exact_json_number(&s),
    };
    number.map_or_else(|| Value::String(s), Value::Number)
}

/// Convert a decimal string to a JSON number, or `None` when a double would
/// round it or its magnitude is above 2^53.
fn exact_json_number(decimal: &str) -> Option<serde_json::Number> {
    /// Most digits that a double always preserves, plus the decimal point.
    const EXACT_DECIMAL_LEN: usize = f64::DIGITS as usize + 1;
    const MAX_EXACT_INTEGER: u64 = 1 << f64::MANTISSA_DIGITS;

    if !decimal.contains('.') {
        return decimal
            .parse::<i64>()
            .ok()
            .filter(|integer| integer.unsigned_abs() <= MAX_EXACT_INTEGER)
            .map(serde_json::Number::from);
    }

    let float = decimal.parse::<f64>().ok()?;
    #[allow(clippy::cast_precision_loss)] // 2^53 is exact
    let in_range = float.abs() <= MAX_EXACT_INTEGER as f64;
    // `f64` displays the shortest decimal that identifies it.
    let is_exact = decimal.len() <= EXACT_DECIMAL_LEN
        || float.to_string() == decimal.trim_end_matches('0').trim_end_matches('.');
    serde_json::Number::from_f64(float).filter(|_| in_range && is_exact)
}

/// Decode a scalar field value from raw data (standard path)
#[allow(clippy::too_many_lines)]
fn decode_scalar_field_value_standard(
    field: &copybook_core::Field,
    field_data: &[u8],
    options: &DecodeOptions,
    scratch_buffers: &mut Option<crate::memory::ScratchBuffers>,
) -> Result<Value> {
    use copybook_core::FieldKind;

    match &field.kind {
        FieldKind::Alphanum { .. } => {
            let text = crate::charset::ebcdic_to_utf8(
                field_data,
                options.codepage,
                options.on_decode_unmappable,
            )?;
            Ok(Value::String(text))
        }
        FieldKind::ZonedDecimal {
            digits,
            scale,
            signed,
            sign_separate,
        } => {
            if let Some(sign_sep) = sign_separate {
                let decimal = crate::numeric::decode_zoned_decimal_sign_separate(
                    field_data,
                    *digits,
                    *scale,
                    sign_sep,
                    options.codepage,
                )?;
                Ok(zoned_decimal_to_json_value(
                    &decimal,
                    *digits,
                    *scale,
                    field.blank_when_zero,
                    options,
                ))
            } else if options.preserve_zoned_encoding {
                // Use encoding-aware decoding for round-trip preservation
                let (decimal, _encoding_info) = crate::numeric::decode_zoned_decimal_with_encoding(
                    field_data,
                    *digits,
                    *scale,
                    *signed,
                    options.codepage,
                    field.blank_when_zero,
                    true, // preserve_encoding = true
                )?;

                // Encoding info is collected by collect_zoned_encoding_info() at the caller level
                // and emitted as _encoding_metadata in the JSON envelope
                Ok(zoned_decimal_to_json_value(
                    &decimal,
                    *digits,
                    *scale,
                    field.blank_when_zero,
                    options,
                ))
            } else {
                // Use standard decoding
                let decimal = crate::numeric::decode_zoned_decimal(
                    field_data,
                    *digits,
                    *scale,
                    *signed,
                    options.codepage,
                    field.blank_when_zero,
                )?;
                Ok(zoned_decimal_to_json_value(
                    &decimal,
                    *digits,
                    *scale,
                    field.blank_when_zero,
                    options,
                ))
            }
        }
        FieldKind::BinaryDecimal {
            bits,
            digits,
            scale,
            signed,
        } => {
            let decimal =
                crate::numeric::decode_binary_decimal(field_data, *bits, *digits, *scale, *signed)?;
            Ok(numeric_string_to_value(decimal.to_string(), options))
        }
        FieldKind::BinaryInt { bits, signed } => {
            let int_value = crate::numeric::decode_binary_int(field_data, *bits, *signed)?;
            let scratch = scratch_buffers.get_or_insert_with(crate::memory::ScratchBuffers::new);
            let formatted =
                crate::numeric::format_binary_int_to_string_with_scratch(int_value, scratch);
            Ok(numeric_string_to_value(formatted, options))
        }
        FieldKind::PackedDecimal {
            digits,
            scale,
            signed,
        } => {
            let scratch = scratch_buffers.get_or_insert_with(crate::memory::ScratchBuffers::new);
            let decimal_str = crate::numeric::decode_packed_decimal_to_string_with_scratch(
                field_data, *digits, *scale, *signed, scratch,
            )?;
            Ok(numeric_string_to_value(decimal_str, options))
        }
        FieldKind::Group => {
            // Group fields should not be processed as scalars
            Err(Error::new(
                ErrorCode::CBKD101_INVALID_FIELD_TYPE,
                format!(
                    "Cannot process group field '{name}' as scalar",
                    name = field.name
                ),
            ))
        }
        FieldKind::Condition { values } => {
            // Level-88 fields are condition names, not data scalars
            // Return structured representation for API consistency
            Ok(condition_value(values, "CONDITION"))
        }
        FieldKind::Renames { .. } => {
            // Slice-2: Decode RENAMES fields using resolved metadata
            let Some(resolved) = &field.resolved_renames else {
                return Err(Error::new(
                    ErrorCode::CBKD101_INVALID_FIELD_TYPE,
                    format!(
                        "RENAMES field '{name}' has no resolved metadata",
                        name = field.name
                    ),
                ));
            };
            // Extract the aliased byte range
            let alias_start = resolved.offset as usize;
            let alias_end = alias_start + resolved.length as usize;

            if alias_end > field_data.len() {
                return Err(Error::new(
                    ErrorCode::CBKD301_RECORD_TOO_SHORT,
                    format!(
                        "RENAMES field '{name}' at offset {offset} with length {length} exceeds data length {data_len}",
                        name = field.name,
                        offset = resolved.offset,
                        length = resolved.length,
                        data_len = field_data.len()
                    ),
                ));
            }

            // For scalar RENAMES (single member), decode that field
            // For group RENAMES (multiple members), this shouldn't be called - should be handled elsewhere
            if resolved.members.len() == 1 {
                // Single field alias - extract and decode
                let alias_data = &field_data[alias_start..alias_end];
                // Return as raw string for now - proper field decoding would require schema traversal
                let text = crate::charset::ebcdic_to_utf8(
                    alias_data,
                    options.codepage,
                    options.on_decode_unmappable,
                )?;
                return Ok(Value::String(text));
            }
            // Multi-field alias treated as alphanum for scalar context
            let alias_data = &field_data[alias_start..alias_end];
            let text = crate::charset::ebcdic_to_utf8(
                alias_data,
                options.codepage,
                options.on_decode_unmappable,
            )?;
            Ok(Value::String(text))
        }
        FieldKind::EditedNumeric {
            pic_string, scale, ..
        } => {
            // Phase E2: Decode edited PIC fields
            let raw_str = crate::charset::ebcdic_to_utf8(
                field_data,
                options.codepage,
                options.on_decode_unmappable,
            )?;

            // Tokenize the PIC pattern
            let pattern = crate::edited_pic::tokenize_edited_pic(pic_string)?;

            // Decode the edited numeric value
            let numeric_value = crate::edited_pic::decode_edited_numeric(
                &raw_str,
                &pattern,
                *scale,
                field.blank_when_zero,
            )?;

            // Return respecting json_number_mode
            Ok(numeric_string_to_value(
                numeric_value.to_decimal_string(),
                options,
            ))
        }
        FieldKind::FloatSingle => {
            let value =
                crate::numeric::decode_float_single_with_format(field_data, options.float_format)?;
            if value.is_nan() || value.is_infinite() {
                Ok(Value::Null)
            } else {
                Ok(Value::Number(
                    serde_json::Number::from_f64(f64::from(value))
                        .unwrap_or_else(|| serde_json::Number::from(0)),
                ))
            }
        }
        FieldKind::FloatDouble => {
            let value =
                crate::numeric::decode_float_double_with_format(field_data, options.float_format)?;
            if value.is_nan() || value.is_infinite() {
                Ok(Value::Null)
            } else {
                Ok(Value::Number(
                    serde_json::Number::from_f64(value)
                        .unwrap_or_else(|| serde_json::Number::from(0)),
                ))
            }
        }
    }
}

/// Whether a redefining group contributes its fields to the enclosing object.
///
/// A group view of another group is left out of the JSON, because the redefined
/// group already carries its bytes. That does not hold when a projection left
/// out the redefined group, which the parser requires to be a sibling, or kept
/// only part of it.
fn is_flattened_group_view(
    field: &copybook_core::Field,
    sibling_fields: &[copybook_core::Field],
) -> bool {
    let Some(target) = field.redefines_of.as_deref() else {
        return false;
    };

    matches!(field.kind, copybook_core::FieldKind::Group)
        && !sibling_fields.iter().any(|sibling| {
            (sibling.path == target || sibling.name == target)
                && matches!(sibling.kind, copybook_core::FieldKind::Group)
                && !is_trimmed_group(sibling)
                && (!is_filler_field(field) || storage_end(sibling) >= storage_end(field))
        })
}

/// Whether a projection removed fields that hold some of the bytes of `field`.
///
/// Layout leaves bytes of a group without a field only as SYNCHRONIZED slack.
/// Slack at the end of a table element is not recorded, so fewer than 8 missing
/// bytes there count as slack.
fn is_trimmed_group(field: &copybook_core::Field) -> bool {
    use copybook_core::FieldKind;

    if !matches!(field.kind, FieldKind::Group) {
        return false;
    }

    let mut covered_end = u64::from(field.offset);
    for child in &field.children {
        if matches!(
            child.kind,
            FieldKind::Condition { .. } | FieldKind::Renames { .. }
        ) {
            continue;
        }
        if u64::from(redefined_offset(child)) > covered_end || is_trimmed_group(child) {
            return true;
        }
        covered_end = covered_end.max(storage_end(child));
    }

    let trailing_slack = if field.occurs.is_some() && contains_synchronized(field) {
        7
    } else {
        0
    };
    covered_end.saturating_add(trailing_slack) < u64::from(field.offset) + u64::from(field.len)
}

fn contains_synchronized(field: &copybook_core::Field) -> bool {
    field.synchronized || field.children.iter().any(contains_synchronized)
}

/// Decode a scalar field value using shared scratch buffers
#[allow(clippy::too_many_lines)]
fn decode_scalar_field_value_with_scratch(
    field: &copybook_core::Field,
    field_data: &[u8],
    options: &DecodeOptions,
    scratch: &mut crate::memory::ScratchBuffers,
) -> Result<Value> {
    use copybook_core::FieldKind;

    match &field.kind {
        FieldKind::Alphanum { .. } => {
            let text = crate::charset::ebcdic_to_utf8(
                field_data,
                options.codepage,
                options.on_decode_unmappable,
            )?;
            Ok(Value::String(text))
        }
        FieldKind::ZonedDecimal {
            digits,
            scale,
            signed,
            sign_separate,
        } => {
            if let Some(sign_sep) = sign_separate {
                let decimal = crate::numeric::decode_zoned_decimal_sign_separate(
                    field_data,
                    *digits,
                    *scale,
                    sign_sep,
                    options.codepage,
                )?;
                Ok(zoned_decimal_to_json_value(
                    &decimal,
                    *digits,
                    *scale,
                    field.blank_when_zero,
                    options,
                ))
            } else {
                let decimal_str = crate::numeric::decode_zoned_decimal_to_string_with_scratch(
                    field_data,
                    *digits,
                    *scale,
                    *signed,
                    options.codepage,
                    field.blank_when_zero,
                    scratch,
                )?;
                Ok(numeric_string_to_value(decimal_str, options))
            }
        }
        FieldKind::BinaryDecimal {
            bits,
            digits,
            scale,
            signed,
        } => {
            let decimal =
                crate::numeric::decode_binary_decimal(field_data, *bits, *digits, *scale, *signed)?;
            Ok(numeric_string_to_value(decimal.to_string(), options))
        }
        FieldKind::BinaryInt { bits, signed } => {
            let int_value = crate::numeric::decode_binary_int(field_data, *bits, *signed)?;
            let formatted =
                crate::numeric::format_binary_int_to_string_with_scratch(int_value, scratch);
            Ok(numeric_string_to_value(formatted, options))
        }
        FieldKind::PackedDecimal {
            digits,
            scale,
            signed,
        } => {
            let decimal_str = crate::numeric::decode_packed_decimal_to_string_with_scratch(
                field_data, *digits, *scale, *signed, scratch,
            )?;
            Ok(numeric_string_to_value(decimal_str, options))
        }
        FieldKind::Group => Err(Error::new(
            ErrorCode::CBKD101_INVALID_FIELD_TYPE,
            format!(
                "Cannot process group field '{name}' as scalar",
                name = field.name
            ),
        )),
        FieldKind::Condition { values } => Ok(condition_value(values, "CONDITION")),
        FieldKind::Renames { .. } => {
            // Slice-2: Decode RENAMES fields using resolved metadata (with scratch buffers)
            let Some(resolved) = &field.resolved_renames else {
                return Err(Error::new(
                    ErrorCode::CBKD101_INVALID_FIELD_TYPE,
                    format!(
                        "RENAMES field '{name}' has no resolved metadata",
                        name = field.name
                    ),
                ));
            };
            // Extract the aliased byte range
            let alias_start = resolved.offset as usize;
            let alias_end = alias_start + resolved.length as usize;

            if alias_end > field_data.len() {
                return Err(Error::new(
                    ErrorCode::CBKD301_RECORD_TOO_SHORT,
                    format!(
                        "RENAMES field '{name}' at offset {offset} with length {length} exceeds data length {data_len}",
                        name = field.name,
                        offset = resolved.offset,
                        length = resolved.length,
                        data_len = field_data.len()
                    ),
                ));
            }

            // For scalar RENAMES, decode the aliased range as alphanum
            let alias_data = &field_data[alias_start..alias_end];
            let text = crate::charset::ebcdic_to_utf8(
                alias_data,
                options.codepage,
                options.on_decode_unmappable,
            )?;
            Ok(Value::String(text))
        }
        FieldKind::EditedNumeric {
            pic_string, scale, ..
        } => {
            // Phase E2: Decode edited PIC fields
            let raw_str = crate::charset::ebcdic_to_utf8(
                field_data,
                options.codepage,
                options.on_decode_unmappable,
            )?;

            // Tokenize the PIC pattern
            let pattern = crate::edited_pic::tokenize_edited_pic(pic_string)?;

            // Decode the edited numeric value
            let numeric_value = crate::edited_pic::decode_edited_numeric(
                &raw_str,
                &pattern,
                *scale,
                field.blank_when_zero,
            )?;

            // Return respecting json_number_mode (scratch path)
            Ok(numeric_string_to_value(
                numeric_value.to_decimal_string(),
                options,
            ))
        }
        FieldKind::FloatSingle => {
            let value =
                crate::numeric::decode_float_single_with_format(field_data, options.float_format)?;
            if value.is_nan() || value.is_infinite() {
                Ok(Value::Null)
            } else {
                Ok(Value::Number(
                    serde_json::Number::from_f64(f64::from(value))
                        .unwrap_or_else(|| serde_json::Number::from(0)),
                ))
            }
        }
        FieldKind::FloatDouble => {
            let value =
                crate::numeric::decode_float_double_with_format(field_data, options.float_format)?;
            if value.is_nan() || value.is_infinite() {
                Ok(Value::Null)
            } else {
                Ok(Value::Number(
                    serde_json::Number::from_f64(value)
                        .unwrap_or_else(|| serde_json::Number::from(0)),
                ))
            }
        }
    }
}

/// Build a JSON value for a Level-88 condition.
///
/// Returns a boolean if there's a single value, or an array if there are multiple.
#[inline]
fn condition_value(values: &[String], prefix: &str) -> Value {
    if values.is_empty() {
        Value::String(prefix.to_owned())
    } else {
        Value::String(format!("{prefix}({})", values.join("|")))
    }
}

/// Encode JSON data to binary using the provided schema
///
/// # Arguments
///
/// * `schema` - The parsed copybook schema
/// * `json` - The JSON data to encode
/// * `options` - Encoding options
///
/// # Examples
///
/// ```
/// use copybook_core::parse_copybook;
/// use copybook_codec::{encode_record, EncodeOptions};
/// use copybook_codec::options::{Codepage, RecordFormat};
/// use serde_json::json;
///
/// let schema = parse_copybook("01 FLD PIC X(5).").unwrap();
/// let json = json!({"fields": {"FLD": "HELLO"}});
/// let options = EncodeOptions::new()
///     .with_codepage(Codepage::ASCII)
///     .with_format(RecordFormat::Fixed);
/// let binary = encode_record(&schema, &json, &options).unwrap();
/// assert_eq!(&binary[..5], b"HELLO");
/// ```
///
/// # Errors
/// Returns an error if the JSON data cannot be encoded according to the schema.
/// RDW raw replay also returns `CBKF102_RECORD_LENGTH_INVALID` when the decoded
/// raw value is shorter than its four-byte header or a changed payload exceeds
/// the format's `u16` payload-length field.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn encode_record(schema: &Schema, json: &Value, options: &EncodeOptions) -> Result<Vec<u8>> {
    encode_record_impl(schema, json, options, ExecutionPolicy::direct(false), None)
}

/// Encode one JSON record under a reviewed [`ExecutionPolicy`].
///
/// The reviewed `maximum_record_length` bound governs the logical payload
/// bytes produced for the record: field-encoded payloads and raw-replay
/// payloads are validated before any record header/payload pair is written.
/// An over-cap record fails with `CBKF226_RECORD_BOUND_EXCEEDED`.
///
/// # Errors
///
/// Returns the record-encoding error, or `CBKF226_RECORD_BOUND_EXCEEDED`
/// when the produced payload exceeds the reviewed bound.
#[must_use = "Handle the Result or propagate the error"]
#[inline]
pub fn encode_record_with_policy(
    schema: &Schema,
    json: &Value,
    options: &EncodeOptions,
    policy: ExecutionPolicy,
) -> Result<Vec<u8>> {
    encode_record_impl(schema, json, options, policy, None)
}

fn encode_record_impl(
    schema: &Schema,
    json: &Value,
    options: &EncodeOptions,
    policy: ExecutionPolicy,
    record_index: Option<u64>,
) -> Result<Vec<u8>> {
    let root_obj = json.as_object().ok_or_else(|| {
        Error::new(
            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
            "Expected JSON object for record envelope",
        )
    })?;
    let encoding_metadata = root_obj
        .get("_encoding_metadata")
        .and_then(Value::as_object);
    let fields_value = if let Some(fields_val) = root_obj.get("fields") {
        fields_val.as_object().ok_or_else(|| {
            Error::new(
                ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                "`fields` must be a JSON object",
            )
        })?;
        fields_val
    } else {
        json
    };

    if let Some((framed, payload_len)) =
        encode_raw_replay(root_obj, fields_value, schema, encoding_metadata, options)?
    {
        policy.check_encoded_payload(payload_len, options.format, record_index)?;
        return Ok(framed);
    }

    match options.format {
        RecordFormat::Fixed => {
            let payload = encode_fields_to_bytes(schema, fields_value, encoding_metadata, options)?;
            policy.check_encoded_payload(payload.len(), options.format, record_index)?;
            Ok(payload)
        }
        RecordFormat::RDW => {
            let payload = encode_fields_to_bytes(schema, fields_value, encoding_metadata, options)?;
            policy.check_encoded_payload(payload.len(), options.format, record_index)?;

            // Create RDW record
            let rdw_record = crate::record::RDWRecord::try_new(payload)?;
            let mut result = Vec::new();
            result.extend_from_slice(&rdw_record.header);
            result.extend_from_slice(&rdw_record.payload);
            Ok(result)
        }
        RecordFormat::Vb => {
            let payload = encode_fields_to_bytes(schema, fields_value, encoding_metadata, options)?;
            policy.check_encoded_payload(payload.len(), options.format, record_index)?;

            // Frame one record inside one BDW block.
            let mut block = Vec::new();
            let mut writer = crate::record::VbBlockWriter::new(&mut block);
            writer.write_record_from_payload(&payload, 0)?;
            writer.finish()?;
            Ok(block)
        }
        RecordFormat::Text => {
            let mut payload =
                encode_fields_to_bytes(schema, fields_value, encoding_metadata, options)?;
            policy.check_encoded_payload(payload.len(), options.format, record_index)?;
            check_text_payload(&payload, options.text_terminator)?;
            payload.extend_from_slice(options.text_terminator.as_bytes());
            Ok(payload)
        }
    }
}

fn parse_raw_capture(root: &serde_json::Map<String, Value>) -> Result<Option<RawCapture>> {
    match root.get("raw_capture") {
        None => Ok(None),
        Some(Value::String(value)) if value == "record" => Ok(Some(RawCapture::Record)),
        Some(Value::String(value)) if value == "record+rdw" => Ok(Some(RawCapture::RecordRdw)),
        Some(value) => Err(Error::new(
            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
            format!("Invalid raw_capture {value}; expected 'record' or 'record+rdw'"),
        )),
    }
}

/// Replay captured raw bytes, reporting the framed bytes alongside the
/// logical payload length the reviewed record bound governs.
fn encode_raw_replay(
    root: &serde_json::Map<String, Value>,
    fields: &Value,
    schema: &Schema,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    options: &EncodeOptions,
) -> Result<Option<(Vec<u8>, usize)>> {
    if !options.use_raw {
        return Ok(None);
    }
    let Some(raw_str) = root
        .get("raw_b64")
        .or_else(|| root.get("__raw_b64"))
        .and_then(Value::as_str)
    else {
        return Ok(None);
    };
    let capture = parse_raw_capture(root)?;
    let raw_data = base64::engine::general_purpose::STANDARD
        .decode(raw_str)
        .map_err(|error| {
            Error::new(
                ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                format!("Invalid base64 in raw_b64: {error}"),
            )
        })?;

    // RDW may rebuild a changed frame. Measure its emitted payload below.
    let payload_len = match (options.format, capture) {
        (RecordFormat::Vb, None | Some(RawCapture::RecordRdw)) => {
            parse_vb_raw_rdw_frame(&raw_data)?.1.len()
        }
        _ => raw_data.len(),
    };

    // Fixed-width replay refuses short tails and overlong captures: only
    // exact multiples decode, so only exact widths encode. Framed
    // (`record+rdw`) captures keep their own conflict error below.
    if matches!(options.format, RecordFormat::Fixed | RecordFormat::Text)
        && !matches!(capture, Some(RawCapture::RecordRdw))
        && let Some(width) = schema.lrecl_fixed
        && raw_data.len() != width as usize
    {
        // The record index rides in the error context the caller attaches;
        // duplicating it here reads twice on the CLI.
        return Err(Error::new(
            ErrorCode::CBKE532_RAW_LENGTH_MISMATCH,
            format!(
                "raw_b64 holds {} bytes, fixed layout needs {width}",
                raw_data.len(),
            ),
        ));
    }

    match options.format {
        RecordFormat::Fixed => encode_fixed_raw_replay(raw_data, capture),
        // Raw capture holds payload bytes only; text framing re-appends the
        // configured terminator the same way field encoding does.
        RecordFormat::Text => {
            if matches!(capture, Some(RawCapture::RecordRdw)) {
                return Err(Error::new(
                    ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                    "raw_capture 'record+rdw' conflicts with text record format",
                ));
            }
            check_text_payload(&raw_data, options.text_terminator)?;
            let mut framed = raw_data;
            framed.extend_from_slice(options.text_terminator.as_bytes());
            Ok(framed)
        }
        RecordFormat::RDW => {
            let frame = encode_rdw_raw_replay(
                raw_data,
                capture,
                fields,
                schema,
                encoding_metadata,
                options,
            )?;
            let len = frame.len().saturating_sub(crate::record::RDW_HEADER_LEN);
            return Ok(Some((frame, len)));
        }
        RecordFormat::Vb => encode_vb_raw_replay(raw_data, capture),
    }
    .map(|framed| Some((framed, payload_len)))
}

/// Replay captured VB raw bytes into one BDW block.
///
/// A `Record` capture holds the bare payload; a `RecordRDW` capture holds the
/// record RDW plus payload. Either way the replayed bytes are framed as one
/// single-record block, deterministically.
fn encode_vb_raw_replay(raw_data: Vec<u8>, capture: Option<RawCapture>) -> Result<Vec<u8>> {
    let framed = if matches!(capture, Some(RawCapture::Record)) {
        // Bare payload: frame one RDW (length includes its header) first.
        let rdw_len = raw_data.len() + crate::record::RDW_HEADER_LEN;
        let rdw_len = u16::try_from(rdw_len).map_err(|_| {
            Error::new(
                ErrorCode::CBKF222_BDW_LENGTH_INVALID,
                format!("VB raw replay payload too large: {rdw_len} bytes"),
            )
        })?;
        let mut framed = Vec::with_capacity(rdw_len as usize);
        framed.extend_from_slice(&rdw_len.to_be_bytes());
        framed.extend_from_slice(&[0, 0]);
        framed.extend_from_slice(&raw_data);
        framed
    } else {
        // Validate framing before replay so a malformed raw frame cannot be
        // masked by re-framing. VB captures use the inclusive-length rule
        // (LL counts the RDW header); the payload-length rule of
        // `parse_raw_rdw_frame` would reject every valid VB capture.
        parse_vb_raw_rdw_frame(&raw_data)?;
        raw_data
    };
    let block_len = framed.len() + crate::record::BDW_HEADER_LEN;
    let header = crate::record::BdwHeader::from_block_len(block_len)?;
    let mut block = Vec::with_capacity(block_len);
    block.extend_from_slice(&header.bytes());
    block.extend_from_slice(&framed);
    Ok(block)
}

/// Validate one VB-captured RDW frame (`RDW header + payload`) before replay.
///
/// Unlike [`parse_raw_rdw_frame`], the length rule is inclusive: the
/// declared LL counts its own 4-byte header (mainframe convention inside VB
/// blocks). The original RDW bytes are preserved untouched on success.
///
/// # Errors
/// Returns `CBKF222_BDW_LENGTH_INVALID` when the frame is shorter than a
/// header or its declared LL disagrees with the available bytes.
fn parse_vb_raw_rdw_frame(frame: &[u8]) -> Result<(u16, &[u8])> {
    let (raw_header, raw_payload) = frame.split_at_checked(4).ok_or_else(|| {
        Error::new(
            ErrorCode::CBKF222_BDW_LENGTH_INVALID,
            format!(
                "Raw VB record is {} bytes; expected at least a 4-byte RDW header",
                frame.len()
            ),
        )
    })?;
    let header_bytes: [u8; 4] = raw_header.try_into().map_err(|_| {
        Error::new(
            ErrorCode::CBKF222_BDW_LENGTH_INVALID,
            "Raw VB record does not contain a complete 4-byte RDW header",
        )
    })?;
    let declared_len = usize::from(u16::from_be_bytes([header_bytes[0], header_bytes[1]]));
    if declared_len < crate::record::RDW_HEADER_LEN
        || declared_len != raw_payload.len() + crate::record::RDW_HEADER_LEN
    {
        return Err(Error::new(
            ErrorCode::CBKF222_BDW_LENGTH_INVALID,
            format!(
                "Raw VB RDW header declares {declared_len} bytes (inclusive), but {} payload bytes follow",
                raw_payload.len()
            ),
        ));
    }
    let reserved = u16::from_be_bytes([header_bytes[2], header_bytes[3]]);
    Ok((reserved, raw_payload))
}

fn encode_fixed_raw_replay(raw_data: Vec<u8>, capture: Option<RawCapture>) -> Result<Vec<u8>> {
    if matches!(capture, Some(RawCapture::RecordRdw)) {
        return Err(Error::new(
            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
            "raw_capture 'record+rdw' conflicts with fixed record format",
        ));
    }
    Ok(raw_data)
}

fn encode_rdw_raw_replay(
    raw_data: Vec<u8>,
    capture: Option<RawCapture>,
    fields: &Value,
    schema: &Schema,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    options: &EncodeOptions,
) -> Result<Vec<u8>> {
    if matches!(capture, Some(RawCapture::Record)) {
        return Ok(crate::record::RDWRecord::try_with_reserved(raw_data, 0)?.as_bytes());
    }

    // Validate framing before field encoding so a malformed raw frame cannot
    // be masked by an unrelated field error.
    let (reserved, raw_payload) = parse_raw_rdw_frame(&raw_data)?;
    if captured_fields_match(schema, raw_payload, fields, options) {
        return Ok(raw_data);
    }
    let field_payload = encode_fields_to_bytes(schema, fields, encoding_metadata, options)?;
    Ok(crate::record::RDWRecord::try_with_reserved(field_payload, reserved)?.as_bytes())
}

/// Comparing re-encoded bytes would treat omitted FILLER, padding, and
/// alternative numeric encodings as edits. Compare the decoded values instead.
/// The envelope carries neither the FILLER switch nor the JSON number mode.
fn captured_fields_match(
    schema: &Schema,
    payload: &[u8],
    fields: &Value,
    options: &EncodeOptions,
) -> bool {
    use crate::options::JsonNumberMode;

    let mut decode = DecodeOptions::new()
        .with_format(RecordFormat::RDW)
        .with_codepage(options.codepage)
        .with_preferred_zoned_encoding(options.preferred_zoned_encoding)
        .with_float_format(options.float_format);
    for emit_filler in [false, true] {
        decode.emit_filler = emit_filler;
        for mode in [JsonNumberMode::Lossless, JsonNumberMode::Native] {
            decode.json_number_mode = mode;
            if decode_record(schema, payload, &decode)
                .is_ok_and(|record| record.get("fields") == Some(fields))
            {
                return true;
            }
        }
    }
    false
}

/// Require exactly one supplied view for every REDEFINES cluster (NORMATIVE).
///
/// Clusters are checked in the JSON object that holds their views, so repeated
/// elements and same-named fields elsewhere do not count as competing views. A
/// cluster inside a view that is not supplied has nothing to encode.
fn validate_redefines_views(
    fields: &[copybook_core::Field],
    scope: &JsonScope<'_>,
    occurrence_shift: usize,
) -> Result<()> {
    if !fields.iter().any(contains_redefines) {
        return Ok(());
    }

    for views in redefines_clusters(fields) {
        let supplied = scope.supplied_views(&views);
        // A longer FILLER may be the only source of the trailing bytes. The
        // encoder verifies the shared prefix before accepting this pair.
        if let [owner, view] = supplied.as_slice()
            && is_filler_extension(owner, view)
        {
            continue;
        }
        let supplied: Vec<&str> = supplied.iter().map(|view| view.path.as_str()).collect();
        if let Some(owner) = views.first() {
            crate::odo_redefines::require_single_redefines_view(
                &owner.path,
                &supplied,
                shifted_field_offset(owner, occurrence_shift)?,
            )?;
        }
    }

    let unused_views = scope.unused_views(fields);
    for field in fields {
        if unused_views.contains(&std::ptr::from_ref(field)) {
            continue;
        }
        if is_plain_group(field) {
            let nested = scope.nested(field);
            validate_redefines_views(
                &field.children,
                nested.as_ref().unwrap_or(scope),
                occurrence_shift,
            )?;
        } else {
            for (element, object) in scope.elements(field) {
                validate_redefines_views(
                    &field.children,
                    &JsonScope::resolve(&field.children, object),
                    occurrence_shift + element * field.len as usize,
                )?;
            }
        }
    }

    Ok(())
}

fn contains_redefines(field: &copybook_core::Field) -> bool {
    field.redefines_of.is_some() || field.children.iter().any(contains_redefines)
}

/// Group sibling fields that share storage through REDEFINES, owner first.
///
/// Layout places every view relative to the storage it redefines, which also
/// joins a view that redefines another view. A projection can omit the owner,
/// leaving only the redefining views.
fn redefines_clusters(fields: &[copybook_core::Field]) -> Vec<Vec<&copybook_core::Field>> {
    let mut clusters: Vec<Vec<&copybook_core::Field>> = Vec::new();
    for (index, view) in fields.iter().enumerate() {
        if view.redefines_of.is_none() {
            continue;
        }
        if let Some(cluster) = clusters.iter_mut().find(|cluster| {
            cluster
                .iter()
                .any(|member| shares_redefined_storage(member, view))
        }) {
            cluster.push(view);
            continue;
        }
        let owner = fields[..index]
            .iter()
            .rfind(|field| shares_redefined_storage(field, view));
        clusters.push(owner.into_iter().chain([view]).collect());
    }
    clusters
}

/// Validate each selected table independently. Concatenated level-01
/// records can each declare an ODO table, even with the same bare name.
fn validate_odo_tables(
    schema: &Schema,
    fields: &[copybook_core::Field],
    scope: &JsonScope<'_>,
    options: &EncodeOptions,
) -> Result<()> {
    for field in fields {
        if matches!(field.occurs, Some(copybook_core::Occurs::ODO { .. })) {
            validate_odo_table(schema, field, scope, options)?;
        } else if !field.children.is_empty() {
            validate_odo_tables(schema, &field.children, scope, options)?;
        }
    }
    Ok(())
}

fn validate_odo_table(
    schema: &Schema,
    array_field: &copybook_core::Field,
    scope: &JsonScope<'_>,
    options: &EncodeOptions,
) -> Result<()> {
    let Some(copybook_core::Occurs::ODO {
        min,
        max,
        counter_path,
    }) = &array_field.occurs
    else {
        return Ok(());
    };

    let counter_field = find_counter_field(counter_path, &array_field.path, &[], &schema.fields)
        .map_err(|_| {
            crate::odo_redefines::handle_missing_counter_field(
                counter_path,
                &array_field.path,
                schema,
                0,
                0,
            )
        })?;

    if let Some(array) = scope
        .find(&schema.fields, array_field)
        .and_then(Value::as_array)
    {
        let Some(counter_json_value) = scope.find(&schema.fields, counter_field) else {
            return Err(crate::odo_redefines::handle_missing_counter_field(
                &counter_field.path,
                &array_field.path,
                schema,
                0,
                u64::from(counter_field.offset),
            ));
        };

        // The counter field is encoded independently as a scalar, and the array
        // is written using its own length. If the two disagree, whichever value
        // wins at encode time makes the other one wrong on decode - silently
        // dropping array elements or leaving a stale counter. Reject the
        // inconsistent input instead of guessing which side is authoritative.
        if let Some(counter_count) = json_counter_value_as_usize(counter_json_value)
            && counter_count != array.len()
        {
            return Err(Error::new(
                ErrorCode::CBKE521_ARRAY_LEN_OOB,
                format!(
                    "ODO counter '{}' value ({counter_count}) does not match array '{}' length ({})",
                    counter_field.path,
                    array_field.path,
                    array.len()
                ),
            )
            .with_context(crate::odo_redefines::create_comprehensive_error_context(
                0,
                &array_field.path,
                u64::from(array_field.offset),
                Some(format!(
                    "counter_field={}, counter_value={counter_count}, array_length={}",
                    counter_field.path,
                    array.len()
                )),
            )));
        }

        let context = crate::odo_redefines::OdoValidationContext {
            field_path: array_field.path.clone(),
            counter_path: counter_field.path.clone(),
            record_index: 0,
            byte_offset: u64::from(array_field.offset),
        };

        crate::odo_redefines::validate_odo_encode(array.len(), *min, *max, &context, options)?;
    }

    Ok(())
}

/// The ODO array at the highest offset.
pub(crate) fn last_odo_array(fields: &[copybook_core::Field]) -> Option<&copybook_core::Field> {
    fields
        .iter()
        .filter_map(|field| {
            if matches!(field.occurs, Some(copybook_core::Occurs::ODO { .. })) {
                Some(field)
            } else {
                last_odo_array(&field.children)
            }
        })
        .max_by_key(|array| array.offset)
}

/// Parse a JSON counter field value (string or number) into an element count.
fn json_counter_value_as_usize(value: &Value) -> Option<usize> {
    match value {
        Value::Number(n) => n.as_u64().and_then(|v| usize::try_from(v).ok()),
        Value::String(s) => s.trim().parse::<usize>().ok(),
        _ => None,
    }
}

/// Helper function to encode JSON fields to binary payload
fn encode_fields_to_bytes(
    schema: &Schema,
    json: &Value,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    options: &EncodeOptions,
) -> Result<Vec<u8>> {
    let maximum_record_length = schema.lrecl_fixed.unwrap_or_else(|| {
        // For variable length, estimate based on schema
        schema.fields.iter().map(|f| f.len).sum::<u32>()
    }) as usize;
    let scope = json
        .as_object()
        .map(|object| JsonScope::resolve(&schema.fields, object));
    // Unchanged raw replay bypasses field encoding. Any rebuild, including
    // an edit to a framed RDW capture, must obey the same view and ODO rules.
    if let Some(scope) = &scope {
        validate_redefines_views(&schema.fields, scope, 0)?;
        validate_odo_tables(schema, &schema.fields, scope, options)?;
    }
    let record_length = if options.format.is_variable() {
        scope
            .as_ref()
            .and_then(|scope| rdw_record_length_for_json(schema, scope))
            .unwrap_or(maximum_record_length)
    } else {
        maximum_record_length
    };

    let mut buffer = vec![0u8; record_length];

    if let Some(scope) = scope {
        // Supplied values are written over the defaults, so a default can never
        // hide the bytes of another REDEFINES view.
        blank_text_fillers(
            &schema.fields,
            &scope,
            &mut buffer,
            0,
            crate::charset::space_byte(options.codepage),
        );
        encode_fields_recursive(
            &schema.fields,
            &scope,
            "",
            encoding_metadata,
            &mut buffer,
            0,
            options,
        )?;
    }

    Ok(buffer)
}

/// Return the payload length required by one JSON record for RDW encoding.
///
/// `Schema::lrecl_fixed` is the maximum allocation for an ODO layout. RDW
/// records are variable-length, so retaining that allocation would silently
/// add zero-filled occurrences during a decode → encode round-trip. Preserve
/// any fixed storage after a nested ODO group when calculating the length.
fn rdw_record_length_for_json(schema: &Schema, scope: &JsonScope<'_>) -> Option<usize> {
    let array_field = last_odo_array(&schema.fields)?;
    let Some(copybook_core::Occurs::ODO { max, .. }) = array_field.occurs else {
        return None;
    };
    let field_offset = usize::try_from(array_field.offset).ok()?;
    let field_length = usize::try_from(array_field.len).ok()?;
    let maximum_array_end = array_field
        .offset
        .checked_add(array_field.len.checked_mul(max)?)?;
    let maximum_array_end = usize::try_from(maximum_array_end).ok()?;
    let schema_length = usize::try_from(schema.lrecl_fixed?).ok()?;
    // Offsets are absolute. Trimming an earlier table would move or
    // truncate a later level-01 record, even when that record is projected out.
    if maximum_array_end != schema_length {
        return None;
    }
    let array = scope.find(&schema.fields, array_field)?.as_array()?;
    field_offset.checked_add(field_length.checked_mul(array.len())?)
}

/// Fill text FILLER items with spaces, as the fields around them would be.
///
/// JSON usually omits FILLER, and NUL bytes are not blank to a COBOL program.
/// FILLER inside a REDEFINES view that is not supplied is left alone, because
/// its bytes belong to the view that is.
fn blank_text_fillers(
    fields: &[copybook_core::Field],
    scope: &JsonScope<'_>,
    buffer: &mut [u8],
    occurrence_shift: usize,
    space: u8,
) {
    use copybook_core::{FieldKind, Occurs};

    if !fields.iter().any(contains_text_filler) {
        return;
    }

    let unused_views = scope.unused_views(fields);
    for field in fields {
        if unused_views.contains(&std::ptr::from_ref(field)) {
            continue;
        }
        if is_plain_group(field) {
            let nested = scope.nested(field);
            blank_text_fillers(
                &field.children,
                nested.as_ref().unwrap_or(scope),
                buffer,
                occurrence_shift,
                space,
            );
        } else if let Some(Occurs::Fixed { count }) = field.occurs
            && is_unnamed_storage(field)
            && matches!(field.kind, FieldKind::Group)
            && scope.value(field).is_none_or(Value::is_null)
        {
            // The decoder omits a table without named fields altogether.
            let empty = serde_json::Map::new();
            let element_scope = JsonScope::resolve(&field.children, &empty);
            for element in 0..count as usize {
                blank_text_fillers(
                    &field.children,
                    &element_scope,
                    buffer,
                    occurrence_shift + element * field.len as usize,
                    space,
                );
            }
        } else if matches!(field.kind, FieldKind::Group) {
            for (element, object) in scope.elements(field) {
                blank_text_fillers(
                    &field.children,
                    &JsonScope::resolve(&field.children, object),
                    buffer,
                    occurrence_shift + element * field.len as usize,
                    space,
                );
            }
        } else if contains_text_filler(field) {
            let count = match field.occurs {
                None => 1,
                Some(Occurs::Fixed { count }) => count as usize,
                Some(Occurs::ODO { .. }) => 0,
            };
            let start = field.offset as usize + occurrence_shift;
            let end = start + count * field.len as usize;
            if let Some(storage) = buffer.get_mut(start..end) {
                storage.fill(space);
            }
        }
    }
}

fn contains_text_filler(field: &copybook_core::Field) -> bool {
    use copybook_core::FieldKind;

    match field.kind {
        FieldKind::Group => field.children.iter().any(contains_text_filler),
        FieldKind::Alphanum { .. } | FieldKind::EditedNumeric { .. } => is_filler_field(field),
        _ => false,
    }
}

fn shifted_field_offset(field: &copybook_core::Field, shift: usize) -> Result<usize> {
    shift.checked_add(field.offset as usize).ok_or_else(|| {
        Error::new(
            ErrorCode::CBKE521_ARRAY_LEN_OOB,
            format!("Field '{}' offset exceeds the address space", field.path),
        )
        .with_field(field.path.clone())
    })
}

/// Recursively encode fields into the buffer.
///
/// Every field is written at its resolved layout offset, so SYNCHRONIZED slack
/// and fields omitted by a projection keep their space. `occurrence_shift` is
/// the distance from the first OCCURS element, which layout offsets describe,
/// to the element being written; it is zero outside arrays.
fn encode_fields_recursive(
    fields: &[copybook_core::Field],
    scope: &JsonScope<'_>,
    path_prefix: &str,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    buffer: &mut [u8],
    occurrence_shift: usize,
    options: &EncodeOptions,
) -> Result<()> {
    let unused_views = scope.unused_views(fields);
    for field in fields {
        // The null that marks a view as unused is not a value: COMP-1 and
        // COMP-2 would store it as NaN over the view in use.
        if unused_views.contains(&std::ptr::from_ref(field)) {
            continue;
        }
        // A field crossing the end of the owner (including an OCCURS table)
        // cannot be split into two JSON values. Check its shared bytes instead
        // of silently overwriting a conflicting value for the named owner.
        let owner = filler_owner(field, fields)
            .filter(|owner| is_filler_extension(owner, field) && scope.supplies(owner));
        let shared = if let Some(owner) = owner {
            let start = shifted_field_offset(owner, occurrence_shift)?;
            let (range, bytes) = usize::try_from(storage_end(owner))
                .ok()
                .and_then(|end| end.checked_add(occurrence_shift))
                .and_then(|end| buffer.get(start..end).map(|bytes| (start..end, bytes)))
                .ok_or_else(|| {
                    Error::new(
                        ErrorCode::CBKE521_ARRAY_LEN_OOB,
                        format!("REDEFINES owner '{}' extends past the record", owner.path),
                    )
                    .with_field(owner.path.clone())
                })?;
            Some((owner, range, bytes.to_vec()))
        } else {
            None
        };
        let field_path = if path_prefix.is_empty() {
            field.name.clone()
        } else {
            format!("{path_prefix}.{}", field.name)
        };

        if let Some(json_field_name) = scope.key(field) {
            encode_single_field(
                field,
                &FieldNames {
                    path: &field_path,
                    json: json_field_name,
                },
                scope,
                encoding_metadata,
                buffer,
                shifted_field_offset(field, occurrence_shift)?,
                options,
            )?;
        } else if is_plain_group(field) {
            encode_fields_recursive(
                &field.children,
                scope,
                &field_path,
                encoding_metadata,
                buffer,
                occurrence_shift,
                options,
            )?;
        }
        if let Some((owner, range, bytes)) = shared
            && buffer.get(range.clone()) != Some(bytes.as_slice())
        {
            crate::odo_redefines::require_single_redefines_view(
                &owner.path,
                &[&owner.path, &field.path],
                range.start,
            )?;
        }
    }

    Ok(())
}

#[inline]
fn collect_array_zoned_encoding_info(
    field: &copybook_core::Field,
    field_data: &[u8],
    options: &DecodeOptions,
    encoding_acc: &mut Vec<(String, ZonedEncodingFormat)>,
) {
    collect_zoned_encoding_info(field, &field.name, field_data, options, encoding_acc);
}

fn insert_decoded_array_field(
    json_obj: &mut serde_json::Map<String, Value>,
    field: &copybook_core::Field,
    array_values: Vec<Value>,
    encoding_acc: &mut [(String, ZonedEncodingFormat)],
    metadata_start: usize,
) -> Option<String> {
    let name = json_field_name(field);
    let emitted_key = insert_decoded_field_with_key(json_obj, &name, Value::Array(array_values));
    finalize_array_zoned_metadata(
        &field.kind,
        encoding_acc,
        metadata_start,
        emitted_key.as_deref().unwrap_or(&name),
    );
    emitted_key
}

fn insert_decoded_array_raw_sidecar(
    json_obj: &mut serde_json::Map<String, Value>,
    field: &copybook_core::Field,
    emitted_key: Option<String>,
    raw_values: Option<Vec<Value>>,
) {
    let Some(raw_values) = raw_values else {
        return;
    };
    let raw_key = emitted_key.map_or_else(
        || format!("{}_raw_b64", json_field_name(field)),
        |key| format!("{key}_raw_b64"),
    );
    json_obj.insert(raw_key, Value::Array(raw_values));
}

fn finalize_array_zoned_metadata(
    field_kind: &copybook_core::FieldKind,
    encoding_acc: &mut [(String, ZonedEncodingFormat)],
    metadata_start: usize,
    emitted_key: &str,
) {
    if !matches!(field_kind, copybook_core::FieldKind::ZonedDecimal { .. }) {
        return;
    }
    let metadata_key = emitted_key.to_owned();
    for (key, _) in &mut encoding_acc[metadata_start..] {
        key.clone_from(&metadata_key);
    }
}

struct FieldNames<'a> {
    path: &'a str,
    json: &'a str,
}

/// How strongly a field is entitled to a key in a JSON object.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum KeyClaim {
    /// The decoder always emits the field in this object.
    Own,
    /// The decoder emits the field here because it flattens a REDEFINES view.
    FlattenedView,
    /// The decoder never emits the field here. It may still be supplied by hand,
    /// because children of an absent group are looked up in the enclosing object.
    Borrowed,
}

struct KeyClaimant<'a> {
    field: &'a copybook_core::Field,
    /// The name the field's key is based on.
    name: Cow<'a, str>,
    claim: KeyClaim,
    /// Whether the field is a group whose children are not listed as claimants.
    children_unlisted: bool,
}

impl<'a> KeyClaimant<'a> {
    fn new(
        field: &'a copybook_core::Field,
        claim: KeyClaim,
        object: &serde_json::Map<String, Value>,
    ) -> Self {
        // A FILLER item may also be supplied under its plain schema name.
        let mut name = json_field_name(field);
        if !object.contains_key(name.as_ref()) && object.contains_key(&field.name) {
            name = Cow::Borrowed(&field.name);
        }
        Self {
            field,
            name,
            claim,
            children_unlisted: false,
        }
    }

    /// Whether the claim is for the named object of a group whose children can
    /// also appear directly in the enclosing object.
    fn is_optional_wrapper(&self) -> bool {
        is_plain_group(self.field) && self.field.redefines_of.is_some()
    }
}

/// A group that is one JSON object rather than an array of them.
fn is_plain_group(field: &copybook_core::Field) -> bool {
    matches!(field.kind, copybook_core::FieldKind::Group) && field.occurs.is_none()
}

fn is_filler_extension(owner: &copybook_core::Field, view: &copybook_core::Field) -> bool {
    owner.redefines_of.is_none()
        && !is_filler_field(owner)
        && view.redefines_of.is_some()
        && is_filler_field(view)
        && storage_end(view) > storage_end(owner)
        && !is_trimmed_group(owner)
}

/// Whether `value` has a JSON type the decoder could have emitted for `field`.
fn holds_json_type(field: &copybook_core::Field, value: &Value) -> bool {
    use copybook_core::FieldKind;

    match value {
        Value::Null => true,
        Value::Array(_) => field.occurs.is_some(),
        _ if field.occurs.is_some() => false,
        Value::Object(_) => is_plain_group(field),
        Value::String(_) => !is_plain_group(field),
        Value::Number(_) => !matches!(field.kind, FieldKind::Group | FieldKind::Alphanum { .. }),
        Value::Bool(_) => false,
    }
}

/// A JSON object being encoded, with every contested key assigned to one field.
///
/// Fields of one object can share a name: duplicate siblings, children of a
/// flattened REDEFINES view, and children of a group the JSON omits. A key must
/// reach only the field it was written for, or a sibling's value would be
/// written into (or rejected for) storage it does not describe.
struct JsonScope<'a> {
    object: &'a serde_json::Map<String, Value>,
    /// Assigned keys, by field address, for names claimed by several fields and
    /// for FILLER items, whose key is not their schema name.
    /// `None` marks a field that has no value in this object.
    contested: HashMap<*const copybook_core::Field, Option<String>>,
}

impl<'a> JsonScope<'a> {
    fn resolve(
        fields: &[copybook_core::Field],
        object: &'a serde_json::Map<String, Value>,
    ) -> Self {
        // Children of an absent group borrow keys from this object, but which
        // groups are absent depends on the assignment, so repeat until every
        // absent group has had its children considered.
        let mut absent_groups = HashSet::new();
        loop {
            let mut claimants = Vec::with_capacity(fields.len());
            let filler_fields = collect_key_claimants(
                fields,
                KeyClaim::Own,
                object,
                &absent_groups,
                &mut claimants,
            );
            claimants.extend(filler_fields);
            let scope = Self {
                object,
                contested: assign_contested_keys(&claimants, object),
            };

            let considered = absent_groups.len();
            absent_groups.extend(
                claimants
                    .iter()
                    .filter(|claimant| {
                        claimant.children_unlisted
                            && scope
                                .key(claimant.field)
                                .and_then(|key| object.get(key))
                                .is_none_or(Value::is_null)
                    })
                    .map(|claimant| std::ptr::from_ref(claimant.field)),
            );
            if absent_groups.len() == considered {
                return scope;
            }
        }
    }

    /// The key holding `field`'s value, or `None` when it has no value here.
    fn key<'k>(&'k self, field: &'k copybook_core::Field) -> Option<&'k str> {
        self.contested
            .get(&std::ptr::from_ref(field))
            .map_or(Some(field.name.as_str()), Option::as_deref)
    }

    /// The value supplied for `field` under its own key.
    fn value(&self, field: &copybook_core::Field) -> Option<&'a Value> {
        self.object.get(self.key(field)?)
    }

    /// The object holding a group's children, or `None` when the group has no
    /// object of its own and its children are looked up in this one.
    fn nested(&self, field: &copybook_core::Field) -> Option<Self> {
        let object = self.value(field)?.as_object()?;
        Some(Self::resolve(&field.children, object))
    }

    /// The supplied elements of an OCCURS group, with their positions.
    fn elements(
        &self,
        field: &copybook_core::Field,
    ) -> impl Iterator<Item = (usize, &'a serde_json::Map<String, Value>)> + use<'a> {
        self.value(field)
            .and_then(Value::as_array)
            .into_iter()
            .flatten()
            .enumerate()
            .filter_map(|(index, element)| Some((index, element.as_object()?)))
    }

    /// Whether the JSON holds a non-null value for the field or, for a group
    /// without an object of its own, for any of its children.
    fn supplies(&self, field: &copybook_core::Field) -> bool {
        use copybook_core::FieldKind;

        if matches!(
            field.kind,
            FieldKind::Condition { .. } | FieldKind::Renames { .. }
        ) {
            return false;
        }
        // A record is never emitted by name, so only an object can stand for it.
        let has_own_value = self.value(field).is_some_and(|value| {
            value.is_object() || !(value.is_null() || is_plain_group(field) && field.level <= 1)
        });
        has_own_value
            || is_plain_group(field) && field.children.iter().any(|child| self.supplies(child))
    }

    /// The views of one REDEFINES cluster that compete to provide its bytes.
    ///
    /// `--emit-filler` output repeats the bytes of a named view under a FILLER
    /// key. Only a longer view has additional bytes of its own.
    fn supplied_views<'f>(
        &self,
        views: &[&'f copybook_core::Field],
    ) -> Vec<&'f copybook_core::Field> {
        let mut supplied: Vec<_> = views
            .iter()
            .copied()
            .filter(|view| self.supplies(view))
            .collect();
        if let Some(&named) = supplied.iter().find(|view| !is_filler_field(view)) {
            supplied.retain(|view| {
                !is_filler_field(view)
                    || is_filler_extension(named, view)
                    || self.value(view).is_none_or(Value::is_null)
            });
        }
        supplied
    }

    /// REDEFINES views that provide no bytes. An owner counts only when another
    /// view provides the shared bytes.
    fn unused_views(&self, fields: &[copybook_core::Field]) -> Vec<*const copybook_core::Field> {
        let mut unused = Vec::new();
        for views in redefines_clusters(fields) {
            let supplied = self.supplied_views(&views);
            unused.extend(
                views
                    .into_iter()
                    .filter(|view| !supplied.iter().any(|used| std::ptr::eq(*used, *view)))
                    .filter(|view| view.redefines_of.is_some() || !supplied.is_empty())
                    .map(std::ptr::from_ref),
            );
        }
        unused
    }

    /// The value supplied for `target`, searching the groups that contain it.
    fn find(
        &self,
        fields: &[copybook_core::Field],
        target: &copybook_core::Field,
    ) -> Option<&'a Value> {
        fields.iter().find_map(|field| {
            if std::ptr::eq(field, target) {
                return self.value(field);
            }
            if !is_plain_group(field) || !target.path.starts_with(&field.path) {
                return None;
            }
            match self.nested(field) {
                Some(nested) => nested.find(&field.children, target),
                None => self.find(&field.children, target),
            }
        })
    }
}

/// List the fields that may own a key of one JSON object, in the order the
/// decoder emits them.
///
/// Returns the fields flattened out of FILLER groups, which the decoder adds
/// after everything else in the object.
fn collect_key_claimants<'a>(
    fields: &'a [copybook_core::Field],
    claim: KeyClaim,
    object: &serde_json::Map<String, Value>,
    absent_groups: &HashSet<*const copybook_core::Field>,
    claimants: &mut Vec<KeyClaimant<'a>>,
) -> Vec<KeyClaimant<'a>> {
    let mut deferred_group_views = Vec::new();
    let mut filler_fields = Vec::new();

    for field in fields {
        if matches!(field.kind, copybook_core::FieldKind::Condition { .. }) {
            continue;
        }
        if !is_plain_group(field) {
            claimants.push(KeyClaimant::new(field, claim, object));
        } else if field.level <= 1 {
            // The decoder emits a record's children without a wrapper.
            claimants.push(KeyClaimant::new(field, KeyClaim::Borrowed, object));
            let children_claim = if field.redefines_of.is_some() {
                claim.max(KeyClaim::FlattenedView)
            } else {
                claim
            };
            filler_fields.extend(collect_key_claimants(
                &field.children,
                children_claim,
                object,
                absent_groups,
                claimants,
            ));
        } else if is_flattened_group_view(field, fields) {
            let view_claim = claim.max(KeyClaim::FlattenedView);
            let view_filler_fields = collect_key_claimants(
                &field.children,
                view_claim,
                object,
                absent_groups,
                claimants,
            );
            claimants.extend(view_filler_fields);
            deferred_group_views.push(KeyClaimant::new(field, view_claim, object));
        } else {
            let absent = absent_groups.contains(&std::ptr::from_ref(field));
            let group_claim = if field.redefines_of.is_some() {
                KeyClaim::Borrowed
            } else {
                claim
            };
            claimants.push(KeyClaimant {
                children_unlisted: !absent,
                ..KeyClaimant::new(field, group_claim, object)
            });
            if absent {
                // The decoder emits the children of an unnamed group here.
                let (children_claim, children) = if is_filler_field(field) {
                    (group_claim, &mut filler_fields)
                } else {
                    (KeyClaim::Borrowed, &mut *claimants)
                };
                let nested_filler_fields = collect_key_claimants(
                    &field.children,
                    children_claim,
                    object,
                    absent_groups,
                    children,
                );
                children.extend(nested_filler_fields);
            }
        }
    }

    claimants.append(&mut deferred_group_views);
    filler_fields
}

/// Assign `NAME`, `NAME__dup2`, ... to the claimants of each shared name.
///
/// The parser already suffixes duplicate siblings, so names are compared by base.
fn assign_contested_keys(
    claimants: &[KeyClaimant<'_>],
    object: &serde_json::Map<String, Value>,
) -> HashMap<*const copybook_core::Field, Option<String>> {
    let mut name_counts: HashMap<&str, usize> = HashMap::with_capacity(claimants.len());
    for claimant in claimants {
        let (base_name, _) = duplicate_name_base(&claimant.name);
        *name_counts.entry(base_name).or_default() += 1;
    }

    let mut assigned: HashMap<_, _> = claimants
        .iter()
        .filter(|claimant| claimant.name != claimant.field.name)
        .map(|claimant| {
            let key = claimant.name.clone().into_owned();
            (std::ptr::from_ref(claimant.field), Some(key))
        })
        .collect();
    for (name, _) in name_counts.into_iter().filter(|(_, count)| *count > 1) {
        let rivals: Vec<_> = claimants
            .iter()
            .filter(|claimant| duplicate_name_base(&claimant.name).0 == name)
            .collect();
        assign_keys_for_name(name, &rivals, object, &mut assigned);
    }
    assigned
}

/// Assign the keys of one shared name.
///
/// When the object holds fewer keys than there are claimants, fields the
/// decoder always emits come first, then flattened views, then borrowers. The
/// chosen fields take the keys the decoder would give them; the others have no
/// value in this object.
fn assign_keys_for_name(
    base_name: &str,
    rivals: &[&KeyClaimant<'_>],
    object: &serde_json::Map<String, Value>,
    assigned: &mut HashMap<*const copybook_core::Field, Option<String>>,
) {
    let duplicate_key = |number: usize| format!("{base_name}__dup{number}");
    let (records, rivals): (Vec<&KeyClaimant<'_>>, Vec<_>) = rivals
        .iter()
        .copied()
        .partition(|rival| is_plain_group(rival.field) && rival.field.level <= 1);

    // A record is wrapped in an object of its own name only when no group
    // inside it could be that object.
    let record_key = (object.get(base_name).is_some_and(Value::is_object)
        && !rivals.iter().any(|rival| is_plain_group(rival.field)))
    .then(|| base_name.to_owned());
    for record in records {
        assigned.insert(std::ptr::from_ref(record.field), record_key.clone());
    }

    // The highest suffix present tells how many fields were given a key, even
    // when the input leaves some of the lower ones out.
    let mut key_count = 0;
    let mut spare_objects = 0usize;
    for number in 1..=rivals.len() {
        let value = if number == 1 {
            object.get(base_name)
        } else {
            object.get(&duplicate_key(number))
        };
        if let Some(value) = value {
            key_count = number;
            spare_objects += usize::from(value.is_object());
        }
    }

    let mut chosen: Vec<bool> = rivals
        .iter()
        .map(|rival| rival.claim == KeyClaim::Own)
        .collect();
    let owned = chosen.iter().filter(|own| **own).count();
    let owned_groups = rivals
        .iter()
        .filter(|rival| rival.claim == KeyClaim::Own && is_plain_group(rival.field))
        .count();
    let mut spare_keys = key_count.saturating_sub(owned);
    spare_objects = spare_objects.saturating_sub(owned_groups);

    for claim in [KeyClaim::FlattenedView, KeyClaim::Borrowed] {
        // An object under a view's name is the view itself, so views choose
        // before a child that happens to share their name.
        for wrappers in [true, false] {
            for (rival, chosen) in rivals.iter().zip(&mut chosen) {
                if rival.claim != claim
                    || rival.is_optional_wrapper() != wrappers
                    || spare_keys == 0
                    || (wrappers && spare_objects == 0)
                {
                    continue;
                }
                *chosen = true;
                spare_keys -= 1;
                spare_objects = spare_objects.saturating_sub(usize::from(wrappers));
            }
        }
    }

    // The decoder lets unsuffixed FILLER siblings overwrite one another, so a
    // single key stands for all of them; use it wherever its value can fit.
    let fillers_share_key = key_count < owned;

    // Number collisions as `insert_decoded_field_with_key` does.
    let mut taken = HashSet::new();
    for (rival, chosen) in rivals.iter().zip(chosen) {
        if fillers_share_key && rival.claim == KeyClaim::Own && is_filler_field(rival.field) {
            let shared_key = object
                .get(rival.name.as_ref())
                .is_none_or(|value| holds_json_type(rival.field, value))
                .then(|| rival.name.clone().into_owned());
            assigned.insert(std::ptr::from_ref(rival.field), shared_key);
            continue;
        }
        let key = chosen.then(|| {
            let mut key = rival.name.clone().into_owned();
            let mut number = 2;
            while taken.contains(&key) {
                key = duplicate_key(number);
                number += 1;
            }
            taken.insert(key.clone());
            key
        });
        assigned.insert(std::ptr::from_ref(rival.field), key);
    }
}

/// Encode a single field (scalar or group) into the output byte buffer.
///
/// Orchestrates the encoding of various COBOL data types by delegating to
/// specialized encoding functions.
#[inline]
#[allow(clippy::too_many_lines)]
fn encode_single_field(
    field: &copybook_core::Field,
    field_names: &FieldNames<'_>,
    scope: &JsonScope<'_>,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    buffer: &mut [u8],
    current_offset: usize,
    options: &EncodeOptions,
) -> Result<()> {
    use copybook_core::FieldKind;

    let json_obj = scope.object;

    if let Some(occurs) = &field.occurs {
        return encode_occurs_field(
            field,
            occurs,
            field_names,
            scope,
            encoding_metadata,
            buffer,
            current_offset,
            options,
        );
    }

    match &field.kind {
        FieldKind::Group => encode_group_field(
            field,
            field_names,
            scope,
            encoding_metadata,
            buffer,
            current_offset,
            options,
        ),
        FieldKind::Alphanum { .. } => encode_alphanum_field(
            field,
            field_names.json,
            json_obj,
            buffer,
            current_offset,
            options,
        ),
        FieldKind::ZonedDecimal {
            digits,
            scale,
            signed,
            sign_separate,
        } => {
            if let Some(sign_sep) = sign_separate {
                if let Some(text) = encodable_text(
                    json_obj,
                    field,
                    field_names.json,
                    "a zoned decimal string",
                    options.coerce_numbers,
                )? {
                    crate::numeric::encode_zoned_decimal_sign_separate(
                        &text,
                        *digits,
                        *scale,
                        sign_sep,
                        options.codepage,
                        field_storage(field, buffer, current_offset)?,
                    )?;
                }
                Ok(())
            } else {
                encode_zoned_decimal_field(
                    field,
                    field_names.path,
                    field_names.json,
                    json_obj,
                    encoding_metadata,
                    buffer,
                    current_offset,
                    options,
                    DecimalSpec {
                        digits: *digits,
                        scale: *scale,
                        signed: *signed,
                    },
                )
            }
        }
        FieldKind::PackedDecimal {
            digits,
            scale,
            signed,
        } => encode_packed_decimal_field(
            field,
            field_names.json,
            json_obj,
            buffer,
            current_offset,
            options,
            DecimalSpec {
                digits: *digits,
                scale: *scale,
                signed: *signed,
            },
        ),
        FieldKind::BinaryDecimal {
            bits,
            digits,
            scale,
            signed,
        } => {
            if let Some(text) = encodable_text(
                json_obj,
                field,
                field_names.json,
                "a binary decimal string",
                options.coerce_numbers,
            )? {
                let encoded =
                    crate::numeric::encode_binary_decimal(&text, *bits, *digits, *scale, *signed)?;
                write_encoded_field(field, &encoded, buffer, current_offset)?;
            }
            Ok(())
        }
        FieldKind::BinaryInt { bits, signed } => encode_binary_int_field(
            field,
            field_names.json,
            json_obj,
            buffer,
            current_offset,
            options,
            BinarySpec {
                bits: *bits,
                signed: *signed,
            },
        ),
        FieldKind::Condition { .. } => Ok(()),
        FieldKind::Renames { .. } => {
            // RENAMES fields are aliases with no storage of their own.
            // The actual bytes are written by the storage fields (members).
            // Skip encoding for RENAMES - the aliased fields handle it.
            Ok(())
        }
        FieldKind::EditedNumeric {
            pic_string, scale, ..
        } => {
            // Phase E3.1: Encode edited PIC fields
            if let Some(text) = encodable_text(
                json_obj,
                field,
                field_names.json,
                "an edited numeric string",
                options.coerce_numbers,
            )? {
                // Tokenize the PIC pattern
                let pattern = crate::edited_pic::tokenize_edited_pic(pic_string)?;

                // Encode the edited numeric value
                let encoded = crate::edited_pic::encode_edited_numeric(
                    &text,
                    &pattern,
                    *scale,
                    field.blank_when_zero && options.bwz_encode,
                )?;

                // Convert to EBCDIC and write to buffer
                let bytes = crate::charset::utf8_to_ebcdic_with_policy(
                    &encoded,
                    options.codepage,
                    options.on_encode_unmappable,
                )?;
                let storage = field_storage(field, buffer, current_offset)?;
                let copy_len = bytes.len().min(storage.len());
                storage[..copy_len].copy_from_slice(&bytes[..copy_len]);
                // Pad with codepage-aware space (0x40 for EBCDIC, 0x20 for ASCII)
                storage[copy_len..].fill(crate::charset::space_byte(options.codepage));
            }
            Ok(())
        }
        FieldKind::FloatSingle => {
            if let Some(val) = json_obj.get(field_names.json) {
                let f = match val {
                    Value::Number(n) => {
                        let f64_val = n.as_f64().unwrap_or(0.0);
                        // Check for f64->f32 overflow
                        if f64_val.is_finite()
                            && (f64_val > f64::from(f32::MAX) || f64_val < f64::from(f32::MIN))
                        {
                            return Err(Error::new(
                                ErrorCode::CBKE531_FLOAT_ENCODE_OVERFLOW,
                                format!("Value overflow for COMP-1 field '{}'", field.name),
                            ));
                        }
                        // Overflow already checked above, truncation is intentional
                        #[allow(clippy::cast_possible_truncation)]
                        {
                            f64_val as f32
                        }
                    }
                    Value::String(s) => {
                        let parsed = s.parse::<f32>().map_err(|e| {
                            Error::new(
                                ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                                format!(
                                    "Cannot parse '{}' as f32 for field '{}': {}",
                                    s, field.name, e
                                ),
                            )
                        })?;
                        // Rust parses out-of-range decimals such as `1e39` to
                        // infinity; only text that names infinity may encode it.
                        if parsed.is_infinite() && s.contains(|c: char| c.is_ascii_digit()) {
                            return Err(Error::new(
                                ErrorCode::CBKE531_FLOAT_ENCODE_OVERFLOW,
                                format!("Value overflow for COMP-1 field '{}'", field.name),
                            ));
                        }
                        parsed
                    }
                    Value::Null => f32::NAN,
                    _ => {
                        return Err(Error::new(
                            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                            format!("Expected number for COMP-1 field '{}'", field.name),
                        ));
                    }
                };
                crate::numeric::encode_float_single_with_format(
                    f,
                    field_storage(field, buffer, current_offset)?,
                    options.float_format,
                )?;
            }
            Ok(())
        }
        FieldKind::FloatDouble => {
            if let Some(val) = json_obj.get(field_names.json) {
                let f = match val {
                    Value::Number(n) => n.as_f64().unwrap_or(0.0),
                    Value::String(s) => {
                        let parsed = s.parse::<f64>().map_err(|e| {
                            Error::new(
                                ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                                format!(
                                    "Cannot parse '{}' as f64 for field '{}': {}",
                                    s, field.name, e
                                ),
                            )
                        })?;
                        // Rust parses out-of-range decimals such as `1e400` to
                        // infinity; only text that names infinity may encode it.
                        if parsed.is_infinite() && s.contains(|c: char| c.is_ascii_digit()) {
                            return Err(Error::new(
                                ErrorCode::CBKE531_FLOAT_ENCODE_OVERFLOW,
                                format!("Value overflow for COMP-2 field '{}'", field.name),
                            ));
                        }
                        parsed
                    }
                    Value::Null => f64::NAN,
                    _ => {
                        return Err(Error::new(
                            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                            format!("Expected number for COMP-2 field '{}'", field.name),
                        ));
                    }
                };
                crate::numeric::encode_float_double_with_format(
                    f,
                    field_storage(field, buffer, current_offset)?,
                    options.float_format,
                )?;
            }
            Ok(())
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn encode_occurs_field(
    field: &copybook_core::Field,
    occurs: &copybook_core::Occurs,
    field_names: &FieldNames<'_>,
    scope: &JsonScope<'_>,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    buffer: &mut [u8],
    current_offset: usize,
    options: &EncodeOptions,
) -> Result<()> {
    let element_len = field.len as usize;

    let array = match scope.object.get(field_names.json) {
        None | Some(Value::Null) => return Ok(()),
        Some(Value::Array(array)) => array,
        Some(value) => return Err(json_type_mismatch(field, "an array", value, "")),
    };

    validate_occurs_array_len(array.len(), occurs, field)?;

    for (index, element) in array.iter().enumerate() {
        let element_offset = current_offset + index * element_len;
        encode_occurs_element(
            field,
            field_names,
            element,
            encoding_metadata,
            buffer,
            element_offset,
            options,
        )?;
    }

    Ok(())
}

fn validate_occurs_array_len(
    actual_len: usize,
    occurs: &copybook_core::Occurs,
    field: &copybook_core::Field,
) -> Result<()> {
    match occurs {
        copybook_core::Occurs::Fixed { count } if actual_len != *count as usize => Err(Error::new(
            ErrorCode::CBKE521_ARRAY_LEN_OOB,
            format!(
                "Array length {} doesn't match fixed OCCURS count {} for field '{}'",
                actual_len, count, field.path
            ),
        )
        .with_field(field.path.clone())),
        copybook_core::Occurs::ODO { max, .. } if actual_len > *max as usize => Err(Error::new(
            ErrorCode::CBKE521_ARRAY_LEN_OOB,
            format!(
                "Array length {} exceeds ODO max {} for field '{}'",
                actual_len, max, field.path
            ),
        )
        .with_field(field.path.clone())),
        copybook_core::Occurs::Fixed { .. } | copybook_core::Occurs::ODO { .. } => Ok(()),
    }
}

fn encode_occurs_element(
    field: &copybook_core::Field,
    field_names: &FieldNames<'_>,
    element: &Value,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    buffer: &mut [u8],
    element_offset: usize,
    options: &EncodeOptions,
) -> Result<()> {
    use copybook_core::FieldKind;

    let mut element_field = field.clone();
    element_field.occurs = None;

    if let FieldKind::Group = &field.kind {
        let element_obj = element.as_object().ok_or_else(|| {
            Error::new(
                ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                format!("Expected object element for OCCURS group '{}'", field.path),
            )
            .with_field(field.path.clone())
        })?;
        encode_fields_recursive(
            &element_field.children,
            &JsonScope::resolve(&element_field.children, element_obj),
            field_names.path,
            encoding_metadata,
            buffer,
            element_offset - field.offset as usize,
            options,
        )?;
    } else {
        let mut element_obj = serde_json::Map::new();
        element_obj.insert(field_names.json.to_owned(), element.clone());
        encode_single_field(
            &element_field,
            field_names,
            &JsonScope {
                object: &element_obj,
                contested: HashMap::new(),
            },
            encoding_metadata,
            buffer,
            element_offset,
            options,
        )?;
    }

    Ok(())
}

/// Recursively encode a group field and its children.
#[inline]
fn encode_group_field(
    field: &copybook_core::Field,
    field_names: &FieldNames<'_>,
    scope: &JsonScope<'_>,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    buffer: &mut [u8],
    current_offset: usize,
    options: &EncodeOptions,
) -> Result<()> {
    let own_scope;
    let children_scope = match scope.object.get(field_names.json) {
        Some(Value::Object(sub_obj)) => {
            own_scope = JsonScope::resolve(&field.children, sub_obj);
            &own_scope
        }
        // Level-01 groups are never emitted by name, so a field sharing the
        // record's name is not a value for the group itself.
        Some(value) if field.level > 1 && !value.is_null() => {
            return Err(json_type_mismatch(field, "an object", value, ""));
        }
        // Children of an absent group may appear in the enclosing object.
        _ => scope,
    };
    encode_fields_recursive(
        &field.children,
        children_scope,
        field_names.path,
        encoding_metadata,
        buffer,
        current_offset - field.offset as usize,
        options,
    )
}

/// Encode an alphanumeric (PIC X) field.
#[inline]
fn encode_alphanum_field(
    field: &copybook_core::Field,
    json_field_name: &str,
    json_obj: &serde_json::Map<String, Value>,
    buffer: &mut [u8],
    current_offset: usize,
    options: &EncodeOptions,
) -> Result<()> {
    let field_len = field.len as usize;

    // Text keeps every character, but a fraction or an integer beyond 64 bits
    // is already rounded to a float here, so its original digits are lost.
    if options.coerce_numbers
        && let Some(value @ Value::Number(number)) = json_obj.get(json_field_name)
        && number.is_f64()
    {
        return Err(json_type_mismatch(
            field,
            "a string",
            value,
            " that is not a 64-bit integer (quote the value to keep its exact text)",
        ));
    }

    if let Some(text) = encodable_text(
        json_obj,
        field,
        json_field_name,
        "a string",
        options.coerce_numbers,
    )? {
        // Validate encoded byte length doesn't exceed field capacity.
        let bytes = crate::charset::utf8_to_ebcdic_with_policy(
            &text,
            options.codepage,
            options.on_encode_unmappable,
        )?;
        if bytes.len() > field_len {
            return Err(Error::new(
                ErrorCode::CBKE515_STRING_LENGTH_VIOLATION,
                format!(
                    "Encoded byte length {} exceeds field capacity {} for alphanumeric field {}",
                    bytes.len(),
                    field_len,
                    field.path
                ),
            )
            .with_field(field.path.clone()));
        }

        let (value, padding) =
            field_storage(field, buffer, current_offset)?.split_at_mut(bytes.len());
        value.copy_from_slice(&bytes);
        // Pad with codepage-aware space (0x40 for EBCDIC, 0x20 for ASCII)
        padding.fill(crate::charset::space_byte(options.codepage));
    }

    Ok(())
}

#[derive(Copy, Clone)]
struct DecimalSpec {
    digits: u16,
    scale: i16,
    signed: bool,
}

fn resolve_preserved_zoned_format(
    metadata: &serde_json::Map<String, Value>,
    field_path: &str,
    field_name: &str,
) -> Option<ZonedEncodingFormat> {
    let candidates = [field_name, field_path];
    for key in candidates {
        if let Some(format) = metadata
            .get(key)
            .and_then(parse_zoned_encoding_metadata_value)
        {
            return Some(format);
        }
    }
    None
}

fn parse_zoned_encoding_metadata_value(value: &Value) -> Option<ZonedEncodingFormat> {
    match value {
        Value::String(s) => parse_zoned_encoding_format_str(s),
        Value::Object(map) => map
            .get("zoned_encoding")
            .and_then(Value::as_str)
            .and_then(parse_zoned_encoding_format_str),
        _ => None,
    }
}

fn parse_zoned_encoding_format_str(value: &str) -> Option<ZonedEncodingFormat> {
    match value.trim().to_ascii_lowercase().as_str() {
        "ascii" => Some(ZonedEncodingFormat::Ascii),
        "ebcdic" => Some(ZonedEncodingFormat::Ebcdic),
        "auto" => Some(ZonedEncodingFormat::Auto),
        _ => None,
    }
}

/// Extract a string representation from a JSON value for encoding text and numeric fields.
///
/// When `coerce_numbers` is true, `Value::Number` inputs are converted to their
/// string representation (e.g., `42` → `"42"`, `123.45` → `"123.45"`).
/// When false, only `Value::String` inputs are accepted.
fn coerce_to_str(value: &Value, coerce: bool) -> Option<String> {
    match value {
        Value::String(s) => Some(s.clone()),
        Value::Number(n) if coerce => Some(n.to_string()),
        _ => None,
    }
}

/// Name the JSON type of `value` the way a user would recognize it in their input.
fn json_type_name(value: &Value) -> &'static str {
    match value {
        Value::Null => "null",
        Value::Bool(_) => "boolean",
        Value::Number(_) => "number",
        Value::String(_) => "string",
        Value::Array(_) => "array",
        Value::Object(_) => "object",
    }
}

/// Build the `CBKE501` error for a value whose JSON type `field` cannot hold.
fn json_type_mismatch(
    field: &copybook_core::Field,
    expected: &str,
    value: &Value,
    hint: &str,
) -> Error {
    Error::new(
        ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
        format!(
            "Field '{}' expects {expected}, found {}{hint}",
            field.name,
            json_type_name(value),
        ),
    )
}

/// Borrow the bytes `field` occupies in the record being encoded.
///
/// # Errors
/// Returns `CBKE521_ARRAY_LEN_OOB` when the record ends before the field does,
/// which happens when a short OCCURS DEPENDING ON array shrinks a record whose
/// layout places storage after it.
fn field_storage<'a>(
    field: &copybook_core::Field,
    buffer: &'a mut [u8],
    offset: usize,
) -> Result<&'a mut [u8]> {
    let record_len = buffer.len();
    let end = offset.saturating_add(field.len as usize);
    buffer.get_mut(offset..end).ok_or_else(|| {
        Error::new(
            ErrorCode::CBKE521_ARRAY_LEN_OOB,
            format!(
                "Field '{}' needs bytes {offset}..{end}, but the encoded record has only {record_len}",
                field.path
            ),
        )
        .with_field(field.path.clone())
    })
}

/// Store a fixed-size numeric encoding, refusing one the layout did not size.
fn write_encoded_field(
    field: &copybook_core::Field,
    encoded: &[u8],
    buffer: &mut [u8],
    offset: usize,
) -> Result<()> {
    let storage = field_storage(field, buffer, offset)?;
    if encoded.len() != storage.len() {
        return Err(Error::new(
            ErrorCode::CBKE515_STRING_LENGTH_VIOLATION,
            format!(
                "Field '{}' encoded to {} bytes, but the layout reserves {}",
                field.path,
                encoded.len(),
                storage.len()
            ),
        )
        .with_field(field.path.clone()));
    }
    storage.copy_from_slice(encoded);
    Ok(())
}

/// Look up a field's text value, rejecting a present-but-unusable JSON type.
///
/// Returns `Ok(None)` when the field is absent or `null`, which leaves the field at
/// its default bytes. When the field *is* present but carries a type this encoder
/// cannot use, this returns [`ErrorCode::CBKE501_JSON_TYPE_MISMATCH`] rather than
/// silently writing NUL bytes over the value the caller supplied.
fn encodable_text(
    json_obj: &serde_json::Map<String, Value>,
    field: &copybook_core::Field,
    json_field_name: &str,
    expected: &str,
    coerce_numbers: bool,
) -> Result<Option<String>> {
    let Some(value) = json_obj.get(json_field_name) else {
        return Ok(None);
    };
    if value.is_null() {
        return Ok(None);
    }
    if let Some(text) = coerce_to_str(value, coerce_numbers) {
        return Ok(Some(text));
    }

    let hint = if value.is_number() {
        " (pass --coerce-numbers to accept JSON numbers here)"
    } else {
        ""
    };
    Err(json_type_mismatch(field, expected, value, hint))
}

#[inline]
#[allow(clippy::too_many_arguments)]
fn encode_zoned_decimal_field(
    field: &copybook_core::Field,
    field_path: &str,
    json_field_name: &str,
    json_obj: &serde_json::Map<String, Value>,
    encoding_metadata: Option<&serde_json::Map<String, Value>>,
    buffer: &mut [u8],
    current_offset: usize,
    options: &EncodeOptions,
    spec: DecimalSpec,
) -> Result<()> {
    if let Some(text) = encodable_text(
        json_obj,
        field,
        json_field_name,
        "a zoned decimal string",
        options.coerce_numbers,
    )? {
        // Check BWZ policy: when field has BLANK WHEN ZERO and bwz_encode is enabled,
        // zero values are encoded as spaces instead of numeric zeros.
        if field.blank_when_zero
            && crate::numeric::should_encode_as_blank_when_zero(&text, options.bwz_encode)
        {
            let encoded =
                vec![crate::charset::space_byte(options.codepage); usize::from(spec.digits)];
            return write_encoded_field(field, &encoded, buffer, current_offset);
        }

        let preserved_format = encoding_metadata
            .and_then(|meta| resolve_preserved_zoned_format(meta, field_path, json_field_name));
        let resolved_format = options
            .zoned_encoding_override
            .or(preserved_format)
            .unwrap_or(options.preferred_zoned_encoding);
        // Resolve Auto format and determine zero policy in single match (no unreachable arms)
        let (effective_format, zero_policy) = match resolved_format {
            ZonedEncodingFormat::Ascii => (ZonedEncodingFormat::Ascii, ZeroSignPolicy::Positive),
            ZonedEncodingFormat::Ebcdic => (ZonedEncodingFormat::Ebcdic, ZeroSignPolicy::Preferred),
            ZonedEncodingFormat::Auto => {
                if options.codepage.is_ascii() {
                    (ZonedEncodingFormat::Ascii, ZeroSignPolicy::Positive)
                } else {
                    (ZonedEncodingFormat::Ebcdic, ZeroSignPolicy::Preferred)
                }
            }
        };

        let encoded = crate::numeric::encode_zoned_decimal_with_format_and_policy(
            &text,
            spec.digits,
            spec.scale,
            spec.signed,
            options.codepage,
            Some(effective_format),
            zero_policy,
        )?;

        write_encoded_field(field, &encoded, buffer, current_offset)?;
    }

    Ok(())
}

#[inline]
fn encode_packed_decimal_field(
    field: &copybook_core::Field,
    json_field_name: &str,
    json_obj: &serde_json::Map<String, Value>,
    buffer: &mut [u8],
    current_offset: usize,
    options: &EncodeOptions,
    spec: DecimalSpec,
) -> Result<()> {
    if let Some(text) = encodable_text(
        json_obj,
        field,
        json_field_name,
        "a packed decimal string",
        options.coerce_numbers,
    )? {
        let encoded =
            crate::numeric::encode_packed_decimal(&text, spec.digits, spec.scale, spec.signed)?;
        write_encoded_field(field, &encoded, buffer, current_offset)?;
    }

    Ok(())
}

#[derive(Copy, Clone)]
struct BinarySpec {
    bits: u16,
    signed: bool,
}

#[inline]
fn encode_binary_int_field(
    field: &copybook_core::Field,
    json_field_name: &str,
    json_obj: &serde_json::Map<String, Value>,
    buffer: &mut [u8],
    current_offset: usize,
    options: &EncodeOptions,
    spec: BinarySpec,
) -> Result<()> {
    let value = match json_obj.get(json_field_name) {
        None => None,
        Some(v) if v.is_null() => None,
        Some(v) => Some(v),
    };

    if let Some(value) = value {
        // Direct numeric path (always available for Value::Number in i64 range).
        let num = if let Some(n) = value.as_i64() {
            n
        } else {
            let text = coerce_to_str(value, options.coerce_numbers).ok_or_else(|| {
                Error::new(
                    ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                    format!(
                        "Field '{}' expects an integer, found {}",
                        field.name,
                        json_type_name(value),
                    ),
                )
            })?;
            text.parse::<i64>().map_err(|e| {
                Error::new(
                    ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
                    format!(
                        "Field '{}' expects an integer, found '{text}': {e}",
                        field.name,
                    ),
                )
            })?
        };
        let encoded = crate::numeric::encode_binary_int(num, spec.bits, spec.signed)?;
        write_encoded_field(field, &encoded, buffer, current_offset)?;
    }

    Ok(())
}

/// Decode a file to JSONL format
///
/// Reads records from `input` using the configured [`RecordFormat`]
///
/// When `options.threads` is greater than one, records are decoded through a
/// bounded worker pool and emitted in input order. A zero thread setting uses
/// one worker for a safe single-threaded fallback; requests above the safe
/// worker limit are capped.
///
/// # Examples
///
/// ```
/// use copybook_core::parse_copybook;
/// use copybook_codec::{decode_file_to_jsonl, DecodeOptions};
/// use copybook_codec::options::{Codepage, RecordFormat};
///
/// let schema = parse_copybook("01 FLD PIC X(5).").unwrap();
/// let input: &[u8] = b"HELLOWORLD";  // Two 5-byte records
/// let mut output = Vec::new();
/// let options = DecodeOptions::new()
///     .with_codepage(Codepage::ASCII)
///     .with_format(RecordFormat::Fixed);
/// let summary = decode_file_to_jsonl(&schema, input, &mut output, &options).unwrap();
/// assert_eq!(summary.records_processed, 2);
/// ```
///
/// # Errors
/// Returns an error if the input cannot be read, decoded, or written.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn decode_file_to_jsonl(
    schema: &Schema,
    input: impl Read,
    output: impl Write,
    options: &DecodeOptions,
) -> Result<RunSummary> {
    decode_file_to_jsonl_with_policy(
        schema,
        input,
        output,
        options,
        ExecutionPolicy::direct(options.strict_mode),
    )
}

/// Decode under a reviewed [`ExecutionPolicy`].
///
/// This is the additive profile-aware entrypoint: `decode_file_to_jsonl`
/// keeps legacy behavior while reviewed runs carry independent reserved-byte
/// policy and the record bound without changing [`DecodeOptions`].
///
/// # Errors
/// Returns an error if the input cannot be read, decoded, or written.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn decode_file_to_jsonl_with_policy(
    schema: &Schema,
    input: impl Read,
    mut output: impl Write,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
) -> Result<RunSummary> {
    let start_time = std::time::Instant::now();
    let mut summary = RunSummary::with_threads(effective_worker_count(options.threads));
    summary.set_schema_fingerprint(schema.fingerprint.clone());

    reset_warning_counter();

    match options.format {
        RecordFormat::Fixed => {
            process_fixed_records(schema, input, &mut output, options, policy, &mut summary)
        }
        RecordFormat::RDW => {
            process_rdw_records(schema, input, &mut output, options, policy, &mut summary)
        }
        RecordFormat::Vb => {
            process_vb_records(schema, input, &mut output, options, policy, &mut summary)
        }
        RecordFormat::Text => {
            process_text_records(schema, input, &mut output, options, policy, &mut summary)
        }
    }
    .map_err(|error| with_fatal_record_index(error, options, &summary))?;

    let elapsed_ms = start_time.elapsed().as_millis();
    summary.processing_time_ms = u64::try_from(elapsed_ms).unwrap_or(u64::MAX);
    summary.calculate_throughput();
    summary.warnings = warning_count();
    telemetry::record_completion(
        summary.processing_time_seconds(),
        summary.throughput_mbps,
        options,
    );
    info!(
        target: "copybook::decode",
        records_processed = summary.records_processed,
        records_with_errors = summary.records_with_errors,
        warnings = summary.warnings,
        bytes_processed = summary.bytes_processed,
        elapsed_ms = summary.processing_time_ms,
        throughput_mibps = summary.throughput_mbps,
        schema_fingerprint = %summary.schema_fingerprint,
        codepage = %options.codepage,
        format = ?options.format,
        strict_mode = options.strict_mode,
        raw_mode = ?options.emit_raw,
    );

    Ok(summary)
}

/// Name the record that ended a decode run, unless the error already does.
///
/// Output and internal failures belong to no record and are left alone.
fn with_fatal_record_index(error: Error, options: &DecodeOptions, summary: &RunSummary) -> Error {
    let located = error
        .context
        .as_ref()
        .is_some_and(|context| context.record_index.is_some());
    if located
        || error.code() == ErrorCode::CBKC201_JSON_WRITE_ERROR
        || error.family_prefix() == "CBKI"
    {
        return error;
    }
    match summary.failures.last() {
        // Strict runs stop at the failure they noted last.
        Some(failure) if options.strict_mode => error.with_record(failure.record_index),
        // Otherwise framing broke after the records counted so far. With none
        // counted, the layout itself may have been refused before any read.
        _ if summary.total_records() > 0 => error.with_record(summary.total_records() + 1),
        _ => error,
    }
}

/// Called immediately after counting a failed record. Zero tolerates no
/// errors, so it stops at the same point as a limit of one.
fn stop_after_failure(summary: &RunSummary, strict: bool, limit: Option<u64>) -> bool {
    strict || limit.is_some_and(|limit| summary.records_with_errors >= limit)
}

fn note_decode_failure(
    summary: &mut RunSummary,
    options: &DecodeOptions,
    record_index: u64,
    error: Error,
) -> Result<()> {
    summary.note_failure(record_index, &error);
    telemetry::record_error(error.family_prefix());
    if stop_after_failure(summary, options.strict_mode, options.max_errors) {
        return Err(error.with_record(record_index));
    }
    Ok(())
}

fn process_fixed_records<R: Read, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<()> {
    if options.threads > 1 {
        return process_fixed_records_parallel(schema, reader, output, options, policy, summary);
    }

    let mut reader = crate::file::fixed::reader(reader, schema)?;
    policy.check_fixed_lrecl(reader.lrecl())?;
    let mut scratch = crate::memory::ScratchBuffers::new();
    let mut record_index = 0u64;
    let mut record_offset = 0u64;

    let mut record_data = Vec::new();
    while reader.read_record_into(&mut record_data)? {
        record_index += 1;
        let current_offset = record_offset;
        record_offset = record_offset.saturating_add(record_data.len() as u64);
        crate::file::fixed::validate_record_length(
            schema,
            reader.lrecl(),
            reader.record_count(),
            &record_data,
        )?;
        summary.bytes_processed += record_data.len() as u64;
        telemetry::record_read(record_data.len(), options);

        match decode_record_with_scratch_and_raw(
            schema,
            &record_data,
            options,
            None, // Record capture reads the payload directly. Fixed has no RDW header.
            record_index,
            Some(current_offset),
            &mut scratch,
        ) {
            Ok(json_value) => {
                write_json_record(output, &json_value)?;
                summary.records_processed += 1;
            }
            Err(error) => {
                note_decode_failure(summary, options, record_index, error)?;
            }
        }
    }

    Ok(())
}

/// Decode line-delimited text records: each line holds one `lrecl` payload.
///
/// Line splitting is inherently sequential (record boundaries are discovered
/// while scanning), so this path stays single-threaded regardless of
/// `options.threads`. The per-record decode body mirrors
/// [`process_fixed_records`]; only framing differs.
fn process_text_records<R: Read, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<()> {
    let width = crate::file::fixed::lrecl(schema)?;
    policy.check_fixed_lrecl(width)?;
    let lrecl = width as usize;
    let bound = policy.maximum_record_length();
    let mut reader = std::io::BufReader::new(reader);
    let mut scratch = crate::memory::ScratchBuffers::new();
    let mut line_scratch = Vec::new();
    let mut record_index = 0u64;

    loop {
        let seen = record_index;
        let record = crate::file::text::read_text_record(
            &mut reader,
            &mut line_scratch,
            lrecl,
            bound,
            seen,
        )?;
        let Some(record_data) = record else {
            break;
        };
        record_index += 1;
        summary.bytes_processed += record_data.len() as u64;
        telemetry::record_read(record_data.len(), options);

        let raw_data_for_decode = match options.emit_raw {
            crate::options::RawMode::Record => Some(record_data.clone()),
            _ => None,
        };

        match decode_record_with_scratch_and_raw(
            schema,
            &record_data,
            options,
            raw_data_for_decode.as_deref(),
            record_index,
            None,
            &mut scratch,
        ) {
            Ok(json_value) => {
                write_json_record(output, &json_value)?;
                summary.records_processed += 1;
            }
            Err(error) => {
                note_decode_failure(summary, options, record_index, error)?;
            }
        }
    }

    Ok(())
}

struct DecodeWork {
    payload: Vec<u8>,
    raw_data: Option<Vec<u8>>,
    record_index: u64,
    record_offset: u64,
}

struct DecodeOutcome {
    result: Result<Value>,
    warnings: u64,
    /// Carried back from the work item so a failure can name its record.
    record_index: u64,
}

fn effective_worker_count(requested: usize) -> usize {
    requested.clamp(1, MAX_WORKERS)
}

fn decode_worker_pool(
    schema: &Schema,
    options: &DecodeOptions,
) -> crate::memory::WorkerPool<DecodeWork, DecodeOutcome> {
    let workers = effective_worker_count(options.threads);
    let channel_capacity = workers.saturating_mul(4).max(1);
    let max_window_size = workers.saturating_mul(2).max(1);
    let schema = Arc::new(schema.clone());
    let options = Arc::new(options.clone());

    crate::memory::WorkerPool::new(
        workers,
        channel_capacity,
        max_window_size,
        move |work: DecodeWork, scratch: &mut crate::memory::ScratchBuffers| {
            let warning_count_before = warning_count();
            // Count short RDW/VB payloads in input order alongside field
            // errors. The reader may already be several records ahead.
            let result = crate::file::rdw::validate_payload_length(
                &schema,
                work.record_index,
                work.payload.len(),
            )
            .and_then(|()| {
                decode_record_with_scratch_and_raw(
                    &schema,
                    &work.payload,
                    &options,
                    work.raw_data.as_deref(),
                    work.record_index,
                    Some(work.record_offset),
                    scratch,
                )
            });
            let warnings = warning_count().saturating_sub(warning_count_before);
            DecodeOutcome {
                result,
                warnings,
                record_index: work.record_index,
            }
        },
    )
}

fn process_decode_batch<W: Write>(
    pool: &mut crate::memory::WorkerPool<DecodeWork, DecodeOutcome>,
    batch_len: usize,
    output: &mut W,
    options: &DecodeOptions,
    summary: &mut RunSummary,
) -> Result<()> {
    let mut first_error = None;

    for _ in 0..batch_len {
        let outcome = pool
            .recv_ordered()
            .map_err(|error| Error::new(ErrorCode::CBKI001_INVALID_STATE, error.to_string()))?
            .ok_or_else(|| {
                Error::new(
                    ErrorCode::CBKI001_INVALID_STATE,
                    "decode worker pool ended before the submitted batch completed",
                )
            })?;

        for _ in 0..outcome.warnings {
            increment_warning_counter();
        }

        if first_error.is_some() {
            continue;
        }

        let record_index = outcome.record_index;
        match outcome.result {
            Ok(json_value) => {
                write_json_record(output, &json_value)?;
                summary.records_processed += 1;
            }
            Err(error) => {
                first_error = note_decode_failure(summary, options, record_index, error).err();
            }
        }
    }

    first_error.map_or(Ok(()), Err)
}

fn process_fixed_records_parallel<R: Read, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<()> {
    let mut reader = crate::file::fixed::reader(reader, schema)?;
    policy.check_fixed_lrecl(reader.lrecl())?;
    let workers = effective_worker_count(options.threads);
    let batch_capacity = workers.saturating_mul(4).max(1);
    let mut pool = decode_worker_pool(schema, options);
    let mut record_index = 0_u64;
    let mut record_offset = 0_u64;
    let mut batch_len = 0_usize;

    loop {
        let record = match reader.read_record() {
            Ok(record) => record,
            Err(error) => {
                let pending_result = if batch_len > 0 {
                    process_decode_batch(&mut pool, batch_len, output, options, summary)
                } else {
                    Ok(())
                };
                let _ = pool.shutdown();
                pending_result?;
                return Err(error);
            }
        };
        let Some(record_data) = record else { break };

        record_index += 1;
        let current_offset = record_offset;
        record_offset = record_offset.saturating_add(record_data.len() as u64);
        crate::file::fixed::validate_record_length(
            schema,
            reader.lrecl(),
            reader.record_count(),
            &record_data,
        )?;
        summary.bytes_processed += record_data.len() as u64;
        telemetry::record_read(record_data.len(), options);
        let raw_data = match options.emit_raw {
            crate::options::RawMode::Record => Some(record_data.clone()),
            _ => None,
        };

        if let Err(error) = pool.submit(DecodeWork {
            payload: record_data,
            raw_data,
            record_index,
            record_offset: current_offset,
        }) {
            let pending_result = if batch_len > 0 {
                process_decode_batch(&mut pool, batch_len, output, options, summary)
            } else {
                Ok(())
            };
            let _ = pool.shutdown();
            pending_result?;
            return Err(Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                error.to_string(),
            ));
        }
        batch_len += 1;

        if batch_len == batch_capacity {
            let result = process_decode_batch(&mut pool, batch_len, output, options, summary);
            batch_len = 0;
            if let Err(error) = result {
                let _ = pool.shutdown();
                return Err(error);
            }
        }
    }

    if batch_len > 0 {
        let result = process_decode_batch(&mut pool, batch_len, output, options, summary);
        if let Err(error) = result {
            let _ = pool.shutdown();
            return Err(error);
        }
    }

    pool.shutdown().map_err(|error| {
        Error::new(
            ErrorCode::CBKI001_INVALID_STATE,
            format!("decode worker pool shutdown failed: {error}"),
        )
    })
}

fn process_rdw_records<R: Read, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<()> {
    if options.threads > 1 {
        return process_rdw_records_parallel(schema, reader, output, options, policy, summary);
    }

    let mut reader =
        crate::record::RDWRecordReader::new(reader, policy.framing_strict(options.strict_mode))
            .with_max_record_length(policy.maximum_record_length());
    let mut scratch = crate::memory::ScratchBuffers::new();
    let mut record_index = 0u64;
    let mut record_offset = 0u64;

    while let Some(rdw_record) = reader.read_record()? {
        record_index += 1;
        let record_bytes = rdw_record.header.len() + rdw_record.payload.len();
        let current_offset = record_offset;
        record_offset = record_offset.saturating_add(record_bytes as u64);
        summary.bytes_processed += record_bytes as u64;
        telemetry::record_read(record_bytes, options);
        if rdw_record.reserved() != 0 {
            increment_warning_counter();
        }

        if let Err(error) = crate::file::rdw::validate_payload_length(
            schema,
            record_index,
            rdw_record.payload.len(),
        ) {
            note_decode_failure(summary, options, record_index, error)?;
            continue;
        }

        let full_raw_data = rdw_raw_data(&rdw_record, options.emit_raw);

        match decode_record_with_scratch_and_raw(
            schema,
            &rdw_record.payload,
            options,
            full_raw_data.as_deref(),
            record_index,
            Some(current_offset),
            &mut scratch,
        ) {
            Ok(json_value) => {
                write_json_record(output, &json_value)?;
                summary.records_processed += 1;
            }
            Err(error) => {
                note_decode_failure(summary, options, record_index, error)?;
            }
        }
    }

    Ok(())
}

fn process_vb_records<R: Read, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<()> {
    if options.threads > 1 {
        return process_vb_records_parallel(schema, reader, output, options, policy, summary);
    }

    let mut reader =
        crate::record::VbBlockReader::new(reader, policy.framing_strict(options.strict_mode))
            .with_max_record_length(policy.maximum_record_length());
    let mut scratch = crate::memory::ScratchBuffers::new();
    let mut record_index = 0u64;

    while let Some(vb_record) = reader.read_record()? {
        record_index += 1;
        let record_bytes = vb_record.rdw.len() + vb_record.payload.len();
        // Absolute stream position: BDW block headers sit between records,
        // so a framing-bytes accumulator would drift. The reader tracks it.
        let current_offset = vb_record.physical_offset;
        summary.bytes_processed += record_bytes as u64;
        telemetry::record_read(record_bytes, options);
        if vb_record.rdw_reserved != 0 {
            increment_warning_counter();
        }

        if let Err(error) =
            crate::file::rdw::validate_payload_length(schema, record_index, vb_record.payload.len())
        {
            note_decode_failure(summary, options, record_index, error)?;
            continue;
        }

        let full_raw_data = vb_raw_data(&vb_record, options.emit_raw);

        match decode_record_with_scratch_and_raw(
            schema,
            &vb_record.payload,
            options,
            full_raw_data.as_deref(),
            record_index,
            Some(current_offset),
            &mut scratch,
        ) {
            Ok(json_value) => {
                write_json_record(output, &json_value)?;
                summary.records_processed += 1;
            }
            Err(error) => {
                note_decode_failure(summary, options, record_index, error)?;
            }
        }
    }

    Ok(())
}

fn vb_raw_data(
    record: &crate::record::VbRecord,
    raw_mode: crate::options::RawMode,
) -> Option<Vec<u8>> {
    match raw_mode {
        crate::options::RawMode::RecordRDW => {
            let mut full_data = Vec::with_capacity(record.rdw.len() + record.payload.len());
            full_data.extend_from_slice(&record.rdw);
            full_data.extend_from_slice(&record.payload);
            Some(full_data)
        }
        crate::options::RawMode::Record => Some(record.payload.clone()),
        _ => None,
    }
}

fn process_vb_records_parallel<R: Read, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<()> {
    let mut reader =
        crate::record::VbBlockReader::new(reader, policy.framing_strict(options.strict_mode))
            .with_max_record_length(policy.maximum_record_length());
    let workers = effective_worker_count(options.threads);
    let batch_capacity = workers.saturating_mul(4).max(1);
    let mut pool = decode_worker_pool(schema, options);
    let mut record_index = 0_u64;
    let mut batch_len = 0_usize;

    loop {
        let vb_record = match reader.read_record() {
            Ok(record) => record,
            Err(error) => {
                let pending_result = if batch_len > 0 {
                    process_decode_batch(&mut pool, batch_len, output, options, summary)
                } else {
                    Ok(())
                };
                let _ = pool.shutdown();
                pending_result?;
                return Err(error);
            }
        };
        let Some(vb_record) = vb_record else { break };

        record_index += 1;
        let record_bytes = vb_record.rdw.len() + vb_record.payload.len();
        // Absolute stream position, matching the sequential path: BDW block
        // headers sit between records, so a framing-bytes accumulator drifts.
        let current_offset = vb_record.physical_offset;
        summary.bytes_processed += record_bytes as u64;
        telemetry::record_read(record_bytes, options);
        if vb_record.rdw_reserved != 0 {
            increment_warning_counter();
        }

        let full_raw_data = vb_raw_data(&vb_record, options.emit_raw);

        if let Err(error) = pool.submit(DecodeWork {
            payload: vb_record.payload,
            raw_data: full_raw_data,
            record_index,
            record_offset: current_offset,
        }) {
            let pending_result = if batch_len > 0 {
                process_decode_batch(&mut pool, batch_len, output, options, summary)
            } else {
                Ok(())
            };
            let _ = pool.shutdown();
            pending_result?;
            return Err(Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                error.to_string(),
            ));
        }
        batch_len += 1;

        if batch_len == batch_capacity {
            let result = process_decode_batch(&mut pool, batch_len, output, options, summary);
            batch_len = 0;
            if let Err(error) = result {
                let _ = pool.shutdown();
                return Err(error);
            }
        }
    }

    if batch_len > 0 {
        let result = process_decode_batch(&mut pool, batch_len, output, options, summary);
        if let Err(error) = result {
            let _ = pool.shutdown();
            return Err(error);
        }
    }

    pool.shutdown().map_err(|error| {
        Error::new(
            ErrorCode::CBKI001_INVALID_STATE,
            format!("decode worker pool shutdown failed: {error}"),
        )
    })
}

fn rdw_raw_data(
    record: &crate::record::RDWRecord,
    raw_mode: crate::options::RawMode,
) -> Option<Vec<u8>> {
    match raw_mode {
        crate::options::RawMode::RecordRDW => {
            let mut full_data = Vec::with_capacity(record.header.len() + record.payload.len());
            full_data.extend_from_slice(&record.header);
            full_data.extend_from_slice(&record.payload);
            Some(full_data)
        }
        crate::options::RawMode::Record => Some(record.payload.clone()),
        _ => None,
    }
}

fn process_rdw_records_parallel<R: Read, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &DecodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<()> {
    let mut reader =
        crate::record::RDWRecordReader::new(reader, policy.framing_strict(options.strict_mode))
            .with_max_record_length(policy.maximum_record_length());
    let workers = effective_worker_count(options.threads);
    let batch_capacity = workers.saturating_mul(4).max(1);
    let mut pool = decode_worker_pool(schema, options);
    let mut record_index = 0_u64;
    let mut record_offset = 0_u64;
    let mut batch_len = 0_usize;

    loop {
        let rdw_record = match reader.read_record() {
            Ok(record) => record,
            Err(error) => {
                let pending_result = if batch_len > 0 {
                    process_decode_batch(&mut pool, batch_len, output, options, summary)
                } else {
                    Ok(())
                };
                let _ = pool.shutdown();
                pending_result?;
                return Err(error);
            }
        };
        let Some(rdw_record) = rdw_record else { break };

        record_index += 1;
        let record_bytes = rdw_record.header.len() + rdw_record.payload.len();
        let current_offset = record_offset;
        record_offset = record_offset.saturating_add(record_bytes as u64);
        summary.bytes_processed += record_bytes as u64;
        telemetry::record_read(record_bytes, options);
        if rdw_record.reserved() != 0 {
            increment_warning_counter();
        }

        let full_raw_data = rdw_raw_data(&rdw_record, options.emit_raw);

        if let Err(error) = pool.submit(DecodeWork {
            payload: rdw_record.payload,
            raw_data: full_raw_data,
            record_index,
            record_offset: current_offset,
        }) {
            let pending_result = if batch_len > 0 {
                process_decode_batch(&mut pool, batch_len, output, options, summary)
            } else {
                Ok(())
            };
            let _ = pool.shutdown();
            pending_result?;
            return Err(Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                error.to_string(),
            ));
        }
        batch_len += 1;

        if batch_len == batch_capacity {
            let result = process_decode_batch(&mut pool, batch_len, output, options, summary);
            batch_len = 0;
            if let Err(error) = result {
                let _ = pool.shutdown();
                return Err(error);
            }
        }
    }

    if batch_len > 0 {
        let result = process_decode_batch(&mut pool, batch_len, output, options, summary);
        if let Err(error) = result {
            let _ = pool.shutdown();
            return Err(error);
        }
    }

    pool.shutdown().map_err(|error| {
        Error::new(
            ErrorCode::CBKI001_INVALID_STATE,
            format!("decode worker pool shutdown failed: {error}"),
        )
    })
}

#[inline]
fn write_json_record<W: Write>(output: &mut W, value: &Value) -> Result<()> {
    if let Err(e) = serde_json::to_writer(&mut *output, value) {
        let error = Error::new(ErrorCode::CBKC201_JSON_WRITE_ERROR, e.to_string());
        telemetry::record_error(error.family_prefix());
        return Err(error);
    }

    if let Err(e) = writeln!(output) {
        let error = Error::new(ErrorCode::CBKC201_JSON_WRITE_ERROR, e.to_string());
        telemetry::record_error(error.family_prefix());
        return Err(error);
    }

    Ok(())
}

fn encode_worker_pool(
    schema: &Schema,
    options: &EncodeOptions,
    policy: ExecutionPolicy,
) -> crate::memory::WorkerPool<Value, Result<Vec<u8>>> {
    let workers = effective_worker_count(options.threads);
    let channel_capacity = workers.saturating_mul(4).max(1);
    let max_window_size = workers.saturating_mul(2).max(1);
    let schema = Arc::new(schema.clone());
    let options = Arc::new(options.clone());

    crate::memory::WorkerPool::new(
        workers,
        channel_capacity,
        max_window_size,
        move |json_value: Value, _scratch: &mut crate::memory::ScratchBuffers| {
            // Worker tasks carry no stream position: bound failures name the
            // format, produced length, and bound without a record index.
            encode_record_impl(&schema, &json_value, &options, policy, None)
        },
    )
}

fn process_encode_batch<W: Write>(
    pool: &mut crate::memory::WorkerPool<Value, Result<Vec<u8>>>,
    batch_len: usize,
    records_before_batch: u64,
    output: &mut W,
    options: &EncodeOptions,
    summary: &mut RunSummary,
) -> Result<bool> {
    let mut stop_after_error = false;

    for position in 0..batch_len {
        let result = pool
            .recv_ordered()
            .map_err(|error| Error::new(ErrorCode::CBKI001_INVALID_STATE, error.to_string()))?
            .ok_or_else(|| {
                Error::new(
                    ErrorCode::CBKI001_INVALID_STATE,
                    "encode worker pool ended before the submitted batch completed",
                )
            })?;

        if stop_after_error {
            continue;
        }

        match result {
            Ok(binary_data) => {
                output.write_all(&binary_data).map_err(|error| {
                    Error::new(ErrorCode::CBKC201_JSON_WRITE_ERROR, error.to_string())
                })?;
                summary.bytes_processed += binary_data.len() as u64;
                summary.records_processed += 1;
            }
            Err(error) => {
                // `position` is batch-relative; report the record's absolute index.
                summary.note_failure(records_before_batch + position as u64 + 1, &error);
                telemetry::record_error(error.family_prefix());
                stop_after_error =
                    stop_after_failure(summary, options.strict_mode, options.max_errors);
            }
        }
    }

    Ok(stop_after_error)
}

fn shutdown_encode_pool(pool: crate::memory::WorkerPool<Value, Result<Vec<u8>>>) -> Result<()> {
    pool.shutdown().map_err(|error| {
        Error::new(
            ErrorCode::CBKI001_INVALID_STATE,
            format!("encode worker pool shutdown failed: {error}"),
        )
    })
}

fn finish_encode_input_error<W: Write>(
    pool: crate::memory::WorkerPool<Value, Result<Vec<u8>>>,
    batch_len: usize,
    records_before_batch: u64,
    output: &mut W,
    options: &EncodeOptions,
    summary: &mut RunSummary,
    error: Error,
) -> Result<u64> {
    let mut pool = pool;
    let pending_result = if batch_len > 0 {
        process_encode_batch(
            &mut pool,
            batch_len,
            records_before_batch,
            output,
            options,
            summary,
        )
    } else {
        Ok(false)
    };
    let shutdown_result = shutdown_encode_pool(pool);
    let pending_stop = pending_result?;
    shutdown_result?;
    if pending_stop {
        Ok(summary.records_processed)
    } else {
        Err(error)
    }
}

fn process_encode_jsonl_parallel<R: BufRead, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &EncodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<u64> {
    let workers = effective_worker_count(options.threads);
    let batch_capacity = workers.saturating_mul(4).max(1);
    let mut pool = encode_worker_pool(schema, options, policy);
    let mut records_seen = 0_u64;
    let mut records_before_batch = 0_u64;
    let mut batch_len = 0_usize;

    for line in reader.lines() {
        let line = match line {
            Ok(line) => line,
            Err(error) => {
                return finish_encode_input_error(
                    pool,
                    batch_len,
                    records_before_batch,
                    output,
                    options,
                    summary,
                    Error::new(ErrorCode::CBKC201_JSON_WRITE_ERROR, error.to_string()),
                );
            }
        };

        if line.trim().is_empty() {
            continue;
        }

        let json_value: Value = match serde_json::from_str(&line) {
            Ok(json_value) => json_value,
            Err(error) => {
                return finish_encode_input_error(
                    pool,
                    batch_len,
                    records_before_batch,
                    output,
                    options,
                    summary,
                    Error::new(ErrorCode::CBKE501_JSON_TYPE_MISMATCH, error.to_string()),
                );
            }
        };

        records_seen += 1;
        if let Err(error) = pool.submit(json_value) {
            return finish_encode_input_error(
                pool,
                batch_len,
                records_before_batch,
                output,
                options,
                summary,
                Error::new(ErrorCode::CBKI001_INVALID_STATE, error.to_string()),
            );
        }
        batch_len += 1;

        if batch_len == batch_capacity {
            let batch_result = process_encode_batch(
                &mut pool,
                batch_len,
                records_before_batch,
                output,
                options,
                summary,
            );
            let stop = match batch_result {
                Ok(stop) => stop,
                Err(error) => {
                    let _ = shutdown_encode_pool(pool);
                    return Err(error);
                }
            };
            batch_len = 0;
            records_before_batch = records_seen;
            if stop {
                shutdown_encode_pool(pool)?;
                return Ok(summary.records_processed);
            }
        }
    }

    if batch_len > 0 {
        let batch_result = process_encode_batch(
            &mut pool,
            batch_len,
            records_before_batch,
            output,
            options,
            summary,
        );
        let stop = match batch_result {
            Ok(stop) => stop,
            Err(error) => {
                let _ = shutdown_encode_pool(pool);
                return Err(error);
            }
        };
        if stop {
            shutdown_encode_pool(pool)?;
            return Ok(summary.records_processed);
        }
    }

    shutdown_encode_pool(pool)?;
    Ok(summary.records_processed)
}

/// Encode JSONL to binary file
///
/// # Arguments
///
/// * `schema` - The parsed copybook schema
/// * `input` - Input stream to read JSONL from
/// * `output` - Output stream to write binary to
/// * `options` - Encoding options
///
/// When `options.threads` is greater than one, records are encoded through a
/// bounded worker pool and written in input order. Requested worker counts are
/// capped at the repository's safe limit.
///
/// # Examples
///
/// ```
/// use copybook_core::parse_copybook;
/// use copybook_codec::{encode_jsonl_to_file, EncodeOptions};
/// use copybook_codec::options::{Codepage, RecordFormat};
///
/// let schema = parse_copybook("01 FLD PIC X(5).").unwrap();
/// let jsonl = br#"{"fields":{"FLD":"HELLO"}}
/// {"fields":{"FLD":"WORLD"}}
/// "#;
/// let mut output = Vec::new();
/// let options = EncodeOptions::new()
///     .with_codepage(Codepage::ASCII)
///     .with_format(RecordFormat::Fixed);
/// let summary = encode_jsonl_to_file(&schema, &jsonl[..], &mut output, &options).unwrap();
/// assert_eq!(summary.records_processed, 2);
/// assert_eq!(&output[..5], b"HELLO");
/// assert_eq!(&output[5..10], b"WORLD");
/// ```
///
/// # Errors
/// Returns an error if the JSONL cannot be encoded or written.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn encode_jsonl_to_file(
    schema: &Schema,
    input: impl Read,
    mut output: impl Write,
    options: &EncodeOptions,
) -> Result<RunSummary> {
    let start_time = std::time::Instant::now();
    let mut summary = RunSummary::with_threads(effective_worker_count(options.threads));
    summary.set_schema_fingerprint(schema.fingerprint.clone());

    let reader = BufReader::new(input);
    let policy = ExecutionPolicy::direct(false);
    let record_count = if options.threads > 1 {
        process_encode_jsonl_parallel(schema, reader, &mut output, options, policy, &mut summary)?
    } else {
        process_encode_jsonl_sequential(schema, reader, &mut output, options, policy, &mut summary)?
    };

    summary.records_processed = record_count;
    let elapsed_ms = start_time.elapsed().as_millis();
    summary.processing_time_ms = u64::try_from(elapsed_ms).unwrap_or(u64::MAX);
    summary.calculate_throughput();

    Ok(summary)
}

/// Encode JSONL records under a reviewed [`ExecutionPolicy`].
///
/// The reviewed `maximum_record_length` bound governs the logical payload
/// bytes produced for every record on Fixed, RDW, and VB paths, including
/// `--use-raw` replay: an over-cap record fails with
/// `CBKF226_RECORD_BOUND_EXCEEDED` before its bytes reach the output. A
/// fixed layout the cap cannot hold fails pre-execution, before input is
/// consumed, leaving output absent. Per-record failures follow the
/// configured fail-fast/error-budget policy with exact accounting.
///
/// # Errors
///
/// Returns the input, encoding, or bound error that stops the run.
#[must_use = "Handle the Result or propagate the error"]
#[inline]
pub fn encode_jsonl_to_file_with_policy(
    schema: &Schema,
    input: impl Read,
    mut output: impl Write,
    options: &EncodeOptions,
    policy: ExecutionPolicy,
) -> Result<RunSummary> {
    let start_time = std::time::Instant::now();
    let mut summary = RunSummary::with_threads(effective_worker_count(options.threads));
    summary.set_schema_fingerprint(schema.fingerprint.clone());

    if options.format == RecordFormat::Fixed
        && let Some(lrecl) = schema.lrecl_fixed
    {
        policy.check_fixed_lrecl(lrecl)?;
    }

    let reader = BufReader::new(input);
    let record_count = if options.threads > 1 {
        process_encode_jsonl_parallel(schema, reader, &mut output, options, policy, &mut summary)?
    } else {
        process_encode_jsonl_sequential(schema, reader, &mut output, options, policy, &mut summary)?
    };

    summary.records_processed = record_count;
    let elapsed_ms = start_time.elapsed().as_millis();
    summary.processing_time_ms = u64::try_from(elapsed_ms).unwrap_or(u64::MAX);
    summary.calculate_throughput();

    Ok(summary)
}

fn process_encode_jsonl_sequential<R: BufRead, W: Write>(
    schema: &Schema,
    reader: R,
    output: &mut W,
    options: &EncodeOptions,
    policy: ExecutionPolicy,
    summary: &mut RunSummary,
) -> Result<u64> {
    let mut records_seen = 0u64;
    let mut records_processed = 0u64;

    for line in reader.lines() {
        let line =
            line.map_err(|e| Error::new(ErrorCode::CBKC201_JSON_WRITE_ERROR, e.to_string()))?;

        if line.trim().is_empty() {
            continue;
        }

        records_seen += 1;

        // Parse JSON
        let json_value: Value = serde_json::from_str(&line)
            .map_err(|e| Error::new(ErrorCode::CBKE501_JSON_TYPE_MISMATCH, e.to_string()))?;

        // Encode to binary
        match encode_record_impl(schema, &json_value, options, policy, Some(records_seen)) {
            Ok(binary_data) => {
                output
                    .write_all(&binary_data)
                    .map_err(|e| Error::new(ErrorCode::CBKC201_JSON_WRITE_ERROR, e.to_string()))?;
                summary.bytes_processed += binary_data.len() as u64;
                records_processed += 1;
            }
            Err(error) => {
                summary.note_failure(records_seen, &error);
                telemetry::record_error(error.family_prefix());
                if stop_after_failure(summary, options.strict_mode, options.max_errors) {
                    break;
                }
            }
        }
    }

    Ok(records_processed)
}

/// Helper function to format zoned decimal with proper digit padding
fn format_zoned_decimal_with_digits(
    decimal: &crate::numeric::SmallDecimal,
    digits: u16,
    blank_when_zero: bool,
) -> String {
    use std::fmt::Write;

    // For blank-when-zero fields, use natural formatting (no leading zeros)
    if blank_when_zero {
        return decimal.to_string();
    }

    // For any zero values in signed fields or when to_string() gives normalized result,
    // prefer the normalized "0" over padded format
    if decimal.value == 0 {
        let natural_format = decimal.to_string();
        if natural_format == "0" {
            return "0".to_string();
        }
    }

    // For regular fields, use padding to maintain field width consistency
    let mut result = String::new();
    let value = decimal.value;
    let negative = decimal.negative && value != 0;

    if negative {
        result.push('-');
    }

    // For integer scale, pad with leading zeros to maintain field width
    if decimal.scale <= 0 {
        let scaled_value = if decimal.scale < 0 {
            let exponent = u32::from(decimal.scale.unsigned_abs());
            value * 10_i64.pow(exponent)
        } else {
            value
        };
        if write!(result, "{:0width$}", scaled_value, width = digits as usize).is_err() {
            // Writing to a String should not fail
            result.push('0');
        }
    } else {
        // This shouldn't happen for integer zoned decimals, but handle it
        result.push_str(&decimal.to_string());
    }

    result
}

#[inline]
fn small_decimal_to_string(decimal: &crate::numeric::SmallDecimal) -> String {
    decimal.to_string()
}

fn zoned_decimal_to_json_value(
    decimal: &crate::numeric::SmallDecimal,
    digits: u16,
    scale: i16,
    blank_when_zero: bool,
    options: &DecodeOptions,
) -> Value {
    let formatted = if scale == 0 {
        format_zoned_decimal_with_digits(decimal, digits, blank_when_zero)
    } else {
        small_decimal_to_string(decimal)
    };
    numeric_string_to_value(formatted, options)
}

#[inline]
fn decimal_counter_to_u32(
    decimal: &crate::numeric::SmallDecimal,
    counter_path: &str,
) -> Result<u32> {
    let text = small_decimal_to_string(decimal);
    text.parse::<u32>().map_err(|_| {
        Error::new(
            ErrorCode::CBKS121_COUNTER_NOT_FOUND,
            format!("ODO counter '{counter_path}' has invalid value: {text}"),
        )
    })
}

#[cfg(test)]
#[allow(clippy::expect_used)]
#[allow(clippy::unwrap_used)]
mod tests {
    use super::*;
    use crate::Codepage;
    use crate::iterator::RecordIterator;
    use copybook_core::{Error, ErrorCode, Result, parse_copybook};
    use std::io::Cursor;

    #[test]
    fn test_decode_record() -> Result<()> {
        let copybook_text = r"
            01 RECORD.
               05 ID PIC 9(3).
               05 NAME PIC X(5).
        ";

        let schema = parse_copybook(copybook_text)?;
        let options = DecodeOptions {
            codepage: Codepage::ASCII, // Fix: Use ASCII for ASCII test data
            ..DecodeOptions::default()
        };
        let data = b"001ALICE";

        let result = decode_record(&schema, data, &options)?;
        assert!(result.is_object());
        let object = result.as_object().ok_or_else(|| {
            Error::new(
                ErrorCode::CBKP001_SYNTAX,
                "decoded record should be an object".to_string(),
            )
        })?;
        assert!(object.len() > 1);
        Ok(())
    }

    #[test]
    fn test_encode_record() -> Result<()> {
        let copybook_text = r"
            01 RECORD.
               05 ID PIC 9(3).
               05 NAME PIC X(5).
        ";

        let schema = parse_copybook(copybook_text)?;
        let options = EncodeOptions::default();

        let mut json_obj = serde_json::Map::new();
        json_obj.insert("ID".into(), Value::String("123".into()));
        json_obj.insert("NAME".into(), Value::String("HELLO".into()));
        let json = Value::Object(json_obj);

        let result = encode_record(&schema, &json, &options)?;
        assert!(!result.is_empty());
        // The result should be a properly encoded binary record
        // For this basic test, just verify it's the expected length
        assert_eq!(result.len(), 8); // 3 digits for ID + 5 chars for NAME
        Ok(())
    }

    #[test]
    fn rdw_odo_length_counts_storage_outside_nested_group() -> Result<()> {
        let copybook_text = r"
            01 RECORD.
               05 HEADER PIC X(1).
               05 STATUS-CODE PIC X(2).
               05 WRAP.
                  10 CNT PIC 9(3).
                  10 ITEMS OCCURS 1 TO 5 DEPENDING ON CNT PIC X(4).
        ";
        let schema = parse_copybook(copybook_text)?;
        let json = serde_json::json!({
            "HEADER": "H",
            "STATUS-CODE": "TT",
            "WRAP": {"CNT": "002", "ITEMS": ["ABCD", "WXYZ"]}
        });

        let scope = JsonScope::resolve(&schema.fields, json.as_object().unwrap());
        assert_eq!(rdw_record_length_for_json(&schema, &scope), Some(14));
        Ok(())
    }

    #[test]
    fn test_record_iterator() -> Result<()> {
        let copybook_text = r"
            01 RECORD.
               05 ID PIC 9(3).
               05 NAME PIC X(5).
        ";

        let schema = parse_copybook(copybook_text)?;
        let options = DecodeOptions::default();

        // Create test data
        let test_data = vec![0u8; 16]; // Two 8-byte records
        let cursor = Cursor::new(test_data);

        let iterator = RecordIterator::new(cursor, &schema, &options)?;
        assert_eq!(iterator.current_record_index(), 0);
        assert!(!iterator.is_eof());
        Ok(())
    }

    #[test]
    fn test_decode_file_to_jsonl() -> Result<()> {
        let copybook_text = r"
            01 RECORD.
               05 ID PIC 9(3).
               05 NAME PIC X(5).
        ";

        let schema = parse_copybook(copybook_text)?;
        let options = DecodeOptions {
            codepage: Codepage::ASCII, // Fix: Use ASCII for ASCII test data
            ..DecodeOptions::default()
        };

        // Create test input with valid ASCII digits and characters
        let input_data = b"001ALICE002BOBBY".to_vec(); // Two 8-byte records with valid data
        let input = Cursor::new(input_data);

        // Create output buffer
        let mut output = Vec::new();

        let summary = decode_file_to_jsonl(&schema, input, &mut output, &options)?;
        assert!(summary.records_processed > 0);
        assert!(!output.is_empty());
        Ok(())
    }

    #[test]
    fn test_encode_jsonl_to_file() -> Result<()> {
        let copybook_text = r"
            01 RECORD.
               05 ID PIC 9(3).
               05 NAME PIC X(5).
        ";

        let schema = parse_copybook(copybook_text)?;
        let options = EncodeOptions::default();

        // Create test JSONL input
        let jsonl_data = "{\"__status\":\"test\"}\n{\"__status\":\"test2\"}";
        let input = Cursor::new(jsonl_data.as_bytes());

        // Create output buffer
        let mut output = Vec::new();

        let summary = encode_jsonl_to_file(&schema, input, &mut output, &options)?;
        assert_eq!(summary.records_processed, 2);
        assert!(!output.is_empty());
        Ok(())
    }
}
