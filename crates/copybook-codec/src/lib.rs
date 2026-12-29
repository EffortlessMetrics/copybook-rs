#![cfg_attr(not(test), deny(clippy::unwrap_used, clippy::expect_used))]
// SPDX-License-Identifier: AGPL-3.0-or-later
#![cfg_attr(
    test,
    allow(
        clippy::expect_used,
        clippy::unwrap_used,
        clippy::panic,
        clippy::duplicated_attributes
    )
)]
//! Encoding and decoding codecs for COBOL data types.
//!
//! This crate provides the encoding/decoding logic for COBOL record layouts,
//! including character set conversion, numeric codecs, and record framing.

/// Character set conversion between EBCDIC codepages and UTF-8.
pub mod charset;
/// Determinism validation for decode, encode, and round-trip operations.
pub mod determinism;
/// Operator diagnosis: staged copybook and data-file findings.
pub mod diagnose;
/// Edited PIC (numeric editing) decode and encode support.
pub mod edited_pic;
/// Schema-aware file framing integration.
pub mod file;
/// Streaming record iterator for file-level decoding.
pub mod iterator;
/// Core library API: record decode/encode and file-level processing.
pub mod lib_api;
pub mod ownership;
/// Codec-owned runtime support for scratch buffers, streaming, and workers.
pub mod runtime;
/// Compatibility alias for the pre-0.6 memory module path.
pub use runtime as memory;
/// Numeric field decoding and encoding (zoned decimal, packed decimal, binary).
pub mod numeric;
pub mod occurrence;
/// Occurrence-bound failure explanation: why this record failed here.
mod occurrence_evidence;
/// Configuration types: codepage, record format, JSON modes, raw capture.
pub mod options;
/// Record-level binary decode/encode logic.
pub mod record;
/// Stable resolved-schema manifest snapshots.
pub mod resolved_manifest;
/// Zoned decimal overpunch character handling.
pub mod zoned_overpunch;

mod odo_redefines;

/// Stable JSONL schema identifier for decoder output.
pub const JSON_SCHEMA_VERSION: &str = "copybook.v1";

pub use iterator::{RecordIterator, iter_records, iter_records_from_file};

pub use lib_api::{
    MAX_CAPTURED_FAILURES, RecordFailure, RunSummary, decode_file_to_jsonl,
    decode_file_to_jsonl_with_policy, decode_record, decode_record_with_scratch,
    encode_jsonl_to_file, encode_jsonl_to_file_with_policy, encode_record,
    encode_record_with_policy,
};

pub use numeric::{SmallDecimal, ZonedEncodingInfo};

pub use options::{
    CodecOptionKind, Codepage, DecodeOptions, EncodeOptions, ExecutionPolicy, FloatFormat,
    JsonNumberMode, ParseCodecOptionError, PolicyError, RawMode, RecordFormat, TextTerminator,
    UnmappablePolicy, ZonedEncodingFormat,
};

pub use determinism::{
    ByteDiff, DeterminismMode, DeterminismResult, check_decode_determinism,
    check_decode_determinism_with_policy, check_encode_determinism,
    check_encode_determinism_with_policy, check_round_trip_determinism,
    check_round_trip_determinism_with_policy,
};
