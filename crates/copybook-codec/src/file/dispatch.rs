// SPDX-License-Identifier: AGPL-3.0-or-later
//! Operation-level fixed/RDW dispatch for codec callers.
//!
//! The framing crates own byte-level parsing and writing. This module owns the
//! format choice used by codec operations and keeps the legacy single-record
//! helpers available through [`crate::record`].

use crate::options::{RecordFormat, TextTerminator};
use copybook_error::{Error, ErrorCode, Result};
use std::io::{Read, Write};

pub use copybook_fixed::{FixedRecordReader, FixedRecordWriter};
pub use copybook_rdw::{
    BDW_HEADER_LEN, BDW_MAX_BLOCK_LEN, BdwHeader, RDW_HEADER_LEN, RDWRecord, RDWRecordReader,
    RDWRecordWriter, VB_MAX_RECORD_LEN, VbBlockReader, VbBlockWriter, VbRecord,
};

/// Read one record using the selected framing format.
///
/// # Errors
/// Returns an error when the delegated framing read fails or when fixed
/// framing is missing its LRECL.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn read_record(
    input: &mut impl Read,
    format: RecordFormat,
    lrecl: Option<u32>,
) -> Result<Option<Vec<u8>>> {
    match format {
        RecordFormat::Fixed => read_fixed_record(input, lrecl),
        RecordFormat::RDW => {
            read_rdw_record(input, false).map(|record| record.map(|record| record.payload))
        }
        RecordFormat::Vb => {
            // Single-shot read: callers needing block iteration across calls
            // use `VbBlockReader` (or the record iterator) directly.
            let mut reader = VbBlockReader::new(input, false);
            reader
                .read_record()
                .map(|record| record.map(|record| record.payload))
        }
        RecordFormat::Text => {
            let Some(width) = lrecl else {
                return Err(Error::new(
                    ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                    "Text framing needs a fixed layout width, but the schema has none",
                ));
            };
            // Unbuffered on purpose: a per-call `BufReader` would keep
            // read-ahead bytes past the newline and drop them, corrupting
            // repeated single-shot reads on one stream.
            let mut scratch = Vec::new();
            super::text::read_text_record_unbuffered(input, &mut scratch, width as usize, None, 0)
        }
    }
}

#[inline]
fn read_fixed_record(input: &mut impl Read, lrecl: Option<u32>) -> Result<Option<Vec<u8>>> {
    let mut reader = FixedRecordReader::new(input, lrecl)?;
    reader.read_record()
}

/// Read one complete RDW record, preserving its header and reserved bytes.
///
/// Use [`read_record`] when the operation only needs the payload. This helper
/// is the lossless dispatch path for callers that need to inspect or preserve
/// the original RDW framing metadata. It takes only the bytes of that record
/// from `input`, so repeated calls on one stream return successive records.
///
/// # Errors
/// Returns an error when the delegated RDW framing read fails.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn read_rdw_record(input: &mut impl Read, strict_mode: bool) -> Result<Option<RDWRecord>> {
    let mut reader = RDWRecordReader::unbuffered(input, strict_mode);
    reader.read_record()
}

/// Refuse a payload that line framing cannot carry.
///
/// Text readers end a record at the first LF and strip one CR before it, so
/// an LF anywhere, or a trailing CR under an LF terminator, changes the record
/// that is read back.
///
/// # Errors
/// Returns `CBKR101_FIXED_RECORD_ERROR` naming the offending byte offset.
pub(crate) fn check_text_payload(payload: &[u8], terminator: TextTerminator) -> Result<()> {
    let (offset, problem) = if let Some(offset) = payload.iter().position(|byte| *byte == b'\n') {
        (offset, "a line feed (0x0A)")
    } else if terminator == TextTerminator::Lf
        && let Some((b'\r', body)) = payload.split_last()
    {
        (
            body.len(),
            "a trailing carriage return (0x0D) before an LF terminator",
        )
    } else {
        return Ok(());
    };
    Err(Error::new(
        ErrorCode::CBKR101_FIXED_RECORD_ERROR,
        format!(
            "Text framing cannot carry this record: payload byte {offset} is {problem}; \
             use fixed or variable-length framing for binary data"
        ),
    ))
}

/// Write one record using the selected framing format.
///
/// Text framing cannot escape its terminator, so binary fields (COMP, COMP-3,
/// floating point) can produce payloads it is unable to represent. Such
/// records are refused before any byte is written.
///
/// # Errors
/// Returns an error when the delegated framing write fails, or
/// `CBKR101_FIXED_RECORD_ERROR` when a text payload contains LF or ends in CR.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn write_record(output: &mut impl Write, data: &[u8], format: RecordFormat) -> Result<()> {
    match format {
        RecordFormat::Fixed => {
            output.write_all(data).map_err(|e| {
                Error::new(
                    ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                    format!("Write error: {e}"),
                )
            })?;
            Ok(())
        }
        RecordFormat::RDW => {
            let mut writer = RDWRecordWriter::new(output);
            writer.write_record_from_payload(data, None)
        }
        RecordFormat::Vb => {
            // Single-shot write of one block; callers packing multiple
            // records use `VbBlockWriter` (or the encode path) directly.
            let mut writer = VbBlockWriter::new(output);
            writer.write_record_from_payload(data, 0)?;
            writer.finish()
        }
        RecordFormat::Text => {
            // Canonical LF terminator; the encode path selects LF vs CRLF
            // from `EncodeOptions::text_terminator` instead.
            check_text_payload(data, TextTerminator::Lf)?;
            output.write_all(data).map_err(|e| {
                Error::new(
                    ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                    format!("Write error: {e}"),
                )
            })?;
            output.write_all(b"\n").map_err(|e| {
                Error::new(
                    ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                    format!("Write error: {e}"),
                )
            })?;
            Ok(())
        }
    }
}
