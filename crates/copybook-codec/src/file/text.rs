// SPDX-License-Identifier: AGPL-3.0-or-later
//! Line-delimited text framing for fixed-width records.
//!
//! Each record is one line: an `lrecl`-byte payload followed by an LF
//! terminator, with a lone CR before the LF accepted and stripped (CRLF).
//! Terminators are framing: they never reach field decoding or raw capture.
//!
//! Policy (evidenced against JRecord 0.93.2 `-IFS Text` in
//! `docs/evidence/differential-breadth/README.md`, lane 2):
//!
//! - LF and CRLF both terminate a line; a lone CR is data.
//! - A final line without any terminator is accepted, matching the oracle.
//! - Line length is strict where the oracle is lenient: a payload shorter
//!   or longer than `lrecl` is a classified `CBKR101` error naming expected
//!   and actual lengths, never a silent pad or truncation.
//! - A payload past the reviewed record bound fails with `CBKF226`.
//! - At most `lrecl` bytes of a line are held in memory. The rest of an
//!   overlong line is counted for the diagnostic, not stored.

use copybook_error::{Error, ErrorCode, ErrorContext, Result};
use std::io::{BufRead, BufReader, Read};

/// Read one text-framed payload from `reader` into `scratch`.
///
/// Returns `Ok(None)` on clean EOF (no bytes pending). A final line
/// without a terminator is accepted. The returned slice borrows `scratch`
/// and holds exactly `lrecl` payload bytes.
///
/// # Errors
///
/// Returns `CBKR101_FIXED_RECORD_ERROR` when the payload is shorter or
/// longer than `lrecl`, and `CBKF226_RECORD_BOUND_EXCEEDED` when the
/// payload outgrows `bound` (terminators never count against the bound).
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn read_text_record(
    reader: &mut impl BufRead,
    scratch: &mut Vec<u8>,
    lrecl: usize,
    bound: Option<u64>,
    record_index: u64,
) -> Result<Option<Vec<u8>>> {
    scratch.clear();
    // Bytes seen before the terminator, including a CR that may turn out to
    // be half of a CRLF.
    let mut length = 0u64;
    let mut ends_with_cr = false;
    let mut terminated = false;
    while !terminated {
        let chunk = reader.fill_buf().map_err(|error| {
            Error::new(
                ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                format!("Failed to read text record: {error}"),
            )
            .with_context(line_context(record_index, None))
        })?;
        if chunk.is_empty() {
            break;
        }
        let newline = chunk.iter().position(|byte| *byte == b'\n');
        let line = &chunk[..newline.unwrap_or(chunk.len())];
        terminated = newline.is_some();
        length = length.saturating_add(line.len() as u64);
        if let Some(last) = line.last() {
            ends_with_cr = *last == b'\r';
        }
        let room = lrecl.saturating_sub(scratch.len());
        scratch.extend_from_slice(&line[..line.len().min(room)]);
        let consumed = line.len() + usize::from(terminated);
        reader.consume(consumed);
        // The bound governs payload bytes, not framing. Whether a trailing CR
        // is payload depends on the next byte, which may still be unread, so
        // it does not count yet.
        check_bound(length - u64::from(ends_with_cr), bound, record_index)?;
    }
    if length == 0 && !terminated {
        return Ok(None);
    }
    // A CR is framing only before a newline. On an unterminated final line it
    // is payload.
    let payload = length - u64::from(terminated && ends_with_cr);
    check_bound(payload, bound, record_index)?;
    if payload != lrecl as u64 {
        return Err(Error::new(
            ErrorCode::CBKR101_FIXED_RECORD_ERROR,
            format!(
                "Text line {} has {payload} bytes, expected {lrecl}",
                record_index + 1
            ),
        )
        .with_context(line_context(record_index, Some(payload))));
    }
    Ok(Some(scratch.clone()))
}

/// Read one text-framed payload without buffering the caller stream.
///
/// Same contract as [`read_text_record`], but safe to call repeatedly on
/// one stream: a buffered reader would keep read-ahead bytes past the
/// newline and drop them when it goes out of scope. Byte-wise reads cost
/// one syscall per byte, which suits a single-shot helper.
///
/// # Errors
///
/// Same error contract as [`read_text_record`].
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn read_text_record_unbuffered(
    reader: &mut impl Read,
    scratch: &mut Vec<u8>,
    lrecl: usize,
    bound: Option<u64>,
    record_index: u64,
) -> Result<Option<Vec<u8>>> {
    // A one-byte buffer is empty again once the newline is consumed, so
    // nothing past the record is ever read.
    let mut single = BufReader::with_capacity(1, reader);
    read_text_record(&mut single, scratch, lrecl, bound, record_index)
}

fn check_bound(pending_payload: u64, bound: Option<u64>, record_index: u64) -> Result<()> {
    if let Some(cap) = bound
        && pending_payload > cap
    {
        return Err(Error::new(
            ErrorCode::CBKF226_RECORD_BOUND_EXCEEDED,
            format!(
                "Text line {} payload exceeds the reviewed bound of {cap} bytes",
                record_index + 1,
            ),
        )
        .with_context(line_context(record_index, None)));
    }
    Ok(())
}

fn line_context(record_index: u64, actual: Option<u64>) -> ErrorContext {
    ErrorContext {
        record_index: Some(record_index + 1),
        field_path: None,
        byte_offset: None,
        line_number: u32::try_from(record_index + 1).ok(),
        details: actual.map(|seen| format!("Line payload is {seen} bytes")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Cursor;

    fn read_all(bytes: &[u8], lrecl: usize, bound: Option<u64>) -> Result<Vec<Vec<u8>>> {
        let mut reader = std::io::BufReader::new(Cursor::new(bytes));
        let mut scratch = Vec::new();
        let mut out = Vec::new();
        let mut index = 0u64;
        while let Some(payload) = read_text_record(&mut reader, &mut scratch, lrecl, bound, index)?
        {
            out.push(payload);
            index += 1;
        }
        Ok(out)
    }

    #[test]
    fn strips_lf_and_crlf_accepts_unterminated_final() {
        let out = read_all(b"ABCDEFGH\nABCDEFGH\r\nABCDEFGH", 8, None).expect("lines frame");
        assert_eq!(out, vec![b"ABCDEFGH".to_vec(); 3]);
    }

    #[test]
    fn clean_eof_yields_no_records() {
        let out = read_all(b"", 8, None).expect("empty file frames");
        assert!(out.is_empty());
    }

    #[test]
    fn lone_cr_is_data_not_a_terminator() {
        let out = read_all(b"ABC\rDEFG\n", 8, None).expect("lone CR stays in payload");
        assert_eq!(out, vec![b"ABC\rDEFG".to_vec()]);
    }

    #[test]
    fn short_line_names_expected_and_actual() {
        let error = read_all(b"ABCDEF\n", 8, None).expect_err("short line fails");
        assert_eq!(error.code(), ErrorCode::CBKR101_FIXED_RECORD_ERROR);
        assert!(error.to_string().contains('8'), "names expected: {error}");
        assert!(error.to_string().contains('6'), "names actual: {error}");
    }

    #[test]
    fn long_line_is_rejected_not_truncated() {
        let error = read_all(b"ABCDEFGHI\n", 8, None).expect_err("long line fails");
        assert_eq!(error.code(), ErrorCode::CBKR101_FIXED_RECORD_ERROR);
    }

    #[test]
    fn unbounded_line_hits_the_record_bound() {
        let error = read_all(b"AAAAAAAAAA", 8, Some(9)).expect_err("bound trips");
        assert_eq!(error.code(), ErrorCode::CBKF226_RECORD_BOUND_EXCEEDED);
    }

    #[test]
    fn bound_at_lrecl_accepts_terminated_lines() {
        // Terminators are framing: a cap at exactly `lrecl` must accept
        // every well-formed line.
        let out = read_all(b"ABCDEFGH\nABCDEFGH\r\n", 8, Some(8)).expect("lines frame");
        assert_eq!(out, vec![b"ABCDEFGH".to_vec(); 2]);
    }

    #[test]
    fn unterminated_final_cr_is_payload() {
        let out = read_all(b"ABCDEFG\r", 8, None).expect("trailing CR kept");
        assert_eq!(out, vec![b"ABCDEFG\r".to_vec()]);
    }

    #[test]
    fn unbuffered_reads_repeat_on_one_stream() {
        let mut stream = Cursor::new(b"AAAAAAAA\nBBBBBBBB\n");
        let mut scratch = Vec::new();
        let first =
            read_text_record_unbuffered(&mut stream, &mut scratch, 8, None, 0).expect("first line");
        let second = read_text_record_unbuffered(&mut stream, &mut scratch, 8, None, 1)
            .expect("second line");
        assert_eq!(first, Some(b"AAAAAAAA".to_vec()));
        assert_eq!(second, Some(b"BBBBBBBB".to_vec()));
        let end =
            read_text_record_unbuffered(&mut stream, &mut scratch, 8, None, 2).expect("clean eof");
        assert_eq!(end, None);
    }
}
