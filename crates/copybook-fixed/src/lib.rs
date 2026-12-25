#![cfg_attr(not(test), deny(clippy::unwrap_used, clippy::expect_used))]
// SPDX-License-Identifier: AGPL-3.0-or-later
//! Fixed-length record framing primitives.
//!
//! This crate intentionally focuses on one concern:
//! reading and writing LRECL-framed records with deterministic padding and
//! structured error mapping.
//!
//! Use [`FixedRecordReader`] to consume fixed-length records from a byte stream
//! and [`FixedRecordWriter`] to produce them with automatic null-byte padding.

use copybook_error::{Error, ErrorCode, ErrorContext, Result};
use std::convert::TryFrom;
use std::io::{ErrorKind, Read, Write};
use tracing::debug;

/// Fixed record reader for processing fixed-length records.
#[derive(Debug)]
pub struct FixedRecordReader<R: Read> {
    input: R,
    lrecl: u32,
    record_count: u64,
}

impl<R: Read> FixedRecordReader<R> {
    /// Create a reader for an explicit fixed-record length.
    ///
    /// This is the canonical schema-independent constructor. Schema
    /// compatibility belongs to the codec integration layer, not this
    /// framing crate.
    ///
    /// # Errors
    /// Returns an error if `lrecl` is zero.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn with_lrecl(input: R, lrecl: u32) -> Result<Self> {
        Self::new(input, Some(lrecl))
    }

    /// Create a new fixed record reader.
    ///
    /// # Errors
    /// Returns an error if no LRECL is provided or if it is zero.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn new(input: R, lrecl: Option<u32>) -> Result<Self> {
        let lrecl = lrecl.ok_or_else(|| {
            Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                "Fixed format requires LRECL",
            )
        })?;

        if lrecl == 0 {
            return Err(Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                "LRECL must be greater than zero",
            ));
        }

        Ok(Self {
            input,
            lrecl,
            record_count: 0,
        })
    }

    /// Read the next record.
    ///
    /// # Errors
    /// Returns an error if the record cannot be read due to I/O errors.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn read_record(&mut self) -> Result<Option<Vec<u8>>> {
        let mut buffer = Vec::new();
        Ok(self.read_record_into(&mut buffer)?.then_some(buffer))
    }

    /// Read one complete record, reusing the caller's allocation.
    ///
    /// Returns `true` for a full record or `false` at clean EOF. The buffer
    /// is empty on EOF or failure, so a caller cannot reuse stale bytes.
    ///
    /// # Errors
    /// Returns a fixed-record error for a partial record or an I/O failure.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn read_record_into(&mut self, buffer: &mut Vec<u8>) -> Result<bool> {
        // Probe before allocating: an empty stream can have a very large LRECL.
        let mut first = [0_u8; 1];
        if let Err(error) = self.input.read_exact(&mut first) {
            buffer.clear();
            if error.kind() == ErrorKind::UnexpectedEof {
                debug!("Reached EOF after {} records", self.record_count);
                return Ok(false);
            }
            return Err(self.read_error(&error));
        }
        let len = self.lrecl_usize().inspect_err(|_| buffer.clear())?;
        buffer.resize(len, 0);
        let Some((start, remaining)) = buffer.split_first_mut() else {
            return Err(Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                "LRECL must be positive",
            ));
        };
        let [byte] = first;
        *start = byte;
        if !remaining.is_empty()
            && let Err(error) = self.input.read_exact(remaining)
        {
            buffer.clear();
            return Err(self.read_error(&error));
        }
        self.record_count += 1;
        debug!(
            "Read fixed record {} of {} bytes",
            self.record_count, self.lrecl
        );
        Ok(true)
    }

    fn read_error(&self, error: &std::io::Error) -> Error {
        let partial = error.kind() == ErrorKind::UnexpectedEof;
        let message = if partial {
            format!(
                "Incomplete record at end of file: expected {} bytes",
                self.lrecl
            )
        } else {
            format!("I/O error reading record: {error}")
        };
        Error::new(ErrorCode::CBKR101_FIXED_RECORD_ERROR, message).with_context(ErrorContext {
            record_index: Some(self.record_count + 1),
            details: partial.then(|| "File ends with partial record".to_string()),
            field_path: None,
            byte_offset: None,
            line_number: None,
        })
    }

    /// Get the current record count.
    #[must_use]
    #[inline]
    pub fn record_count(&self) -> u64 {
        self.record_count
    }

    /// Get the configured LRECL.
    #[must_use]
    #[inline]
    pub fn lrecl(&self) -> u32 {
        self.lrecl
    }

    #[inline]
    fn lrecl_usize(&self) -> Result<usize> {
        usize::try_from(self.lrecl).map_err(|_| {
            Error::new(
                ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                "LRECL exceeds platform addressable size",
            )
        })
    }
}

/// Fixed record writer for writing fixed-length records.
#[derive(Debug)]
pub struct FixedRecordWriter<W: Write> {
    output: W,
    lrecl: u32,
    record_count: u64,
}

impl<W: Write> FixedRecordWriter<W> {
    /// Create a writer for an explicit fixed-record length.
    ///
    /// This is the canonical schema-independent constructor. Schema
    /// compatibility belongs to the codec integration layer, not this
    /// framing crate.
    ///
    /// # Errors
    /// Returns an error if `lrecl` is zero.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn with_lrecl(output: W, lrecl: u32) -> Result<Self> {
        Self::new(output, Some(lrecl))
    }

    /// Create a new fixed record writer.
    ///
    /// # Errors
    /// Returns an error if no LRECL is provided or if it is zero.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn new(output: W, lrecl: Option<u32>) -> Result<Self> {
        let lrecl = lrecl.ok_or_else(|| {
            Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                "Fixed format requires LRECL",
            )
        })?;

        if lrecl == 0 {
            return Err(Error::new(
                ErrorCode::CBKI001_INVALID_STATE,
                "LRECL must be greater than zero",
            ));
        }

        Ok(Self {
            output,
            lrecl,
            record_count: 0,
        })
    }

    /// Write a record and pad with `0x00` to LRECL.
    ///
    /// # Errors
    /// Returns an error if the record is longer than LRECL or I/O fails.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn write_record(&mut self, data: &[u8]) -> Result<()> {
        let data_len = data.len();
        let lrecl = self.lrecl_usize()?;

        if data_len > lrecl {
            return Err(Error::new(
                ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                format!("Record too long: {data_len} bytes exceeds LRECL of {lrecl}"),
            )
            .with_context(ErrorContext {
                record_index: Some(self.record_count + 1),
                field_path: None,
                byte_offset: None,
                line_number: None,
                details: Some("Record exceeds fixed length".to_string()),
            }));
        }

        self.output.write_all(data).map_err(|e| {
            Error::new(
                ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                format!("I/O error writing record: {e}"),
            )
            .with_context(ErrorContext {
                record_index: Some(self.record_count + 1),
                field_path: None,
                byte_offset: None,
                line_number: None,
                details: None,
            })
        })?;

        if data_len < lrecl {
            let padding = vec![0u8; lrecl - data_len];
            self.output.write_all(&padding).map_err(|e| {
                Error::new(
                    ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                    format!("I/O error writing padding: {e}"),
                )
                .with_context(ErrorContext {
                    record_index: Some(self.record_count + 1),
                    field_path: None,
                    byte_offset: Some(u64::try_from(data_len).unwrap_or(u64::MAX)),
                    line_number: None,
                    details: Some("Error writing record padding".to_string()),
                })
            })?;
        }

        self.record_count += 1;
        debug!(
            "Wrote fixed record {} of {} bytes (data: {}, padding: {})",
            self.record_count,
            lrecl,
            data_len,
            lrecl - data_len
        );
        Ok(())
    }

    /// Flush the output.
    ///
    /// # Errors
    /// Returns an error if the flush operation fails.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn flush(&mut self) -> Result<()> {
        self.output.flush().map_err(|e| {
            Error::new(
                ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                format!("I/O error flushing output: {e}"),
            )
        })
    }

    /// Get the current record count.
    #[must_use]
    #[inline]
    pub fn record_count(&self) -> u64 {
        self.record_count
    }

    /// Get the configured LRECL.
    #[must_use]
    #[inline]
    pub fn lrecl(&self) -> u32 {
        self.lrecl
    }

    #[inline]
    fn lrecl_usize(&self) -> Result<usize> {
        usize::try_from(self.lrecl).map_err(|_| {
            Error::new(
                ErrorCode::CBKR101_FIXED_RECORD_ERROR,
                "LRECL exceeds platform addressable size",
            )
        })
    }
}

#[cfg(test)]
#[allow(clippy::expect_used, clippy::unwrap_used, clippy::panic)]
mod tests {
    use super::*;
    use proptest::collection::vec;
    use proptest::prelude::*;
    use std::io::Cursor;

    #[test]
    fn reused_buffer_is_cleared_on_eof_or_partial_record()
    -> std::result::Result<(), Box<dyn std::error::Error>> {
        let mut buffer = Vec::with_capacity(8);
        let address = buffer.as_ptr();
        let mut reader = FixedRecordReader::with_lrecl(b"ABCD1234".as_slice(), 4)?;
        for expected in [b"ABCD", b"1234"] {
            if !reader.read_record_into(&mut buffer)?
                || buffer.as_slice() != expected
                || buffer.as_ptr() != address
            {
                return Err("record data or allocation changed unexpectedly".into());
            }
        }
        if reader.read_record_into(&mut buffer)? || !buffer.is_empty() || reader.record_count() != 2
        {
            return Err("clean EOF left a record in the buffer".into());
        }
        let mut reader = FixedRecordReader::with_lrecl(b"ABCD1".as_slice(), 4)?;
        if !reader.read_record_into(&mut buffer)? {
            return Err("missing first record".into());
        }
        let error = reader
            .read_record_into(&mut buffer)
            .err()
            .ok_or("partial record accepted")?;
        if error.code != ErrorCode::CBKR101_FIXED_RECORD_ERROR
            || error.context.as_ref().and_then(|c| c.record_index) != Some(2)
            || !buffer.is_empty()
            || reader.record_count() != 1
        {
            return Err("partial record leaked data or advanced the count".into());
        }
        Ok(())
    }

    #[test]
    fn fixed_record_reader_basic() {
        let data = b"ABCD1234EFGH5678";
        let mut reader = FixedRecordReader::new(Cursor::new(data), Some(8)).unwrap();

        let record1 = reader.read_record().unwrap().unwrap();
        assert_eq!(record1, b"ABCD1234");
        assert_eq!(reader.record_count(), 1);

        let record2 = reader.read_record().unwrap().unwrap();
        assert_eq!(record2, b"EFGH5678");
        assert_eq!(reader.record_count(), 2);

        let record3 = reader.read_record().unwrap();
        assert!(record3.is_none());
    }

    #[test]
    fn explicit_lrecl_reader_constructor() {
        let mut reader = FixedRecordReader::with_lrecl(Cursor::new(b"ABCD"), 4).unwrap();

        assert_eq!(reader.read_record().unwrap().unwrap(), b"ABCD");
    }

    #[test]
    fn explicit_lrecl_reader_constructor_rejects_zero() {
        let error = FixedRecordReader::with_lrecl(Cursor::new(b"ABCD"), 0).unwrap_err();

        assert_eq!(error.code, ErrorCode::CBKI001_INVALID_STATE);
    }

    #[test]
    fn fixed_record_reader_partial_record_is_fixed_record_error() {
        let data = b"ABCD123";
        let mut reader = FixedRecordReader::new(Cursor::new(data), Some(8)).unwrap();

        let error = reader.read_record().unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKR101_FIXED_RECORD_ERROR);
    }

    #[test]
    fn fixed_record_reader_zero_lrecl_is_invalid_state() {
        let data = b"test";
        let error = FixedRecordReader::new(Cursor::new(data), Some(0)).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKI001_INVALID_STATE);
    }

    #[test]
    fn fixed_record_reader_missing_lrecl_is_invalid_state() {
        let data = b"test";
        let error = FixedRecordReader::new(Cursor::new(data), None).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKI001_INVALID_STATE);
    }

    #[test]
    fn fixed_record_writer_basic() {
        let mut output = Vec::new();
        let mut writer = FixedRecordWriter::new(&mut output, Some(8)).unwrap();

        writer.write_record(b"ABCD1234").unwrap();
        writer.write_record(b"XYZ").unwrap();
        writer.flush().unwrap();

        assert_eq!(writer.record_count(), 2);
        assert_eq!(output, b"ABCD1234XYZ\x00\x00\x00\x00\x00");
    }

    #[test]
    fn explicit_lrecl_writer_constructor() {
        let mut output = Vec::new();
        let mut writer = FixedRecordWriter::with_lrecl(&mut output, 4).unwrap();

        writer.write_record(b"AB").unwrap();
        assert_eq!(output, b"AB\x00\x00");
    }

    #[test]
    fn explicit_lrecl_writer_constructor_rejects_zero() {
        let mut output = Vec::new();
        let error = FixedRecordWriter::with_lrecl(&mut output, 0).unwrap_err();

        assert_eq!(error.code, ErrorCode::CBKI001_INVALID_STATE);
    }

    #[test]
    fn fixed_record_writer_too_long_is_fixed_record_error() {
        let mut output = Vec::new();
        let mut writer = FixedRecordWriter::new(&mut output, Some(4)).unwrap();

        let error = writer.write_record(b"ABCDEFGH").unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKR101_FIXED_RECORD_ERROR);
    }

    #[test]
    fn fixed_record_writer_zero_lrecl_is_invalid_state() {
        let mut output = Vec::new();
        let error = FixedRecordWriter::new(&mut output, Some(0)).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKI001_INVALID_STATE);
    }

    #[test]
    fn fixed_record_writer_missing_lrecl_is_invalid_state() {
        let mut output = Vec::new();
        let error = FixedRecordWriter::new(&mut output, None).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKI001_INVALID_STATE);
    }

    proptest! {
        #[test]
        fn prop_fixed_writer_reader_roundtrip(
            lrecl in 1u16..=512u16,
            payload in vec(any::<u8>(), 0..=512),
        ) {
            prop_assume!(payload.len() <= usize::from(lrecl));
            let mut encoded = Vec::new();
            let mut writer = FixedRecordWriter::new(&mut encoded, Some(u32::from(lrecl))).unwrap();
            writer.write_record(&payload).unwrap();
            writer.flush().unwrap();
            prop_assert_eq!(encoded.len(), usize::from(lrecl));
            prop_assert_eq!(&encoded[..payload.len()], payload.as_slice());

            let mut reader = FixedRecordReader::new(Cursor::new(&encoded), Some(u32::from(lrecl))).unwrap();
            let decoded = reader.read_record().unwrap().unwrap();
            prop_assert_eq!(decoded, encoded.as_slice());
            prop_assert_eq!(reader.read_record().unwrap(), None);
        }

        #[test]
        fn prop_fixed_writer_rejects_oversize_payload(
            lrecl in 1u16..=128u16,
            extra in 1usize..=64usize,
        ) {
            let mut output = Vec::new();
            let mut writer = FixedRecordWriter::new(&mut output, Some(u32::from(lrecl))).unwrap();
            let payload = vec![0x41; usize::from(lrecl) + extra];
            let error = writer.write_record(&payload).unwrap_err();
            prop_assert_eq!(error.code, ErrorCode::CBKR101_FIXED_RECORD_ERROR);
        }
    }

    // ---- additional coverage for fixed-length framing ----

    #[test]
    fn fixed_reader_empty_file_returns_none() {
        let mut reader = FixedRecordReader::new(Cursor::new(Vec::<u8>::new()), Some(8)).unwrap();
        assert!(reader.read_record().unwrap().is_none());
        assert_eq!(reader.record_count(), 0);
    }

    #[test]
    fn fixed_reader_single_byte_lrecl() {
        let data = b"ABCDE";
        let mut reader = FixedRecordReader::new(Cursor::new(data.as_slice()), Some(1)).unwrap();
        for expected in b"ABCDE" {
            let record = reader.read_record().unwrap().unwrap();
            assert_eq!(record, vec![*expected]);
        }
        assert!(reader.read_record().unwrap().is_none());
        assert_eq!(reader.record_count(), 5);
    }

    #[test]
    fn fixed_reader_lrecl_accessor() {
        let reader = FixedRecordReader::new(Cursor::new(Vec::<u8>::new()), Some(42)).unwrap();
        assert_eq!(reader.lrecl(), 42);
    }

    #[test]
    fn fixed_writer_lrecl_accessor() {
        let mut output = Vec::new();
        let writer = FixedRecordWriter::new(&mut output, Some(42)).unwrap();
        assert_eq!(writer.lrecl(), 42);
    }

    #[test]
    fn fixed_writer_exact_lrecl_no_padding() {
        let mut output = Vec::new();
        let mut writer = FixedRecordWriter::new(&mut output, Some(4)).unwrap();
        writer.write_record(b"ABCD").unwrap();
        writer.flush().unwrap();
        assert_eq!(output, b"ABCD");
    }

    #[test]
    fn fixed_writer_empty_payload_full_padding() {
        let mut output = Vec::new();
        let mut writer = FixedRecordWriter::new(&mut output, Some(4)).unwrap();
        writer.write_record(b"").unwrap();
        writer.flush().unwrap();
        assert_eq!(output, vec![0u8; 4]);
    }

    #[test]
    fn fixed_multi_record_write_read_roundtrip() {
        let lrecl = 10u32;
        let payloads: Vec<&[u8]> = vec![b"AAAAAAAAAA", b"BB", b"CCCCCCCCCC"];
        let mut encoded = Vec::new();
        {
            let mut writer = FixedRecordWriter::new(&mut encoded, Some(lrecl)).unwrap();
            for p in &payloads {
                writer.write_record(p).unwrap();
            }
            writer.flush().unwrap();
            assert_eq!(writer.record_count(), 3);
        }
        assert_eq!(encoded.len(), 30);

        let mut reader = FixedRecordReader::new(Cursor::new(&encoded), Some(lrecl)).unwrap();
        for (i, expected) in payloads.iter().enumerate() {
            let record = reader.read_record().unwrap().unwrap();
            assert_eq!(
                &record[..expected.len()],
                *expected,
                "record {i} data mismatch"
            );
            // remaining bytes are zero-padded
            assert!(
                record[expected.len()..].iter().all(|&b| b == 0),
                "record {i} padding mismatch"
            );
        }
        assert!(reader.read_record().unwrap().is_none());
        assert_eq!(reader.record_count(), 3);
    }

    #[test]
    fn fixed_streaming_many_records() {
        let lrecl = 16u32;
        let record_count = 500u64;
        let payload = b"STREAMING_FIXED_";
        assert_eq!(payload.len(), lrecl as usize);

        let mut encoded = Vec::new();
        {
            let mut writer = FixedRecordWriter::new(&mut encoded, Some(lrecl)).unwrap();
            for _ in 0..record_count {
                writer.write_record(payload).unwrap();
            }
            writer.flush().unwrap();
        }

        let mut reader = FixedRecordReader::new(Cursor::new(&encoded), Some(lrecl)).unwrap();
        let mut count = 0u64;
        while let Some(record) = reader.read_record().unwrap() {
            assert_eq!(record.as_slice(), payload.as_slice());
            count += 1;
        }
        assert_eq!(count, record_count);
        assert_eq!(reader.record_count(), record_count);
    }
}
