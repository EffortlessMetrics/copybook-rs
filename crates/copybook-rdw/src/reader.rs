use crate::{
    RDW_HEADER_LEN, RDWRecord, RdwHeader, buffer::read_available, rdw_is_suspect_ascii_corruption,
};
use copybook_error::{Error, ErrorCode, ErrorContext, Result};
use std::io::{BufReader, Read};
use tracing::{debug, warn};

const RDW_READER_BUF_CAPACITY: usize = (u16::MAX as usize) + RDW_HEADER_LEN;

/// RDW (Record Descriptor Word) record reader for variable-length records.
#[derive(Debug)]
pub struct RDWRecordReader<R: Read> {
    input: BufReader<R>,
    record_count: u64,
    strict_mode: bool,
    max_record_length: Option<u64>,
}

impl<R: Read> RDWRecordReader<R> {
    /// Create a new RDW record reader.
    #[inline]
    #[must_use]
    pub fn new(input: R, strict_mode: bool) -> Self {
        Self {
            input: BufReader::with_capacity(RDW_READER_BUF_CAPACITY, input),
            record_count: 0,
            strict_mode,
            max_record_length: None,
        }
    }

    /// Cap the logical record payload bytes accepted per record.
    ///
    /// A declared payload longer than the cap fails with
    /// `CBKF226_RECORD_BOUND_EXCEEDED` before any payload allocation or
    /// read. `None` (the default) keeps architectural behavior.
    #[inline]
    #[must_use]
    pub fn with_max_record_length(mut self, cap: Option<u64>) -> Self {
        self.max_record_length = cap;
        self
    }

    /// Create a reader that never takes more than the requested records.
    ///
    /// [`RDWRecordReader::new`] reads ahead into an internal buffer that is
    /// lost when the reader is dropped. Use this constructor when the caller
    /// keeps using `input` afterwards; wrap `input` in a [`BufReader`] first
    /// if many small reads would be expensive.
    #[inline]
    #[must_use]
    pub fn unbuffered(input: R, strict_mode: bool) -> Self {
        Self {
            // A zero-capacity `BufReader` passes every read straight through.
            input: BufReader::with_capacity(0, input),
            record_count: 0,
            strict_mode,
            max_record_length: None,
        }
    }

    /// Read one header; `None` only when the stream ends on a record boundary.
    fn read_header(&mut self) -> Result<Option<[u8; RDW_HEADER_LEN]>> {
        let mut header = [0u8; RDW_HEADER_LEN];
        let have = read_available(&mut self.input, &mut header).map_err(|e| {
            Error::new(
                ErrorCode::CBKR201_RDW_READ_ERROR,
                format!("I/O error reading RDW header: {e}"),
            )
            .with_context(self.header_context("Unable to read RDW header"))
        })?;

        match have {
            0 => {
                debug!("Reached EOF after {} RDW records", self.record_count);
                Ok(None)
            }
            RDW_HEADER_LEN => Ok(Some(header)),
            // A partial header is a cut-off file, exactly like a partial
            // payload, so it is fatal in lenient mode too.
            _ => Err(Error::new(
                ErrorCode::CBKF221_RDW_UNDERFLOW,
                format!("Incomplete RDW header: expected 4 bytes (have {have})"),
            )
            .with_context(self.header_context("File ends with incomplete RDW header"))),
        }
    }

    fn header_context(&self, details: impl Into<String>) -> ErrorContext {
        ErrorContext {
            record_index: Some(self.record_count + 1),
            field_path: None,
            byte_offset: Some(0),
            line_number: None,
            details: Some(details.into()),
        }
    }

    /// Read the next RDW record.
    ///
    /// # Errors
    /// Returns an error if the record cannot be read due to I/O errors or
    /// framing issues.
    #[inline]
    #[must_use = "Handle the Result or propagate the error"]
    pub fn read_record(&mut self) -> Result<Option<RDWRecord>> {
        let Some(header) = self.read_header()? else {
            return Ok(None);
        };
        let parsed = RdwHeader::from_bytes(header);
        let length = parsed.length();
        let reserved = parsed.reserved();

        self.record_count += 1;
        debug!(
            "Read RDW header for record {}: length={}, reserved={:04X}",
            self.record_count,
            u32::from(length),
            reserved
        );

        self.validate_reserved(reserved)?;
        self.reject_ascii_corruption(header)?;
        self.enforce_record_bound(length)?;

        if length == 0 {
            debug!("Zero-length RDW record {}", self.record_count);
            return Ok(Some(RDWRecord {
                header,
                payload: Vec::new(),
            }));
        }

        let payload = self.read_payload(header, length)?;

        debug!(
            "Read RDW record {} payload: {} bytes",
            self.record_count, length
        );
        Ok(Some(RDWRecord { header, payload }))
    }

    fn validate_reserved(&self, reserved: u16) -> Result<()> {
        if reserved == 0 {
            return Ok(());
        }

        let error = Error::new(
            ErrorCode::CBKR211_RDW_RESERVED_NONZERO,
            format!("RDW reserved bytes are non-zero: {reserved:04X}"),
        )
        .with_context(ErrorContext {
            record_index: Some(self.record_count),
            field_path: None,
            byte_offset: Some(2),
            line_number: None,
            details: Some(format!("Expected 0000, got {reserved:04X}")),
        });

        if self.strict_mode {
            return Err(error);
        }

        warn!(
            "RDW reserved bytes non-zero (record {}): {:04X}",
            self.record_count, reserved
        );
        Ok(())
    }

    /// Reject a declared payload longer than the reviewed record bound.
    ///
    /// Runs before any payload allocation or read, so an over-cap record
    /// never crosses the promised boundary.
    fn enforce_record_bound(&self, length: u16) -> Result<()> {
        let Some(cap) = self.max_record_length else {
            return Ok(());
        };
        if u64::from(length) <= cap {
            return Ok(());
        }
        Err(Error::new(
            ErrorCode::CBKF226_RECORD_BOUND_EXCEEDED,
            format!(
                "RDW record {} declares {} payload bytes, exceeding the reviewed bound of {cap}",
                self.record_count, length,
            ),
        )
        .with_context(ErrorContext {
            record_index: Some(self.record_count),
            field_path: None,
            byte_offset: Some(4),
            line_number: None,
            details: Some(format!("declared {length}, bound {cap}")),
        }))
    }

    /// Reject a header whose four bytes are all ASCII digits.
    ///
    /// Digit length bytes alone are not proof: 0x3030 through 0x3939 are
    /// ordinary binary lengths (12,336 to 14,649). They only warn here, and
    /// [`Self::read_payload`] reports the corruption when the stream does not
    /// hold the payload they declare.
    fn reject_ascii_corruption(&self, header: [u8; RDW_HEADER_LEN]) -> Result<()> {
        if !rdw_is_suspect_ascii_corruption(header) {
            return Ok(());
        }

        warn!(
            "RDW appears to be ASCII-corrupted (record {}): {:02X} {:02X} {:02X} {:02X}",
            self.record_count, header[0], header[1], header[2], header[3]
        );

        if header[2..].iter().all(u8::is_ascii_digit) {
            return Err(self.ascii_corruption_error(header));
        }
        Ok(())
    }

    fn ascii_corruption_error(&self, header: [u8; RDW_HEADER_LEN]) -> Error {
        Error::new(
            ErrorCode::CBKF104_RDW_SUSPECT_ASCII,
            format!(
                "RDW appears to be ASCII-corrupted: {:02X} {:02X} {:02X} {:02X}",
                header[0], header[1], header[2], header[3]
            ),
        )
        .with_context(ErrorContext {
            record_index: Some(self.record_count),
            field_path: None,
            byte_offset: Some(0),
            line_number: None,
            details: Some("Suspected ASCII transfer corruption".to_string()),
        })
    }

    fn read_payload(&mut self, header: [u8; RDW_HEADER_LEN], length: u16) -> Result<Vec<u8>> {
        let mut payload = vec![0u8; usize::from(length)];
        let have = read_available(&mut self.input, &mut payload).map_err(|e| {
            Error::new(
                ErrorCode::CBKR201_RDW_READ_ERROR,
                format!("I/O error reading RDW payload: {e}"),
            )
            .with_context(self.payload_context("Unable to read RDW payload"))
        })?;
        if have == payload.len() {
            return Ok(payload);
        }
        if rdw_is_suspect_ascii_corruption(header) {
            return Err(self.ascii_corruption_error(header));
        }
        Err(Error::new(
            ErrorCode::CBKF102_RECORD_LENGTH_INVALID,
            format!("Incomplete RDW record payload: expected {length} bytes (have {have})"),
        )
        .with_context(self.payload_context("File ends with incomplete RDW payload")))
    }

    fn payload_context(&self, details: &str) -> ErrorContext {
        ErrorContext {
            record_index: Some(self.record_count),
            field_path: None,
            byte_offset: Some(4),
            line_number: None,
            details: Some(details.to_string()),
        }
    }

    /// Number of RDW records consumed from the stream.
    #[inline]
    #[must_use]
    pub fn record_count(&self) -> u64 {
        self.record_count
    }
}
