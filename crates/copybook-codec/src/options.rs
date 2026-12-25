#![cfg_attr(not(test), deny(clippy::unwrap_used, clippy::expect_used))]
// SPDX-License-Identifier: AGPL-3.0-or-later
//! Configuration option types owned by the codec runtime.
//!
//! This crate defines [`DecodeOptions`], [`EncodeOptions`], [`RecordFormat`],
//! [`JsonNumberMode`], [`RawMode`], and [`FloatFormat`] — the common configuration
//! surface used by the codec and CLI layers. The former `copybook-options`
//! package forwards to this module for compatibility.
//!
//! [`crate::options::profile`] holds versioned interpretation profiles
//! (reviewed framing, decode options, dialect, and limits);
//! [`crate::options::resolve`] resolves one effective value per field
//! across flag, profile, environment, and default layers.
#![allow(clippy::missing_inline_in_public_items)]

mod parse_error;
pub mod policy;
pub mod profile;
pub mod resolve;
pub use parse_error::{CodecOptionKind, ParseCodecOptionError};
pub use policy::{ExecutionPolicy, MAX_POLICY_RECORD_LENGTH, PolicyError};

// Re-export from copybook-charset for public API
/// Zoned decimal encoding format (ASCII, EBCDIC, or auto-detect).
pub use crate::numeric::ZonedEncodingFormat;
/// Codepage identifier for EBCDIC/ASCII character encoding.
pub use copybook_charset::Codepage;
/// Policy for handling unmappable characters during codepage conversion.
pub use copybook_charset::UnmappablePolicy;
use serde::{Deserialize, Serialize};
use std::{fmt, str::FromStr};

const DEFAULT_RECORD_FORMAT: RecordFormat = RecordFormat::Fixed;
const DEFAULT_CODEPAGE: Codepage = Codepage::CP037;
const DEFAULT_JSON_NUMBER_MODE: JsonNumberMode = JsonNumberMode::Lossless;
const DEFAULT_UNMAPPABLE_POLICY: UnmappablePolicy = UnmappablePolicy::Error;
const DEFAULT_THREAD_COUNT: usize = 1;
const DEFAULT_ZONED_ENCODING: ZonedEncodingFormat = ZonedEncodingFormat::Auto;
const DEFAULT_FLOAT_FORMAT: FloatFormat = FloatFormat::IeeeBigEndian;

macro_rules! impl_common_option_builders {
    () => {
        /// Set the record format.
        #[must_use]
        #[inline]
        pub fn with_format(mut self, format: RecordFormat) -> Self {
            self.format = format;
            self
        }

        /// Set the codepage.
        #[must_use]
        #[inline]
        pub fn with_codepage(mut self, codepage: Codepage) -> Self {
            self.codepage = codepage;
            self
        }

        /// Enable or disable strict mode.
        #[must_use]
        #[inline]
        pub fn with_strict_mode(mut self, strict_mode: bool) -> Self {
            self.strict_mode = strict_mode;
            self
        }

        /// Set the maximum number of errors before stopping.
        #[must_use]
        #[inline]
        pub fn with_max_errors(mut self, max_errors: Option<u64>) -> Self {
            self.max_errors = max_errors;
            self
        }

        /// Set the number of threads for parallel processing.
        #[must_use]
        #[inline]
        pub fn with_threads(mut self, threads: usize) -> Self {
            self.threads = threads;
            self
        }

        /// Set the JSON number mode.
        #[must_use]
        #[inline]
        pub fn with_json_number_mode(mut self, mode: JsonNumberMode) -> Self {
            self.json_number_mode = mode;
            self
        }

        /// Set the preferred zoned decimal encoding format.
        #[must_use]
        #[inline]
        pub fn with_preferred_zoned_encoding(
            mut self,
            preferred_zoned_encoding: ZonedEncodingFormat,
        ) -> Self {
            self.preferred_zoned_encoding = preferred_zoned_encoding;
            self
        }

        /// Set floating-point representation for COMP-1/COMP-2 fields.
        #[must_use]
        #[inline]
        pub fn with_float_format(mut self, float_format: FloatFormat) -> Self {
            self.float_format = float_format;
            self
        }
    };
}

/// Floating-point binary format for COMP-1/COMP-2 fields.
///
/// Copybooks define field usage but not the compiler's concrete floating-point
/// representation. This option makes the decode/encode interpretation explicit.
///
/// # Examples
///
/// ```
/// use copybook_codec::options::FloatFormat;
///
/// let fmt = FloatFormat::default();
/// assert_eq!(fmt, FloatFormat::IeeeBigEndian);
/// assert_eq!(format!("{fmt}"), "ieee-be");
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, Default)]
pub enum FloatFormat {
    /// IEEE-754 big-endian binary format.
    #[default]
    IeeeBigEndian,
    /// IBM hexadecimal floating-point format.
    IbmHex,
}

impl FromStr for FloatFormat {
    type Err = ParseCodecOptionError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        match input.to_ascii_lowercase().as_str() {
            "ieee-be" | "ieee" | "ieee-big-endian" => Ok(Self::IeeeBigEndian),
            "ibm-hex" | "ibm" => Ok(Self::IbmHex),
            _ => Err(ParseCodecOptionError::new(
                CodecOptionKind::FloatFormat,
                input,
            )),
        }
    }
}

/// Options for decoding operations
#[derive(Debug, Clone, Serialize, Deserialize)]
#[allow(clippy::struct_excessive_bools)] // Many boolean options are needed for decode configuration
pub struct DecodeOptions {
    /// Record format
    pub format: RecordFormat,
    /// Character encoding
    pub codepage: Codepage,
    /// JSON number representation
    pub json_number_mode: JsonNumberMode,
    /// Whether to emit FILLER fields
    pub emit_filler: bool,
    /// Whether to emit metadata
    pub emit_meta: bool,
    /// Raw data capture mode
    pub emit_raw: RawMode,
    /// Error handling mode
    pub strict_mode: bool,
    /// Stop bulk processing at the Nth failed record. Zero stops at the
    /// first failure. None leaves lenient runs unlimited.
    pub max_errors: Option<u64>,
    /// Policy for unmappable characters
    pub on_decode_unmappable: UnmappablePolicy,
    /// Number of threads for parallel processing
    pub threads: usize,
    /// Enable zoned decimal encoding preservation for binary round-trip consistency
    ///
    /// When enabled, the decoder captures the original encoding format (ASCII vs EBCDIC)
    /// and includes it in metadata for use during re-encoding to maintain byte-level
    /// fidelity in encode/decode cycles.
    pub preserve_zoned_encoding: bool,
    /// Preferred encoding format when auto-detection is ambiguous
    ///
    /// Used as fallback when `ZonedEncodingFormat::Auto` cannot determine the format
    /// from the data (e.g., all-zero fields, mixed encodings).
    pub preferred_zoned_encoding: ZonedEncodingFormat,
    /// Floating-point representation for COMP-1/COMP-2 fields.
    #[serde(default)]
    pub float_format: FloatFormat,
}

/// Options for encoding operations
#[derive(Debug, Clone, Serialize, Deserialize)]
#[allow(clippy::struct_excessive_bools)]
pub struct EncodeOptions {
    /// Record format
    pub format: RecordFormat,
    /// Character encoding
    pub codepage: Codepage,
    /// Fallback zoned decimal encoding format when no override or metadata applies
    pub preferred_zoned_encoding: ZonedEncodingFormat,
    /// Whether to use raw data when available
    pub use_raw: bool,
    /// BLANK WHEN ZERO encoding policy
    pub bwz_encode: bool,
    /// Error handling mode
    pub strict_mode: bool,
    /// Stop bulk processing at the Nth failed record. Zero stops at the
    /// first failure. None leaves lenient runs unlimited.
    pub max_errors: Option<u64>,
    /// Number of threads for parallel processing
    pub threads: usize,
    /// Whether to coerce non-string JSON numbers to strings before encoding
    ///
    /// PIC X fields accept only 64-bit integers; other numbers have already lost
    /// their exact text, so they are rejected.
    pub coerce_numbers: bool,
    /// Policy for unmappable characters during encoding
    pub on_encode_unmappable: UnmappablePolicy,
    /// JSON number representation mode (used when round-tripping)
    pub json_number_mode: JsonNumberMode,
    /// Explicit zoned decimal encoding format override
    ///
    /// When specified, forces all zoned decimal fields to use this encoding format,
    /// overriding any preserved format from decode operations. This provides the
    /// highest precedence in the format selection hierarchy:
    /// 1. Explicit override (this field)
    /// 2. Preserved format from decode metadata
    /// 3. EBCDIC default for mainframe compatibility
    pub zoned_encoding_override: Option<ZonedEncodingFormat>,
    /// Floating-point representation for COMP-1/COMP-2 fields.
    #[serde(default)]
    pub float_format: FloatFormat,
    /// Line terminator emitted between records under `--format text`.
    #[serde(default)]
    pub text_terminator: TextTerminator,
}

/// Line terminator for text-framed record emission.
///
/// Decode accepts both spellings regardless of this setting; it only
/// governs what `encode --format text` writes.
///
/// # Examples
///
/// ```
/// use copybook_codec::options::TextTerminator;
///
/// let term = TextTerminator::default();
/// assert_eq!(term, TextTerminator::Lf);
/// assert_eq!(term.as_bytes(), b"\n");
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, Default)]
pub enum TextTerminator {
    /// LF (`\n`), the canonical terminator.
    #[default]
    Lf,
    /// CRLF (`\r\n`), for CRLF-native consumers.
    Crlf,
}

impl TextTerminator {
    /// Terminator bytes emitted after each record payload.
    #[must_use]
    pub const fn as_bytes(self) -> &'static [u8] {
        match self {
            Self::Lf => b"\n",
            Self::Crlf => b"\r\n",
        }
    }
}

impl fmt::Display for TextTerminator {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Lf => write!(f, "lf"),
            Self::Crlf => write!(f, "crlf"),
        }
    }
}

impl FromStr for TextTerminator {
    type Err = ParseCodecOptionError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        match input.to_ascii_lowercase().as_str() {
            "lf" | "\\n" | "unix" => Ok(Self::Lf),
            "crlf" | "\\r\\n" | "windows" => Ok(Self::Crlf),
            _ => Err(ParseCodecOptionError::new(
                CodecOptionKind::TextTerminator,
                input,
            )),
        }
    }
}

/// Record format specification
///
/// Controls whether records have a fixed byte length (LRECL), use
/// variable-length RDW (Record Descriptor Word) framing, or arrive as
/// line-delimited text with fixed-width payloads.
///
/// # Examples
///
/// ```
/// use copybook_codec::options::RecordFormat;
///
/// let fmt = RecordFormat::Fixed;
/// assert!(fmt.is_fixed());
/// assert!(!fmt.is_variable());
/// assert_eq!(fmt.description(), "Fixed-length records");
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum RecordFormat {
    /// Fixed-length records
    Fixed,
    /// Variable-length records with RDW
    RDW,
    /// Variable-blocked records: RDW records grouped in BDW blocks (beta)
    Vb,
    /// Line-delimited text: LF/CRLF-terminated lines, each holding one
    /// fixed-width (`lrecl`) payload. Terminators are framing and never
    /// reach field decoding or raw capture.
    Text,
}

impl FromStr for RecordFormat {
    type Err = ParseCodecOptionError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        match input.to_ascii_lowercase().as_str() {
            "fixed" => Ok(Self::Fixed),
            "rdw" => Ok(Self::RDW),
            "vb" => Ok(Self::Vb),
            "text" => Ok(Self::Text),
            _ => Err(ParseCodecOptionError::new(
                CodecOptionKind::RecordFormat,
                input,
            )),
        }
    }
}

impl RecordFormat {
    /// Check if this is a fixed-width record format
    ///
    /// Text counts as fixed-width: every line must decode to exactly
    /// `lrecl` payload bytes once its terminator is stripped.
    #[must_use]
    pub const fn is_fixed(self) -> bool {
        matches!(self, Self::Fixed | Self::Text)
    }

    /// Check if this is a variable-length record format
    #[must_use]
    pub const fn is_variable(self) -> bool {
        matches!(self, Self::RDW | Self::Vb)
    }

    /// Get a human-readable description of the format
    #[must_use]
    pub const fn description(self) -> &'static str {
        match self {
            Self::Fixed => "Fixed-length records",
            Self::RDW => "Variable-length records with Record Descriptor Word",
            Self::Vb => "Variable-blocked records with BDW blocks (beta)",
            Self::Text => "Line-delimited text with fixed-width records",
        }
    }
}

/// JSON number representation mode
///
/// Controls how COBOL numeric fields are represented in JSON output.
/// `Lossless` preserves exact decimal precision as strings; `Native` uses
/// JSON number types where the value fits without precision loss.
///
/// # Examples
///
/// ```
/// use copybook_codec::options::JsonNumberMode;
///
/// let mode = JsonNumberMode::Lossless;
/// assert!(mode.is_lossless());
/// assert_eq!(mode.description(), "Lossless string representation for decimals");
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum JsonNumberMode {
    /// Lossless string representation for decimals
    Lossless,
    /// Native JSON numbers where possible
    Native,
}

impl FromStr for JsonNumberMode {
    type Err = ParseCodecOptionError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        match input.to_ascii_lowercase().as_str() {
            "lossless" => Ok(Self::Lossless),
            "native" => Ok(Self::Native),
            _ => Err(ParseCodecOptionError::new(
                CodecOptionKind::JsonNumberMode,
                input,
            )),
        }
    }
}

impl JsonNumberMode {
    /// Check if this mode uses lossless string representation
    #[must_use]
    #[inline]
    pub const fn is_lossless(self) -> bool {
        matches!(self, Self::Lossless)
    }

    /// Check if this mode uses native JSON numbers
    #[must_use]
    #[inline]
    pub const fn is_native(self) -> bool {
        matches!(self, Self::Native)
    }

    /// Get a human-readable description of the mode
    #[must_use]
    #[inline]
    pub const fn description(self) -> &'static str {
        match self {
            Self::Lossless => "Lossless string representation for decimals",
            Self::Native => "Native JSON numbers where possible",
        }
    }
}

/// Raw data capture mode
///
/// Controls whether and how binary record data is captured in the output:
/// - `Off` — no raw data (default, lowest overhead)
/// - `Record` — record payload in `raw_b64` and compatibility `__raw_b64`
/// - `RecordRDW` — RDW header plus record payload in `raw_b64` and compatibility `__raw_b64`
/// - `Field` — only per-field raw bytes in `<FIELD_NAME>_raw_b64`
///
/// Whole-record capture also emits `raw_capture` with `record` or `record+rdw`
/// so RDW replay does not infer framing from byte contents.
///
/// # Examples
///
/// ```
/// use copybook_codec::options::RawMode;
///
/// let mode = RawMode::Off;
/// assert_eq!(mode, RawMode::Off);
///
/// let field_mode = RawMode::Field;
/// assert_ne!(field_mode, RawMode::Off);
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum RawMode {
    /// No raw data capture
    Off,
    /// Capture record-level raw data
    Record,
    /// Capture field-level raw data
    Field,
    /// Capture record and RDW header
    RecordRDW,
}

impl FromStr for RawMode {
    type Err = ParseCodecOptionError;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        match input.to_ascii_lowercase().as_str() {
            "off" => Ok(Self::Off),
            "record" => Ok(Self::Record),
            "field" => Ok(Self::Field),
            "record+rdw" => Ok(Self::RecordRDW),
            _ => Err(ParseCodecOptionError::new(CodecOptionKind::RawMode, input)),
        }
    }
}

impl Default for DecodeOptions {
    fn default() -> Self {
        Self {
            format: DEFAULT_RECORD_FORMAT,
            codepage: DEFAULT_CODEPAGE,
            json_number_mode: DEFAULT_JSON_NUMBER_MODE,
            emit_filler: false,
            emit_meta: false,
            emit_raw: RawMode::Off,
            strict_mode: false,
            max_errors: None,
            on_decode_unmappable: DEFAULT_UNMAPPABLE_POLICY,
            threads: DEFAULT_THREAD_COUNT,
            preserve_zoned_encoding: false,
            preferred_zoned_encoding: DEFAULT_ZONED_ENCODING,
            float_format: DEFAULT_FLOAT_FORMAT,
        }
    }
}

impl DecodeOptions {
    /// Create new decode options with default values
    ///
    /// Returns options configured for:
    /// - Fixed record format
    /// - CP037 EBCDIC codepage
    /// - Lossless JSON number mode
    /// - Single-threaded processing
    ///
    /// Use the builder methods to customize:
    ///
    /// # Examples
    ///
    /// ```
    /// use copybook_codec::options::{DecodeOptions, Codepage, JsonNumberMode, RecordFormat, RawMode};
    ///
    /// let opts = DecodeOptions::new()
    ///     .with_codepage(Codepage::CP037)
    ///     .with_format(RecordFormat::Fixed)
    ///     .with_json_number_mode(JsonNumberMode::Lossless)
    ///     .with_emit_meta(true)
    ///     .with_threads(4);
    ///
    /// assert_eq!(opts.threads, 4);
    /// assert!(opts.emit_meta);
    /// ```
    #[must_use]
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    impl_common_option_builders!();

    /// Enable or disable FILLER field emission
    #[must_use]
    #[inline]
    pub fn with_emit_filler(mut self, emit_filler: bool) -> Self {
        self.emit_filler = emit_filler;
        self
    }

    /// Enable or disable metadata emission
    #[must_use]
    #[inline]
    pub fn with_emit_meta(mut self, emit_meta: bool) -> Self {
        self.emit_meta = emit_meta;
        self
    }

    /// Set the raw data capture mode
    ///
    /// Controls whether and how raw binary data is included in decode output:
    /// - `RawMode::Off` — no raw data (default)
    /// - `RawMode::Record` — record payload in `raw_b64` and compatibility `__raw_b64`
    /// - `RawMode::RecordRDW` — RDW header plus payload in `raw_b64` and compatibility `__raw_b64`
    /// - `RawMode::Field` — only per-field raw values in `<FIELD>_raw_b64`
    ///
    /// Whole-record capture also emits matching `raw_capture` provenance.
    #[must_use]
    #[inline]
    pub fn with_emit_raw(mut self, emit_raw: RawMode) -> Self {
        self.emit_raw = emit_raw;
        self
    }

    /// Set the policy for unmappable characters
    #[must_use]
    #[inline]
    pub fn with_unmappable_policy(mut self, policy: UnmappablePolicy) -> Self {
        self.on_decode_unmappable = policy;
        self
    }

    // === Zoned Decimal Encoding Configuration ===

    /// Enable zoned decimal encoding preservation for round-trip fidelity
    ///
    /// When enabled, the decoder will detect and preserve the original encoding
    /// format (ASCII vs EBCDIC) for use during subsequent encoding operations.
    /// This ensures byte-level consistency in encode/decode cycles.
    #[must_use]
    #[inline]
    pub fn with_preserve_zoned_encoding(mut self, preserve_zoned_encoding: bool) -> Self {
        self.preserve_zoned_encoding = preserve_zoned_encoding;
        self
    }
}

impl Default for EncodeOptions {
    fn default() -> Self {
        Self {
            format: DEFAULT_RECORD_FORMAT,
            codepage: DEFAULT_CODEPAGE,
            preferred_zoned_encoding: DEFAULT_ZONED_ENCODING,
            use_raw: false,
            bwz_encode: false,
            strict_mode: false,
            max_errors: None,
            threads: DEFAULT_THREAD_COUNT,
            coerce_numbers: false,
            on_encode_unmappable: DEFAULT_UNMAPPABLE_POLICY,
            json_number_mode: DEFAULT_JSON_NUMBER_MODE,
            zoned_encoding_override: None,
            float_format: DEFAULT_FLOAT_FORMAT,
            text_terminator: TextTerminator::default(),
        }
    }
}

impl EncodeOptions {
    /// Create new encode options with default values
    ///
    /// Returns options configured for:
    /// - Fixed record format
    /// - CP037 EBCDIC codepage
    /// - Single-threaded processing
    /// - BLANK WHEN ZERO disabled
    ///
    /// Use the builder methods to customize:
    ///
    /// # Examples
    ///
    /// ```
    /// use copybook_codec::options::{EncodeOptions, Codepage, RecordFormat};
    ///
    /// let opts = EncodeOptions::new()
    ///     .with_codepage(Codepage::CP037)
    ///     .with_format(RecordFormat::Fixed)
    ///     .with_bwz_encode(true)
    ///     .with_coerce_numbers(true)
    ///     .with_threads(4);
    ///
    /// assert_eq!(opts.threads, 4);
    /// assert!(opts.bwz_encode);
    /// assert!(opts.coerce_numbers);
    /// ```
    #[must_use]
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    impl_common_option_builders!();

    /// Enable or disable raw data usage
    #[must_use]
    #[inline]
    pub fn with_use_raw(mut self, use_raw: bool) -> Self {
        self.use_raw = use_raw;
        self
    }

    /// Enable or disable BLANK WHEN ZERO encoding
    #[must_use]
    #[inline]
    pub fn with_bwz_encode(mut self, bwz_encode: bool) -> Self {
        self.bwz_encode = bwz_encode;
        self
    }

    /// Enable or disable number coercion
    #[must_use]
    #[inline]
    pub fn with_coerce_numbers(mut self, coerce_numbers: bool) -> Self {
        self.coerce_numbers = coerce_numbers;
        self
    }

    /// Set the policy for unmappable characters during encoding
    #[must_use]
    #[inline]
    pub fn with_unmappable_policy(mut self, policy: UnmappablePolicy) -> Self {
        self.on_encode_unmappable = policy;
        self
    }

    /// Set explicit zoned decimal encoding format override
    ///
    /// Forces all zoned decimal fields to use the specified encoding format,
    /// overriding any preserved format from decode operations. Use `None` to
    /// disable override and respect preserved formats.
    #[must_use]
    #[inline]
    pub fn with_zoned_encoding_override(
        mut self,
        zoned_encoding_override: Option<ZonedEncodingFormat>,
    ) -> Self {
        self.zoned_encoding_override = zoned_encoding_override;
        self
    }

    /// Convenience method to set explicit zoned encoding format
    ///
    /// Equivalent to `with_zoned_encoding_override(Some(format))`.
    #[must_use]
    #[inline]
    pub fn with_zoned_encoding_format(mut self, format: ZonedEncodingFormat) -> Self {
        self.zoned_encoding_override = Some(format);
        self
    }

    /// Set the line terminator emitted after each record under text framing.
    ///
    /// Decode accepts LF and CRLF regardless; this only governs encode.
    #[must_use]
    #[inline]
    pub fn with_text_terminator(mut self, terminator: TextTerminator) -> Self {
        self.text_terminator = terminator;
        self
    }
}
impl fmt::Display for RecordFormat {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Fixed => write!(f, "fixed"),
            Self::RDW => write!(f, "rdw"),
            Self::Vb => write!(f, "vb"),
            Self::Text => write!(f, "text"),
        }
    }
}

impl fmt::Display for JsonNumberMode {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Lossless => write!(f, "lossless"),
            Self::Native => write!(f, "native"),
        }
    }
}

impl fmt::Display for RawMode {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Off => write!(f, "off"),
            Self::Record => write!(f, "record"),
            Self::Field => write!(f, "field"),
            Self::RecordRDW => write!(f, "record+rdw"),
        }
    }
}

impl fmt::Display for FloatFormat {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::IeeeBigEndian => write!(f, "ieee-be"),
            Self::IbmHex => write!(f, "ibm-hex"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_zoned_encoding_format_is_ascii() {
        assert!(ZonedEncodingFormat::Ascii.is_ascii());
        assert!(!ZonedEncodingFormat::Ebcdic.is_ascii());
        assert!(!ZonedEncodingFormat::Auto.is_ascii());
    }

    #[test]
    fn test_zoned_encoding_format_is_ebcdic() {
        assert!(!ZonedEncodingFormat::Ascii.is_ebcdic());
        assert!(ZonedEncodingFormat::Ebcdic.is_ebcdic());
        assert!(!ZonedEncodingFormat::Auto.is_ebcdic());
    }

    #[test]
    fn test_zoned_encoding_format_is_auto() {
        assert!(!ZonedEncodingFormat::Ascii.is_auto());
        assert!(!ZonedEncodingFormat::Ebcdic.is_auto());
        assert!(ZonedEncodingFormat::Auto.is_auto());
    }

    #[test]
    fn test_zoned_encoding_format_description() {
        assert_eq!(
            ZonedEncodingFormat::Ascii.description(),
            "ASCII digit zones (0x30-0x39)"
        );
        assert_eq!(
            ZonedEncodingFormat::Ebcdic.description(),
            "EBCDIC digit zones (0xF0-0xF9)"
        );
        assert_eq!(
            ZonedEncodingFormat::Auto.description(),
            "Automatic detection based on zone nibbles"
        );
    }

    #[test]
    fn test_zoned_encoding_format_detect_from_byte() {
        // ASCII zone nibble (0x30)
        assert_eq!(
            ZonedEncodingFormat::detect_from_byte(0x35),
            Some(ZonedEncodingFormat::Ascii)
        );
        assert_eq!(
            ZonedEncodingFormat::detect_from_byte(0x30),
            Some(ZonedEncodingFormat::Ascii)
        );
        assert_eq!(
            ZonedEncodingFormat::detect_from_byte(0x39),
            Some(ZonedEncodingFormat::Ascii)
        );

        // EBCDIC zone nibble (0xF0)
        assert_eq!(
            ZonedEncodingFormat::detect_from_byte(0xF5),
            Some(ZonedEncodingFormat::Ebcdic)
        );
        assert_eq!(
            ZonedEncodingFormat::detect_from_byte(0xF0),
            Some(ZonedEncodingFormat::Ebcdic)
        );
        assert_eq!(
            ZonedEncodingFormat::detect_from_byte(0xF9),
            Some(ZonedEncodingFormat::Ebcdic)
        );

        // Invalid zone nibbles (0x00, 0x50)
        assert_eq!(ZonedEncodingFormat::detect_from_byte(0x00), None);
        assert_eq!(ZonedEncodingFormat::detect_from_byte(0x50), None);
        // Note: 0xFF matches EBCDIC_ZONE (0x0F), so it returns Some(Ebcdic)
        assert_eq!(
            ZonedEncodingFormat::detect_from_byte(0xFF),
            Some(ZonedEncodingFormat::Ebcdic)
        );
    }

    #[test]
    fn test_zoned_encoding_format_display() {
        assert_eq!(format!("{}", ZonedEncodingFormat::Ascii), "ascii");
        assert_eq!(format!("{}", ZonedEncodingFormat::Ebcdic), "ebcdic");
        assert_eq!(format!("{}", ZonedEncodingFormat::Auto), "auto");
    }

    #[test]
    fn test_decode_options_default() {
        let options = DecodeOptions::default();
        assert_eq!(options.format, RecordFormat::Fixed);
        assert_eq!(options.codepage, Codepage::CP037);
        assert_eq!(options.json_number_mode, JsonNumberMode::Lossless);
        assert!(!options.emit_filler);
        assert!(!options.emit_meta);
        assert_eq!(options.emit_raw, RawMode::Off);
        assert!(!options.strict_mode);
        assert!(options.max_errors.is_none());
        assert_eq!(options.on_decode_unmappable, UnmappablePolicy::Error);
        assert_eq!(options.threads, 1);
        assert!(!options.preserve_zoned_encoding);
        assert_eq!(options.preferred_zoned_encoding, ZonedEncodingFormat::Auto);
        assert_eq!(options.float_format, FloatFormat::IeeeBigEndian);
    }

    #[test]
    fn test_encode_options_default() {
        let options = EncodeOptions::default();
        assert_eq!(options.format, RecordFormat::Fixed);
        assert_eq!(options.codepage, Codepage::CP037);
        assert_eq!(options.preferred_zoned_encoding, ZonedEncodingFormat::Auto);
        assert!(!options.use_raw);
        assert!(!options.bwz_encode);
        assert!(!options.strict_mode);
        assert_eq!(options.on_encode_unmappable, UnmappablePolicy::Error);
        assert_eq!(options.json_number_mode, JsonNumberMode::Lossless);
        assert_eq!(options.float_format, FloatFormat::IeeeBigEndian);
    }

    #[test]
    fn test_record_format_display() {
        assert_eq!(format!("{}", RecordFormat::Fixed), "fixed");
        assert_eq!(format!("{}", RecordFormat::RDW), "rdw");
    }

    #[test]
    fn test_codepage_display() {
        assert_eq!(format!("{}", Codepage::CP037), "cp037");
        assert_eq!(format!("{}", Codepage::CP273), "cp273");
        assert_eq!(format!("{}", Codepage::CP500), "cp500");
        assert_eq!(format!("{}", Codepage::CP1047), "cp1047");
        assert_eq!(format!("{}", Codepage::CP1140), "cp1140");
    }

    #[test]
    fn test_json_number_mode_display() {
        assert_eq!(format!("{}", JsonNumberMode::Lossless), "lossless");
        assert_eq!(format!("{}", JsonNumberMode::Native), "native");
    }

    #[test]
    fn test_raw_mode_display() {
        assert_eq!(format!("{}", RawMode::Off), "off");
        assert_eq!(format!("{}", RawMode::Record), "record");
        assert_eq!(format!("{}", RawMode::Field), "field");
        assert_eq!(format!("{}", RawMode::RecordRDW), "record+rdw");
    }

    #[test]
    fn test_unmappable_policy_display() {
        assert_eq!(format!("{}", UnmappablePolicy::Error), "error");
        assert_eq!(format!("{}", UnmappablePolicy::Replace), "replace");
        assert_eq!(format!("{}", UnmappablePolicy::Skip), "skip");
    }

    #[test]
    fn test_decode_options_serialization() {
        let options = DecodeOptions {
            format: DEFAULT_RECORD_FORMAT,
            codepage: DEFAULT_CODEPAGE,
            json_number_mode: DEFAULT_JSON_NUMBER_MODE,
            emit_filler: true,
            emit_meta: true,
            emit_raw: RawMode::Record,
            strict_mode: true,
            max_errors: Some(100),
            on_decode_unmappable: UnmappablePolicy::Replace,
            threads: 4,
            preserve_zoned_encoding: true,
            preferred_zoned_encoding: ZonedEncodingFormat::Ebcdic,
            float_format: FloatFormat::IbmHex,
        };

        let serialized = serde_json::to_string(&options).unwrap();
        let deserialized: DecodeOptions = serde_json::from_str(&serialized).unwrap();

        assert_eq!(deserialized.format, RecordFormat::Fixed);
        assert_eq!(deserialized.codepage, Codepage::CP037);
        assert!(deserialized.emit_filler);
        assert!(deserialized.emit_meta);
        assert_eq!(deserialized.emit_raw, RawMode::Record);
        assert!(deserialized.strict_mode);
        assert_eq!(deserialized.max_errors, Some(100));
        assert_eq!(deserialized.on_decode_unmappable, UnmappablePolicy::Replace);
        assert_eq!(deserialized.threads, 4);
        assert!(deserialized.preserve_zoned_encoding);
        assert_eq!(
            deserialized.preferred_zoned_encoding,
            ZonedEncodingFormat::Ebcdic
        );
        assert_eq!(deserialized.float_format, FloatFormat::IbmHex);
    }

    #[test]
    fn test_framing_strict_union_semantics() {
        // Broad strict mode alone still implies strict framing.
        let legacy_strict = ExecutionPolicy::direct(true);
        assert!(legacy_strict.framing_strict(true));
        assert!(!ExecutionPolicy::direct(false).framing_strict(false));

        // Reserved-bytes enforcement without full strict mode: framing is
        // strict (reserved violations fail) while record errors stay lenient.
        let reserved_only = ExecutionPolicy::reviewed(true, MAX_POLICY_RECORD_LENGTH).unwrap();
        assert!(reserved_only.reserved_strict());
        assert!(reserved_only.framing_strict(false));
    }

    #[test]
    fn test_decode_options_deserialize_legacy_reserved_flag_ignored() {
        // Documents written while the accidental field existed keep parsing:
        // the unknown key is ignored and decoding stays lenient.
        let mut value = serde_json::to_value(DecodeOptions::default()).unwrap();
        value.as_object_mut().unwrap().insert(
            "strict_reserved_bytes".to_string(),
            serde_json::Value::Bool(true),
        );
        let deserialized: DecodeOptions = serde_json::from_value(value).unwrap();
        assert!(!deserialized.strict_mode);
    }

    #[test]
    fn test_decode_options_deserialize_missing_float_format_defaults() {
        let options = DecodeOptions::default();
        let mut value = serde_json::to_value(options).unwrap();
        value.as_object_mut().unwrap().remove("float_format");
        let deserialized: DecodeOptions = serde_json::from_value(value).unwrap();
        assert_eq!(deserialized.float_format, FloatFormat::IeeeBigEndian);
    }

    #[test]
    fn test_encode_options_deserialize_missing_float_format_defaults() {
        let options = EncodeOptions::default();
        let mut value = serde_json::to_value(options).unwrap();
        value.as_object_mut().unwrap().remove("float_format");
        let deserialized: EncodeOptions = serde_json::from_value(value).unwrap();
        assert_eq!(deserialized.float_format, FloatFormat::IeeeBigEndian);
    }
}
