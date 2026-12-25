// SPDX-License-Identifier: AGPL-3.0-or-later
//! Regressions for text framing at read-buffer edges and for COMP-1/COMP-2
//! binary -> JSON -> binary fidelity.
//!
//! The float expectations are the input bytes themselves: an IEEE big-endian
//! field must come back bit for bit, so no expected value depends on codec
//! code.

#![allow(clippy::unwrap_used, clippy::expect_used)]

use copybook_codec::file::text::{read_text_record, read_text_record_unbuffered};
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, ExecutionPolicy, FloatFormat, RecordFormat,
    RecordIterator, decode_file_to_jsonl, decode_file_to_jsonl_with_policy, encode_jsonl_to_file,
};
use copybook_core::{ErrorCode, parse_copybook};
use std::io::{BufReader, Cursor, Read};

const LINE_COPYBOOK: &str = "       01  REC PIC X(9).\n";
const LINE_LRECL: usize = 9;

fn text_options() -> DecodeOptions {
    DecodeOptions::default()
        .with_format(RecordFormat::Text)
        .with_codepage(Codepage::ASCII)
}

/// Read every line of `bytes` through a `capacity`-byte read buffer.
fn buffered_lines(
    bytes: &[u8],
    capacity: usize,
    lrecl: usize,
    bound: Option<u64>,
) -> copybook_core::Result<Vec<Vec<u8>>> {
    let mut reader = BufReader::with_capacity(capacity, bytes);
    let mut scratch = Vec::new();
    let mut lines = Vec::new();
    while let Some(line) =
        read_text_record(&mut reader, &mut scratch, lrecl, bound, lines.len() as u64)?
    {
        lines.push(line);
    }
    Ok(lines)
}

#[test]
fn crlf_split_across_any_read_buffer_is_not_payload() {
    let bytes = b"ABCDEFGHI\r\nabcdefghi\r\n123456789\r\n";
    let expected = [
        b"ABCDEFGHI".to_vec(),
        b"abcdefghi".to_vec(),
        b"123456789".to_vec(),
    ];
    for capacity in 1..=bytes.len() {
        let lines = buffered_lines(bytes, capacity, LINE_LRECL, Some(9)).unwrap();
        assert_eq!(lines, expected, "read buffer of {capacity} bytes");
    }
}

#[test]
fn unbuffered_crlf_at_the_bound_is_not_payload() {
    let mut stream = Cursor::new(b"ABCDEFGHI\r\nabcdefghi\r\n");
    let mut scratch = Vec::new();
    for expected in [Some(&b"ABCDEFGHI"[..]), Some(&b"abcdefghi"[..]), None] {
        let line =
            read_text_record_unbuffered(&mut stream, &mut scratch, LINE_LRECL, Some(9), 0).unwrap();
        assert_eq!(line.as_deref(), expected);
    }
}

/// A CR that no LF follows is payload, so it does count against the bound.
#[test]
fn cr_that_is_payload_still_counts_against_the_bound() {
    for bytes in [&b"ABCDEFGHI\r"[..], b"ABCDEFGHI\rX\n", b"ABCDEFGHI\r\r\n"] {
        for capacity in 1..=bytes.len() {
            let error = buffered_lines(bytes, capacity, LINE_LRECL, Some(9)).unwrap_err();
            assert_eq!(error.code, ErrorCode::CBKF226_RECORD_BOUND_EXCEEDED);
        }
        let error = read_text_record_unbuffered(
            &mut Cursor::new(bytes),
            &mut Vec::new(),
            LINE_LRECL,
            Some(9),
            0,
        )
        .unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKF226_RECORD_BOUND_EXCEEDED);
    }
}

/// End to end through the real 8 KiB buffer: with 11-byte lines, the CR of
/// line 2979 is byte 32768, the last byte of the fourth 8192-byte read.
#[test]
fn reviewed_decode_accepts_crlf_across_the_8k_read_buffer() {
    let schema = parse_copybook(LINE_COPYBOOK).unwrap();
    let policy = ExecutionPolicy::reviewed(false, 9).unwrap();
    let input = b"ABCDEFGHI\r\n".repeat(4000);
    assert_eq!(input[4 * 8192 - 1], b'\r');

    let mut output = Vec::new();
    let summary =
        decode_file_to_jsonl_with_policy(&schema, &input[..], &mut output, &text_options(), policy)
            .unwrap();
    assert_eq!(summary.records_processed, 4000);

    let iterated =
        RecordIterator::with_policy(Cursor::new(&input), &schema, &text_options(), policy)
            .unwrap()
            .collect::<copybook_core::Result<Vec<_>>>()
            .unwrap();
    assert_eq!(iterated.len(), 4000);
}

/// A file with no newline must not be held in memory: only the layout width
/// is kept, while the diagnostic still names the full line length.
#[test]
fn overlong_line_is_counted_but_not_stored() {
    const LENGTH: u64 = 8 * 1024 * 1024;

    let mut scratch = Vec::new();
    let mut reader = BufReader::new(std::io::repeat(b'A').take(LENGTH));
    let error = read_text_record(&mut reader, &mut scratch, LINE_LRECL, None, 0).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKR101_FIXED_RECORD_ERROR);
    assert!(
        error.message.contains("8388608 bytes, expected 9"),
        "{error}"
    );
    assert!(
        scratch.capacity() < 1024,
        "kept {} bytes of an overlong line",
        scratch.capacity()
    );
}

/// Deterministic bit patterns (`SplitMix64`), so failures reproduce.
fn bit_patterns(count: usize) -> impl Iterator<Item = u64> {
    let mut state = 0x0090_0B12_u64;
    std::iter::repeat_with(move || {
        state = state.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut mixed = state;
        mixed = (mixed ^ (mixed >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        mixed = (mixed ^ (mixed >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        mixed ^ (mixed >> 31)
    })
    .take(count)
}

/// Decode fixed records to JSONL text and encode that text back.
fn file_round_trip(copybook: &str, input: &[u8]) -> Vec<u8> {
    let schema = parse_copybook(copybook).unwrap();
    let decode = DecodeOptions::default()
        .with_format(RecordFormat::Fixed)
        .with_float_format(FloatFormat::IeeeBigEndian);
    let encode = EncodeOptions::default()
        .with_format(RecordFormat::Fixed)
        .with_float_format(FloatFormat::IeeeBigEndian);
    let mut jsonl = Vec::new();
    decode_file_to_jsonl(&schema, input, &mut jsonl, &decode).unwrap();
    let mut output = Vec::new();
    let summary = encode_jsonl_to_file(&schema, &jsonl[..], &mut output, &encode).unwrap();
    assert!(!summary.has_errors(), "every record encodes: {summary:?}");
    output
}

#[test]
fn comp2_file_round_trip_is_bit_exact() {
    // Audited one-ULP case, then the edges: signed zero, smallest and largest
    // subnormal, smallest normal, and both extremes.
    let mut input = [
        0xf5b1_6522_4a58_b791_u64,
        0x8000_0000_0000_0000,
        0x0000_0000_0000_0001,
        0x000f_ffff_ffff_ffff,
        0x0010_0000_0000_0000,
        0x7fef_ffff_ffff_ffff,
        0xffef_ffff_ffff_ffff,
    ]
    .map(u64::to_be_bytes)
    .concat();
    // An all-ones exponent is NaN or infinity, which JSON carries as null.
    for bits in bit_patterns(20_000).filter(|bits| bits >> 52 & 0x7ff != 0x7ff) {
        input.extend_from_slice(&bits.to_be_bytes());
    }

    let output = file_round_trip("       01  D COMP-2.\n", &input);
    assert_same_words::<8>(&input, &output);
}

#[test]
fn comp1_file_round_trip_is_bit_exact() {
    // f32::MAX and f32::MIN used to fail with CBKE531 (parsed one ULP high).
    let mut input = [
        0x7f7f_ffff_u32,
        0xff7f_ffff,
        0x8000_0000,
        0x0000_0001,
        0x007f_ffff,
        0x0080_0000,
    ]
    .map(u32::to_be_bytes)
    .concat();
    for bits in bit_patterns(20_000)
        .map(|bits| u32::try_from(bits >> 32).unwrap())
        .filter(|bits| bits >> 23 & 0xff != 0xff)
    {
        input.extend_from_slice(&bits.to_be_bytes());
    }

    let output = file_round_trip("       01  F COMP-1.\n", &input);
    assert_same_words::<4>(&input, &output);
}

/// Compare word by word so a failure names one field, not 160 KB.
fn assert_same_words<const N: usize>(input: &[u8], output: &[u8]) {
    assert_eq!(input.len(), output.len());
    for (index, (before, after)) in input
        .as_chunks::<N>()
        .0
        .iter()
        .zip(output.as_chunks::<N>().0)
        .enumerate()
    {
        assert_eq!(before, after, "word {index} changed");
    }
}
