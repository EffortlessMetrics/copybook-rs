// SPDX-License-Identifier: AGPL-3.0-or-later
//! Framing must not depend on how the input happens to be chunked.
//!
//! Every stream here is assembled byte by byte from the wire definition
//! (big-endian length, two reserved bytes, payload), never with the crate's
//! writers, so the expectations are independent of the code under test.

#![allow(clippy::expect_used, clippy::unwrap_used)]

use copybook_error::ErrorCode;
use copybook_rdw::{RDWRecordReader, VbBlockReader};
use std::collections::VecDeque;
use std::io::{self, Cursor, Read};

/// Bytes of the reader's internal buffer: 65,535 payload + 4 header.
const READER_BUFFER: usize = 65_539;

/// One record in wire form, with a payload that identifies its position.
fn frame(index: usize, payload_len: usize) -> Vec<u8> {
    let mut wire = vec![
        u8::try_from(payload_len >> 8).unwrap(),
        u8::try_from(payload_len & 0xFF).unwrap(),
        0,
        0,
    ];
    wire.extend((0..payload_len).map(|at| u8::try_from((index * 7 + at) % 251).unwrap()));
    wire
}

fn stream(lengths: &[usize]) -> Vec<u8> {
    lengths
        .iter()
        .enumerate()
        .flat_map(|(index, len)| frame(index, *len))
        .collect()
}

fn assert_reads_back(input: impl Read, lengths: &[usize], strict: bool) {
    let mut reader = RDWRecordReader::new(input, strict);
    for (index, len) in lengths.iter().enumerate() {
        let record = reader.read_record().expect("record of a valid stream");
        assert!(record.is_some(), "stream ended early at record {index}");
        let record = record.unwrap();
        let expected = frame(index, *len);
        assert_eq!(record.header[..], expected[..4], "header {index}");
        assert_eq!(record.payload[..], expected[4..], "payload {index}");
    }
    assert!(reader.read_record().unwrap().is_none());
    assert_eq!(reader.record_count(), lengths.len() as u64);
}

/// Returns at most `chunk` bytes per call and interrupts every other call.
struct Dribble {
    bytes: Cursor<Vec<u8>>,
    chunk: usize,
    interrupt: bool,
}

impl Dribble {
    fn new(bytes: Vec<u8>, chunk: usize) -> Self {
        Self {
            bytes: Cursor::new(bytes),
            chunk,
            interrupt: false,
        }
    }
}

impl Read for Dribble {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        self.interrupt = !self.interrupt;
        if self.interrupt {
            return Err(io::ErrorKind::Interrupted.into());
        }
        let want = buf.len().min(self.chunk);
        self.bytes.read(&mut buf[..want])
    }
}

#[test]
fn uniform_streams_over_200_kb_read_back_in_full() {
    for payload_len in [1, 7, 10, 12, 60, 80, 100, 32_756, 65_535] {
        let lengths = vec![payload_len; 210_000 / (payload_len + 4) + 1];
        for strict in [false, true] {
            assert_reads_back(Cursor::new(stream(&lengths)), &lengths, strict);
        }
    }
}

#[test]
fn mixed_and_empty_records_over_200_kb_read_back_in_full() {
    let lengths: Vec<usize> = (0..3_000).map(|index| (index * 37) % 211).collect();
    let bytes = stream(&lengths);
    assert!(bytes.len() > 200_000);
    assert_reads_back(Cursor::new(bytes), &lengths, false);
}

#[test]
fn next_header_may_straddle_the_reader_buffer_at_every_offset() {
    // Leave 0..=6 bytes of the second frame in the first buffer fill.
    for left in 0..=6 {
        let lengths = [READER_BUFFER - left - 4, 9, 9];
        for strict in [false, true] {
            assert_reads_back(Cursor::new(stream(&lengths)), &lengths, strict);
        }
    }
}

#[test]
fn short_and_interrupted_reads_are_not_end_of_file() {
    let lengths = [5, 0, 300, 1, 40];
    for chunk in [1, 2, 3, 5] {
        for strict in [false, true] {
            assert_reads_back(Dribble::new(stream(&lengths), chunk), &lengths, strict);
        }
    }
}

#[test]
fn vb_blocks_survive_short_and_interrupted_reads() {
    // One block: BDW 0x000D, one record with LL 0x0009 and payload "HELLO".
    let bytes = b"\x00\x0D\x00\x00\x00\x09\x00\x00HELLO".to_vec();
    for chunk in [1, 2, 3] {
        let mut reader = VbBlockReader::new(Dribble::new(bytes.clone(), chunk), true);
        assert_eq!(reader.read_record().unwrap().unwrap().payload, b"HELLO");
        assert!(reader.read_record().unwrap().is_none());
    }
}

#[test]
fn truncated_trailing_header_is_underflow_in_both_modes() {
    for tail in 1..=3 {
        for strict in [false, true] {
            let mut bytes = b"\x00\x03\x00\x00abc".to_vec();
            bytes.extend_from_slice(&[0x00, 0x03, 0x00][..tail]);
            let mut reader = RDWRecordReader::new(Cursor::new(bytes), strict);
            assert_eq!(reader.read_record().unwrap().unwrap().payload, b"abc");
            let error = reader.read_record().expect_err("truncated header");
            assert_eq!(error.code, ErrorCode::CBKF221_RDW_UNDERFLOW);
            assert_eq!(error.context.unwrap().record_index, Some(2));
            // The tail is consumed, so a caller that continues still stops.
            assert!(reader.read_record().unwrap().is_none());
        }
    }
}

#[test]
fn truncated_payload_past_the_first_buffer_keeps_code_and_counts() {
    let mut bytes = stream(&[100; 1_000]);
    bytes.extend_from_slice(b"\x00\x64\x00\x00tail");
    let mut reader = RDWRecordReader::new(Cursor::new(bytes), false);
    for _ in 0..1_000 {
        assert!(reader.read_record().unwrap().is_some());
    }
    let error = reader.read_record().expect_err("truncated payload");
    assert_eq!(error.code, ErrorCode::CBKF102_RECORD_LENGTH_INVALID);
    assert!(error.message.contains("expected 100 bytes (have 4)"));
    assert_eq!(error.context.unwrap().record_index, Some(1_001));
}

/// Fails with a real I/O error once the scripted bytes run out.
struct FailsAfter(VecDeque<u8>);

impl Read for FailsAfter {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if self.0.is_empty() {
            return Err(io::Error::other("device gone"));
        }
        self.0.read(buf)
    }
}

#[test]
fn io_failures_are_read_errors_not_truncation() {
    for bytes in [&b""[..], b"\x00\x05", b"\x00\x05\x00\x00he"] {
        let input = FailsAfter(bytes.iter().copied().collect());
        let error = RDWRecordReader::new(input, false)
            .read_record()
            .expect_err("device failure");
        assert_eq!(error.code, ErrorCode::CBKR201_RDW_READ_ERROR);
        assert!(error.message.contains("device gone"));
    }
}

#[test]
fn lengths_that_look_like_ascii_digits_are_valid_when_the_payload_is_there() {
    // 0x3030 = 12,336 through 0x3939 = 14,649.
    for payload_len in [0x3030, 0x3132, 0x3939] {
        for strict in [false, true] {
            assert_reads_back(
                Cursor::new(stream(&[payload_len, 3])),
                &[payload_len, 3],
                strict,
            );
        }
    }
}

#[test]
fn ascii_digit_lengths_stay_fatal_when_the_stream_contradicts_them() {
    // Digits in the reserved bytes too: a text header, even though 12,336
    // payload bytes happen to follow.
    let mut text_header = b"0010".to_vec();
    text_header.resize(4 + 0x3030, b'A');
    // Binary reserved bytes, but nowhere near 12,594 payload bytes.
    let short = b"12\x00\x00HELLO".to_vec();
    for bytes in [text_header, short] {
        let error = RDWRecordReader::new(Cursor::new(bytes), false)
            .read_record()
            .expect_err("ASCII-corrupted header");
        assert_eq!(error.code, ErrorCode::CBKF104_RDW_SUSPECT_ASCII);
    }
}

#[test]
fn unbuffered_reader_takes_only_its_own_record() {
    let mut input = Cursor::new(b"\x00\x03\x00\x00abc\x00\x02\x00\x00de".to_vec());
    let record = RDWRecordReader::unbuffered(&mut input, true)
        .read_record()
        .unwrap()
        .unwrap();
    assert_eq!(record.payload, b"abc");
    assert_eq!(input.position(), 7);
}

/// Two records whose nested RDW control bytes mark the first and last segment
/// of one spanned record: block of 4 + 7 + 7 = 18 (0x12) bytes.
const SPANNED: &[u8] = b"\x00\x12\x00\x00\x00\x07\x01\x00abc\x00\x07\x02\x00def";

#[test]
fn strict_vb_rejects_nonzero_nested_rdw_reserved_bytes() {
    let error = VbBlockReader::new(Cursor::new(SPANNED), true)
        .read_record()
        .expect_err("strict nested reserved bytes");
    assert_eq!(error.code, ErrorCode::CBKR211_RDW_RESERVED_NONZERO);
    let context = error.context.unwrap();
    assert_eq!(context.record_index, Some(1));
    // BDW at 0..4, nested RDW at 4..8, its reserved bytes at 6.
    assert_eq!(context.byte_offset, Some(6));
}

#[test]
fn lenient_vb_keeps_nonzero_nested_rdw_reserved_bytes_visible() {
    let mut reader = VbBlockReader::new(Cursor::new(SPANNED), false);
    let first = reader.read_record().unwrap().unwrap();
    assert_eq!(
        (first.rdw_reserved, &first.payload[..]),
        (0x0100, &b"abc"[..])
    );
    let second = reader.read_record().unwrap().unwrap();
    assert_eq!(
        (second.rdw_reserved, &second.payload[..]),
        (0x0200, &b"def"[..])
    );
    assert!(reader.read_record().unwrap().is_none());
}
