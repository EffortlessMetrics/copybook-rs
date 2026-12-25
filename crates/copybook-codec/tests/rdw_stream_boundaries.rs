// SPDX-License-Identifier: AGPL-3.0-or-later
//! Bulk decode, the record iterator, and single-record dispatch must agree on
//! RDW streams larger than the framing reader's internal buffer.

#![allow(clippy::expect_used, clippy::unwrap_used)]

use copybook_codec::{
    Codepage, DecodeOptions, RecordFormat, RecordIterator, decode_file_to_jsonl,
    record::{read_rdw_record, read_record},
};
use copybook_core::{Schema, parse_copybook};
use copybook_error::ErrorCode;
use std::io::Cursor;

fn schema(width: usize) -> Schema {
    parse_copybook(&format!(
        "       01 REC.\n          05 SEQ PIC X(6).\n          05 PAD PIC X({}).\n",
        width - 6
    ))
    .unwrap()
}

fn options(threads: usize) -> DecodeOptions {
    DecodeOptions::new()
        .with_format(RecordFormat::RDW)
        .with_codepage(Codepage::ASCII)
        .with_threads(threads)
}

/// Hand-framed records: `00 LL 00 00`, a six-digit sequence, then padding.
fn stream(width: u8, count: usize) -> Vec<u8> {
    (0..count)
        .flat_map(|index| {
            let mut wire = vec![0, width, 0, 0];
            wire.extend_from_slice(format!("{index:06}").as_bytes());
            wire.resize(4 + usize::from(width), b'x');
            wire
        })
        .collect()
}

#[test]
fn decode_and_iterator_return_every_record_past_64_kib() {
    // 60 leaves whole frames at the buffer edge, 12 and 80 split headers and
    // payloads across it.
    for width in [12_u8, 60, 80, 100] {
        let count = 210_000 / (usize::from(width) + 4) + 1;
        let schema = schema(usize::from(width));
        let data = stream(width, count);
        for threads in [1, 4] {
            let mut output = Vec::new();
            let summary =
                decode_file_to_jsonl(&schema, Cursor::new(&data), &mut output, &options(threads))
                    .unwrap();
            assert_eq!(summary.records_processed, count as u64);
            assert_eq!(summary.records_with_errors, 0);
            let text = String::from_utf8(output).unwrap();
            assert_eq!(text.lines().count(), count);
            for (index, line) in text.lines().enumerate() {
                assert!(line.contains(&format!("\"{index:06}\"")), "record {index}");
            }
        }
        let iterated = RecordIterator::new(Cursor::new(&data), &schema, &options(1))
            .unwrap()
            .filter(Result::is_ok)
            .count();
        assert_eq!(iterated, count);
    }
}

#[test]
fn truncated_trailing_header_fails_decode_at_every_thread_count() {
    let mut data = stream(12, 3);
    data.extend_from_slice(&[0x00, 0x0C, 0x00]);
    for threads in [1, 4] {
        let error = decode_file_to_jsonl(
            &schema(12),
            Cursor::new(&data),
            Vec::new(),
            &options(threads),
        )
        .expect_err("truncated header");
        assert_eq!(error.code, ErrorCode::CBKF221_RDW_UNDERFLOW);
    }
}

#[test]
fn single_record_reads_leave_the_next_record_in_the_stream() {
    let data = stream(12, 3);
    let mut input = Cursor::new(&data);
    for index in 0..3 {
        let record = read_rdw_record(&mut input, true).unwrap().unwrap();
        assert_eq!(record.payload[..6], *format!("{index:06}").as_bytes());
    }
    assert!(read_rdw_record(&mut input, true).unwrap().is_none());

    let mut input = Cursor::new(&data);
    for index in 0..3 {
        let payload = read_record(&mut input, RecordFormat::RDW, None)
            .unwrap()
            .unwrap();
        assert_eq!(payload[..6], *format!("{index:06}").as_bytes());
    }
    assert!(
        read_record(&mut input, RecordFormat::RDW, None)
            .unwrap()
            .is_none()
    );
}
