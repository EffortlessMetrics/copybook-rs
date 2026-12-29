// SPDX-License-Identifier: AGPL-3.0-or-later
#![allow(clippy::unwrap_used, clippy::expect_used)]
//! Governed corpus proofs for independent multi-block VB framing (#1013).
//!
//! Fixtures live under `fixtures/corpus/` with manifest metadata; wire bytes
//! for the positive independent stream are hand-framed, not copybook-cli output.

use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, RecordFormat, decode_file_to_jsonl,
    encode_jsonl_to_file,
};
use copybook_core::{ErrorCode, parse_copybook};
use serde_json::Value;
use std::io::Cursor;

const INDEPENDENT_VB: &[u8] = include_bytes!("../../../fixtures/corpus/vb_multi_independent.bin");
const VARIED_TWO_BLOCKS: &[u8] =
    include_bytes!("../../../fixtures/corpus/vb_varied_two_blocks.bin");
const TRUNCATED_BDW: &[u8] = include_bytes!("../../../fixtures/corpus/vb_truncated_bdw.bin");
const RDW_BEYOND_BLOCK: &[u8] = include_bytes!("../../../fixtures/corpus/vb_rdw_beyond_block.bin");

fn vb_decode_options(strict: bool, threads: usize) -> DecodeOptions {
    DecodeOptions {
        threads,
        ..DecodeOptions::new()
            .with_format(RecordFormat::Vb)
            .with_codepage(Codepage::ASCII)
            .with_strict_mode(strict)
    }
}

fn vary_schema() -> copybook_core::Schema {
    parse_copybook(include_str!("../../../fixtures/corpus/vary.cpy")).unwrap()
}

fn decode_lines(input: &[u8], options: &DecodeOptions) -> Vec<Value> {
    let mut output = Vec::new();
    decode_file_to_jsonl(&vary_schema(), Cursor::new(input), &mut output, options)
        .expect("decode should succeed for supported corpus inputs");
    String::from_utf8(output)
        .expect("UTF-8 JSONL")
        .lines()
        .map(|line| serde_json::from_str(line).expect("JSON line"))
        .collect()
}

#[test]
fn corpus_vb_independent_multi_block_decodes_three_records_in_order() {
    let summary = decode_file_to_jsonl(
        &vary_schema(),
        Cursor::new(INDEPENDENT_VB),
        &mut Vec::new(),
        &vb_decode_options(false, 0),
    )
    .expect("independent multi-block corpus must decode");
    assert_eq!(summary.records_processed, 3);
    let values = decode_lines(INDEPENDENT_VB, &vb_decode_options(false, 0));
    assert_eq!(
        values
            .iter()
            .map(|v| v["V-FIELD"].as_str().unwrap())
            .collect::<Vec<_>>(),
        ["ABCDEF", "GHIJKL", "MNOPQR"]
    );
}

#[test]
fn corpus_vb_independent_parallel_matches_sequential() {
    let mut sequential = Vec::new();
    decode_file_to_jsonl(
        &vary_schema(),
        Cursor::new(INDEPENDENT_VB),
        &mut sequential,
        &vb_decode_options(false, 0),
    )
    .expect("sequential decode");
    let mut parallel = Vec::new();
    decode_file_to_jsonl(
        &vary_schema(),
        Cursor::new(INDEPENDENT_VB),
        &mut parallel,
        &vb_decode_options(false, 4),
    )
    .expect("parallel decode");
    assert_eq!(parallel, sequential);
}

#[test]
fn corpus_vb_varied_external_prefix_matches_golden() {
    let golden = include_str!("../../../fixtures/corpus/vb_varied_two_blocks.golden.jsonl");
    let mut output = Vec::new();
    let summary = decode_file_to_jsonl(
        &vary_schema(),
        Cursor::new(VARIED_TWO_BLOCKS),
        &mut output,
        &vb_decode_options(true, 0),
    )
    .expect_err("short second record must surface CBKF221 before success");
    assert_eq!(summary.code, ErrorCode::CBKF221_RDW_UNDERFLOW);
    let decoded = String::from_utf8(output).expect("UTF-8");
    assert_eq!(
        decoded.trim_end(),
        golden.trim_end(),
        "golden captures only the supported prefix record"
    );
    assert!(
        decoded.ends_with('\n'),
        "partial success still terminates the JSONL line"
    );
}

#[test]
fn corpus_vb_truncated_bdw_is_cbkf223() {
    let error = decode_file_to_jsonl(
        &vary_schema(),
        Cursor::new(TRUNCATED_BDW),
        &mut Vec::new(),
        &vb_decode_options(true, 0),
    )
    .expect_err("truncated block must fail closed");
    assert_eq!(error.code, ErrorCode::CBKF223_BDW_UNDERFLOW);
}

#[test]
fn corpus_vb_rdw_beyond_block_is_cbkf224() {
    let error = decode_file_to_jsonl(
        &vary_schema(),
        Cursor::new(RDW_BEYOND_BLOCK),
        &mut Vec::new(),
        &vb_decode_options(true, 0),
    )
    .expect_err("escaping RDW must fail closed");
    assert_eq!(error.code, ErrorCode::CBKF224_RDW_BEYOND_BLOCK);
}

#[test]
fn corpus_vb_encode_emits_multiple_bdw_blocks() {
    let schema = parse_copybook("01 SIMPLE-RECORD PIC X(5).").unwrap();
    let jsonl = "{\"SIMPLE-RECORD\": \"HELLO\"}\n\
                 {\"SIMPLE-RECORD\": \"WORLD\"}\n\
                 {\"SIMPLE-RECORD\": \"AGAIN\"}\n";
    let mut binary = Vec::new();
    let summary = encode_jsonl_to_file(
        &schema,
        Cursor::new(jsonl.as_bytes()),
        &mut binary,
        &EncodeOptions {
            format: RecordFormat::Vb,
            codepage: Codepage::ASCII,
            strict_mode: true,
            ..EncodeOptions::default()
        },
    )
    .expect("VB encode should succeed");
    assert_eq!(summary.records_processed, 3);

    let mut offset = 0usize;
    let mut bdw_blocks = 0usize;
    while offset + 4 <= binary.len() {
        let header = &binary[offset..offset + 4];
        let block_len = usize::from(u16::from_be_bytes([header[0], header[1]]));
        assert!(
            block_len >= 4,
            "BDW length must include its header, got {block_len}"
        );
        assert_eq!([header[2], header[3]], [0, 0], "reserved BDW bytes");
        bdw_blocks += 1;
        offset += block_len;
    }
    assert_eq!(
        offset,
        binary.len(),
        "encoded stream must end on a block boundary"
    );
    assert_eq!(
        bdw_blocks, 3,
        "multi-block writer witness must emit three distinct BDW blocks"
    );
}
