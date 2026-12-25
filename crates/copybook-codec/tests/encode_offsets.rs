// SPDX-License-Identifier: AGPL-3.0-or-later
//! Encoded fields must land at the offsets the resolved layout assigns.
//!
//! Expected bytes are written out by hand from the COBOL alignment and
//! REDEFINES rules; none are produced by the encoder or decoder under test.

#![allow(clippy::unwrap_used, clippy::expect_used)]

use base64::Engine as _;
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, RawMode, RecordFormat, decode_file_to_jsonl,
    decode_record, encode_record,
};
use copybook_core::{Schema, parse_copybook, project_schema};
use serde_json::{Value, json};

fn encode_options(format: RecordFormat) -> EncodeOptions {
    EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(format)
}

fn decode_options(format: RecordFormat) -> DecodeOptions {
    DecodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(format)
}

fn encode_fixed(schema: &Schema, fields: &Value) -> Vec<u8> {
    encode_record(
        schema,
        &json!({ "fields": fields }),
        &encode_options(RecordFormat::Fixed),
    )
    .unwrap()
}

/// `record` must encode from `fields`, and must survive decode then encode.
fn assert_fixed_record(copybook: &str, fields: &Value, record: &[u8]) {
    let schema = parse_copybook(copybook).unwrap();
    assert_eq!(encode_fixed(&schema, fields), record);

    let decoded = decode_record(&schema, record, &decode_options(RecordFormat::Fixed)).unwrap();
    assert_eq!(encode_fixed(&schema, &decoded["fields"]), record);
}

fn select(copybook: &str, selections: &[&str]) -> Schema {
    let selections: Vec<String> = selections.iter().map(ToString::to_string).collect();
    project_schema(&parse_copybook(copybook).unwrap(), &selections).unwrap()
}

#[test]
fn sync_slack_is_kept_before_binary_field() {
    assert_fixed_record(
        "01 REC.\n 05 A PIC X.\n 05 B PIC S9(8) COMP SYNC.\n 05 C PIC X(3).",
        &json!({ "A": "a", "B": 1, "C": "xyz" }),
        b"a\0\0\0\x00\x00\x00\x01xyz",
    );
}

#[test]
fn sync_slack_is_kept_inside_nested_group() {
    // G starts at 1, so its first child B needs one slack byte.
    assert_fixed_record(
        "01 REC.\n 05 A PIC X.\n 05 G.\n 10 B PIC S9(4) COMP SYNC.\n 10 C PIC X.\n 05 D PIC X(2).",
        &json!({ "A": "a", "G": { "B": 258, "C": "c" }, "D": "dd" }),
        b"a\0\x01\x02cdd",
    );
}

#[test]
fn sync_slack_is_kept_in_every_occurs_element() {
    // Each four-byte element is A, one slack byte, then B.
    assert_fixed_record(
        "01 REC.\n 05 H PIC X(2).\n 05 T OCCURS 3 TIMES.\n 10 A PIC X.\n 10 B PIC S9(4) COMP SYNC.\n 05 Z PIC X.",
        &json!({
            "H": "hh",
            "T": [{ "A": "a", "B": 1 }, { "A": "b", "B": 2 }, { "A": "c", "B": 3 }],
            "Z": "z"
        }),
        b"hha\0\x00\x01b\0\x00\x02c\0\x00\x03z",
    );
}

#[test]
fn sync_slack_is_kept_in_short_odo_rdw_record() {
    // N, P, Q fill 0..3, one slack byte aligns M to 4, and T starts at 6.
    // The record carries one of three elements.
    let schema = parse_copybook(
        "01 REC.\n 05 N PIC 9.\n 05 P PIC X.\n 05 Q PIC X.\n 05 M PIC S9(4) COMP SYNC.\n 05 T OCCURS 0 TO 3 TIMES DEPENDING ON N.\n 10 B PIC S9(4) COMP SYNC.\n 10 C PIC X(2).",
    )
    .unwrap();
    let encoded = encode_record(
        &schema,
        &json!({ "fields": {
            "N": "1", "P": "p", "Q": "q", "M": 5, "T": [{ "B": 7, "C": "cc" }]
        }}),
        &encode_options(RecordFormat::RDW),
    )
    .unwrap();
    assert_eq!(encoded, b"\x00\x0a\x00\x001pq\0\x00\x05\x00\x07cc");
}

#[test]
fn projected_fields_keep_their_unprojected_offsets() {
    let copybook = "01 REC.\n 05 A PIC X(3).\n 05 B PIC X(3).\n 05 C PIC X(3).";
    let fields = json!({ "A": "aaa", "B": "bbb", "C": "ccc" });

    assert_eq!(
        encode_fixed(&select(copybook, &["C"]), &fields),
        b"\0\0\0\0\0\0ccc"
    );
    assert_eq!(
        encode_fixed(&select(copybook, &["A", "C"]), &fields),
        b"aaa\0\0\0ccc"
    );
}

#[test]
fn projected_occurs_children_keep_their_element_offsets() {
    let copybook = "01 REC.\n 05 H PIC X(2).\n 05 G.\n 10 T OCCURS 2 TIMES.\n 15 A PIC X.\n 15 I OCCURS 2 TIMES.\n 20 P PIC X.\n 20 Q PIC 9.\n 05 Z PIC X.";
    let schema = select(copybook, &["Q", "Z"]);
    let fields = json!({
        "G": { "T": [
            { "I": [{ "Q": "1" }, { "Q": "2" }] },
            { "I": [{ "Q": "3" }, { "Q": "4" }] }
        ]},
        "Z": "z"
    });
    // H(2), then per T element: A, P, Q, P, Q.
    assert_eq!(
        encode_fixed(&schema, &fields),
        b"\0\0\0\x001\x002\0\x003\x004z"
    );
}

/// Decode one RDW payload with its frame captured, optionally edit it, and
/// encode it again with raw replay enabled.
fn replay_rdw(copybook: &str, payload: &[u8], edit: impl FnOnce(&mut Value)) -> Vec<u8> {
    let schema = parse_copybook(copybook).unwrap();
    let mut output = Vec::new();
    decode_file_to_jsonl(
        &schema,
        rdw(payload).as_slice(),
        &mut output,
        &decode_options(RecordFormat::RDW).with_emit_raw(RawMode::RecordRDW),
    )
    .unwrap();
    let mut record: Value = serde_json::from_slice(&output).unwrap();
    assert_eq!(
        record["raw_b64"],
        base64::engine::general_purpose::STANDARD.encode(rdw(payload))
    );
    edit(&mut record);
    encode_record(
        &schema,
        &record,
        &encode_options(RecordFormat::RDW).with_use_raw(true),
    )
    .unwrap()
}

fn rdw(payload: &[u8]) -> Vec<u8> {
    let length = u16::try_from(payload.len()).unwrap();
    let mut frame = length.to_be_bytes().to_vec();
    frame.extend_from_slice(&[0, 0]);
    frame.extend_from_slice(payload);
    frame
}

const REDEFINES_IN_OCCURS: &str =
    "01 REC.\n 05 T OCCURS 2 TIMES.\n 10 A PIC X(4).\n 10 B REDEFINES A PIC 9(4).\n 10 C PIC X.";

#[test]
fn redefines_view_is_written_to_its_own_occurs_element() {
    assert_eq!(
        replay_rdw(REDEFINES_IN_OCCURS, b"1111x2222y", |_| {}),
        rdw(b"1111x2222y")
    );
}

#[test]
fn edited_redefines_view_changes_only_its_own_occurs_element() {
    let edited = replay_rdw(REDEFINES_IN_OCCURS, b"1111x2222y", |record| {
        // Rebuilding an edited frame requires one non-null view in each
        // occurrence. Keep A in the first and edit B in the second.
        if let Some(table) = record.pointer_mut("/fields/T") {
            *table = json!([
                {"A": "1111", "B": null, "C": "x"},
                {"A": null, "B": "3333", "C": "y"}
            ]);
        }
    });
    assert_eq!(edited, rdw(b"1111x3333y"));
}

#[test]
fn redefines_group_in_nested_occurs_is_written_to_its_own_element() {
    let copybook = "01 REC.\n 05 T OCCURS 2 TIMES.\n 10 H PIC X.\n 10 I OCCURS 2 TIMES.\n 15 A PIC X(3).\n 15 B REDEFINES A.\n 20 B1 PIC X.\n 20 B2 PIC 9(2).";
    let payload = b"ha11b22ic33d44";
    assert_eq!(replay_rdw(copybook, payload, |_| {}), rdw(payload));
}
