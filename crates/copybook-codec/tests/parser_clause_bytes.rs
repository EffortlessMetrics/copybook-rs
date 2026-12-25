// SPDX-License-Identifier: AGPL-3.0-or-later
//! Records whose clauses the parser used to skip, decoded from hand-built bytes.

use copybook_codec::{Codepage, DecodeOptions, RecordFormat, decode_record};
use copybook_core::parse_copybook;
use serde_json::{Value, json};

fn decode(copybook: &str, format: RecordFormat, record: &[u8]) -> Value {
    let schema = parse_copybook(copybook).expect("copybook");
    let options = DecodeOptions::new()
        .with_format(format)
        .with_codepage(Codepage::ASCII);
    decode_record(&schema, record, &options).expect("record")
}

#[test]
fn trailing_separate_without_sign_keeps_the_minus() {
    let fields = decode(
        "01 R.\n 05 AMT PIC S9(3) TRAILING SEPARATE.\n 05 NM PIC X(4).\n",
        RecordFormat::Fixed,
        b"123-ABCD",
    );
    assert_eq!(fields["AMT"], json!("-123"));
    assert_eq!(fields["NM"], json!("ABCD"));
}

#[test]
fn usage_after_value_reads_packed_and_binary_bytes() {
    // S9(5) COMP-3 -12345 is 12 34 5D; S9(8) COMP -2 is FF FF FF FE.
    let fields = decode(
        "01 R.\n 05 A PIC S9(5) VALUE ZERO COMP-3.\n 05 B PIC S9(8) VALUE 0 COMP.\n 05 C PIC X.\n",
        RecordFormat::Fixed,
        b"\x12\x34\x5D\xFF\xFF\xFF\xFEZ",
    );
    assert_eq!(fields["A"], json!("-12345"));
    assert_eq!(fields["B"], json!("-2"));
    assert_eq!(fields["C"], json!("Z"));
}

#[test]
fn explicit_binary_width_reads_the_declared_bytes() {
    // 4-byte 00 00 00 05, then 8-byte FF..FF (-1).
    let fields = decode(
        "01 R.\n 05 A PIC S9(4) BINARY(4).\n 05 B PIC S9(9) BINARY(8).\n 05 C PIC X.\n",
        RecordFormat::Fixed,
        b"\0\0\0\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFFZ",
    );
    assert_eq!(fields["A"], json!("5"));
    assert_eq!(fields["B"], json!("-1"));
    assert_eq!(fields["C"], json!("Z"));
}

#[test]
fn depending_on_without_a_range_accepts_a_smaller_count() {
    let copybook = "01 R.\n 05 N PIC 9.\n 05 T PIC X OCCURS 5 TIMES DEPENDING ON N.\n";
    let fields = decode(copybook, RecordFormat::RDW, b"2ab");
    assert_eq!(fields["T"], json!(["a", "b"]));
}
