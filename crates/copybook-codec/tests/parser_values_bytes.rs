// SPDX-License-Identifier: AGPL-3.0-or-later
//! Level-77 items, qualified RENAMES and decimal VALUE literals, decoded from
//! hand-built bytes.

use copybook_codec::{Codepage, DecodeOptions, RecordFormat, decode_record};
use copybook_core::parse_copybook;
use serde_json::{Value, json};

fn decode(copybook: &str, record: &[u8]) -> Value {
    let schema = parse_copybook(copybook).expect("copybook");
    let options = DecodeOptions::new()
        .with_format(RecordFormat::Fixed)
        .with_codepage(Codepage::ASCII);
    decode_record(&schema, record, &options).expect("record")
}

#[test]
fn level_77_reads_the_bytes_behind_the_record() {
    let fields = decode("01 A.\n 05 B PIC X(3).\n77 C PIC X(2).\n", b"abcde");
    assert_eq!(fields["B"], json!("abc"));
    assert_eq!(fields["C"], json!("de"));

    let fields = decode(
        "01 A.\n 05 B PIC 9(3).\n77 C PIC X(2).\n01 D PIC X.\n",
        b"123deF",
    );
    assert_eq!(fields["B"], json!("123"));
    assert_eq!(fields["C"], json!("de"));
    assert_eq!(fields["D"], json!("F"));
}

#[test]
fn renames_in_a_group_reads_that_group() {
    let fields = decode(
        "01 R.\n 05 G.\n  10 A PIC X.\n 05 H.\n  10 A PIC X.\n 66 AL RENAMES A IN H.\n",
        b"YN",
    );
    assert_eq!(fields["AL"], json!("N"));

    let fields = decode(
        "01 REC.\n 05 A PIC X.\n 05 B PIC X.\n 05 C PIC X.\n 66 AL RENAMES A IN REC THRU C IN REC.\n",
        b"123",
    );
    assert_eq!(fields["AL"], json!("123"));
}

#[test]
fn a_decimal_value_literal_does_not_move_the_next_field() {
    let fields = decode(
        "01 R.\n 05 A PIC 9V9 VALUE 1.5.\n 05 B PIC X(2).\n",
        b"25OK",
    );
    assert_eq!(fields["A"], json!("2.5"));
    assert_eq!(fields["B"], json!("OK"));
}
