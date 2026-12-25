// SPDX-License-Identifier: AGPL-3.0-or-later
#![allow(clippy::expect_used, clippy::unwrap_used)]

//! Library decoding: ODO dialects, record-by-record parity, projected
//! REDEFINES views, and exact native JSON numbers.
//!
//! Expected values are written out by hand from the COBOL storage rules.

use copybook_codec::runtime::ScratchBuffers;
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, JsonNumberMode, RecordFormat, RecordIterator,
    decode_file_to_jsonl, decode_record, decode_record_with_scratch, encode_record,
};
use copybook_core::dialect::Dialect;
use copybook_core::{
    Error, ErrorCode, ParseOptions, Schema, parse_copybook, parse_copybook_with_options,
    project_schema,
};
use serde_json::{Value, json};
use std::io::Cursor;

fn options(format: RecordFormat) -> DecodeOptions {
    DecodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(format)
}

/// Decode through both traversals, which must agree on values and error codes.
fn decode(schema: &Schema, data: &[u8], options: &DecodeOptions) -> Result<Value, Error> {
    let standard = decode_record(schema, data, options);
    let scratch = decode_record_with_scratch(schema, data, options, &mut ScratchBuffers::new());
    match (&standard, &scratch) {
        (Ok(standard), Ok(scratch)) => assert_eq!(standard["fields"], scratch["fields"]),
        (standard, scratch) => assert_eq!(
            standard.as_ref().err().map(|error| error.code),
            scratch.as_ref().err().map(|error| error.code)
        ),
    }
    standard.map(|record| record["fields"].clone())
}

fn rdw(payload: &[u8]) -> Vec<u8> {
    let length = u16::try_from(payload.len()).unwrap();
    [&length.to_be_bytes(), &[0, 0], payload].concat()
}

// --- ODO minimum under each dialect ------------------------------------------

fn odo_schema(minimum: u32, dialect: Dialect) -> Schema {
    let copybook = format!(
        "01 R.\n 05 C PIC 9.\n 05 T OCCURS {minimum} TO 5 DEPENDING ON C.\n 10 I PIC X(2)."
    );
    parse_copybook_with_options(&copybook, &ParseOptions::new().with_dialect(dialect)).unwrap()
}

#[test]
fn zero_tolerant_decode_accepts_counts_below_the_declared_minimum() {
    let schema = odo_schema(2, Dialect::ZeroTolerant);
    for strict in [false, true] {
        let rdw = options(RecordFormat::RDW).with_strict_mode(strict);
        assert_eq!(
            decode(&schema, b"0", &rdw).unwrap(),
            json!({"C": "0", "T": []})
        );
        assert_eq!(
            decode(&schema, b"1AA", &rdw).unwrap(),
            json!({"C": "1", "T": [{"I": "AA"}]})
        );
        // The unused occurrences of a fixed record are not elements.
        let fixed = options(RecordFormat::Fixed).with_strict_mode(strict);
        assert_eq!(
            decode(&schema, b"0XXYYZZWWVV", &fixed).unwrap(),
            json!({"C": "0", "T": []})
        );
    }
}

#[test]
fn normative_decode_enforces_the_declared_minimum() {
    let schema = odo_schema(2, Dialect::Normative);
    let strict = options(RecordFormat::RDW).with_strict_mode(true);
    let error = decode(&schema, b"1AA", &strict).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKS301_ODO_CLIPPED);
    assert_eq!(
        decode(&schema, b"2AABB", &strict).unwrap()["T"],
        json!([{"I": "AA"}, {"I": "BB"}])
    );
}

#[test]
fn one_tolerant_decode_requires_one_occurrence() {
    let strict = options(RecordFormat::RDW).with_strict_mode(true);
    let error = decode(&odo_schema(0, Dialect::OneTolerant), b"0", &strict).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKS301_ODO_CLIPPED);
    assert_eq!(
        decode(&odo_schema(0, Dialect::Normative), b"0", &strict).unwrap()["T"],
        json!([])
    );
}

#[test]
fn records_encoded_under_a_dialect_decode_under_it() {
    let schema = odo_schema(2, Dialect::ZeroTolerant);
    let encode = EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(RecordFormat::RDW);
    let fields = json!({"C": "1", "T": [{"I": "AA"}]});
    let record = encode_record(&schema, &json!({ "fields": fields }), &encode).unwrap();
    assert_eq!(record, rdw(b"1AA"));

    let decode = options(RecordFormat::RDW).with_strict_mode(true);
    let records: Vec<_> = RecordIterator::new(Cursor::new(&record), &schema, &decode)
        .unwrap()
        .collect::<Result<_, _>>()
        .unwrap();
    assert_eq!(records[0]["fields"], fields);

    let mut jsonl = Vec::new();
    decode_file_to_jsonl(&schema, Cursor::new(&record), &mut jsonl, &decode).unwrap();
    let line: Value = serde_json::from_slice(&jsonl).unwrap();
    assert_eq!(line["fields"], fields);
}

fn parse(copybook: &str, dialect: Dialect) -> Schema {
    parse_copybook_with_options(copybook, &ParseOptions::new().with_dialect(dialect)).unwrap()
}

fn project(schema: &Schema, selection: &[&str]) -> Schema {
    let selection: Vec<String> = selection.iter().map(ToString::to_string).collect();
    project_schema(schema, &selection).unwrap()
}

/// The copybook parser rejects additional storage after a table with a
/// variable count. The public layout API also accepts programmatic schemas
/// (see core's dialect_d1_tests), so exercise both boundaries.
fn combined_layout(records: [&str; 2], dialect: Dialect) -> anyhow::Result<Schema> {
    let mut schema = Schema::new();
    for record in records {
        schema.fields.extend(parse_copybook(record)?.fields);
    }
    copybook_core::layout::resolve_layout(&mut schema, dialect)?;
    Ok(schema)
}

const NAMESAKES: [&str; 2] = [
    "01 A.\n 05 C PIC 9.\n 05 T PIC X OCCURS 2 TO 3 DEPENDING ON C.",
    "01 B.\n 05 D PIC 9.\n 05 T PIC X OCCURS 1 TO 2 DEPENDING ON D.",
];

#[test]
fn dialect_applies_to_every_table_in_a_programmatic_layout() -> anyhow::Result<()> {
    let Err(error) = parse_copybook(&NAMESAKES.join("\n")) else {
        anyhow::bail!("parser accepted storage after the first ODO table");
    };
    anyhow::ensure!(error.code == ErrorCode::CBKP021_ODO_NOT_TAIL);
    let strict = options(RecordFormat::Fixed).with_strict_mode(true);
    let schema = combined_layout(NAMESAKES, Dialect::ZeroTolerant)?;
    decode(&schema, b"0xyz0ZZ", &strict)?;

    // Both counters hold one. Only A.T is below its minimum.
    let schema = combined_layout(NAMESAKES, Dialect::Normative)?;
    let Err(error) = decode(&schema, b"1xyz1ZZ", &strict) else {
        anyhow::bail!("first table ignored its declared minimum");
    };
    anyhow::ensure!(error.code == ErrorCode::CBKS301_ODO_CLIPPED);

    let from_zero = [
        "01 A. 05 C PIC 9. 05 T PIC X OCCURS 0 TO 3 DEPENDING ON C.",
        "01 B. 05 D PIC 9. 05 T PIC X OCCURS 1 TO 2 DEPENDING ON D.",
    ];
    decode(
        &combined_layout(from_zero, Dialect::Normative)?,
        b"0xyz1ZZ",
        &strict,
    )?;
    let schema = combined_layout(from_zero, Dialect::OneTolerant)?;
    let Err(error) = decode(&schema, b"0xyz1ZZ", &strict) else {
        anyhow::bail!("first table ignored the one-tolerant minimum");
    };
    anyhow::ensure!(error.code == ErrorCode::CBKS301_ODO_CLIPPED);
    Ok(())
}

#[test]
fn projected_table_keeps_its_own_minimum() -> anyhow::Result<()> {
    let strict = options(RecordFormat::Fixed).with_strict_mode(true);
    let lenient = options(RecordFormat::Fixed);
    let data = b"1xyz1ZZ";
    let normative = combined_layout(NAMESAKES, Dialect::Normative)?;
    for selection in ["A", "A.T"] {
        let schema = project(&normative, &[selection]);
        let Err(error) = decode(&schema, data, &strict) else {
            anyhow::bail!("projecting {selection} lost the minimum");
        };
        anyhow::ensure!(error.code == ErrorCode::CBKS301_ODO_CLIPPED);
        anyhow::ensure!(decode(&schema, data, &lenient)? == json!({"C": "1", "T": ["x", "y"]}));
    }
    for selection in ["B", "B.T"] {
        let schema = project(&normative, &[selection]);
        anyhow::ensure!(decode(&schema, data, &strict)? == json!({"D": "1", "T": ["Z"]}));
    }
    let zero_tolerant = combined_layout(NAMESAKES, Dialect::ZeroTolerant)?;
    for (selection, expected) in [
        ("A", json!({"C": "0", "T": []})),
        ("A.T", json!({"C": "0", "T": []})),
        ("B", json!({"D": "0", "T": []})),
        ("B.T", json!({"D": "0", "T": []})),
    ] {
        let schema = project(&zero_tolerant, &[selection]);
        anyhow::ensure!(decode(&schema, b"0xyz0ZZ", &strict)? == expected);
    }
    Ok(())
}

#[test]
fn projection_of_the_first_namesake_does_not_raise_its_count() -> anyhow::Result<()> {
    let schema = combined_layout(
        [
            "01 A. 05 C PIC 9. 05 T PIC X OCCURS 1 TO 5 DEPENDING ON C.",
            "01 B. 05 D PIC 9. 05 T PIC X OCCURS 3 TO 5 DEPENDING ON D.",
        ],
        Dialect::Normative,
    )?;
    let schema = project(&schema, &["A"]);
    for strict in [false, true] {
        let options = options(RecordFormat::Fixed).with_strict_mode(strict);
        anyhow::ensure!(
            decode(&schema, b"1ABCDE3VWXYZ", &options)? == json!({"C": "1", "T": ["A"]})
        );
    }
    Ok(())
}

#[test]
fn projected_table_sharing_its_name_with_a_scalar_keeps_the_dialect() {
    let schema = parse(
        "01 A.\n 05 H.\n 10 T PIC X.\n 05 D PIC 9.\n 05 T PIC X OCCURS 2 TO 3 DEPENDING ON D.",
        Dialect::ZeroTolerant,
    );
    let strict = options(RecordFormat::Fixed).with_strict_mode(true);
    assert_eq!(
        decode(&project(&schema, &["A.T"]), b"h1xyz", &strict).unwrap(),
        json!({"D": "1", "T": ["x"]})
    );
}

#[test]
fn tables_sharing_a_name_are_checked_against_their_own_counter_when_encoding() -> anyhow::Result<()>
{
    let schema = combined_layout(NAMESAKES, Dialect::ZeroTolerant)?;
    let encode = EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(RecordFormat::Fixed);
    let schema = project(&schema, &["B"]);
    let encode_b = |counter: &str, table: Value| {
        let fields = json!({"D": counter, "T": table});
        encode_record(&schema, &json!({ "fields": fields }), &encode)
    };
    encode_b("0", json!([]))?;
    let Err(error) = encode_b("1", json!(["x", "y"])) else {
        anyhow::bail!("encoding ignored the projected counter");
    };
    anyhow::ensure!(error.code == ErrorCode::CBKE521_ARRAY_LEN_OOB);
    Ok(())
}

#[test]
fn only_the_last_table_may_shorten_a_concatenated_rdw_record() -> anyhow::Result<()> {
    let schema = combined_layout(
        [
            "01 A. 05 C PIC 9. 05 T PIC X OCCURS 1 TO 3 DEPENDING ON C.",
            "01 B. 05 D PIC 9. 05 U PIC X OCCURS 1 TO 2 DEPENDING ON D.",
        ],
        Dialect::Normative,
    )?;
    let encode = EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(RecordFormat::RDW);
    let fields = json!({"C": "1", "T": ["x"], "D": "1", "U": ["y"]});
    let frame = encode_record(&schema, &fields, &encode)?;
    // A's two unused slots still precede B. Only B's final slot is absent.
    anyhow::ensure!(frame == b"\0\x06\0\x001x\0\x001y", "{frame:?}");

    let inconsistent = json!({"C": "2", "T": ["x"], "D": "1", "U": ["y"]});
    let Err(error) = encode_record(&schema, &inconsistent, &encode) else {
        anyhow::bail!("accepted a stale counter in the first record");
    };
    anyhow::ensure!(error.code == ErrorCode::CBKE521_ARRAY_LEN_OOB);

    let head = combined_layout(
        [
            "01 A. 05 C PIC 9. 05 T PIC X OCCURS 1 TO 3 DEPENDING ON C.",
            "01 B. 05 LAST-FIELD PIC X.",
        ],
        Dialect::Normative,
    )?;
    let frame = encode_record(
        &head,
        &json!({"C": "1", "T": ["x"], "LAST-FIELD": "z"}),
        &encode,
    )?;
    anyhow::ensure!(frame == b"\0\x05\0\x001x\0\x00z", "{frame:?}");
    Ok(())
}

// --- Trailing PIC X -----------------------------------------------------------

#[test]
fn last_text_field_of_a_group_keeps_its_declared_length() {
    let schema = parse_copybook(
        "01 R.\n 05 G1.\n 10 A PIC X(2).\n 05 G2 OCCURS 2 TIMES.\n 10 B PIC X.\n 05 Z PIC X.",
    )
    .unwrap();
    let expected = json!({"G1": {"A": "AB"}, "G2": [{"B": "C"}, {"B": "D"}], "Z": "E"});
    for format in [RecordFormat::RDW, RecordFormat::Vb] {
        assert_eq!(
            decode(&schema, b"ABCDE", &options(format)).unwrap(),
            expected
        );
        // Bytes past the layout belong to no field.
        assert_eq!(
            decode(&schema, b"ABCDE??", &options(format)).unwrap(),
            expected
        );
    }

    let record = rdw(b"ABCDE");
    let decoded = RecordIterator::new(Cursor::new(record), &schema, &options(RecordFormat::RDW))
        .unwrap()
        .next()
        .unwrap()
        .unwrap();
    assert_eq!(decoded["fields"], expected);
}

// --- REDEFINES views in a projection --------------------------------------------

/// Decode a projection of `T`, the storage `D`, its view `CHK`, and `Z`.
fn decode_selected(storage: &str, view: &str, selection: &[&str]) -> Value {
    let copybook = format!(
        "01 R.\n 05 T PIC X.\n {storage}\n 05 {view} REDEFINES D.\n 10 CN PIC 9(3).\n 10 CA PIC X(2).\n 05 Z PIC X."
    );
    let selection: Vec<String> = selection.iter().map(ToString::to_string).collect();
    let schema = project_schema(&parse_copybook(&copybook).unwrap(), &selection).unwrap();
    decode(&schema, b"t123abz", &options(RecordFormat::Fixed)).unwrap()
}

const SCALAR: &str = "05 D PIC X(5).";
const GROUP: &str = "05 D.\n 10 D1 PIC X(5).";

#[test]
fn selected_group_view_is_decoded_without_the_storage_it_redefines() {
    for storage in [SCALAR, GROUP] {
        assert_eq!(
            decode_selected(storage, "CHK", &["CHK"]),
            json!({"CN": "123", "CA": "ab", "CHK": {"CN": "123", "CA": "ab"}})
        );
        assert_eq!(
            decode_selected(storage, "CHK", &["CN", "Z"]),
            json!({"CN": "123", "Z": "z", "CHK": {"CN": "123"}})
        );
        assert_eq!(
            decode_selected(storage, "FILLER", &["CA"]),
            json!({"CA": "ab"})
        );
    }
}

#[test]
fn selecting_the_redefined_storage_keeps_the_unprojected_views() {
    assert_eq!(
        decode_selected(SCALAR, "CHK", &["D", "CN"]),
        json!({"D": "123ab", "CN": "123", "CHK": {"CN": "123"}})
    );
    // A group view of a group stays out of the JSON, as without a projection.
    assert_eq!(
        decode_selected(GROUP, "CHK", &["D", "CN"]),
        json!({"D": {"D1": "123ab"}})
    );
}

#[test]
fn projected_group_view_round_trips() {
    let schema = parse_copybook(
        "01 R.\n 05 D.\n 10 D1 PIC X(3).\n 05 V REDEFINES D.\n 10 N PIC 9(2).\n 10 X PIC X.",
    )
    .unwrap();
    let schema = project_schema(&schema, &["V".to_string()]).unwrap();
    let fields = decode(&schema, b"12x", &options(RecordFormat::Fixed)).unwrap();
    let encode = EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(RecordFormat::Fixed);
    assert_eq!(
        encode_record(&schema, &json!({ "fields": fields }), &encode).unwrap(),
        b"12x"
    );
}

/// `D` is only in the projection because it holds the counter of `T`, so the
/// rest of its bytes reach the JSON through the view alone.
#[test]
fn selected_view_is_decoded_when_only_part_of_its_storage_is() {
    let copybook = |view: &str| {
        format!(
            "01 R.\n 05 D.\n 10 C PIC 9.\n 10 D1 PIC X(2).\n 05 {view} REDEFINES D.\n 10 V1 PIC X(3).\n\
             \x2005 T PIC X OCCURS 0 TO 3 DEPENDING ON C."
        )
    };
    let named = parse(&copybook("V"), Dialect::Normative);
    let variable = options(RecordFormat::RDW);
    let expected = json!({"D": {"C": "2"}, "V1": "2ab", "V": {"V1": "2ab"}, "T": ["X", "Y"]});
    for view in ["V", "V1"] {
        let schema = project(&named, &[view, "T"]);
        assert_eq!(decode(&schema, b"2abXY", &variable).unwrap(), expected);
    }

    // With the whole group selected, or no projection, the view adds nothing.
    let whole = json!({"D": {"C": "2", "D1": "ab"}, "T": ["X", "Y"]});
    let schema = project(&named, &["D", "V", "T"]);
    assert_eq!(decode(&schema, b"2abXY", &variable).unwrap(), whole);
    assert_eq!(decode(&named, b"2abXY", &variable).unwrap(), whole);

    let unnamed = parse(&copybook("FILLER"), Dialect::Normative);
    assert_eq!(
        decode(&project(&unnamed, &["V1", "T"]), b"2abXY", &variable).unwrap(),
        json!({"D": {"C": "2"}, "V1": "2ab", "T": ["X", "Y"]})
    );
    assert_eq!(decode(&unnamed, b"2abXY", &variable).unwrap(), whole);
}

/// SYNCHRONIZED slack is not a field that a projection removed.
#[test]
fn slack_bytes_do_not_make_a_redefined_group_look_partial() {
    let schema = parse(
        "01 R.\n 05 D.\n 10 A PIC X.\n 10 N PIC S9(4) COMP SYNC.\n\
         \x2005 V REDEFINES D.\n 10 V1 PIC X(4).",
        Dialect::Normative,
    );
    assert_eq!(
        decode(&schema, b"x\0\0\x05", &options(RecordFormat::Fixed)).unwrap(),
        json!({"D": {"A": "x", "N": "5"}})
    );
}

// --- Native JSON numbers ----------------------------------------------------------

fn native(picture: &str, data: &[u8]) -> Value {
    let schema = parse_copybook(&format!("01 R.\n 05 N PIC {picture}.")).unwrap();
    let native = options(RecordFormat::Fixed).with_json_number_mode(JsonNumberMode::Native);
    decode(&schema, data, &native).unwrap()["N"].clone()
}

#[test]
fn native_decimals_an_f64_cannot_hold_stay_strings() {
    for (picture, data, expected) in [
        (
            "9(16)V99",
            &b"123456789012345678"[..],
            "1234567890123456.78",
        ),
        ("9(16)V99", b"999999999999999999", "9999999999999999.99"),
        (
            "S9(12)V9(6) COMP-3",
            b"\x01\x23\x45\x67\x89\x01\x23\x45\x67\x8D",
            "-123456789012.345678",
        ),
    ] {
        assert_eq!(native(picture, data), json!(expected), "PIC {picture}");
    }
}

#[test]
fn native_numbers_that_are_exact_stay_numbers() {
    for (picture, data, expected) in [
        ("9(3)V99", &b"01230"[..], json!(12.3)),
        ("9(3)V99", b"00100", json!(1.0)),
        ("9(13)V99", b"123456789012345", json!(1_234_567_890_123.45)),
        (
            "9(16)V99",
            b"123456789012345600",
            json!(1_234_567_890_123_456.0),
        ),
        ("S9(3)V99 COMP-3", b"\x12\x34\x5D", json!(-123.45)),
        ("ZZ9.99", b"  1.50", json!(1.5)),
    ] {
        assert_eq!(native(picture, data), expected, "PIC {picture}");
    }
}

/// Readers that hold every number in a double must see the exact integer.
#[test]
fn native_values_above_two_to_the_53rd_stay_strings() {
    for (picture, data, expected) in [
        (
            "9(16)",
            &b"9007199254740992"[..],
            json!(9_007_199_254_740_992_u64),
        ),
        ("9(16)", b"9007199254740993", json!("9007199254740993")),
        (
            "9(18) COMP",
            b"\x00\x20\0\0\0\0\0\x01",
            json!("9007199254740993"),
        ),
        (
            "S9(18) COMP",
            b"\xFF\xE0\0\0\0\0\0\0",
            json!(-9_007_199_254_740_992_i64),
        ),
        (
            "9(16)V99",
            b"100000000000000000",
            json!(1_000_000_000_000_000.0),
        ),
        (
            "9(17)V9",
            b"100000000000000000",
            json!("10000000000000000.0"),
        ),
    ] {
        assert_eq!(native(picture, data), expected, "PIC {picture}");
    }
}
