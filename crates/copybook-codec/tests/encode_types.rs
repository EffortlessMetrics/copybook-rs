// SPDX-License-Identifier: AGPL-3.0-or-later
#![allow(
    clippy::expect_used,
    clippy::needless_pass_by_value,
    clippy::unwrap_used
)]

//! Encoding must refuse values and layouts it cannot represent.
//!
//! Each case here once exited successfully with NUL bytes, unreadable text
//! lines, or an infinite float in place of the supplied value. Expected bytes
//! are written out by hand from the COBOL storage rules.

use copybook_codec::options::TextTerminator;
use copybook_codec::record::write_record;
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, JsonNumberMode, RecordFormat, decode_record,
    encode_jsonl_to_file, encode_record,
};
use copybook_core::{Error, ErrorCode, Occurs, Schema, parse_copybook};
use serde_json::{Value, json};

fn options(format: RecordFormat) -> EncodeOptions {
    EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(format)
}

fn encode_with(copybook: &str, fields: Value, options: &EncodeOptions) -> Result<Vec<u8>, Error> {
    let schema = parse_copybook(copybook).unwrap();
    encode_record(&schema, &json!({ "fields": fields }), options)
}

fn encode(copybook: &str, fields: Value) -> Result<Vec<u8>, Error> {
    encode_with(copybook, fields, &options(RecordFormat::Fixed))
}

fn encode_coerced(copybook: &str, fields: Value) -> Result<Vec<u8>, Error> {
    encode_with(
        copybook,
        fields,
        &options(RecordFormat::Fixed).with_coerce_numbers(true),
    )
}

fn assert_type_mismatch(copybook: &str, fields: Value) {
    let error = encode_coerced(copybook, fields.clone()).unwrap_err();
    assert_eq!(
        error.code,
        ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
        "{copybook} with {fields}"
    );
}

const TRAILING: &str = "01 R.\n 05 A PIC S9(3)V99 SIGN IS TRAILING SEPARATE.";
const LEADING: &str = "01 R.\n 05 A PIC S9(3) SIGN IS LEADING SEPARATE.";
const TEXT: &str = "01 R.\n 05 A PIC X(5).";

// --- Wrong JSON types ------------------------------------------------------

#[test]
fn coerced_number_reaches_sign_separate_field() {
    assert_eq!(
        encode_coerced(TRAILING, json!({"A": -12.34})).unwrap(),
        b"01234-"
    );
    assert_eq!(encode_coerced(LEADING, json!({"A": 123})).unwrap(), b"+123");
}

#[test]
fn coerced_number_reaches_sign_separate_occurs_elements() {
    let copybook = "01 R.\n 05 A PIC S9(2) SIGN IS TRAILING SEPARATE OCCURS 2 TIMES.";
    assert_eq!(
        encode_coerced(copybook, json!({"A": [-7, 42]})).unwrap(),
        b"07-42+"
    );
}

#[test]
fn coerced_number_reaches_alphanumeric_field() {
    assert_eq!(encode_coerced(TEXT, json!({"A": 1234})).unwrap(), b"1234 ");
}

#[test]
fn coerced_number_too_wide_for_alphanumeric_field_is_rejected() {
    let error = encode_coerced(TEXT, json!({"A": 123_456})).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKE515_STRING_LENGTH_VIOLATION);
}

#[test]
fn number_without_coercion_is_rejected_and_names_the_flag() {
    for copybook in [TRAILING, LEADING, TEXT] {
        let error = encode(copybook, json!({"A": 1})).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKE501_JSON_TYPE_MISMATCH);
        assert!(error.message.contains("--coerce-numbers"), "{error}");
    }
}

#[test]
fn non_scalar_and_boolean_values_are_rejected() {
    for copybook in [TRAILING, TEXT] {
        for value in [json!(true), json!(["1"]), json!({"B": "1"})] {
            assert_type_mismatch(copybook, json!({ "A": value }));
        }
    }
}

#[test]
fn non_array_occurs_value_is_rejected() {
    let fixed = "01 R.\n 05 T PIC X(2) OCCURS 2 TIMES.";
    for value in [json!("AB"), json!(5), json!({"0": "AB"})] {
        assert_type_mismatch(fixed, json!({ "T": value }));
    }
    let odo = "01 R.\n 05 N PIC 9.\n 05 T PIC X(2) OCCURS 1 TO 3 DEPENDING ON N.";
    assert_type_mismatch(odo, json!({"N": "1", "T": "AB"}));
}

#[test]
fn non_object_group_value_is_rejected() {
    let copybook = "01 R.\n 05 G.\n 10 A PIC X(2).";
    for value in [json!("AB"), json!(5), json!(["AB"])] {
        assert_type_mismatch(copybook, json!({ "G": value }));
    }
}

#[test]
fn null_and_absent_values_keep_default_bytes() {
    let copybook = "01 R.\n 05 G.\n 10 A PIC X.\n 05 S PIC S9 SIGN IS LEADING SEPARATE.\n 05 T PIC X OCCURS 2 TIMES.";
    assert_eq!(
        encode(copybook, json!({"G": null, "S": null, "T": null})).unwrap(),
        [0; 5]
    );
    assert_eq!(encode(copybook, json!({})).unwrap(), [0; 5]);
}

#[test]
fn flattened_redefines_children_keep_their_own_float_and_edited_values() {
    // The view's child shares a name with an earlier field, so its flattened
    // JSON key carries the `__dup2` suffix. `X` is null so that `G` is the one view.
    let float = "01 R.\n 05 V COMP-1.\n 05 X PIC X(4).\n 05 G REDEFINES X.\n 10 V COMP-1.";
    assert_eq!(
        encode(float, json!({"V": 1.0, "X": null, "V__dup2": 2.0})).unwrap(),
        [0x3F, 0x80, 0, 0, 0x40, 0, 0, 0]
    );

    let double = "01 R.\n 05 V COMP-2.\n 05 X PIC X(8).\n 05 G REDEFINES X.\n 10 V COMP-2.";
    assert_eq!(
        encode(double, json!({"V": 1.0, "X": null, "V__dup2": 2.0})).unwrap(),
        [0x3F, 0xF0, 0, 0, 0, 0, 0, 0, 0x40, 0, 0, 0, 0, 0, 0, 0]
    );

    let edited = "01 R.\n 05 V PIC ZZ9.\n 05 X PIC X(3).\n 05 G REDEFINES X.\n 10 V PIC ZZ9.";
    assert_eq!(
        encode(edited, json!({"V": "1", "X": null, "V__dup2": "2"})).unwrap(),
        b"  1  2"
    );
}

#[test]
fn coerced_number_with_lost_digits_is_rejected_for_alphanumeric_field() {
    let copybook = "01 R.\n 05 A PIC X(20).";
    for text in ["123456789012345678901234", "-12345678901234567890", "1.10"] {
        let value: Value = serde_json::from_str(text).unwrap();
        let error = encode_coerced(copybook, json!({ "A": value })).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKE501_JSON_TYPE_MISMATCH, "{text}");
        assert!(error.message.contains("quote the value"), "{error}");
    }
    assert_eq!(
        encode_coerced(copybook, json!({"A": u64::MAX})).unwrap(),
        b"18446744073709551615"
    );
    assert_eq!(
        encode_coerced(copybook, json!({"A": i64::MIN})).unwrap(),
        b"-9223372036854775808"
    );
}

// --- Fields that share a name ----------------------------------------------

/// Decode `data`, then encode the result unchanged and expect the same bytes.
fn assert_round_trip(copybook: &str, data: &[u8]) {
    let schema = parse_copybook(copybook).unwrap();
    for mode in [JsonNumberMode::Lossless, JsonNumberMode::Native] {
        let decode_options = DecodeOptions::new()
            .with_codepage(Codepage::ASCII)
            .with_format(RecordFormat::Fixed)
            .with_json_number_mode(mode);
        let decoded = decode_record(&schema, data, &decode_options).unwrap();
        for coerce in [false, true] {
            let options = options(RecordFormat::Fixed).with_coerce_numbers(coerce);
            let encoded = encode_record(&schema, &decoded, &options).unwrap();
            assert_eq!(encoded, data, "{copybook}\n{decoded}");
        }
    }
}

#[test]
fn omitted_group_view_does_not_take_a_sibling_value() {
    // The decoder emits no `G2`, so nothing in the record belongs to its child.
    for view in ["G2", "FILLER"] {
        for (sibling, bytes, child) in [
            ("PIC S9(4) COMP", &[0, 7][..], "AMT PIC X(4)"),
            ("COMP-1", &[0x3F, 0xC0, 0, 0][..], "AMT PIC X(4)"),
            ("PIC X(4)", b"ABCD", "AMT PIC X(4)"),
            ("PIC X(3)", b"ABC", "AMT PIC X(2) OCCURS 2 TIMES"),
            ("PIC X(3) OCCURS 2 TIMES", b"ABCDEF", "AMT PIC X(4)"),
            (
                "PIC X(4)",
                b"ABCD",
                "AMT.\n 15 YY PIC X(2).\n 15 MM PIC X(2)",
            ),
            ("PIC X(4)", b"ABCD", "SUB.\n 15 AMT PIC X(4)"),
        ] {
            let group = format!("05 G1.\n 10 P PIC X(4).\n 05 {view} REDEFINES G1.\n 10 {child}.");
            assert_round_trip(
                &format!("01 R.\n 05 AMT {sibling}.\n {group}"),
                &[bytes, b"WXYZ"].concat(),
            );
            assert_round_trip(
                &format!("01 R.\n {group}\n 05 AMT {sibling}."),
                &[b"WXYZ", bytes].concat(),
            );
        }
    }
}

#[test]
fn omitted_group_view_accepts_values_that_are_its_own() {
    let copybook = "01 R.\n 05 AMT PIC X(2).\n 05 G1.\n 10 P PIC X(4).\n 05 G2 REDEFINES G1.\n 10 AMT PIC X(4).";
    for fields in [
        json!({"AMT": "AB", "G1": null, "AMT__dup2": "WXYZ"}),
        json!({"AMT": "AB", "G2": {"AMT": "WXYZ"}}),
    ] {
        assert_eq!(encode(copybook, fields).unwrap(), b"ABWXYZ");
    }
    let unique = "01 R.\n 05 G1.\n 10 P PIC X(4).\n 05 G2 REDEFINES G1.\n 10 Q PIC X(4).";
    assert_eq!(
        encode(unique, json!({"G1": null, "Q": "WXYZ"})).unwrap(),
        b"WXYZ"
    );
}

#[test]
fn null_group_does_not_take_a_sibling_value() {
    let copybook = "01 R.\n 05 STAT PIC X.\n 05 D.\n 10 STAT PIC X OCCURS 2 TIMES.";
    assert_eq!(
        encode(copybook, json!({"STAT": "A", "D": null})).unwrap(),
        b"A\0\0"
    );
}

#[test]
fn flattened_view_leaves_later_siblings_their_values() {
    let copybook = "01 R.\n 05 V PIC X(2).\n 05 X PIC X(2).\n 05 G REDEFINES X.\n 10 V PIC X(2).\n 05 V PIC X(2).";
    // One view of `X` must be cleared before encoding; either the flattened keys
    // with their named group or the scalar then supplies the bytes.
    let views = json!({"V": "AA", "X": null, "V__dup2": "BB", "V__dup3": "CC", "G": {"V": "BB"}});
    assert_eq!(encode(copybook, views).unwrap(), b"AABBCC");
    // Without the flattened keys, the two siblings still own both values.
    assert_eq!(
        encode(copybook, json!({"V": "AA", "X": "BB", "V__dup2": "CC"})).unwrap(),
        b"AABBCC"
    );
}

#[test]
fn flattened_view_child_may_share_its_group_name() {
    let copybook = "01 R.\n 05 X PIC X(4).\n 05 G REDEFINES X.\n 10 G PIC X(4).";
    for fields in [
        json!({"X": null, "G": "ABCD", "G__dup2": {"G": "ABCD"}}),
        json!({"X": null, "G": "ABCD"}),
        json!({"G": "ABCD"}),
        json!({"G": {"G": "ABCD"}}),
    ] {
        assert_eq!(encode(copybook, fields).unwrap(), b"ABCD");
    }
    assert_type_mismatch(copybook, json!({"G": ["ABCD"]}));
}

#[test]
fn filler_siblings_share_their_only_key_where_it_fits() {
    // A hand-written `FILLER` key stands for every FILLER its value can fill.
    let same = "01 R.\n 05 FILLER PIC X(2).\n 05 A PIC X.\n 05 FILLER PIC X(2).";
    assert_eq!(
        encode(same, json!({"FILLER": "-", "A": "A"})).unwrap(),
        b"- A- "
    );
    let mixed = "01 R.\n 05 FILLER PIC X(2).\n 05 FILLER.\n 10 A PIC X(2).";
    assert_eq!(
        encode(mixed, json!({"FILLER": {"A": "AB"}})).unwrap(),
        b"  AB"
    );
    assert_round_trip(same, b"  A  ");
    assert_round_trip(mixed, b"  AB");
}

#[test]
fn field_may_share_its_record_name() {
    let scalar = "01 R.\n 05 R PIC X(4).";
    for fields in [json!({"R": "ABCD"}), json!({"R": {"R": "ABCD"}})] {
        assert_eq!(encode(scalar, fields).unwrap(), b"ABCD");
    }
    let group = "01 R.\n 05 R.\n 10 A PIC X(2).\n 05 B PIC X(2).";
    assert_round_trip(group, b"ABCD");
}

// --- Fields outside the record ---------------------------------------------

/// Place TR just after the maximum table extent. A valid layout reserves
/// its bytes, while an inconsistent schema claims the table ends the record.
fn schema_with_storage_after_odo(
    tail: &str,
    reserve_tail: bool,
) -> Result<Schema, Box<dyn std::error::Error>> {
    let mut schema = parse_copybook(&format!(
        "01 R.\n 05 N PIC 9.\n 05 TR {tail}.\n 05 T PIC X(4) OCCURS 1 TO 5 DEPENDING ON N."
    ))?;
    let [root] = schema.fields.as_mut_slice() else {
        return Err("expected one root".into());
    };
    let [_, trailer, table] = root.children.as_mut_slice() else {
        return Err("expected counter, trailer and table".into());
    };
    if !matches!(table.occurs, Some(Occurs::ODO { .. })) {
        return Err("expected variable table".into());
    }
    table.offset = 1;
    trailer.offset = 21;
    if !reserve_tail {
        schema.lrecl_fixed = Some(21);
    }
    Ok(schema)
}

#[test]
fn variable_record_preserves_absolute_trailer_after_a_short_table()
-> Result<(), Box<dyn std::error::Error>> {
    let schema = schema_with_storage_after_odo("PIC X(2)", true)?;
    let record = json!({"fields": {"N": "2", "T": ["AAAA", "BBBB"], "TR": "ZZ"}});
    let bytes = encode_record(&schema, &record, &options(RecordFormat::RDW))?;
    let expected = [b"\x00\x17\x00\x002AAAABBBB".as_slice(), &[0; 12], b"ZZ"].concat();
    if bytes != expected {
        return Err(format!("trailer lost or shifted: {bytes:?}").into());
    }
    Ok(())
}

const TAIL_FIELDS: [(&str, &str); 9] = [
    ("PIC X(2)", "ZZ"),
    ("PIC 9(2)", "12"),
    ("PIC 9(2) BLANK WHEN ZERO", "00"),
    ("PIC S9(2) SIGN IS TRAILING SEPARATE", "-12"),
    ("PIC S9(3) COMP-3", "12"),
    ("PIC ZZ9", "12"),
    ("COMP-1", "1.5"),
    ("COMP-2", "1.5"),
    ("PIC X OCCURS 2 TIMES", ""),
];

#[test]
fn storage_beyond_a_short_variable_record_is_an_error() -> Result<(), Box<dyn std::error::Error>> {
    for (tail, text) in TAIL_FIELDS {
        let schema = schema_with_storage_after_odo(tail, false)?;
        let value = if text.is_empty() {
            json!(["Y", "Z"])
        } else {
            json!(text)
        };
        let record = json!({"fields": {"N": "2", "T": ["AAAA", "BBBB"], "TR": value}});
        for format in [RecordFormat::RDW, RecordFormat::Vb] {
            let options = options(format).with_bwz_encode(true);
            let error = encode_record(&schema, &record, &options)
                .err()
                .ok_or("accepted out-of-bounds field")?;
            if error.code != ErrorCode::CBKE521_ARRAY_LEN_OOB {
                return Err(format!("{tail}: {error}").into());
            }
        }
    }
    Ok(())
}

#[test]
fn binary_storage_beyond_a_short_variable_record_is_an_error()
-> Result<(), Box<dyn std::error::Error>> {
    let schema = schema_with_storage_after_odo("PIC S9(4) COMP", false)?;
    let record = json!({"fields": {"N": "2", "T": ["AAAA", "BBBB"], "TR": 7}});
    let error = encode_record(&schema, &record, &options(RecordFormat::RDW))
        .err()
        .ok_or("accepted out-of-bounds COMP")?;
    if error.code != ErrorCode::CBKE521_ARRAY_LEN_OOB {
        return Err(error.into());
    }
    Ok(())
}

#[test]
fn worker_pool_reports_storage_beyond_the_record_without_hanging()
-> Result<(), Box<dyn std::error::Error>> {
    let schema = schema_with_storage_after_odo("PIC S9(2) SIGN IS TRAILING SEPARATE", false)?;
    let line = r#"{"fields":{"N":"2","T":["AAAA","BBBB"],"TR":"-12"}}"#;
    let input = format!("{line}\n{line}\n{line}\n");
    let mut output = Vec::new();
    let summary = encode_jsonl_to_file(
        &schema,
        input.as_bytes(),
        &mut output,
        &options(RecordFormat::RDW).with_threads(2),
    )?;
    if summary.records_with_errors != 3 || summary.records_processed != 0 || !output.is_empty() {
        return Err(format!("invalid worker accounting: {summary:?}, output: {output:?}").into());
    }
    Ok(())
}

// --- Text framing ----------------------------------------------------------

fn assert_text_refused(copybook: &str, fields: Value, options: &EncodeOptions) {
    let error = encode_with(copybook, fields, options).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKR101_FIXED_RECORD_ERROR);
}

#[test]
fn text_payload_containing_line_feed_is_refused() {
    let binary = "01 R.\n 05 N PIC 9(4) COMP.\n 05 A PIC X(2).";
    for terminator in [TextTerminator::Lf, TextTerminator::Crlf] {
        let options = options(RecordFormat::Text).with_text_terminator(terminator);
        assert_text_refused(binary, json!({"N": 10, "A": "AB"}), &options);
        assert_text_refused(TEXT, json!({"A": "AB\nCD"}), &options);
    }
}

#[test]
fn text_payload_ending_in_carriage_return_needs_crlf() {
    // COMP-3 holds -120 as 12 0D: the sign nibble makes the last byte a CR.
    let copybook = "01 R.\n 05 C PIC S9(3) COMP-3.";
    let lf = options(RecordFormat::Text);
    assert_text_refused(copybook, json!({"C": "-120"}), &lf);

    let crlf = lf.clone().with_text_terminator(TextTerminator::Crlf);
    assert_eq!(
        encode_with(copybook, json!({"C": "-120"}), &crlf).unwrap(),
        [0x12, 0x0D, 0x0D, 0x0A]
    );
    // A CR that does not touch the terminator is ordinary data.
    assert_eq!(
        encode_with(TEXT, json!({"A": "A\rBCD"}), &lf).unwrap(),
        b"A\rBCD\n"
    );
}

#[test]
fn text_raw_replay_refuses_unframeable_payload() {
    let schema = parse_copybook("01 R.\n 05 A PIC X(3).").unwrap();
    let options = options(RecordFormat::Text).with_use_raw(true);
    // Base64 of "A\nB" and "AB\r".
    for raw in ["QQpC", "QUIN"] {
        let record = json!({"fields": {"A": "ABC"}, "raw_b64": raw});
        let error = encode_record(&schema, &record, &options).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKR101_FIXED_RECORD_ERROR);
    }
}

#[test]
fn write_record_refuses_unframeable_text_before_writing() {
    for payload in [&b"A\nB"[..], b"AB\r"] {
        let mut output = Vec::new();
        let error = write_record(&mut output, payload, RecordFormat::Text).unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKR101_FIXED_RECORD_ERROR);
        assert!(output.is_empty());
    }
}

// --- Float text ------------------------------------------------------------

#[test]
fn float_text_beyond_the_field_range_is_an_overflow() {
    for (copybook, text) in [
        ("01 R.\n 05 F COMP-1.", "1e39"),
        ("01 R.\n 05 F COMP-1.", "-1e39"),
        ("01 R.\n 05 F COMP-2.", "1e309"),
    ] {
        let error = encode(copybook, json!({ "F": text })).unwrap_err();
        assert_eq!(
            error.code,
            ErrorCode::CBKE531_FLOAT_ENCODE_OVERFLOW,
            "{text}"
        );
    }
}

#[test]
fn float_text_in_range_or_naming_infinity_is_encoded() {
    let copybook = "01 R.\n 05 F COMP-1.";
    for (text, expected) in [
        ("1.5", [0x3F, 0xC0, 0, 0]),
        ("3.4028235e38", [0x7F, 0x7F, 0xFF, 0xFF]),
        ("-inf", [0xFF, 0x80, 0, 0]),
    ] {
        assert_eq!(encode(copybook, json!({ "F": text })).unwrap(), expected);
    }
}
