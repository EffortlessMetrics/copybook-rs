// SPDX-License-Identifier: AGPL-3.0-or-later
#![allow(clippy::expect_used, clippy::unwrap_used)]

//! JSON for REDEFINES views, FILLER items, repeated names and RENAMES aliases.
//!
//! Expected bytes and keys are written out by hand from the COBOL storage rules.

use copybook_codec::lib_api::decode_record_with_raw_data;
use copybook_codec::runtime::ScratchBuffers;
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, RawMode, RecordFormat, decode_record,
    decode_record_with_scratch, encode_record,
};
use copybook_core::{
    Error, ErrorCode, ParseOptions, Schema, parse_copybook, parse_copybook_with_options,
};
use serde_json::{Value, json};

fn decode_options() -> DecodeOptions {
    DecodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(RecordFormat::Fixed)
}

fn encode_options() -> EncodeOptions {
    EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(RecordFormat::Fixed)
}

fn encode(copybook: &str, fields: &Value) -> Result<Vec<u8>, Error> {
    let schema = parse_copybook(copybook).unwrap();
    encode_record(&schema, &json!({ "fields": fields }), &encode_options())
}

/// Decode through both traversals, which must agree.
fn decode_with(schema: &Schema, data: &[u8], options: &DecodeOptions) -> Value {
    let standard = decode_record(schema, data, options).unwrap();
    let scratch =
        decode_record_with_scratch(schema, data, options, &mut ScratchBuffers::new()).unwrap();
    assert_eq!(standard["fields"], scratch["fields"]);
    standard["fields"].clone()
}

fn decode(copybook: &str, data: &[u8]) -> Value {
    decode_with(&parse_copybook(copybook).unwrap(), data, &decode_options())
}

fn filler_schema(copybook: &str) -> Schema {
    parse_copybook_with_options(copybook, &ParseOptions::new().with_emit_filler(true)).unwrap()
}

fn assert_ambiguous(copybook: &str, fields: &Value) {
    let error = encode(copybook, fields).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKE501_JSON_TYPE_MISMATCH);
    assert!(error.message.contains("Ambiguous REDEFINES"), "{error}");
}

// --- REDEFINES views are counted per containing object -----------------------

const IN_TABLE: &str =
    "01 R.\n 05 T OCCURS 2 TIMES.\n 10 A PIC X(4).\n 10 B REDEFINES A PIC 9(4).\n 10 C PIC X.";

#[test]
fn each_table_element_chooses_its_own_view() {
    for fields in [
        json!({"T": [{"A": "1111", "C": "x"}, {"A": "2222", "C": "y"}]}),
        json!({"T": [{"B": "1111", "C": "x"}, {"B": "2222", "C": "y"}]}),
        json!({"T": [{"A": "1111", "C": "x"}, {"A": null, "B": "2222", "C": "y"}]}),
    ] {
        assert_eq!(encode(IN_TABLE, &fields).unwrap(), b"1111x2222y");
    }
}

#[test]
fn table_element_with_two_or_no_views_is_rejected() {
    assert_ambiguous(
        IN_TABLE,
        &json!({"T": [{"A": "1111", "C": "x"}, {"A": "2222", "B": "3333", "C": "y"}]}),
    );
    let error = encode(IN_TABLE, &json!({"T": [{"A": "1111"}, {"C": "y"}]})).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKE501_JSON_TYPE_MISMATCH);
    // The second element starts at byte 5.
    assert_eq!(error.context.unwrap().byte_offset, Some(5));
}

#[test]
fn same_named_views_in_other_groups_do_not_compete() {
    let copybook = "01 R.\n 05 G1.\n 10 A PIC X(2).\n 10 B REDEFINES A PIC 9(2).\n 05 G2.\n 10 C PIC X(2).\n 10 B REDEFINES C PIC 9(2).";
    for (fields, bytes) in [
        (json!({"G1": {"A": "ab"}, "G2": {"B": "12"}}), b"ab12"),
        (json!({"G1": {"B": "12"}, "G2": {"C": "cd"}}), b"12cd"),
    ] {
        assert_eq!(encode(copybook, &fields).unwrap(), bytes);
    }
    assert_ambiguous(
        copybook,
        &json!({"G1": {"A": "ab"}, "G2": {"C": "cd", "B": "12"}}),
    );
}

#[test]
fn views_nested_in_an_omitted_view_are_not_required() {
    let copybook = "01 R.\n 05 V1.\n 10 C PIC X(4).\n 05 V2 REDEFINES V1.\n 10 A PIC X(4).\n 10 B REDEFINES A PIC 9(4).";
    for fields in [
        json!({"V1": {"C": "wxyz"}, "V2": null}),
        json!({"V1": {"C": "wxyz"}}),
    ] {
        assert_eq!(encode(copybook, &fields).unwrap(), b"wxyz");
    }
    assert_eq!(
        encode(copybook, &json!({"V1": null, "V2": {"B": "1234"}})).unwrap(),
        b"1234"
    );
}

#[test]
fn level_01_views_are_told_apart_by_their_fields() {
    let copybook = "01 R1.\n 05 A PIC X(4).\n 01 R2 REDEFINES R1.\n 05 B PIC 9(4).";
    assert_eq!(decode(copybook, b"1234"), json!({"A": "1234", "B": "1234"}));
    assert_eq!(
        encode(copybook, &json!({"A": "abcd", "B": null})).unwrap(),
        b"abcd"
    );
    assert_eq!(
        encode(copybook, &json!({"A": null, "B": "1234"})).unwrap(),
        b"1234"
    );
    assert_ambiguous(copybook, &json!({"A": "abcd", "B": "1234"}));
}

#[test]
fn flattened_children_count_as_their_group_view() {
    let copybook = "01 R.\n 05 A PIC X(4).\n 05 G REDEFINES A.\n 10 B PIC X(2).\n 10 C PIC X(2).";
    assert_eq!(
        encode(
            copybook,
            &json!({"A": null, "B": "wx", "C": "yz", "G": null})
        )
        .unwrap(),
        b"wxyz"
    );
    // These children would silently overwrite `A`.
    assert_ambiguous(
        copybook,
        &json!({"A": "abcd", "B": "wx", "C": "yz", "G": null}),
    );
}

#[test]
fn a_view_of_a_view_belongs_to_the_same_cluster() {
    let copybook =
        "01 R.\n 05 A PIC X(2).\n 05 B REDEFINES A PIC 9(2).\n 05 C REDEFINES B PIC X(2).";
    assert_eq!(encode(copybook, &json!({"C": "xy"})).unwrap(), b"xy");
    assert_ambiguous(copybook, &json!({"A": "ab", "C": "xy"}));
}

#[test]
fn a_synchronized_view_belongs_to_the_cluster_of_its_owner() {
    // `B` starts at the first halfword boundary inside `A`.
    let copybook = "01 R.\n 05 X PIC X.\n 05 A PIC X(4).\n 05 B REDEFINES A PIC S9(4) COMP SYNC.\n 05 Z PIC X(2).";
    assert_eq!(
        encode(
            copybook,
            &json!({"X": "x", "A": "abcd", "B": null, "Z": "zz"})
        )
        .unwrap(),
        b"xabcdzz"
    );
    assert_eq!(
        encode(
            copybook,
            &json!({"X": "x", "A": null, "B": 25187, "Z": "zz"})
        )
        .unwrap(),
        b"x\0bc\0zz"
    );
    assert_ambiguous(
        copybook,
        &json!({"X": "x", "A": "EDIT", "B": 25187, "Z": "zz"}),
    );
}

#[test]
fn views_of_a_synchronized_view_and_table_elements_share_the_owners_cluster() {
    let chain = "01 R.\n 05 X PIC X.\n 05 A PIC X(4).\n 05 B REDEFINES A PIC S9(4) COMP SYNC.\n 05 C REDEFINES B PIC X(2).\n 05 D REDEFINES A PIC 9(4).";
    assert_eq!(
        encode(chain, &json!({"X": "x", "D": "1234"})).unwrap(),
        b"x1234"
    );
    assert_ambiguous(chain, &json!({"X": "x", "A": "abcd", "C": "yz"}));
    assert_ambiguous(chain, &json!({"X": "x", "C": "yz", "D": "1234"}));

    let table = "01 R.\n 05 T OCCURS 2 TIMES.\n 10 X PIC X.\n 10 A PIC X(5).\n 10 B REDEFINES A PIC S9(4) COMP SYNC.";
    let elements = json!({"T": [{"X": "x", "A": "abcde", "B": null}, {"X": "y", "A": "fghij"}]});
    assert_eq!(encode(table, &elements).unwrap(), b"xabcdeyfghij");
    assert_ambiguous(
        table,
        &json!({"T": [{"X": "x", "A": "abcde"}, {"X": "y", "A": "fghij", "B": 1}]}),
    );
}

#[test]
fn a_null_floating_point_view_does_not_overwrite_the_view_in_use() {
    for (copybook, fields, bytes) in [
        (
            "01 R.\n 05 A PIC X(4).\n 05 F REDEFINES A COMP-1.",
            json!({"A": "abcd", "F": null}),
            &b"abcd"[..],
        ),
        (
            "01 R.\n 05 A PIC X(8).\n 05 G REDEFINES A.\n 10 F COMP-2.",
            json!({"A": "abcdefgh", "F": null, "G": null}),
            b"abcdefgh",
        ),
        (
            "01 R.\n 05 T OCCURS 2 TIMES.\n 10 A PIC X(8).\n 10 F REDEFINES A COMP-2.",
            json!({"T": [{"A": "abcdefgh", "F": null}, {"A": "ijklmnop", "F": null}]}),
            b"abcdefghijklmnop",
        ),
        (
            "01 R.\n 05 F COMP-1.\n 05 A REDEFINES F PIC X(4).",
            json!({"F": null, "A": "abcd"}),
            b"abcd",
        ),
    ] {
        assert_eq!(encode(copybook, &fields).unwrap(), bytes);
    }
    // Outside a REDEFINES cluster null still means NaN.
    assert_eq!(
        encode("01 R.\n 05 F COMP-1.", &json!({"F": null})).unwrap(),
        f32::NAN.to_be_bytes()
    );
}

// --- Names repeated across level-01 records ----------------------------------

#[test]
fn names_repeated_across_records_keep_their_own_values() {
    let copybook = "01 R1.\n 05 A PIC X(2).\n 05 N PIC 9.\n 01 R2.\n 05 A PIC X(2).\n 05 N PIC 9.";
    let fields = json!({"A": "ab", "N": "1", "A__dup2": "cd", "N__dup2": "2"});
    assert_eq!(decode(copybook, b"ab1cd2"), fields);
    assert_eq!(encode(copybook, &fields).unwrap(), b"ab1cd2");
}

// --- FILLER ------------------------------------------------------------------

#[test]
fn supplied_filler_is_encoded_under_either_schema() {
    let copybook = "01 R.\n 05 X PIC X(3).\n 05 FILLER PIC X(3).\n 05 Y PIC X.\n 05 FILLER PIC X.";
    let fields = json!({"X": "AB1", "_filler_00000003": "XYZ", "Y": "C", "_filler_00000007": "D"});
    let options = decode_options().with_emit_filler(true);
    for schema in [parse_copybook(copybook).unwrap(), filler_schema(copybook)] {
        assert_eq!(decode_with(&schema, b"AB1XYZCD", &options), fields);
        assert_eq!(
            encode_record(&schema, &json!({ "fields": fields }), &encode_options()).unwrap(),
            b"AB1XYZCD"
        );
    }
}

#[test]
fn filler_keys_in_a_table_use_the_first_element_offset() {
    let copybook = "01 R.\n 05 K PIC X.\n 05 T OCCURS 2 TIMES.\n 10 A PIC X.\n 10 FILLER PIC X.";
    let schema = parse_copybook(copybook).unwrap();
    let fields = json!({"K": "k", "T": [
        {"A": "a", "_filler_00000002": "1"},
        {"A": "b", "_filler_00000002": "2"},
    ]});
    let options = decode_options().with_emit_filler(true);
    assert_eq!(decode_with(&schema, b"ka1b2", &options), fields);
    assert_eq!(encode(copybook, &fields).unwrap(), b"ka1b2");
}

#[test]
fn omitted_text_filler_is_blank_in_the_record_codepage() {
    let copybook = "01 R.\n 05 A PIC X.\n 05 FILLER PIC X(2).\n 05 T OCCURS 2 TIMES.\n 10 B PIC X.\n 10 FILLER PIC X.\n 05 FILLER PIC X OCCURS 2 TIMES.";
    let fields = json!({"A": "a", "T": [{"B": "b"}, {"B": "c"}]});
    assert_eq!(encode(copybook, &fields).unwrap(), b"a  b c   ");

    let schema = parse_copybook(copybook).unwrap();
    let options = encode_options().with_codepage(Codepage::CP037);
    assert_eq!(
        encode_record(&schema, &json!({ "fields": fields }), &options).unwrap(),
        [0x81, 0x40, 0x40, 0x82, 0x40, 0x83, 0x40, 0x40, 0x40]
    );
}

#[test]
fn omitted_tables_without_named_fields_are_blank() {
    let copybook = "01 R.\n 05 K PIC X.\n 05 FILLER OCCURS 2 TIMES.\n 10 FILLER PIC X(1).\n 10 FILLER OCCURS 2 TIMES.\n 15 FILLER PIC X.\n 05 Z PIC X.";
    let fields = decode(copybook, b"k      z");
    assert_eq!(fields, json!({"K": "k", "Z": "z"}));
    assert_eq!(encode(copybook, &fields).unwrap(), b"k      z");
}

#[test]
fn filler_of_an_unused_view_does_not_blank_the_view_in_use() {
    let copybook =
        "01 R.\n 05 A PIC X(4).\n 05 G REDEFINES A.\n 10 B PIC X(2).\n 10 FILLER PIC X(2).";
    assert_eq!(encode(copybook, &json!({"A": "abcd"})).unwrap(), b"abcd");
    assert_eq!(
        encode(copybook, &json!({"G": {"B": "wx"}})).unwrap(),
        b"wx  "
    );
}

#[test]
fn raw_replay_keeps_bytes_that_another_view_calls_filler() {
    let copybook =
        "01 R.\n 05 A PIC X(4).\n 05 G REDEFINES A.\n 10 B PIC X(2).\n 10 FILLER PIC X(2).";
    let schema = parse_copybook(copybook).unwrap();
    let frame = b"\0\x04\0\0abcd";
    let options = decode_options()
        .with_format(RecordFormat::RDW)
        .with_emit_raw(RawMode::RecordRDW);
    let decoded =
        decode_record_with_raw_data(&schema, &frame[4..], &options, Some(frame), 0).unwrap();
    let options = encode_options()
        .with_format(RecordFormat::RDW)
        .with_use_raw(true);
    assert_eq!(encode_record(&schema, &decoded, &options).unwrap(), frame);
}

#[test]
fn named_fields_in_filler_groups_are_decoded_and_encoded() {
    let copybook = "01 R.\n 05 K PIC X.\n 05 FILLER.\n 10 A PIC X(2).\n 10 FILLER PIC X.\n 10 B PIC X(2).\n 05 FILLER.\n 10 A PIC X.\n 05 Z PIC X.";
    let fields = json!({"K": "k", "A": "ab", "B": "cd", "A__dup2": "e", "Z": "z"});
    assert_eq!(decode(copybook, b"kab cdez"), fields);
    assert_eq!(encode(copybook, &fields).unwrap(), b"kab cdez");

    let wrapped = json!({"K": "k", "_filler_00000001": {"A": "ab", "_filler_00000003": "-", "B": "cd"}, "_filler_00000006": {"A": "e"}, "Z": "z"});
    let options = decode_options().with_emit_filler(true);
    assert_eq!(
        decode_with(&filler_schema(copybook), b"kab-cdez", &options),
        wrapped
    );
    assert_eq!(encode(copybook, &wrapped).unwrap(), b"kab-cdez");
}

#[test]
fn a_filler_record_keeps_its_named_fields() {
    let copybook = "01 FILLER.\n 05 A PIC X(2).";
    assert_eq!(decode(copybook, b"ab"), json!({"A": "ab"}));
    assert_eq!(encode(copybook, &json!({"A": "ab"})).unwrap(), b"ab");
}

#[test]
fn a_filler_table_with_named_fields_is_kept_as_an_array() {
    let copybook =
        "01 R.\n 05 K PIC X.\n 05 FILLER OCCURS 2 TIMES.\n 10 A PIC X.\n 10 FILLER PIC X.";
    let fields = json!({"K": "k", "_filler_00000001": [{"A": "a"}, {"A": "b"}]});
    assert_eq!(decode(copybook, b"ka b "), fields);
    assert_eq!(encode(copybook, &fields).unwrap(), b"ka b ");
}

const FILLER_VIEW: &str = "01 R.\n 05 X PIC X(8).\n 05 FILLER REDEFINES X.\n 10 YR PIC 9(4).\n 10 MD PIC 9(4).\n 05 T PIC X(2).";

#[test]
fn longer_filler_view_preserves_named_tail() -> anyhow::Result<()> {
    for base in ["05 X PIC X(2).", "05 X.\n 10 ID PIC X(2)."] {
        let source = format!(
            "01 R.\n 05 K PIC X.\n {base}\n 05 FILLER REDEFINES X.\n 10 PREFIX-NUM PIC 9(2).\n 10 EXTRA PIC X(2).\n 05 Z PIC X."
        );
        let schema = parse_copybook(&source)?;
        for (emit, data) in [(false, b"KABCDZ"), (true, b"K12CDZ")] {
            let options = decode_options().with_emit_filler(emit);
            let mut decoded = decode_record(&schema, data, &options)?;
            let scratch =
                decode_record_with_scratch(&schema, data, &options, &mut ScratchBuffers::new())?;
            let fields = decoded
                .get("fields")
                .ok_or_else(|| anyhow::anyhow!("missing fields"))?;
            anyhow::ensure!(scratch.get("fields") == Some(fields));
            anyhow::ensure!(fields.get("EXTRA") == Some(&json!("CD")), "{fields}");
            anyhow::ensure!(encode_record(&schema, &decoded, &encode_options())? == data);
            if !emit {
                anyhow::ensure!(fields.get("PREFIX-NUM").is_none());
                let tail = decoded
                    .pointer_mut("/fields/EXTRA")
                    .ok_or_else(|| anyhow::anyhow!("missing tail"))?;
                *tail = json!("EF");
                anyhow::ensure!(encode_record(&schema, &decoded, &encode_options())? == b"KABEFZ");
            }
        }
    }
    Ok(())
}

#[test]
fn nested_filler_extension_skips_a_covered_numeric_child() -> anyhow::Result<()> {
    let source = "01 R.\n 05 K PIC X(4).\n 05 X PIC X(2).\n 05 FILLER REDEFINES X.\n 10 G.\n 15 N PIC 9(2).\n 15 EXTRA PIC X(2).\n 05 Z PIC X(20).";
    let data = include_bytes!("../../../fixtures/corpus/mini_fixed.bin");
    let schema = parse_copybook(source)?;
    let options = decode_options().with_strict_mode(true);
    let mut record = decode_record(&schema, data, &options)?;
    let scratch = decode_record_with_scratch(&schema, data, &options, &mut ScratchBuffers::new())?;
    anyhow::ensure!(record.get("fields") == scratch.get("fields"));
    anyhow::ensure!(record.pointer("/fields/X") == Some(&json!("AL")));
    anyhow::ensure!(record.pointer("/fields/G") == Some(&json!({"EXTRA": "PH"})));
    anyhow::ensure!(encode_record(&schema, &record, &encode_options())? == data);

    let group = record
        .pointer_mut("/fields/G")
        .ok_or_else(|| anyhow::anyhow!("missing G"))?;
    *group = json!({"N": "42", "EXTRA": "PH"});
    let Err(error) = encode_record(&schema, &record, &encode_options()) else {
        anyhow::bail!("nested child replaced the owner's bytes");
    };
    anyhow::ensure!(error.code == ErrorCode::CBKE501_JSON_TYPE_MISMATCH);

    // Only the first occurrence shares the owner's bytes.
    let table = parse_copybook(
        "01 R.\n 05 X PIC X(2).\n 05 FILLER REDEFINES X.\n 10 G OCCURS 2 TIMES.\n 15 N PIC 9(2).\n 15 EXTRA PIC X(2).",
    )?;
    let bytes = b"ALPH12OK";
    let record = decode_record(&table, bytes, &options)?;
    let scratch = decode_record_with_scratch(&table, bytes, &options, &mut ScratchBuffers::new())?;
    anyhow::ensure!(record.get("fields") == scratch.get("fields"));
    anyhow::ensure!(
        record.pointer("/fields/G") == Some(&json!([{"EXTRA":"PH"}, {"N":"12", "EXTRA":"OK"}]))
    );
    anyhow::ensure!(encode_record(&table, &record, &encode_options())? == bytes);

    // Named views and explicitly requested FILLER must still validate N.
    let named = parse_copybook(&source.replace("FILLER", "VIEW"))?;
    for (schema, options) in [
        (&named, options.clone()),
        (&schema, options.with_emit_filler(true)),
    ] {
        for result in [
            decode_record(schema, data, &options),
            decode_record_with_scratch(schema, data, &options, &mut ScratchBuffers::new()),
        ] {
            let Err(error) = result else {
                anyhow::bail!("invalid numeric value accepted in an explicit view");
            };
            anyhow::ensure!(error.code == ErrorCode::CBKD411_ZONED_BAD_SIGN, "{error}");
        }
    }
    Ok(())
}

#[test]
fn longer_filler_view_checks_the_shared_prefix() -> anyhow::Result<()> {
    for view in [
        "05 FILLER REDEFINES X.\n 10 BOTH PIC X(4).",
        "05 FILLER REDEFINES X OCCURS 2 TIMES.\n 10 BOTH PIC X(2).",
    ] {
        let source = format!("01 R.\n 05 X PIC X(2).\n {view}\n 05 Z PIC X.");
        let schema = parse_copybook(&source)?;
        let mut record = decode_record(&schema, b"ABCDZ", &decode_options())?;
        anyhow::ensure!(
            encode_record(&schema, &record, &encode_options())? == b"ABCDZ",
            "{record}"
        );
        let owner = record
            .get_mut("fields")
            .and_then(|fields| fields.get_mut("X"))
            .ok_or_else(|| anyhow::anyhow!("missing owner"))?;
        *owner = json!("XX");
        let Err(error) = encode_record(&schema, &record, &encode_options()) else {
            anyhow::bail!("conflicting overlay overwrote its owner");
        };
        anyhow::ensure!(error.code == ErrorCode::CBKE501_JSON_TYPE_MISMATCH);
    }
    Ok(())
}

#[test]
fn a_filler_view_need_not_fit_the_data_it_overlays() {
    for (copybook, fields) in [
        (FILLER_VIEW, json!({"X": "UNKNOWN ", "T": "AA"})),
        (
            "01 R.\n 05 X PIC X(8).\n 05 FILLER REDEFINES X OCCURS 8 TIMES.\n 10 D PIC 9.\n 05 T PIC X(2).",
            json!({"X": "UNKNOWN ", "T": "AA"}),
        ),
        (
            "01 R.\n 05 G.\n 10 K PIC X(8).\n 05 FILLER REDEFINES G.\n 10 YR PIC 9(8).\n 05 T PIC X(2).",
            json!({"G": {"K": "UNKNOWN "}, "T": "AA"}),
        ),
    ] {
        assert_eq!(decode(copybook, b"UNKNOWN AA"), fields);
        assert_eq!(encode(copybook, &fields).unwrap(), b"UNKNOWN AA");
    }
}

#[test]
fn a_group_view_missing_from_the_output_cannot_fail_the_record() {
    let copybook = "01 R.\n 05 G.\n 10 K PIC X(4).\n 05 FILLER REDEFINES G.\n 10 N PIC 9(4).";
    let options = decode_options().with_emit_filler(true);
    let schema = parse_copybook(copybook).unwrap();
    assert_eq!(
        decode_with(&schema, b"abcd", &options),
        json!({"G": {"K": "abcd"}})
    );
}

#[test]
fn a_filler_view_can_supply_the_bytes_when_its_owner_is_null() {
    assert_eq!(
        encode(
            FILLER_VIEW,
            &json!({"X": null, "YR": "2026", "MD": "0101", "T": "BB"})
        )
        .unwrap(),
        b"20260101BB"
    );
    // Without the FILLER key these are values of their own, not a copy of `X`.
    assert_ambiguous(
        FILLER_VIEW,
        &json!({"X": "20260101", "YR": "2027", "MD": "0101", "T": "BB"}),
    );
}

#[test]
fn a_filler_view_round_trips_with_and_without_emit_filler() {
    let views = [
        " 05 FILLER REDEFINES X.\n 10 YR PIC 9(4).\n 10 MD PIC 9(4).",
        " 05 FILLER REDEFINES X PIC X(2).",
        " 05 FILLER REDEFINES X OCCURS 4 TIMES.\n 10 D PIC 9(2).",
        " 05 FILLER REDEFINES X.\n 10 D PIC 9(2) OCCURS 4 TIMES.",
    ];
    for view in views {
        let copybook = format!("01 R.\n 05 X PIC X(8).\n{view}\n 05 T PIC X(2).");
        let data = b"20260101BB";
        assert_eq!(
            decode(&copybook, data),
            json!({"X": "20260101", "T": "BB"}),
            "{view}"
        );
        for emit_filler in [false, true] {
            for schema in [parse_copybook(&copybook).unwrap(), filler_schema(&copybook)] {
                let options = decode_options().with_emit_filler(emit_filler);
                let fields = decode_with(&schema, data, &options);
                assert_eq!(fields.get("_filler_00000000").is_some(), emit_filler);
                let encoded =
                    encode_record(&schema, &json!({ "fields": fields }), &encode_options());
                assert_eq!(encoded.unwrap(), data, "{view}");
            }
        }
    }
}

#[test]
fn an_emitted_filler_view_supplies_the_bytes_when_no_named_view_does() {
    let copybook = "01 R.\n 05 X PIC X(4).\n 05 FILLER REDEFINES X PIC X(4).";
    assert_eq!(
        encode(copybook, &json!({"X": null, "_filler_00000000": "wxyz"})).unwrap(),
        b"wxyz"
    );
}

#[test]
fn fields_of_a_filler_group_yield_their_key_to_a_directly_named_field() {
    let copybook = "01 R.\n 05 FILLER.\n 10 CODE PIC X(3).\n 05 G.\n 10 CODE PIC X(5).\n 05 CODE PIC X(2).\n 01 S.\n 05 CODE PIC X.";
    let fields =
        json!({"CODE": "BB", "G": {"CODE": "60101"}, "CODE__dup2": "s", "CODE__dup3": "202"});
    assert_eq!(decode(copybook, b"20260101BBs"), fields);
    assert_eq!(encode(copybook, &fields).unwrap(), b"20260101BBs");

    let stored = json!({"CODE": "BB", "G": {"CODE": "60101"}});
    assert_eq!(encode(copybook, &stored).unwrap(), b"\0\0\x0060101BB\0");
}

#[test]
fn unnamed_filler_is_neither_decoded_nor_validated() {
    // 0xFF is not a valid packed sign, but nobody asked for the FILLER.
    let copybook =
        "01 R.\n 05 K PIC X.\n 05 FILLER PIC S9(3) COMP-3.\n 05 FILLER.\n 10 FILLER PIC X.";
    assert_eq!(decode(copybook, b"k\xFF\xFF "), json!({"K": "k"}));
}

#[test]
fn odo_counter_and_table_are_found_inside_filler_groups() {
    let copybook =
        "01 R.\n 05 FILLER.\n 10 CNT PIC 9.\n 05 T PIC X(2) OCCURS 1 TO 3 TIMES DEPENDING ON CNT.";
    let schema = parse_copybook(copybook).unwrap();
    let options = encode_options().with_format(RecordFormat::RDW);
    let fields = json!({"CNT": "2", "T": ["ab", "cd"]});
    assert_eq!(
        encode_record(&schema, &json!({ "fields": fields }), &options).unwrap(),
        b"\0\x05\0\x002abcd"
    );
    let mismatch = json!({"fields": {"CNT": "1", "T": ["ab", "cd"]}});
    assert_eq!(
        encode_record(&schema, &mismatch, &options)
            .unwrap_err()
            .code,
        ErrorCode::CBKE521_ARRAY_LEN_OOB
    );
}

#[test]
fn odo_counter_may_be_outside_the_group_that_holds_the_table() {
    // The first `CNT` belongs to another group; the nearest one governs `T`.
    for (copybook, data, fields) in [
        (
            "01 R.\n 05 CNT PIC 9(1).\n 05 FILLER.\n 10 T PIC X(3) OCCURS 1 TO 3 TIMES DEPENDING ON CNT.",
            &b"2AAABBB"[..],
            json!({"CNT": "2", "T": ["AAA", "BBB"]}),
        ),
        (
            "01 R.\n 05 CNT PIC 9(1).\n 05 G.\n 10 T PIC X(3) OCCURS 1 TO 3 TIMES DEPENDING ON CNT.",
            b"2AAABBB",
            json!({"CNT": "2", "G": {"T": ["AAA", "BBB"]}}),
        ),
        (
            "01 R.\n 05 H.\n 10 CNT PIC 9(1).\n 05 G.\n 10 CNT PIC 9(1).\n 10 FILLER.\n 15 T PIC X(3) OCCURS 1 TO 3 TIMES DEPENDING ON CNT.",
            b"32AAABBB",
            json!({"H": {"CNT": "3"}, "G": {"CNT": "2", "T": ["AAA", "BBB"]}}),
        ),
    ] {
        let schema = parse_copybook(copybook).unwrap();
        let options = decode_options().with_format(RecordFormat::RDW);
        assert_eq!(decode_with(&schema, data, &options), fields);
    }
}

// --- RENAMES over non-text storage -------------------------------------------

#[test]
fn alias_over_non_text_storage_is_null() {
    // 0x12 0x3C is +123 packed; 0x81 is not ASCII text.
    for (usage, bytes, value) in [
        ("PIC S9(3) COMP-3", &[0x12, 0x3C][..], json!("123")),
        ("PIC S9(4) COMP", &[0x00, 0x81][..], json!("129")),
    ] {
        let copybook = format!(
            "01 R.\n 05 A PIC X(2).\n 05 N {usage}.\n 05 Z PIC X.\n 66 BOTH RENAMES A THRU N.\n 66 TEXT RENAMES A."
        );
        let data = [b"ab", bytes, b"z"].concat();
        let fields = decode(&copybook, &data);
        assert_eq!(
            fields,
            json!({"A": "ab", "N": value, "Z": "z", "BOTH": null, "TEXT": "ab"})
        );
        assert_eq!(encode(&copybook, &fields).unwrap(), data);
    }
}

#[test]
fn alias_over_a_group_holding_packed_storage_is_null() {
    let copybook = "01 R.\n 05 G.\n 10 A PIC X.\n 10 N PIC S9(3) COMP-3.\n 05 H.\n 10 B PIC X(2).\n 66 GA RENAMES G.\n 66 HA RENAMES H.";
    let fields = decode(copybook, b"a\x12\x3Cbb");
    assert_eq!(fields["GA"], Value::Null);
    assert_eq!(fields["HA"], json!("bb"));
}
