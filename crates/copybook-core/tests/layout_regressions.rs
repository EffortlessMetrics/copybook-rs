// SPDX-License-Identifier: AGPL-3.0-or-later
//! Layout regressions: scoped REDEFINES resolution, overlay isolation,
//! SYNCHRONIZED slack bytes, record-size limits, and nested RENAMES checks.
//!
//! Expected offsets are worked out by hand from the COBOL storage rules. The
//! SYNCHRONIZED cases follow "SYNCHRONIZED clause" and "Slack bytes within
//! records" in the IBM Enterprise COBOL for z/OS Language Reference.
#![allow(clippy::unwrap_used, clippy::expect_used)]

use copybook_core::{
    ErrorCode, Feature, FeatureFlags, ParseOptions, Schema, parse_copybook,
    parse_copybook_with_feature_flags,
};

/// `HashMap` iteration order varies per map, so a nondeterministic lookup needs
/// repeated parses to show up.
const REPEATS: usize = 40;

fn assert_layout(copybook: &str, lrecl: u32, expected: &[(&str, u32, u32)]) {
    for _ in 0..REPEATS {
        let schema = parse_copybook(copybook).unwrap();
        for &(path, offset, len) in expected {
            assert_eq!(
                span(&schema, path),
                (offset, len),
                "(offset, len) of {path}"
            );
        }
        assert_eq!(schema.lrecl_fixed, Some(lrecl), "LRECL");
    }
}

fn span(schema: &Schema, path: &str) -> (u32, u32) {
    let field = schema.find_field(path).expect(path);
    (field.offset, field.len)
}

fn error_code(copybook: &str) -> ErrorCode {
    parse_copybook(copybook).unwrap_err().code
}

// --- REDEFINES target scope -------------------------------------------------

#[test]
fn redefines_target_is_the_preceding_sibling_when_names_repeat() {
    assert_layout(
        r"
       01 REC.
          05 HDR.
             10 KEY-X    PIC X(4).
             10 KEY-ALT  REDEFINES KEY-X PIC X(4).
          05 BODY.
             10 KEY-X    PIC X(6).
             10 KEY-ALT2 REDEFINES KEY-X PIC 9(6).
          05 TRLR        PIC X(2).
    ",
        12,
        &[
            ("REC.HDR.KEY-ALT", 0, 4),
            ("REC.BODY.KEY-X", 4, 6),
            ("REC.BODY.KEY-ALT2", 4, 6),
            ("REC.TRLR", 10, 2),
        ],
    );
}

#[test]
fn longer_overlay_of_repeated_name_pushes_the_next_field() {
    assert_layout(
        r"
       01 REC.
          05 G1.
             10 D  PIC X(4).
             10 D1 REDEFINES D PIC X(6).
             10 T  PIC X(1).
          05 G2.
             10 D  PIC X(4).
             10 D2 REDEFINES D PIC X(9).
             10 T  PIC X(1).
    ",
        17,
        &[
            ("REC.G1.T", 6, 1),
            ("REC.G2", 7, 10),
            ("REC.G2.D2", 7, 9),
            ("REC.G2.T", 16, 1),
        ],
    );
}

#[test]
fn redefines_inside_unnamed_groups_uses_its_own_group() {
    // Both FILLER groups share the path REC.FILLER.
    let schema = parse_copybook(
        r"
       01 REC.
          05 FILLER.
             10 D  PIC X(4).
             10 D1 REDEFINES D PIC X(4).
          05 FILLER.
             10 D  PIC X(2).
             10 D2 REDEFINES D PIC X(3).
          05 T PIC X.
    ",
    )
    .unwrap();
    let groups = &schema.fields[0].children;
    assert_eq!(groups[0].children[1].offset, 0);
    assert_eq!(groups[1].children[1].offset, 4);
    assert_eq!(groups[2].offset, 7);
    assert_eq!(schema.lrecl_fixed, Some(8));
}

#[test]
fn redefines_of_a_duplicate_sibling_uses_the_nearest_one() {
    let schema = parse_copybook(
        r"
       01 REC.
          05 A PIC X(4).
          05 A PIC X(6).
          05 B REDEFINES A PIC X(6).
    ",
    )
    .unwrap();
    assert_eq!(span(&schema, "REC.B"), (4, 6));
    assert_eq!(schema.lrecl_fixed, Some(10));
}

#[test]
fn redefines_chain_through_a_group_view() {
    // "Multiple redefinitions can use the name of the preceding definition."
    assert_layout(
        r"
       01 REC.
          05 PRE PIC X(3).
          05 A   PIC X(4).
          05 B   REDEFINES A.
             10 B1 PIC X(2).
             10 B2 PIC X(2).
          05 C   REDEFINES B PIC 9(4).
          05 T   PIC X.
    ",
        8,
        &[("REC.B.B2", 5, 2), ("REC.C", 3, 4), ("REC.T", 7, 1)],
    );
}

#[test]
fn redefines_target_outside_scope_is_rejected_when_ambiguous() {
    assert_eq!(
        error_code(
            r"
       01 REC.
          05 G1.
             10 D PIC X(4).
          05 G2.
             10 D PIC X(4).
          05 E REDEFINES D PIC X(4).
    "
        ),
        ErrorCode::CBKP001_SYNTAX
    );
}

#[test]
fn redefines_target_before_the_enclosing_group_is_rejected() {
    // E would have to start before the group that contains it.
    assert_eq!(
        error_code(
            r"
       01 REC.
          05 D PIC X(4).
          05 G.
             10 E REDEFINES D PIC X(4).
    "
        ),
        ErrorCode::CBKP001_SYNTAX
    );
}

// --- Overlay isolation ------------------------------------------------------

#[test]
fn inner_redefines_in_one_view_does_not_shift_the_next_view() {
    assert_layout(
        r"
       01 REC.
          05 BODY  PIC X(20).
          05 VIEW1 REDEFINES BODY.
             10 DT   PIC X(4).
             10 DT-N REDEFINES DT PIC 9(4).
             10 R1   PIC X(3).
          05 VIEW2 REDEFINES BODY.
             10 E PIC X(5).
             10 F PIC X(5).
          05 T PIC X.
    ",
        21,
        &[
            ("REC.VIEW1.DT-N", 0, 4),
            ("REC.VIEW1.R1", 4, 3),
            ("REC.VIEW2", 0, 10),
            ("REC.VIEW2.E", 0, 5),
            ("REC.VIEW2.F", 5, 5),
            ("REC.T", 20, 1),
        ],
    );
}

#[test]
fn inner_redefines_in_the_target_group_does_not_shift_the_overlay() {
    assert_layout(
        r"
       01 REC.
          05 KEY-X  PIC X(2).
          05 BODY-1.
             10 DATE-X PIC X(6).
             10 DATE-N REDEFINES DATE-X PIC 9(6).
          05 BODY-2 REDEFINES BODY-1.
             10 P PIC X(3).
             10 Q PIC X(3).
          05 TRLR PIC X(2).
    ",
        10,
        &[
            ("REC.BODY-2", 2, 6),
            ("REC.BODY-2.P", 2, 3),
            ("REC.BODY-2.Q", 5, 3),
            ("REC.TRLR", 8, 2),
        ],
    );
}

#[test]
fn level_01_overlay_of_a_record_with_an_inner_redefines() {
    assert_layout(
        r"
       01 BASE-REC.
          05 KEY-X  PIC X(2).
          05 DATE-X PIC X(6).
          05 DATE-N REDEFINES DATE-X PIC 9(6).
       01 ALT-REC REDEFINES BASE-REC.
          05 P PIC X(4).
          05 Q PIC X(4).
    ",
        8,
        &[("ALT-REC.P", 0, 4), ("ALT-REC.Q", 4, 4)],
    );
}

// --- ODO counter precedence -------------------------------------------------

#[test]
fn odo_counter_precedence_uses_declaration_order() {
    assert_layout(
        r"
       01 R1.
          05 CNT PIC 9.
          05 T1 PIC X OCCURS 1 TO 3 DEPENDING ON CNT.
       01 R2.
          05 CNT PIC 9.
          05 T2 PIC X OCCURS 1 TO 3 DEPENDING ON CNT.
    ",
        8,
        &[("R1.T1", 1, 1), ("R2.CNT", 4, 1), ("R2.T2", 5, 1)],
    );
}

// --- SYNCHRONIZED -----------------------------------------------------------

#[test]
fn ibm_work_record_slack_bytes() {
    // The worked example in the IBM manual: 2 slack bytes before COMP-PAY and
    // 2 at the end of each occurrence, so 16 bytes per element.
    assert_layout(
        r"
       01 WORK-RECORD.
          05 WORK-CODE PIC X.
          05 COMP-TABLE OCCURS 10 TIMES.
             10 COMP-TYPE  PIC X.
             10 COMP-PAY   PIC S9(4)V99 COMP SYNC.
             10 COMP-HOURS PIC S9(3) COMP SYNC.
             10 COMP-NAME  PIC X(5).
    ",
        161,
        &[
            ("WORK-RECORD.COMP-TABLE", 1, 16),
            ("WORK-RECORD.COMP-TABLE.COMP-TYPE", 1, 1),
            ("WORK-RECORD.COMP-TABLE.COMP-PAY", 4, 4),
            ("WORK-RECORD.COMP-TABLE.COMP-HOURS", 8, 2),
            ("WORK-RECORD.COMP-TABLE.COMP-NAME", 10, 5),
        ],
    );
}

#[test]
fn eight_byte_binary_aligns_to_a_fullword() {
    assert_layout(
        r"
       01 REC.
          05 A PIC X.
          05 B PIC S9(18) COMP SYNC.
          05 C PIC X.
    ",
        13,
        &[("REC.B", 4, 8), ("REC.C", 12, 1)],
    );
}

#[test]
fn doubleword_float_rounds_the_table_stride_to_eight() {
    assert_layout(
        r"
       01 REC.
          05 T OCCURS 2 TIMES.
             10 D COMP-2 SYNC.
             10 X PIC X.
          05 E PIC X.
    ",
        33,
        &[("REC.T", 0, 16), ("REC.T.X", 8, 1), ("REC.E", 32, 1)],
    );
}

#[test]
fn slack_before_a_group_starting_with_a_synchronized_item_precedes_the_group() {
    // IBM's FIELD-L example: the slack is a level-05 item before FIELD-O.
    assert_layout(
        r"
       01 FIELD-L.
          05 FIELD-M PIC XX.
          05 FIELD-N PIC X.
          05 FIELD-O.
             10 FIELD-P PIC S9(6) COMP SYNC.
    ",
        8,
        &[("FIELD-L.FIELD-O", 4, 4), ("FIELD-L.FIELD-O.FIELD-P", 4, 4)],
    );
    // As a table, element 1 starts at 4 and each element is 5 + 3 slack.
    assert_layout(
        r"
       01 REC.
          05 A PIC X.
          05 T OCCURS 3 TIMES.
             10 B PIC S9(8) COMP SYNC.
             10 C PIC X.
    ",
        28,
        &[("REC.T", 4, 8), ("REC.T.B", 4, 4), ("REC.T.C", 8, 1)],
    );
}

#[test]
fn level_01_synchronized_applies_to_every_elementary_item() {
    assert_layout(
        r"
       01 REC SYNC.
          05 A PIC X.
          05 G.
             10 B PIC S9(8) COMP.
    ",
        8,
        &[("REC.G.B", 4, 4)],
    );
}

#[test]
fn synchronized_boundaries_are_measured_from_each_level_01_record() {
    assert_layout(
        r"
       01 A PIC X(5).
       01 B.
          05 X PIC X.
          05 C PIC S9(8) COMP SYNC.
    ",
        13,
        &[("B", 5, 8), ("B.X", 5, 1), ("B.C", 9, 4)],
    );
    // Slack inside a table is measured from the same origin.
    assert_layout(
        r"
       01 A PIC X(5).
       01 B.
          05 X PIC X.
          05 T OCCURS 2 TIMES.
             10 N PIC S9(8) COMP SYNC.
             10 Y PIC X.
    ",
        25,
        &[("B", 5, 20), ("B.T", 9, 8), ("B.T.N", 9, 4)],
    );
}

#[test]
fn level_01_and_77_items_take_no_leading_slack() {
    assert_layout(
        r"
       01 A PIC X(5).
       01 B PIC X(8).
       01 C REDEFINES B.
          05 N PIC S9(8) COMP SYNC.
          05 M PIC X(4).
       77 D PIC S9(8) COMP SYNC.
    ",
        17,
        &[
            ("B", 5, 8),
            ("C", 5, 8),
            ("C.N", 5, 4),
            ("C.M", 9, 4),
            ("D", 13, 4),
        ],
    );
}

#[test]
fn tables_without_synchronized_items_have_no_slack() {
    assert_layout(
        r"
       01 REC.
          05 T OCCURS 3 TIMES.
             10 B PIC S9(8) COMP.
             10 C PIC X.
    ",
        15,
        &[("REC.T", 0, 5)],
    );
}

// --- Record-size limits -----------------------------------------------------

#[test]
fn occurs_on_an_item_without_storage_is_rejected() {
    assert_eq!(
        error_code(
            "       01 R.\n          05 A PIC X.\n          05 G OCCURS 4000000000 TIMES.\n"
        ),
        ErrorCode::CBKP001_SYNTAX
    );
}

#[test]
fn level_01_redefines_counts_toward_the_record_limit() {
    assert_eq!(
        error_code(
            "       01 A PIC X.\n       01 B REDEFINES A PIC X(60000) OCCURS 70000 TIMES.\n"
        ),
        ErrorCode::CBKS141_RECORD_TOO_LARGE
    );
}

// --- Nested RENAMES ---------------------------------------------------------

const NESTED_OCCURS: &str = r"
       01 REC.
          05 G.
             10 T PIC X(2) OCCURS 3 TIMES.
          66 AL RENAMES T.
    ";
const NESTED_IN_TABLE: &str = r"
       01 REC.
          05 G OCCURS 3 TIMES.
             10 T PIC X(2).
          66 AL RENAMES T.
    ";
const NESTED_REDEFINES: &str = r"
       01 REC.
          05 G.
             10 U PIC X(4).
             10 V REDEFINES U PIC 9(4).
          66 AL RENAMES V.
    ";
const NESTED_ODO: &str = r"
       01 REC.
          05 CNT PIC 9.
          05 G.
             10 T PIC X(2) OCCURS 1 TO 3 DEPENDING ON CNT.
          66 AL RENAMES T.
    ";

#[test]
fn nested_renames_applies_the_same_checks_as_a_sibling_range() {
    assert_eq!(
        error_code(NESTED_OCCURS),
        ErrorCode::CBKS607_RENAME_CROSSES_OCCURS
    );
    assert_eq!(
        error_code(NESTED_IN_TABLE),
        ErrorCode::CBKS607_RENAME_CROSSES_OCCURS
    );
    assert_eq!(
        error_code(NESTED_REDEFINES),
        ErrorCode::CBKS609_RENAME_OVER_REDEFINES
    );
    assert_eq!(
        error_code(NESTED_ODO),
        ErrorCode::CBKS612_RENAME_ODO_NOT_SUPPORTED
    );
}

#[test]
fn nested_renames_of_a_plain_group_inside_a_redefines_view() {
    // Neither C nor its children redefine anything, so this is a plain R3 alias.
    let schema = parse_copybook(
        r"
       01 R.
          05 T PIC X.
          05 A PIC X(8).
          05 B REDEFINES A.
             10 C.
                15 C1 PIC X(2).
                15 C2 PIC X(2).
             10 D PIC X(4).
          66 AL RENAMES C.
    ",
    )
    .unwrap();
    let alias = schema.find_field_or_alias("AL").unwrap();
    let resolved = alias.resolved_renames.as_ref().unwrap();
    assert_eq!((resolved.offset, resolved.length), (1, 4));
    assert_eq!(resolved.members, ["R.B.C.C1", "R.B.C.C2"]);
}

#[test]
fn renames_range_over_slack_from_a_level_01_synchronized_is_rejected() {
    // ERROR_CODES.md: CBKS603 rejects positive alignment gaps. The slack byte
    // before B counts whether SYNC is on B or on the record.
    assert_eq!(
        error_code(
            r"
       01 REC SYNC.
          05 A PIC X(3).
          05 B PIC S9(4) COMP.
          05 C PIC X.
          66 AL RENAMES A THRU B.
    "
        ),
        ErrorCode::CBKS603_RENAME_NOT_CONTIGUOUS
    );
}

#[test]
fn nested_renames_with_the_feature_flag() {
    let mut flags = FeatureFlags::default();
    flags.enable(Feature::RenamesR4R6);
    let parse =
        |copybook| parse_copybook_with_feature_flags(copybook, &ParseOptions::default(), &flags);
    let alias_span = |copybook| {
        let schema = parse(copybook).unwrap();
        let alias = schema.find_field_or_alias("AL").unwrap();
        let resolved = alias.resolved_renames.clone().unwrap();
        (resolved.offset, resolved.length)
    };

    // The alias covers the whole table: 3 elements of 2 bytes.
    assert_eq!(alias_span(NESTED_OCCURS), (0, 6));
    assert_eq!(
        alias_span(
            "       01 REC.\n          05 T PIC X(2) OCCURS 3 TIMES.\n          66 AL RENAMES T.\n"
        ),
        (0, 6)
    );
    assert_eq!(alias_span(NESTED_REDEFINES), (0, 4));
    assert_eq!(
        parse(NESTED_IN_TABLE).unwrap_err().code,
        ErrorCode::CBKS611_RENAME_PARTIAL_OCCURS
    );
    assert_eq!(
        parse(NESTED_ODO).unwrap_err().code,
        ErrorCode::CBKS612_RENAME_ODO_NOT_SUPPORTED
    );
}

#[test]
fn renames_range_ending_before_it_starts_is_an_error() {
    let mut flags = FeatureFlags::default();
    flags.enable(Feature::RenamesR4R6);
    let copybook = r"
       01 REC.
          05 A PIC X(3).
          05 B PIC X(4).
          05 C REDEFINES A PIC X(2).
          66 AL RENAMES B THRU C.
    ";
    let error =
        parse_copybook_with_feature_flags(copybook, &ParseOptions::default(), &flags).unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKS604_RENAME_REVERSED_RANGE);
}
