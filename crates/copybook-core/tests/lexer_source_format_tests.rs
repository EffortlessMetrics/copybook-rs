// SPDX-License-Identifier: AGPL-3.0-or-later
//! Source-format regressions: column-7 comments, fixed/free detection,
//! underscores in data names, and `*>` inside quoted literals.
//!
//! Copybook literals start with a line break because a `\` line continuation
//! would strip the indentation that these tests are about.
//! Expected offsets and lengths are computed by hand from the PIC clauses.

#![allow(clippy::unwrap_used, clippy::expect_used)]

use copybook_core::lexer::{CobolFormat, Lexer};
use copybook_core::{FieldKind, ParseOptions, Schema, parse_copybook, parse_copybook_with_options};

/// `(path, offset, len)` of every elementary field.
fn layout(schema: &Schema) -> Vec<(String, u32, u32)> {
    schema
        .all_fields()
        .into_iter()
        .filter(|f| !matches!(f.kind, FieldKind::Group | FieldKind::Condition { .. }))
        .map(|f| (f.path.clone(), f.offset, f.len))
        .collect()
}

fn assert_layout(copybook: &str, expected: &[(&str, u32, u32)]) {
    let expected: Vec<_> = expected
        .iter()
        .map(|(path, offset, len)| ((*path).to_string(), *offset, *len))
        .collect();
    for strict_comments in [false, true] {
        let options = ParseOptions {
            strict_comments,
            ..ParseOptions::default()
        };
        let schema = parse_copybook_with_options(copybook, &options).unwrap();
        assert_eq!(layout(&schema), expected, "{copybook}");
    }
}

fn condition_values(schema: &Schema, path: &str) -> Vec<String> {
    match &schema.find_field(path).unwrap().kind {
        FieldKind::Condition { values } => values.clone(),
        _ => Vec::new(),
    }
}

// ── Column-7 comments ───────────────────────────────────────────────

#[test]
fn commented_out_field_is_not_in_the_layout() {
    for indicator in ['*', '/'] {
        for sequence in ["      ", "000300"] {
            let copybook = format!(
                "       01  R.\n\
                 \x20          05  CUST-ID   PIC 9(5).\n\
                 {sequence}{indicator}    05  OLD-CODE  PIC X(4).\n\
                 \x20          05  CUST-NAME PIC X(10).\n"
            );
            assert_layout(&copybook, &[("R.CUST-ID", 0, 5), ("R.CUST-NAME", 5, 10)]);
        }
    }
}

#[test]
fn apostrophes_in_comments_do_not_swallow_fields() {
    let copybook = "
       01  R.
           05  CUST-ID    PIC X(1).
      * CUSTOMER'S NAME AND ADDRESS
           05  CUST-NAME  PIC X(12).
           05  CUST-CITY  PIC X(6).
      / CUSTOMER'S PHONE
           05  CUST-PHONE PIC X(16).
";
    assert_layout(
        copybook,
        &[
            ("R.CUST-ID", 0, 1),
            ("R.CUST-NAME", 1, 12),
            ("R.CUST-CITY", 13, 6),
            ("R.CUST-PHONE", 19, 16),
        ],
    );
}

#[test]
fn numbers_in_comments_are_ignored() {
    let copybook = "
      * Example: ODO array with min_count > 0
      * RECORD LENGTH IS 80 BYTES
      * LAST CHANGED 03/15/1998
       01  R.
      * CHANGED 10 JAN 1998 BY SMITH
           05  A PIC X(3).
      *> 05 B PIC X(9).
           05  C PIC X.
";
    assert_layout(copybook, &[("R.A", 0, 3), ("R.C", 3, 1)]);
}

#[test]
fn comment_between_continued_lines_is_skipped() {
    let copybook = "
       01  LONG-
      * 05 NOISE PIC X(9).
      -    NAME PIC X(4).
";
    assert_layout(copybook, &[("LONG-NAME", 0, 4)]);
}

#[test]
fn bare_numbered_comments_do_not_turn_the_source_free_form() {
    // Four of six lines are only a sequence number and an indicator.
    let copybook = "
000100*
000200*
000300* 05 OLD PIC X(9).
000400*
000500*
000600 01  R PIC X(2).
";
    assert_eq!(Lexer::new(copybook).format(), CobolFormat::Fixed);
    assert_layout(copybook, &[("R", 0, 2)]);
}

#[test]
fn comment_lines_do_not_shift_reported_line_numbers() {
    let copybook = "
      * FIRST
      * SECOND
       01  R.
           99  F PIC X.
";
    let error = parse_copybook(copybook).unwrap_err();
    assert_eq!(error.context.unwrap().line_number, Some(5));
}

// ── Fixed/free detection ────────────────────────────────────────────

#[test]
fn deeply_indented_free_form_keeps_every_field() {
    // Only one of four entries starts before column 8.
    let copybook = "
01 R.
  05 HEAD PIC X(2).
          05 GRP.
              10 LEAF-A PIC X(3).
              10 LEAF-B PIC X(4).
              10 LEAF-C PIC X(5).
";
    assert_eq!(Lexer::new(copybook).format(), CobolFormat::Free);
    assert_layout(
        copybook,
        &[
            ("R.HEAD", 0, 2),
            ("R.GRP.LEAF-A", 2, 3),
            ("R.GRP.LEAF-B", 5, 4),
            ("R.GRP.LEAF-C", 9, 5),
        ],
    );
}

#[test]
fn level_number_in_column_seven_keeps_both_digits() {
    let copybook = "
       01  R.
      10  A PIC X(3).
          10  B PIC X(4).
          10  C PIC X(5).
";
    assert_layout(copybook, &[("R.A", 0, 3), ("R.B", 3, 4), ("R.C", 7, 5)]);
}

#[test]
fn sequence_area_content_is_not_a_level_number() {
    let copybook = "
    10 01  R.
    20     05  A PIC X(3).
10 MAR     05  B PIC X(4).
    30*    05  C PIC X(5).
    40     05  D PIC X(6).
";
    assert_eq!(Lexer::new(copybook).format(), CobolFormat::Fixed);
    assert_layout(copybook, &[("R.A", 0, 3), ("R.B", 3, 4), ("R.D", 7, 6)]);
}

#[test]
fn change_tagged_comments_do_not_turn_the_source_free_form() {
    // Four of seven lines are commented out and carry a change tag.
    for tag in ["CR0012", "CR 12 ", "10 MAR"] {
        for indicator in ['*', '/'] {
            let comment = format!("{tag}{indicator}    05  OLD PIC X(4).\n").repeat(4);
            let copybook = format!(
                "       01  R.\n\
                 \x20          05  A PIC X(3).\n\
                 {comment}\
                 \x20          05  B PIC X.\n"
            );
            assert_eq!(Lexer::new(&copybook).format(), CobolFormat::Fixed);
            assert_layout(&copybook, &[("R.A", 0, 3), ("R.B", 3, 1)]);
        }
    }
}

#[test]
fn level_like_change_tag_is_not_a_level_number() {
    let copybook = "
       01  R.
           05  A PIC X(3).
10 MAR*    05  OLD-B PIC X(9).
10 MAR/    05  OLDER-B PIC X(8).
10 MAR*> WAS NINE BYTES
10 MAR     05  B PIC X(4).
           05  C
10 MAR-        PIC X(5).
";
    assert_eq!(Lexer::new(copybook).format(), CobolFormat::Fixed);
    assert_layout(copybook, &[("R.A", 0, 3), ("R.B", 3, 4), ("R.C", 7, 5)]);
}

#[test]
fn free_form_text_that_reaches_column_seven_stays_free_form() {
    // Column 7 holds the start of an inline comment or a hyphen in a name.
    for (first_line, group) in [
        ("01 R. *> root", "R"),
        ("01 R1.*> root", "R1"),
        ("01 TAX-REC.", "TAX-REC"),
    ] {
        let copybook = format!(
            "{first_line}\n\
             \x20         05 A PIC X(3).\n\
             \x20         05 B PIC X(4).\n"
        );
        assert_eq!(Lexer::new(&copybook).format(), CobolFormat::Free);
        assert_eq!(
            layout(&parse_copybook(&copybook).unwrap()),
            [(format!("{group}.A"), 0, 3), (format!("{group}.B"), 3, 4)]
        );
    }
}

#[test]
fn padded_line_numbers_before_a_clause_are_not_level_numbers() {
    let by_one = "
     1 01  R.
     2     05  A PIC X(3).
     3     05  B PIC X(5)
     4         VALUE 'HELLO'.
     5     05  C PIC X(4)
     6         OCCURS 3 TIMES.
     7     05  D PIC X(2).
";
    let by_ten = "
    10 01  R.
    20     05  A PIC X(3).
    30     05  B
    40         PIC X(5).
    50     05  C OCCURS 3 TIMES
    66         PIC X(4).
    70     05  D PIC X(2).
";
    let left_aligned = "
1      01  R.
2          05  A PIC X(3).
3          05  B
4              PIC X(5).
5          05  C PIC X(4)
6              OCCURS 3 TIMES.
7          05  D PIC X(2).
";
    for copybook in [by_one, by_ten, left_aligned] {
        assert_eq!(Lexer::new(copybook).format(), CobolFormat::Fixed);
        assert_layout(
            copybook,
            &[("R.A", 0, 3), ("R.B", 3, 5), ("R.C", 8, 4), ("R.D", 20, 2)],
        );
    }
}

#[test]
fn numeric_value_list_is_not_a_sequence_number() {
    // `10 20 30` has digits in columns 5-6 and a number in the code area.
    let copybook = "
01 R.
    05 A PIC 9(2).
       88 A-SET VALUES
    10 20 30.
          05 B PIC X(4).
          05 C PIC X(5).
          05 D PIC X(6).
";
    assert_eq!(Lexer::new(copybook).format(), CobolFormat::Free);
}

#[test]
fn sequence_numbers_outweigh_a_level_like_tag() {
    // Without the numbered lines, `01 AB          PIC` would be a free-form entry.
    let copybook = "
000100 01  R.
000200     05  A PIC X(3).
000300     05  B
01 AB          PIC X(4).
000500     05  C PIC X(5).
";
    assert_eq!(Lexer::new(copybook).format(), CobolFormat::Fixed);
    assert_layout(copybook, &[("R.A", 0, 3), ("R.B", 3, 4), ("R.C", 7, 5)]);
}

// ── Underscores in data names ───────────────────────────────────────

#[test]
fn underscores_are_part_of_data_names() {
    let copybook = "
01 CUST_REC.
  05 ITEM_CNT PIC 9(2).
  05 VALUE_X PIC X(3).
  05 X_ALT REDEFINES VALUE_X PIC 9(3).
  05 LINE_ITEM PIC X(4) OCCURS 1 TO 5 TIMES DEPENDING ON ITEM_CNT.
";
    assert_layout(
        copybook,
        &[
            ("CUST_REC.ITEM_CNT", 0, 2),
            ("CUST_REC.VALUE_X", 2, 3),
            ("CUST_REC.X_ALT", 2, 3),
            ("CUST_REC.LINE_ITEM", 5, 4),
        ],
    );
}

// ── `*>` inside quoted literals ─────────────────────────────────────

#[test]
fn inline_comment_marker_inside_a_literal_is_text() {
    let copybook = "
01 R.
  05 A PIC X(4).
    88 A-MARK VALUE 'x*>y'. *> don't 05 B PIC X(9).
    88 A-QUOTE VALUE \"'*>\", '*>\"'. *> \"note\"
  05 C PIC X(5) VALUE '*> no'.
  05 D PIC X(6).
";
    let schema = parse_copybook(copybook).unwrap();
    assert_eq!(condition_values(&schema, "R.A.A-MARK"), ["x*>y"]);
    assert_eq!(condition_values(&schema, "R.A.A-QUOTE"), ["'*>", "*>\""]);
    assert_eq!(
        layout(&schema),
        [
            ("R.A".to_string(), 0, 4),
            ("R.C".to_string(), 4, 5),
            ("R.D".to_string(), 9, 6),
        ]
    );
}
