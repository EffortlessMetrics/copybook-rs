// SPDX-License-Identifier: AGPL-3.0-or-later
//! Clause and statement strictness: nothing the parser does not understand may
//! be skipped, because a skipped word silently changes the record layout.
//!
//! Expected lengths and offsets follow the COBOL storage rules (packed
//! `n / 2 + 1` bytes, binary 2/4/8 bytes, one byte for a separate sign), not
//! parser output.

use copybook_core::{ErrorCode, Field, FieldKind, Occurs, Schema, SignPlacement, parse_copybook};

/// Parse `05` entries placed in one record and return its elementary layout as
/// `(name, offset, length)`.
fn layout(entries: &str) -> Vec<(String, u32, u32)> {
    let schema = parse(entries);
    schema.fields[0]
        .children
        .iter()
        .map(|field| (field.name.clone(), field.offset, field.len))
        .collect()
}

fn parse(entries: &str) -> Schema {
    let source = format!("01 R.\n{entries}\n");
    parse_copybook(&source).expect(&source)
}

fn error_code(source: &str) -> Option<ErrorCode> {
    parse_copybook(source).err().map(|error| error.code)
}

fn assert_layout(entries: &str, expected: &[(&str, u32, u32)]) {
    let expected: Vec<_> = expected
        .iter()
        .map(|(name, offset, len)| ((*name).to_string(), *offset, *len))
        .collect();
    assert_eq!(layout(entries), expected, "{entries}");
}

fn first_child(schema: &Schema) -> &Field {
    &schema.fields[0].children[0]
}

/// Minimum, maximum and counter of the OCCURS clause on the given child.
fn occurs_bounds(schema: &Schema, child: usize) -> (u32, u32, Option<&str>) {
    match &schema.fields[0].children[child].occurs {
        Some(Occurs::ODO {
            min,
            max,
            counter_path,
        }) => (*min, *max, Some(counter_path)),
        Some(Occurs::Fixed { count }) => (*count, *count, None),
        None => (1, 1, None),
    }
}

// --- Unknown clauses -------------------------------------------------------

#[test]
fn unsupported_usage_is_rejected_wherever_it_appears() {
    for usage in [
        "COMP-4",
        "COMP-5",
        "COMP-X",
        "COMPUTATIONAL-5",
        "PACKED-DECIMAL",
        "comp-5",
    ] {
        for entry in [
            format!("PIC S9(4) {usage}"),
            format!("PIC S9(4)\n   {usage}"),
            format!("{usage} PIC S9(4)"),
            format!("PIC S9(4) OCCURS 3 TIMES {usage}"),
            format!("PIC S9(4) SYNC {usage}"),
            format!("PIC S9(4) VALUE 0 {usage}"),
            format!("PIC S9(4) VALUE ZERO\n   {usage}"),
            format!("OCCURS 3 TIMES INDEXED BY IX {usage} PIC S9(4)"),
            format!("OCCURS 3 TIMES ASCENDING KEY IS K {usage} PIC S9(4)"),
        ] {
            let source = format!("01 R.\n 05 A {entry}.\n 05 B PIC X.\n");
            assert_eq!(
                error_code(&source),
                Some(ErrorCode::CBKP011_UNSUPPORTED_CLAUSE),
                "{source}"
            );
        }
    }
}

#[test]
fn storage_bearing_clauses_without_picture_are_rejected() {
    for clause in [
        "POINTER",
        "INDEX",
        "PROCEDURE-POINTER",
        "COMP-5",
        "NATIONAL",
        "EXTERNAL",
        "GLOBAL",
        "FOOBAR",
    ] {
        let source = format!("01 R.\n 05 A {clause}.\n 05 B PIC X.\n");
        assert_eq!(
            error_code(&source),
            Some(ErrorCode::CBKP011_UNSUPPORTED_CLAUSE),
            "{source}"
        );
    }
}

#[test]
fn layout_neutral_clauses_are_still_accepted() {
    assert_layout(
        "05 A PIC X(5) JUSTIFIED RIGHT.
         05 B PIC X(5)
              JUST
              RIGHT.
         05 C PIC 9(3) DISPLAY.
         05 D OCCURS 2 TIMES
              ASCENDING KEY IS D1, D2
              DESCENDING D1
              INDEXED BY IX-1 IX-2.
            10 D1 PIC X.
            10 D2 PIC X.
         05 E PIC X VALUE 'A'.
         05 F OCCURS 1 TO 3
              TIMES
              DEPENDING ON C INDEXED BY IX-3 PIC X.",
        &[
            ("A", 0, 5),
            ("B", 5, 5),
            ("C", 10, 3),
            ("D", 13, 2),
            ("E", 17, 1),
            ("F", 18, 1),
        ],
    );
}

#[test]
fn sign_separate_does_not_need_the_word_sign() {
    for (clause, placement) in [
        ("TRAILING SEPARATE", SignPlacement::Trailing),
        ("LEADING SEPARATE", SignPlacement::Leading),
        ("LEADING SEPARATE CHARACTER", SignPlacement::Leading),
        ("SIGN IS LEADING SEPARATE CHARACTER", SignPlacement::Leading),
        ("SEPARATE", SignPlacement::Trailing),
        ("\n   TRAILING SEPARATE", SignPlacement::Trailing),
        ("LEADING SEPARATE\n   CHARACTER", SignPlacement::Leading),
        (
            "SIGN IS TRAILING SEPARATE\n   CHARACTER",
            SignPlacement::Trailing,
        ),
        (
            "SIGN\n IS\n LEADING\n SEPARATE\n CHARACTER\n DISPLAY",
            SignPlacement::Leading,
        ),
    ] {
        let schema = parse(&format!("05 A PIC S9(5) {clause}.\n05 B PIC X(2)."));
        let field = first_child(&schema);
        assert_eq!(field.len, 6, "{clause}");
        assert_eq!(schema.fields[0].children[1].offset, 6, "{clause}");
        assert!(
            matches!(&field.kind, FieldKind::ZonedDecimal { sign_separate: Some(info), .. }
                if info.placement == placement),
            "{clause}: {:?}",
            field.kind
        );
    }
}

#[test]
fn leading_overpunch_without_separate_is_rejected() {
    // The sign would be read from the wrong byte.
    for entry in [
        "PIC S9(5) LEADING",
        "PIC S9(5) SIGN LEADING",
        "SIGN LEADING PIC S9(5)",
        "PIC S9(5) SIGN",
        "PIC 9(5) TRAILING",
        "PIC X(5) TRAILING",
        "PIC S9(5) LEADING SEPARATE\n TRAILING",
        "PIC S9(5) TRAILING SEPARATE LEADING",
    ] {
        assert_eq!(
            error_code(&format!("01 A {entry}.")),
            Some(ErrorCode::CBKP001_SYNTAX),
            "{entry}"
        );
    }
}

#[test]
fn trailing_without_separate_is_the_default_sign_position() {
    for entry in [
        "PIC S9(4) TRAILING",
        "PIC S9(4) SIGN IS TRAILING",
        "PIC S9(4) SIGN IS\n TRAILING",
        "SIGN TRAILING PIC S9(4)",
        "PIC S9(4) TRAILING VALUE 5",
    ] {
        let entries = format!("05 A {entry}.\n05 B PIC X.");
        assert_layout(&entries, &[("A", 0, 4), ("B", 4, 1)]);
        let schema = parse(&entries);
        assert!(
            matches!(
                first_child(&schema).kind,
                FieldKind::ZonedDecimal {
                    signed: true,
                    sign_separate: None,
                    ..
                }
            ),
            "{entry}"
        );
    }
}

#[test]
fn synchronized_accepts_left_and_right() {
    // The word is documentation: a halfword binary still aligns to 2 bytes.
    for clause in [
        "SYNC",
        "SYNC LEFT",
        "SYNC RIGHT",
        "SYNCHRONIZED LEFT",
        "SYNCHRONIZED\n RIGHT",
    ] {
        let entries = format!("05 A PIC X.\n05 B PIC S9(4) COMP {clause}.\n05 C PIC X.");
        assert_layout(&entries, &[("A", 0, 1), ("B", 2, 2), ("C", 4, 1)]);
        assert!(parse(&entries).fields[0].children[1].synchronized);
    }
}

#[test]
fn clauses_may_wrap_between_any_two_words() {
    let schema = parse(
        "05 A PIC S9(5) USAGE\n IS\n COMP-3.
         05 B\n REDEFINES\n A PIC X(3).
         05 C PIC 9(4) BLANK\n WHEN\n ZERO.
         05 N PIC 9.
         05 T PIC X OCCURS\n 1 TO\n 5 TIMES DEPENDING\n ON\n N ASCENDING\n KEY\n IS T INDEXED\n BY\n IX.
         66 Z RENAMES\n C\n THRU\n N.",
    );
    let fields = &schema.fields[0].children;
    assert_eq!((fields[0].offset, fields[0].len), (0, 3));
    assert_eq!(fields[1].redefines_of.as_deref(), Some("A"));
    assert!(fields[2].blank_when_zero);
    assert_eq!(occurs_bounds(&schema, 4), (1, 5, Some("N")));
    assert!(
        matches!(&fields[5].kind, FieldKind::Renames { from_field, thru_field }
            if from_field == "C" && thru_field == "N"),
        "{:?}",
        fields[5].kind
    );
}

#[test]
fn missing_period_is_reported_instead_of_dropping_the_next_field() {
    for source in [
        "01 R.\n 05 A PIC X(5)\n 05 B PIC X(7).\n 05 C PIC X.\n",
        "01 R.\n 5 A PIC X(5)\n 5 B PIC X(7).\n",
        "01 R\n 05 A PIC X(5).\n",
        "01 R.\n 05 A PIC X(5) VALUE 'A'\n 05 B PIC X(7).\n",
        "01 R.\n 05 A OCCURS 3 INDEXED BY IX\n 05 B PIC X(7).\n",
        "01 R.\n 05 A PIC X(5)\n 88 A-ON VALUE 'Y'.\n",
        "01 R.\n 05 A PIC X(5)\n 77 B PIC X.\n",
        "01 R.\n 05 A PIC X(5).\n 88 A-ON VALUE 'Y'\n 05 B PIC X(7).\n",
    ] {
        let error = parse_copybook(source).expect_err(source);
        assert_eq!(error.code, ErrorCode::CBKP001_SYNTAX, "{source}");
        assert!(error.message.contains("period"), "{source}: {error}");
    }
}

#[test]
fn a_second_picture_is_rejected() {
    for source in [
        "01 A PIC X(5)\n   PIC X(7).",
        "01 A COMP-1 PIC 9(4).",
        "01 A USAGE COMP-2 PIC 9(4).",
    ] {
        assert_eq!(
            error_code(source),
            Some(ErrorCode::CBKP001_SYNTAX),
            "{source}"
        );
    }
}

// --- VALUE -----------------------------------------------------------------

#[test]
fn usage_after_value_is_honoured() {
    for (entry, len) in [
        ("PIC S9(5) VALUE ZERO COMP-3", 3),
        ("PIC S9(5) VALUE IS ZEROES COMP-3", 3),
        ("PIC S9(5) VALUE +1 COMPUTATIONAL-3", 3),
        ("PIC S9(5) VALUE -12345 USAGE COMP-3", 3),
        ("PIC S9(5)V99 VALUE 0.00 COMP-3", 4),
        ("PIC S9(5)V99 VALUE -1.25 COMP-3", 4),
        ("PIC S9V99 VALUE .25 COMP-3", 2),
        ("PIC S9(8) VALUE 0 BINARY", 4),
        ("PIC S9(8) VALUE 12 COMP", 4),
        ("PIC S9(8) VALUE 12\n   COMP", 4),
        ("PIC S9(18) VALUE 999999999999999999 COMP", 8),
        ("VALUE 0 COMP-1", 4),
        ("VALUE 1.5E+3 COMP-2", 8),
        ("VALUE 5 PIC S9(5) COMP-3", 3),
        ("PIC S9(3) VALUE 5 TRAILING SEPARATE", 4),
    ] {
        assert_layout(
            &format!("05 A {entry}.\n05 B PIC X(2)."),
            &[("A", 0, len), ("B", len, 2)],
        );
    }
}

#[test]
fn value_literal_forms_do_not_affect_the_layout() {
    for value in [
        "SPACES",
        "SPACE",
        "HIGH-VALUES",
        "'it''s 05 B PIC X.'",
        "\"COMP-3\"",
        "X'0A0B'",
        "ALL '*'",
        "\n   'on the next line'",
        "1.50",
        "88",
        "05",
    ] {
        assert_layout(
            &format!("05 A PIC X(20) VALUE {value}.\n05 B PIC X(2)."),
            &[("A", 0, 20), ("B", 20, 2)],
        );
    }
}

#[test]
fn value_literal_continued_in_column_seven_is_one_literal() {
    // The quote after the hyphen resumes the open literal (it does not close it),
    // so B and its own quoted literal must survive.
    let source = concat!(
        "       01  R.\n",
        "           05  A PIC X(40) VALUE 'FIRST HALF OF A LONG HEADING. TO BE CONT\n",
        "      -    'INUED COMP-3'.\n",
        "           05  B PIC X(3) VALUE 'ABC'.\n",
        "           05  C PIC X(2).\n",
    );
    let schema = parse_copybook(source).expect("continued literal");
    let fields: Vec<_> = schema.fields[0]
        .children
        .iter()
        .map(|field| (field.name.as_str(), field.offset, field.len))
        .collect();
    assert_eq!(fields, [("A", 0, 40), ("B", 40, 3), ("C", 43, 2)]);
}

#[test]
fn a_long_run_of_all_does_not_exhaust_the_stack() {
    let source = format!("01 A PIC X VALUE {}.", "ALL ".repeat(200_000));
    assert!(error_code(&source).is_some());
}

#[test]
fn a_missing_closing_quote_is_rejected() {
    for (entries, line) in [
        (
            "05 A PIC X VALUE 'A.\n05 B PIC X(9) VALUE 'B'.\n05 C PIC X(3) VALUE 'C.\n05 D PIC X.",
            2,
        ),
        (
            "05 A PIC X.\n05 B PIC X VALUE 'A.\n05 C PIC X VALUE B'.\n05 D PIC X.",
            3,
        ),
        (
            "05 A PIC X.\n 88 A-ON VALUE \"Y.\n05 C PIC X VALUE \"N\".",
            3,
        ),
        ("05 A PIC X VALUE X'0A.\n05 B PIC X VALUE 'N'.", 2),
        ("05 A PIC X VALUE 'A''.\n05 B PIC X VALUE 'N'.", 2),
    ] {
        let source = format!("01 R.\n{entries}\n");
        let error = parse_copybook(&source).expect_err(&source);
        assert_eq!(error.code, ErrorCode::CBKP001_SYNTAX, "{source}");
        assert_eq!(
            error.context.and_then(|context| context.line_number),
            Some(line),
            "{source}"
        );
    }
    // No later quote to pair with.
    assert!(error_code("01 R.\n 05 A PIC X VALUE 'A.\n 05 B PIC X.\n").is_some());
}

#[test]
fn a_clause_touching_a_literal_is_not_swallowed() {
    assert_layout(
        "05 A PIC S9(5) VALUE 5,COMP-3.
         05 B PIC S9(5) VALUE 9,COMP-3.
         05 C PIC S9(5) VALUE 1,25 COMP-3.
         05 D PIC X VALUE 'A'OCCURS 3.",
        &[("A", 0, 3), ("B", 3, 3), ("C", 6, 3), ("D", 9, 1)],
    );
    assert_eq!(
        occurs_bounds(&parse("05 D PIC X VALUE 'A'OCCURS 3."), 0),
        (3, 3, None)
    );
}

#[test]
fn value_without_a_literal_is_rejected() {
    for clause in ["VALUE", "VALUE COMP-3", "VALUE IS"] {
        assert_eq!(
            error_code(&format!("01 A PIC S9(5) {clause}.")),
            Some(ErrorCode::CBKP001_SYNTAX),
            "{clause}"
        );
    }
}

#[test]
fn level_88_values_are_never_truncated() {
    // Values that used to end the list early now either parse or fail.
    for (clause, expected) in [
        ("VALUE 5 10 20", &["5", "10", "20"][..]),
        (
            "VALUE 1 THRU 10, 66 77 88",
            &["1 THRU 10", "66", "77", "88"],
        ),
        (
            "VALUE 'A'\n 'B' THROUGH\n 'C'\n 'D'",
            &["A", "B THROUGH C", "D"],
        ),
        ("VALUES ARE 4, 5, 99, 6", &["4", "5", "99", "6"]),
        ("VALUE IS ZERO", &["ZEROS"]),
        ("VALUE SPACES -1 1.5", &["SPACES", "-1", "1.5"]),
        ("VALUE 50,60,70", &["50", "60", "70"]),
        ("VALUE 1,2,3", &["1", "2", "3"]),
        ("VALUE 9,8", &["9", "8"]),
        ("VALUE 9,99,9", &["9", "99", "9"]),
        ("VALUE 5,-3,+2,1.5,.5", &["5", "-3", "+2", "1.5", ".5"]),
        ("VALUE 5 ,9 ,10", &["5", "9", "10"]),
        ("VALUE 'A','B',9,'C,D'", &["A", "B", "9", "C,D"]),
        ("VALUE 1 THRU 5,7 THRU 9", &["1 THRU 5", "7 THRU 9"]),
        (
            "VALUE 1 THRU 5,9 THRU 99,3",
            &["1 THRU 5", "9 THRU 99", "3"],
        ),
        (
            "VALUE 1.075 0.050 -1.025,2.005",
            &["1.075", "0.050", "-1.025", "2.005"],
        ),
        ("VALUE 'Y' WHEN SET TO FALSE IS 'N'", &["Y"]),
        ("VALUES 'Y', 'Z'\n WHEN SET TO\n FALSE 'N'", &["Y", "Z"]),
        ("VALUE 1 THRU 5 FALSE 0", &["1 THRU 5"]),
        (
            "VALUE 9999999999 X'0A' 'IT''S'",
            &["9999999999", "X\"0A\"", "IT'S"],
        ),
    ] {
        let schema = parse(&format!("05 A PIC X(5).\n 88 C {clause}.\n05 B PIC X."));
        let condition = &first_child(&schema).children[0];
        assert!(
            matches!(&condition.kind, FieldKind::Condition { values } if values == expected),
            "{clause}: {:?}",
            condition.kind
        );
    }

    for clause in [
        "VALUE 'Y' OF A",
        "VALUE 'A' THRU",
        "VALUE",
        "VALUE 'A' PIC X",
        "VALUE 1 THRU 5 THRU 9",
        "VALUE 'Y' WHEN SET TO FALSE",
        "VALUE 'Y' WHEN SET TO 'N'",
        "VALUE 'Y' WHEN",
        "VALUE FALSE 'N'",
    ] {
        let source = format!("01 R.\n 05 A PIC X.\n 88 C {clause}.\n");
        assert!(error_code(&source).is_some(), "{source}");
    }
}

// --- USAGE -----------------------------------------------------------------

#[test]
fn usage_accepts_the_optional_word_is() {
    assert_layout(
        "05 A PIC S9(5) USAGE IS COMP-3.
         05 B PIC S9(5) USAGE IS BINARY.
         05 C USAGE IS COMPUTATIONAL-2.
         05 D PIC 9(3) USAGE IS DISPLAY.",
        &[("A", 0, 3), ("B", 3, 4), ("C", 7, 8), ("D", 15, 3)],
    );
}

#[test]
fn group_level_float_usage_is_rejected() {
    for usage in ["COMP-1", "USAGE COMP-1", "COMP-2", "USAGE IS COMP-2"] {
        for source in [
            format!("01 R.\n 05 G {usage}.\n  10 A.\n 05 B PIC XX.\n"),
            format!("01 R.\n 05 G {usage}.\n  10 A PIC S9(4).\n"),
            format!("01 R {usage}.\n 05 A PIC S9(4).\n 66 X RENAMES A.\n"),
        ] {
            assert_eq!(
                error_code(&source),
                Some(ErrorCode::CBKP011_UNSUPPORTED_CLAUSE),
                "{source}"
            );
        }
    }
}

#[test]
fn level_88_under_an_elementary_float_is_not_a_group() {
    assert_layout(
        "05 A COMP-1.\n 88 A-NONE VALUE 0.\n05 B PIC X.",
        &[("A", 0, 4), ("B", 4, 1)],
    );
}

#[test]
fn explicit_binary_width_sets_the_length() {
    assert_layout(
        "05 A PIC S9(4) BINARY(4).
         05 B PIC S9(9) USAGE BINARY(8).
         05 C PIC 9(4) USAGE IS BINARY(2).
         05 D PIC S9(4) VALUE 0 BINARY (4).
         05 E PIC X.",
        &[
            ("A", 0, 4),
            ("B", 4, 8),
            ("C", 12, 2),
            ("D", 14, 4),
            ("E", 18, 1),
        ],
    );
}

#[test]
fn unsupported_binary_width_is_rejected() {
    for width in ["(1)", "(3)", "(0)", "(16)", "(", "()", "(4"] {
        assert!(
            matches!(
                error_code(&format!("01 A PIC 9(2) BINARY{width}.")),
                Some(ErrorCode::CBKP011_UNSUPPORTED_CLAUSE | ErrorCode::CBKP001_SYNTAX)
            ),
            "{width}"
        );
    }
}

// --- OCCURS ----------------------------------------------------------------

#[test]
fn depending_on_without_a_range_has_a_minimum_of_one() {
    let schema = parse("05 N PIC 9.\n05 T PIC X OCCURS 5 TIMES DEPENDING ON N.");
    assert_eq!(occurs_bounds(&schema, 1), (1, 5, Some("N")));
    assert_eq!(schema.tail_odo.map(|odo| odo.min_count), Some(1));
}

#[test]
fn occurs_range_may_span_lines() {
    let schema = parse("05 N PIC 9.\n05 T PIC X\n OCCURS 0\n TO 5\n TIMES\n DEPENDING ON N.\n");
    assert_eq!(occurs_bounds(&schema, 1), (0, 5, Some("N")));
}

#[test]
fn occurs_does_not_swallow_clauses_before_depending() {
    // The picture between OCCURS and DEPENDING used to disappear.
    assert!(
        parse_copybook("01 R.\n 05 N PIC 9.\n 05 T OCCURS 5 TIMES PIC X(3) DEPENDING ON N.")
            .is_err()
    );
    // An entry must not borrow DEPENDING ON from a later single-digit level.
    let schema =
        parse("5 N PIC 9.\n5 A PIC X OCCURS 3 TIMES.\n5 T PIC X OCCURS 1 TO 5 DEPENDING ON N.");
    assert_eq!(occurs_bounds(&schema, 1), (3, 3, None));
    assert_eq!(schema.fields[0].children.len(), 3);
}

// --- Statements ------------------------------------------------------------

#[test]
fn include_directives_are_rejected() {
    for directive in [
        "COPY ADDR.",
        "copy ADDR REPLACING A BY B.",
        "COPY ADDR",
        "EXEC SQL INCLUDE ADDR END-EXEC.",
        "++INCLUDE ADDR",
        "-INC ADDR",
    ] {
        for source in [
            format!("01 R.\n 05 ID1 PIC X(2).\n {directive}\n 05 NM PIC X(3).\n"),
            format!("{directive}\n01 R.\n 05 ID1 PIC X(2).\n"),
            format!("01 R.\n 05 ID1 PIC X(2).\n {directive}\n"),
        ] {
            let error = parse_copybook(&source).expect_err(&source);
            assert_eq!(
                error.code,
                ErrorCode::CBKP011_UNSUPPORTED_CLAUSE,
                "{source}"
            );
        }
    }
}

#[test]
fn include_error_reports_its_line() {
    let error = parse_copybook("01 R.\n 05 A PIC X(2).\n COPY ADDR.\n").expect_err("COPY");
    assert_eq!(
        error.context.and_then(|context| context.line_number),
        Some(3)
    );
}

#[test]
fn statements_without_a_valid_level_are_rejected() {
    for statement in [
        "O5 NAME PIC X(3).",
        "105 NAME PIC X(3).",
        "NAME PIC X(3).",
        "PIC X(3).",
        "'text'.",
        "TITLE PIC X(3).",
        ">>IF X IS DEFINED",
    ] {
        let source = format!("01 R.\n 05 A PIC X(2).\n {statement}\n 05 B PIC X.\n");
        assert_eq!(
            error_code(&source),
            Some(ErrorCode::CBKP001_SYNTAX),
            "{source}"
        );
    }
}

#[test]
fn listing_controls_periods_and_sequence_numbers_are_layout_neutral() {
    assert_layout(
        "05 A PIC X(2)..
         EJECT
         05 B PIC X(3).
         SKIP1
         SKIP2.
         SKIP3
         123456 05 C PIC X(4). 123456
         ",
        &[("A", 0, 2), ("B", 2, 3), ("C", 5, 4)],
    );
}

#[test]
fn title_and_source_format_directives_are_layout_neutral() {
    for source in [
        "       TITLE 'CUST'.\n       01  R.\n           05  A PIC X(4).\n",
        "01 R.\n title \"CUST\"\n 05 A PIC X(4).\n",
        ">>SOURCE FORMAT IS FREE\n01 R.\n 05 A PIC X(4).\n",
        ">>SOURCE FORMAT FREE\n       01 R.\n           05 A PIC X(4).\n",
        "      >>source format is fixed\n       01 R.\n           05 A PIC X(4).\n",
        "000100 >>SOURCE FORMAT FIXED\n000200 01 R.\n000300     05 A PIC X(4).\n",
    ] {
        let schema = parse_copybook(source).expect(source);
        assert_eq!(schema.fields.len(), 1, "{source}");
        assert_eq!(schema.lrecl_fixed, Some(4), "{source}");
    }
}

#[test]
fn byte_order_mark_and_end_of_file_marker_are_ignored() {
    for source in [
        "01 R.\n  05 A PIC X(4).\n",
        "       01  R.\n           05  A PIC X(4).\n",
    ] {
        let expected = parse_copybook(source).expect(source);
        for marked in [
            format!("\u{FEFF}{source}"),
            format!("{source}\u{1A}"),
            format!("{source}\u{1A}\u{1A}\r\n"),
            format!("{}\u{1A}", source.trim_end()),
        ] {
            let schema = parse_copybook(&marked).expect(&marked);
            assert_eq!(schema.fingerprint, expected.fingerprint, "{marked:?}");
        }
    }
    // Only the end of the file is an end-of-file marker.
    assert!(parse_copybook("01 R.\n\u{1A}\n 05 A PIC X(4).\n").is_err());
}
