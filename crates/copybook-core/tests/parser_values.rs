// SPDX-License-Identifier: AGPL-3.0-or-later
//! Level-77 placement, level-66 qualification, and VALUE literals.
//!
//! Expected offsets are the running sums of the COBOL storage sizes, worked out
//! by hand: level 01 and level 77 items follow each other in source order.

use copybook_core::{ErrorCode, Field, FieldKind, Schema, parse_copybook};

fn parse(source: &str) -> Schema {
    parse_copybook(source).expect(source)
}

fn error_code(source: &str) -> Option<ErrorCode> {
    parse_copybook(source).err().map(|error| error.code)
}

/// `(path, level, offset, length)` of every storage item in document order.
fn layout(schema: &Schema) -> Vec<(&str, u8, u32, u32)> {
    fn walk<'a>(fields: &'a [Field], out: &mut Vec<(&'a str, u8, u32, u32)>) {
        for field in fields {
            if !matches!(field.level, 66 | 88) {
                out.push((&field.path, field.level, field.offset, field.len));
            }
            walk(&field.children, out);
        }
    }
    let mut out = Vec::new();
    walk(&schema.fields, &mut out);
    out
}

fn find<'a>(schema: &'a Schema, name: &str) -> &'a Field {
    fn walk<'a>(fields: &'a [Field], name: &str) -> Option<&'a Field> {
        fields.iter().find_map(|field| {
            if field.name == name {
                Some(field)
            } else {
                walk(&field.children, name)
            }
        })
    }
    walk(&schema.fields, name).expect(name)
}

// --- Level 77 --------------------------------------------------------------

#[test]
fn level_77_after_a_record_follows_it() {
    let schema = parse("01 A.\n 05 B PIC X(3).\n77 C PIC X(2).\n");
    assert_eq!(
        layout(&schema),
        [("A", 1, 0, 3), ("A.B", 5, 0, 3), ("C", 77, 3, 2)]
    );
    assert_eq!(schema.lrecl_fixed, Some(5));
}

#[test]
fn level_77_items_never_join_the_record_before_them() {
    let schema = parse(
        "01 REC.\n 05 A PIC X(4).\n 05 G.\n  10 B PIC 9(4).\n77 C PIC X(2).\n77 D PIC X(3).\n01 E.\n 05 F PIC X.\n",
    );
    assert_eq!(
        layout(&schema),
        [
            ("REC", 1, 0, 8),
            ("REC.A", 5, 0, 4),
            ("REC.G", 5, 4, 4),
            ("REC.G.B", 10, 4, 4),
            ("C", 77, 8, 2),
            ("D", 77, 10, 3),
            ("E", 1, 13, 1),
            ("E.F", 5, 13, 1),
        ]
    );
    assert!(matches!(
        find(&schema, "B").kind,
        FieldKind::ZonedDecimal { digits: 4, .. }
    ));
    assert_eq!(schema.lrecl_fixed, Some(14));
}

#[test]
fn level_77_owns_its_conditions_and_no_renames() {
    let schema = parse("01 A.\n 05 B PIC X.\n77 C PIC X.\n 88 C-ON VALUE 'Y'.\n");
    assert_eq!(find(&schema, "C-ON").path, "C.C-ON");
    assert!(matches!(
        find(&schema, "C").kind,
        FieldKind::Alphanum { len: 1 }
    ));

    // A level 66 belongs directly behind the record it regroups.
    assert_eq!(
        error_code("01 A.\n 05 B PIC X.\n77 C PIC X.\n66 D RENAMES B.\n"),
        Some(ErrorCode::CBKP001_SYNTAX)
    );
}

// --- RENAMES ---------------------------------------------------------------

#[test]
fn renames_accepts_in_as_a_synonym_of_of() {
    for qualifier in ["IN", "in", "OF", "\n IN\n"] {
        let schema = parse(&format!(
            "01 REC.\n 05 G.\n  10 A PIC X(2).\n 05 H.\n  10 A PIC X(3).\n 66 AL RENAMES A {qualifier} H.\n"
        ));
        let alias = find(&schema, "AL").resolved_renames.as_ref().expect("AL");
        assert_eq!((alias.offset, alias.length), (2, 3), "{qualifier}");
        assert_eq!(alias.members, ["REC.H.A"], "{qualifier}");
    }
}

#[test]
fn renames_range_may_qualify_both_ends_with_in() {
    for range in [
        "A IN REC THRU C IN REC",
        "A IN REC\n THROUGH C OF REC",
        "A THRU C IN REC",
    ] {
        let schema = parse(&format!(
            "01 REC.\n 05 A PIC X.\n 05 B PIC X.\n 05 C PIC X.\n 05 D PIC X.\n 66 AL RENAMES {range}.\n"
        ));
        let alias = find(&schema, "AL").resolved_renames.as_ref().expect("AL");
        assert_eq!((alias.offset, alias.length), (0, 3), "{range}");
        assert_eq!(alias.members, ["REC.A", "REC.B", "REC.C"], "{range}");
    }
}

#[test]
fn nothing_may_follow_a_renames_clause() {
    for tail in [
        "IN",
        "IN THRU B",
        "TRHU B",
        "THRU",
        "THRU B THRU C",
        "RENAMES B",
        "PIC X",
        "OCCURS 2",
        "SYNC",
        "BLANK WHEN ZERO",
        "REDEFINES B",
        "VALUE 'A'",
        "COMP-1",
        "DISPLAY",
    ] {
        let source = format!(
            "01 REC.\n 05 A PIC X.\n 05 B PIC X.\n 05 C PIC X.\n 66 AL RENAMES A {tail}.\n"
        );
        assert_eq!(
            error_code(&source),
            Some(ErrorCode::CBKP001_SYNTAX),
            "{source}"
        );
    }
}

// --- Level 88 --------------------------------------------------------------

#[test]
fn a_condition_consists_of_its_values_only() {
    for clauses in [
        "",
        "PIC X",
        "PIC X VALUE 'Y'",
        "OCCURS 2 VALUE 'Y'",
        "VALUE 'Y' PIC X",
        "VALUE 'Y' OCCURS 2",
        "VALUE 'Y' SYNC",
        "VALUE 'Y' REDEFINES A",
        "VALUE 'Y' VALUE 'N'",
        "VALUE 'Y' DISPLAY",
        "VALUE 0 COMP-1",
        "VALUE 0 COMP-2",
        "VALUE 'Y' WHEN SET TO FALSE 'N' SYNC",
    ] {
        let source = format!("01 R.\n 05 A PIC X.\n 88 C {clauses}.\n 05 B PIC X.\n");
        assert_eq!(
            error_code(&source),
            Some(ErrorCode::CBKP001_SYNTAX),
            "{source}"
        );
    }
}

#[test]
fn conditions_accept_every_literal_form() {
    for (clause, expected) in [
        ("VALUE 10 THRU 49", &["10 THRU 49"][..]),
        ("VALUE 0 THRU 1.5", &["0 THRU 1.5"]),
        ("VALUE -10 THRU -1", &["-10 THRU -1"]),
        ("VALUE -1.5 THRU +2.25,\n 77", &["-1.5 THRU +2.25", "77"]),
        ("VALUE IS SPACE", &["SPACE"]),
        ("VALUES 'A' THRU HIGH-VALUES", &["A THRU HIGH-VALUES"]),
        ("VALUES ARE ZEROES, 'X' ,", &["ZEROS", "X"]),
    ] {
        let schema = parse(&format!(
            "01 R.\n 05 A PIC X(5).\n 88 C {clause}.\n 05 B PIC X.\n"
        ));
        let kind = &find(&schema, "C").kind;
        assert!(
            matches!(kind, FieldKind::Condition { values } if values == expected),
            "{clause}: {kind:?}"
        );
        assert_eq!(schema.lrecl_fixed, Some(6), "{clause}");
    }
}

// --- Decimal VALUE literals --------------------------------------------------

#[test]
fn decimal_value_literals_add_no_field() {
    for value in [
        "1.5", "-1.5", "+0.05", ".5", "-.5", "10.49", "1.05", "1.005", "77.88", "1,234.5",
    ] {
        for separator in ["\n", " "] {
            let schema = parse(&format!(
                "01 R.\n 05 A PIC S9(4)V9(3) VALUE {value}.{separator}05 B PIC X(2).\n"
            ));
            assert_eq!(
                layout(&schema),
                [("R", 1, 0, 9), ("R.A", 5, 0, 7), ("R.B", 5, 7, 2)],
                "{value}"
            );
        }
    }
}

// --- Separator commas -------------------------------------------------------

#[test]
fn a_separator_comma_may_follow_a_level_66_or_88_name() {
    for separator in [", ", ",\n ", "\n , "] {
        let schema = parse(&format!(
            "01 R.\n 05 A PIC X.\n 88 C{separator}VALUE 'Y'.\n 88 D{separator}VALUES 'N'.\n 05 B PIC X.\n 66 AL{separator}RENAMES B.\n"
        ));
        for (name, value) in [("C", "Y"), ("D", "N")] {
            let kind = &find(&schema, name).kind;
            assert!(
                matches!(kind, FieldKind::Condition { values } if values == &[value]),
                "{separator:?}: {kind:?}"
            );
        }
        let alias = find(&schema, "AL").resolved_renames.as_ref().expect("AL");
        assert_eq!((alias.offset, alias.length), (1, 1), "{separator:?}");
    }

    // The comma does not stand in for the clause.
    assert_eq!(
        error_code("01 R.\n 05 A PIC X.\n 88 C, PIC X.\n"),
        Some(ErrorCode::CBKP001_SYNTAX)
    );
}
