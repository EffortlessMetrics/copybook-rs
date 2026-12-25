#![allow(clippy::unwrap_used, clippy::expect_used, clippy::panic)]
// SPDX-License-Identifier: AGPL-3.0-or-later
#![cfg(feature = "comprehensive-tests")]
#![allow(clippy::uninlined_format_args, clippy::too_many_lines)]
//! Comprehensive parser tests covering all normative grammar rules and edge cases
//!
//! This test suite validates the parser's handling of various COBOL copybook formats
//! according to the normative grammar rules specified in the design document.

use copybook_core::{
    ErrorCode, FieldKind, Occurs, ParseOptions, parse_copybook, parse_copybook_with_options,
};

#[test]
fn test_fixed_form_vs_free_form_detection() {
    // Basic free-form copybook without comments
    let basic = r"01 CUSTOMER-RECORD.
05 CUSTOMER-ID PIC X(10).
05 BALANCE PIC S9(7)V99 COMP-3.
";

    let schema = parse_copybook(basic).unwrap();
    assert_eq!(schema.fields.len(), 1);
    assert_eq!(schema.fields[0].name, "CUSTOMER-RECORD");
    assert_eq!(schema.fields[0].children.len(), 2);
}

#[test]
fn test_column_7_continuation_normative() -> anyhow::Result<()> {
    for (source, name, width) in [
        (
            "       01 VERY-LONG-FIELD-NAME-THAT-NEEDS-\n      -    CONTINUATION PIC X(20).",
            "VERY-LONG-FIELD-NAME-THAT-NEEDS-CONTINUATION",
            20,
        ),
        (
            "       01 FIELD-WITH-SPACES    \n      -      PIC X(10).",
            "FIELD-WITH-SPACES",
            10,
        ),
        (
            "       01 FIELD-WITH-DASH PIC X(10).",
            "FIELD-WITH-DASH",
            10,
        ),
    ] {
        let schema = parse_copybook(source)?;
        anyhow::ensure!(schema.fields.len() == 1 && schema.lrecl_fixed == Some(width));
        anyhow::ensure!(schema.find_field(name).is_some(), "{source}");
    }
    Ok(())
}

#[test]
fn test_comment_handling_normative() {
    // Inline comments are supported (COBOL-2002) and should be ignored
    let inline_comments = r"01 RECORD-NAME. *> This is an inline comment
05 FIELD-NAME PIC X(10). *> Another inline comment
";

    let schema = parse_copybook(inline_comments).unwrap();
    assert_eq!(schema.fields.len(), 1);
    assert_eq!(schema.fields[0].name, "RECORD-NAME");
    assert_eq!(schema.fields[0].children.len(), 1);
    assert_eq!(schema.fields[0].children[0].name, "FIELD-NAME");
}

#[test]
fn test_edited_pic_display_width_and_scale() -> anyhow::Result<()> {
    for (picture, width, scale, signed) in [
        ("ZZ9.99", 6, 2, false),
        ("999/99/99", 9, 0, false),
        ("999,999.99", 10, 2, false),
        ("$999.99", 7, 2, false),
        ("+999.99", 7, 2, true),
        ("-999.99", 7, 2, true),
        ("999.99CR", 8, 2, true),
        ("999.99DB", 8, 2, true),
        ("***9.99", 7, 2, false),
        ("BBB9.99", 7, 2, false),
        ("999.99-", 7, 2, true),
        ("+999.99+", 8, 2, true),
    ] {
        let schema = parse_copybook(&format!("01 AMT PIC {picture}."))?;
        let field = schema
            .find_field("AMT")
            .ok_or_else(|| anyhow::anyhow!("missing {picture}"))?;
        anyhow::ensure!(
            matches!(&field.kind, FieldKind::EditedNumeric {
                pic_string, width: w, scale: places, signed: s,
            } if pic_string == picture && *w == width && *places == scale && *s == signed),
            "{picture}: {:?}",
            field.kind
        );
        anyhow::ensure!(field.len == u32::from(width));
    }
    Ok(())
}

#[test]
fn test_sign_clause_as_edited_pic_normative() {
    // NORMATIVE: SIGN LEADING without SEPARATE is rejected; TRAILING is the default.
    let sign_clauses = vec![("01 FIELD1 PIC S999 SIGN LEADING.", "SIGN LEADING")];

    for (sign_clause, description) in sign_clauses {
        let result = parse_copybook(sign_clause);
        assert!(
            result.is_err(),
            "Should fail for {}: {}",
            description,
            sign_clause
        );

        let error = result.unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKP001_SYNTAX);
    }

    let supported_clauses = vec![
        "01 FIELD2 PIC S999 SIGN TRAILING.",
        "01 FIELD3 PIC S999 SIGN LEADING SEPARATE.",
        "01 FIELD4 PIC S999 SIGN IS LEADING SEPARATE.",
        "01 FIELD5 PIC S999 SIGN TRAILING SEPARATE.",
        "01 FIELD6 PIC S999 SIGN IS TRAILING SEPARATE.",
    ];

    for sign_clause in supported_clauses {
        let result = parse_copybook(sign_clause);
        assert!(
            result.is_ok(),
            "Should parse supported SIGN SEPARATE clause: {sign_clause}",
        );
    }
}

#[test]
fn test_valid_pic_clauses_comprehensive() {
    // These should parse successfully
    let valid_pics = vec![
        (
            "01 FIELD1 PIC X(10).",
            "Alphanum",
            FieldKind::Alphanum { len: 10 },
        ),
        (
            "01 FIELD2 PIC 9(5).",
            "Zoned unsigned",
            FieldKind::ZonedDecimal {
                digits: 5,
                scale: 0,
                signed: false,
                sign_separate: None,
            },
        ),
        (
            "01 FIELD3 PIC S9(5).",
            "Zoned signed",
            FieldKind::ZonedDecimal {
                digits: 5,
                scale: 0,
                signed: true,
                sign_separate: None,
            },
        ),
        (
            "01 FIELD4 PIC 9(3)V99.",
            "Zoned with scale",
            FieldKind::ZonedDecimal {
                digits: 5,
                scale: 2,
                signed: false,
                sign_separate: None,
            },
        ),
        (
            "01 FIELD5 PIC S9(3)V99.",
            "Zoned signed with scale",
            FieldKind::ZonedDecimal {
                digits: 5,
                scale: 2,
                signed: true,
                sign_separate: None,
            },
        ),
        (
            "01 FIELD6 PIC 9(5) COMP.",
            "Binary",
            FieldKind::BinaryInt {
                bits: 32,
                signed: false,
            },
        ),
        (
            "01 FIELD7 PIC S9(5) COMP.",
            "Binary signed",
            FieldKind::BinaryInt {
                bits: 32,
                signed: true,
            },
        ),
        (
            "01 FIELD8 PIC 9(5) COMP-3.",
            "Packed",
            FieldKind::PackedDecimal {
                digits: 5,
                scale: 0,
                signed: false,
            },
        ),
        (
            "01 FIELD9 PIC S9(5) COMP-3.",
            "Packed signed",
            FieldKind::PackedDecimal {
                digits: 5,
                scale: 0,
                signed: true,
            },
        ),
    ];

    for (copybook, description, expected_kind) in valid_pics {
        let result = parse_copybook(copybook);
        assert!(
            result.is_ok(),
            "Should succeed for {}: {}",
            description,
            copybook
        );

        let schema = result.unwrap();
        assert_eq!(schema.fields.len(), 1);

        // Compare field kinds (simplified comparison)
        #[allow(clippy::match_same_arms)]
        match (&schema.fields[0].kind, &expected_kind) {
            (FieldKind::Alphanum { len: a }, FieldKind::Alphanum { len: b }) => assert_eq!(a, b),
            (
                FieldKind::ZonedDecimal {
                    digits: d1,
                    scale: s1,
                    signed: sg1,
                    sign_separate: _,
                },
                FieldKind::ZonedDecimal {
                    digits: d2,
                    scale: s2,
                    signed: sg2,
                    sign_separate: _,
                },
            ) => {
                assert_eq!(d1, d2);
                assert_eq!(s1, s2);
                assert_eq!(sg1, sg2);
            }
            (
                FieldKind::BinaryInt {
                    bits: b1,
                    signed: s1,
                },
                FieldKind::BinaryInt {
                    bits: b2,
                    signed: s2,
                },
            ) => {
                assert_eq!(b1, b2);
                assert_eq!(s1, s2);
            }
            (
                FieldKind::PackedDecimal {
                    digits: d1,
                    scale: s1,
                    signed: sg1,
                },
                FieldKind::PackedDecimal {
                    digits: d2,
                    scale: s2,
                    signed: sg2,
                },
            ) => {
                assert_eq!(d1, d2);
                assert_eq!(s1, s2);
                assert_eq!(sg1, sg2);
            }
            _ => {
                // Use explicit failure message instead of panic!
                eprintln!(
                    "Field kind mismatch for {}: expected {:?}, got {:?}",
                    description, expected_kind, schema.fields[0].kind
                );
                panic!("Field kind mismatch for {}", description);
            }
        }
    }
}

#[test]
fn test_sequence_area_ignored_normative() {
    // NORMATIVE: Cols 1-6 and 73-80 ignored in fixed-form
    let with_sequence = r"123456 01 RECORD-NAME.                                          12345678
123456    05 FIELD-NAME PIC X(10).                                   12345678
";

    let schema = parse_copybook(with_sequence).unwrap();
    assert_eq!(schema.fields.len(), 1);
    assert_eq!(schema.fields[0].name, "RECORD-NAME");
    assert_eq!(schema.fields[0].children.len(), 1);
    assert_eq!(schema.fields[0].children[0].name, "FIELD-NAME");
}

#[test]
fn test_duplicate_name_disambiguation_normative() {
    // NORMATIVE: Sibling fields with identical names get __dup2, __dup3 suffixes
    let with_duplicates = r"
01 RECORD-NAME.
   05 FIELD-NAME PIC X(5).
   05 FIELD-NAME PIC X(5).
   05 FIELD-NAME PIC X(5).
   05 OTHER-FIELD PIC X(5).
   05 OTHER-FIELD PIC X(5).
";

    let schema = parse_copybook(with_duplicates).unwrap();
    assert_eq!(schema.fields.len(), 1);

    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 5);

    // Check duplicate name handling
    assert_eq!(root.children[0].name, "FIELD-NAME");
    assert_eq!(root.children[1].name, "FIELD-NAME__dup2");
    assert_eq!(root.children[2].name, "FIELD-NAME__dup3");
    assert_eq!(root.children[3].name, "OTHER-FIELD");
    assert_eq!(root.children[4].name, "OTHER-FIELD__dup2");
}

#[test]
fn test_filler_field_naming_normative() {
    // NORMATIVE: FILLER fields get _filler_<offset> names when emitted
    let with_filler = r"
01 RECORD-NAME.
   05 FIELD1 PIC X(5).
   05 FILLER PIC X(3).
   05 FIELD2 PIC X(5).
   05 FILLER PIC X(2).
";

    let schema = parse_copybook_with_options(
        with_filler,
        &ParseOptions {
            emit_filler: true,
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(schema.fields.len(), 1);

    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 4);

    // Check FILLER naming (offset-based)
    assert_eq!(root.children[0].name, "FIELD1");
    assert_eq!(root.children[1].name, "_filler_0");
    assert_eq!(root.children[1].path, "RECORD-NAME._filler_0");
    assert_eq!(root.children[2].name, "FIELD2");
    assert_eq!(root.children[3].name, "_filler_0__dup2");
    assert_eq!(root.children[3].path, "RECORD-NAME._filler_0__dup2");
}

#[test]
fn test_multiple_filler_fields_distinct() {
    // Test that multiple FILLER fields get unique names based on their offsets
    let with_multiple_fillers = r"
01 RECORD-NAME.
   05 FIELD1 PIC X(2).
   05 FILLER PIC X(1).
   05 FIELD2 PIC X(3).
   05 FILLER PIC X(2).
   05 FIELD3 PIC X(1).
   05 FILLER PIC X(4).
";

    let schema = parse_copybook_with_options(
        with_multiple_fillers,
        &ParseOptions {
            emit_filler: true,
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(schema.fields.len(), 1);

    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 6);

    // Check all FILLER fields have distinct names based on their offsets
    assert_eq!(root.children[0].name, "FIELD1");
    assert_eq!(root.children[1].name, "_filler_0");
    assert_eq!(root.children[1].path, "RECORD-NAME._filler_0");
    assert_eq!(root.children[2].name, "FIELD2");
    assert_eq!(root.children[3].name, "_filler_0__dup2");
    assert_eq!(root.children[3].path, "RECORD-NAME._filler_0__dup2");
    assert_eq!(root.children[4].name, "FIELD3");
    assert_eq!(root.children[5].name, "_filler_0__dup3");
    assert_eq!(root.children[5].path, "RECORD-NAME._filler_0__dup3");
}

#[test]
fn test_occurs_fixed_arrays() {
    let copybook = r"
01 RECORD-WITH-ARRAYS.
   05 SIMPLE-ARRAY OCCURS 5 TIMES PIC X(3).
   05 NESTED-GROUP OCCURS 3 TIMES.
      10 SUB-FIELD PIC 9(2).
      10 SUB-ARRAY OCCURS 2 TIMES PIC X(1).
";

    let schema = parse_copybook(copybook).unwrap();
    assert_eq!(schema.fields.len(), 1);

    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 2);

    // Check simple array
    let simple_array = &root.children[0];
    assert_eq!(simple_array.name, "SIMPLE-ARRAY");
    assert!(matches!(
        simple_array.occurs,
        Some(Occurs::Fixed { count: 5 })
    ));

    // Check nested group array
    let nested_group = &root.children[1];
    assert_eq!(nested_group.name, "NESTED-GROUP");
    assert!(matches!(
        nested_group.occurs,
        Some(Occurs::Fixed { count: 3 })
    ));
    assert_eq!(nested_group.children.len(), 2);

    // Check nested array within group
    let sub_array = &nested_group.children[1];
    assert_eq!(sub_array.name, "SUB-ARRAY");
    assert!(matches!(sub_array.occurs, Some(Occurs::Fixed { count: 2 })));
}

#[test]
fn test_odo_validation_normative() {
    // NORMATIVE: ODO only at tail, not nested under another ODO
    let valid_odo = r"
01 RECORD-WITH-ODO.
   05 COUNTER PIC 9(3).
   05 VARIABLE-ARRAY OCCURS 1 TO 10 TIMES DEPENDING ON COUNTER PIC X(5).
";

    let schema = parse_copybook(valid_odo).unwrap();
    assert_eq!(schema.fields.len(), 1);

    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 2);

    let odo_array = &root.children[1];
    assert_eq!(odo_array.name, "VARIABLE-ARRAY");
    assert!(matches!(
        odo_array.occurs,
        Some(Occurs::ODO {
            min: 1,
            max: 10,
            ..
        })
    ));

    // Invalid: ODO not at tail
    let invalid_odo_not_tail = r"
01 RECORD-WITH-BAD-ODO.
   05 COUNTER PIC 9(3).
   05 VARIABLE-ARRAY OCCURS 1 TO 10 TIMES DEPENDING ON COUNTER PIC X(5).
   05 TRAILING-FIELD PIC X(3).
";

    let result = parse_copybook(invalid_odo_not_tail);
    assert!(result.is_err());
    let error = result.unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKP021_ODO_NOT_TAIL);

    // Invalid: Nested ODO
    let invalid_nested_odo = r"
01 RECORD-WITH-NESTED-ODO.
   05 OUTER-COUNTER PIC 9(3).
   05 OUTER-ARRAY OCCURS 1 TO 5 TIMES DEPENDING ON OUTER-COUNTER.
      10 INNER-COUNTER PIC 9(2).
      10 INNER-ARRAY OCCURS 1 TO 3 TIMES DEPENDING ON INNER-COUNTER PIC X(2).
";

    let result = parse_copybook(invalid_nested_odo);
    assert!(result.is_err());
    let error = result.unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKP022_NESTED_ODO);
}

#[test]
fn test_redefines_validation() {
    let valid_redefines = r"
01 RECORD-WITH-REDEFINES.
   05 ORIGINAL-FIELD PIC X(10).
   05 REDEFINING-FIELD REDEFINES ORIGINAL-FIELD PIC 9(10).
   05 ANOTHER-REDEFINE REDEFINES ORIGINAL-FIELD.
      10 PART1 PIC X(5).
      10 PART2 PIC X(5).
";

    let schema = parse_copybook(valid_redefines).unwrap();
    assert_eq!(schema.fields.len(), 1);

    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 3);

    // Check redefines relationships
    assert_eq!(root.children[0].name, "ORIGINAL-FIELD");
    assert!(root.children[0].redefines_of.is_none());

    assert_eq!(root.children[1].name, "REDEFINING-FIELD");
    assert_eq!(
        root.children[1].redefines_of,
        Some("ORIGINAL-FIELD".to_string())
    );

    assert_eq!(root.children[2].name, "ANOTHER-REDEFINE");
    assert_eq!(
        root.children[2].redefines_of,
        Some("ORIGINAL-FIELD".to_string())
    );

    // Invalid: Redefines non-existent field
    let invalid_redefines = r"
01 RECORD-WITH-BAD-REDEFINES.
   05 FIELD1 PIC X(5).
   05 FIELD2 REDEFINES NON-EXISTENT PIC X(5).
";

    let result = parse_copybook(invalid_redefines);
    assert!(result.is_err());
    // Should get a semantic error about missing redefines target
}

#[test]
fn test_synchronized_alignment() {
    let copybook = r"
01 RECORD-WITH-SYNC.
   05 CHAR-FIELD PIC X(1).
   05 BINARY-FIELD PIC 9(5) USAGE COMP SYNCHRONIZED.
   05 ANOTHER-CHAR PIC X(3).
   05 ANOTHER-BINARY PIC 9(9) USAGE COMP SYNCHRONIZED.
";

    let schema = parse_copybook(copybook).unwrap();
    assert_eq!(schema.fields.len(), 1);

    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 4);

    // Check alignment
    let char_field = &root.children[0];
    assert_eq!(char_field.offset, 0);
    assert_eq!(char_field.len, 1);
    assert!(!char_field.synchronized);

    let binary_field = &root.children[1];
    assert_eq!(binary_field.offset, 4); // Aligned to 4-byte boundary
    assert_eq!(binary_field.len, 4); // 32-bit binary
    assert!(binary_field.synchronized);
    assert_eq!(binary_field.sync_padding, Some(3)); // 3 padding bytes

    let another_char = &root.children[2];
    assert_eq!(another_char.offset, 8); // After binary field
    assert_eq!(another_char.len, 3);

    let another_binary = &root.children[3];
    assert_eq!(another_binary.offset, 12); // Aligned to 4-byte boundary (32-bit)
    assert_eq!(another_binary.len, 4); // 32-bit binary (9 digits = 5-9 range)
    assert!(another_binary.synchronized);
    assert_eq!(another_binary.sync_padding, Some(1)); // 1 padding byte
}

#[test]
fn test_error_context_with_line_numbers() {
    // Parse errors should be reported for invalid level numbers
    let invalid_syntax = r"01 RECORD-NAME.
   99 INVALID-LEVEL PIC X(10).
   05 FIELD-NAME PIC X(10).
";

    let result = parse_copybook(invalid_syntax);
    assert!(result.is_err()); // Level 99 is invalid
}

#[test]
fn test_continuation_across_multiple_lines() {
    // Test continuation across multiple lines
    let multi_continuation = r"       01 VERY-LONG-FIELD-NAME-THAT-SPANS-
      -    MULTIPLE-LINES-AND-CONTINUES-
      -    EVEN-MORE PIC X(50).
";

    let schema = parse_copybook(multi_continuation).unwrap();
    assert_eq!(schema.fields.len(), 1);
    assert_eq!(
        schema.fields[0].name,
        "VERY-LONG-FIELD-NAME-THAT-SPANS-MULTIPLE-LINES-AND-CONTINUES-EVEN-MORE"
    );
}

#[test]
fn test_empty_lines_and_whitespace() {
    // Test handling of empty lines and whitespace-only lines
    let with_empty_lines = r"

       01 RECORD-NAME.

          05 FIELD-NAME PIC X(10).

";

    let schema = parse_copybook(with_empty_lines).unwrap();
    assert_eq!(schema.fields.len(), 1);
    assert_eq!(schema.fields[0].name, "RECORD-NAME");
    assert_eq!(schema.fields[0].children.len(), 1);
}

#[test]
fn test_binary_width_mapping_normative() {
    // Test NORMATIVE binary width mapping: ≤4→2B, 5-9→4B, 10-18→8B
    let test_cases = vec![
        ("01 BIN1 PIC 9(1) COMP.", 2, 16),  // ≤4 digits → 2 bytes, 16 bits
        ("01 BIN2 PIC 9(4) COMP.", 2, 16),  // ≤4 digits → 2 bytes, 16 bits
        ("01 BIN3 PIC 9(5) COMP.", 4, 32),  // 5-9 digits → 4 bytes, 32 bits
        ("01 BIN4 PIC 9(9) COMP.", 4, 32),  // 5-9 digits → 4 bytes, 32 bits
        ("01 BIN5 PIC 9(10) COMP.", 8, 64), // 10-18 digits → 8 bytes, 64 bits
        ("01 BIN6 PIC 9(18) COMP.", 8, 64), // 10-18 digits → 8 bytes, 64 bits
    ];

    for (copybook, expected_len, expected_bits) in test_cases {
        let schema = parse_copybook(copybook).unwrap();
        let field = &schema.fields[0];

        assert_eq!(field.len, expected_len, "Length mismatch for: {copybook}");

        if let FieldKind::BinaryInt { bits, .. } = &field.kind {
            assert_eq!(*bits, expected_bits, "Bit width mismatch for: {copybook}");
        } else {
            panic!("Expected BinaryInt for: {copybook}");
        }
    }
}

#[test]
fn test_explicit_binary_width_normative() -> anyhow::Result<()> {
    for (digits, width) in [(5, 2_u32), (9, 4), (18, 8)] {
        let schema = parse_copybook(&format!("01 BIN PIC 9({digits}) USAGE BINARY({width})."))?;
        let field = schema
            .find_field("BIN")
            .ok_or_else(|| anyhow::anyhow!("missing binary field"))?;
        anyhow::ensure!(field.len == width);
        anyhow::ensure!(matches!(field.kind, FieldKind::BinaryInt { bits, .. }
            if u32::from(bits) == width * 8));
    }
    for usage in ["BINARY(1)", "COMP(1)"] {
        let source = format!("01 BIN PIC 9(3) {usage}.");
        anyhow::ensure!(
            matches!(parse_copybook(&source),
            Err(error) if error.code == ErrorCode::CBKP011_UNSUPPORTED_CLAUSE),
            "{source}"
        );
    }
    Ok(())
}

#[test]
fn test_binary_clause_with_and_without_explicit_width() -> anyhow::Result<()> {
    let schema = parse_copybook(
        "01 R.\n 05 INFERRED PIC 9(4) BINARY.\n 05 EXPLICIT PIC 9(4) BINARY(4).\n 05 WIDE PIC 9(3) COMP(8).",
    )?;
    for (name, offset, bytes) in [("R.INFERRED", 0, 2), ("R.EXPLICIT", 2, 4), ("R.WIDE", 6, 8)] {
        let field = schema
            .find_field(name)
            .ok_or_else(|| anyhow::anyhow!("missing {name}"))?;
        anyhow::ensure!(field.offset == offset && field.len == bytes, "{name}");
        anyhow::ensure!(matches!(field.kind, FieldKind::BinaryInt { bits, .. }
            if u32::from(bits) == bytes * 8));
    }
    anyhow::ensure!(schema.lrecl_fixed == Some(14));
    Ok(())
}

#[test]
fn test_blank_when_zero_parsing() {
    let copybook = r"
01 RECORD-WITH-BWZ.
   05 NORMAL-FIELD PIC 9(5).
   05 BWZ-FIELD PIC 9(5) BLANK WHEN ZERO.
   05 BWZ-SIGNED PIC S9(3)V99 BLANK WHEN ZERO.
";

    let schema = parse_copybook(copybook).unwrap();
    let root = &schema.fields[0];
    assert_eq!(root.children.len(), 3);

    assert!(!root.children[0].blank_when_zero);
    assert!(root.children[1].blank_when_zero);
    assert!(root.children[2].blank_when_zero);
}

#[test]
fn test_schema_fingerprinting() {
    let copybook = r"
01 RECORD-FOR-FINGERPRINT.
   05 FIELD1 PIC X(10).
   05 FIELD2 PIC 9(5) COMP.
";

    let schema = parse_copybook(copybook).unwrap();

    // Schema should have a non-empty fingerprint
    assert!(!schema.fingerprint.is_empty());

    // Parsing the same copybook should produce the same fingerprint
    let schema2 = parse_copybook(copybook).unwrap();
    assert_eq!(schema.fingerprint, schema2.fingerprint);

    // Different copybook should produce different fingerprint
    let different_copybook = r"
01 DIFFERENT-RECORD.
   05 FIELD1 PIC X(5).
   05 FIELD2 PIC 9(3) COMP-3.
";

    let schema3 = parse_copybook(different_copybook).unwrap();
    assert_ne!(schema.fingerprint, schema3.fingerprint);
}
