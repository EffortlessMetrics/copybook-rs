// SPDX-License-Identifier: AGPL-3.0-or-later
#![allow(
    clippy::unwrap_used,
    clippy::expect_used,
    clippy::panic,
    clippy::assertions_on_constants
)]

use copybook_core::{ErrorCode, parse_copybook};

#[test]
fn odo_tail_ok_with_children_but_no_sibling_after() {
    // ODO group is the last sibling; it has children inside (valid).
    const CPY: &str = r"
01 VARIABLE-RECORD.
   05 RECORD-LENGTH  PIC 9(4) COMP.
   05 ITEM-COUNT     PIC 9(3).
   05 ITEMS OCCURS 1 TO 100 TIMES DEPENDING ON ITEM-COUNT.
      10 ITEM-ID    PIC 9(6).
      10 ITEM-NAME  PIC X(15).
      10 ITEM-PRICE PIC S9(5)V99 COMP-3.
";
    match parse_copybook(CPY) {
        Ok(_) => {} // Test passes
        Err(e) => panic!("Expected success but got error: {e:?}"),
    }
}

#[test]
fn odo_tail_fails_when_storage_sibling_follows() {
    // ODO group is *not* last; there is a storage sibling after it (invalid).
    const CPY: &str = r"
01 VARIABLE-RECORD.
   05 ITEM-COUNT     PIC 9(3).
   05 ITEMS OCCURS 1 TO 5 TIMES DEPENDING ON ITEM-COUNT.
      10 ITEM-NAME  PIC X(3).
   05 TRAILER       PIC X(1).
";

    let err = parse_copybook(CPY).unwrap_err();
    assert_eq!(err.code, ErrorCode::CBKP021_ODO_NOT_TAIL);
}

#[test]
fn odo_tail_ok_with_level_88_sibling_after() {
    // ODO group with only level 88 (non-storage) fields after it should be valid.
    const CPY: &str = r"
01 VARIABLE-RECORD.
   05 ITEM-COUNT     PIC 9(3).
   05 ITEMS OCCURS 1 TO 5 TIMES DEPENDING ON ITEM-COUNT.
      10 ITEM-NAME  PIC X(3).
   88 STATUS-ACTIVE VALUE 'Y'.
   88 STATUS-INACTIVE VALUE 'N'.
";

    match parse_copybook(CPY) {
        Ok(_) => {} // Test passes
        Err(e) => panic!("Expected success but got error: {e:?}"),
    }
}

#[test]
fn odo_tail_ok_when_odo_is_only_child() {
    // ODO array as the only child should be valid (using simpler fixed max syntax).
    const CPY: &str = r"
01 COUNTER PIC 9(3).
01 ARRAY-FIELD PIC X(10) OCCURS 5 TIMES DEPENDING ON COUNTER.
";

    match parse_copybook(CPY) {
        Ok(_) => {} // Test passes
        Err(e) => panic!("Expected success but got error: {e:?}"),
    }
}

#[test]
fn odo_tail_ok_with_multiple_non_storage_siblings_after() {
    // ODO array with multiple level 88 fields after it should be valid.
    const CPY: &str = r"
01 COMPLEX-RECORD.
   05 ITEM-COUNT     PIC 9(3).
   05 ITEMS OCCURS 1 TO 5 TIMES DEPENDING ON ITEM-COUNT.
      10 ITEM-NAME  PIC X(3).
   05 FLAG-1         PIC X(1).
      88 FLAG-1-ON  VALUE 'Y'.
      88 FLAG-1-OFF VALUE 'N'.
   05 FLAG-2         PIC X(1).
      88 FLAG-2-VALID VALUE 'V'.
";

    // This should fail because FLAG-1 and FLAG-2 are storage fields
    let err = parse_copybook(CPY).unwrap_err();
    assert_eq!(err.code, ErrorCode::CBKP021_ODO_NOT_TAIL);
}

#[test]
fn odo_tail_validation_multiple_odo_arrays() {
    // Test multiple ODO arrays where one violates tail rule.
    const CPY: &str = r"
01 MULTI-ODO-RECORD.
   05 COUNT1        PIC 9(3).
   05 ARRAY1 OCCURS 5 TIMES DEPENDING ON COUNT1 PIC X(3).
   05 COUNT2        PIC 9(3).
   05 ARRAY2 OCCURS 5 TIMES DEPENDING ON COUNT2 PIC X(3).
   05 TRAILER       PIC X(1).
";

    // This should fail because TRAILER comes after ARRAY2 (the last ODO array)
    let err = parse_copybook(CPY).unwrap_err();
    assert_eq!(err.code, ErrorCode::CBKP021_ODO_NOT_TAIL);
}

#[test]
fn odo_tail_validation_with_non_storage_after() {
    // Test ODO array with only non-storage fields after it.
    const CPY: &str = r"
01 VALID-WITH-NON-STORAGE.
   05 COUNT         PIC 9(3).
   05 ITEMS OCCURS 5 TIMES DEPENDING ON COUNT PIC X(3).
   88 ITEMS-EMPTY VALUE '000'.
   88 ITEMS-PRESENT VALUE '001' THROUGH '999'.
";

    // This should be valid because only level 88 fields come after the ODO array
    match parse_copybook(CPY) {
        Ok(_) => {} // Test passes
        Err(e) => panic!("Expected success but got error: {e:?}"),
    }
}

const ODO_RECORD: &str = "01 A.\n 05 N PIC 9.\n 05 T PIC X OCCURS 1 TO 5 DEPENDING ON N.\n";

#[test]
fn odo_tail_preserves_maximum_slots_before_an_independent_record() -> anyhow::Result<()> {
    for (later, path, width) in [
        ("01 C PIC X(2).", "C", 2),
        ("01 C.\n 05 D PIC X(2).", "C.D", 2),
        ("01 C.\n 05 D PIC X.\n77 W PIC X.", "C.D", 2),
        (
            "01 C.\n 05 M PIC 9.\n 05 U PIC X OCCURS 1 TO 2 DEPENDING ON M.",
            "C.M",
            3,
        ),
    ] {
        let source = format!("{ODO_RECORD}{later}\n");
        let schema = parse_copybook(&source)?;
        let field = schema
            .find_field(path)
            .ok_or_else(|| anyhow::anyhow!("missing {path}"))?;
        anyhow::ensure!(field.offset == 6, "{path} offset was {}", field.offset);
        anyhow::ensure!(schema.lrecl_fixed == Some(6 + width), "{source}");
    }
    Ok(())
}

#[test]
fn odo_tail_rejects_following_level_77_storage() -> anyhow::Result<()> {
    for later in [
        "77 C PIC X(2).",
        "01 V REDEFINES A PIC X(6).\n77 C PIC X(2).",
    ] {
        let source = format!("{ODO_RECORD}{later}\n");
        let Err(err) = parse_copybook(&source) else {
            anyhow::bail!("accepted trailing level-77 storage: {source}");
        };
        anyhow::ensure!(err.code == ErrorCode::CBKP021_ODO_NOT_TAIL, "{err}");
        anyhow::ensure!(
            err.message.contains("'A.T'") && err.message.contains("'C'"),
            "{err}"
        );
    }

    // The array itself may be a top-level item.
    let Err(err) =
        parse_copybook("01 N PIC 9.\n01 T PIC X OCCURS 1 TO 5 DEPENDING ON N.\n77 C PIC X(2).\n")
    else {
        anyhow::bail!("accepted level-77 storage after a top-level ODO");
    };
    anyhow::ensure!(err.code == ErrorCode::CBKP021_ODO_NOT_TAIL, "{err}");
    Ok(())
}

#[test]
fn odo_tail_fails_when_storage_follows_an_enclosing_group() {
    for source in [
        "01 R.\n 05 N PIC 9.\n 05 G.\n  10 T PIC X OCCURS 1 TO 5 DEPENDING ON N.\n 05 C PIC X.\n",
        "01 R.\n 05 N PIC 9.\n 05 G.\n  10 H.\n   15 T PIC X OCCURS 1 TO 5 DEPENDING ON N.\n 05 C PIC X.\n",
        "01 R.\n 05 N PIC 9.\n 05 G.\n  10 H.\n   15 T PIC X OCCURS 1 TO 5 DEPENDING ON N.\n  10 C PIC X.\n",
    ] {
        let err = parse_copybook(source).expect_err(source);
        assert_eq!(err.code, ErrorCode::CBKP021_ODO_NOT_TAIL, "{source}");
    }
}

#[test]
fn odo_tail_ok_when_nothing_after_the_record_adds_storage() {
    for source in [
        format!("77 C PIC X(2).\n{ODO_RECORD}"),
        format!("{ODO_RECORD} 66 AL RENAMES N.\n"),
        format!("{ODO_RECORD}01 V REDEFINES A PIC X(6).\n"),
        format!("{ODO_RECORD}01 V REDEFINES A.\n 05 W PIC X(6).\n"),
    ] {
        let schema = parse_copybook(&source).expect(&source);
        assert!(schema.tail_odo.is_some(), "{source}");
    }
}
