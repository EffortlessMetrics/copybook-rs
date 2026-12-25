// SPDX-License-Identifier: AGPL-3.0-or-later

use anyhow::{Result, ensure};
use copybook_core::{
    parse_copybook,
    schema_diff::{FieldChangeKind, diff_schemas},
};

#[test]
fn group_array_shape_matters_even_at_constant_record_length() -> Result<()> {
    for (before, after) in [
        (
            "OCCURS 1 TO 5 DEPENDING ON N",
            "OCCURS 2 TO 5 DEPENDING ON N",
        ),
        (
            "OCCURS 1 TO 5 DEPENDING ON N",
            "OCCURS 1 TO 5 DEPENDING ON M",
        ),
        ("OCCURS 5", "OCCURS 1 TO 5 DEPENDING ON N"),
        ("", "OCCURS 1"),
    ] {
        let build = |occurs| {
            parse_copybook(&format!(
                "01 R.\n 05 N PIC 9.\n 05 M PIC 9.\n 05 ROWS {occurs}.\n  10 ITEM PIC X."
            ))
        };
        let base = build(before)?;
        let head = build(after)?;
        let diff = diff_schemas(&base, &head);
        ensure!(
            !diff.lrecl_changed() && diff.is_breaking(),
            "{before} -> {after}"
        );
        ensure!(
            diff.changes.len() == 1
                && diff.changes.iter().any(
                    |change| change.path == "R.ROWS" && change.kind == FieldChangeKind::Changed
                )
        );
        ensure!(!diff_schemas(&head, &head).is_breaking());
    }
    Ok(())
}

#[test]
fn blank_when_zero_and_repeated_filler_are_not_hidden() -> Result<()> {
    let base = parse_copybook("01 R. 05 FILLER PIC 9. 05 FILLER PIC X.")?;
    let head = parse_copybook("01 R. 05 FILLER PIC 9 BLANK WHEN ZERO. 05 FILLER PIC X.")?;
    let diff = diff_schemas(&base, &head);
    ensure!(diff.is_breaking() && !diff.lrecl_changed());
    ensure!(diff.changes.iter().any(|change| {
        change.kind == FieldChangeKind::Changed
            && change
                .base
                .as_ref()
                .is_some_and(|layout| layout.offset == 0)
    }));
    Ok(())
}
