// SPDX-License-Identifier: AGPL-3.0-or-later

use anyhow::{Context, Result, ensure};
use copybook_core::{ErrorCode, FieldKind, parse_copybook, pic::PicClause};

#[test]
fn explicit_point_after_repetition_is_a_display_byte() -> Result<()> {
    for (picture, width) in [
        ("9(3).9(2)", 6),
        ("Z(5).9(2)", 8),
        ("9(3).99", 6),
        ("999.99", 6),
    ] {
        let source = format!("01 R. 05 AMT PIC {picture}. 05 TAIL PIC X.");
        let schema = parse_copybook(&source)?;
        let amount = schema.find_field("R.AMT").context("amount")?;
        let tail = schema.find_field("R.TAIL").context("tail")?;
        ensure!(
            matches!(&amount.kind, FieldKind::EditedNumeric {
            pic_string, scale: 2, signed: false, ..
        } if pic_string == picture),
            "{picture}: {:?}",
            amount.kind
        );
        ensure!(amount.len == width && tail.offset == width, "{picture}");
        ensure!(schema.lrecl_fixed == Some(width + 1), "{picture}");
    }
    Ok(())
}

#[test]
fn separator_period_does_not_consume_the_next_level() -> Result<()> {
    for picture in ["9(3)", "999", "Z(3)"] {
        let schema = parse_copybook(&format!("01 R. 05 AMT PIC {picture}. 5 TAIL PIC X."))?;
        ensure!(schema.find_field("R.AMT.TAIL").is_none());
        ensure!(schema.find_field("R.TAIL").context("tail")?.offset == 3);
    }
    Ok(())
}

#[test]
fn implied_point_can_precede_all_digits() -> Result<()> {
    for (picture, digits, signed) in [("V9", 1, false), ("V99", 2, false), ("SV9(3)", 3, true)] {
        let parsed = PicClause::parse(picture)?;
        ensure!(PicClause::parse(&parsed.to_string())? == parsed);
        let schema = parse_copybook(&format!("01 F PIC {picture}."))?;
        let field = schema.find_field("F").context("fraction")?;
        ensure!(
            matches!(field.kind, FieldKind::ZonedDecimal { digits: d, scale, signed: s, .. }
            if d == digits && scale == i16::try_from(digits)? && s == signed)
        );
        ensure!(field.len == u32::from(digits));
    }
    Ok(())
}

#[test]
fn invalid_decimal_pictures_are_refused() -> Result<()> {
    for picture in [
        "V",
        "SV",
        "VX",
        "V9V9",
        "V(2)",
        "9(3).9.9",
        "9(3)V9.99",
        "X(3).9(2)",
    ] {
        let source = format!("01 F PIC {picture}.");
        let error = parse_copybook(&source)
            .err()
            .with_context(|| source.clone())?;
        ensure!(
            error.code == ErrorCode::CBKP101_INVALID_PIC,
            "{source}: {error}"
        );
    }
    Ok(())
}
