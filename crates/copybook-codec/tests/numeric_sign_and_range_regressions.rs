// SPDX-License-Identifier: AGPL-3.0-or-later
//! Regression coverage for numeric values that used to be altered silently:
//! dropped signs, extra signs, discarded decimals, out-of-range IBM hex
//! floats, and zeros that `BLANK WHEN ZERO` failed to recognise.
//!
//! Expected bytes are written by hand from the IBM zoned, packed, and
//! hexadecimal floating-point layouts, not produced by the encoder.

use anyhow::{Result, bail, ensure};
use copybook_codec::numeric::{
    SmallDecimal, ZonedEncodingFormat, decode_float_double_ibm_hex, decode_float_single_ibm_hex,
    encode_packed_decimal, encode_zoned_decimal, encode_zoned_decimal_sign_separate,
    encode_zoned_decimal_with_bwz, encode_zoned_decimal_with_format,
    should_encode_as_blank_when_zero,
};
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, FloatFormat, RecordFormat, decode_record, encode_record,
};
use copybook_core::{ErrorCode, SignPlacement, SignSeparateInfo, parse_copybook};
use serde_json::json;

const EBCDIC_CODEPAGES: [Codepage; 5] = [
    Codepage::CP037,
    Codepage::CP273,
    Codepage::CP500,
    Codepage::CP1047,
    Codepage::CP1140,
];

fn ensure_code<T>(
    result: copybook_core::Result<T>,
    expected: ErrorCode,
    context: &str,
) -> Result<()> {
    match result {
        Ok(_) => bail!("{context}: expected {expected}, got success"),
        Err(error) => ensure!(
            error.code == expected,
            "{context}: expected {expected}, got {error}"
        ),
    }
    Ok(())
}

/// Signed values ending in zero: (text, digits, scale, EBCDIC bytes, ASCII bytes).
type TrailingZeroCase = (&'static str, u16, i16, &'static [u8], &'static [u8]);

const TRAILING_ZERO_CASES: [TrailingZeroCase; 8] = [
    ("-10", 3, 0, &[0xF0, 0xF1, 0xD0], b"01}"),
    ("-100", 3, 0, &[0xF1, 0xF0, 0xD0], b"10}"),
    ("-120", 3, 0, &[0xF1, 0xF2, 0xD0], b"12}"),
    ("-0.10", 3, 2, &[0xF0, 0xF1, 0xD0], b"01}"),
    ("-12.50", 5, 2, &[0xF0, 0xF1, 0xF2, 0xF5, 0xD0], b"0125}"),
    ("10", 3, 0, &[0xF0, 0xF1, 0xC0], b"01{"),
    ("120", 3, 0, &[0xF1, 0xF2, 0xC0], b"12{"),
    ("0.10", 3, 2, &[0xF0, 0xF1, 0xC0], b"01{"),
];

#[test]
fn zoned_values_ending_in_zero_keep_their_sign_in_every_codepage() -> Result<()> {
    for (text, digits, scale, ebcdic, ascii) in TRAILING_ZERO_CASES {
        for codepage in EBCDIC_CODEPAGES {
            let encoded = encode_zoned_decimal(text, digits, scale, true, codepage)?;
            ensure!(
                encoded == ebcdic,
                "{text} in {codepage}: got {encoded:02X?}, want {ebcdic:02X?}"
            );
        }
        let encoded = encode_zoned_decimal(text, digits, scale, true, Codepage::ASCII)?;
        ensure!(
            encoded == ascii,
            "{text} in ASCII: got {encoded:02X?}, want {ascii:02X?}"
        );
        let overridden = encode_zoned_decimal_with_format(
            text,
            digits,
            scale,
            true,
            Codepage::ASCII,
            Some(ZonedEncodingFormat::Ebcdic),
        )?;
        ensure!(
            overridden == ebcdic,
            "{text} with EBCDIC override: got {overridden:02X?}, want {ebcdic:02X?}"
        );
    }
    Ok(())
}

#[test]
fn whole_zero_keeps_the_preferred_ebcdic_zone() -> Result<()> {
    for text in ["0", "000", "-0", "-000"] {
        for codepage in EBCDIC_CODEPAGES {
            let encoded = encode_zoned_decimal(text, 3, 0, true, codepage)?;
            ensure!(
                encoded == [0xF0, 0xF0, 0xF0],
                "{text} in {codepage}: got {encoded:02X?}"
            );
        }
    }
    Ok(())
}

#[test]
fn negative_records_ending_in_zero_round_trip_in_every_codepage() -> Result<()> {
    let schema = parse_copybook("01 REC.\n   05 AMT PIC S9(3)V99.\n")?;
    // -12.50 with the 0xD sign zone on the final zero.
    let original = [0xF0, 0xF1, 0xF2, 0xF5, 0xD0];
    for codepage in EBCDIC_CODEPAGES {
        let decode = DecodeOptions::new()
            .with_codepage(codepage)
            .with_format(RecordFormat::Fixed);
        let encode = EncodeOptions::new()
            .with_codepage(codepage)
            .with_format(RecordFormat::Fixed);
        let json = decode_record(&schema, &original, &decode)?;
        ensure!(json["AMT"] == json!("-12.50"), "{codepage}: {json}");
        let encoded = encode_record(&schema, &json, &encode)?;
        ensure!(encoded == original, "{codepage}: got {encoded:02X?}");
    }
    Ok(())
}

#[test]
fn negative_values_are_rejected_for_unsigned_fields() -> Result<()> {
    for codepage in [Codepage::ASCII, Codepage::CP037] {
        ensure_code(
            encode_zoned_decimal("-005", 3, 0, false, codepage),
            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
            "zoned -005",
        )?;
    }
    ensure_code(
        encode_packed_decimal("-1.23", 3, 2, false),
        ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
        "packed -1.23",
    )?;

    // Negative zero has no sign to lose.
    ensure!(encode_zoned_decimal("-0", 3, 0, false, Codepage::CP037)? == [0xF0; 3]);
    ensure!(encode_packed_decimal("-0", 3, 0, false)? == [0x00, 0x0F]);
    Ok(())
}

#[test]
fn negative_values_in_unsigned_record_fields_fail_the_record() -> Result<()> {
    let options = EncodeOptions::new()
        .with_codepage(Codepage::CP037)
        .with_format(RecordFormat::Fixed);
    for picture in ["PIC 9(3)", "PIC 9(3) COMP-3"] {
        let schema = parse_copybook(&format!("01 REC.\n   05 QTY {picture}.\n"))?;
        ensure_code(
            encode_record(&schema, &json!({"QTY": "-5"}), &options),
            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
            picture,
        )?;
    }
    Ok(())
}

#[test]
fn a_second_sign_is_rejected() -> Result<()> {
    for (text, scale) in [
        ("--5", 0),
        ("-+5", 0),
        ("+-5", 0),
        ("++5", 0),
        ("--1.23", 2),
        ("1.-3", 2),
        ("1.+3", 2),
    ] {
        ensure_code(
            SmallDecimal::from_str(text, scale),
            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
            text,
        )?;
    }
    ensure!(SmallDecimal::from_str("+5", 0)? == SmallDecimal::new(5, 0, false));
    ensure!(SmallDecimal::from_str("+1.23", 2)? == SmallDecimal::new(123, 2, false));
    ensure!(SmallDecimal::from_str("-1.23", 2)? == SmallDecimal::new(123, 2, true));
    Ok(())
}

#[test]
fn sign_separate_rejects_decimals_it_would_discard() -> Result<()> {
    for placement in [SignPlacement::Leading, SignPlacement::Trailing] {
        let sign = SignSeparateInfo { placement };
        for text in ["1.239", "-1.239", "-0.001"] {
            let mut buffer = [0xAA; 6];
            ensure_code(
                encode_zoned_decimal_sign_separate(text, 5, 2, &sign, Codepage::ASCII, &mut buffer),
                ErrorCode::CBKE505_SCALE_MISMATCH,
                text,
            )?;
            ensure!(buffer == [0xAA; 6], "{text}: buffer written on failure");
        }
    }

    // Shorter fractions and surplus zeros keep the value exact.
    let sign = SignSeparateInfo {
        placement: SignPlacement::Leading,
    };
    for (text, expected) in [
        ("1.23", b"+00123"),
        ("-1.230", b"-00123"),
        ("1.2", b"+00120"),
        ("1", b"+00100"),
    ] {
        let mut buffer = [0; 6];
        encode_zoned_decimal_sign_separate(text, 5, 2, &sign, Codepage::ASCII, &mut buffer)?;
        ensure!(&buffer == expected, "{text}: got {buffer:02X?}");
    }
    Ok(())
}

#[test]
fn ibm_hex_comp1_outside_the_f32_range_is_an_error() -> Result<()> {
    // 0x6A22B1C4 = 0x0.22B1C4 * 16^42 (about 5.07e49), above f32::MAX.
    // 0x1722B1C4 = 0x0.22B1C4 * 16^-41 (about 5.8e-51), below the smallest f32.
    // 0x1FFFFFFF = 0x0.FFFFFF * 16^-33 (about 2^-132) needs 24 significant
    // bits, but an f32 subnormal of that size only has 18.
    let out_of_range = [
        [0x6A, 0x22, 0xB1, 0xC4],
        [0xEA, 0x22, 0xB1, 0xC4],
        [0x17, 0x22, 0xB1, 0xC4],
        [0x1F, 0xFF, 0xFF, 0xFF],
    ];
    let schema = parse_copybook("01 REC.\n   05 RATE COMP-1.\n")?;
    let options = DecodeOptions::new()
        .with_codepage(Codepage::CP037)
        .with_format(RecordFormat::Fixed)
        .with_float_format(FloatFormat::IbmHex);
    for word in out_of_range {
        let context = format!("{word:02X?}");
        ensure_code(
            decode_float_single_ibm_hex(&word),
            ErrorCode::CBKD101_INVALID_FIELD_TYPE,
            &context,
        )?;
        ensure_code(
            decode_record(&schema, &word, &options),
            ErrorCode::CBKD101_INVALID_FIELD_TYPE,
            &context,
        )?;
    }
    Ok(())
}

#[test]
fn ibm_hex_comp1_inside_the_f32_range_is_exact() -> Result<()> {
    // -118.625 = -0x76.A = -0x0.76A * 16^2; 2^-149 = 0x0.8 * 16^-37.
    for (word, expected) in [
        ([0xC2, 0x76, 0xA0, 0x00], -118.625_f32),
        ([0x1B, 0x80, 0x00, 0x00], f32::from_bits(1)),
        // 0x60FFFFFF = 0x0.FFFFFF * 16^32 = f32::MAX.
        ([0x60, 0xFF, 0xFF, 0xFF], f32::MAX),
        ([0x00, 0x00, 0x00, 0x00], 0.0),
        // Unnormalised zero with a non-zero characteristic.
        ([0x7F, 0x00, 0x00, 0x00], 0.0),
    ] {
        let value = decode_float_single_ibm_hex(&word)?;
        ensure!(
            value.to_bits() == expected.to_bits(),
            "{word:02X?}: got {value:e}, want {expected:e}"
        );
    }
    // COMP-2 keeps the full IBM range.
    let wide = decode_float_double_ibm_hex(&[0x6A, 0x22, 0xB1, 0xC4, 0, 0, 0, 0])?;
    ensure!(wide > 5.0e49 && wide < 5.1e49, "got {wide:e}");
    Ok(())
}

#[test]
fn blank_when_zero_decides_on_the_numeric_value() -> Result<()> {
    for text in ["0", "000", "-0", "+0", "0.00", "-0.00", "000.00", " 000 "] {
        ensure!(should_encode_as_blank_when_zero(text, true), "{text:?}");
        ensure!(!should_encode_as_blank_when_zero(text, false), "{text:?}");
    }
    for text in ["1", "001", "-0.01", "100", "--0", "-", ".", "0.0.0", "zero"] {
        ensure!(!should_encode_as_blank_when_zero(text, true), "{text:?}");
    }
    ensure!(encode_zoned_decimal_with_bwz("000", 3, 0, false, Codepage::CP037, true)? == [0x40; 3]);
    ensure!(
        encode_zoned_decimal_with_bwz("-0.00", 5, 2, true, Codepage::ASCII, true)? == *b"     "
    );
    Ok(())
}

#[test]
fn blank_when_zero_preserves_zoned_override_for_nonzero_values() -> anyhow::Result<()> {
    let schema = copybook_core::parse_copybook("01 N PIC 999 BLANK WHEN ZERO.")?;
    let options = copybook_codec::EncodeOptions::new()
        .with_codepage(copybook_codec::Codepage::CP037)
        .with_bwz_encode(true)
        .with_zoned_encoding_override(Some(copybook_codec::ZonedEncodingFormat::Ascii));
    for (value, expected) in [("000", [0x40; 3]), ("123", *b"123")] {
        let encoded =
            copybook_codec::encode_record(&schema, &serde_json::json!({"N": value}), &options)?;
        anyhow::ensure!(encoded == expected, "{value} encoded as {encoded:?}");
    }
    Ok(())
}
