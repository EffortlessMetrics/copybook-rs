// SPDX-License-Identifier: AGPL-3.0-or-later
//! COBOL editing rules for suppressed insertion characters, floating insertion
//! and fully suppressed zeros.
//!
//! Expected images are derived by hand from the PICTURE clause editing rules
//! in the COBOL standard, never from the encoder's own output:
//!
//! - a simple insertion character inside, or immediately right of, a
//!   suppression or floating string takes the fill character until the first
//!   significant digit;
//! - a floating string of n symbols holds n - 1 digits, with one symbol next to
//!   the first significant digit or the decimal point;
//! - zero in a picture whose digit positions are all suppressible is all
//!   spaces, or all asterisks except for the decimal point.
#![allow(clippy::expect_used, clippy::unwrap_used)]

use copybook_codec::edited_pic::{
    decode_edited_numeric, encode_edited_numeric, tokenize_edited_pic,
};
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, RecordFormat, decode_record, encode_record,
};
use copybook_core::{ErrorCode, Result, parse_copybook};

fn encode(picture: &str, value: &str, scale: u16) -> Result<String> {
    encode_edited_numeric(value, &tokenize_edited_pic(picture)?, scale, false)
}

fn decode(picture: &str, image: &str, scale: u16) -> Result<String> {
    decode_edited_numeric(image, &tokenize_edited_pic(picture)?, scale, false)
        .map(|value| value.to_decimal_string())
}

/// Assert that each value encodes to the COBOL image and decodes back from it.
fn assert_images(cases: &[(&str, u16, &str, &str)]) {
    for &(picture, scale, value, image) in cases {
        assert_eq!(
            encode(picture, value, scale).as_deref(),
            Ok(image),
            "encode {value} as {picture}"
        );
        assert_eq!(
            decode(picture, image, scale).as_deref(),
            Ok(value),
            "decode {image:?} as {picture}"
        );
    }
}

#[test]
fn suppressed_insertion_characters_take_the_fill_character() {
    assert_images(&[
        ("ZZZ,ZZ9", 0, "0", "      0"),
        ("ZZZ,ZZ9", 0, "5", "      5"),
        ("ZZZ,ZZ9", 0, "123", "    123"),
        ("ZZZ,ZZ9", 0, "1234", "  1,234"),
        ("ZZZ,999", 0, "5", "    005"),
        ("Z,ZZZ,ZZ9", 0, "12345", "   12,345"),
        ("ZZZ,ZZ9.99", 2, "123.45", "    123.45"),
        ("$ZZ,ZZZ.99", 2, "5.25", "$     5.25"),
        ("$ZZ,ZZZ.99", 2, "0.05", "$      .05"),
        ("***,**9", 0, "5", "******5"),
        ("***,**9.99", 2, "12.34", "*****12.34"),
        ("***,**9.99", 2, "1234.56", "**1,234.56"),
        ("-ZZZ,ZZ9", 0, "-12", "-     12"),
        ("ZZ/ZZ/ZZ", 0, "10203", " 1/02/03"),
        ("ZZ/ZZ/ZZ", 0, "3", "       3"),
        ("ZZZBZZ9", 0, "45", "     45"),
        ("***B**9", 0, "45", "*****45"),
    ]);
}

#[test]
fn literal_insertion_characters_written_by_earlier_releases_still_decode() {
    assert_eq!(decode("ZZZ,ZZ9", "   ,  5", 0).unwrap(), "5");
    assert_eq!(decode("***,**9.99", "***,*12.34", 2).unwrap(), "12.34");
}

#[test]
fn insertion_characters_right_of_a_digit_must_be_present() {
    for (picture, image) in [("ZZZ,ZZ9", "  1 234"), ("***,**9", "**1*234")] {
        assert_eq!(
            decode(picture, image, 0).unwrap_err().code,
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            "{picture} {image:?}"
        );
    }
}

#[test]
fn floating_symbol_sits_next_to_the_first_significant_digit() {
    assert_images(&[
        ("$$$9", 0, "0", "  $0"),
        ("$$$9", 0, "12", " $12"),
        ("$$$9", 0, "123", "$123"),
        ("$$$9.99", 2, "5.00", "  $5.00"),
        ("$$,$$9.99", 2, "12.34", "   $12.34"),
        ("$$,$$9.99", 2, "123.45", "  $123.45"),
        ("$$,$$9.99", 2, "1234.56", "$1,234.56"),
        ("$$$,999", 0, "5", "   $005"),
        ("$$$.99", 2, "0.05", "  $.05"),
        ("$$$$", 0, "7", "  $7"),
        ("$$$$", 0, "0", "    "),
        ("$$$9CR", 0, "-5", "  $5CR"),
        ("+++9", 0, "12", " +12"),
        ("+++9", 0, "-12", " -12"),
        ("+++9", 0, "0", "  +0"),
        ("---9", 0, "-5", "  -5"),
        ("---9", 0, "5", "   5"),
        ("---9", 0, "-123", "-123"),
        ("--,--9.99", 2, "-1234.56", "-1,234.56"),
        ("--,--9.99", 2, "1234.56", " 1,234.56"),
        ("$---9", 0, "-5", "$  -5"),
        ("+$$$9", 0, "-5", "-  $5"),
    ]);
}

#[test]
fn floating_string_overflow_is_rejected() {
    for (picture, value) in [("$$$9", "1234"), ("---9", "-1234"), ("$$,$$9", "12345")] {
        assert_eq!(
            encode(picture, value, 0).unwrap_err().code,
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            "{picture} {value}"
        );
    }
}

#[test]
fn malformed_floating_images_are_rejected() {
    for (picture, image, code) in [
        // Repeated symbols, as written by earlier releases.
        ("$$$9", "$$$5", ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT),
        ("---9", "---5", ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT),
        // Symbol missing, detached, or displaced by a digit.
        ("$$$9", "   5", ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT),
        ("+++9", "   5", ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH),
        ("$$$9", "$  5", ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT),
        ("$$$9", "1234", ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT),
        (
            "$$,$$9",
            " $,123",
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
        ),
        ("$$$$", "   $", ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT),
    ] {
        assert_eq!(
            decode(picture, image, 0).unwrap_err().code,
            code,
            "{picture} {image:?}"
        );
    }
}

#[test]
fn floating_pictures_require_a_digit_in_each_9_position() {
    for (picture, scale, image) in [
        ("---99", 0, "    5"),
        ("---99", 0, "   -5"),
        ("---9.99", 2, "    .50"),
        ("$$99", 0, "  $5"),
        ("+++99", 0, "   +5"),
        ("--,-99", 0, "     5"),
    ] {
        assert_eq!(
            decode(picture, image, scale).unwrap_err().code,
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            "{picture} {image:?}"
        );
    }
    assert_images(&[
        ("---99", 0, "5", "   05"),
        ("---99", 0, "-5", "  -05"),
        ("---9.99", 2, "0.50", "   0.50"),
        ("$$99", 0, "5", " $05"),
    ]);
}

#[test]
fn blank_zero_insert_right_of_a_floating_string_is_accepted() {
    // `0` immediately right of a floating string belongs to it, so COBOL
    // blanks it, or places the symbol in it.
    assert_eq!(decode("---09", "    5", 0).unwrap(), "5");
    assert_eq!(decode("---09", "   -5", 0).unwrap(), "-5");
}

#[test]
fn zero_insert_does_not_end_zero_suppression() {
    assert_images(&[
        ("0ZZ9", 0, "5", "0  5"),
        ("0ZZ9", 0, "123", "0123"),
        ("0ZZ9", 0, "0", "0  0"),
        ("0**9", 0, "5", "0**5"),
        ("$0ZZ9", 0, "5", "$0  5"),
        ("0/ZZ9", 0, "5", "0/  5"),
        ("ZZ0ZZ9", 0, "5", "     5"),
        ("ZZ0,ZZ9", 0, "5", "      5"),
        ("**0**9", 0, "5", "*****5"),
        ("0ZZ", 0, "0", "   "),
        ("**0**", 0, "0", "*****"),
        // `0` is still shown when a `9` or nothing suppressible follows it.
        ("0009", 0, "5", "0005"),
        ("**009", 0, "5", "**005"),
        ("$$09", 0, "5", " $05"),
        ("ZZ0.99", 2, "0.05", "  0.05"),
    ]);
    // Written by earlier releases.
    assert_eq!(decode("ZZ0ZZ9", "  0  5", 0).unwrap(), "5");
    assert_eq!(decode("0ZZ", "0  ", 0).unwrap(), "0");
    // The suppressed `0` that COBOL writes right of a `*` string.
    assert_eq!(decode("**09", "***5", 0).unwrap(), "5");
}

#[test]
fn fill_right_of_a_digit_in_a_zero_insert_picture_is_rejected() {
    for (picture, image) in [
        ("0ZZ9", "1  5"),
        ("0ZZ9", "01 5"),
        ("ZZ0ZZ9", " 10  5"),
        ("ZZ0ZZ9", "  * 05"),
    ] {
        assert_eq!(
            decode(picture, image, 0).unwrap_err().code,
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            "{picture} {image:?}"
        );
    }
}

#[test]
fn unsupported_repeated_symbols_are_rejected_in_both_directions() {
    for picture in [
        "$$$.$$", "+99+", "99++", "$$ZZ9", "$$**9", "$9$", "++$$9", "---$9",
    ] {
        let image = " ".repeat(picture.len());
        assert_eq!(
            encode(picture, "1", 0).unwrap_err().code,
            ErrorCode::CBKP051_UNSUPPORTED_EDITED_PIC,
            "encode {picture}"
        );
        assert_eq!(
            decode(picture, &image, 0).unwrap_err().code,
            ErrorCode::CBKP051_UNSUPPORTED_EDITED_PIC,
            "decode {picture}"
        );
    }
}

#[test]
fn repetition_count_on_an_unsupported_symbol_is_rejected() {
    assert_eq!(
        tokenize_edited_pic("$(4)9").unwrap_err().code,
        ErrorCode::CBKP001_SYNTAX
    );
}

#[test]
fn zero_in_a_fully_suppressed_picture() {
    assert_images(&[
        ("ZZZZ", 0, "0", "    "),
        ("ZZZ.ZZ", 2, "0", "      "),
        ("ZZZ.ZZ", 2, "0.05", "   .05"),
        ("$ZZ,ZZZ.ZZCR", 2, "0", "            "),
        ("***.**", 2, "0", "***.**"),
        ("***.**", 2, "0.05", "***.05"),
        ("$**,***.**", 2, "0", "*******.**"),
    ]);
}

#[test]
fn fill_after_a_digit_is_rejected() {
    for (picture, scale, image) in [
        ("ZZ9", 0, "1 2"),
        ("ZZZ.99", 2, "1  .50"),
        ("***9", 0, "1**2"),
        ("ZZZ9", 0, "0  2"),
        ("ZZZ.ZZ", 2, "  1.5 "),
    ] {
        assert_eq!(
            decode(picture, image, scale).unwrap_err().code,
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            "{picture} {image:?}"
        );
    }
}

#[test]
fn leading_zeros_in_the_value_are_not_significant() {
    assert_eq!(encode("ZZZ9", "0012", 0).unwrap(), "  12");
    assert_eq!(encode("ZZZ9", "00012", 0).unwrap(), "  12");
    assert_eq!(encode("ZZZ,ZZ9.99", "000005.00", 2).unwrap(), "      5.00");
    assert_eq!(encode("9999", "0012", 0).unwrap(), "0012");
}

#[test]
fn value_changes_are_rejected_instead_of_written() {
    // Non-zero decimals beyond the picture, including the negative that used
    // to become a negative zero.
    for (picture, value) in [("99.99", "12.345"), ("9.99-", "-0.001")] {
        assert_eq!(
            encode(picture, value, 2).unwrap_err().code,
            ErrorCode::CBKE505_SCALE_MISMATCH,
            "{picture} {value}"
        );
    }
    // A picture without a sign symbol cannot represent a negative value.
    assert_eq!(
        encode("ZZ9", "-5", 0).unwrap_err().code,
        ErrorCode::CBKE501_JSON_TYPE_MISMATCH
    );
    // Zero decimals and negative zero lose nothing.
    assert_eq!(encode("99.99", "12.3400", 2).unwrap(), "12.34");
    assert_eq!(encode("9.99-", "-0.000", 2).unwrap(), "0.00 ");
    assert_eq!(encode("ZZ9", "-0", 0).unwrap(), "  0");
}

#[test]
fn blank_when_zero_overrides_asterisk_fill() {
    let pattern = tokenize_edited_pic("***.**").unwrap();
    assert_eq!(
        encode_edited_numeric("0", &pattern, 2, true).unwrap(),
        "      "
    );
}

#[test]
fn ebcdic_records_round_trip_through_the_public_api() {
    let schema = parse_copybook(
        "01 REC.\n   05 AMT PIC $$,$$9.99.\n   05 QTY PIC ZZZ,ZZ9.\n   05 BAL PIC ---9.\n",
    )
    .unwrap();
    // "  $123.45" + "     45" + " -12" in CP037.
    let record = [
        0x40, 0x40, 0x5B, 0xF1, 0xF2, 0xF3, 0x4B, 0xF4, 0xF5, 0x40, 0x40, 0x40, 0x40, 0x40, 0xF4,
        0xF5, 0x40, 0x60, 0xF1, 0xF2,
    ];
    let json = decode_record(
        &schema,
        &record,
        &DecodeOptions::new()
            .with_format(RecordFormat::Fixed)
            .with_codepage(Codepage::CP037),
    )
    .unwrap();
    assert_eq!(json["fields"]["AMT"], "123.45");
    assert_eq!(json["fields"]["QTY"], "45");
    assert_eq!(json["fields"]["BAL"], "-12");
    let encoded = encode_record(
        &schema,
        &json,
        &EncodeOptions::new()
            .with_format(RecordFormat::Fixed)
            .with_codepage(Codepage::CP037),
    )
    .unwrap();
    assert_eq!(encoded, record);
}

#[test]
fn every_value_round_trips() {
    for picture in [
        "-Z,ZZZ", "+*,**9", "Z/ZZ9CR", "$Z,ZZZ-", "--,---", "++,++9", "$$,$$9DB", "+$$,$$$",
        "-$BZZZ9", "9999-", "-0Z,ZZ9", "-ZZ0ZZ", "-**0**9", "--,--09",
    ] {
        for value in -9999..=9999 {
            let value = value.to_string();
            let image = encode(picture, &value, 0).unwrap();
            assert_eq!(
                decode(picture, &image, 0).as_deref(),
                Ok(value.as_str()),
                "{picture} {image:?}"
            );
        }
    }
}
