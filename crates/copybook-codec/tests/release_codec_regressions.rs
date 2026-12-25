// SPDX-License-Identifier: AGPL-3.0-or-later
#![allow(clippy::expect_used, clippy::unwrap_used)]

use copybook_codec::edited_pic::{encode_edited_numeric, tokenize_edited_pic};
use copybook_codec::memory::ScratchBuffers;
use copybook_codec::numeric::{
    SmallDecimal, decode_packed_decimal, decode_packed_decimal_with_scratch, encode_packed_decimal,
    encode_zoned_decimal,
};
use copybook_codec::options::Codepage;
use copybook_codec::{EncodeOptions, encode_record};
use copybook_core::parse_copybook;
use serde_json::json;

#[test]
fn encoding_comp3_pad_nibble_nonzero_is_rejected_len3() {
    // PIC 9(4) COMP-3: 3 bytes, first nibble is zero padding.
    // Bytes 0x12 0x34 0x5C would silently decode as 12345 without the check.
    let err = decode_packed_decimal(&[0x12, 0x34, 0x5C], 4, 0, true)
        .expect_err("non-zero pad nibble must be rejected");
    assert_eq!(err.code().to_string(), "CBKD401_COMP3_INVALID_NIBBLE");
}

#[test]
fn encoding_comp3_pad_nibble_zero_still_decodes() {
    let value =
        decode_packed_decimal(&[0x01, 0x23, 0x4C], 4, 0, true).expect("zero pad nibble decodes");
    assert_eq!(value.to_string(), "1234");
}

#[test]
fn encoding_comp3_encode_rejects_over_18_digits() {
    let err = encode_packed_decimal("1", 19, 0, true)
        .expect_err("encode must reject digits > 18 like decode does");
    assert_eq!(err.code().to_string(), "CBKE510_NUMERIC_OVERFLOW");
}

#[test]
fn encoding_scaled_integer_is_rejected_without_matching_fraction() {
    // Strict scale contract: "123" for a V99 field is CBKE505, not 123.00.
    // A producer emitting mantissa-intended integers must never be silently
    // multiplied by 10^scale.
    let err = encode_packed_decimal("123", 5, 2, true)
        .expect_err("bare integer at scale 2 must stay CBKE505");
    assert_eq!(err.code().to_string(), "CBKE505_SCALE_MISMATCH");
    let err = encode_zoned_decimal("123", 5, 2, true, Codepage::ASCII)
        .expect_err("zoned agrees with packed on strict scales");
    assert_eq!(err.code().to_string(), "CBKE505_SCALE_MISMATCH");
}

#[test]
fn encoding_edited_pic_blank_when_zero_blanks_output() {
    let pattern = tokenize_edited_pic("ZZZ9").expect("tokenize");
    let out = encode_edited_numeric("0", &pattern, 0, true).expect("encode zero");
    assert_eq!(out, "    ");
    let out = encode_edited_numeric("5", &pattern, 0, true).expect("encode five");
    assert_eq!(out.trim(), "5");
}

#[test]
fn encoding_short_fraction_is_rejected() {
    // Strict scale contract: "123.4" at scale 2 is CBKE505, not 123.40.
    let err = encode_packed_decimal("123.4", 5, 2, true)
        .expect_err("short fraction at scale 2 must stay CBKE505");
    assert_eq!(err.code().to_string(), "CBKE505_SCALE_MISMATCH");
}

#[test]
fn encoding_extra_fraction_digits_still_rejected() {
    let err = encode_packed_decimal("123.456", 6, 2, true)
        .expect_err("extra fraction digits must stay CBKE505");
    assert_eq!(err.code().to_string(), "CBKE505_SCALE_MISMATCH");
}

#[test]
fn encoding_bare_zero_accepted_at_positive_scale() {
    let value = SmallDecimal::from_str("0", 2).expect("bare zero at scale 2");
    assert_eq!(value.to_string(), "0.00");
}

#[test]
fn encoding_bare_zero_accepted_at_negative_scale() {
    // Defense-in-depth zero: "0" (and "-0") stay zero at negative scales.
    let value = SmallDecimal::from_str("0", -2).expect("bare zero at scale -2");
    assert_eq!(value.value, 0);
    assert_eq!(value.scale, -2);
    let neg_zero = SmallDecimal::from_str("-0", -2).expect("bare -0 at scale -2");
    assert_eq!(neg_zero.value, 0);
    assert!(!neg_zero.negative, "-0 normalizes away the sign");
}

#[test]
fn encoding_bare_nonzero_rejected_at_negative_scale() {
    let err = SmallDecimal::from_str("123", -2).expect_err("non-zero bare integer at scale -2");
    assert_eq!(err.code().to_string(), "CBKE505_SCALE_MISMATCH");
}

#[test]
fn encoding_dotted_zero_rejected_at_negative_scale() {
    // Only the bare shape "0" is accepted at negative scales; a dotted
    // "0.0" has no defined mapping there and stays a mismatch.
    let err = SmallDecimal::from_str("0.0", -2).expect_err("dotted zero at scale -2");
    assert_eq!(err.code().to_string(), "CBKE505_SCALE_MISMATCH");
}

#[test]
fn encoding_scale_beyond_supported_precision_is_rejected_without_panic() {
    // |scale| > 18 cannot fit 10^scale in an i64 mantissa.
    for scale in [19_i16, -19_i16, 100_i16] {
        let err = SmallDecimal::from_str("1", scale).expect_err("out-of-range scale must fail");
        assert_eq!(err.code().to_string(), "CBKE510_NUMERIC_OVERFLOW");
        let err =
            SmallDecimal::from_str("0", scale).expect_err("zero with out-of-range scale must fail");
        assert_eq!(err.code().to_string(), "CBKE510_NUMERIC_OVERFLOW");
    }
    // Boundary |scale| == 18 stays reachable with exact-scale input.
    let boundary = SmallDecimal::from_str("1.000000000000000000", 18).expect("scale 18 parses");
    assert_eq!(boundary.scale, 18);
    let neg_zero = SmallDecimal::from_str("0", -18).expect("zero at scale -18 parses");
    assert_eq!(neg_zero.scale, -18);
}

#[test]
fn encoding_exact_scale_combination_overflow_is_checked() {
    // Exact-scale input whose combination overflows i64 must be CBKE510,
    // not a panic/wrap: (10^18 - 1) * 100 overflows.
    let err = SmallDecimal::from_str("999999999999999999.00", 2)
        .expect_err("combination overflow must fail closed");
    assert_eq!(err.code().to_string(), "CBKE510_NUMERIC_OVERFLOW");
}

#[test]
fn encoding_zoned_and_packed_agree_on_strict_scales() {
    // Both encode families route through SmallDecimal::from_str, so both
    // reject short fractions and bare integers at scale 2 identically.
    for value in ["123", "123.4"] {
        let packed_err =
            encode_packed_decimal(value, 5, 2, true).expect_err("packed rejects inexact scale");
        assert_eq!(packed_err.code().to_string(), "CBKE505_SCALE_MISMATCH");
        let zoned_err = encode_zoned_decimal(value, 5, 2, true, Codepage::ASCII)
            .expect_err("zoned agrees with packed on strict scales");
        assert_eq!(zoned_err.code().to_string(), "CBKE505_SCALE_MISMATCH");
    }
    // Exact-scale input encodes in both families.
    let packed = encode_packed_decimal("123.45", 5, 2, true).expect("packed exact encodes");
    let packed_back = decode_packed_decimal(&packed, 5, 2, true).expect("packed decodes");
    assert_eq!(packed_back.to_string(), "123.45");
    let zoned =
        encode_zoned_decimal("123.45", 5, 2, true, Codepage::ASCII).expect("zoned exact encodes");
    assert_eq!(zoned.len(), 5, "zoned output keeps field width");
}

#[test]
fn formatting_scale_beyond_i64_power_does_not_panic() {
    // Direct-API construction is allowed to exceed the parse bound. Formatting
    // must use digit manipulation, not `10_i64.pow(scale)`.
    let wide_fraction = SmallDecimal::new(123, 19, false);
    let expected_fraction = "0.0000000000000000123";
    assert_eq!(wide_fraction.to_string(), expected_fraction);
    assert_eq!(wide_fraction.to_fixed_scale_string(19), expected_fraction);
    let mut scratch = String::new();
    wide_fraction.format_to_scratch_buffer(19, &mut scratch);
    assert_eq!(scratch, expected_fraction);

    // Negative scales multiply by 10^|scale|; append zeros instead of overflowing.
    let wide_integer = SmallDecimal::new(123, -19, false);
    assert_eq!(wide_integer.to_string(), "1230000000000000000000");
    assert_eq!(
        SmallDecimal::new(1, 0, false).to_fixed_scale_string(-19),
        "10000000000000000000"
    );
}

#[test]
fn edited_bwz_blanks_zero_but_never_a_truncated_value() {
    let pattern = tokenize_edited_pic("ZZZ9.99").expect("tokenize");
    let out = encode_edited_numeric("0.000", &pattern, 2, true).expect("zero encodes");
    assert_eq!(out, " ".repeat(7), "stored zero must blank whole field");
    // Blanking 0.001 or writing 0.019 as 0.01 would change the value.
    for value in ["0.001", "0.019"] {
        let error = encode_edited_numeric(value, &pattern, 2, true).expect_err(value);
        assert_eq!(error.code().to_string(), "CBKE505_SCALE_MISMATCH");
    }
}

#[test]
fn edited_bwz_respects_the_encode_option() {
    let copybook = "01 REC.\n   05 AMT PIC ZZZ9 BLANK WHEN ZERO.";
    let schema = parse_copybook(copybook).expect("edited BWZ copybook");
    let record = json!({"fields": {"AMT": "0"}});

    let mut options = EncodeOptions::new();
    options.codepage = Codepage::ASCII;
    options.bwz_encode = false;
    let numeric = encode_record(&schema, &record, &options).expect("numeric zero encodes");
    assert_ne!(
        numeric,
        vec![b' '; 4],
        "without --bwz-encode the edited field must not blank"
    );

    options.bwz_encode = true;
    let blanked = encode_record(&schema, &record, &options).expect("blanked zero encodes");
    assert_eq!(blanked, vec![b' '; 4]);
}

#[test]
fn scratch_packed_decode_rejects_over_18_digits() {
    let mut scratch = ScratchBuffers::new();
    let data = [0u8; 10];
    let err = decode_packed_decimal_with_scratch(&data, 19, 0, true, &mut scratch)
        .expect_err("scratch decode must reject >18 digits like the direct path");
    assert_eq!(err.code().to_string(), "CBKD401_COMP3_INVALID_NIBBLE");
    assert!(
        err.to_string()
            .contains("exceeds maximum supported precision"),
        "guard (not the length check) must reject 19 digits: {err}"
    );
}
