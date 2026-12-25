// SPDX-License-Identifier: AGPL-3.0-or-later
//! Explicit coefficient bytes pin the decimal point independently of the codec.

use anyhow::{Result, ensure};
use copybook_codec::{
    DecodeOptions, EncodeOptions, decode_record, decode_record_with_scratch, encode_record,
    runtime::ScratchBuffers,
};
use copybook_core::{ErrorCode, parse_copybook};
use serde_json::json;

#[test]
fn scaled_binary_matches_big_endian_storage() -> Result<()> {
    for (picture, value, bytes) in [
        ("99V99 COMP", "12.34", vec![0x04, 0xd2]),
        ("S9(5)V99 BINARY", "-123.45", vec![0xff, 0xff, 0xcf, 0xc7]),
        ("S9(5)V99 COMP", "0.01", vec![0, 0, 0, 1]),
        (
            "9(16)V99 COMP",
            "90071992547409.93",
            vec![0, 0x20, 0, 0, 0, 0, 0, 1],
        ),
        ("S99V99 COMP", "0.00", vec![0, 0]),
        ("S9(4) COMP", "-1234", vec![0xfb, 0x2e]),
    ] {
        let schema = parse_copybook(&format!(
            "01 R.
 05 AMT PIC {picture}."
        ))?;
        let options = DecodeOptions::new();
        let expected = json!({"AMT":value});
        let standard = decode_record(&schema, &bytes, &options)?;
        let scratch =
            decode_record_with_scratch(&schema, &bytes, &options, &mut ScratchBuffers::new())?;
        for result in [standard, scratch] {
            ensure!(
                result.get("fields") == Some(&expected),
                "{picture} produced {result}"
            );
        }
        let binary = encode_record(&schema, &json!({"fields": expected}), &EncodeOptions::new())?;
        ensure!(binary == bytes, "incorrect bytes for {picture}");
    }
    Ok(())
}

#[test]
fn scaled_binary_rejects_inexact_values() -> Result<()> {
    let schema = parse_copybook(
        "01 R.
 05 AMT PIC 99V99 BINARY.",
    )?;
    for (input, code) in [
        ("1.234", ErrorCode::CBKE505_SCALE_MISMATCH),
        ("100.00", ErrorCode::CBKE510_NUMERIC_OVERFLOW),
        ("-0.01", ErrorCode::CBKE501_JSON_TYPE_MISMATCH),
        ("", ErrorCode::CBKE501_JSON_TYPE_MISMATCH),
    ] {
        let result = encode_record(&schema, &json!({"AMT":input}), &EncodeOptions::new());
        ensure!(
            result.is_err_and(|e| e.code == code),
            "expected {code:?} for {input}"
        );
    }
    ensure!(decode_record(&schema, &[0x27, 0x10], &DecodeOptions::new()).is_err());
    let signed = parse_copybook(
        "01 R.
 05 AMT PIC S9(16)V99 COMP.",
    )?;
    ensure!(decode_record(&signed, &i64::MIN.to_be_bytes(), &DecodeOptions::new()).is_err());
    Ok(())
}
