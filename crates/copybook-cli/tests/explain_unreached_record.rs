// SPDX-License-Identifier: AGPL-3.0-or-later
//! `explain --record N` must not call a record clean when framing broke
//! before the scan reached it.

#![allow(clippy::expect_used)]

use std::process::Command;

#[test]
fn unreached_target_is_inconclusive_and_exits_3() {
    let dir = tempfile::TempDir::new().expect("temp dir");
    let copybook = dir.path().join("a.cpy");
    let input = dir.path().join("a.bin");
    std::fs::write(&copybook, "       01  REC.\n           05  FLD PIC X(6).\n")
        .expect("write copybook");
    // LRECL 6: two whole records, then a 3-byte fragment.
    std::fs::write(&input, b"AAAAAABBBBBBCCC").expect("write input");

    let output = Command::new(env!("CARGO_BIN_EXE_copybook"))
        .arg("explain")
        .arg("--copybook")
        .arg(&copybook)
        .arg("--input")
        .arg(&input)
        .args([
            "--record-format",
            "fixed",
            "--codepage",
            "ascii",
            "--record",
            "5",
            "--format",
            "json",
        ])
        .output()
        .expect("run explain");

    assert_eq!(output.status.code(), Some(3));
    let value: serde_json::Value = serde_json::from_slice(&output.stdout).expect("valid JSON");
    assert_eq!(value["verdict"], "inconclusive");
    let message = value["message"].as_str().expect("message");
    assert!(message.contains("record 3"), "{message}");
    assert!(message.contains("CBKR101_FIXED_RECORD_ERROR"), "{message}");
}
