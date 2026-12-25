// SPDX-License-Identifier: AGPL-3.0-or-later
//! Early termination must not publish a truncated output file.

use anyhow::{Result, ensure};
use std::{fs, process::Command};

#[test]
fn error_limit_preserves_existing_output_for_decode_and_encode() -> Result<()> {
    let dir = tempfile::TempDir::new()?;
    let schema = dir.path().join("schema.cpy");
    let input = dir.path().join("input");
    let output = dir.path().join("output");
    fs::write(&schema, "       01 N PIC 99.\n")?;
    fs::write(&output, b"prior output")?;
    let jsonl = br#"{"N":"12"}
{"N":"XX"}
{"N":"34"}
{"N":"XX"}
{"N":"56"}
"#;
    for (command, bytes) in [
        ("decode", b"12XX34XX56".as_slice()),
        ("encode", jsonl.as_slice()),
    ] {
        fs::write(&input, bytes)?;
        let mut run = Command::new(env!("CARGO_BIN_EXE_copybook"));
        run.arg(command)
            .arg(&schema)
            .arg(&input)
            .arg("--output")
            .arg(&output)
            .args([
                "--codepage",
                "ascii",
                "--format",
                "fixed",
                "--threads",
                "4",
                "--max-errors",
                "2",
            ]);
        if command == "encode" {
            run.arg("--no-fail-fast");
        }
        let result = run.output()?;
        let message = String::from_utf8_lossy(&result.stderr);
        ensure!(!result.status.success(), "{command} ignored --max-errors");
        ensure!(message.contains("record 4"), "{command}: {message}");
        ensure!(
            fs::read(&output)? == b"prior output",
            "{command} replaced prior output"
        );
    }
    Ok(())
}
