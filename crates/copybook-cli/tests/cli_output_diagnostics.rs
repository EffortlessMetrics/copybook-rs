// SPDX-License-Identifier: AGPL-3.0-or-later
//! Exit codes and stderr: the documented family mapping holds for every path,
//! refusals are always visible, and printed `explain` commands work.
#![allow(clippy::expect_used)]

mod cli_output;

use cli_output::{Run, Workdir};
use std::io::{BufRead as _, BufReader, Read as _};
use std::process::Stdio;

const TWO_FIELDS: &str =
    "       01  REC.\n           05  ID-N  PIC 9(3).\n           05  NM  PIC X(3).\n";
/// CNT is below the declared minimum of 5 in the fixtures that use this.
const MINIMUM_FIVE: &str = "       01  REC.\n           05  CNT  PIC 9(2).\n           05  T  PIC X OCCURS 5 TO 9 DEPENDING ON CNT.\n";

const FIXED_ASCII: [&str; 4] = ["--format", "fixed", "--codepage", "ascii"];

// Each header correctly describes its payload. Only the schema reveals
// that the four-byte middle record ends inside the final three-byte name.
const VARIABLE_FRAMES: [(&str, &[u8], &[u8]); 2] = [
    ("rdw", b"\x00\x04\x00\x00001A", b"\x00\x06\x00\x00002ABC"),
    (
        "vb",
        b"\x00\x0c\x00\x00\x00\x08\x00\x00001A",
        b"\x00\x0e\x00\x00\x00\x0a\x00\x00002ABC",
    ),
];

#[test]
fn verify_and_inspect_report_short_payloads_without_losing_record_boundaries() -> anyhow::Result<()>
{
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    for (format, short, full) in VARIABLE_FRAMES {
        dir.write("data", [full, short, full].concat());
        let options = ["--format", format, "--codepage", "ascii"];
        let verify = dir.run(
            &[
                &["verify", "c.cpy", "data", "--report", "report.json"][..],
                &options,
            ]
            .concat(),
        );
        anyhow::ensure!(
            verify.code == 3 && verify.stdout.contains("Record 2: CBKF221"),
            "{format}: {} {}",
            verify.stdout,
            verify.stderr
        );
        let report: serde_json::Value = serde_json::from_slice(&dir.read("report.json"))?;
        anyhow::ensure!(
            report.get("records_total").is_some_and(|v| v == 3)
                && report.get("errors_total").is_some_and(|v| v == 1)
                && report.pointer("/errors/0/index").is_some_and(|v| v == 1)
                && report
                    .pointer("/errors/0/hex")
                    .is_some_and(|v| v == "30303141"),
            "{format}: {report}"
        );
        let inspect = dir.run(
            &[
                &[
                    "inspect",
                    "c.cpy",
                    "--input",
                    "data",
                    "--record",
                    "2",
                    "--payload-byte",
                    "5",
                    "--output",
                    "json",
                ][..],
                &options,
            ]
            .concat(),
        );
        anyhow::ensure!(inspect.code == 0, "{format}: {}", inspect.stderr);
        let answer: serde_json::Value = serde_json::from_str(&inspect.stdout)?;
        anyhow::ensure!(
            answer.get("state").is_some_and(|v| v == "out_of_range")
                && answer
                    .pointer("/decode_note/code")
                    .is_some_and(|v| v == "CBKF221_RDW_UNDERFLOW"),
            "{format}: {answer}"
        );
    }
    Ok(())
}

#[test]
fn determinism_rejects_short_payloads_before_issuing_a_verdict() -> anyhow::Result<()> {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    for (format, short, full) in VARIABLE_FRAMES {
        for mode in ["decode", "round-trip"] {
            let args = [
                "determinism",
                mode,
                "c.cpy",
                "data",
                "--format",
                format,
                "--codepage",
                "ascii",
            ];
            dir.write("data", short);
            let run = dir.run(&args);
            anyhow::ensure!(
                run.code == 4
                    && run.stdout.is_empty()
                    && run.stderr.contains("CBKF221_RDW_UNDERFLOW"),
                "{format} {mode}: {} {}",
                run.stdout,
                run.stderr
            );
            dir.write("data", full);
            let valid = dir.run(&args);
            anyhow::ensure!(
                valid.code == 0,
                "{format} {mode}: {} {}",
                valid.stdout,
                valid.stderr
            );
        }
    }
    Ok(())
}

#[test]
fn short_payload_is_valid_when_the_trailing_odo_count_allows_it() -> anyhow::Result<()> {
    let dir = Workdir::new();
    // The short payload is "001A", one cell out of a possible three.
    dir.write("c.cpy", "       01 REC.\n           05 CNT PIC 9(3).\n           05 NM PIC X OCCURS 1 TO 3 DEPENDING ON CNT.\n");
    for (format, short, _) in VARIABLE_FRAMES {
        dir.write("data", short);
        let options = ["--format", format, "--codepage", "ascii"];
        for cmd in [
            &["verify", "c.cpy", "data"][..],
            &["determinism", "decode", "c.cpy", "data"],
        ] {
            let run = dir.run(&[cmd, &options].concat());
            anyhow::ensure!(
                run.code == 0,
                "{format} {cmd:?}: {} {}",
                run.stdout,
                run.stderr
            );
        }
    }
    Ok(())
}

#[test]
fn text_determinism_validates_one_line_and_preserves_a_lone_cr() -> anyhow::Result<()> {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    let args = [
        "determinism",
        "decode",
        "c.cpy",
        "data",
        "--format",
        "text",
        "--codepage",
        "ascii",
    ];
    for data in ["001A\n", "001ABCD\n", "001ABC\n002DEF\n", "001ABC\r"] {
        dir.write("data", data);
        let run = dir.run(&args);
        anyhow::ensure!(
            run.code == 4
                && run.stdout.is_empty()
                && run.stderr.contains("CBKR101_FIXED_RECORD_ERROR"),
            "{data:?}: {} {}",
            run.stdout,
            run.stderr
        );
    }
    for data in ["001ABC", "001ABC\n", "001ABC\r\n", "001AB\r"] {
        dir.write("data", data);
        let run = dir.run(&args);
        anyhow::ensure!(run.code == 0, "{data:?}: {} {}", run.stdout, run.stderr);
    }
    Ok(())
}

/// Run the `explain` command a failing run printed, as a user would paste it.
fn paste_hint(dir: &Workdir, text: &str) -> (String, Run) {
    let hint = text
        .lines()
        .find_map(|line| line.trim().strip_prefix("Explain a failure: copybook "))
        .expect("explain hint");
    let args: Vec<&str> = hint.split_whitespace().collect();
    (hint.to_string(), dir.run(&args))
}

#[test]
fn unknown_select_field_is_a_validation_failure() {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", "001ABC");
    dir.write("in.jsonl", "{\"ID-N\":\"001\",\"NM\":\"ABC\"}\n");

    for command in [
        &["decode", "c.cpy", "data.bin", "-o", "out"][..],
        &["encode", "c.cpy", "in.jsonl", "-o", "out"],
        &["verify", "c.cpy", "data.bin"],
    ] {
        let run = dir.run(&[command, &FIXED_ASCII, &["--select", "NOPE"]].concat());
        assert_eq!(run.code, 3, "{command:?}: {}", run.stderr);
        assert!(
            run.stderr.contains("CBKS703_PROJECTION_FIELD_NOT_FOUND"),
            "{command:?}: {}",
            run.stderr
        );
    }
}

/// CBKC301 has no exit code of its own: it is a data failure on decode and an
/// input failure on encode, whether or not the run stops there.
#[test]
fn unmappable_characters_exit_like_other_bad_records() {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("in.jsonl", "{\"ID-N\":\"001\",\"NM\":\"\\u4e00\"}\n");
    // F0F0F1 is "001" in CP037; 00 is a control byte with no text mapping.
    dir.write("data.bin", [0xF0, 0xF0, 0xF1, 0xC1, 0x00, 0xC2]);
    let encode = ["encode", "c.cpy", "in.jsonl", "-o", "out"];
    let decode = ["decode", "c.cpy", "data.bin", "-o", "out"];
    let cp037 = ["--format", "fixed", "--codepage", "cp037"];

    for (command, option, code) in [
        (encode, None, 3),
        (encode, Some("--no-fail-fast"), 3),
        (decode, None, 2),
        (decode, Some("--strict"), 2),
    ] {
        let args = [&command[..], &cp037, option.as_slice()].concat();
        let run = dir.run(&args);
        assert!(
            run.stderr.contains("CBKC301_INVALID_EBCDIC_BYTE"),
            "{args:?}: {}",
            run.stderr
        );
        assert_eq!(run.code, code, "{args:?}: {}", run.stderr);
    }
}

/// The most severe failed record decides the exit code of a lenient run.
#[test]
fn lenient_decode_exits_with_the_family_of_its_failures() {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    // One bad number (CBKD), then a payload two bytes short (CBKF221).
    let bad_number = b"\x00\x06\x00\x00X01ABC";
    let short = b"\x00\x04\x00\x00001A";
    dir.write("data.rdw", bad_number);
    dir.write("both.rdw", [&bad_number[..], short].concat());
    // Retained diagnostics stop after ten failures, the exit policy does not.
    dir.write("late.rdw", [bad_number.repeat(10), short.to_vec()].concat());

    let options = ["-o", "out", "--format", "rdw", "--codepage", "ascii"];
    for (input, code) in [("data.rdw", 2), ("both.rdw", 4), ("late.rdw", 4)] {
        let run = dir.run(&[&["decode", "c.cpy", input][..], &options].concat());
        assert_eq!(run.code, code, "{input}: {}", run.stderr);
    }
}

#[test]
fn ascii_invalid_utf8_fails_by_default_and_only_explicit_recovery_changes_text()
-> anyhow::Result<()> {
    let dir = Workdir::new();
    dir.write("c.cpy", "       01 R.\n           05 NAME PIC X(4).\n");
    dir.write("data.bin", b"caf\xe9");
    let options = [&FIXED_ASCII[..], &["--strict"]].concat();
    let args = [
        &["decode", "c.cpy", "data.bin", "-o", "out.jsonl"][..],
        &options,
    ]
    .concat();
    let failure = dir.run(&args);
    anyhow::ensure!(
        failure.code == 2 && failure.stderr.contains("CBKC301"),
        "{}",
        failure.stderr
    );
    anyhow::ensure!(!dir.path("out.jsonl").exists());
    let verify = dir.run(&[&["verify", "c.cpy", "data.bin"][..], &options].concat());
    anyhow::ensure!(
        verify.code != 0 && verify.stdout.contains("CBKC301"),
        "{}",
        verify.stdout
    );
    for (policy, expected) in [("replace", "caf\u{fffd}"), ("skip", "caf")] {
        let run = dir.run(&[&args[..], &["--on-decode-unmappable", policy]].concat());
        anyhow::ensure!(run.code == 0, "{}", run.stderr);
        let output: serde_json::Value = serde_json::from_slice(&dir.read("out.jsonl"))?;
        anyhow::ensure!(
            output
                .pointer("/fields/NAME")
                .is_some_and(|v| v == expected),
            "{output}"
        );
    }
    Ok(())
}

#[cfg(target_os = "linux")]
#[test]
fn stdout_write_failures_are_fatal_even_on_final_flush() -> anyhow::Result<()> {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    for records in [1, 4096] {
        dir.write(
            "in.jsonl",
            "{\"ID-N\":\"001\",\"NM\":\"ABC\"}\n".repeat(records),
        );
        dir.write("data.bin", "001ABC".repeat(records));
        for (command, input) in [("decode", "data.bin"), ("encode", "in.jsonl")] {
            let output = dir
                .command(&[&[command, "c.cpy", input, "-o", "-"][..], &FIXED_ASCII].concat())
                .stdout(std::fs::OpenOptions::new().write(true).open("/dev/full")?)
                .output()?;
            anyhow::ensure!(
                output.status.code() == Some(5),
                "{command} with {records} records: {output:?}"
            );
        }
    }
    Ok(())
}

/// `copybook decode ... -o - | head -1` is a normal way to look at a file.
#[test]
fn a_consumer_that_stops_reading_ends_the_run_cleanly() {
    const RECORDS: usize = 50_000;
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", "001ABC".repeat(RECORDS));
    dir.write(
        "in.jsonl",
        "{\"ID-N\":\"001\",\"NM\":\"AB\\u000a\"}\n".repeat(RECORDS),
    );

    for (command, input) in [("decode", "data.bin"), ("encode", "in.jsonl")] {
        for threads in ["1", "4"] {
            let args = [
                &[command, "c.cpy", input, "-o", "-", "--threads", threads][..],
                &FIXED_ASCII,
            ]
            .concat();
            let mut child = dir
                .command(&args)
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .expect("start copybook");
            let mut first = Vec::new();
            BufReader::with_capacity(64, child.stdout.take().expect("stdout"))
                .read_until(b'\n', &mut first)
                .expect("first line");
            assert!(first.ends_with(b"\n"));

            let mut stderr = String::new();
            child
                .stderr
                .take()
                .expect("stderr")
                .read_to_string(&mut stderr)
                .expect("read stderr");
            let status = child.wait().expect("wait");
            assert_eq!(status.code(), Some(0), "{args:?}: {stderr}");
            // Not empty: a loaded machine can log worker reordering warnings.
            assert!(
                !stderr.contains("CBK") && !stderr.contains("Explain a failure"),
                "{args:?}: {stderr}"
            );
        }
    }
}

#[test]
fn refusals_reach_stderr_when_logging_is_off() {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", "001ABC");
    dir.write("m.json", "{}");

    type Case<'a> = (&'a [&'a str], &'a [(&'a str, &'a str)], &'a str);
    let cases: &[Case<'_>] = &[
        (
            &["inspect", "c.cpy", "--field", "NOPE", "--format", "fixed"],
            &[],
            "unknown field path 'NOPE'",
        ),
        (
            &[
                "decode",
                "c.cpy",
                "data.bin",
                "-o",
                "out",
                "--profile",
                "missing.toml",
            ],
            &[],
            "missing.toml",
        ),
        (
            &["parse", "c.cpy"],
            &[("COPYBOOK_DIALECT", "normal")],
            "invalid COPYBOOK_DIALECT",
        ),
        (
            &[
                "inspect",
                "c.cpy",
                "--profile",
                "p",
                "--emit-manifest",
                "m.json",
            ],
            &[],
            "refusing to overwrite existing manifest",
        ),
        (
            &[
                "--strict-policy",
                "decode",
                "c.cpy",
                "data.bin",
                "-o",
                "out",
                "--format",
                "fixed",
                "--preferred-zoned-encoding",
                "ascii",
            ],
            &[],
            "--preferred-zoned-encoding requires --preserve-zoned-encoding",
        ),
    ];

    for (args, env, message) in cases {
        let run = dir.run_with_env(args, &[*env, &[("RUST_LOG", "off")]].concat());
        assert_eq!(run.code, 3, "{args:?}: {}", run.stderr);
        assert!(run.stderr.contains(message), "{args:?}: {:?}", run.stderr);
    }
}

/// Without `--strict` the same record decodes, so a hint that drops the flag
/// would report the file clean.
#[test]
fn decode_hint_replays_a_strict_failure() {
    let dir = Workdir::new();
    dir.write("c.cpy", MINIMUM_FIVE);
    dir.write("data.bin", "01ABCDEFGHI");

    let args = [
        &["decode", "c.cpy", "data.bin", "-o", "out", "--strict"][..],
        &FIXED_ASCII,
    ];
    let run = dir.run(&args.concat());
    assert_ne!(run.code, 0);

    let (hint, explained) = paste_hint(&dir, &run.stderr);
    assert!(hint.contains("--strict"), "{hint}");
    assert_eq!(explained.code, 0, "{hint}: {}", explained.stdout);
    assert!(
        explained.stdout.contains("Failure:"),
        "{hint}: {}",
        explained.stdout
    );
}

/// `explain` scans 1000 records by default, so a later failure needs its
/// number, and `verify` must name the same record as `decode` does.
#[test]
fn hints_name_the_failing_record() {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", format!("{}X01ABC", "001ABC".repeat(1500)));

    let decode = dir.run(
        &[
            &["decode", "c.cpy", "data.bin", "-o", "out"][..],
            &FIXED_ASCII,
        ]
        .concat(),
    );
    let verify = dir.run(&[&["verify", "c.cpy", "data.bin"][..], &FIXED_ASCII].concat());
    assert!(verify.stdout.contains("Record 1501:"), "{}", verify.stdout);

    let strict = |threads| {
        dir.run(
            &[
                &[
                    "decode",
                    "c.cpy",
                    "data.bin",
                    "-o",
                    "out",
                    "--strict",
                    "--threads",
                    threads,
                ][..],
                &FIXED_ASCII,
            ]
            .concat(),
        )
    };
    for text in [
        decode.stderr,
        strict("1").stderr,
        strict("4").stderr,
        verify.stdout,
    ] {
        let (hint, explained) = paste_hint(&dir, &text);
        assert!(hint.contains("--record 1501"), "{hint}");
        assert_eq!(explained.code, 0, "{hint}: {}", explained.stdout);
        assert!(
            explained.stdout.contains("Record 1501 "),
            "{hint}: {}",
            explained.stdout
        );
    }
}

#[test]
fn hints_carry_the_dialect_and_comment_mode() {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", "X01ABC");
    let options = [&FIXED_ASCII[..], &["--strict-comments"]].concat();

    let decode = dir.run_with_env(
        &[&["decode", "c.cpy", "data.bin", "-o", "out"][..], &options].concat(),
        &[("COPYBOOK_DIALECT", "1")],
    );
    let verify = dir.run(
        &[
            &["verify", "c.cpy", "data.bin", "--dialect", "1"][..],
            &options,
        ]
        .concat(),
    );

    for text in [decode.stderr, verify.stdout] {
        let (hint, _) = paste_hint(&dir, &text);
        assert!(
            hint.contains("--dialect 1") && hint.contains("--strict-comments"),
            "{hint}"
        );
    }
}
