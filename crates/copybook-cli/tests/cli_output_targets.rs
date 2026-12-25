// SPDX-License-Identifier: AGPL-3.0-or-later
//! Output files: a failed or mistaken run never destroys input or good output.
#![allow(clippy::expect_used)]

mod cli_output;

use cli_output::Workdir;

const TWO_FIELDS: &str =
    "       01  REC.\n           05  ID-N  PIC 9(3).\n           05  NM  PIC X(3).\n";

/// Record 2 holds letters in a numeric field, so encoding it fails.
const SECOND_RECORD_BAD: &str =
    "{\"ID-N\":\"001\",\"NM\":\"ABC\"}\n{\"ID-N\":\"XYZ\",\"NM\":\"DEF\"}\n";

fn encode_workdir() -> Workdir {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("in.jsonl", SECOND_RECORD_BAD);
    dir
}

#[test]
fn failed_encode_keeps_the_previous_output() {
    let dir = encode_workdir();
    dir.write("out.bin", "good earlier run");

    let run = dir.run(&[
        "encode",
        "c.cpy",
        "in.jsonl",
        "-o",
        "out.bin",
        "--format",
        "fixed",
        "--codepage",
        "ascii",
    ]);

    assert_eq!(run.code, 3, "{}", run.stderr);
    assert_eq!(dir.read("out.bin"), b"good earlier run");
    assert!(run.stderr.contains("record 2"), "{}", run.stderr);
    assert!(
        run.stderr.contains("No output file was written."),
        "{}",
        run.stderr
    );
}

#[test]
fn strict_encode_never_replaces_output_even_if_fail_fast_is_disabled() -> anyhow::Result<()> {
    let dir = encode_workdir();
    dir.write("out.bin", "previous output");
    for threads in ["1", "4"] {
        let run = dir.run(&[
            "encode",
            "c.cpy",
            "in.jsonl",
            "-o",
            "out.bin",
            "--format",
            "fixed",
            "--codepage",
            "ascii",
            "--threads",
            threads,
            "--strict",
            "--no-fail-fast",
        ]);
        anyhow::ensure!(run.code == 3, "{}", run.stderr);
        anyhow::ensure!(dir.read("out.bin") == b"previous output");
        anyhow::ensure!(
            run.stderr.contains("No output file was written."),
            "{}",
            run.stderr
        );
        anyhow::ensure!(!run.stderr.contains("skipped in lenient mode"));
    }
    Ok(())
}

#[test]
fn failed_encode_creates_no_output() {
    let dir = encode_workdir();

    let run = dir.run(&[
        "encode",
        "c.cpy",
        "in.jsonl",
        "-o",
        "out.bin",
        "--format",
        "fixed",
        "--codepage",
        "ascii",
    ]);

    assert_eq!(run.code, 3, "{}", run.stderr);
    assert_eq!(dir.names(), ["c.cpy", "in.jsonl"]);
}

#[test]
fn lenient_encode_still_publishes_the_good_records() {
    let dir = encode_workdir();
    dir.write("out.bin", "good earlier run");

    let run = dir.run(&[
        "encode",
        "c.cpy",
        "in.jsonl",
        "-o",
        "out.bin",
        "--format",
        "fixed",
        "--codepage",
        "ascii",
        "--no-fail-fast",
    ]);

    assert_eq!(run.code, 3, "{}", run.stderr);
    assert_eq!(dir.read("out.bin"), b"001ABC");
}

/// Every command that writes a file refuses to write it over one of its own
/// inputs, however the path is spelled.
#[test]
fn output_naming_an_input_is_refused() {
    let dir = Workdir::new();
    let files = [
        ("c.cpy", TWO_FIELDS),
        ("data.bin", "001ABC"),
        ("in.jsonl", "{\"ID-N\":\"001\",\"NM\":\"ABC\"}\n"),
        ("p.toml", cli_output::FIXED_ASCII_PROFILE),
    ];
    for (name, contents) in files {
        dir.write(name, contents);
    }
    std::fs::create_dir(dir.path("sub")).expect("subdirectory");

    let direct = ["--format", "fixed", "--codepage", "ascii"];
    let cases: &[(&[&str], &[&str])] = &[
        (&["decode", "c.cpy", "data.bin", "-o", "data.bin"], &direct),
        (
            &["decode", "c.cpy", "data.bin", "-o", "./sub/../data.bin"],
            &direct,
        ),
        (&["decode", "c.cpy", "data.bin", "-o", "c.cpy"], &direct),
        (
            &["decode", "c.cpy", "data.bin", "-o", "p.toml"],
            &["--profile", "p.toml"],
        ),
        (&["encode", "c.cpy", "in.jsonl", "-o", "in.jsonl"], &direct),
        (&["encode", "c.cpy", "in.jsonl", "-o", "c.cpy"], &direct),
        (
            &["encode", "c.cpy", "in.jsonl", "-o", "p.toml"],
            &["--profile", "p.toml"],
        ),
        (&["parse", "c.cpy", "-o", "c.cpy"], &[]),
        (
            &["verify", "c.cpy", "data.bin", "--report", "data.bin"],
            &direct,
        ),
        (
            &["verify", "c.cpy", "data.bin", "--report", "c.cpy"],
            &direct,
        ),
        (
            &[
                "inspect",
                "c.cpy",
                "--emit-manifest",
                "c.cpy",
                "--overwrite-manifest",
            ],
            &["--profile", "p.toml"],
        ),
        (
            &[
                "inspect",
                "c.cpy",
                "--emit-manifest",
                "p.toml",
                "--overwrite-manifest",
            ],
            &["--profile", "p.toml"],
        ),
        (
            &[
                "doctor",
                "c.cpy",
                "data.bin",
                "--emit-profile",
                "c.cpy",
                "--overwrite-profile",
            ],
            &direct,
        ),
        (
            &[
                "doctor",
                "c.cpy",
                "data.bin",
                "--emit-profile",
                "data.bin",
                "--overwrite-profile",
            ],
            &direct,
        ),
    ];

    for (command, options) in cases {
        let args = [*command, *options].concat();
        let run = dir.run(&args);
        assert_eq!(run.code, 3, "{args:?}: {}", run.stderr);
        assert!(
            run.stderr.contains("refusing to write") && run.stderr.contains("subcode=404"),
            "{args:?}: {}",
            run.stderr
        );
        for (name, contents) in files {
            assert_eq!(
                dir.read(name),
                contents.as_bytes(),
                "{args:?} changed {name}"
            );
        }
    }
}

/// The null device is documented as a decode target for validation runs.
#[test]
fn null_device_is_written_not_replaced() {
    let null = if cfg!(windows) { "NUL" } else { "/dev/null" };
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", "001ABC");

    let run = dir.run(&[
        "decode",
        "c.cpy",
        "data.bin",
        "-o",
        null,
        "--format",
        "fixed",
        "--codepage",
        "ascii",
        "--strict",
    ]);

    assert_eq!(run.code, 0, "{}", run.stderr);
    assert_eq!(dir.names(), ["c.cpy", "data.bin"]);
    #[cfg(unix)]
    {
        use std::os::unix::fs::FileTypeExt as _;
        let kind = std::fs::metadata(null).expect("null device").file_type();
        assert!(kind.is_char_device());
    }
}

#[cfg(unix)]
#[test]
fn symlink_between_output_and_input_is_refused_in_both_directions() -> anyhow::Result<()> {
    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", "001ABC");
    std::os::unix::fs::symlink("data.bin", dir.path("alias"))?;
    for (input, output) in [("data.bin", "alias"), ("alias", "data.bin")] {
        let run = dir.run(&[
            "decode",
            "c.cpy",
            input,
            "-o",
            output,
            "--format",
            "fixed",
            "--codepage",
            "ascii",
        ]);
        anyhow::ensure!(
            run.code == 3 && run.stderr.contains("subcode=404"),
            "{}",
            run.stderr
        );
        anyhow::ensure!(dir.read("data.bin") == b"001ABC");
    }
    Ok(())
}

#[cfg(unix)]
#[test]
fn new_output_is_private_and_replacements_preserve_target_mode() -> anyhow::Result<()> {
    use std::os::unix::fs::PermissionsExt as _;

    let dir = Workdir::new();
    dir.write("c.cpy", TWO_FIELDS);
    dir.write("data.bin", "001ABC");
    let decode = |output: &str| -> anyhow::Result<()> {
        let run = dir.run(&[
            "decode",
            "c.cpy",
            "data.bin",
            "-o",
            output,
            "--format",
            "fixed",
            "--codepage",
            "ascii",
        ]);
        anyhow::ensure!(run.code == 0, "{}", run.stderr);
        Ok(())
    };
    let mode = |name: &str| -> std::io::Result<u32> {
        Ok(std::fs::metadata(dir.path(name))?.permissions().mode() & 0o777)
    };

    decode("new.jsonl")?;
    anyhow::ensure!(mode("new.jsonl")? == mode("data.bin")? & 0o600);

    // Preserve intentional sharing when replacing an existing target.
    dir.write("shared.jsonl", "old");
    std::fs::set_permissions(
        dir.path("shared.jsonl"),
        std::fs::Permissions::from_mode(0o664),
    )?;
    std::os::unix::fs::symlink("shared.jsonl", dir.path("link.jsonl"))?;
    decode("link.jsonl")?;
    anyhow::ensure!(mode("shared.jsonl")? == 0o664);
    anyhow::ensure!(dir.read("shared.jsonl") == dir.read("new.jsonl"));
    anyhow::ensure!(std::fs::symlink_metadata(dir.path("link.jsonl"))?.is_symlink());

    // A dangling link retains its identity and points to a new private output.
    std::os::unix::fs::symlink("later.jsonl", dir.path("dangling.jsonl"))?;
    decode("dangling.jsonl")?;
    anyhow::ensure!(mode("later.jsonl")? == mode("new.jsonl")?);
    anyhow::ensure!(dir.read("later.jsonl") == dir.read("new.jsonl"));
    Ok(())
}

/// `decode --emit-filler` output carries every byte, so encoding it unchanged
/// restores the record.
#[test]
fn emitted_filler_is_encoded_back() {
    let dir = Workdir::new();
    dir.write(
        "c.cpy",
        "       01  REC.\n           05  X  PIC X(3).\n           05  FILLER  PIC X(3).\n           05  Y  PIC X(2).\n",
    );
    dir.write("data.bin", "AB1XYZCD");

    let decode = dir.run(&[
        "decode",
        "c.cpy",
        "data.bin",
        "-o",
        "d.jsonl",
        "--format",
        "fixed",
        "--codepage",
        "ascii",
        "--emit-filler",
    ]);
    assert_eq!(decode.code, 0, "{}", decode.stderr);
    let encode = dir.run(&[
        "encode",
        "c.cpy",
        "d.jsonl",
        "-o",
        "e.bin",
        "--format",
        "fixed",
        "--codepage",
        "ascii",
    ]);

    assert_eq!(encode.code, 0, "{}", encode.stderr);
    assert_eq!(dir.read("e.bin"), b"AB1XYZCD");
}

#[test]
fn filler_and_its_named_view_round_trip_without_ambiguous_writes() -> anyhow::Result<()> {
    let dir = Workdir::new();
    dir.write("data.bin", "1234Z");
    let options = ["--format", "fixed", "--codepage", "ascii"];
    for (fields, flags) in [
        (
            "05 FILLER PIC X(4).\n           05 B REDEFINES FILLER PIC 9(4).",
            &[][..],
        ),
        (
            "05 A PIC X(4).\n           05 FILLER REDEFINES A PIC 9(4).",
            &["--emit-filler"],
        ),
        (
            "05 A PIC X(4).\n           05 FILLER REDEFINES A.\n              10 B PIC 99.\n              10 C PIC 99.",
            &["--emit-filler"],
        ),
    ] {
        dir.write(
            "c.cpy",
            format!("       01 R.\n           {fields}\n           05 D PIC X.\n"),
        );
        let decode = dir.run(
            &[
                &["decode", "c.cpy", "data.bin", "-o", "d.jsonl"][..],
                &options,
                flags,
            ]
            .concat(),
        );
        anyhow::ensure!(decode.code == 0, "{fields}: {}", decode.stderr);
        let encode =
            dir.run(&[&["encode", "c.cpy", "d.jsonl", "-o", "e.bin"][..], &options].concat());
        anyhow::ensure!(encode.code == 0, "{fields}: {}", encode.stderr);
        anyhow::ensure!(dir.read("e.bin") == b"1234Z", "{fields}");
    }
    Ok(())
}
