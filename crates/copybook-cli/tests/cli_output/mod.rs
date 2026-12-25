// SPDX-License-Identifier: AGPL-3.0-or-later
//! Scratch directory and process runner shared by the `cli_output_*` suites.
#![allow(dead_code, clippy::expect_used)]

use std::path::PathBuf;
use std::process::{Command, Stdio};

/// A complete profile for fixed-length ASCII records.
pub const FIXED_ASCII_PROFILE: &str = r#"schema_version = 2

[source]
dialect = "normative"

[framing]
kind = "fixed"
reserved_bytes = "lenient"

[representation]
codepage = "ascii"

[decode]
unmappable = "error"
json_numbers = "lossless"

[encode]
unmappable = "error"

[limits]
maximum_record_length = 32760
maximum_errors = 100
"#;

/// A temporary directory that every command runs in.
pub struct Workdir(tempfile::TempDir);

/// Outcome of one CLI run.
pub struct Run {
    pub code: i32,
    pub stdout: String,
    pub stderr: String,
}

impl Workdir {
    pub fn new() -> Self {
        Self(tempfile::tempdir().expect("temporary directory"))
    }

    pub fn path(&self, name: &str) -> PathBuf {
        self.0.path().join(name)
    }

    pub fn write(&self, name: &str, contents: impl AsRef<[u8]>) {
        std::fs::write(self.path(name), contents).expect("write fixture");
    }

    pub fn read(&self, name: &str) -> Vec<u8> {
        std::fs::read(self.path(name)).expect("read file")
    }

    /// Sorted names of the files present, including any leftover temporaries.
    pub fn names(&self) -> Vec<String> {
        let mut names: Vec<String> = std::fs::read_dir(self.0.path())
            .expect("list directory")
            .map(|entry| {
                let name = entry.expect("directory entry").file_name();
                name.to_string_lossy().into_owned()
            })
            .collect();
        names.sort();
        names
    }

    /// The CLI in this directory, isolated from the caller's configuration.
    pub fn command(&self, args: &[&str]) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_copybook"));
        command
            .current_dir(self.0.path())
            .env_remove("RUST_LOG")
            .env_remove("COPYBOOK_DIALECT")
            .args(args)
            .stdin(Stdio::null());
        command
    }

    pub fn run(&self, args: &[&str]) -> Run {
        self.run_with_env(args, &[])
    }

    pub fn run_with_env(&self, args: &[&str], env: &[(&str, &str)]) -> Run {
        let mut command = self.command(args);
        command.envs(env.iter().copied());
        let output = command.output().expect("run copybook");
        Run {
            code: output.status.code().expect("exit code"),
            stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        }
    }
}
