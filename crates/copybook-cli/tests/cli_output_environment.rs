// SPDX-License-Identifier: AGPL-3.0-or-later
//! Feature flags and environment settings reach every command, and bad ones
//! are refused instead of ignored.
#![allow(clippy::expect_used)]

mod cli_output;

use cli_output::Workdir;

/// RENAMES over a REDEFINES needs the `renames_r4_r6` flag.
const NEEDS_FLAG: &str = "       01  REC.\n           05  A  PIC X(4).\n           05  B  REDEFINES A PIC 9(4).\n           05  C  PIC X.\n           66  R  RENAMES B THRU C.\n";
const PLAIN: &str = "       01  REC.\n           05  A  PIC X(4).\n";

#[test]
fn advise_and_compat_apply_enabled_features() {
    let dir = Workdir::new();
    dir.write("c.cpy", NEEDS_FLAG);
    let advise = ["support", "--advise", "c.cpy"];
    let compat = ["compat", "c.cpy", "c.cpy"];
    let flag = ["--enable-features", "renames_r4_r6"];

    // Without the flag both reject the copybook and name the missing flag.
    assert!(dir.run(&advise).stdout.contains("CBKS609"));
    assert_eq!(
        dir.run(&compat).code,
        2,
        "unresolved layout on both sides is inconclusive"
    );

    let run = dir.run(&[&flag[..], &advise].concat());
    assert!(!run.stdout.contains("CBKS609"), "{}", run.stdout);
    let run = dir.run(&[&flag[..], &compat].concat());
    assert_eq!(run.code, 0, "{}", run.stdout);
    assert!(
        run.stdout.contains("record layout unchanged"),
        "{}",
        run.stdout
    );
}

#[test]
fn advise_and_compat_resolve_the_dialect_variable() {
    let dir = Workdir::new();
    dir.write("c.cpy", PLAIN);

    for args in [
        &["support", "--advise", "c.cpy"][..],
        &["compat", "c.cpy", "c.cpy"],
    ] {
        let run = dir.run_with_env(args, &[("COPYBOOK_DIALECT", "bad")]);
        assert_eq!(run.code, 3, "{args:?}: {}", run.stdout);
        assert!(
            run.stderr.contains("invalid COPYBOOK_DIALECT"),
            "{args:?}: {}",
            run.stderr
        );
        // An explicit flag wins, so the variable is not consulted.
        let flagged = [args, &["--dialect", "0"]].concat();
        let run = dir.run_with_env(&flagged, &[("COPYBOOK_DIALECT", "bad")]);
        assert_eq!(run.code, 0, "{flagged:?}: {}", run.stderr);
    }

    let advise = ["support", "--advise", "c.cpy", "--format", "json"];
    let run = dir.run_with_env(&advise, &[("COPYBOOK_DIALECT", "0")]);
    assert!(run.stdout.contains("zero-tolerant"), "{}", run.stdout);
    // The matrix itself has no dialect, so the variable does not affect it.
    let run = dir.run_with_env(&["support"], &[("COPYBOOK_DIALECT", "bad")]);
    assert_eq!(run.code, 0, "{}", run.stderr);
}

#[test]
fn compat_applies_the_dialect_variable_to_the_analyzed_layout() -> anyhow::Result<()> {
    let dir = Workdir::new();
    dir.write("c.cpy", "       01 REC.\n           05 CNT PIC 9(2).\n           05 T PIC X OCCURS 5 TO 9 DEPENDING ON CNT.\n");
    let args = ["compat", "c.cpy", "c.cpy", "--format", "json"];
    let env = dir.run_with_env(&args, &[("COPYBOOK_DIALECT", "0")]);
    let zero = dir.run(&[&args[..], &["--dialect", "0"]].concat());
    let normative = dir.run(&[&args[..], &["--dialect", "n"]].concat());
    anyhow::ensure!(env.code == 0 && zero.code == 0 && normative.code == 0);
    anyhow::ensure!(env.stdout == zero.stdout && env.stdout != normative.stdout);
    Ok(())
}

#[test]
fn list_features_needs_no_subcommand() {
    let dir = Workdir::new();

    let run = dir.run(&["--enable-features", "profiling", "--list-features"]);
    assert_eq!(run.code, 0, "{}", run.stderr);
    let profiling = run
        .stdout
        .lines()
        .find(|line| line.trim_start().starts_with("profiling"))
        .expect("profiling row");
    assert!(profiling.contains("(enabled"), "{profiling}");

    // Everything else still does.
    let run = dir.run(&["--verbose"]);
    assert_eq!(run.code, 3);
    assert!(
        run.stderr.contains("requires a subcommand"),
        "{}",
        run.stderr
    );
}

#[test]
fn feature_configuration_mistakes_are_refused() {
    let dir = Workdir::new();
    dir.write("c.cpy", PLAIN);
    dir.write("name.json", r#"{"feature_flags":{"enabled":["typo"]}}"#);
    dir.write("removed.toml", "[feature_flags]\ndisabled = [\"comp_1\"]\n");
    dir.write("key.toml", "[feature_flags]\nenable = [\"lru_cache\"]\n");
    dir.write("shape.toml", "[feature_flags]\nenabled = \"lru_cache\"\n");

    for (args, message) in [
        (
            ["--feature-flags-config", "name.json"],
            "Invalid feature flag 'typo'",
        ),
        (
            ["--feature-flags-config", "removed.toml"],
            "Invalid feature flag 'comp_1'",
        ),
        (
            ["--feature-flags-config", "key.toml"],
            "unknown field `enable`",
        ),
        (
            ["--feature-flags-config", "shape.toml"],
            "expected a sequence",
        ),
        (["--feature-flags-config", "absent.toml"], "absent.toml"),
        (["--enable-features", "typo"], "Invalid feature flag 'typo'"),
        (
            ["--enable-category", "typo"],
            "Invalid feature category 'typo'",
        ),
    ] {
        let run = dir.run(&[&args[..], &["parse", "c.cpy"]].concat());
        assert!(run.stderr.contains(message), "{args:?}: {}", run.stderr);
        assert_eq!(run.code, 3, "{args:?}: {}", run.stderr);
    }
}
