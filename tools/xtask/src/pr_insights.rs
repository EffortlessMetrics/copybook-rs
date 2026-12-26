// SPDX-License-Identifier: AGPL-3.0-or-later
use anyhow::Result;
use std::fmt::Write as _;
use std::{fs, io};

/// PR Insights checks out the repository and runs nextest. It receives no
/// benchmark artifact or gate decision. Even a full commit match cannot prove
/// receipt integrity or the identity of the measured workloads (#1211).
fn performance_reference() -> String {
    const PATH: &str = "scripts/bench/perf.json";
    #[derive(serde::Deserialize)]
    struct Reference {
        commit: String,
    }

    let bytes = match fs::read(PATH) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == io::ErrorKind::NotFound => {
            return format!("No performance receipt found at `{PATH}`.");
        }
        Err(_) => return format!("Could not read `{PATH}`."),
    };
    // Serde also accepts a positional array for a struct. Require a JSON
    // object and let the typed parser reject missing or duplicate commits.
    let Ok(Reference { commit }) = serde_json::from_slice(&bytes) else {
        return format!("Missing or invalid receipt metadata in `{PATH}`.");
    };
    // Only echo a bounded hexadecimal identifier into the comment and the
    // multiline GitHub Actions output, never arbitrary receipt text.
    if !bytes.trim_ascii_start().starts_with(b"{")
        || !(7..=40).contains(&commit.len())
        || !commit
            .bytes()
            .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte))
    {
        return format!("Missing or invalid commit in `{PATH}`.");
    }
    if commit.len() == 40 && std::env::var("GITHUB_SHA").as_deref() == Ok(commit.as_str()) {
        return format!("The commit recorded in `{PATH}` matches the workflow commit `{commit}`.");
    }
    format!("Historical reference only. `{PATH}` records commit `{commit}`.")
}

pub fn generate_summary() -> Result<()> {
    let mut markdown = String::new();
    markdown.push_str("## 🚀 DevEx Automated PR Insights\n\n");

    // Test Status
    if let Ok(c) = xtask::counts() {
        markdown.push_str("### 🧪 Test Status\n");
        let _ = writeln!(markdown, "- **Passed**: {}", c.passed);
        let _ = writeln!(markdown, "- **Failed**: {}", c.failed);
        let _ = writeln!(markdown, "- **Skipped**: {}\n", c.skipped);
    } else {
        markdown.push_str("### 🧪 Test Status\n");
        markdown.push_str("⚠️ Could not load test results (missing junit.xml).\n\n");
    }

    markdown.push_str("### ⚡ Performance\n");
    writeln!(markdown, "{}\n", performance_reference())?;
    markdown.push_str(
        "No verified performance measurements are available to PR Insights. \
         See **Performance gate** when it runs.\n",
    );

    // Write to a GitHub step summary file if available
    if let Ok(gh_step_summary) = std::env::var("GITHUB_STEP_SUMMARY") {
        let mut existing = fs::read_to_string(&gh_step_summary).unwrap_or_default();
        existing.push_str(&markdown);
        let _ = fs::write(&gh_step_summary, existing);
    }

    // Also write to a generic pr_comment.md for easy commenting
    fs::write("pr_comment.md", &markdown)?;

    println!("✓ Generated PR insights at pr_comment.md");
    Ok(())
}
