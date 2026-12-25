// SPDX-License-Identifier: AGPL-3.0-or-later
use anyhow::{Context, Result, bail};
use chrono::Utc;
use copybook_bench::{COMP3_CI_FLOOR_MIBPS, DISPLAY_FLOOR_MIBPS};
use regex::Regex;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{
    collections::{BTreeMap, BTreeSet},
    env, fs,
    io::{BufRead, BufReader, Read, Write},
    path::{Path, PathBuf},
    process::{Command, Stdio},
};

use super::{verify, verify_support_matrix};
use xtask::junit_xml_path;
use xtask::perf;

type Verifier = (&'static str, fn() -> Result<()>);

pub(crate) fn run() -> Result<()> {
    let checks: [Verifier; 21] = [
        (
            "workspace-version-and-msrv",
            verify_workspace_version_and_msrv,
        ),
        ("facade-invariants", verify_facade_invariants),
        (
            "copybook-rs-redirect",
            verify_copybook_rs_redirect_invariant,
        ),
        ("error-code-inventory", verify_error_code_inventory),
        ("stable-error-registry", verify_stable_error_registry),
        ("explain-knowledge", verify_explain_knowledge),
        ("scenario-ledger", verify_scenario_ledger),
        ("advise-projection", verify_advise_projection),
        ("corpus-manifest", verify_corpus),
        ("record-pipeline-evidence", verify_record_pipeline_evidence),
        ("test-status", verify_test_status_if_present),
        ("support-matrix", verify_support_matrix),
        (
            "performance-floor-and-receipt",
            verify_performance_floor_and_receipt,
        ),
        ("cli-inventory", verify_cli_inventory),
        (
            "publish-workflow-inventory",
            verify_publish_workflow_inventory,
        ),
        ("stability-registry", verify_stability_registry),
        (
            "stable-contract-inventory",
            verify_stable_contract_inventory,
        ),
        ("deprecation-audit", verify_deprecation_audit),
        (
            "surface-deprecation-audit",
            verify_surface_deprecation_audit,
        ),
        ("quick-start-versioning", verify_quick_start_versioning),
        ("status-versioning", verify_status_versioning),
    ];
    run_checks(&checks)
}

pub(crate) fn run_contracts_command() -> Result<()> {
    generate_stable_contract_manifest()
        .and_then(|manifest| persist_stable_contract_manifest(&manifest))
}

pub(crate) fn verify_record_pipeline_command() -> Result<()> {
    verify_record_pipeline_evidence()
}

pub(crate) fn sync_record_pipeline_command() -> Result<()> {
    let root = workspace_root();
    let registry_path = root.join(RECORD_PIPELINE_EVIDENCE_PATH);
    let source = fs::read_to_string(&registry_path).with_context(|| {
        format!(
            "loading fixed/RDW evidence registry {}",
            registry_path.display()
        )
    })?;
    let digest = compute_record_pipeline_digest(&root)?;
    let updated = update_record_pipeline_registry(&source, &digest)?;
    fs::write(&registry_path, updated).with_context(|| {
        format!(
            "writing fixed/RDW evidence registry {}",
            registry_path.display()
        )
    })?;
    println!("fixed/RDW evidence content digest synced: {digest}");
    Ok(())
}

fn update_record_pipeline_registry(source: &str, digest: &str) -> Result<String> {
    let registry: RecordPipelineEvidence =
        toml::from_str(source).context("parsing fixed/RDW evidence registry before sync")?;
    if registry.schema_version != 1 {
        bail!(
            "unsupported fixed/RDW evidence registry schema version {}",
            registry.schema_version
        );
    }
    if registry.scope != "fixed-rdw-pipeline" {
        bail!(
            "unexpected fixed/RDW evidence registry scope `{}`",
            registry.scope
        );
    }
    if registry.scenarios.is_empty() {
        bail!("fixed/RDW evidence registry contains no scenarios");
    }

    let has_digest = registry
        .content_digest
        .as_deref()
        .is_some_and(|value| !value.trim().is_empty());
    let mut updated = String::with_capacity(source.len() + digest.len());
    let mut digest_written = false;
    let mut in_top_level = true;
    for line in source.lines() {
        let trimmed = line.trim_start();
        if trimmed.starts_with('[') {
            in_top_level = false;
        }
        let key = in_top_level
            .then(|| trimmed.split_once('=').map(|(key, _)| key.trim()))
            .flatten();
        match key {
            Some("content_digest") => {
                use std::fmt::Write as _;
                let indentation = &line[..line.len() - trimmed.len()];
                let _ = write!(updated, "{indentation}content_digest = \"{digest}\"");
                digest_written = true;
            }
            Some("verified_against") => {
                // Legacy commit anchor (#753): dropped on sync; the content
                // digest is topology-independent and survives squash merges.
            }
            Some("scope") if !has_digest && !digest_written => {
                use std::fmt::Write as _;
                updated.push_str(line);
                let _ = write!(updated, "\ncontent_digest = \"{digest}\"");
                digest_written = true;
            }
            _ => updated.push_str(line),
        }
        updated.push('\n');
    }
    if !digest_written {
        bail!("fixed/RDW evidence registry sync could not locate top-level scope");
    }
    Ok(updated)
}

pub(crate) fn verify_stable_error_registry_command() -> Result<()> {
    verify_stable_error_registry()
}

pub(crate) fn verify_scenario_ledger_command() -> Result<()> {
    verify_scenario_ledger()
}

pub(crate) fn sync_advise_projection_command() -> Result<()> {
    let root = workspace_root();
    let generated = render_advise_projection(&root)?;
    let path = root.join(ADVISE_PROJECTION_PATH);
    fs::write(&path, generated)
        .with_context(|| format!("writing advise ledger projection {}", path.display()))?;
    println!("advise ledger projection synced: {ADVISE_PROJECTION_PATH}");
    Ok(())
}

pub(crate) fn run_freeze_contract_checks() -> Result<()> {
    let checks: [Verifier; 3] = [
        ("error-code-inventory", verify_error_code_inventory),
        ("cli-inventory", verify_cli_inventory),
        (
            "stable-contract-inventory",
            verify_stable_contract_inventory_strict,
        ),
    ];
    run_checks(&checks)
}

fn verify_contracts_with_strictness(
    baseline: &StableSurfaceContractManifest,
    current: &StableSurfaceContractManifest,
    fail_on_additions: bool,
) -> Result<()> {
    let expected_source_paths: BTreeSet<String> = STABLE_CONTRACT_SOURCE_PATHS
        .iter()
        .map(ToString::to_string)
        .collect();
    let baseline_source_paths: BTreeSet<String> = baseline.source_paths.iter().cloned().collect();
    if baseline_source_paths != expected_source_paths {
        bail!(
            "stable-contract manifest source paths are stale: expected {expected_source_paths:?}, found {baseline_source_paths:?} | run `cargo run -p xtask -- docs contracts generate`"
        );
    }

    let current_source_paths: BTreeSet<String> = current.source_paths.iter().cloned().collect();
    if current_source_paths != expected_source_paths {
        bail!(
            "stable-contract collector source paths drifted: expected {expected_source_paths:?}, found {current_source_paths:?}"
        );
    }

    let deltas = diff_contracts(baseline, current);

    if !deltas.removed.is_empty() {
        let mut lines = Vec::new();
        for item in deltas.removed {
            lines.push(format!("- {} {}", item.category, item.item));
        }
        lines.sort_unstable();
        bail!(
            "stable-contract inventory has breaking changes:\n{}",
            lines.join("\n")
        );
    }

    if !fail_on_additions {
        if !deltas.added.is_empty() {
            let mut lines = Vec::new();
            for item in deltas.added {
                lines.push(format!("- {} {}", item.category, item.item));
            }
            lines.sort_unstable();
            println!(
                "stable-contract inventory additions (non-blocking):\n{}",
                lines.join("\n")
            );
        }
        return Ok(());
    }

    if !deltas.added.is_empty() {
        let mut lines = Vec::new();
        for item in deltas.added {
            lines.push(format!("- {} {}", item.category, item.item));
        }
        lines.sort_unstable();
        bail!(
            "stable-contract inventory has incompatible changes:\n{}",
            lines.join("\n")
        );
    }

    Ok(())
}

fn verify_stable_contract_inventory() -> Result<()> {
    let baseline = load_stable_contract_manifest()?;
    if baseline.schema_version != STABLE_CONTRACT_SCHEMA_VERSION {
        bail!(
            "stable contract manifest schema mismatch: expected {STABLE_CONTRACT_SCHEMA_VERSION}, found {}",
            baseline.schema_version
        );
    }

    let current = collect_stable_contract_inventory()?;
    verify_contracts_with_strictness(&baseline, &current, false)
}

fn verify_stable_contract_inventory_strict() -> Result<()> {
    let baseline = load_stable_contract_manifest()?;
    if baseline.schema_version != STABLE_CONTRACT_SCHEMA_VERSION {
        bail!(
            "stable contract manifest schema mismatch: expected {STABLE_CONTRACT_SCHEMA_VERSION}, found {}",
            baseline.schema_version
        );
    }

    let current = collect_stable_contract_inventory()?;
    verify_contracts_with_strictness(&baseline, &current, true)
}

fn run_checks(checks: &[Verifier]) -> Result<()> {
    // #992: independent checks aggregate instead of stopping at the first
    // failure, so one invocation reports every broken invariant. Execution
    // stays sequential, preserving deterministic check order.
    let mut failures: Vec<String> = Vec::new();
    for (name, check) in checks {
        if let Err(err) = check() {
            failures.push(format!("{name} failed: {err}"));
        }
    }
    if failures.is_empty() {
        println!("docs verify-all completed");
        return Ok(());
    }
    bail!(
        "{} check(s) failed:\n{}",
        failures.len(),
        failures.join("\n")
    )
}

fn workspace_root() -> PathBuf {
    let manifest = Path::new(env!("CARGO_MANIFEST_DIR"));
    manifest
        .parent()
        .and_then(|tools| tools.parent())
        .unwrap_or(manifest)
        .to_path_buf()
}

const STABILITY_SCHEMA_VERSION: &str = "1.0.0";
const STABILITY_REGISTRY_PATH: &str = "docs/stability/surface-registry.json";
const RECORD_PIPELINE_EVIDENCE_PATH: &str = "docs/evidence/fixed-rdw-pipeline.toml";
const RECORD_PIPELINE_SOURCE_PATHS: [&str; 6] = [
    "crates/copybook-codec",
    "crates/copybook-fixed",
    "crates/copybook-rdw",
    "crates/copybook-cli",
    "crates/copybook-record-io",
    "tests/e2e",
];
/// Markdown files under the digest paths (READMEs, agent guides) cannot
/// affect record-pipeline behavior, so they are excluded from the digest to
/// keep docs-only edits from re-anchoring the evidence registry (#931).
fn is_record_pipeline_digest_excluded(path: &str) -> bool {
    path.to_ascii_lowercase().ends_with(".md")
}
const STABLE_CONTRACT_SCHEMA_VERSION: &str = "1.0.0";
const STABLE_CONTRACT_MANIFEST_PATH: &str = "docs/contracts/stable-surface-contract.json";
const STABLE_CONTRACT_SOURCE_PATHS: [&str; 6] = [
    "crates/copybook-cli/src/main.rs",
    "crates/copybook-cli/src/exit_codes.rs",
    "crates/copybook-error/src/lib.rs",
    "crates/copybook-codec/src/options.rs",
    "schemas/record-format.json",
    "docs/CLI_REFERENCE.md",
];
const DEPRECATION_AUDIT_PATH: &str = "docs/reports/deprecation-audit.json";
const SURFACE_DEPRECATION_AUDIT_PATH: &str = "docs/reports/surface-deprecation-audit.json";
const SURFACE_DEPRECATION_SURFACES: [&str; 5] = ["cli", "schema", "error", "config", "output"];
const SURFACE_DEPRECATION_STATES: [&str; 2] = ["deprecated", "none"];
const STABILITY_MANUAL_REVIEW_PLACEHOLDERS: [&str; 2] = ["tbd", "set during manual review"];

#[derive(Debug, Serialize, Deserialize)]
struct StableSurfaceContractManifest {
    schema_version: String,
    generated_at: String,
    generated_by: String,
    source_revision: String,
    source_paths: Vec<String>,
    cli: ContractCliInventory,
    error: ContractErrorInventory,
    exit_code: ContractExitCodeInventory,
    jsonl: ContractJsonlInventory,
    raw_capture: ContractRawCaptureInventory,
}

#[derive(Debug, Serialize, Deserialize)]
struct ContractCliInventory {
    commands: Vec<String>,
    options: Vec<String>,
    env_vars: Vec<String>,
}

#[derive(Debug, Serialize, Deserialize)]
struct ContractErrorInventory {
    variants: Vec<String>,
}

#[derive(Debug, Deserialize)]
struct RecordPipelineEvidence {
    schema_version: u32,
    scope: String,
    #[serde(default)]
    verified_against: Option<String>,
    #[serde(default)]
    content_digest: Option<String>,
    scenarios: Vec<RecordPipelineScenario>,
}

#[derive(Debug, Deserialize)]
struct RecordPipelineScenario {
    id: String,
    record_formats: Vec<String>,
    api_tests: Vec<String>,
    cli_tests: Vec<String>,
    error_codes: Vec<String>,
    cli_commands: Vec<String>,
    known_limitation: String,
}

fn verify_record_pipeline_evidence() -> Result<()> {
    let root = workspace_root();
    let registry_path = root.join(RECORD_PIPELINE_EVIDENCE_PATH);
    let source = fs::read_to_string(&registry_path).with_context(|| {
        format!(
            "loading fixed/RDW evidence registry {}",
            registry_path.display()
        )
    })?;
    let registry: RecordPipelineEvidence =
        toml::from_str(&source).with_context(|| format!("parsing {}", registry_path.display()))?;

    if registry.schema_version != 1 {
        bail!(
            "unsupported fixed/RDW evidence registry schema version {}",
            registry.schema_version
        );
    }
    if registry.scope != "fixed-rdw-pipeline" {
        bail!(
            "unexpected fixed/RDW evidence registry scope `{}`",
            registry.scope
        );
    }
    if registry.scenarios.is_empty() {
        bail!("fixed/RDW evidence registry contains no scenarios");
    }

    let content_digest = registry
        .content_digest
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty());
    let verified_against = registry
        .verified_against
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty());
    validate_record_pipeline_anchor_selection(content_digest, verified_against)?;
    let anchor_description = match (content_digest, verified_against) {
        (Some(digest), None) => {
            verify_record_pipeline_content_digest(&root, digest)?;
            format!("content digest {digest}")
        }
        (None, Some(sha)) => {
            println!(
                "warning: verified_against commit anchoring is deprecated (#753); run `cargo run -p xtask -- docs sync-record-pipeline` to migrate to content_digest"
            );
            verify_record_pipeline_commit_anchor(&root, sha)?;
            format!("commit {sha}")
        }
        (Some(_), Some(_)) | (None, None) => bail!(
            "fixed/RDW evidence registry must set exactly one of content_digest or verified_against"
        ),
    };

    let error_code_source = fs::read_to_string(root.join("crates/copybook-error/src/lib.rs"))
        .context("loading crates/copybook-error/src/lib.rs")?;
    let error_codes = parse_error_code_variants(&error_code_source)?;
    verify_record_pipeline_scenarios(&root, &registry.scenarios, &error_codes)?;

    println!(
        "fixed/RDW evidence registry verified: {} scenarios at {}",
        registry.scenarios.len(),
        anchor_description
    );
    Ok(())
}

fn validate_record_pipeline_anchor_selection(
    content_digest: Option<&str>,
    verified_against: Option<&str>,
) -> Result<()> {
    if content_digest.is_some() == verified_against.is_some() {
        bail!(
            "fixed/RDW evidence registry must set exactly one of content_digest or verified_against"
        );
    }
    Ok(())
}

fn verify_record_pipeline_content_digest(root: &Path, expected: &str) -> Result<()> {
    if expected.len() != 64 || !expected.bytes().all(|byte| byte.is_ascii_hexdigit()) {
        bail!("content_digest must be a 64-character SHA-256 hex string, found `{expected}`");
    }
    let actual = compute_record_pipeline_digest(root)?;
    if actual != expected {
        bail!(
            "fixed/RDW evidence content digest mismatch: registry records `{expected}`, workspace computes `{actual}`; digest inputs are the tracked non-markdown files under {} — inspect recent changes with `git log -p -- <paths>`; if the change is intended, run `cargo run -p xtask -- docs sync-record-pipeline` and commit the update",
            RECORD_PIPELINE_SOURCE_PATHS.join(", ")
        );
    }
    Ok(())
}

fn compute_record_pipeline_digest(root: &Path) -> Result<String> {
    use sha2::Digest as _;

    verify_record_pipeline_index_is_current(root)?;
    let files = tracked_record_pipeline_digest_files(root)?;

    let mut state = sha2::Sha256::new();
    let mut child = Command::new("git")
        .current_dir(root)
        .args(["cat-file", "--batch"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .context("starting git cat-file for record-pipeline digest inputs")?;
    {
        let mut stdin = child
            .stdin
            .take()
            .context("opening git cat-file stdin for record-pipeline digest inputs")?;
        for file in &files {
            writeln!(stdin, "{}", file.object_id)
                .context("requesting record-pipeline digest blob from git")?;
        }
    }
    let stdout = child
        .stdout
        .take()
        .context("opening git cat-file stdout for record-pipeline digest inputs")?;
    let mut reader = BufReader::new(stdout);
    for file in &files {
        let mut header = String::new();
        reader
            .read_line(&mut header)
            .with_context(|| format!("reading git blob header for `{}`", file.path))?;
        let mut fields = header.split_whitespace();
        let returned_id = fields.next().unwrap_or_default();
        let object_type = fields.next().unwrap_or_default();
        let size = fields
            .next()
            .with_context(|| format!("git returned an incomplete blob header for `{}`", file.path))?
            .parse::<usize>()
            .with_context(|| format!("git returned an invalid blob size for `{}`", file.path))?;
        if returned_id != file.object_id || object_type != "blob" {
            bail!("git returned an invalid blob header for `{}`", file.path);
        }
        let mut bytes = vec![0_u8; size];
        reader
            .read_exact(&mut bytes)
            .with_context(|| format!("reading canonical git blob for `{}`", file.path))?;
        let mut terminator = [0_u8; 1];
        reader
            .read_exact(&mut terminator)
            .with_context(|| format!("reading git blob terminator for `{}`", file.path))?;
        if terminator != *b"\n" {
            bail!(
                "git returned an invalid blob terminator for `{}`",
                file.path
            );
        }
        update_record_pipeline_digest(&mut state, &file.path, &file.mode, &bytes)?;
    }
    let status = child
        .wait()
        .context("waiting for git cat-file record-pipeline digest inputs")?;
    if !status.success() {
        bail!("git cat-file failed while reading record-pipeline digest inputs");
    }
    let digest = state.finalize();
    let mut hex = String::with_capacity(digest.len() * 2);
    for byte in digest {
        use std::fmt::Write as _;
        let _ = write!(hex, "{byte:02x}");
    }
    Ok(hex)
}

#[derive(Debug, Eq, Ord, PartialEq, PartialOrd)]
struct RecordPipelineDigestFile {
    path: String,
    mode: String,
    object_id: String,
}

fn verify_record_pipeline_index_is_current(root: &Path) -> Result<()> {
    let output = Command::new("git")
        .current_dir(root)
        .args(["diff", "--quiet", "--"])
        .args(RECORD_PIPELINE_SOURCE_PATHS)
        .output()
        .context("checking record-pipeline digest inputs for unstaged changes")?;
    match output.status.code() {
        Some(0) => Ok(()),
        Some(1) => bail!(
            "record-pipeline digest inputs contain unstaged changes; stage the intended gated files before synchronizing or verifying the digest"
        ),
        other => bail!(
            "git diff failed while checking record-pipeline digest inputs (exit {other:?}): {}",
            String::from_utf8_lossy(&output.stderr).trim()
        ),
    }
}

fn tracked_record_pipeline_digest_files(root: &Path) -> Result<Vec<RecordPipelineDigestFile>> {
    let output = Command::new("git")
        .current_dir(root)
        .args(["ls-files", "--stage", "-z", "--"])
        .args(RECORD_PIPELINE_SOURCE_PATHS)
        .output()
        .context("listing tracked record-pipeline digest inputs")?;
    if !output.status.success() {
        bail!(
            "git ls-files failed while listing record-pipeline digest inputs: {}",
            String::from_utf8_lossy(&output.stderr).trim()
        );
    }

    let mut files = parse_tracked_record_pipeline_paths(&output.stdout)?;
    files.retain(|file| !is_record_pipeline_digest_excluded(&file.path));
    files.sort();
    if files.is_empty() {
        bail!("record-pipeline digest has no tracked input files");
    }
    Ok(files)
}

fn parse_tracked_record_pipeline_paths(output: &[u8]) -> Result<Vec<RecordPipelineDigestFile>> {
    output
        .split(|byte| *byte == 0)
        .filter(|raw| !raw.is_empty())
        .map(|raw| {
            let entry = String::from_utf8(raw.to_vec())
                .context("record-pipeline digest input path is not valid UTF-8")?;
            let (metadata, path) = entry
                .split_once('\t')
                .context("git returned an invalid record-pipeline index entry")?;
            let mut fields = metadata.split_whitespace();
            let mode = fields
                .next()
                .context("git omitted a record-pipeline index mode")?;
            let object_id = fields
                .next()
                .context("git omitted a record-pipeline blob id")?;
            let stage = fields
                .next()
                .context("git omitted a record-pipeline index stage")?;
            if stage != "0" {
                bail!("record-pipeline digest input `{path}` has unresolved index stage {stage}");
            }
            if mode == "120000" {
                bail!("record-pipeline digest input `{path}` is a symbolic link");
            }
            if !matches!(mode, "100644" | "100755") {
                bail!("record-pipeline digest input `{path}` has unsupported git mode {mode}");
            }
            Ok(RecordPipelineDigestFile {
                path: path.to_string(),
                mode: mode.to_string(),
                object_id: object_id.to_string(),
            })
        })
        .collect()
}

fn update_record_pipeline_digest(
    state: &mut sha2::Sha256,
    rel: &str,
    mode: &str,
    bytes: &[u8],
) -> Result<()> {
    use sha2::Digest as _;

    let path_len = u64::try_from(rel.len()).context("record-pipeline digest path is too large")?;
    let body_len =
        u64::try_from(bytes.len()).context("record-pipeline digest file is too large")?;
    state.update(path_len.to_be_bytes());
    state.update(rel.as_bytes());
    state.update(mode.as_bytes());
    state.update(body_len.to_be_bytes());
    state.update(bytes);
    Ok(())
}

fn verify_record_pipeline_commit_anchor(root: &Path, sha: &str) -> Result<()> {
    if sha.len() != 40 || !sha.bytes().all(|byte| byte.is_ascii_hexdigit()) {
        bail!("verified_against must be a 40-character commit SHA, found `{sha}`");
    }

    let commit_check = Command::new("git")
        .current_dir(root)
        .args(["cat-file", "-e", &format!("{sha}^{{commit}}")])
        .output()
        .context("checking fixed/RDW evidence registry commit")?;
    match commit_check.status.code() {
        Some(0) => verify_record_pipeline_commit_ancestry(root, sha),
        Some(1) if is_shallow_repository(root)? => {
            println!(
                "fixed/RDW evidence commit `{sha}` unavailable in shallow checkout; ancestry and drift checks skipped"
            );
            Ok(())
        }
        Some(1) => bail!("fixed/RDW evidence registry commit `{sha}` is not available"),
        other => bail!(
            "git cat-file failed while checking fixed/RDW evidence registry commit (exit {other:?}): {}",
            String::from_utf8_lossy(&commit_check.stderr).trim()
        ),
    }
}

fn verify_record_pipeline_commit_ancestry(root: &Path, sha: &str) -> Result<()> {
    let ancestor_check = Command::new("git")
        .current_dir(root)
        .args(["merge-base", "--is-ancestor", sha, "HEAD"])
        .output()
        .context("checking fixed/RDW evidence registry commit ancestry")?;
    match ancestor_check.status.code() {
        Some(0) => {}
        Some(1) => {
            bail!(
                "fixed/RDW evidence was verified against `{sha}`, which is not an ancestor of HEAD"
            )
        }
        other => bail!(
            "git merge-base failed while checking fixed/RDW evidence ancestry (exit {other:?}): {}",
            String::from_utf8_lossy(&ancestor_check.stderr).trim()
        ),
    }

    let diff_check = Command::new("git")
        .current_dir(root)
        .args(["diff", "--quiet", &format!("{sha}..HEAD"), "--"])
        .args(RECORD_PIPELINE_SOURCE_PATHS)
        .output()
        .context("checking fixed/RDW evidence source drift")?;
    match diff_check.status.code() {
        Some(0) => {}
        Some(1) => bail!(
            "fixed/RDW evidence source paths changed after verified commit `{sha}`; update the registry"
        ),
        other => bail!(
            "git diff failed while checking fixed/RDW evidence source drift (exit {other:?}): {}",
            String::from_utf8_lossy(&diff_check.stderr).trim()
        ),
    }
    Ok(())
}

fn is_shallow_repository(root: &Path) -> Result<bool> {
    let output = Command::new("git")
        .current_dir(root)
        .args(["rev-parse", "--is-shallow-repository"])
        .output()
        .context("checking repository depth for fixed/RDW evidence")?;
    Ok(output.status.success() && String::from_utf8_lossy(&output.stdout).trim() == "true")
}

fn verify_record_pipeline_scenarios(
    root: &Path,
    scenarios: &[RecordPipelineScenario],
    error_codes: &[String],
) -> Result<()> {
    let mut scenario_ids = BTreeSet::new();
    for scenario in scenarios {
        if !scenario_ids.insert(&scenario.id) {
            bail!("duplicate fixed/RDW evidence scenario `{}`", scenario.id);
        }
        if scenario.record_formats.is_empty() {
            bail!("scenario `{}` has no record format", scenario.id);
        }
        if scenario
            .record_formats
            .iter()
            .any(|format| !matches!(format.as_str(), "fixed" | "rdw"))
        {
            bail!(
                "scenario `{}` contains a record format outside the fixed/RDW scope",
                scenario.id
            );
        }
        if scenario.api_tests.is_empty() && scenario.cli_tests.is_empty() {
            bail!("scenario `{}` has no test anchor", scenario.id);
        }
        if scenario.cli_tests.is_empty() != scenario.cli_commands.is_empty() {
            bail!(
                "scenario `{}` must keep CLI command and CLI test anchors in sync",
                scenario.id
            );
        }
        if scenario.known_limitation.trim().is_empty() {
            bail!("scenario `{}` has no limitation statement", scenario.id);
        }
        for anchor in scenario.api_tests.iter().chain(&scenario.cli_tests) {
            verify_test_anchor(root, anchor, &scenario.id)?;
        }
        for error_code in &scenario.error_codes {
            if !error_codes.contains(error_code) {
                bail!(
                    "scenario `{}` references unknown stable error code `{error_code}`",
                    scenario.id
                );
            }
        }
    }
    Ok(())
}

fn find_function_start(source: &str, symbol: &str) -> Option<usize> {
    let function_anchor = format!("fn {symbol}");
    source
        .match_indices(&function_anchor)
        .find_map(|(index, _)| {
            source[index + function_anchor.len()..]
                .chars()
                .next()
                .is_none_or(|next| !next.is_alphanumeric() && next != '_')
                .then_some(index)
        })
}

fn source_declares_function(source: &str, symbol: &str) -> bool {
    find_function_start(source, symbol).is_some()
}

/// Extract the anchored function item (`fn` through its matching close
/// brace) so the verifier can compare referenced content, not just the
/// symbol name. The scan skips line/block comments, cooked and raw string
/// literals, and char literals so braces inside them never end the item.
fn declared_function_body<'a>(source: &'a str, symbol: &str) -> Option<&'a str> {
    let start = find_function_start(source, symbol)?;
    let bytes = source.as_bytes();
    let mut open = start + "fn ".len() + symbol.len();
    while bytes.get(open).is_some_and(|byte| *byte != b'{') {
        open += 1;
    }
    if bytes.get(open) != Some(&b'{') {
        return None;
    }
    let end = match_brace_close(bytes, open)?;
    source.get(start..=end)
}

fn match_brace_close(bytes: &[u8], open: usize) -> Option<usize> {
    let mut depth = 0_usize;
    let mut index = open;
    while let Some(byte) = bytes.get(index) {
        match byte {
            b'/' if bytes.get(index + 1) == Some(&b'/') => {
                index += 2;
                while bytes.get(index).is_some_and(|next| *next != b'\n') {
                    index += 1;
                }
            }
            b'/' if bytes.get(index + 1) == Some(&b'*') => {
                let mut nested = 1_usize;
                index += 2;
                while nested > 0 {
                    match (bytes.get(index), bytes.get(index + 1)) {
                        (Some(b'/'), Some(b'*')) => {
                            nested += 1;
                            index += 2;
                        }
                        (Some(b'*'), Some(b'/')) => {
                            nested -= 1;
                            index += 2;
                        }
                        (Some(_), _) => {
                            index += 1;
                        }
                        (None, _) => {
                            return None;
                        }
                    }
                }
            }
            b'"' => {
                index = skip_cooked_string(bytes, index)?;
            }
            b'r' => {
                if let Some(next) = skip_raw_string(bytes, index) {
                    index = next;
                } else {
                    index += 1;
                }
            }
            b'\'' => {
                index = skip_char_or_lifetime(bytes, index);
            }
            b'{' => {
                depth += 1;
                index += 1;
            }
            b'}' => {
                depth -= 1;
                if depth == 0 {
                    return Some(index);
                }
                index += 1;
            }
            _ => {
                index += 1;
            }
        }
    }
    None
}

fn skip_cooked_string(bytes: &[u8], quote: usize) -> Option<usize> {
    let mut index = quote + 1;
    while let Some(byte) = bytes.get(index) {
        match byte {
            b'\\' => {
                index += 2;
            }
            b'"' => {
                return Some(index + 1);
            }
            _ => {
                index += 1;
            }
        }
    }
    None
}

fn skip_raw_string(bytes: &[u8], start: usize) -> Option<usize> {
    let mut index = start + 1;
    let mut hashes = 0_usize;
    while bytes.get(index) == Some(&b'#') {
        hashes += 1;
        index += 1;
    }
    if bytes.get(index) != Some(&b'"') {
        return None;
    }
    index += 1;
    while let Some(byte) = bytes.get(index) {
        if *byte == b'"' {
            let mut end = index + 1;
            let mut seen = 0_usize;
            while seen < hashes && bytes.get(end) == Some(&b'#') {
                seen += 1;
                end += 1;
            }
            if seen == hashes {
                return Some(end);
            }
        }
        index += 1;
    }
    None
}

fn skip_char_or_lifetime(bytes: &[u8], quote: usize) -> usize {
    // A `'` opens a char literal only for `'<char>'` or an escape; otherwise
    // it is a lifetime label whose bytes need no special handling.
    let is_char = bytes.get(quote + 1) == Some(&b'\\') || bytes.get(quote + 2) == Some(&b'\'');
    if !is_char {
        return quote + 1;
    }
    let mut index = quote + 1;
    while let Some(byte) = bytes.get(index) {
        if *byte == b'\\' {
            index += 2;
        } else if *byte == b'\'' {
            return index + 1;
        } else {
            index += 1;
        }
    }
    index
}

fn verify_test_anchor(root: &Path, anchor: &str, scenario_id: &str) -> Result<()> {
    let (path, symbol) = anchor.rsplit_once("::").ok_or_else(|| {
        anyhow::anyhow!(
            "scenario `{scenario_id}` has malformed test anchor `{anchor}`; expected path::function"
        )
    })?;
    let source_path = root.join(path);
    let source = fs::read_to_string(&source_path)
        .with_context(|| format!("loading test anchor `{anchor}` for scenario `{scenario_id}`"))?;
    if !source_declares_function(&source, symbol) {
        bail!("scenario `{scenario_id}` anchor `{anchor}` does not name an existing function");
    }
    Ok(())
}

fn verify_anchor_at_commit(root: &Path, sha: &str, anchor: &str, scenario_id: &str) -> Result<()> {
    // #981: the anchor must exist in the claimed commit's tree, not only in
    // the working tree; a test added after the claimed commit proves nothing
    // about that commit.
    let (path, symbol) = anchor.rsplit_once("::").ok_or_else(|| {
        anyhow::anyhow!(
            "scenario `{scenario_id}` has malformed test anchor `{anchor}`; expected path::function"
        )
    })?;
    let blob_check = Command::new("git")
        .current_dir(root)
        .args(["cat-file", "-e", &format!("{sha}:{path}")])
        .output()
        .with_context(|| {
            format!("resolving scenario `{scenario_id}` anchor `{anchor}` at commit `{sha}`")
        })?;
    if !blob_check.status.success() {
        bail!(
            "scenario `{scenario_id}` anchor `{anchor}` is not present in claimed commit `{sha}`; re-verify the row and record the proving commit, do not blanket-sync | repair: cargo run -p xtask -- docs verify-scenario-ledger"
        );
    }
    let show = Command::new("git")
        .current_dir(root)
        .args(["show", &format!("{sha}:{path}")])
        .output()
        .with_context(|| {
            format!("reading scenario `{scenario_id}` anchor `{anchor}` at commit `{sha}`")
        })?;
    if !show.status.success() {
        bail!(
            "git show failed while reading scenario `{scenario_id}` anchor `{anchor}` at commit `{sha}` (exit {:?}): {}",
            show.status.code(),
            String::from_utf8_lossy(&show.stderr).trim()
        );
    }
    let claimed_source = String::from_utf8_lossy(&show.stdout).into_owned();
    if !source_declares_function(&claimed_source, symbol) {
        bail!(
            "scenario `{scenario_id}` anchor `{anchor}` names no function in claimed commit `{sha}`; re-verify the row and record the proving commit, do not blanket-sync | repair: cargo run -p xtask -- docs verify-scenario-ledger"
        );
    }
    // #981: the anchored symbol's body must be identical in the claimed
    // commit and the working tree. A retained name with changed assertions
    // proves nothing about the current proof. Unrelated edits elsewhere in
    // the file (prose, new tests) leave the row valid.
    let current_source = fs::read_to_string(root.join(path))
        .with_context(|| format!("loading test anchor `{anchor}` for scenario `{scenario_id}`"))?;
    // Line endings are checkout-dependent (LF blob vs CRLF working tree
    // on Windows); normalize before comparing anchored content.
    let bodies_match = match (
        declared_function_body(&claimed_source, symbol),
        declared_function_body(&current_source, symbol),
    ) {
        (Some(claimed), Some(current)) => {
            claimed.replace("\r\n", "\n") == current.replace("\r\n", "\n")
        }
        (None, None) => true,
        _ => false,
    };
    if !bodies_match {
        bail!(
            "scenario `{scenario_id}` anchor `{anchor}` content changed since claimed commit `{sha}`; re-verify the row and record the proving commit, do not blanket-sync | repair: cargo run -p xtask -- docs verify-scenario-ledger"
        );
    }
    Ok(())
}

#[derive(Debug, Serialize, Deserialize)]
struct ContractExitCodeInventory {
    variants: Vec<String>,
    tags: Vec<String>,
}

#[derive(Debug, Serialize, Deserialize)]
struct ContractJsonlInventory {
    schema_keys: Vec<String>,
    required_keys: Vec<String>,
    pattern_properties: Vec<String>,
    compatibility_keys: Vec<String>,
}

#[derive(Debug, Serialize, Deserialize)]
struct ContractRawCaptureInventory {
    modes: Vec<String>,
    emitted_keys: Vec<String>,
}

#[derive(Debug, Serialize, Deserialize)]
struct DeprecatedAuditReport {
    schema_version: String,
    generated_at: String,
    generated_by: String,
    items: Vec<DeprecatedApiItem>,
}

#[derive(Debug, Serialize, Deserialize)]
struct DeprecatedApiItem {
    path: String,
    symbol: String,
    kind: String,
    deprecated_since: String,
    replacement: String,
    migration_example: String,
    planned_removal: String,
    compatibility_impact: String,
    note: String,
}

#[derive(Debug, Serialize, Deserialize)]
struct SurfaceDeprecationAuditReport {
    schema_version: String,
    generated_at: String,
    generated_by: String,
    entries: Vec<SurfaceDeprecationAuditEntry>,
}

#[derive(Debug, Serialize, Deserialize)]
struct SurfaceDeprecationAuditEntry {
    surface: String,
    state: String,
    path: String,
    symbol: String,
    kind: String,
    deprecated_since: Option<String>,
    replacement: Option<String>,
    migration_example: Option<String>,
    planned_removal: Option<String>,
    compatibility_impact: Option<String>,
    note: String,
}

#[derive(Debug)]
struct DeprecatedAttribute {
    since: Option<String>,
}

#[derive(Debug)]
struct DiscoveredDeprecatedItem {
    path: String,
    symbol: String,
    kind: String,
    since: Option<String>,
}

#[derive(Debug)]
struct ContractDelta {
    category: &'static str,
    item: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum StabilityClass {
    Stable,
    Beta,
    Experimental,
    InternalDevOnly,
}

impl StabilityClass {
    fn requires_contracts(self) -> bool {
        matches!(self, Self::Beta | Self::Experimental)
    }
}

fn parse_stability_class(value: &str, context: &str) -> Result<StabilityClass> {
    match value {
        "stable" => Ok(StabilityClass::Stable),
        "beta" => Ok(StabilityClass::Beta),
        "experimental" => Ok(StabilityClass::Experimental),
        "internal-dev-only" => Ok(StabilityClass::InternalDevOnly),
        other => bail!("unknown stability class `{other}` in {context}"),
    }
}

#[derive(Debug, Deserialize)]
struct StabilityRegistry {
    schema_version: String,
    packages: Vec<StabilityPackage>,
}

#[derive(Debug, Deserialize)]
struct StabilityPackage {
    name: String,
    publish: bool,
    class: String,
    stability_statement: String,
    limitations: Vec<String>,
    graduation_criteria: Vec<String>,
    source_of_truth: Vec<String>,
    #[serde(default)]
    features: Vec<StabilityFeature>,
}

#[derive(Debug, Deserialize)]
struct StabilityFeature {
    name: String,
    class: String,
    stability_statement: String,
    limitations: Vec<String>,
    graduation_criteria: Vec<String>,
}

#[derive(Debug, Deserialize)]
struct CargoMetadata {
    workspace_members: Vec<String>,
    packages: Vec<CargoMetadataPackage>,
}

#[derive(Debug, Deserialize)]
struct CargoMetadataPackage {
    id: String,
    name: String,
    #[serde(default)]
    features: BTreeMap<String, Value>,
    #[serde(default)]
    publish: Option<Value>,
}

#[derive(Debug, Clone)]
struct WorkspacePackageInventory {
    publish: bool,
    features: BTreeSet<String>,
}

fn verify_stability_registry() -> Result<()> {
    let registry = load_stability_registry()?;
    let metadata = load_cargo_metadata()?;
    verify_stability_registry_against_metadata(&registry, &metadata)
}

fn verify_deprecation_audit() -> Result<()> {
    let audit = load_deprecation_audit_report()?;
    let discovered = collect_deprecated_api_inventory()?;

    if discovered.is_empty() {
        bail!("no deprecated API declarations were discovered in repository sources");
    }

    let mut discovered_by_key = BTreeMap::new();
    for item in discovered {
        let key = format!("{}:{}", item.path, item.symbol);
        discovered_by_key.insert(key, item);
    }

    let mut report_by_key = BTreeMap::new();
    for item in &audit.items {
        let key = format!("{}:{}", item.path, item.symbol);
        report_by_key.insert(key, item);
    }

    let mut missing: Vec<String> = discovered_by_key
        .keys()
        .filter(|key| !report_by_key.contains_key(*key))
        .cloned()
        .collect();

    if !missing.is_empty() {
        missing.sort_unstable();
        bail!(
            "deprecation audit is missing required entries: {} | authoritative-source=crates and docs/reports/deprecation-audit.json",
            missing.join(", ")
        );
    }

    let mut extra: Vec<String> = report_by_key
        .keys()
        .filter(|key| !discovered_by_key.contains_key(*key))
        .cloned()
        .collect();

    if !extra.is_empty() {
        extra.sort_unstable();
        bail!(
            "deprecation audit has stale entries: {} | authoritative-source=crates",
            extra.join(", ")
        );
    }

    for item in report_by_key.values() {
        if item.deprecated_since.trim().is_empty()
            || item.replacement.trim().is_empty()
            || item.migration_example.trim().is_empty()
            || item.planned_removal.trim().is_empty()
            || item.compatibility_impact.trim().is_empty()
            || item.note.trim().is_empty()
        {
            bail!(
                "deprecation audit entry `{}` missing required evidence fields | authoritative-source=docs/reports/deprecation-audit.json",
                item.symbol
            );
        }

        let key = format!("{}:{}", item.path, item.symbol);
        let discovered_item = discovered_by_key.get(&key).ok_or_else(|| {
            anyhow::anyhow!("deprecation audit item `{key}` missing from discovered inventory")
        })?;

        if discovered_item.kind != item.kind {
            bail!(
                "deprecation audit kind mismatch for {}: report={} discovered={}",
                item.symbol,
                item.kind,
                discovered_item.kind
            );
        }

        if item.deprecated_since
            != discovered_item
                .since
                .as_ref()
                .ok_or_else(|| {
                    anyhow::anyhow!(
                        "deprecation audit item `{}` is missing deprecated since in source",
                        item.symbol
                    )
                })?
                .as_str()
        {
            bail!(
                "deprecation audit item `{}` stale `deprecated_since`: report={} source={}",
                item.symbol,
                item.deprecated_since,
                discovered_item.since.as_deref().unwrap_or(""),
            );
        }
    }

    println!(
        "\u{2713} Deprecation audit inventory coverage verified ({} entries)",
        audit.items.len()
    );
    Ok(())
}

fn verify_surface_deprecation_audit() -> Result<()> {
    let audit = load_surface_deprecation_audit_report()?;

    if audit.entries.is_empty() {
        bail!("surface deprecation audit is empty");
    }

    let mut by_surface: BTreeMap<&str, Vec<&SurfaceDeprecationAuditEntry>> = BTreeMap::new();
    for entry in &audit.entries {
        validate_surface_deprecation_audit_entry(entry)?;

        by_surface
            .entry(entry.surface.as_str())
            .or_default()
            .push(entry);
    }

    validate_surface_deprecation_audit_output(&by_surface)?;

    println!(
        "\u{2713} Surface deprecation audit coverage verified ({} entries)",
        audit.entries.len()
    );
    Ok(())
}

fn validate_surface_deprecation_audit_entry(entry: &SurfaceDeprecationAuditEntry) -> Result<()> {
    if !SURFACE_DEPRECATION_SURFACES.contains(&entry.surface.as_str()) {
        bail!(
            "surface deprecation audit contains unknown surface `{}` in entry `{}`",
            entry.surface,
            entry.symbol
        );
    }
    if !SURFACE_DEPRECATION_STATES.contains(&entry.state.as_str()) {
        bail!(
            "surface deprecation audit has invalid state `{}` for `{}`",
            entry.state,
            entry.symbol
        );
    }

    let resolved_entry_path = resolve_workspace_file(&entry.path).ok_or_else(|| {
        anyhow::anyhow!(
            "surface deprecation audit entry `{}` references unresolved path `{}`",
            entry.symbol,
            entry.path
        )
    })?;
    if !resolved_entry_path.exists() {
        bail!(
            "surface deprecation audit entry `{}` references missing path `{}`",
            entry.symbol,
            entry.path
        );
    }

    if entry.symbol.trim().is_empty()
        || entry.kind.trim().is_empty()
        || entry.note.trim().is_empty()
    {
        bail!("surface deprecation audit entry has empty `symbol`, `kind`, or `note`");
    }

    if entry.state == "deprecated" {
        validate_surface_deprecated_entry(entry)?;
    } else if entry.deprecated_since.is_some()
        || entry.replacement.is_some()
        || entry.migration_example.is_some()
        || entry.planned_removal.is_some()
        || entry.compatibility_impact.is_some()
    {
        bail!(
            "surface deprecation audit entry `{}` has `state: none` but migration fields",
            entry.symbol
        );
    }

    Ok(())
}

fn validate_surface_deprecated_entry(entry: &SurfaceDeprecationAuditEntry) -> Result<()> {
    let required = [
        (&entry.deprecated_since, "deprecated_since"),
        (&entry.replacement, "replacement"),
        (&entry.migration_example, "migration_example"),
        (&entry.planned_removal, "planned_removal"),
        (&entry.compatibility_impact, "compatibility_impact"),
    ];
    for (value, field_name) in required {
        let Some(value) = value.as_ref().map(|value| value.trim()) else {
            bail!(
                "surface deprecation audit deprecated entry `{}` missing required field `{field_name}`",
                entry.symbol
            );
        };
        if value.is_empty() {
            bail!(
                "surface deprecation audit deprecated entry `{}` has empty required field `{field_name}`",
                entry.symbol
            );
        }
    }

    let known_output_symbols = ["__schema_id", "__raw_b64"];
    if entry.surface == "output" && !known_output_symbols.contains(&entry.symbol.as_str()) {
        bail!(
            "surface deprecation audit has unexpected deprecated output symbol `{}`",
            entry.symbol
        );
    }

    Ok(())
}

fn validate_surface_deprecation_audit_output(
    by_surface: &BTreeMap<&str, Vec<&SurfaceDeprecationAuditEntry>>,
) -> Result<()> {
    for surface in SURFACE_DEPRECATION_SURFACES {
        if !by_surface.contains_key(surface) {
            bail!(
                "surface deprecation audit missing required surface `{surface}` in {SURFACE_DEPRECATION_AUDIT_PATH}"
            );
        }
    }

    let output_entries: &[&SurfaceDeprecationAuditEntry] = by_surface
        .get("output")
        .map_or(&[], |entries| entries.as_slice());
    let has_schema_id = output_entries
        .iter()
        .any(|entry| entry.symbol == "__schema_id" && entry.state == "deprecated");
    let has_raw_b64 = output_entries
        .iter()
        .any(|entry| entry.symbol == "__raw_b64" && entry.state == "deprecated");
    if !has_schema_id || !has_raw_b64 {
        bail!(
            "surface deprecation audit output surface must include deprecated `__schema_id` and `__raw_b64`; found {:?}",
            output_entries
                .iter()
                .map(|entry| &entry.symbol)
                .collect::<Vec<_>>()
        );
    }
    Ok(())
}

fn collect_stable_contract_inventory() -> Result<StableSurfaceContractManifest> {
    let cli_source = fs::read_to_string("crates/copybook-cli/src/main.rs")
        .context("loading crates/copybook-cli/src/main.rs")?;
    let cli_reference =
        fs::read_to_string("docs/CLI_REFERENCE.md").context("loading docs/CLI_REFERENCE.md")?;
    let exit_code_source = fs::read_to_string("crates/copybook-cli/src/exit_codes.rs")
        .context("loading crates/copybook-cli/src/exit_codes.rs")?;
    let error_source = fs::read_to_string("crates/copybook-error/src/lib.rs")
        .context("loading crates/copybook-error/src/lib.rs")?;
    let raw_mode_source = fs::read_to_string("crates/copybook-codec/src/options.rs")
        .context("loading crates/copybook-codec/src/options.rs")?;
    let jsonl_schema_source = fs::read_to_string("schemas/record-format.json")
        .context("loading schemas/record-format.json")?;

    let cli_contract = ContractCliInventory {
        commands: parse_cli_command_variants(&cli_source)?,
        options: parse_cli_reference_option_contracts(&cli_reference)?,
        env_vars: parse_cli_reference_env_contracts(&cli_reference)?,
    };
    let error_contract = ContractErrorInventory {
        variants: parse_error_code_variants(&error_source)?,
    };
    let exit_code_inventory = parse_exit_code_inventory(&exit_code_source)?;
    let (schema_keys, required_keys, pattern_properties) =
        parse_jsonl_schema_inventory(&jsonl_schema_source)?;
    let raw_capture_inventory = ContractRawCaptureInventory {
        modes: parse_raw_mode_variants(&raw_mode_source)?,
        emitted_keys: parse_cli_reference_raw_keys(&cli_reference)?,
    };

    let source_revision = git_head_revision().unwrap_or_else(|_| "unknown".to_string());
    Ok(StableSurfaceContractManifest {
        schema_version: STABLE_CONTRACT_SCHEMA_VERSION.to_string(),
        generated_at: Utc::now().to_rfc3339(),
        generated_by: "cargo run -p xtask -- docs contracts generate".to_string(),
        source_revision,
        source_paths: STABLE_CONTRACT_SOURCE_PATHS
            .iter()
            .map(ToString::to_string)
            .collect(),
        cli: cli_contract,
        error: error_contract,
        exit_code: exit_code_inventory,
        jsonl: ContractJsonlInventory {
            schema_keys,
            required_keys,
            pattern_properties,
            compatibility_keys: vec!["__raw_b64".to_string(), "raw_b64".to_string()],
        },
        raw_capture: raw_capture_inventory,
    })
}

fn generate_stable_contract_manifest() -> Result<StableSurfaceContractManifest> {
    collect_stable_contract_inventory()
}

fn persist_stable_contract_manifest(manifest: &StableSurfaceContractManifest) -> Result<()> {
    let output_path = resolve_workspace_file("docs").map(|docs_dir| {
        if docs_dir.is_file() {
            docs_dir.with_file_name("contracts/stable-surface-contract.json")
        } else {
            docs_dir.join("contracts/stable-surface-contract.json")
        }
    });
    let output_path = output_path.ok_or_else(|| {
        anyhow::anyhow!("unable to resolve docs/contracts/stable-surface-contract.json location")
    })?;
    if let Some(parent) = output_path.parent() {
        fs::create_dir_all(parent).with_context(|| format!("creating {}", parent.display()))?;
    }

    let payload =
        serde_json::to_string_pretty(manifest).context("serializing stable contract manifest")?;
    fs::write(&output_path, format!("{payload}\n")).with_context(|| {
        format!(
            "writing stable contract manifest to {}",
            output_path.display()
        )
    })?;
    println!(
        "stable-contract inventory updated at {}",
        output_path.display()
    );
    Ok(())
}

fn load_stable_contract_manifest() -> Result<StableSurfaceContractManifest> {
    let manifest_path = resolve_workspace_file(STABLE_CONTRACT_MANIFEST_PATH)
        .ok_or_else(|| {
            anyhow::anyhow!(
                "unable to resolve stable contract manifest path; run `cargo run -p xtask -- docs contracts generate`"
            )
        })?;
    let source = fs::read_to_string(&manifest_path)
        .with_context(|| format!("loading {}", manifest_path.display()))?;
    serde_json::from_str(&source).context("parsing docs/contracts/stable-surface-contract.json")
}

fn diff_contracts(
    baseline: &StableSurfaceContractManifest,
    current: &StableSurfaceContractManifest,
) -> ContractDiffSet {
    let mut deltas = ContractDiffSet {
        added: Vec::new(),
        removed: Vec::new(),
    };

    let baseline_source_paths: BTreeSet<String> = baseline.source_paths.iter().cloned().collect();
    let current_paths: BTreeSet<String> = current.source_paths.iter().cloned().collect();
    classify_delta_items(
        &baseline_source_paths,
        &current_paths,
        "contract-source-path",
        &mut deltas,
    );

    classify_delta_items(
        &baseline.cli.commands.iter().cloned().collect(),
        &current.cli.commands.iter().cloned().collect(),
        "cli.command",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.cli.options.iter().cloned().collect(),
        &current.cli.options.iter().cloned().collect(),
        "cli.option",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.cli.env_vars.iter().cloned().collect(),
        &current.cli.env_vars.iter().cloned().collect(),
        "cli.env-var",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.error.variants.iter().cloned().collect(),
        &current.error.variants.iter().cloned().collect(),
        "error-code",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.exit_code.variants.iter().cloned().collect(),
        &current.exit_code.variants.iter().cloned().collect(),
        "cli.exit-code-variant",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.exit_code.tags.iter().cloned().collect(),
        &current.exit_code.tags.iter().cloned().collect(),
        "cli.exit-code-tag",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.jsonl.schema_keys.iter().cloned().collect(),
        &current.jsonl.schema_keys.iter().cloned().collect(),
        "jsonl.schema-key",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.jsonl.required_keys.iter().cloned().collect(),
        &current.jsonl.required_keys.iter().cloned().collect(),
        "jsonl.required-key",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.jsonl.pattern_properties.iter().cloned().collect(),
        &current.jsonl.pattern_properties.iter().cloned().collect(),
        "jsonl.pattern-key",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.jsonl.compatibility_keys.iter().cloned().collect(),
        &current.jsonl.compatibility_keys.iter().cloned().collect(),
        "jsonl.compat-key",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.raw_capture.modes.iter().cloned().collect(),
        &current.raw_capture.modes.iter().cloned().collect(),
        "raw.mode",
        &mut deltas,
    );
    classify_delta_items(
        &baseline.raw_capture.emitted_keys.iter().cloned().collect(),
        &current.raw_capture.emitted_keys.iter().cloned().collect(),
        "raw.key",
        &mut deltas,
    );

    deltas
}

#[derive(Debug)]
struct ContractDiffSet {
    added: Vec<ContractDelta>,
    removed: Vec<ContractDelta>,
}

fn classify_delta_items(
    baseline: &BTreeSet<String>,
    current: &BTreeSet<String>,
    category: &'static str,
    deltas: &mut ContractDiffSet,
) {
    for item in baseline.difference(current) {
        deltas.removed.push(ContractDelta {
            category,
            item: item.clone(),
        });
    }
    for item in current.difference(baseline) {
        deltas.added.push(ContractDelta {
            category,
            item: item.clone(),
        });
    }
}

fn parse_cli_reference_option_contracts(source: &str) -> Result<Vec<String>> {
    let option_re = Regex::new(r"--([a-z0-9][a-z0-9_-]*)")?;
    let mut options = BTreeSet::new();
    for capture in option_re.captures_iter(source) {
        options.insert(capture[1].replace('_', "-"));
    }
    if options.is_empty() {
        bail!("CLI reference option inventory is empty");
    }
    Ok(options.into_iter().collect())
}

fn parse_cli_reference_env_contracts(source: &str) -> Result<Vec<String>> {
    let env_re = Regex::new(r"\b(COPYBOOK_[A-Z0-9]+(?:_[A-Z0-9]+)*)\b")?;
    let mut vars = BTreeSet::new();
    for capture in env_re.captures_iter(source) {
        vars.insert(capture[1].to_string());
    }
    if vars.is_empty() {
        bail!("CLI reference environment variable inventory is empty");
    }
    Ok(vars.into_iter().collect())
}

fn parse_exit_code_inventory(source: &str) -> Result<ContractExitCodeInventory> {
    let variants = parse_exit_code_variants(source)?;
    let tags: BTreeSet<String> = variants
        .iter()
        .filter_map(|variant| match variant.as_str() {
            "Data" => Some("CBKD"),
            "Encode" => Some("CBKE"),
            "Format" => Some("CBKF"),
            "Internal" => Some("CBKI"),
            _ => None,
        })
        .map(ToString::to_string)
        .collect();

    if variants.is_empty() {
        bail!("no ExitCode variants parsed from copybook-cli/src/exit_codes.rs");
    }

    Ok(ContractExitCodeInventory {
        variants,
        tags: tags.into_iter().collect(),
    })
}

fn parse_exit_code_variants(source: &str) -> Result<Vec<String>> {
    let start_re = Regex::new(r"(?m)^pub enum ExitCode \{")?;
    let start = start_re
        .find(source)
        .ok_or_else(|| anyhow::anyhow!("could not find ExitCode enum"))?
        .end();

    let mut depth = 1i32;
    let mut end = source.len();
    for (offset, ch) in source[start..].char_indices() {
        match ch {
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 {
                    end = start + offset;
                    break;
                }
            }
            _ => {}
        }
    }

    if end <= start {
        bail!("could not parse ExitCode enum body");
    }

    let remainder = &source[start..end];
    let variant_re =
        Regex::new(r"(?m)^\s*([A-Za-z][A-Za-z0-9_]*)\s*(?:=\s*[^,]+)?\s*,?(?:\s*//.*)?$")?;
    let mut variants = BTreeSet::new();
    for capture in variant_re.captures_iter(remainder) {
        variants.insert(capture[1].to_string());
    }
    if variants.is_empty() {
        bail!("no ExitCode variants parsed");
    }

    Ok(variants.into_iter().collect())
}

fn parse_error_code_variants(source: &str) -> Result<Vec<String>> {
    let start_re = Regex::new(r"(?m)^pub enum ErrorCode \{")?;
    let start = start_re
        .find(source)
        .ok_or_else(|| anyhow::anyhow!("could not find ErrorCode enum"))?
        .end();

    let variant_re =
        Regex::new(r"^([A-Z][A-Z0-9_]*)[ \t]*(?:=[ \t]*[^,]+)?[ \t]*,[ \t]*(?://.*)?$")?;
    let variant_candidate_re = Regex::new(r"^[A-Z][A-Z0-9_]*\b")?;
    let mut lexical_state = RustLineState::default();
    let mut variants = BTreeSet::new();
    let mut found_end = false;
    for line in source[start..].lines() {
        let code = rust_code_on_line(line, &mut lexical_state);
        let line = code.trim();
        if line.starts_with('}') {
            if line == "}" {
                found_end = true;
                break;
            }
            bail!("malformed ErrorCode enum terminator `{line}`");
        }
        if let Some(capture) = variant_re.captures(line) {
            variants.insert(capture[1].to_string());
        } else if variant_candidate_re.is_match(line) {
            bail!("malformed ErrorCode variant line `{line}`");
        }
    }
    if !found_end {
        bail!("could not parse ErrorCode enum body");
    }
    if variants.is_empty() {
        bail!("no ErrorCode variants parsed");
    }
    Ok(variants.into_iter().collect())
}

#[derive(Default)]
struct RustLineState {
    block_comment_depth: usize,
    quoted: Option<char>,
    raw_string_hashes: Option<usize>,
    escaped: bool,
}

fn rust_code_on_line(line: &str, state: &mut RustLineState) -> String {
    let mut code = String::with_capacity(line.len());
    let mut chars = line.chars().peekable();
    while let Some(ch) = chars.next() {
        if let Some(hash_count) = state.raw_string_hashes {
            if ch == '"' {
                let mut lookahead = chars.clone();
                let closes = (0..hash_count).all(|_| lookahead.next() == Some('#'));
                if closes {
                    for _ in 0..hash_count {
                        let _ = chars.next();
                    }
                    state.raw_string_hashes = None;
                }
            }
            continue;
        }
        if let Some(quote) = state.quoted {
            if state.escaped {
                state.escaped = false;
            } else if ch == '\\' {
                state.escaped = true;
            } else if ch == quote {
                state.quoted = None;
            }
            continue;
        }
        if state.block_comment_depth > 0 {
            if ch == '/' && chars.peek() == Some(&'*') {
                let _ = chars.next();
                state.block_comment_depth += 1;
            } else if ch == '*' && chars.peek() == Some(&'/') {
                let _ = chars.next();
                state.block_comment_depth -= 1;
            }
            continue;
        }
        if ch == '/' && chars.peek() == Some(&'/') {
            break;
        }
        if ch == '/' && chars.peek() == Some(&'*') {
            let _ = chars.next();
            state.block_comment_depth = 1;
            continue;
        }
        if ch == 'r' {
            let mut lookahead = chars.clone();
            let mut hash_count = 0usize;
            while lookahead.peek() == Some(&'#') {
                let _ = lookahead.next();
                hash_count += 1;
            }
            if lookahead.next() == Some('"') {
                for _ in 0..=hash_count {
                    let _ = chars.next();
                }
                state.raw_string_hashes = Some(hash_count);
                continue;
            }
        }
        if matches!(ch, '\'' | '"') {
            state.quoted = Some(ch);
            state.escaped = false;
            continue;
        }
        code.push(ch);
    }
    state.escaped = false;
    code
}

fn parse_jsonl_schema_inventory(source: &str) -> Result<(Vec<String>, Vec<String>, Vec<String>)> {
    let value: Value =
        serde_json::from_str(source).context("parsing schemas/record-format.json")?;
    let properties = value
        .get("properties")
        .and_then(|value| value.as_object())
        .ok_or_else(|| anyhow::anyhow!("record-format.json missing object `properties`"))?;
    let required = value
        .get("required")
        .and_then(|value| value.as_array())
        .ok_or_else(|| anyhow::anyhow!("record-format.json missing array `required`"))?
        .iter()
        .filter_map(|entry| entry.as_str())
        .map(ToString::to_string)
        .collect();
    let pattern_properties = value
        .get("patternProperties")
        .and_then(|value| value.as_object())
        .map_or_else(Default::default, |object| {
            object.keys().map(ToString::to_string).collect()
        });

    Ok((
        properties.keys().map(ToString::to_string).collect(),
        required,
        pattern_properties,
    ))
}

fn parse_cli_reference_raw_keys(source: &str) -> Result<Vec<String>> {
    let key_re = Regex::new(r"`([^`]+raw_b64[^`]*)`")?;
    let mut keys = BTreeSet::new();
    for capture in key_re.captures_iter(source) {
        let key = capture[1].trim();
        if key.contains("raw_b64") && !key.contains('`') {
            keys.insert(key.to_string());
        }
    }

    if keys.is_empty() {
        bail!("no raw-capture keys found in docs/CLI_REFERENCE.md");
    }

    Ok(keys.into_iter().collect())
}

fn parse_raw_mode_variants(source: &str) -> Result<Vec<String>> {
    let start_re = Regex::new(r"(?m)^pub enum RawMode \{")?;
    let start = start_re
        .find(source)
        .ok_or_else(|| anyhow::anyhow!("could not find RawMode enum"))?
        .end();

    let mut depth = 1i32;
    let mut end = source.len();
    for (offset, ch) in source[start..].char_indices() {
        match ch {
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 {
                    end = start + offset;
                    break;
                }
            }
            _ => {}
        }
    }
    if end <= start {
        bail!("could not parse RawMode enum body");
    }

    let body = &source[start..end];
    let variant_re = Regex::new(r"(?m)^\s*([A-Z][A-Za-z0-9_]*)\s*(?:,|$)")?;
    let mut variants = BTreeSet::new();
    for capture in variant_re.captures_iter(body) {
        let variant = capture[1].to_string();
        if variant == "Off" || variant == "Record" || variant == "Field" || variant == "RecordRDW" {
            variants.insert(variant);
        }
    }

    if variants.is_empty() {
        bail!("no RawMode variants parsed");
    }

    Ok(variants.into_iter().collect())
}

fn git_head_revision() -> Result<String> {
    let output = Command::new("git")
        .args(["rev-parse", "HEAD"])
        .output()
        .context("failed to run `git rev-parse HEAD`")?;
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        bail!("git rev-parse HEAD failed: {stderr}");
    }
    Ok(String::from_utf8(output.stdout)
        .context("git rev-parse HEAD output was not UTF-8")?
        .trim()
        .to_string())
}

fn load_stability_registry() -> Result<StabilityRegistry> {
    let registry_path = resolve_workspace_file(STABILITY_REGISTRY_PATH)
        .ok_or_else(|| anyhow::anyhow!("loading docs/stability/surface-registry.json"))?;
    let source = fs::read_to_string(&registry_path)
        .with_context(|| format!("loading {}", registry_path.display()))?;
    let registry: StabilityRegistry =
        serde_json::from_str(&source).context("parsing docs/stability/surface-registry.json")?;
    Ok(registry)
}

fn load_cargo_metadata() -> Result<CargoMetadata> {
    let output = Command::new("cargo")
        .args(["metadata", "--format-version", "1", "--no-deps", "--locked"])
        .output()
        .context("failed to execute cargo metadata")?;
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        bail!("cargo metadata failed:\n{stderr}");
    }
    let metadata_text =
        String::from_utf8(output.stdout).context("cargo metadata output not valid UTF-8")?;
    let metadata: CargoMetadata =
        serde_json::from_str(&metadata_text).context("failed to parse cargo metadata output")?;
    Ok(metadata)
}

fn verify_stability_registry_against_metadata(
    registry: &StabilityRegistry,
    metadata: &CargoMetadata,
) -> Result<()> {
    if registry.schema_version != STABILITY_SCHEMA_VERSION {
        bail!(
            "stability schema version mismatch: expected {STABILITY_SCHEMA_VERSION}, found {}",
            registry.schema_version
        );
    }

    let workspace = collect_workspace_packages(metadata);
    if workspace.is_empty() {
        bail!("no workspace packages found for stability registry validation");
    }

    let registry_by_name = index_registry_packages(registry)?;
    ensure_package_coverage(&workspace, &registry_by_name)?;

    for (package_name, package_inventory) in workspace {
        let entry = registry_by_name.get(&package_name).context(format!(
            "missing stability entry for package {package_name}"
        ))?;
        verify_stability_package_entry(entry, package_name.as_str(), &package_inventory)?;
    }

    Ok(())
}

fn index_registry_packages(
    registry: &StabilityRegistry,
) -> Result<BTreeMap<String, &StabilityPackage>> {
    let mut registry_by_name = BTreeMap::new();

    for package in &registry.packages {
        if registry_by_name
            .insert(package.name.clone(), package)
            .is_some()
        {
            bail!(
                "stability registry duplicate package entry: {}",
                package.name
            );
        }
    }

    Ok(registry_by_name)
}

fn ensure_package_coverage(
    workspace: &BTreeMap<String, WorkspacePackageInventory>,
    registry_by_name: &BTreeMap<String, &StabilityPackage>,
) -> Result<()> {
    let workspace_names: BTreeSet<String> = workspace.keys().cloned().collect();
    let registry_names: BTreeSet<String> = registry_by_name.keys().cloned().collect();
    let missing_from_registry = workspace_names
        .difference(&registry_names)
        .collect::<Vec<_>>();
    let extra_in_registry = registry_names
        .difference(&workspace_names)
        .collect::<Vec<_>>();

    if !missing_from_registry.is_empty() {
        bail!("stability registry missing packages: {missing_from_registry:?}");
    }
    if !extra_in_registry.is_empty() {
        bail!("stability registry has unknown packages: {extra_in_registry:?}");
    }

    Ok(())
}

fn verify_stability_package_entry(
    entry: &StabilityPackage,
    package_name: &str,
    package_inventory: &WorkspacePackageInventory,
) -> Result<()> {
    let context = format!("package `{package_name}`");

    if entry.publish != package_inventory.publish {
        bail!(
            "stability registry publish mismatch for `{package_name}`: registry={}, metadata={}",
            entry.publish,
            package_inventory.publish
        );
    }

    let class = parse_stability_class(&entry.class, &context)?;
    validate_stability_entry(
        &context,
        class,
        &entry.stability_statement,
        &entry.limitations,
        &entry.graduation_criteria,
    )?;

    if entry.source_of_truth.is_empty() {
        bail!("{context} missing source_of_truth");
    }
    for doc in &entry.source_of_truth {
        if resolve_source_of_truth_path(doc).is_none() {
            bail!("{context} references missing source-of-truth path `{doc}`");
        }
    }

    let mut feature_names = BTreeSet::new();
    for feature in &entry.features {
        if !feature_names.insert(feature.name.clone()) {
            bail!("{context} has duplicate feature entry: {}", feature.name);
        }
        if !package_inventory.features.contains(&feature.name) {
            bail!(
                "{context} has stability entry for unknown feature `{}`",
                feature.name
            );
        }

        let feature_context = format!("{context} feature `{}`", feature.name);
        let feature_class = parse_stability_class(&feature.class, &feature_context)?;
        validate_stability_entry(
            &feature_context,
            feature_class,
            &feature.stability_statement,
            &feature.limitations,
            &feature.graduation_criteria,
        )?;
    }

    verify_feature_coverage(&context, &package_inventory.features, &feature_names)?;
    Ok(())
}

fn verify_feature_coverage(
    context: &str,
    package_features: &BTreeSet<String>,
    registry_features: &BTreeSet<String>,
) -> Result<()> {
    let missing_features = package_features
        .difference(registry_features)
        .collect::<Vec<_>>();
    if !missing_features.is_empty() {
        bail!("{context} missing feature-level registry rows for {missing_features:?}");
    }

    Ok(())
}

fn resolve_workspace_file(doc: &str) -> Option<std::path::PathBuf> {
    let relative = Path::new(doc);
    if relative.exists() {
        return Some(relative.to_path_buf());
    }

    let mut current = workspace_root();
    while let Some(parent) = current.parent() {
        if current.join(relative).exists() {
            return Some(current.join(relative));
        }
        current = parent.to_path_buf();
    }

    None
}

fn resolve_source_of_truth_path(doc: &str) -> Option<std::path::PathBuf> {
    resolve_workspace_file(doc)
}

fn collect_workspace_packages(
    metadata: &CargoMetadata,
) -> BTreeMap<String, WorkspacePackageInventory> {
    let members: BTreeSet<&str> = metadata
        .workspace_members
        .iter()
        .map(String::as_str)
        .collect();
    let mut packages = BTreeMap::new();

    for package in metadata
        .packages
        .iter()
        .filter(|pkg| members.contains(package_id_as_str(pkg)))
    {
        let mut features = BTreeSet::new();
        for feature_name in package.features.keys() {
            if feature_name != "default" {
                features.insert(feature_name.clone());
            }
        }

        packages.insert(
            package.name.clone(),
            WorkspacePackageInventory {
                publish: is_publishable_package(package.publish.as_ref()),
                features,
            },
        );
    }

    packages
}

fn package_id_as_str(package: &CargoMetadataPackage) -> &str {
    package.id.as_str()
}

fn is_publishable_package(publish: Option<&Value>) -> bool {
    match publish {
        Some(Value::Bool(false)) => false,
        Some(Value::Array(values)) => !values.is_empty(),
        Some(_) | None => true,
    }
}

fn validate_stability_entry(
    context: &str,
    class: StabilityClass,
    statement: &str,
    limitations: &[String],
    graduation: &[String],
) -> Result<()> {
    let normalized_statement = statement.trim();
    if normalized_statement.is_empty() || is_placeholder_text(normalized_statement) {
        bail!("{context} has missing stability_statement");
    }

    if class.requires_contracts() {
        if limitations.is_empty() {
            bail!("{context} needs explicit stability limitations (beta/experimental)");
        }
        if graduation.is_empty() {
            bail!("{context} needs explicit graduation criteria (beta/experimental)");
        }
    }

    for limit in limitations {
        let value = limit.trim();
        if value.is_empty() || is_placeholder_text(value) {
            bail!("{context} has invalid stability limitation placeholder");
        }
    }
    for criterion in graduation {
        let value = criterion.trim();
        if value.is_empty() || is_placeholder_text(value) {
            bail!("{context} has invalid graduation criteria placeholder");
        }
    }

    Ok(())
}

fn is_placeholder_text(value: &str) -> bool {
    let normalized = value.trim().to_ascii_lowercase();
    STABILITY_MANUAL_REVIEW_PLACEHOLDERS
        .iter()
        .any(|placeholder| normalized == *placeholder)
}

fn verify_workspace_version_and_msrv() -> Result<()> {
    let workspace = cargo_workspace_toml()?;
    let version = workspace_version(&workspace)?;
    let msrv = workspace_msrv(&workspace)?;

    let readme = fs::read_to_string("README.md").context("loading README.md")?;
    let roadmap = fs::read_to_string("docs/ROADMAP.md").context("loading docs/ROADMAP.md")?;

    let expected_version_token = format!("Engineering Preview (v{version})");
    if !readme.contains(&expected_version_token) {
        bail!(
            "workspace version source-of-truth mismatch: expected {expected_version_token} in README.md | authoritative-source=README.md"
        );
    }

    let msrv_token = format!("MSRV-{msrv}");
    if !readme.contains(&msrv_token) {
        bail!(
            "MSRV source-of-truth mismatch: expected {msrv_token} in README.md | authoritative-source=README.md"
        );
    }

    if !roadmap.contains(&expected_version_token) {
        bail!(
            "workspace version source-of-truth mismatch: expected {expected_version_token} in docs/ROADMAP.md | authoritative-source=docs/ROADMAP.md"
        );
    }

    Ok(())
}

fn verify_facade_invariants() -> Result<()> {
    let lib_module_set = collect_copybook_facade_modules()?;
    let dep_module_set = collect_copybook_dependency_modules()?;
    let readme_module_set = collect_copybook_readme_modules()?;

    // The `framing` grouping module forwards directly to its true owners
    // without a dedicated `copybook-framing` dependency, while the
    // `copybook-fixed` and `copybook-rdw` dependencies are served through
    // the nested `framing::{fixed, rdw}` children rather than top-level
    // modules. The 0.6 flat compatibility aliases were removed in 0.7.
    verify_facade_module_dependency_invariant(
        &lib_module_set,
        &dep_module_set,
        &["framing"],
        &["fixed", "rdw"],
        &["overflow", "utils"],
    )?;

    let (readme_only, lib_readme_only) = symmetric_diff(&readme_module_set, &lib_module_set);
    if !(readme_only.is_empty() && lib_readme_only.is_empty()) {
        bail!(
            "copybook README module inventory mismatch: readme-only={readme_only:?} lib-only={lib_readme_only:?} | authoritative-source=crates/copybook/README.md and crates/copybook/src/lib.rs"
        );
    }

    Ok(())
}

fn verify_facade_module_dependency_invariant(
    lib_module_set: &BTreeSet<String>,
    dep_module_set: &BTreeSet<String>,
    aliases: &[&str],
    nested: &[&str],
    retired: &[&str],
) -> Result<()> {
    // Retired 0.5 paths must stay out of the facade; restoring one fails
    // the gate instead of silently reviving a retired ownership edge.
    let restored: Vec<&str> = retired
        .iter()
        .filter(|name| lib_module_set.contains(**name))
        .copied()
        .collect();
    if !restored.is_empty() {
        bail!(
            "copybook facade restores retired modules: {restored:?} | authoritative-source=crates/copybook/src/lib.rs"
        );
    }
    let mut dependency_modules = lib_module_set.clone();
    for alias in aliases {
        if !dep_module_set.contains(*alias) {
            dependency_modules.remove(*alias);
        }
    }
    // Dependencies served through nested facade modules (rather than a
    // top-level module of the same name) count as present.
    for module in nested {
        if dep_module_set.contains(*module) {
            dependency_modules.insert((*module).to_string());
        }
    }
    let (lib_only, dep_only) = symmetric_diff(&dependency_modules, dep_module_set);
    if !(lib_only.is_empty() && dep_only.is_empty()) {
        bail!(
            "copybook facade modules mismatch dependency list: lib-only={lib_only:?} dep-only={dep_only:?} | authoritative-source=crates/copybook/src/lib.rs and crates/copybook/Cargo.toml"
        );
    }
    Ok(())
}

fn verify_copybook_rs_redirect_invariant() -> Result<()> {
    let content = fs::read_to_string("crates/copybook-rs/src/lib.rs")
        .context("loading crates/copybook-rs/src/lib.rs")?;

    if !content.contains("pub use copybook::*;") {
        bail!(
            "copybook-rs redirect invariant broken: crates/copybook-rs/src/lib.rs must include `pub use copybook::*;` | authoritative-source=crates/copybook-rs/src/lib.rs"
        );
    }

    let module_decl_re = Regex::new(r"(?m)^\s*pub\s+mod\s+")?;
    if module_decl_re.is_match(&content) {
        bail!(
            "copybook-rs should remain a redirect-only crate. Found additional `pub mod` items in crates/copybook-rs/src/lib.rs | authoritative-source=crates/copybook-rs/src/lib.rs"
        );
    }

    Ok(())
}

fn verify_test_status_if_present() -> Result<()> {
    let _junit_path = junit_xml_path()?;
    verify()?;
    Ok(())
}

fn verify_error_code_inventory() -> Result<()> {
    let error_code_source = fs::read_to_string("crates/copybook-error/src/lib.rs")
        .context("loading crates/copybook-error/src/lib.rs")?;
    let docs_source = fs::read_to_string("docs/reference/ERROR_CODES.md")
        .context("loading docs/reference/ERROR_CODES.md")?;

    let source_count = parse_error_code_variant_count(&error_code_source)?;
    let doc_count = parse_error_index_count(&docs_source)?;

    if source_count != doc_count {
        bail!(
            "stable error-code count drift: source={source_count} docs={doc_count}. authoritative-source=crates/copybook-error/src/lib.rs and docs/reference/ERROR_CODES.md"
        );
    }

    Ok(())
}

const STABLE_ERROR_REGISTRY_PATH: &str = "docs/evidence/stable-errors.toml";

#[derive(Debug, Deserialize)]
struct StableErrorRegistry {
    schema_version: u32,
    scope: String,
    errors: Vec<StableErrorEntry>,
}

#[derive(Debug, Deserialize)]
struct StableErrorEntry {
    code: String,
    stability_class: String,
    evidence_status: String,
    direct_test: Option<String>,
    #[serde(default)]
    reason: Option<String>,
}

fn verify_stable_error_registry() -> Result<()> {
    let root = workspace_root();
    let path = root.join(STABLE_ERROR_REGISTRY_PATH);
    let source = fs::read_to_string(&path)
        .with_context(|| format!("loading stable error registry {}", path.display()))?;
    let registry: StableErrorRegistry =
        toml::from_str(&source).with_context(|| format!("parsing {}", path.display()))?;
    if registry.schema_version != 1 {
        bail!(
            "unsupported stable error registry schema version {}",
            registry.schema_version
        );
    }
    if registry.scope != "stable-errors" {
        bail!(
            "unexpected stable error registry scope `{}`",
            registry.scope
        );
    }

    let error_source = fs::read_to_string(root.join("crates/copybook-error/src/lib.rs"))
        .context("loading crates/copybook-error/src/lib.rs")?;
    let expected: BTreeSet<String> = parse_error_code_variants(&error_source)?
        .into_iter()
        .collect();
    validate_stable_error_registry(&registry, &expected)?;
    verify_stable_error_anchors(&root, &registry)?;
    println!(
        "stable error registry verified: {} codes ({} direct, {} not_emitted, {} pending)",
        registry.errors.len(),
        registry
            .errors
            .iter()
            .filter(|entry| entry.evidence_status == "direct")
            .count(),
        registry
            .errors
            .iter()
            .filter(|entry| entry.evidence_status == "not_emitted")
            .count(),
        registry
            .errors
            .iter()
            .filter(|entry| entry.evidence_status == "pending")
            .count()
    );
    Ok(())
}

fn validate_stable_error_registry(
    registry: &StableErrorRegistry,
    expected: &BTreeSet<String>,
) -> Result<()> {
    let mut seen = BTreeSet::new();
    for entry in &registry.errors {
        if !seen.insert(entry.code.clone()) {
            bail!("duplicate stable error registry entry `{}`", entry.code);
        }
        if !expected.contains(&entry.code) {
            bail!(
                "stable error registry references unknown code `{}`",
                entry.code
            );
        }
        if !matches!(entry.stability_class.as_str(), "stable" | "reserved") {
            bail!(
                "stable error registry entry `{}` has invalid stability class `{}`",
                entry.code,
                entry.stability_class
            );
        }
        if !matches!(
            entry.evidence_status.as_str(),
            "pending" | "direct" | "not_emitted"
        ) {
            bail!(
                "stable error registry entry `{}` has invalid evidence status `{}`",
                entry.code,
                entry.evidence_status
            );
        }
        let reserved = matches!(
            entry.code.as_str(),
            "CBKD431_FLOAT_NAN" | "CBKD432_FLOAT_INFINITY"
        );
        if reserved != (entry.stability_class == "reserved") {
            bail!(
                "stable error registry entry `{}` disagrees with the reserved-code policy",
                entry.code
            );
        }
        if reserved && entry.evidence_status == "direct" {
            bail!(
                "reserved error `{}` cannot claim direct evidence",
                entry.code
            );
        }
        if entry.evidence_status == "pending" && entry.direct_test.is_some() {
            bail!(
                "pending error `{}` cannot claim a direct test anchor",
                entry.code
            );
        }
        if entry.evidence_status == "direct" && entry.direct_test.is_none() {
            bail!("direct error `{}` is missing a test anchor", entry.code);
        }
        if entry.evidence_status == "not_emitted" && entry.direct_test.is_some() {
            bail!(
                "not_emitted error `{}` cannot claim a direct test anchor",
                entry.code
            );
        }
        let reason_present = entry
            .reason
            .as_deref()
            .is_some_and(|value| !value.trim().is_empty());
        if entry.evidence_status == "not_emitted" && !reason_present {
            bail!(
                "not_emitted error `{}` needs a reason explaining why no product path emits it",
                entry.code
            );
        }
        if entry.evidence_status != "not_emitted" && entry.reason.is_some() {
            bail!(
                "stable error registry entry `{}` carries a reason but is not not_emitted",
                entry.code
            );
        }
    }
    if &seen != expected {
        let missing: BTreeSet<_> = expected.difference(&seen).collect();
        let extra: BTreeSet<_> = seen.difference(expected).collect();
        bail!(
            "stable error registry coverage drift: missing={missing:?} unknown={extra:?} | authoritative-source=crates/copybook-error/src/lib.rs and {STABLE_ERROR_REGISTRY_PATH}"
        );
    }
    Ok(())
}

fn verify_stable_error_anchors(root: &Path, registry: &StableErrorRegistry) -> Result<()> {
    for entry in &registry.errors {
        if let Some(anchor) = &entry.direct_test {
            verify_test_anchor(root, anchor, &entry.code)?;
        }
    }
    Ok(())
}

// ---------------------------------------------------------------------------
// Explain knowledge projection (#552): generated operator table for
// `copybook explain`.
// ---------------------------------------------------------------------------

/// Authoritative operator knowledge source: per-code description, severity,
/// context, and resolution.
const EXPLAIN_KNOWLEDGE_SOURCE: &str = "docs/reference/ERROR_CODES.md";

/// Generated projection path, relative to the workspace root. The file is
/// compiled into `copybook-error`, so runtime explanation performs no
/// repository-file I/O and registry-only installs work without `docs/`.
const EXPLAIN_KNOWLEDGE_PATH: &str = "crates/copybook-error/src/explain.rs";

/// One parsed operator knowledge row.
struct ExplainRow {
    code: String,
    severity: String,
    description: String,
    context: String,
    resolution: String,
}

pub(crate) fn sync_explain_knowledge_command() -> Result<()> {
    let root = workspace_root();
    let rendered = render_explain_knowledge(&root)?;
    let path = root.join(EXPLAIN_KNOWLEDGE_PATH);
    fs::write(&path, rendered)
        .with_context(|| format!("writing explain knowledge {}", path.display()))?;
    println!("explain knowledge synced: {EXPLAIN_KNOWLEDGE_PATH}");
    Ok(())
}

fn verify_explain_knowledge() -> Result<()> {
    let root = workspace_root();
    let expected = render_explain_knowledge(&root)?;
    let path = root.join(EXPLAIN_KNOWLEDGE_PATH);
    let actual = fs::read_to_string(&path)
        .with_context(|| format!("loading explain knowledge {}", path.display()))?;
    if actual != expected {
        bail!(
            "explain knowledge is stale: `{EXPLAIN_KNOWLEDGE_PATH}` does not match `{EXPLAIN_KNOWLEDGE_SOURCE}` | run `cargo run -p xtask -- explain sync-knowledge`"
        );
    }
    println!(
        "explain knowledge verified: {} codes",
        expected.matches("        code: ").count()
    );
    Ok(())
}

/// Render the generated explain module from the error-code reference.
/// Coverage is closed against the `ErrorCode` enum: a documented code with
/// no variant, or a variant with no documented row, fails loudly so the
/// operator table can never silently drift from the taxonomy.
fn render_explain_knowledge(root: &Path) -> Result<String> {
    let source = fs::read_to_string(root.join(EXPLAIN_KNOWLEDGE_SOURCE))
        .with_context(|| format!("loading {EXPLAIN_KNOWLEDGE_SOURCE}"))?;
    let mut rows = parse_explain_knowledge(&source)?;
    let error_source = fs::read_to_string(root.join("crates/copybook-error/src/lib.rs"))
        .context("loading crates/copybook-error/src/lib.rs")?;
    let expected: BTreeSet<String> = parse_error_code_variants(&error_source)?
        .into_iter()
        .collect();
    let documented: BTreeSet<String> = rows.iter().map(|row| row.code.clone()).collect();
    if documented != expected {
        let missing: BTreeSet<_> = expected.difference(&documented).collect();
        let extra: BTreeSet<_> = documented.difference(&expected).collect();
        bail!(
            "explain knowledge coverage drift: missing={missing:?} unknown={extra:?} | authoritative-source=crates/copybook-error/src/lib.rs and {EXPLAIN_KNOWLEDGE_SOURCE}"
        );
    }
    rows.sort_by(|left, right| left.code.cmp(&right.code));
    let mut out = String::new();
    out.push_str(
        "// SPDX-License-Identifier: AGPL-3.0-or-later\n\
         //! Operator knowledge for `copybook explain`.\n\
         //!\n\
         //! DO NOT EDIT. Source: `docs/reference/ERROR_CODES.md`.\n\
         //! Regenerate: `cargo run -p xtask -- explain sync-knowledge`.\n\
         //! Freshness is enforced by `docs verify-all` (`explain-knowledge`).\n\
         \n\
         /// One operator knowledge row: what a stable error means and how to fix it.\n\
         pub struct Explanation {\n\
         \x20   /// Full stable error identity (e.g. `CBKE501_JSON_TYPE_MISMATCH`).\n\
         \x20   pub code: &'static str,\n\
         \x20   /// Severity verbatim from the error-code reference.\n\
         \x20   pub severity: &'static str,\n\
         \x20   /// What the error means, verbatim from the reference.\n\
         \x20   pub description: &'static str,\n\
         \x20   /// Diagnostic context the error carries, verbatim.\n\
         \x20   pub context: &'static str,\n\
         \x20   /// Operator remediation, verbatim from the reference.\n\
         \x20   pub resolution: &'static str,\n\
         }\n\
         \n\
         /// Full operator knowledge, sorted by code for determinism.\n\
         pub const EXPLANATIONS: &[Explanation] = &[\n",
    );
    for row in &rows {
        use std::fmt::Write as _;
        let _ = writeln!(out, "    Explanation {{");
        let _ = writeln!(out, "        code: {},", quoted(&row.code));
        let _ = writeln!(out, "        severity: {},", quoted(&row.severity));
        let _ = writeln!(out, "        description: {},", quoted(&row.description));
        let _ = writeln!(out, "        context: {},", quoted(&row.context));
        let _ = writeln!(out, "        resolution: {},", quoted(&row.resolution));
        let _ = writeln!(out, "    }},");
    }
    out.push_str("];\n");
    out.push_str(
        "\n\
         /// Look up operator knowledge by full code (`CBKE501_JSON_TYPE_MISMATCH`)\n\
         /// or short code (`CBKE501`). Returns `None` for unknown identities.\n\
         #[inline]\n\
         #[must_use]\n\
         pub fn explanation_for(code: &str) -> Option<&'static Explanation> {\n\
         \x20   let upper = code.trim().to_ascii_uppercase();\n\
         \x20   let short = upper.split('_').next().unwrap_or(&upper);\n\
         \x20   EXPLANATIONS\n\
         \x20       .iter()\n\
         \x20       .find(|row| row.code == upper || row.code.split('_').next().unwrap_or(row.code) == short)\n\
         }\n",
    );
    Ok(out)
}

/// Parse operator knowledge rows from the error-code reference. Every
/// `#### CODE` section must carry single-line Description, Severity,
/// Context, and Resolution fields; anything else fails loudly.
fn parse_explain_knowledge(source: &str) -> Result<Vec<ExplainRow>> {
    let heading_re = Regex::new(r"(?m)^#### ([A-Z][A-Z0-9_]*)\s*$")?;
    let mut rows = Vec::new();
    // Collect section bodies between `#### CODE` headings. Fenced example
    // blocks are kept in the body: field lookup stops at the first fence,
    // so operator fields can never come from examples.
    let mut sections: Vec<(String, String)> = Vec::new();
    let mut current: Option<(String, Vec<String>)> = None;
    for line in source.lines() {
        if let Some(capture) = heading_re.captures(line) {
            if let Some((code, body)) = current.take() {
                sections.push((code, body.join("\n")));
            }
            current = Some((capture[1].to_string(), Vec::new()));
        } else if let Some((_, body)) = current.as_mut() {
            body.push(line.to_string());
        }
    }
    if let Some((code, body)) = current.take() {
        sections.push((code, body.join("\n")));
    }
    for (code, body) in sections {
        if !code.starts_with("CBK") {
            continue;
        }
        let field = |name: &str| -> Result<String> {
            let prefix = format!("**{name}**:");
            for line in body.lines() {
                if line.trim_start().starts_with("```") {
                    break;
                }
                let trimmed = line.trim();
                if let Some(value) = trimmed.strip_prefix(&prefix) {
                    let value = value.trim();
                    if value.is_empty() {
                        bail!("explain knowledge entry `{code}` has an empty {name}");
                    }
                    return Ok(value.to_string());
                }
            }
            bail!("explain knowledge entry `{code}` is missing {name}");
        };
        rows.push(ExplainRow {
            code: code.clone(),
            severity: field("Severity")?,
            description: field("Description")?,
            context: field("Context")?,
            resolution: field("Resolution")?,
        });
    }
    if rows.is_empty() {
        bail!("no explain knowledge rows parsed from {EXPLAIN_KNOWLEDGE_SOURCE}");
    }
    Ok(rows)
}

const SCENARIO_LEDGER_PATH: &str = "docs/evidence/scenario-ledger.toml";
const SCENARIO_LEDGER_LAYERS: [&str; 7] = [
    "parse",
    "layout",
    "decode",
    "encode",
    "round_trip",
    "negative",
    "cli",
];

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct ScenarioLedger {
    schema_version: u32,
    scope: String,
    scenarios: Vec<ScenarioRow>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct ScenarioRow {
    scenario_id: String,
    feature_identity: String,
    support_status: String,
    stability_class: String,
    required_evidence_layers: Vec<String>,
    parse_evidence: Vec<EvidenceAnchor>,
    layout_evidence: Vec<EvidenceAnchor>,
    decode_evidence: Vec<EvidenceAnchor>,
    encode_evidence: Vec<EvidenceAnchor>,
    round_trip_evidence: Vec<EvidenceAnchor>,
    negative_or_rejection_evidence: Vec<EvidenceAnchor>,
    cli_evidence: Vec<EvidenceAnchor>,
    fixed_rdw_vb_applicability: Vec<String>,
    codepage_applicability: Vec<String>,
    worker_applicability: String,
    stable_error_or_rejection_identity: String,
    known_limitations_or_remediation: String,
    shared_evidence_relationships: Vec<String>,
    last_verified_full_sha: String,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct EvidenceAnchor {
    #[serde(default, rename = "ref")]
    reference: Option<String>,
    kind: String,
    #[serde(default)]
    reason: Option<String>,
}

impl EvidenceAnchor {
    fn direct_refs(&self) -> Option<&str> {
        if self.kind == "direct" {
            self.reference.as_deref()
        } else {
            None
        }
    }
}

fn scenario_layer<'a>(row: &'a ScenarioRow, layer: &str) -> &'a [EvidenceAnchor] {
    match layer {
        "parse" => &row.parse_evidence,
        "layout" => &row.layout_evidence,
        "decode" => &row.decode_evidence,
        "encode" => &row.encode_evidence,
        "round_trip" => &row.round_trip_evidence,
        "negative" => &row.negative_or_rejection_evidence,
        "cli" => &row.cli_evidence,
        _ => &[],
    }
}

fn load_scenario_ledger(path: &Path) -> Result<ScenarioLedger> {
    let source = fs::read_to_string(path)
        .with_context(|| format!("loading scenario ledger {}", path.display()))?;
    toml::from_str(&source).with_context(|| format!("parsing {}", path.display()))
}

// ---------------------------------------------------------------------------
// Advise ledger projection (#978): generated, compiled-in scenario authority.
// ---------------------------------------------------------------------------

/// Generated projection path, relative to the workspace root. The file is
/// compiled into `copybook-support-matrix`, so runtime analysis performs no
/// repository-file I/O and registry-only installs work without `docs/`.
const ADVISE_PROJECTION_PATH: &str = "crates/copybook-support-matrix/src/ledger_projection.rs";

/// Evidence-string bound mirrored from the advise domain (`MAX_SUGGESTION_CHARS`).
/// A longer ledger ref fails generation loudly instead of truncating proof.
const ADVISE_PROJECTION_MAX_REF_CHARS: usize = 512;

fn verify_advise_projection() -> Result<()> {
    let root = workspace_root();
    let expected = render_advise_projection(&root)?;
    let path = root.join(ADVISE_PROJECTION_PATH);
    let actual = fs::read_to_string(&path)
        .with_context(|| format!("loading advise ledger projection {}", path.display()))?;
    if actual != expected {
        bail!(
            "advise ledger projection is stale: `{ADVISE_PROJECTION_PATH}` does not match `{SCENARIO_LEDGER_PATH}` | run `cargo run -p xtask -- advise sync-projection`"
        );
    }
    println!(
        "advise ledger projection verified: {} rows",
        expected.matches("    LedgerProjection {\n").count()
    );
    Ok(())
}

/// Render the projection module from the scenario ledger. Every mapping is
/// closed: an unknown status, layer, or over-long ref fails loudly so
/// unverified rows can never silently enter the compiled authority.
fn render_advise_projection(root: &Path) -> Result<String> {
    let ledger = load_scenario_ledger(&root.join(SCENARIO_LEDGER_PATH))?;
    let mut out = String::new();
    out.push_str(
        "// SPDX-License-Identifier: AGPL-3.0-or-later\n\
         //! Generated scenario authority for `support --advise` (#978).\n\
         //!\n\
         //! DO NOT EDIT. Source: `docs/evidence/scenario-ledger.toml`.\n\
         //! Regenerate: `cargo run -p xtask -- advise sync-projection`.\n\
         //! Freshness is enforced by `docs verify-all` (`advise-projection`).\n\
         //! Compiled in: no runtime file I/O, registry-install safe.\n\
         \n\
         use crate::advise::{AffectedLayer, AssessmentStatus};\n\
         \n\
         /// One scenario authority row: applicability, outcome, and proof.\n\
         /// `layers` carries only schema-renderable layers; `negative`-layer\n\
         /// proof still rides in `evidence`.\n\
         pub struct LedgerProjection {\n\
         \x20   /// Ledger scenario ID.\n\
         \x20   pub id: &'static str,\n\
         \x20   /// Record formats this row evidences (`fixed`, `rdw`, `vb` subset).\n\
         \x20   pub formats: &'static [&'static str],\n\
         \x20   /// Codepages this row evidences (`all` or an explicit subset).\n\
         \x20   pub codepages: &'static [&'static str],\n\
         \x20   /// Row outcome mapped from the ledger support status.\n\
         \x20   pub status: AssessmentStatus,\n\
         \x20   /// Row stability class verbatim (`stable`, `beta`).\n\
         \x20   pub stability: &'static str,\n\
         \x20   /// Renderable affected layers in ledger order.\n\
         \x20   pub layers: &'static [AffectedLayer],\n\
         \x20   /// Direct evidence refs (`path::test`) in ledger layer order.\n\
         \x20   pub evidence: &'static [&'static str],\n\
         \x20   /// Row limitations/remediation verbatim (empty when none stated).\n\
         \x20   pub limitations: &'static str,\n\
         }\n\
         \n\
         /// Full ledger authority, sorted by scenario ID for determinism.\n\
         pub const LEDGER_PROJECTION: &[LedgerProjection] = &[\n",
    );
    let mut rows: Vec<&ScenarioRow> = ledger.scenarios.iter().collect();
    rows.sort_by(|left, right| left.scenario_id.cmp(&right.scenario_id));
    for row in rows {
        write_projection_row(&mut out, row)?;
    }
    out.push_str("];\n");
    out.push_str(
        "\n\
         /// Look up one scenario authority row by ledger ID.\n\
         #[must_use]\n\
         #[inline]\n\
         pub fn projection_for(id: &str) -> Option<&'static LedgerProjection> {\n\
         \x20   LEDGER_PROJECTION.iter().find(|row| row.id == id)\n\
         }\n",
    );
    Ok(out)
}

/// Render one projection row. `write!` results are discarded: the buffer is
/// in-memory and infallible, and `let _ =` is clippy's sanctioned pattern
/// for that case.
fn write_projection_row(out: &mut String, row: &ScenarioRow) -> Result<()> {
    use std::fmt::Write as _;
    let status = projection_status(row)?;
    let layer_items = projection_layers(row)?;
    let evidence_items = projection_evidence(row)?;
    let formats: Vec<String> = row
        .fixed_rdw_vb_applicability
        .iter()
        .map(|value| quoted(value))
        .collect();
    let codepages: Vec<String> = row
        .codepage_applicability
        .iter()
        .map(|value| quoted(value))
        .collect();
    let _ = writeln!(out, "    LedgerProjection {{");
    let _ = writeln!(out, "        id: {},", quoted(&row.scenario_id));
    let _ = writeln!(out, "        formats: {},", fmt_slice(&formats));
    let _ = writeln!(out, "        codepages: {},", fmt_slice(&codepages));
    let _ = writeln!(out, "        status: {status},");
    let _ = writeln!(out, "        stability: {},", quoted(&row.stability_class));
    let _ = writeln!(out, "        layers: {},", fmt_slice(&layer_items));
    let _ = writeln!(out, "        evidence: {},", fmt_slice(&evidence_items));
    let _ = writeln!(
        out,
        "        limitations: {},",
        quoted(&row.known_limitations_or_remediation)
    );
    let _ = writeln!(out, "    }},");
    Ok(())
}

fn projection_status(row: &ScenarioRow) -> Result<&'static str> {
    match row.support_status.as_str() {
        "supported" => Ok("AssessmentStatus::Supported"),
        "partial" => Ok("AssessmentStatus::Limited"),
        "rejected" => Ok("AssessmentStatus::Rejected"),
        "beta" => Ok("AssessmentStatus::Beta"),
        other => bail!(
            "advise projection: scenario `{}` has unknown support status `{other}`",
            row.scenario_id
        ),
    }
}

fn projection_layers(row: &ScenarioRow) -> Result<Vec<String>> {
    let mut layer_items: Vec<String> = Vec::new();
    for layer in &row.required_evidence_layers {
        let variant = match layer.as_str() {
            "parse" => "AffectedLayer::Parse",
            "layout" => "AffectedLayer::Layout",
            "decode" => "AffectedLayer::Decode",
            "encode" => "AffectedLayer::Encode",
            "round_trip" => "AffectedLayer::RoundTrip",
            "cli" => "AffectedLayer::Cli",
            // `negative` has no renderable layer; its proof still rides
            // in `evidence`.
            "negative" => continue,
            other => bail!(
                "advise projection: scenario `{}` has unknown layer `{other}`",
                row.scenario_id
            ),
        };
        layer_items.push(variant.to_string());
    }
    Ok(layer_items)
}

fn projection_evidence(row: &ScenarioRow) -> Result<Vec<String>> {
    let mut evidence_items: Vec<String> = Vec::new();
    for layer in SCENARIO_LEDGER_LAYERS {
        for anchor in scenario_layer(row, layer) {
            if let Some(direct) = anchor.direct_refs() {
                if direct.chars().count() > ADVISE_PROJECTION_MAX_REF_CHARS {
                    bail!(
                        "advise projection: scenario `{}` evidence ref exceeds {ADVISE_PROJECTION_MAX_REF_CHARS} chars",
                        row.scenario_id
                    );
                }
                evidence_items.push(quoted(direct));
            }
        }
    }
    Ok(evidence_items)
}

fn quoted(value: &str) -> String {
    format!("\"{}\"", value.replace('\\', "\\\\").replace('"', "\\\""))
}

/// Format a slice literal the way rustfmt would: single line when the
/// bracketed items fit `array_width` (default 60), otherwise one item per
/// line with a trailing comma. Items arrive pre-rendered (variants bare,
/// strings quoted). If a rustfmt default ever moves this threshold, or a
/// future row lands exactly on the boundary, the mismatch surfaces as
/// projection staleness that re-sync cannot fix; move the threshold here.
fn fmt_slice(items: &[String]) -> String {
    const ARRAY_WIDTH: usize = 60;
    let inner = items.join(", ");
    if inner.chars().count() <= ARRAY_WIDTH {
        return format!("&[{inner}]");
    }
    let mut block = String::from("&[\n");
    for item in items {
        block.push_str("            ");
        block.push_str(item);
        block.push_str(",\n");
    }
    block.push_str("        ]");
    block
}

fn verify_scenario_ledger() -> Result<()> {
    let root = workspace_root();
    let path = root.join(SCENARIO_LEDGER_PATH);
    let ledger = load_scenario_ledger(&path)?;
    if ledger.schema_version != 1 {
        bail!(
            "unsupported scenario ledger schema version {}",
            ledger.schema_version
        );
    }
    if ledger.scope != "scenario-ledger" {
        bail!("unexpected scenario ledger scope `{}`", ledger.scope);
    }
    if ledger.scenarios.is_empty() {
        bail!("scenario ledger contains no scenarios");
    }

    let error_codes = scenario_ledger_error_identities(&root)?;
    let pipeline_ids = scenario_ledger_pipeline_ids(&root)?;
    validate_scenario_ledger(&root, &ledger, &error_codes, &pipeline_ids)?;
    let supported = ledger
        .scenarios
        .iter()
        .filter(|row| row.support_status == "supported")
        .count();
    println!(
        "scenario ledger verified: {} scenarios ({} supported)",
        ledger.scenarios.len(),
        supported
    );
    // #981: inventory validation resolves anchors against their claimed
    // commits; it never executes the anchored tests. Execution receipts come
    // from the owning suites, never from this command.
    println!(
        "inventory validation only: anchors resolved, not executed; run the owning test suites for execution receipts"
    );
    Ok(())
}

fn scenario_ledger_error_identities(root: &Path) -> Result<BTreeMap<String, String>> {
    let path = root.join(STABLE_ERROR_REGISTRY_PATH);
    let source = fs::read_to_string(&path)
        .with_context(|| format!("loading stable error registry {}", path.display()))?;
    let registry: StableErrorRegistry =
        toml::from_str(&source).with_context(|| format!("parsing {}", path.display()))?;
    Ok(registry
        .errors
        .into_iter()
        .map(|entry| (entry.code, entry.stability_class))
        .collect())
}

fn scenario_ledger_pipeline_ids(root: &Path) -> Result<BTreeSet<String>> {
    let path = root.join(RECORD_PIPELINE_EVIDENCE_PATH);
    let source = fs::read_to_string(&path)
        .with_context(|| format!("loading fixed/RDW evidence registry {}", path.display()))?;
    let registry: RecordPipelineEvidence =
        toml::from_str(&source).with_context(|| format!("parsing {}", path.display()))?;
    Ok(registry
        .scenarios
        .into_iter()
        .map(|scenario| scenario.id)
        .collect())
}

fn validate_scenario_ledger(
    root: &Path,
    ledger: &ScenarioLedger,
    error_codes: &BTreeMap<String, String>,
    pipeline_ids: &BTreeSet<String>,
) -> Result<()> {
    let mut seen = BTreeSet::new();
    for row in &ledger.scenarios {
        if !seen.insert(row.scenario_id.clone()) {
            bail!("duplicate scenario ledger id `{}`", row.scenario_id);
        }
    }
    let ids = seen;
    // #981: reject link cycles before following `ledger:` references so
    // linked-row validation always terminates on a DAG.
    validate_ledger_relationship_cycles(&ledger.scenarios)?;
    let by_id: BTreeMap<&str, &ScenarioRow> = ledger
        .scenarios
        .iter()
        .map(|row| (row.scenario_id.as_str(), row))
        .collect();
    let mut validated: BTreeSet<&str> = BTreeSet::new();
    for row in &ledger.scenarios {
        validate_row_closure(
            root,
            &by_id,
            &ids,
            error_codes,
            pipeline_ids,
            row.scenario_id.as_str(),
            &mut validated,
        )?;
    }
    Ok(())
}

/// Validate a row and, transitively, the `ledger:` rows it cites (#981).
/// A link certifies the target's current proof, so a stale target fails the
/// linker with link context instead of the linker passing on a name alone.
/// Targets are memoized; cycles cannot reach here (rejected above).
fn validate_row_closure<'a>(
    root: &Path,
    by_id: &BTreeMap<&'a str, &'a ScenarioRow>,
    ids: &BTreeSet<String>,
    error_codes: &BTreeMap<String, String>,
    pipeline_ids: &BTreeSet<String>,
    id: &'a str,
    validated: &mut BTreeSet<&'a str>,
) -> Result<()> {
    if validated.contains(id) {
        return Ok(());
    }
    // Unreachable: callers only pass ids present in `by_id` (top-level rows
    // come from the same ledger; recursion is guarded by `contains_key`),
    // and unknown link targets keep the existing relationship diagnostic
    // raised by the row's own validation below.
    let Some(row) = by_id.get(id) else {
        bail!("scenario ledger link names unknown scenario `{id}`");
    };
    for relationship in &row.shared_evidence_relationships {
        if let Some(target) = relationship.strip_prefix("ledger:")
            && by_id.contains_key(target)
        {
            validate_row_closure(
                root,
                by_id,
                ids,
                error_codes,
                pipeline_ids,
                target,
                validated,
            )
            .with_context(|| {
                format!("scenario `{id}` shared evidence `{relationship}` is stale")
            })?;
        }
    }
    validate_scenario_row(root, row, ids, error_codes, pipeline_ids)?;
    validated.insert(id);
    Ok(())
}

/// Reject `ledger:` shared-evidence cycles (#983): a row must not certify
/// itself through another row that links back. Iteration is sorted so the
/// reported cycle is deterministic.
fn validate_ledger_relationship_cycles(rows: &[ScenarioRow]) -> Result<()> {
    let mut edges: BTreeMap<&str, Vec<&str>> = BTreeMap::new();
    for row in rows {
        let targets = row
            .shared_evidence_relationships
            .iter()
            .filter_map(|relationship| relationship.strip_prefix("ledger:"));
        edges.insert(row.scenario_id.as_str(), targets.collect());
    }
    let mut visited: BTreeSet<&str> = BTreeSet::new();
    let mut on_path: Vec<&str> = Vec::new();
    for start in edges.keys() {
        visit_ledger_link(start, &edges, &mut visited, &mut on_path)?;
    }
    Ok(())
}

fn visit_ledger_link<'a>(
    node: &'a str,
    edges: &BTreeMap<&'a str, Vec<&'a str>>,
    visited: &mut BTreeSet<&'a str>,
    on_path: &mut Vec<&'a str>,
) -> Result<()> {
    if on_path.contains(&node) {
        on_path.push(node);
        bail!(
            "scenario ledger `ledger:` cycle detected: {} | repair: remove one direction of the shared-evidence link",
            on_path.join(" -> ")
        );
    }
    if !visited.insert(node) {
        return Ok(());
    }
    on_path.push(node);
    for next in edges.get(node).cloned().unwrap_or_default() {
        visit_ledger_link(next, edges, visited, on_path)?;
    }
    on_path.pop();
    Ok(())
}

fn validate_scenario_row(
    root: &Path,
    row: &ScenarioRow,
    ids: &BTreeSet<String>,
    error_codes: &BTreeMap<String, String>,
    pipeline_ids: &BTreeSet<String>,
) -> Result<()> {
    let id = row.scenario_id.as_str();
    // #981: resolve the verification SHA before checking layers so direct
    // anchors can be proven against the claimed commit's tree.
    let history_available = verify_scenario_commit_anchor(root, id, &row.last_verified_full_sha)?;
    validate_scenario_enums(id, row)?;
    validate_feature_identity(id, &row.feature_identity)?;
    let claimed = history_available.then_some(row.last_verified_full_sha.as_str());
    let has_na = validate_scenario_layers(root, id, row, claimed)?;
    validate_scenario_metadata(id, row, has_na)?;
    if matches!(row.support_status.as_str(), "rejected" | "non_goal") {
        validate_rejection_identity(id, row, error_codes)?;
    } else if row.stable_error_or_rejection_identity != "none" {
        validate_error_identity(
            id,
            &row.stable_error_or_rejection_identity,
            &row.stability_class,
            error_codes,
        )?;
    }
    for relationship in &row.shared_evidence_relationships {
        validate_relationship(id, relationship, ids, error_codes, pipeline_ids)?;
    }
    Ok(())
}

/// Resolve a row's verification SHA. Returns whether the commit history is
/// available: a shallow checkout without the object is an explicit skip
/// (callers must not run commit-tree checks), every other outcome is
/// terminal.
fn verify_scenario_commit_anchor(root: &Path, id: &str, sha: &str) -> Result<bool> {
    if sha.len() != 40 || !sha.bytes().all(|byte| byte.is_ascii_hexdigit()) {
        bail!("scenario `{id}` needs a full 40-hex last_verified_full_sha, found `{sha}`");
    }
    // #981: SHA syntax alone proves nothing; the SHA must resolve to a
    // commit. Ancestry is deliberately not required: equivalent content must
    // survive squash/rebase without treating topology as behavior. The
    // existence probe is a bare `cat-file -e` (exit 1 when absent) rather
    // than a `^{commit}` peel, which exits 128 for missing objects and would
    // mask the precise not-available diagnostic.
    let exists_check = Command::new("git")
        .current_dir(root)
        .args(["cat-file", "-e", sha])
        .output()
        .with_context(|| format!("resolving scenario `{id}` last_verified_full_sha"))?;
    match exists_check.status.code() {
        Some(0) => verify_scenario_commit_type(root, id, sha).map(|()| true),
        Some(1) if is_shallow_repository(root)? => {
            println!(
                "scenario `{id}` commit `{sha}` unavailable in shallow checkout; freshness checks skipped"
            );
            Ok(false)
        }
        Some(1) => bail!(
            "scenario `{id}` last_verified_full_sha `{sha}` is not available; re-verify the row and record the proving commit, do not blanket-sync | repair: cargo run -p xtask -- docs verify-scenario-ledger"
        ),
        other => bail!(
            "git cat-file failed while resolving scenario `{id}` last_verified_full_sha (exit {other:?}): {}",
            String::from_utf8_lossy(&exists_check.stderr).trim()
        ),
    }
}

fn verify_scenario_commit_type(root: &Path, id: &str, sha: &str) -> Result<()> {
    let type_check = Command::new("git")
        .current_dir(root)
        .args(["cat-file", "-t", sha])
        .output()
        .with_context(|| format!("reading scenario `{id}` last_verified_full_sha object type"))?;
    if type_check.status.success() && String::from_utf8_lossy(&type_check.stdout).trim() == "commit"
    {
        return Ok(());
    }
    if type_check.status.success() {
        bail!(
            "scenario `{id}` last_verified_full_sha `{sha}` is a {}, not a commit; record the proving commit | repair: cargo run -p xtask -- docs verify-scenario-ledger",
            String::from_utf8_lossy(&type_check.stdout).trim()
        );
    }
    bail!(
        "git cat-file failed while reading scenario `{id}` last_verified_full_sha object type (exit {:?}): {}",
        type_check.status.code(),
        String::from_utf8_lossy(&type_check.stderr).trim()
    );
}

fn validate_scenario_enums(id: &str, row: &ScenarioRow) -> Result<()> {
    if !matches!(
        row.support_status.as_str(),
        "supported" | "partial" | "beta" | "rejected" | "non_goal"
    ) {
        bail!(
            "scenario `{id}` has unknown support status `{}`; expected supported|partial|beta|rejected|non_goal | repair: set a closed-enum status",
            row.support_status
        );
    }
    if !matches!(row.stability_class.as_str(), "stable" | "beta" | "reserved") {
        bail!(
            "scenario `{id}` has unknown stability class `{}`; expected stable|beta|reserved",
            row.stability_class
        );
    }
    for layer in &row.required_evidence_layers {
        if !SCENARIO_LEDGER_LAYERS.contains(&layer.as_str()) {
            bail!(
                "scenario `{id}` requires unknown evidence layer `{layer}`; expected one of parse|layout|decode|encode|round_trip|negative|cli"
            );
        }
    }
    for format in &row.fixed_rdw_vb_applicability {
        if !matches!(format.as_str(), "fixed" | "rdw" | "vb") {
            bail!("scenario `{id}` has unknown record format `{format}`; expected fixed|rdw|vb");
        }
    }
    for codepage in &row.codepage_applicability {
        if !matches!(
            codepage.as_str(),
            "all" | "ASCII" | "CP037" | "CP273" | "CP500" | "CP1047" | "CP1140"
        ) {
            bail!(
                "scenario `{id}` has unknown codepage `{codepage}`; expected all|ASCII|CP037|CP273|CP500|CP1047|CP1140"
            );
        }
    }
    if !matches!(
        row.worker_applicability.as_str(),
        "single" | "parallel" | "both" | "not_applicable"
    ) {
        bail!(
            "scenario `{id}` has unknown worker applicability `{}`; expected single|parallel|both|not_applicable",
            row.worker_applicability
        );
    }
    Ok(())
}

fn validate_feature_identity(id: &str, feature_identity: &str) -> Result<()> {
    if feature_identity == "none" {
        return Ok(());
    }
    if copybook_core::support_matrix::find_feature(feature_identity).is_none() {
        bail!(
            "scenario `{id}` names unknown support-matrix feature `{feature_identity}`; expected a support-matrix feature ID or `none` | repair: use a feature ID from crates/copybook-support-matrix or `none` with a reason"
        );
    }
    Ok(())
}

fn validate_scenario_layers(
    root: &Path,
    id: &str,
    row: &ScenarioRow,
    claimed_commit: Option<&str>,
) -> Result<bool> {
    let mut has_na = false;
    for layer in SCENARIO_LEDGER_LAYERS {
        let anchors = scenario_layer(row, layer);
        if anchors.is_empty() {
            bail!(
                "scenario `{id}` layer `{layer}` is empty; add a direct anchor or one not_applicable entry with reason | repair: cargo run -p xtask -- docs verify-scenario-ledger"
            );
        }
        for anchor in anchors {
            if anchor.kind == "direct" {
                let Some(reference) = anchor.direct_refs() else {
                    bail!("scenario `{id}` layer `{layer}` direct anchor is missing its ref");
                };
                verify_test_anchor(root, reference, id)?;
                if let Some(sha) = claimed_commit {
                    verify_anchor_at_commit(root, sha, reference, id)?;
                }
            } else if anchor.kind == "not_applicable" {
                if anchor.reason.as_deref().is_none_or(str::is_empty) {
                    bail!("scenario `{id}` layer `{layer}` not_applicable entry needs a reason");
                }
                has_na = true;
            } else {
                bail!(
                    "scenario `{id}` layer `{layer}` has unknown anchor kind `{}`; expected direct|not_applicable",
                    anchor.kind
                );
            }
        }
        if row.required_evidence_layers.contains(&layer.to_string())
            && !anchors.iter().any(|anchor| anchor.kind == "direct")
        {
            bail!("scenario `{id}` requires layer `{layer}` but has no direct anchor");
        }
    }
    Ok(has_na)
}

fn validate_scenario_metadata(id: &str, row: &ScenarioRow, has_na: bool) -> Result<()> {
    if row.feature_identity == "none" && row.known_limitations_or_remediation.is_empty() {
        bail!(
            "scenario `{id}` has no feature identity; explain why in known_limitations_or_remediation"
        );
    }
    if (has_na || row.support_status != "supported")
        && row.known_limitations_or_remediation.is_empty()
    {
        bail!(
            "scenario `{id}` needs known_limitations_or_remediation: it has N/A layers or is not supported"
        );
    }
    Ok(())
}

fn validate_rejection_identity(
    id: &str,
    row: &ScenarioRow,
    error_codes: &BTreeMap<String, String>,
) -> Result<()> {
    if row.stable_error_or_rejection_identity == "none" {
        bail!(
            "scenario `{id}` is {} but names no stable error identity; rejections need an exact code and remediation",
            row.support_status
        );
    }
    validate_error_identity(
        id,
        &row.stable_error_or_rejection_identity,
        &row.stability_class,
        error_codes,
    )?;
    if row.known_limitations_or_remediation.is_empty() {
        bail!(
            "scenario `{id}` is {} but has no remediation",
            row.support_status
        );
    }
    Ok(())
}

fn validate_error_identity(
    id: &str,
    identity: &str,
    stability_class: &str,
    error_codes: &BTreeMap<String, String>,
) -> Result<()> {
    for code in identity.split([',', ' ']).filter(|token| !token.is_empty()) {
        if let Some(class) = error_codes.get(code) {
            if stability_class == "stable" && class == "reserved" {
                bail!("scenario `{id}` is stable but cites reserved error `{code}`");
            }
        } else if !code.starts_with("reserved:") {
            bail!(
                "scenario `{id}` cites unknown error identity `{code}`; expected a stable-errors code, reserved:<name>, or none"
            );
        }
    }
    Ok(())
}

fn validate_relationship(
    id: &str,
    relationship: &str,
    ids: &BTreeSet<String>,
    error_codes: &BTreeMap<String, String>,
    pipeline_ids: &BTreeSet<String>,
) -> Result<()> {
    let Some((namespace, target)) = relationship.split_once(':') else {
        bail!(
            "scenario `{id}` relationship `{relationship}` needs a namespace: fixed-rdw:<id>|stable-error:<CODE>|ledger:<scenario_id>"
        );
    };
    let known = match namespace {
        "fixed-rdw" => pipeline_ids.contains(target),
        "stable-error" => error_codes.contains_key(target),
        "ledger" => target != id && ids.contains(target),
        _ => {
            bail!(
                "scenario `{id}` relationship `{relationship}` has unknown namespace `{namespace}`"
            );
        }
    };
    if !known {
        bail!(
            "scenario `{id}` relationship `{relationship}` names an unknown target | repair: check the owning registry ID"
        );
    }
    Ok(())
}

// ---------------------------------------------------------------------------
// Governed public corpus manifest (#952, 0.7C real-world validation)
// ---------------------------------------------------------------------------

const CORPUS_MANIFEST_PATH: &str = "fixtures/corpus/manifest.toml";

pub(crate) fn verify_corpus_command() -> Result<()> {
    verify_corpus()
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct CorpusManifest {
    schema_version: u32,
    scope: String,
    #[serde(default)]
    fixture: Vec<CorpusFixture>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct CorpusFixture {
    fixture_id: String,
    copybook: String,
    copybook_sha256: String,
    #[serde(default)]
    records: String,
    #[serde(default)]
    records_sha256: String,
    provenance: String,
    copyright_holder: String,
    license: String,
    redistribution: String,
    origin: String,
    #[serde(default)]
    generator: String,
    #[serde(default)]
    generator_inputs: Vec<String>,
    #[serde(default)]
    transformation: String,
    #[serde(default)]
    upstream_attribution: String,
    record_organization: String,
    framing_parameters: String,
    codepage: String,
    dialect: String,
    option_assumptions: String,
    scenario_ids: Vec<String>,
    expected: String,
    rejection_identity: String,
    oracle_kind: String,
    #[serde(default)]
    oracle_path: String,
    oracle_note: String,
    sensitivity_review: String,
    last_verified_full_sha: String,
}

fn verify_corpus() -> Result<()> {
    let root = workspace_root();
    let path = root.join(CORPUS_MANIFEST_PATH);
    let source = fs::read_to_string(&path)
        .with_context(|| format!("loading corpus manifest {}", path.display()))?;
    let manifest: CorpusManifest =
        toml::from_str(&source).with_context(|| format!("parsing {}", path.display()))?;
    if manifest.schema_version != 1 {
        bail!(
            "unsupported corpus manifest schema version {}",
            manifest.schema_version
        );
    }
    if manifest.scope != "corpus-manifest" {
        bail!("unexpected corpus manifest scope `{}`", manifest.scope);
    }
    if manifest.fixture.is_empty() {
        bail!("corpus manifest contains no fixtures");
    }

    // No parallel taxonomy: scenario IDs must resolve to the #951 ledger or
    // the linked fixed/RDW pipeline registry; rejection identities must
    // resolve to the stable error registry.
    let ledger = load_scenario_ledger(&root.join(SCENARIO_LEDGER_PATH))?;
    let mut known_scenarios: BTreeSet<String> = ledger
        .scenarios
        .into_iter()
        .map(|row| row.scenario_id)
        .collect();
    for id in scenario_ledger_pipeline_ids(&root)? {
        known_scenarios.insert(id);
    }
    let error_codes = scenario_ledger_error_identities(&root)?;

    let mut seen = BTreeSet::new();
    for entry in &manifest.fixture {
        if !seen.insert(entry.fixture_id.clone()) {
            bail!("duplicate corpus fixture id `{}`", entry.fixture_id);
        }
        validate_corpus_fixture(&root, entry, &known_scenarios, &error_codes)?;
    }
    println!("corpus manifest verified: {} fixtures", seen.len());
    Ok(())
}

fn validate_corpus_fixture(
    root: &Path,
    entry: &CorpusFixture,
    known_scenarios: &BTreeSet<String>,
    error_codes: &BTreeMap<String, String>,
) -> Result<()> {
    let id = entry.fixture_id.as_str();
    validate_corpus_identity(entry, id)?;
    validate_corpus_files(root, entry, id)?;
    validate_corpus_taxonomy(entry, id, known_scenarios, error_codes)?;
    validate_corpus_oracle(root, entry, id)?;
    if entry.last_verified_full_sha.len() != 40
        || !entry
            .last_verified_full_sha
            .bytes()
            .all(|byte| byte.is_ascii_hexdigit())
    {
        bail!(
            "corpus fixture `{id}` needs a full 40-hex last_verified_full_sha, found `{}`",
            entry.last_verified_full_sha
        );
    }
    Ok(())
}

fn validate_corpus_identity(entry: &CorpusFixture, id: &str) -> Result<()> {
    if id.is_empty()
        || !id
            .bytes()
            .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'-')
    {
        bail!("corpus fixture id `{id}` must be non-empty kebab-case");
    }
    if !matches!(
        entry.origin.as_str(),
        "original" | "transformed" | "generated"
    ) {
        bail!(
            "corpus fixture `{id}` has unknown origin `{}`; expected original|transformed|generated",
            entry.origin
        );
    }
    if entry.origin == "generated" && entry.generator.is_empty() {
        bail!("corpus fixture `{id}` is generated but names no generator");
    }
    if entry.origin == "generated" && entry.generator_inputs.is_empty() {
        bail!("corpus fixture `{id}` is generated but records no generator inputs or seed");
    }
    if entry.origin == "transformed"
        && (entry.transformation.is_empty() || entry.upstream_attribution.is_empty())
    {
        bail!(
            "corpus fixture `{id}` is transformed but lacks transformation or upstream attribution"
        );
    }
    if !matches!(
        entry.record_organization.as_str(),
        "fixed" | "rdw" | "vb" | "other"
    ) {
        bail!(
            "corpus fixture `{id}` has unknown record organization `{}`; expected fixed|rdw|vb|other",
            entry.record_organization
        );
    }
    if !matches!(
        entry.expected.as_str(),
        "supported" | "partial" | "beta" | "rejected" | "non_goal"
    ) {
        bail!(
            "corpus fixture `{id}` has unknown expected outcome `{}`; expected supported|partial|beta|rejected|non_goal",
            entry.expected
        );
    }
    for field in [
        "provenance",
        "copyright_holder",
        "license",
        "redistribution",
        "framing_parameters",
        "codepage",
        "dialect",
        "option_assumptions",
        "oracle_note",
        "sensitivity_review",
    ] {
        let value = match field {
            "provenance" => &entry.provenance,
            "copyright_holder" => &entry.copyright_holder,
            "license" => &entry.license,
            "redistribution" => &entry.redistribution,
            "framing_parameters" => &entry.framing_parameters,
            "codepage" => &entry.codepage,
            "dialect" => &entry.dialect,
            "option_assumptions" => &entry.option_assumptions,
            "oracle_note" => &entry.oracle_note,
            _ => &entry.sensitivity_review,
        };
        if value.trim().is_empty() {
            bail!("corpus fixture `{id}` is missing required metadata `{field}`");
        }
    }
    Ok(())
}

fn validate_corpus_files(root: &Path, entry: &CorpusFixture, id: &str) -> Result<()> {
    for input in &entry.generator_inputs {
        if input.contains('/') && !root.join(input).is_file() {
            bail!("corpus fixture `{id}` names missing generator input `{input}`");
        }
    }
    verify_corpus_file_hash(
        root,
        id,
        "copybook",
        &entry.copybook,
        &entry.copybook_sha256,
    )?;
    if entry.records.is_empty() != entry.records_sha256.is_empty() {
        bail!("corpus fixture `{id}` has contradictory records/records_sha256 presence");
    }
    if entry.records.is_empty() {
        if entry.expected != "rejected" {
            bail!(
                "corpus fixture `{id}` has no records but expects `{}`; only rejections may omit records",
                entry.expected
            );
        }
    } else {
        verify_corpus_file_hash(root, id, "records", &entry.records, &entry.records_sha256)?;
    }
    Ok(())
}

fn validate_corpus_taxonomy(
    entry: &CorpusFixture,
    id: &str,
    known_scenarios: &BTreeSet<String>,
    error_codes: &BTreeMap<String, String>,
) -> Result<()> {
    if entry.expected == "rejected" {
        if entry.rejection_identity == "none"
            || !error_codes.contains_key(&entry.rejection_identity)
        {
            bail!(
                "corpus fixture `{id}` is rejected but names unknown rejection identity `{}`; expected an exact stable-errors code",
                entry.rejection_identity
            );
        }
    } else if entry.rejection_identity != "none" {
        bail!(
            "corpus fixture `{id}` expects `{}` but carries rejection identity `{}`",
            entry.expected,
            entry.rejection_identity
        );
    }

    if entry.scenario_ids.is_empty() {
        bail!("corpus fixture `{id}` names no scenario IDs");
    }
    for scenario in &entry.scenario_ids {
        if !known_scenarios.contains(scenario) {
            bail!(
                "corpus fixture `{id}` cites unknown scenario `{scenario}`; scenario IDs come from the #951 ledger or pipeline registry, never a parallel taxonomy"
            );
        }
    }
    Ok(())
}

fn validate_corpus_oracle(root: &Path, entry: &CorpusFixture, id: &str) -> Result<()> {
    if !matches!(
        entry.oracle_kind.as_str(),
        "round-trip" | "golden" | "rejection"
    ) {
        bail!(
            "corpus fixture `{id}` has unknown oracle kind `{}`; expected round-trip|golden|rejection",
            entry.oracle_kind
        );
    }
    if entry.oracle_kind == "golden" {
        if entry.oracle_path.is_empty() {
            bail!("corpus fixture `{id}` uses a golden oracle but names no oracle path");
        }
        let oracle = root.join(&entry.oracle_path);
        if !oracle.is_file() {
            bail!(
                "corpus fixture `{id}` names missing golden oracle `{}`",
                entry.oracle_path
            );
        }
    } else if !entry.oracle_path.is_empty() {
        bail!(
            "corpus fixture `{id}` uses a `{}` oracle but also names oracle path `{}`",
            entry.oracle_kind,
            entry.oracle_path
        );
    }
    if entry.oracle_kind == "rejection" && entry.expected != "rejected" {
        bail!(
            "corpus fixture `{id}` uses a rejection oracle but expects `{}`",
            entry.expected
        );
    }
    Ok(())
}

fn verify_corpus_file_hash(
    root: &Path,
    id: &str,
    role: &str,
    relative: &str,
    expected_hex: &str,
) -> Result<()> {
    use sha2::Digest as _;
    use std::fmt::Write as _;

    let path = root.join(relative);
    let bytes = fs::read(&path).with_context(|| {
        format!(
            "corpus fixture `{id}` {role} file missing: {}",
            path.display()
        )
    })?;
    let digest = sha2::Sha256::digest(&bytes);
    let mut actual = String::with_capacity(64);
    for byte in digest {
        let _ = write!(actual, "{byte:02x}");
    }
    if actual != expected_hex.to_ascii_lowercase() {
        bail!(
            "corpus fixture `{id}` {role} fingerprint mismatch: manifest records `{expected_hex}`, file computes `{actual}`"
        );
    }
    Ok(())
}

fn verify_performance_floor_and_receipt() -> Result<()> {
    let policy_text = fs::read_to_string("docs/PERFORMANCE_GOVERNANCE.md")
        .context("loading docs/PERFORMANCE_GOVERNANCE.md")?;
    if !policy_text.contains("scripts/bench/perf.json") {
        bail!("performance policy does not reference canonical scripts/bench/perf.json");
    }

    if !policy_text.contains("DISPLAY absolute floor")
        || !policy_text.contains("COMP-3 absolute floor")
    {
        bail!("performance policy floor declarations are incomplete");
    }

    let display_floor = parse_floor_value(&policy_text, "DISPLAY")?;
    let comp3_floor = parse_floor_value(&policy_text, "COMP-3")?;
    if (display_floor - DISPLAY_FLOOR_MIBPS).abs() > f64::EPSILON {
        bail!(
            "DISPLAY floor drift: docs={display_floor} vs perf gate={DISPLAY_FLOOR_MIBPS} | authoritative-source=docs/PERFORMANCE_GOVERNANCE.md and tools/copybook-bench/src/slo.rs"
        );
    }
    if (comp3_floor - COMP3_CI_FLOOR_MIBPS).abs() > f64::EPSILON {
        bail!(
            "COMP-3 floor drift: docs={comp3_floor} vs perf gate={COMP3_CI_FLOOR_MIBPS} | authoritative-source=docs/PERFORMANCE_GOVERNANCE.md and tools/copybook-bench/src/slo.rs"
        );
    }

    let canonical_path = Path::new("scripts/bench/perf.json");
    if !canonical_path.exists() {
        bail!("missing mandatory canonical perf receipt at scripts/bench/perf.json");
    }

    let canonical =
        fs::read_to_string(canonical_path).context("loading scripts/bench/perf.json")?;
    let snapshot = perf::parse_perf_receipt(&canonical)?;

    if snapshot.display_mibps < DISPLAY_FLOOR_MIBPS {
        let display_mibps = snapshot.display_mibps;
        bail!(
            "canonical performance floor failed: DISPLAY display={display_mibps} MiB/s < enforced floor {DISPLAY_FLOOR_MIBPS} MiB/s"
        );
    }
    if snapshot.comp3_mibps < COMP3_CI_FLOOR_MIBPS {
        let comp3_mibps = snapshot.comp3_mibps;
        bail!(
            "canonical performance floor failed: COMP-3 {comp3_mibps} MiB/s < enforced floor {COMP3_CI_FLOOR_MIBPS} MiB/s"
        );
    }
    let display_delta_pct =
        ((snapshot.display_mibps - DISPLAY_FLOOR_MIBPS) / DISPLAY_FLOOR_MIBPS) * 100.0;
    let comp3_delta_pct =
        ((snapshot.comp3_mibps - COMP3_CI_FLOOR_MIBPS) / COMP3_CI_FLOOR_MIBPS) * 100.0;
    if display_delta_pct.is_nan() || comp3_delta_pct.is_nan() {
        bail!("invalid performance floor delta calculation for scripts/bench/perf.json");
    }

    Ok(())
}

fn verify_cli_inventory() -> Result<()> {
    let cli_source = fs::read_to_string("crates/copybook-cli/src/main.rs")
        .context("loading crates/copybook-cli/src/main.rs")?;
    let cli_ref =
        fs::read_to_string("docs/CLI_REFERENCE.md").context("loading docs/CLI_REFERENCE.md")?;

    for command in parse_cli_command_variants(&cli_source)? {
        let heading = format!("### {command}");
        if !cli_ref.contains(&heading) {
            bail!(
                "CLI command `{command}` missing from docs/CLI_REFERENCE.md | authoritative-source=crates/copybook-cli/src/main.rs"
            );
        }
    }

    let required_doc_snippets = [
        "copybook [GLOBAL OPTIONS]",
        "-v, --verbose",
        "--strict-policy",
        "--no-strict-policy",
        "--enable-features",
        "--disable-features",
        "--enable-category",
        "--disable-category",
        "--feature-flags-config",
        "--list-features",
        "RUST_LOG",
        "COPYBOOK_DIALECT",
        "COPYBOOK_STRICT_POLICY",
        "COPYBOOK_FF_<FEATURE>",
        "COPYBOOK_FF_",
    ];
    for snippet in required_doc_snippets {
        if !cli_ref.contains(snippet) {
            bail!("CLI reference missing `{snippet}` | authoritative-source=docs/CLI_REFERENCE.md");
        }
    }

    Ok(())
}

fn verify_publish_workflow_inventory() -> Result<()> {
    let publish_workflow = fs::read_to_string(".github/workflows/publish.yml")
        .context("loading .github/workflows/publish.yml")?;
    let publish_dry_run = fs::read_to_string(".github/workflows/publish-dry-run.yml")
        .context("loading .github/workflows/publish-dry-run.yml")?;

    for line in [
        "cargo run --locked -p xtask -- publish plan --check",
        "cargo run --locked -p xtask -- publish plan --format json > \"${PLAN_JSON}\"",
    ] {
        if !publish_workflow.contains(line) {
            bail!("publish workflow inventory mismatch: missing `{line}` in publish workflow");
        }
        if !publish_dry_run.contains(line) {
            bail!("publish-dry-run workflow inventory mismatch: missing `{line}`");
        }
    }

    for line in [
        "mapfile -t PUBLISH_CRATES < <(python - \"$PLAN_JSON\" <<'PY'",
        "PLAN_COUNT=$(python - \"${PLAN_JSON}\" <<'PY'",
        "if [ \"${PLAN_COUNT}\" -le 0 ]; then",
    ] {
        if !publish_workflow.contains(line) {
            bail!("publish workflow inventory mismatch: missing `{line}`");
        }
        if !publish_dry_run.contains(line) {
            bail!("publish-dry-run workflow inventory mismatch: missing `{line}`");
        }
    }

    // The dry-run workflow performs no uploads, so it reads bare package names
    // only. The live publish workflow pins `package version` rows so each
    // wave waits on the exact version just uploaded (#996).
    if !publish_dry_run.contains("print(crate[\"package\"])") {
        bail!("publish-dry-run workflow inventory mismatch: missing package-name extraction");
    }
    for line in [
        "{crate[\"package\"]} {crate[\"version\"]}",
        "verify_published_checksum",
        "wait_for_version",
        "crates_index_ready.sh",
    ] {
        if !publish_workflow.contains(line) {
            bail!("publish workflow inventory mismatch: missing `{line}`");
        }
    }

    for line in ["wait_for_index 60", "!= \"copybook-rs\""] {
        if publish_workflow.contains(line) {
            bail!(
                "publish workflow inventory mismatch: legacy index wait still present (`{line}`)"
            );
        }
    }

    if !publish_workflow.contains("if [ \"${PLAN_COUNT}\" -ne \"${#PUBLISH_CRATES[@]}\" ]; then") {
        bail!("publish workflow inventory mismatch: missing publish plan count verification");
    }

    Ok(())
}

fn verify_quick_start_versioning() -> Result<()> {
    let workspace = cargo_workspace_toml()?;
    let version = workspace_version(&workspace)?;
    let mut version_parts = version.split('.');
    let major = version_parts
        .next()
        .ok_or_else(|| anyhow::anyhow!("invalid version"))?;
    let minor = version_parts
        .next()
        .ok_or_else(|| anyhow::anyhow!("invalid version"))?;
    let expected_prefix = format!("{major}.{minor}");

    let targets = [
        "crates/copybook/README.md",
        "crates/copybook-rs/README.md",
        "docs/reference/LIBRARY_API.md",
    ];
    for target in targets {
        let source = fs::read_to_string(target).context(format!("loading {target}"))?;
        let versions = parse_copybook_dependency_versions(&source)?;
        if versions.is_empty() {
            bail!("no copybook dependency version found in {target}");
        }
        for version in versions {
            if !version.starts_with(&expected_prefix) {
                bail!(
                    "quick-start dependency version drift in {target}: found `{version}`, expected prefix `{expected_prefix}`"
                );
            }
        }
    }

    Ok(())
}

/// Documents that declare the project's current release status.
///
/// Each of these carries a line naming the Engineering Preview version. They
/// drifted to `v0.4.3` while the workspace was on `0.5.0`, and `docs/REPORT.md`
/// contradicted itself in two places within one file.
const STATUS_VERSION_TARGETS: [&str; 7] = [
    "CLAUDE.md",
    "CONTRIBUTING.md",
    "README.md",
    "SECURITY.md",
    "docs/REPORT.md",
    "docs/ROADMAP.md",
    "docs/USER_GUIDE.md",
];

/// Extract version-like tokens (`0.5.0`, `v0.5.0`, `0.5.x`) from one line.
fn version_tokens(line: &str) -> Vec<String> {
    let bytes: Vec<char> = line.chars().collect();
    let mut tokens = Vec::new();
    let mut index = 0;
    while index < bytes.len() {
        if !bytes[index].is_ascii_digit() {
            index += 1;
            continue;
        }
        let start = index;
        while index < bytes.len() && (bytes[index].is_ascii_digit() || bytes[index] == '.') {
            index += 1;
        }
        // Allow a trailing wildcard component such as `0.5.x`.
        if index < bytes.len() && bytes[index] == 'x' && bytes[start..index].contains(&'.') {
            index += 1;
        }
        let token: String = bytes[start..index].iter().collect();
        if token.matches('.').count() >= 1 {
            tokens.push(token);
        }
    }
    tokens
}

/// Fail when a current-status line names a version other than the workspace one.
///
/// Only lines mentioning "Engineering Preview" are considered, so historical
/// statements ("promoted to stable in v0.4.3") stay untouched.
fn verify_status_versioning() -> Result<()> {
    // Resolve from the workspace root rather than the current directory so the
    // check behaves the same under `xtask docs verify-all` and `cargo test`.
    let manifest_path = workspace_root().join("Cargo.toml");
    let manifest = fs::read_to_string(&manifest_path)
        .with_context(|| format!("loading {}", manifest_path.display()))?;
    let workspace: toml::Value = toml::from_str(&manifest)?;
    let version = workspace_version(&workspace)?;
    let mut parts = version.split('.');
    let major = parts
        .next()
        .ok_or_else(|| anyhow::anyhow!("invalid workspace version: {version}"))?;
    let minor = parts
        .next()
        .ok_or_else(|| anyhow::anyhow!("invalid workspace version: {version}"))?;
    let expected_prefix = format!("{major}.{minor}");

    for target in STATUS_VERSION_TARGETS {
        // Resolved from the workspace root, not the current directory: several
        // packages ship their own README.md, which would otherwise shadow the
        // repository one.
        let path = workspace_root().join(target);
        let source =
            fs::read_to_string(&path).with_context(|| format!("loading {}", path.display()))?;
        for (offset, line) in source.lines().enumerate() {
            if !line.contains("Engineering Preview") {
                continue;
            }
            let tokens = version_tokens(line);
            if tokens.is_empty() {
                continue;
            }
            // At least one token must be the current release. Status lines
            // legitimately also mention the v1.0.0 target, so requiring *every*
            // token to match would reject correct prose.
            if !tokens
                .iter()
                .any(|token| token.starts_with(&expected_prefix))
            {
                bail!(
                    "status version drift in {target}:{}: found `{}`, expected one naming `{expected_prefix}`",
                    offset + 1,
                    tokens.join("`, `")
                );
            }
        }
    }

    Ok(())
}

fn load_deprecation_audit_report() -> Result<DeprecatedAuditReport> {
    let path = resolve_workspace_file(DEPRECATION_AUDIT_PATH)
        .ok_or_else(|| anyhow::anyhow!("loading docs/reports/deprecation-audit.json"))?;
    let source = fs::read_to_string(&path)
        .with_context(|| format!("loading deprecation audit {}", path.display()))?;

    let audit: DeprecatedAuditReport =
        serde_json::from_str(&source).context("parsing docs/reports/deprecation-audit.json")?;
    if audit.schema_version != STABILITY_SCHEMA_VERSION {
        bail!(
            "deprecation audit schema version mismatch: expected {STABILITY_SCHEMA_VERSION}, found {}",
            audit.schema_version
        );
    }

    Ok(audit)
}

fn load_surface_deprecation_audit_report() -> Result<SurfaceDeprecationAuditReport> {
    let path = resolve_workspace_file(SURFACE_DEPRECATION_AUDIT_PATH)
        .ok_or_else(|| anyhow::anyhow!("loading docs/reports/surface-deprecation-audit.json"))?;
    let source = fs::read_to_string(&path)
        .with_context(|| format!("loading surface deprecation audit {}", path.display()))?;

    let audit: SurfaceDeprecationAuditReport = serde_json::from_str(&source)
        .context("parsing docs/reports/surface-deprecation-audit.json")?;
    if audit.schema_version != STABILITY_SCHEMA_VERSION {
        bail!(
            "surface deprecation audit schema version mismatch: expected {STABILITY_SCHEMA_VERSION}, found {}",
            audit.schema_version
        );
    }

    Ok(audit)
}

fn collect_deprecated_api_inventory() -> Result<Vec<DiscoveredDeprecatedItem>> {
    let mut files = Vec::new();
    let crates_dir = workspace_root().join("crates");
    collect_rust_source_files(&crates_dir, &mut files)?;

    let mut items = Vec::new();
    let deprecated_re = Regex::new(r"^\s*#\[deprecated")?;
    let attr_since_re = Regex::new(r#"since\s*=\s*"([^"]+)""#)?;
    let attr_kv_re = Regex::new(r#"^\s*[A-Za-z_][A-Za-z0-9_]*\s*="#)?;
    let fn_re = Regex::new(
        r"^\s*(?:pub\s+)?(?:const\s+)?(?:async\s+)?(?:unsafe\s+)?fn\s+([A-Za-z_][A-Za-z0-9_]*)",
    )?;
    let type_re =
        Regex::new(r"^\s*(?:pub\s+)?(struct|enum|trait|type|mod)\s+([A-Za-z_][A-Za-z0-9_]*)")?;
    let workspace_root = workspace_root();

    for path in files {
        let source =
            fs::read_to_string(&path).with_context(|| format!("loading {}", path.display()))?;
        let mut pending: Option<DeprecatedAttribute> = None;

        for line in source.lines() {
            if deprecated_re.is_match(line) {
                let since = attr_since_re
                    .captures(line)
                    .and_then(|c| c.get(1).map(|m| m.as_str().to_string()));
                pending = Some(DeprecatedAttribute { since });
                continue;
            }

            if pending.is_none() {
                continue;
            }

            let trimmed = line.trim();
            if let Some(current) = pending.as_mut() {
                if let Some(c) = attr_since_re.captures(line) {
                    current.since = Some(
                        c.get(1)
                            .map_or_else(String::new, |m| m.as_str().to_string()),
                    );
                }

                if trimmed.is_empty()
                    || trimmed.starts_with('#')
                    || trimmed.starts_with("//")
                    || trimmed.starts_with("/*")
                    || attr_kv_re.is_match(trimmed)
                    || trimmed == ")"
                    || trimmed == ")]"
                    || trimmed == "),"
                    || trimmed.ends_with(")]")
                    || trimmed == ","
                {
                    continue;
                }

                if let Some(cap) = fn_re.captures(line) {
                    let pending_item = pending.take();
                    let symbol = cap.get(1).map_or_else(
                        || {
                            anyhow::bail!(
                                "failed to extract deprecated function symbol from declaration"
                            );
                        },
                        |m| Ok::<_, anyhow::Error>(m.as_str().to_string()),
                    )?;
                    let rel_path = path.strip_prefix(&workspace_root).unwrap_or(&path);
                    items.push(DiscoveredDeprecatedItem {
                        path: rel_path.to_string_lossy().replace('\\', "/"),
                        symbol,
                        kind: "fn".to_string(),
                        since: pending_item.as_ref().and_then(|meta| meta.since.clone()),
                    });
                    continue;
                } else if let Some(cap) = type_re.captures(line) {
                    let pending_item = pending.take();
                    let kind = cap.get(1).map_or_else(
                        || {
                            anyhow::bail!(
                                "failed to extract deprecated item kind from declaration"
                            );
                        },
                        |m| Ok::<_, anyhow::Error>(m.as_str().to_string()),
                    )?;
                    let symbol = cap.get(2).map_or_else(
                        || {
                            anyhow::bail!(
                                "failed to extract deprecated item symbol from declaration"
                            );
                        },
                        |m| Ok::<_, anyhow::Error>(m.as_str().to_string()),
                    )?;
                    let rel_path = path.strip_prefix(&workspace_root).unwrap_or(&path);
                    items.push(DiscoveredDeprecatedItem {
                        path: rel_path.to_string_lossy().replace('\\', "/"),
                        symbol,
                        kind,
                        since: pending_item.as_ref().and_then(|meta| meta.since.clone()),
                    });
                    continue;
                }
                pending = None;
            }
        }
    }

    Ok(items)
}

fn collect_rust_source_files(dir: &Path, files: &mut Vec<PathBuf>) -> Result<()> {
    for entry in fs::read_dir(dir).context(format!("reading directory {}", dir.display()))? {
        let entry = entry?;
        let path = entry.path();

        if path.is_dir() {
            if path
                .file_name()
                .and_then(|name| name.to_str())
                .is_some_and(|name| name == "target")
            {
                continue;
            }
            collect_rust_source_files(&path, files)?;
            continue;
        }

        if path
            .extension()
            .is_none_or(|ext| !ext.eq_ignore_ascii_case("rs"))
        {
            continue;
        }

        let path_str = path.to_string_lossy().to_lowercase();
        let exclude_dir = path_str.contains("/tests/") || path_str.contains("\\tests\\");
        if exclude_dir {
            continue;
        }

        files.push(path);
    }
    Ok(())
}

fn collect_copybook_facade_modules() -> Result<BTreeSet<String>> {
    let source = fs::read_to_string("crates/copybook/src/lib.rs")
        .context("loading crates/copybook/src/lib.rs")?;
    let re = Regex::new(r"(?m)^pub mod ([a-z_][a-z0-9_]*)")?;
    let mut modules = BTreeSet::new();
    for cap in re.captures_iter(&source) {
        modules.insert(cap[1].to_string());
    }
    if modules.is_empty() {
        bail!("no public modules found in copybook facade lib");
    }
    Ok(modules)
}

fn collect_copybook_dependency_modules() -> Result<BTreeSet<String>> {
    let source = fs::read_to_string("crates/copybook/Cargo.toml")
        .context("loading crates/copybook/Cargo.toml")?;
    let toml: toml::Value = toml::from_str(&source)?;

    let dependencies = toml
        .get("dependencies")
        .and_then(|deps| deps.as_table())
        .ok_or_else(|| anyhow::anyhow!("missing [dependencies] in crates/copybook/Cargo.toml"))?;

    let mut modules = BTreeSet::new();
    for dep in dependencies.keys() {
        if dep.starts_with("copybook-") {
            modules.insert(dep.trim_start_matches("copybook-").replace('-', "_"));
        }
    }

    if modules.is_empty() {
        bail!("no copybook-* dependencies found in crates/copybook/Cargo.toml");
    }
    Ok(modules)
}

fn collect_copybook_readme_modules() -> Result<BTreeSet<String>> {
    let source = fs::read_to_string("crates/copybook/README.md")
        .context("loading crates/copybook/README.md")?;
    let re = Regex::new(r"^\|\s*`([^`]+)`\s*\|\s*`(copybook-[^`]+)`\s*\|")?;
    let mut modules = BTreeSet::new();
    let mut in_table = false;

    for line in source.lines() {
        if line.starts_with("| ---") {
            in_table = true;
            continue;
        }
        if !in_table {
            continue;
        }
        if !line.trim_start().starts_with('|') {
            break;
        }
        if line.starts_with("| Module") {
            continue;
        }
        if let Some(cap) = re.captures(line) {
            modules.insert(cap[1].to_string());
        }
    }

    if modules.is_empty() {
        bail!("no module rows found in crates/copybook/README.md");
    }
    Ok(modules)
}

fn parse_cli_command_variants(source: &str) -> Result<Vec<String>> {
    let mut commands = Vec::new();
    let start_re = Regex::new(r"(?m)^enum\s+Commands\s*\{")?;
    let start = start_re
        .find(source)
        .ok_or_else(|| anyhow::anyhow!("could not find `enum Commands`"))?
        .end();

    let mut depth = 1i32;
    let mut end = source.len();
    for (offset, ch) in source[start..].char_indices() {
        match ch {
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 {
                    end = start + offset;
                    break;
                }
            }
            _ => {}
        }
    }
    if end <= start {
        bail!("could not find end of `enum Commands`");
    }

    let remainder = &source[start..end];
    let variant_re = Regex::new(r"(?m)^\s*([A-Z][A-Za-z0-9_]*)\s*\{$")?;
    for capture in variant_re.captures_iter(remainder) {
        commands.push(snake_case(&capture[1]));
    }

    if commands.is_empty() {
        bail!("no command variants parsed from enum Commands");
    }

    Ok(commands)
}

fn parse_error_code_variant_count(source: &str) -> Result<usize> {
    Ok(parse_error_code_variants(source)?.len())
}

fn parse_error_index_count(source: &str) -> Result<usize> {
    let re = Regex::new(r"All\s+(\d+)\s+stable error codes across")?;
    if let Some(cap) = re.captures(source) {
        let count = cap[1].parse::<usize>()?;
        if count == 0 {
            bail!("error-code count declared as zero");
        }
        return Ok(count);
    }
    bail!("could not find stable error-code count declaration in docs/reference/ERROR_CODES.md");
}

fn parse_floor_value(policy_source: &str, label: &str) -> Result<f64> {
    let target = label.to_ascii_lowercase();
    let floor_re = Regex::new(r"absolute\s+floor[^0-9]*?(\d+(?:\.\d+)?)")?;
    for line in policy_source.lines() {
        let lower = line.to_ascii_lowercase();
        if !lower.contains(&target) || !lower.contains("absolute floor") {
            continue;
        }
        let Some(cap) = floor_re.captures(&lower) else {
            continue;
        };
        return cap[1]
            .parse::<f64>()
            .context("parsing performance floor value from policy");
    }
    bail!("missing {label} absolute floor in policy")
}

fn parse_copybook_dependency_versions(source: &str) -> Result<Vec<String>> {
    let re = Regex::new(r#"(?m)^\s*copybook\s*=\s*"([^"]+)""#)
        .context("building copybook dependency regex")?;
    Ok(re
        .captures_iter(source)
        .map(|capture| capture[1].to_string())
        .collect())
}

fn symmetric_diff(left: &BTreeSet<String>, right: &BTreeSet<String>) -> (Vec<String>, Vec<String>) {
    let mut left_only = Vec::new();
    let mut right_only = Vec::new();

    for item in left {
        if !right.contains(item) {
            left_only.push(item.clone());
        }
    }
    for item in right {
        if !left.contains(item) {
            right_only.push(item.clone());
        }
    }

    (left_only, right_only)
}

fn cargo_workspace_toml() -> Result<toml::Value> {
    let source = fs::read_to_string("Cargo.toml").context("loading Cargo.toml")?;
    Ok(toml::from_str(&source)?)
}

fn workspace_version(workspace: &toml::Value) -> Result<String> {
    let version = workspace
        .get("workspace")
        .and_then(|workspace| workspace.get("package"))
        .and_then(|package| package.get("version"))
        .and_then(|version| version.as_str())
        .ok_or_else(|| anyhow::anyhow!("missing workspace.package.version"))?;
    Ok(version.to_string())
}

fn workspace_msrv(workspace: &toml::Value) -> Result<String> {
    let rust_version = workspace
        .get("workspace")
        .and_then(|workspace| workspace.get("package"))
        .and_then(|package| package.get("rust-version"))
        .and_then(|rust_version| rust_version.as_str())
        .ok_or_else(|| anyhow::anyhow!("missing workspace.package.rust-version"))?;
    Ok(rust_version.to_string())
}

fn snake_case(value: &str) -> String {
    let mut output = String::new();
    for (index, ch) in value.chars().enumerate() {
        if ch.is_uppercase() && index > 0 {
            output.push('_');
        }
        output.push(ch.to_ascii_lowercase());
    }
    output
}

#[cfg(test)]
mod tests {
    use std::collections::{BTreeMap, BTreeSet};
    use std::sync::{Mutex, OnceLock};

    use super::*;

    #[expect(
        clippy::unnecessary_wraps,
        reason = "Verifier callbacks share the Result-returning function signature"
    )]
    fn ok() -> Result<()> {
        Ok(())
    }

    fn scaffold_record_pipeline_paths(root: &Path) {
        for rel in RECORD_PIPELINE_SOURCE_PATHS {
            std::fs::create_dir_all(root.join(rel).join("src")).unwrap();
            std::fs::write(root.join(rel).join("src/code.rs"), b"fn code() {}\n").unwrap();
            std::fs::write(root.join(rel).join("Cargo.toml"), b"[package]\n").unwrap();
        }
        let status = Command::new("git")
            .current_dir(root)
            .args(["init", "--quiet"])
            .status()
            .unwrap();
        assert!(status.success());
        let status = Command::new("git")
            .current_dir(root)
            .args(["config", "core.autocrlf", "false"])
            .status()
            .unwrap();
        assert!(status.success());
        let status = Command::new("git")
            .current_dir(root)
            .args(["add", "--"])
            .args(RECORD_PIPELINE_SOURCE_PATHS)
            .status()
            .unwrap();
        assert!(status.success());
    }

    fn record_pipeline_registry(top_level: &str) -> String {
        format!(
            "schema_version = 1\nscope = \"fixed-rdw-pipeline\"\n{top_level}\n\n[[scenarios]]\nid = \"format.fixed.basic\"\nrecord_formats = [\"fixed\"]\napi_tests = [\"crates/copybook-codec/tests/test.rs::works\"]\ncli_tests = []\nerror_codes = []\ncli_commands = []\nknown_limitation = \"none\"\n"
        )
    }

    #[test]
    fn record_pipeline_digest_is_deterministic() {
        let temp = tempfile::tempdir().unwrap();
        scaffold_record_pipeline_paths(temp.path());

        let first = compute_record_pipeline_digest(temp.path()).unwrap();
        let second = compute_record_pipeline_digest(temp.path()).unwrap();

        assert_eq!(first, second);
        assert_eq!(first.len(), 64);
    }

    #[test]
    fn record_pipeline_digest_detects_behavior_affecting_manifest_change() {
        let temp = tempfile::tempdir().unwrap();
        scaffold_record_pipeline_paths(temp.path());
        let before = compute_record_pipeline_digest(temp.path()).unwrap();

        std::fs::write(
            temp.path().join("crates/copybook-cli/Cargo.toml"),
            b"[package]\n[features]\ndefault = [\"different-runtime\"]\n",
        )
        .unwrap();
        let status = Command::new("git")
            .current_dir(temp.path())
            .args(["add", "--", "crates/copybook-cli/Cargo.toml"])
            .status()
            .unwrap();
        assert!(status.success());

        let after = compute_record_pipeline_digest(temp.path()).unwrap();
        assert_ne!(before, after);
    }

    #[test]
    fn record_pipeline_digest_ignores_untracked_and_ignored_files() {
        let temp = tempfile::tempdir().unwrap();
        scaffold_record_pipeline_paths(temp.path());
        let before = compute_record_pipeline_digest(temp.path()).unwrap();

        std::fs::write(
            temp.path().join("crates/copybook-codec/review-proof.tmp"),
            b"local review artifact\n",
        )
        .unwrap();
        std::fs::create_dir_all(temp.path().join("crates/copybook-codec/target")).unwrap();
        std::fs::write(
            temp.path().join("crates/copybook-codec/target/output.bin"),
            b"ignored build artifact\n",
        )
        .unwrap();

        let after = compute_record_pipeline_digest(temp.path()).unwrap();
        assert_eq!(before, after);
    }

    #[test]
    fn record_pipeline_digest_ignores_markdown_files() {
        let temp = tempfile::tempdir().unwrap();
        scaffold_record_pipeline_paths(temp.path());
        let before = compute_record_pipeline_digest(temp.path()).unwrap();

        std::fs::write(
            temp.path().join("crates/copybook-cli/README.md"),
            b"# docs-only change\n",
        )
        .unwrap();
        let status = Command::new("git")
            .current_dir(temp.path())
            .args(["add", "--", "crates/copybook-cli/README.md"])
            .status()
            .unwrap();
        assert!(status.success());

        let after = compute_record_pipeline_digest(temp.path()).unwrap();
        assert_eq!(before, after);
    }

    #[test]
    fn record_pipeline_digest_detects_source_change() {
        let temp = tempfile::tempdir().unwrap();
        scaffold_record_pipeline_paths(temp.path());
        let before = compute_record_pipeline_digest(temp.path()).unwrap();

        std::fs::write(
            temp.path().join("crates/copybook-codec/src/code.rs"),
            b"fn code() { changed(); }\n",
        )
        .unwrap();
        let status = Command::new("git")
            .current_dir(temp.path())
            .args(["add", "--", "crates/copybook-codec/src/code.rs"])
            .status()
            .unwrap();
        assert!(status.success());

        let after = compute_record_pipeline_digest(temp.path()).unwrap();
        assert_ne!(before, after);
    }

    #[test]
    fn record_pipeline_digest_missing_path_errors() {
        let temp = tempfile::tempdir().unwrap();
        assert!(compute_record_pipeline_digest(temp.path()).is_err());
    }

    #[test]
    fn record_pipeline_digest_rejects_non_utf8_git_path() {
        let error = parse_tracked_record_pipeline_paths(
            b"100644 0123456789012345678901234567890123456789 0\tcrates/copybook-codec/bad-\xff\0",
        )
        .unwrap_err();
        assert!(error.to_string().contains("not valid UTF-8"));
    }

    #[test]
    fn record_pipeline_digest_rejects_tracked_symlink_mode() {
        let error = parse_tracked_record_pipeline_paths(
            b"120000 0123456789012345678901234567890123456789 0\tcrates/copybook-codec/src/linked.rs\0",
        )
        .unwrap_err();
        assert!(error.to_string().contains("symbolic link"));
    }

    #[test]
    fn record_pipeline_digest_rejects_unstaged_gated_change() {
        let temp = tempfile::tempdir().unwrap();
        scaffold_record_pipeline_paths(temp.path());
        std::fs::write(
            temp.path().join("crates/copybook-codec/src/code.rs"),
            b"fn unstaged() {}\n",
        )
        .unwrap();

        let error = compute_record_pipeline_digest(temp.path()).unwrap_err();
        assert!(error.to_string().contains("unstaged changes"));
    }

    #[test]
    fn record_pipeline_digest_length_framing_is_unambiguous() {
        use sha2::Digest as _;

        let path_a = "crates/copybook-codec/a";
        let path_b = "crates/copybook-codec/b";
        let mut one_file = sha2::Sha256::new();
        update_record_pipeline_digest(
            &mut one_file,
            path_a,
            "100644",
            format!("\0{path_b}\0").as_bytes(),
        )
        .unwrap();

        let mut two_files = sha2::Sha256::new();
        update_record_pipeline_digest(&mut two_files, path_a, "100644", b"").unwrap();
        update_record_pipeline_digest(&mut two_files, path_b, "100644", b"").unwrap();

        assert_ne!(one_file.finalize(), two_files.finalize());
    }

    #[test]
    fn record_pipeline_registry_sync_updates_only_exact_top_level_keys() {
        let source = record_pipeline_registry(
            "  content_digest = \"old\"\ncontent_digest_extra = \"preserve\"\nverified_against_extra = \"preserve\"\nverified_against = \"legacy\"",
        );
        let updated = update_record_pipeline_registry(&source, &"d".repeat(64)).unwrap();

        assert!(updated.contains(&format!("  content_digest = \"{}\"", "d".repeat(64))));
        assert_eq!(updated.matches("content_digest =").count(), 1);
        assert!(updated.contains("content_digest_extra = \"preserve\""));
        assert!(updated.contains("verified_against_extra = \"preserve\""));
        assert!(!updated.contains("verified_against = \"legacy\""));

        let legacy = record_pipeline_registry("verified_against = \"legacy\"");
        let migrated = update_record_pipeline_registry(&legacy, &"e".repeat(64)).unwrap();
        assert_eq!(migrated.matches("content_digest =").count(), 1);
        assert!(!migrated.contains("verified_against = \"legacy\""));
    }

    #[test]
    fn record_pipeline_registry_sync_rejects_malformed_or_incomplete_input() {
        let malformed = "schema_version = 1\nscope = \"fixed-rdw-pipeline\"\nnot valid\n";
        assert!(update_record_pipeline_registry(malformed, &"d".repeat(64)).is_err());

        let missing_scope =
            record_pipeline_registry("").replace("scope = \"fixed-rdw-pipeline\"\n", "");
        assert!(update_record_pipeline_registry(&missing_scope, &"d".repeat(64)).is_err());
    }

    #[test]
    fn record_pipeline_registry_rejects_conflicting_or_missing_anchor() {
        assert!(validate_record_pipeline_anchor_selection(Some("digest"), Some("commit")).is_err());
        assert!(validate_record_pipeline_anchor_selection(None, None).is_err());
        assert!(validate_record_pipeline_anchor_selection(Some("digest"), None).is_ok());
        assert!(validate_record_pipeline_anchor_selection(None, Some("commit")).is_ok());
    }

    #[test]
    fn version_tokens_finds_release_shapes() {
        assert_eq!(version_tokens("Engineering Preview v0.5.0"), vec!["0.5.0"]);
        assert_eq!(version_tokens("| 0.5.x | supported |"), vec!["0.5.x"]);
        assert_eq!(
            version_tokens("Preview (v0.5.0) and (v0.4.3)"),
            vec!["0.5.0", "0.4.3"]
        );
        assert!(version_tokens("Engineering Preview, no version here").is_empty());
        // A bare integer is not a version.
        assert!(version_tokens("supports 63 error codes").is_empty());
    }

    #[test]
    fn status_versioning_matches_the_workspace_version() {
        // The repository's own status lines must already agree.
        verify_status_versioning().expect("status lines name the workspace version");
    }

    #[test]
    fn status_version_targets_all_exist_and_declare_status() {
        let mut problems = Vec::new();
        for target in STATUS_VERSION_TARGETS {
            let path = workspace_root().join(target);
            match fs::read_to_string(&path) {
                Ok(source) if source.contains("Engineering Preview") => {}
                Ok(_) => problems.push(format!("{target} no longer declares a release status")),
                Err(err) => problems.push(format!("{target} is unreadable: {err}")),
            }
        }
        assert!(
            problems.is_empty(),
            "drop these from STATUS_VERSION_TARGETS or restore the claim: {}",
            problems.join("; ")
        );
    }

    #[test]
    fn facade_dependency_invariant_accepts_forwarding_alias_without_dependency() {
        let lib_modules = BTreeSet::from([
            "codec".to_string(),
            "determinism".to_string(),
            "options".to_string(),
        ]);
        let dependency_modules = BTreeSet::from(["codec".to_string(), "options".to_string()]);

        assert!(
            verify_facade_module_dependency_invariant(
                &lib_modules,
                &dependency_modules,
                &["determinism"],
                &[],
                &["overflow"],
            )
            .is_ok()
        );
    }

    #[test]
    fn facade_dependency_invariant_accepts_dependency_served_through_nested_module() {
        let lib_modules = BTreeSet::from(["codec".to_string(), "framing".to_string()]);
        let dependency_modules = BTreeSet::from(["codec".to_string(), "fixed".to_string()]);

        assert!(
            verify_facade_module_dependency_invariant(
                &lib_modules,
                &dependency_modules,
                &["framing"],
                &["fixed"],
                &["overflow"],
            )
            .is_ok()
        );
    }

    #[test]
    fn facade_dependency_invariant_rejects_dependency_without_facade_module() {
        let lib_modules = BTreeSet::from(["codec".to_string(), "options".to_string()]);
        let dependency_modules = BTreeSet::from([
            "codec".to_string(),
            "determinism".to_string(),
            "options".to_string(),
        ]);

        assert!(
            verify_facade_module_dependency_invariant(
                &lib_modules,
                &dependency_modules,
                &["determinism"],
                &[],
                &["overflow"],
            )
            .is_err()
        );
    }

    #[test]
    fn facade_dependency_invariant_rejects_restored_retired_module() {
        let lib_modules = BTreeSet::from(["codec".to_string(), "overflow".to_string()]);
        let dependency_modules = BTreeSet::from(["codec".to_string()]);

        let err = verify_facade_module_dependency_invariant(
            &lib_modules,
            &dependency_modules,
            &[],
            &[],
            &["overflow", "utils"],
        )
        .unwrap_err();
        assert!(
            err.to_string().contains("restores retired modules"),
            "unexpected error: {err}"
        );
    }

    fn failing() -> Result<()> {
        bail!("boom");
    }

    #[test]
    fn run_checks_reports_named_failure() {
        let checks: [Verifier; 2] = [("ok", ok), ("failing-step", failing)];

        let err = run_checks(&checks).unwrap_err();
        let message = err.to_string();
        assert!(message.contains("failing-step"));
        assert!(message.contains("boom"));
    }

    static ORDER: OnceLock<Mutex<Vec<&'static str>>> = OnceLock::new();

    fn with_order() -> &'static Mutex<Vec<&'static str>> {
        ORDER.get_or_init(|| Mutex::new(Vec::new()))
    }

    #[expect(
        clippy::unnecessary_wraps,
        reason = "Order probes share the Result-returning verifier signature"
    )]
    fn record_order(name: &'static str) -> Result<()> {
        with_order().lock().unwrap().push(name);
        Ok(())
    }

    fn order_alpha() -> Result<()> {
        record_order("alpha")
    }

    fn order_bravo() -> Result<()> {
        record_order("bravo")
    }

    fn order_charlie() -> Result<()> {
        record_order("charlie")
    }

    #[test]
    fn run_checks_reports_all_failures() {
        // #992: independent failures must aggregate in one invocation
        // instead of stopping at the first.
        let checks: [Verifier; 3] = [
            ("ok", ok),
            ("failing-step", failing),
            ("also-failing", failing),
        ];
        let err = run_checks(&checks).expect_err("failing checks must fail");
        let message = err.to_string();
        assert!(message.contains("failing-step"), "{message}");
        assert!(message.contains("also-failing"), "{message}");
        assert!(message.contains("2 check(s) failed"), "{message}");
    }

    #[test]
    fn run_checks_is_deterministic() {
        {
            with_order().lock().unwrap().clear();
        }

        let checks: [Verifier; 3] = [
            ("alpha", order_alpha),
            ("bravo", order_bravo),
            ("charlie", order_charlie),
        ];

        assert!(run_checks(&checks).is_ok());

        let observed = with_order().lock().unwrap().clone();
        assert_eq!(observed, vec!["alpha", "bravo", "charlie"]);
    }

    #[test]
    fn parse_error_index_from_docs() {
        let source = "##\nAll 63 stable error codes across 10 families:";
        assert_eq!(parse_error_index_count(source).unwrap(), 63);
    }

    #[test]
    fn parse_error_code_variant_count_supports_discriminants_and_comments() {
        let source = r#"pub enum ErrorCode {
    CBK001_ORDINAL = 1,
    CBK002_COMMENTS = 2, // explicit discriminant with comment
    CBK003_FLAG, // plain variant
}"#;

        assert_eq!(
            parse_error_code_variants(source).unwrap(),
            vec![
                "CBK001_ORDINAL".to_string(),
                "CBK002_COMMENTS".to_string(),
                "CBK003_FLAG".to_string(),
            ]
        );
        assert_eq!(parse_error_code_variant_count(source).unwrap(), 3);
    }

    #[test]
    fn parse_error_code_variants_is_line_ending_invariant_for_final_member() {
        let lf = "pub enum ErrorCode {\n    CBK001_FIRST,\n    CBK002_FINAL,\n}\n";
        let crlf = lf.replace('\n', "\r\n");
        let expected = vec!["CBK001_FIRST".to_string(), "CBK002_FINAL".to_string()];

        assert_eq!(parse_error_code_variants(lf).unwrap(), expected);
        assert_eq!(parse_error_code_variants(&crlf).unwrap(), expected);
        assert_eq!(parse_error_code_variant_count(lf).unwrap(), expected.len());
        assert_eq!(
            parse_error_code_variant_count(&crlf).unwrap(),
            expected.len()
        );
    }

    #[test]
    fn parse_error_code_variants_ignores_braces_outside_enum_syntax() {
        let lf = r###"pub enum ErrorCode {
    /// A doc comment containing } and { braces.
    #[doc = "an attribute string containing } and {"]
    #[doc = "an ordinary string with an escaped quote: \"
       }
       and more content"]
    #[doc = r#"a raw attribute string containing
       " and a delimiter-looking line:
       }
       {"#]
    #[parser_fixture = br##"a byte raw string containing
       " and }# without the two-hash terminator,
       }
       plus more content"##]
    CBK001_FIRST,
    /* A block comment starts with {
       /* nested } and { block comment */
       } and neither brace is an enum delimiter. */
    CBK002_FINAL, // trailing } comment
} /* actual enum terminator with a multiline trailing comment
*/
CBK999_OUTSIDE,
"###;
        let crlf = lf.replace('\n', "\r\n");
        let expected = vec!["CBK001_FIRST".to_string(), "CBK002_FINAL".to_string()];

        assert_eq!(parse_error_code_variants(lf).unwrap(), expected);
        assert_eq!(parse_error_code_variants(&crlf).unwrap(), expected);
        assert_eq!(parse_error_code_variant_count(lf).unwrap(), expected.len());
        assert_eq!(
            parse_error_code_variant_count(&crlf).unwrap(),
            expected.len()
        );
    }

    #[test]
    fn parse_error_code_variants_rejects_missing_or_empty_enum() {
        assert!(parse_error_code_variants("pub enum Other { CBK001_VALUE, }").is_err());
        assert!(parse_error_code_variants("pub enum ErrorCode {\n").is_err());
        assert!(parse_error_code_variants("pub enum ErrorCode {\n}\n").is_err());
        assert!(
            parse_error_code_variants(
                "pub enum ErrorCode {\n    CBK001_VALID,\n};\nimpl Outside {\n}\nCBK999_OUTSIDE,\n"
            )
            .is_err()
        );
        assert!(
            parse_error_code_variants(
                "pub enum ErrorCode {\n    CBK001_VALID,\n},\n}\nCBK999_OUTSIDE,\n"
            )
            .is_err()
        );
        assert!(
            parse_error_code_variants(
                "pub enum ErrorCode {\n    CBK001_VALID,\n    CBK002_MISSING_COMMA\n}\n"
            )
            .is_err()
        );
    }

    #[test]
    fn parse_stable_contract_exit_code_tags() {
        let source = r#"pub enum ExitCode {
    Ok = 0,
    Unknown = 1,
    Data = 2,
    Encode = 3,
    Format = 4,
    Internal = 5,
}"#;

        let inventory = parse_exit_code_inventory(source).unwrap();
        assert_eq!(
            inventory.variants,
            vec!["Data", "Encode", "Format", "Internal", "Ok", "Unknown"]
        );
        assert_eq!(inventory.tags, vec!["CBKD", "CBKE", "CBKF", "CBKI"]);
    }

    #[test]
    fn parse_cli_reference_env_contracts_ignores_partial_prefix() {
        let source = "- `COPYBOOK_STRICT_POLICY` and `COPYBOOK_FF_SIGN_SEPARATE`";
        let vars = parse_cli_reference_env_contracts(source).unwrap();
        assert_eq!(
            vars,
            vec!["COPYBOOK_FF_SIGN_SEPARATE", "COPYBOOK_STRICT_POLICY"]
        );
    }

    #[test]
    fn diff_contracts_reports_removed_and_added_contract_items() {
        let baseline = StableSurfaceContractManifest {
            schema_version: "1.0.0".to_string(),
            generated_at: "baseline".to_string(),
            generated_by: "baseline".to_string(),
            source_revision: "baseline".to_string(),
            source_paths: vec!["crates/copybook-core/src/lib.rs".to_string()],
            cli: ContractCliInventory {
                commands: vec!["decode".to_string()],
                options: vec!["input".to_string()],
                env_vars: vec!["COPYBOOK_STRICT_POLICY".to_string()],
            },
            error: ContractErrorInventory {
                variants: vec!["CBK001".to_string()],
            },
            exit_code: ContractExitCodeInventory {
                variants: vec!["Data".to_string()],
                tags: vec!["CBKD".to_string()],
            },
            jsonl: ContractJsonlInventory {
                schema_keys: vec!["schema".to_string()],
                required_keys: vec!["schema".to_string()],
                pattern_properties: vec!["^prefix_".to_string()],
                compatibility_keys: vec!["raw_b64".to_string()],
            },
            raw_capture: ContractRawCaptureInventory {
                modes: vec!["Off".to_string()],
                emitted_keys: vec!["__raw_b64".to_string()],
            },
        };

        let current = StableSurfaceContractManifest {
            schema_version: "1.0.0".to_string(),
            generated_at: "current".to_string(),
            generated_by: "current".to_string(),
            source_revision: "current".to_string(),
            source_paths: vec!["crates/copybook-cli/src/main.rs".to_string()],
            cli: ContractCliInventory {
                commands: vec!["decode".to_string(), "parse".to_string()],
                options: vec!["input".to_string()],
                env_vars: vec!["COPYBOOK_STRICT_POLICY".to_string()],
            },
            error: ContractErrorInventory {
                variants: vec!["CBK001".to_string(), "CBK002".to_string()],
            },
            exit_code: ContractExitCodeInventory {
                variants: vec!["Data".to_string(), "Encode".to_string()],
                tags: vec!["CBKD".to_string(), "CBKE".to_string()],
            },
            jsonl: ContractJsonlInventory {
                schema_keys: vec!["schema".to_string()],
                required_keys: vec!["schema".to_string(), "record_index".to_string()],
                pattern_properties: vec!["^prefix_".to_string()],
                compatibility_keys: vec!["raw_b64".to_string()],
            },
            raw_capture: ContractRawCaptureInventory {
                modes: vec!["Field".to_string()],
                emitted_keys: vec!["__raw_b64".to_string()],
            },
        };

        let deltas = diff_contracts(&baseline, &current);
        assert!(
            deltas
                .removed
                .iter()
                .all(|item| item.category != "cli.command")
        );
        assert!(
            deltas
                .added
                .iter()
                .any(|item| { item.category == "cli.command" && item.item == "parse" })
        );
        assert!(
            deltas
                .added
                .iter()
                .any(|item| { item.category == "error-code" && item.item == "CBK002" })
        );
        assert!(!deltas.removed.is_empty());
        assert!(!deltas.added.is_empty());
    }

    fn simple_contract_manifest(
        commands: &[&str],
        error_codes: &[&str],
        exit_variants: &[&str],
        exit_tags: &[&str],
    ) -> StableSurfaceContractManifest {
        StableSurfaceContractManifest {
            schema_version: "1.0.0".to_string(),
            generated_at: "current".to_string(),
            generated_by: "current".to_string(),
            source_revision: "current".to_string(),
            source_paths: STABLE_CONTRACT_SOURCE_PATHS
                .iter()
                .map(ToString::to_string)
                .collect(),
            cli: ContractCliInventory {
                commands: commands
                    .iter()
                    .map(|command| (*command).to_string())
                    .collect(),
                options: vec!["input".to_string()],
                env_vars: vec!["COPYBOOK_STRICT_POLICY".to_string()],
            },
            error: ContractErrorInventory {
                variants: error_codes
                    .iter()
                    .map(|error| (*error).to_string())
                    .collect(),
            },
            exit_code: ContractExitCodeInventory {
                variants: exit_variants
                    .iter()
                    .map(|variant| (*variant).to_string())
                    .collect(),
                tags: exit_tags.iter().map(|tag| (*tag).to_string()).collect(),
            },
            jsonl: ContractJsonlInventory {
                schema_keys: vec!["schema".to_string()],
                required_keys: vec!["schema".to_string()],
                pattern_properties: vec!["^prefix_".to_string()],
                compatibility_keys: vec!["raw_b64".to_string()],
            },
            raw_capture: ContractRawCaptureInventory {
                modes: vec!["Off".to_string()],
                emitted_keys: vec!["__raw_b64".to_string()],
            },
        }
    }

    #[test]
    fn verify_contracts_with_strictness_allows_added_items_when_non_strict() {
        let baseline = simple_contract_manifest(&["decode"], &["CBK001"], &["Data"], &["CBKD"]);
        let current =
            simple_contract_manifest(&["decode", "parse"], &["CBK001"], &["Data"], &["CBKD"]);

        assert!(verify_contracts_with_strictness(&baseline, &current, false).is_ok());
    }

    #[test]
    fn verify_contracts_with_strictness_rejects_added_items_when_strict() {
        let baseline = simple_contract_manifest(&["decode"], &["CBK001"], &["Data"], &["CBKD"]);
        let current =
            simple_contract_manifest(&["decode", "parse"], &["CBK001"], &["Data"], &["CBKD"]);

        let err = verify_contracts_with_strictness(&baseline, &current, true).unwrap_err();
        assert!(
            err.to_string()
                .contains("stable-contract inventory has incompatible changes")
        );
    }

    #[test]
    fn verify_contracts_with_strictness_rejects_removed_items_when_non_strict() {
        let baseline = simple_contract_manifest(
            &["decode", "parse"],
            &["CBK001", "CBK002"],
            &["Data", "Encode"],
            &["CBKD", "CBKE"],
        );
        let current = simple_contract_manifest(&["decode"], &["CBK001"], &["Data"], &["CBKD"]);

        let err = verify_contracts_with_strictness(&baseline, &current, false).unwrap_err();
        assert!(
            err.to_string()
                .contains("stable-contract inventory has breaking changes")
        );
    }

    #[test]
    fn parse_copybook_versions_from_snippet() {
        let source = "[dependencies]\ncopybook = \"0.4.5\"\n";
        assert_eq!(
            parse_copybook_dependency_versions(source).unwrap(),
            vec!["0.4.5"]
        );
    }

    #[test]
    fn parse_cli_command_variants_from_snippet() {
        let source = "enum Commands {\n    Parse {\n    }\n    Decode {\n    }\n}\n";
        let commands = parse_cli_command_variants(source).unwrap();
        assert_eq!(commands, vec!["parse", "decode"]);
    }

    fn metadata_package(
        name: &str,
        id: &str,
        publish: Option<Value>,
        features: &[&str],
    ) -> CargoMetadataPackage {
        let mut feature_map = BTreeMap::new();
        for feature in features {
            feature_map.insert((*feature).to_string(), Value::Array(vec![]));
        }

        CargoMetadataPackage {
            id: id.to_string(),
            name: name.to_string(),
            publish,
            features: feature_map,
        }
    }

    fn package_entry(
        name: &str,
        class: &str,
        publish: bool,
        features: Vec<StabilityFeature>,
    ) -> StabilityPackage {
        StabilityPackage {
            name: name.to_string(),
            publish,
            class: class.to_string(),
            stability_statement: format!("{name} surface class {class}"),
            limitations: if class == "beta" || class == "experimental" {
                vec!["Documented stability limitations".to_string()]
            } else {
                Vec::new()
            },
            graduation_criteria: if class == "beta" || class == "experimental" {
                vec!["Graduation criteria are satisfied in planning".to_string()]
            } else {
                Vec::new()
            },
            source_of_truth: vec!["docs/STABILITY_GUARANTEES.md".to_string()],
            features,
        }
    }

    fn feature_entry(name: &str, class: &str) -> StabilityFeature {
        StabilityFeature {
            name: name.to_string(),
            class: class.to_string(),
            stability_statement: format!("{name} feature class {class}"),
            limitations: if class == "beta" || class == "experimental" {
                vec!["Documented feature limitations".to_string()]
            } else {
                Vec::new()
            },
            graduation_criteria: if class == "beta" || class == "experimental" {
                vec!["Feature graduation criteria".to_string()]
            } else {
                Vec::new()
            },
        }
    }

    #[test]
    fn verify_stability_registry_catches_unknown_package() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![package_entry("copybook", "stable", true, vec![])],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_unknown_feature() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string(), "id-charset".to_string()],
            packages: vec![
                metadata_package("copybook-core", "id-core", None, &[]),
                metadata_package("copybook-charset", "id-charset", None, &["clap"]),
            ],
        };

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![
                package_entry("copybook-core", "stable", true, vec![]),
                package_entry(
                    "copybook-charset",
                    "stable",
                    true,
                    vec![feature_entry("unknown", "internal-dev-only")],
                ),
            ],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_publish_mismatch() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package(
                "copybook-core",
                "id-core",
                Some(Value::Bool(false)),
                &[],
            )],
        };

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![package_entry("copybook-core", "stable", true, vec![])],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_invalid_class() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let mut entry = package_entry("copybook-core", "stable", true, vec![]);
        entry.class = "deprecated".to_string();
        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![entry],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_beta_without_contracts() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let mut entry = package_entry("copybook-core", "beta", true, vec![]);
        entry.limitations.clear();
        entry.graduation_criteria.clear();
        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![entry],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_duplicate_package_entries() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![
                package_entry("copybook-core", "stable", true, vec![]),
                package_entry("copybook-core", "stable", true, vec![]),
            ],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_duplicate_feature_entries() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package(
                "copybook-core",
                "id-core",
                None,
                &["audit", "comprehensive-tests"],
            )],
        };

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![package_entry(
                "copybook-core",
                "stable",
                true,
                vec![
                    feature_entry("audit", "experimental"),
                    feature_entry("audit", "internal-dev-only"),
                ],
            )],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_missing_source_of_truth() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let mut entry = package_entry("copybook-core", "stable", true, vec![]);
        entry.source_of_truth.clear();

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![entry],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_nonexistent_source_of_truth_path() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let mut entry = package_entry("copybook-core", "stable", true, vec![]);
        entry.source_of_truth = vec!["docs/does_not_exist.md".to_string()];

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![entry],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_catches_schema_version_mismatch() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let registry = StabilityRegistry {
            schema_version: "2.0.0".to_string(),
            packages: vec![package_entry("copybook-core", "stable", true, vec![])],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_matches_current_workspace() {
        let registry = load_stability_registry().expect("failed to load surface registry");
        let metadata = load_cargo_metadata().expect("failed to load cargo metadata");

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_ok());
    }

    #[test]
    fn verify_stability_registry_rejects_placeholder_text() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string()],
            packages: vec![metadata_package("copybook-core", "id-core", None, &[])],
        };

        let mut entry = package_entry("copybook-core", "stable", true, vec![]);
        entry.stability_statement = "TBD".to_string();

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![entry],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_err());
    }

    #[test]
    fn verify_stability_registry_accepts_valid_minimal_inventory() {
        let metadata = CargoMetadata {
            workspace_members: vec!["id-core".to_string(), "id-charset".to_string()],
            packages: vec![
                metadata_package(
                    "copybook-core",
                    "id-core",
                    None,
                    &["audit", "comprehensive-tests"],
                ),
                metadata_package(
                    "copybook-charset",
                    "id-charset",
                    None,
                    &["clap", "comprehensive-tests"],
                ),
            ],
        };

        let registry = StabilityRegistry {
            schema_version: STABILITY_SCHEMA_VERSION.to_string(),
            packages: vec![
                package_entry(
                    "copybook-core",
                    "stable",
                    true,
                    vec![
                        feature_entry("audit", "experimental"),
                        feature_entry("comprehensive-tests", "internal-dev-only"),
                    ],
                ),
                package_entry(
                    "copybook-charset",
                    "stable",
                    true,
                    vec![
                        feature_entry("clap", "beta"),
                        feature_entry("comprehensive-tests", "internal-dev-only"),
                    ],
                ),
            ],
        };

        assert!(verify_stability_registry_against_metadata(&registry, &metadata).is_ok());
    }

    #[test]
    fn verify_deprecation_audit_coverage() {
        let discovered =
            collect_deprecated_api_inventory().expect("collect deprecated declarations");
        // The 0.6 facade aliases, the 0.6 crate shims, and the 0.4.3 RDW
        // constructors were removed in 0.7; only the retained 0.5.0 Arrow
        // legacy surface remains deprecated.
        assert_eq!(
            discovered.len(),
            6,
            "deprecated inventory changed; update the pinned set below",
        );
        let discovered_keys: BTreeSet<String> = discovered
            .iter()
            .map(|item| format!("{}:{}", item.path, item.symbol))
            .collect();

        assert!(
            discovered_keys.contains("crates/copybook-arrow/src/legacy.rs:json_type_to_arrow"),
            "missing json_type_to_arrow"
        );
        assert!(
            discovered_keys.contains("crates/copybook-arrow/src/legacy.rs:json_to_schema"),
            "missing json_to_schema"
        );
        assert!(
            discovered_keys.contains("crates/copybook-arrow/src/legacy.rs:json_value_to_array"),
            "missing json_value_to_array"
        );
        assert!(
            discovered_keys.contains("crates/copybook-arrow/src/legacy.rs:json_to_record_batch"),
            "missing json_to_record_batch"
        );
        assert!(
            discovered_keys.contains("crates/copybook-arrow/src/legacy.rs:LegacyArrowWriter"),
            "missing LegacyArrowWriter"
        );
        assert!(
            discovered_keys.contains("crates/copybook-arrow/src/legacy.rs:LegacyParquetFileWriter"),
            "missing LegacyParquetFileWriter"
        );
    }

    #[test]
    fn verify_deprecation_audit_report_matches_discovered_inventory() {
        let discovered =
            collect_deprecated_api_inventory().expect("collect deprecated declarations");
        let report = load_deprecation_audit_report().expect("load deprecation audit report");

        let discovered_keys: BTreeSet<String> = discovered
            .iter()
            .map(|item| format!("{}:{}", item.path, item.symbol))
            .collect();
        let report_keys: BTreeSet<String> = report
            .items
            .iter()
            .map(|item| format!("{}:{}", item.path, item.symbol))
            .collect();

        assert_eq!(
            discovered_keys, report_keys,
            "deprecation report keys do not match discovered deprecated declarations"
        );

        assert!(
            !report.items.is_empty(),
            "deprecation audit report is empty"
        );
        for item in report.items {
            assert!(!item.deprecated_since.trim().is_empty());
            assert!(!item.replacement.trim().is_empty());
            assert!(!item.migration_example.trim().is_empty());
            assert!(!item.planned_removal.trim().is_empty());
            assert!(!item.compatibility_impact.trim().is_empty());
            assert!(!item.note.trim().is_empty());
        }
    }

    #[test]
    fn verify_surface_deprecation_audit_required_surfaces_are_present() {
        let report =
            load_surface_deprecation_audit_report().expect("load surface deprecation audit report");
        assert!(
            !report.entries.is_empty(),
            "surface deprecation audit report is empty"
        );

        let mut seen = BTreeSet::new();
        for entry in report.entries {
            assert!(
                SURFACE_DEPRECATION_SURFACES.contains(&entry.surface.as_str()),
                "unexpected surface `{}` in surface deprecation audit",
                entry.surface
            );
            seen.insert(entry.surface.clone());
            assert!(
                SURFACE_DEPRECATION_STATES.contains(&entry.state.as_str()),
                "unexpected state `{}` for surface `{}`",
                entry.state,
                entry.surface
            );
        }

        for surface in SURFACE_DEPRECATION_SURFACES {
            assert!(
                seen.contains(surface),
                "missing required surface `{surface}` from surface deprecation audit"
            );
        }
    }

    #[test]
    fn verify_surface_deprecation_audit_output_keys_are_included() {
        let report =
            load_surface_deprecation_audit_report().expect("load surface deprecation audit report");
        let output_deprecated_keys: BTreeSet<String> = report
            .entries
            .into_iter()
            .filter(|entry| entry.surface == "output" && entry.state == "deprecated")
            .map(|entry| entry.symbol)
            .collect();

        assert!(
            output_deprecated_keys.contains("__schema_id"),
            "surface deprecation audit missing deprecated output key `__schema_id`"
        );
        assert!(
            output_deprecated_keys.contains("__raw_b64"),
            "surface deprecation audit missing deprecated output key `__raw_b64`"
        );
    }

    #[test]
    fn record_pipeline_registry_rejects_missing_required_fields() {
        let result = toml::from_str::<RecordPipelineEvidence>(
            "schema_version = 1\nscope = 'fixed-rdw-pipeline'\n",
        );
        assert!(
            result.is_err(),
            "incomplete evidence registry must be rejected"
        );
    }

    #[test]
    fn record_pipeline_anchor_rejects_missing_file() {
        let root = tempfile::tempdir().expect("create temporary workspace");
        let result = verify_test_anchor(
            root.path(),
            "tests/missing.rs::missing_test",
            "format.fixed.basic",
        );
        assert!(result.is_err(), "missing test anchor must be rejected");
    }

    #[test]
    fn record_pipeline_anchor_accepts_exact_function_name() {
        let root = tempfile::tempdir().expect("create temporary workspace");
        fs::create_dir_all(root.path().join("tests")).expect("create anchor fixture directory");
        let source_path = root.path().join("tests/anchors.rs");
        fs::write(
            &source_path,
            "fn exact_anchor() {}\nfn exact_anchor_parallel() {}\n",
        )
        .expect("write anchor fixture");

        verify_test_anchor(
            root.path(),
            "tests/anchors.rs::exact_anchor",
            "format.rdw.odo_variable",
        )
        .expect("exact function anchor must be accepted");
        assert!(
            verify_test_anchor(
                root.path(),
                "tests/anchors.rs::exact_anchor_missing",
                "format.rdw.odo_variable",
            )
            .is_err(),
            "prefix collision must not satisfy an anchor"
        );
    }

    #[test]
    fn record_pipeline_scenarios_accept_valid_row() {
        let root = tempfile::tempdir().expect("create temporary workspace");
        fs::create_dir_all(root.path().join("tests")).expect("create anchor fixture directory");
        let source_path = root.path().join("tests/anchors.rs");
        fs::write(&source_path, "fn valid_anchor() {}\n").expect("write anchor fixture");
        let scenarios = vec![RecordPipelineScenario {
            id: "format.fixed.basic".to_string(),
            record_formats: vec!["fixed".to_string()],
            api_tests: vec!["tests/anchors.rs::valid_anchor".to_string()],
            cli_tests: Vec::new(),
            error_codes: Vec::new(),
            cli_commands: Vec::new(),
            known_limitation: "fixture-only acceptance row".to_string(),
        }];

        verify_record_pipeline_scenarios(root.path(), &scenarios, &[])
            .expect("valid scenario row must be accepted");
    }

    #[test]
    fn stable_error_registry_rejects_missing_taxonomy_entry() {
        let registry: StableErrorRegistry = toml::from_str(
            "schema_version = 1\nscope = 'stable-errors'\n\n[[errors]]\ncode = 'CBKP001_SYNTAX'\nstability_class = 'stable'\nevidence_status = 'pending'\n",
        )
        .expect("parse registry fixture");
        let expected = BTreeSet::from([
            "CBKP001_SYNTAX".to_string(),
            "CBKP011_UNSUPPORTED_CLAUSE".to_string(),
        ]);
        assert!(validate_stable_error_registry(&registry, &expected).is_err());
    }

    #[test]
    fn stable_error_registry_rejects_direct_reserved_evidence() {
        let registry: StableErrorRegistry = toml::from_str(
            "schema_version = 1\nscope = 'stable-errors'\n\n[[errors]]\ncode = 'CBKD431_FLOAT_NAN'\nstability_class = 'reserved'\nevidence_status = 'direct'\n",
        )
        .expect("parse registry fixture");
        let expected = BTreeSet::from(["CBKD431_FLOAT_NAN".to_string()]);
        assert!(validate_stable_error_registry(&registry, &expected).is_err());
    }

    #[test]
    fn stable_error_registry_rejects_direct_entry_without_anchor() {
        let registry: StableErrorRegistry = toml::from_str(
            "schema_version = 1\nscope = 'stable-errors'\n\n[[errors]]\ncode = 'CBKP001_SYNTAX'\nstability_class = 'stable'\nevidence_status = 'direct'\n",
        )
        .expect("parse registry fixture");
        let expected = BTreeSet::from(["CBKP001_SYNTAX".to_string()]);
        assert!(validate_stable_error_registry(&registry, &expected).is_err());
    }

    #[test]
    fn stable_error_registry_accepts_not_emitted_with_reason() {
        let registry: StableErrorRegistry = toml::from_str(
            "schema_version = 1\nscope = 'stable-errors'\n\n[[errors]]\ncode = 'CBKD302_EDITED_PIC_NOT_IMPLEMENTED'\nstability_class = 'stable'\nevidence_status = 'not_emitted'\nreason = 'retained legacy identity; current edited-PIC paths do not emit it'\n",
        )
        .expect("parse registry fixture");
        let expected = BTreeSet::from(["CBKD302_EDITED_PIC_NOT_IMPLEMENTED".to_string()]);
        validate_stable_error_registry(&registry, &expected)
            .expect("not_emitted with reason must pass");
    }

    #[test]
    fn stable_error_registry_rejects_not_emitted_without_reason() {
        let registry: StableErrorRegistry = toml::from_str(
            "schema_version = 1\nscope = 'stable-errors'\n\n[[errors]]\ncode = 'CBKD302_EDITED_PIC_NOT_IMPLEMENTED'\nstability_class = 'stable'\nevidence_status = 'not_emitted'\n",
        )
        .expect("parse registry fixture");
        let expected = BTreeSet::from(["CBKD302_EDITED_PIC_NOT_IMPLEMENTED".to_string()]);
        assert!(validate_stable_error_registry(&registry, &expected).is_err());
    }

    #[test]
    fn stable_error_registry_rejects_direct_entry_with_empty_reason() {
        let registry: StableErrorRegistry = toml::from_str(
            "schema_version = 1\nscope = 'stable-errors'\n\n[[errors]]\ncode = 'CBKP001_SYNTAX'\nstability_class = 'stable'\nevidence_status = 'direct'\nreason = ''\n",
        )
        .expect("parse registry fixture");
        let expected = BTreeSet::from(["CBKP001_SYNTAX".to_string()]);
        assert!(validate_stable_error_registry(&registry, &expected).is_err());
    }

    #[test]
    fn stable_error_registry_rejects_not_emitted_with_anchor() {
        let registry: StableErrorRegistry = toml::from_str(
            "schema_version = 1\nscope = 'stable-errors'\n\n[[errors]]\ncode = 'CBKD302_EDITED_PIC_NOT_IMPLEMENTED'\nstability_class = 'stable'\nevidence_status = 'not_emitted'\nreason = 'retained legacy identity'\ndirect_test = 'tests/e2e/e2e_error_taxonomy_complete.rs::cbke501_json_type_mismatch'\n",
        )
        .expect("parse registry fixture");
        let expected = BTreeSet::from(["CBKD302_EDITED_PIC_NOT_IMPLEMENTED".to_string()]);
        assert!(validate_stable_error_registry(&registry, &expected).is_err());
    }

    #[test]
    fn verify_surface_deprecation_audit_check_passes() {
        verify_surface_deprecation_audit().expect("surface deprecation audit check failed");
    }

    fn scenario_row_fixture() -> (tempfile::TempDir, ScenarioRow) {
        let temp = tempfile::tempdir().unwrap();
        std::fs::write(temp.path().join("t.rs"), "fn works() {}\n").unwrap();
        let direct = || EvidenceAnchor {
            reference: Some("t.rs::works".to_string()),
            kind: "direct".to_string(),
            reason: None,
        };
        let na = || EvidenceAnchor {
            reference: None,
            kind: "not_applicable".to_string(),
            reason: Some("not needed for this fixture".to_string()),
        };
        let row = ScenarioRow {
            scenario_id: "test.row".to_string(),
            feature_identity: "none".to_string(),
            support_status: "supported".to_string(),
            stability_class: "stable".to_string(),
            required_evidence_layers: vec!["parse".to_string()],
            parse_evidence: vec![direct()],
            layout_evidence: vec![na()],
            decode_evidence: vec![na()],
            encode_evidence: vec![na()],
            round_trip_evidence: vec![na()],
            negative_or_rejection_evidence: vec![na()],
            cli_evidence: vec![na()],
            fixed_rdw_vb_applicability: vec!["fixed".to_string()],
            codepage_applicability: vec!["all".to_string()],
            worker_applicability: "single".to_string(),
            stable_error_or_rejection_identity: "none".to_string(),
            known_limitations_or_remediation: "fixture limitation".to_string(),
            shared_evidence_relationships: Vec::new(),
            last_verified_full_sha: "2cde1ed1aa699fca10c41ee6298670a5458e98f3".to_string(),
        };
        (temp, row)
    }

    fn scenario_registries() -> (BTreeMap<String, String>, BTreeSet<String>) {
        (
            BTreeMap::from([("CBKP001_SYNTAX".to_string(), "stable".to_string())]),
            BTreeSet::from(["fixed-rdw-target".to_string()]),
        )
    }

    #[test]
    fn parsing_scenario_ledger_accepts_valid_row() {
        let (temp, mut row) = scenario_row_fixture();
        // #981: the fixture SHA must resolve to a real commit.
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline).unwrap();
    }

    #[test]
    fn parsing_scenario_ledger_rejects_duplicate_ids() {
        let (temp, row) = scenario_row_fixture();
        let second_id = row.scenario_id.clone();
        let ledger = ScenarioLedger {
            schema_version: 1,
            scope: "scenario-ledger".to_string(),
            scenarios: vec![
                row,
                ScenarioRow {
                    scenario_id: second_id,
                    ..scenario_row_fixture().1
                },
            ],
        };
        let (codes, pipeline) = scenario_registries();
        let err = validate_scenario_ledger(temp.path(), &ledger, &codes, &pipeline)
            .expect_err("duplicate IDs must fail");
        assert!(err.to_string().contains("duplicate"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_missing_anchor() {
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.parse_evidence[0].reference = Some("t.rs::absent".to_string());
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("missing anchor must fail");
        assert!(err.to_string().contains("absent"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_empty_layer() {
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.decode_evidence = Vec::new();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("empty layer must fail");
        assert!(err.to_string().contains("decode"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_unknown_status() {
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.support_status = "almighty".to_string();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        assert!(validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline).is_err());
    }

    #[test]
    fn parsing_scenario_ledger_rejects_rejection_without_identity() {
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.support_status = "rejected".to_string();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("rejection without identity must fail");
        assert!(err.to_string().contains("identity"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_bad_sha() {
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = "2cde1ed".to_string();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        assert!(validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline).is_err());
    }

    fn git_in(path: &Path, args: &[&str]) {
        let status = Command::new("git")
            .current_dir(path)
            .args(args)
            .status()
            .unwrap();
        assert!(status.success(), "git {args:?} failed");
    }

    fn git_head_sha(path: &Path) -> String {
        let output = Command::new("git")
            .current_dir(path)
            .args(["rev-parse", "HEAD"])
            .output()
            .unwrap();
        assert!(output.status.success());
        String::from_utf8(output.stdout).unwrap().trim().to_string()
    }

    fn scaffold_git_repo_with_commit(path: &Path) -> String {
        git_in(path, &["init", "--quiet"]);
        git_in(path, &["config", "user.name", "xtask-test"]);
        git_in(path, &["config", "user.email", "xtask-test@example.com"]);
        git_in(path, &["add", "--", "t.rs"]);
        git_in(path, &["commit", "--quiet", "--message", "fixture"]);
        git_head_sha(path)
    }

    #[test]
    fn parsing_scenario_ledger_rejects_unresolvable_sha() {
        // #981: a well-formed SHA that resolves to no commit must not pass
        // as verification evidence.
        let (temp, mut row) = scenario_row_fixture();
        scaffold_git_repo_with_commit(temp.path());
        row.last_verified_full_sha = "0000000000000000000000000000000000000000".to_string();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("unresolvable SHA must fail");
        assert!(err.to_string().contains("not available"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_non_commit_sha() {
        // #981: an existing non-commit object is not verification evidence.
        let (temp, mut row) = scenario_row_fixture();
        scaffold_git_repo_with_commit(temp.path());
        let output = Command::new("git")
            .current_dir(temp.path())
            .args(["hash-object", "-w", "--", "t.rs"])
            .output()
            .unwrap();
        assert!(output.status.success());
        row.last_verified_full_sha = String::from_utf8(output.stdout).unwrap().trim().to_string();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("non-commit SHA must fail");
        assert!(err.to_string().contains("not a commit"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_anchor_missing_at_claimed_commit() {
        // #981: an anchor file added after the claimed commit is not proven
        // by that commit, even when the working tree contains it.
        let (temp, mut row) = scenario_row_fixture();
        std::fs::remove_file(temp.path().join("t.rs")).unwrap();
        git_in(temp.path(), &["init", "--quiet"]);
        git_in(temp.path(), &["config", "user.name", "xtask-test"]);
        git_in(
            temp.path(),
            &["config", "user.email", "xtask-test@example.com"],
        );
        std::fs::write(temp.path().join("seed.txt"), "seed\n").unwrap();
        git_in(temp.path(), &["add", "--", "seed.txt"]);
        git_in(temp.path(), &["commit", "--quiet", "--message", "fixture"]);
        std::fs::write(temp.path().join("t.rs"), "fn works() {}\n").unwrap();
        row.last_verified_full_sha = git_head_sha(temp.path());
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("anchor missing at claimed commit must fail");
        assert!(
            err.to_string().contains("not present in claimed commit"),
            "{err}"
        );
    }

    #[test]
    fn parsing_scenario_ledger_rejects_anchor_symbol_missing_at_claimed_commit() {
        // #981: a claimed commit whose file lacks the anchored symbol proves
        // nothing, even when the working tree declares it.
        let (temp, mut row) = scenario_row_fixture();
        std::fs::write(temp.path().join("t.rs"), "fn other() {}\n").unwrap();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        std::fs::write(temp.path().join("t.rs"), "fn works() {}\n").unwrap();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("anchor symbol missing at claimed commit must fail");
        assert!(
            err.to_string()
                .contains("names no function in claimed commit"),
            "{err}"
        );
    }

    #[test]
    fn parsing_scenario_ledger_rejects_anchor_body_changed_since_claimed_commit() {
        // #981: a claimed commit whose anchored symbol carries different
        // assertions proves nothing about the current proof, even though the
        // symbol name still exists in both trees.
        let (temp, mut row) = scenario_row_fixture();
        std::fs::write(
            temp.path().join("t.rs"),
            "fn works() { assert_eq!(1, 1); }\n",
        )
        .unwrap();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        std::fs::write(
            temp.path().join("t.rs"),
            "fn works() { assert_eq!(1, 2); }\n",
        )
        .unwrap();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("changed anchor body must fail");
        assert!(
            err.to_string()
                .contains("content changed since claimed commit"),
            "{err}"
        );
    }

    #[test]
    fn parsing_scenario_ledger_accepts_anchor_body_untouched_by_unrelated_edit() {
        // #981: prose edits and additive test changes elsewhere in the anchor
        // file do not invalidate the row; the freshness contract is scoped to
        // the anchored symbol's body.
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        std::fs::write(temp.path().join("README.md"), "# docs-only change\n").unwrap();
        std::fs::write(temp.path().join("t.rs"), "fn works() {}\nfn extra() {}\n").unwrap();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect("unrelated edits must not invalidate the row");
    }

    #[test]
    fn parsing_scenario_ledger_accepts_identical_anchor_across_history_rewrite() {
        // #981: equivalent content survives squash/rebase; a newer commit
        // with an identical anchored body does not invalidate the older
        // claimed commit.
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        std::fs::write(temp.path().join("other.txt"), "unrelated\n").unwrap();
        git_in(temp.path(), &["add", "--", "other.txt"]);
        git_in(
            temp.path(),
            &["commit", "--quiet", "--message", "rewritten"],
        );
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect("identical anchor content across commits must pass");
    }

    #[test]
    fn declared_function_body_extracts_nested_braces() {
        let source = "fn works() {\n    let f = |x: usize| {\n        x + 1 // }\n    };\n    assert_eq!(f(1), 2);\n}\n";
        assert_eq!(
            declared_function_body(source, "works"),
            Some(source.trim_end_matches('\n'))
        );
    }

    #[test]
    fn declared_function_body_ignores_braces_in_strings_and_comments() {
        let source = "fn works() {\n    let open = \"{\";\n    /* block } comment */\n    let tick = '}';\n}\nfn works_extra() {}\n";
        let body = declared_function_body(source, "works").unwrap();
        assert!(body.ends_with('}'));
        assert!(!body.contains("works_extra"));
        assert!(declared_function_body(source, "absent").is_none());
    }

    #[test]
    fn parsing_scenario_ledger_skips_freshness_explicitly_when_history_shallow() {
        // #981: missing history in a shallow checkout is an explicit skip,
        // never a silent pass and never a hard failure.
        let (src, mut row) = scenario_row_fixture();
        scaffold_git_repo_with_commit(src.path());
        let dst = tempfile::tempdir().unwrap();
        let src_url = format!("file://{}", src.path().display());
        git_in(
            dst.path(),
            &["clone", "--quiet", "--depth", "1", src_url.as_str(), "."],
        );
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from([row.scenario_id.clone()]);
        row.last_verified_full_sha = "0000000000000000000000000000000000000000".to_string();
        validate_scenario_row(dst.path(), &row, &ids, &codes, &pipeline)
            .expect("shallow checkout without history must skip, not fail");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_stale_linked_row() {
        // #981: a `ledger:` link certifies the target's current proof. When
        // the linked row's own SHA resolves nowhere, the linker must fail
        // with link context instead of passing on the name alone.
        let (temp, mut first) = scenario_row_fixture();
        let mut second = scenario_row_fixture().1;
        second.scenario_id = "test.other".to_string();
        let sha = scaffold_git_repo_with_commit(temp.path());
        first.last_verified_full_sha = sha;
        first.shared_evidence_relationships = vec!["ledger:test.other".to_string()];
        second.last_verified_full_sha = "0000000000000000000000000000000000000000".to_string();
        let ledger = ScenarioLedger {
            schema_version: 1,
            scope: "scenario-ledger".to_string(),
            scenarios: vec![first, second],
        };
        let (codes, pipeline) = scenario_registries();
        let err = validate_scenario_ledger(temp.path(), &ledger, &codes, &pipeline)
            .expect_err("stale linked row must fail the linker");
        let message = err.to_string();
        assert!(message.contains("shared evidence"), "{message}");
        assert!(message.contains("test.row"), "{message}");
        assert!(message.contains("test.other"), "{message}");
    }

    #[test]
    fn parsing_scenario_ledger_accepts_fresh_linked_row() {
        // #981: link-following must not reject a linked row whose own proof
        // is current.
        let (temp, mut first) = scenario_row_fixture();
        let mut second = scenario_row_fixture().1;
        second.scenario_id = "test.other".to_string();
        let sha = scaffold_git_repo_with_commit(temp.path());
        first.last_verified_full_sha = sha.clone();
        second.last_verified_full_sha = sha;
        first.shared_evidence_relationships = vec!["ledger:test.other".to_string()];
        let ledger = ScenarioLedger {
            schema_version: 1,
            scope: "scenario-ledger".to_string(),
            scenarios: vec![first, second],
        };
        let (codes, pipeline) = scenario_registries();
        validate_scenario_ledger(temp.path(), &ledger, &codes, &pipeline)
            .expect("fresh linked row must pass");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_na_without_reason() {
        // #983: inapplicability must be stated, never bare.
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.layout_evidence = vec![EvidenceAnchor {
            reference: None,
            kind: "not_applicable".to_string(),
            reason: None,
        }];
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("reasonless N/A must fail");
        assert!(err.to_string().contains("needs a reason"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_required_layer_without_direct() {
        // #983: a required layer cannot be satisfied by N/A alone; dropping
        // the direct anchor drops the claim, not the obligation.
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.required_evidence_layers = vec!["decode".to_string()];
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("required layer without direct must fail");
        assert!(err.to_string().contains("requires layer `decode`"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_relationship_without_namespace() {
        // #983: links outside the known namespaces cannot certify a row.
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.shared_evidence_relationships = vec!["test.other".to_string()];
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("namespaceless link must fail");
        assert!(err.to_string().contains("needs a namespace"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_unknown_relationship_namespace() {
        // #983: wrong-namespace references resolve nothing.
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.shared_evidence_relationships = vec!["matrix:test.other".to_string()];
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("unknown namespace must fail");
        assert!(err.to_string().contains("unknown namespace"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_unknown_plane_targets() {
        // #983: plane links must name IDs their registries actually contain.
        for relationship in [
            "fixed-rdw:nope",
            "stable-error:CBKX000_MISSING",
            "ledger:nope",
            "ledger:test.row",
        ] {
            let (temp, mut row) = scenario_row_fixture();
            row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
            row.shared_evidence_relationships = vec![relationship.to_string()];
            let (codes, pipeline) = scenario_registries();
            let ids = BTreeSet::from(["test.row".to_string()]);
            let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
                .expect_err("unknown link target must fail");
            assert!(
                err.to_string().contains("unknown target"),
                "{relationship}: {err}"
            );
        }
    }

    #[test]
    fn parsing_scenario_ledger_cycle_diagnostic_is_deterministic() {
        // #983: diagnostics must be byte-stable so failures stay greppable.
        let (temp, first) = scenario_row_fixture();
        let mut second = scenario_row_fixture().1;
        second.scenario_id = "test.other".to_string();
        let sha = scaffold_git_repo_with_commit(temp.path());
        let mut first = first;
        first.last_verified_full_sha = sha.clone();
        second.last_verified_full_sha = sha;
        first.shared_evidence_relationships = vec!["ledger:test.other".to_string()];
        second.shared_evidence_relationships = vec!["ledger:test.row".to_string()];
        let ledger = ScenarioLedger {
            schema_version: 1,
            scope: "scenario-ledger".to_string(),
            scenarios: vec![first, second],
        };
        let (codes, pipeline) = scenario_registries();
        let first_err = validate_scenario_ledger(temp.path(), &ledger, &codes, &pipeline)
            .expect_err("ledger cycle must fail");
        let second_err = validate_scenario_ledger(temp.path(), &ledger, &codes, &pipeline)
            .expect_err("ledger cycle must fail");
        assert_eq!(first_err.to_string(), second_err.to_string());
        assert_eq!(
            first_err.to_string(),
            "scenario ledger `ledger:` cycle detected: test.other -> test.row -> test.other | repair: remove one direction of the shared-evidence link"
        );
    }

    #[test]
    fn parsing_scenario_ledger_rejects_unknown_relationship() {
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.shared_evidence_relationships = vec!["ledger:nope".to_string()];
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        assert!(validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline).is_err());
    }

    #[test]
    fn parsing_scenario_ledger_rejects_relationship_cycle() {
        // #983: a row must not certify itself through a row that links
        // back; unresolved cycles cannot certify either direction.
        let (temp, first) = scenario_row_fixture();
        let mut second = scenario_row_fixture().1;
        second.scenario_id = "test.other".to_string();
        // #981: rows must carry a resolvable SHA before cycle detection runs.
        let sha = scaffold_git_repo_with_commit(temp.path());
        let mut first = first;
        first.last_verified_full_sha = sha.clone();
        second.last_verified_full_sha = sha;
        first.shared_evidence_relationships = vec!["ledger:test.other".to_string()];
        second.shared_evidence_relationships = vec!["ledger:test.row".to_string()];
        let ledger = ScenarioLedger {
            schema_version: 1,
            scope: "scenario-ledger".to_string(),
            scenarios: vec![first, second],
        };
        let (codes, pipeline) = scenario_registries();
        let err = validate_scenario_ledger(temp.path(), &ledger, &codes, &pipeline)
            .expect_err("ledger cycle must fail");
        let message = err.to_string();
        assert!(message.contains("cycle"), "{message}");
        assert!(message.contains("test.row"), "{message}");
        assert!(message.contains("test.other"), "{message}");
    }

    #[test]
    fn parsing_scenario_ledger_accepts_shared_diamond() {
        // #983: shared references that converge without linking back are
        // legitimate; the cycle check must not fire on diamonds.
        let (temp, first) = scenario_row_fixture();
        let mut second = scenario_row_fixture().1;
        second.scenario_id = "test.other".to_string();
        let mut third = scenario_row_fixture().1;
        third.scenario_id = "test.leaf".to_string();
        // #981: rows must carry a resolvable SHA.
        let sha = scaffold_git_repo_with_commit(temp.path());
        let mut first = first;
        first.last_verified_full_sha = sha.clone();
        second.last_verified_full_sha = sha.clone();
        third.last_verified_full_sha = sha;
        first.shared_evidence_relationships = vec![
            "ledger:test.other".to_string(),
            "ledger:test.leaf".to_string(),
        ];
        second.shared_evidence_relationships = vec!["ledger:test.leaf".to_string()];
        let ledger = ScenarioLedger {
            schema_version: 1,
            scope: "scenario-ledger".to_string(),
            scenarios: vec![first, second, third],
        };
        let (codes, pipeline) = scenario_registries();
        validate_scenario_ledger(temp.path(), &ledger, &codes, &pipeline)
            .expect("shared diamond must pass");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_unknown_feature_identity() {
        let (temp, mut row) = scenario_row_fixture();
        row.last_verified_full_sha = scaffold_git_repo_with_commit(temp.path());
        row.feature_identity = "dialect".to_string();
        let (codes, pipeline) = scenario_registries();
        let ids = BTreeSet::from(["test.row".to_string()]);
        let err = validate_scenario_row(temp.path(), &row, &ids, &codes, &pipeline)
            .expect_err("unknown feature identity must fail");
        assert!(
            err.to_string().contains("unknown support-matrix feature"),
            "{err}"
        );
    }

    #[test]
    fn parsing_scenario_ledger_rejects_unknown_fields() {
        let source = r#"
schema_version = 1
scope = "scenario-ledger"

[[scenarios]]
scenario_id = "test.row"
feature_identity = "none"
support_status = "supported"
stability_class = "stable"
required_evidence_layers = ["parse"]
bogus_field = "must be rejected"
parse_evidence = [{ ref = "t.rs::works", kind = "direct" }]
layout_evidence = [{ kind = "not_applicable", reason = "x" }]
decode_evidence = [{ kind = "not_applicable", reason = "x" }]
encode_evidence = [{ kind = "not_applicable", reason = "x" }]
round_trip_evidence = [{ kind = "not_applicable", reason = "x" }]
negative_or_rejection_evidence = [{ kind = "not_applicable", reason = "x" }]
cli_evidence = [{ kind = "not_applicable", reason = "x" }]
fixed_rdw_vb_applicability = ["fixed"]
codepage_applicability = ["all"]
worker_applicability = "single"
stable_error_or_rejection_identity = "none"
known_limitations_or_remediation = "fixture"
shared_evidence_relationships = []
last_verified_full_sha = "2cde1ed1aa699fca10c41ee6298670a5458e98f3"
"#;
        let err = toml::from_str::<ScenarioLedger>(source)
            .expect_err("unknown ledger fields must fail to parse");
        assert!(err.to_string().contains("bogus_field"), "{err}");
    }

    #[test]
    fn parsing_scenario_ledger_rejects_missing_ledger_file() {
        let temp = tempfile::tempdir().unwrap();
        let missing = temp.path().join("absent-ledger.toml");
        let err =
            load_scenario_ledger(&missing).expect_err("missing ledger file must fail to load");
        assert!(err.to_string().contains("loading scenario ledger"), "{err}");
    }
}
