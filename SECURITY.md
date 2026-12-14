<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# Security Policy

## Supported Versions

copybook-rs maintains security updates for the following versions:

| Version | Supported          | Status |
| ------- | ------------------ | ------ |
| 0.9.x   | :white_check_mark: | Current release (Engineering Preview) |
| 0.8.x   | :white_check_mark: | Previous minor: security patches only, 6-month window |
| 0.6.x   | :x:                | No longer supported |
| 0.5.x   | :x:                | No longer supported |
| 0.4.x   | :x:                | No longer supported |
| < 0.4.0 | :x:                | No longer supported |

**Note**: copybook-rs is currently in Engineering Preview (v0.9.x). While the CLI and library APIs are production-ready, feature completeness is still in preview. Security patches are applied to the current 0.9.x release series. See [ROADMAP.md](docs/ROADMAP.md) for version stability timeline and v1.0.0 plans.

## Reporting a Vulnerability

We take security vulnerabilities seriously. If you discover a security vulnerability in copybook-rs, please follow responsible disclosure practices.

### How to Report

**DO NOT** create a public GitHub issue for security vulnerabilities.

Instead, please report security vulnerabilities through one of these channels:

1. **GitHub Security Advisories** (Preferred)
   - Go to the [Security tab](https://github.com/EffortlessMetrics/copybook-rs/security/advisories) in our repository
   - Click "Report a vulnerability"
   - Fill out the advisory form with details

2. **GitHub Issue with Security Label** (Alternative)
   - If you cannot use GitHub Security Advisories, create a regular GitHub issue with the `security` label
   - Include minimal details in the public issue
   - We will follow up with private communication channels for sensitive details

### What to Include

Please provide as much information as possible:

- **Description**: Clear description of the vulnerability and its potential impact
- **Reproduction Steps**: Detailed steps to reproduce the issue
- **Affected Components**: Which copybook-rs crates are affected (copybook-core, copybook-codec, copybook-arrow, copybook-cli, copybook-gen, copybook-bench)
- **Attack Scenario**: Realistic exploitation scenario demonstrating impact
- **COBOL copybook or data samples** (if relevant, but please anonymize sensitive data)
- **Suggested Fix** (Optional): Proposed mitigation or patch if you have one
- **Your contact information** for follow-up questions

### Response Timeline

We aim to respond to security reports according to the following timeline:

| Phase | Timeline | Description |
|-------|----------|-------------|
| **Initial Acknowledgment** | Within 48 hours | Confirm receipt and begin triage |
| **Triage & Assessment** | Within 7 days | Evaluate severity, impact, and affected versions |
| **Patch Development** | Depends on severity | Develop and test fix |
| **Security Release** | Within 30 days for critical<br>Within 90 days for moderate | Publish patched version |
| **Public Disclosure** | After patch release | Coordinate disclosure timing |
| **Credit** | In security advisory | Recognition in advisory (if desired) |

### Severity Classifications

- **Critical**: Remote code execution, privilege escalation, data exfiltration
- **High**: Authentication bypass, denial of service, memory corruption
- **Moderate**: Information disclosure, input validation bypass
- **Low**: Configuration issues, deprecated features

**Note**: Timelines may vary based on complexity, coordination with dependencies, and responsible disclosure practices.

### Security Considerations for copybook-rs

Given copybook-rs's role in processing enterprise mainframe data, we're particularly concerned about:

#### Data Processing Security
- **Memory safety** - No buffer overflows in COBOL data parsing
- **Input validation** - Proper bounds checking for malformed copybooks
- **Denial of service** - Protection against resource exhaustion attacks
- **Information disclosure** - Preventing sensitive data leakage in error messages

#### Dependency Security
- **Supply chain** - Regular auditing of dependencies with `cargo audit`
- **Vulnerability scanning** - Automated checks for known CVEs
- **Minimal dependencies** - Reducing attack surface

#### Enterprise Environment Concerns
- **Privilege escalation** - CLI tools running with appropriate permissions
- **File system access** - Proper validation of file paths and permissions
- **Network security** - No unexpected network communication
- **Logging security** - Avoiding sensitive data in logs

### Security Best Practices

When using copybook-rs in production:

1. **Keep updated** - Use the latest version with security patches
2. **Validate inputs** - Sanitize copybook files from untrusted sources
3. **Limit permissions** - Run with minimal required privileges
4. **Monitor dependencies** - Use `cargo audit` in your CI/CD pipeline
5. **Secure deployment** - Follow secure deployment practices for your environment

### Known Security Considerations

#### COBOL Data Processing
- **Large files** - copybook-rs processes potentially large mainframe data files
- **Memory usage** - Ensure adequate memory limits to prevent resource exhaustion
- **Error handling** - Error messages are designed to avoid leaking sensitive data

#### Character Encoding
- **EBCDIC conversion** - Proper validation of character set conversions
- **Unicode handling** - Safe handling of character encoding edge cases

## Security Measures

copybook-rs implements multiple layers of security controls to ensure safe operation in enterprise environments:

### Code Safety

- **Zero Unsafe Code**: No `unsafe` blocks in public APIs across all workspace crates
- **Memory Safety**: Rust's ownership model prevents buffer overflows, use-after-free, and data races
- **Clippy Pedantic Enforcement**: All code passes `cargo clippy --workspace -- -D warnings -W clippy::pedantic`
- **Edition 2024**: Modern Rust edition with enhanced safety guarantees
- **MSRV Policy**: Rust 1.98+ enforced at workspace level and validated in CI

### Testing & Validation

- **Automated Test Suite**: Unit, integration, property, determinism, and
  scheduled fuzzing lanes provide evidence for their executed scopes; counts
  are intentionally not a security or coverage claim.
- **Golden Fixtures**: SHA-256 verification of test outputs with structural validation
- **Determinism Validation**: Byte-identical results across runs and worker configurations
- **Error Taxonomy**: Stable error codes (CBKP*, CBKS*, CBKD*, CBKE*, CBKR*) for predictable error handling
- **CI Pipeline**: Continuous validation of build, test, clippy, and security scans
- **Property-based testing**: Comprehensive testing with `proptest` for edge cases
- **Fuzzing**: Regular fuzzing of parsing logic to identify vulnerabilities

### Dependency Management

- **Automated Scanning**:
  - `cargo deny` gates every PR (no yanked crates, no wildcards, trusted sources only)
  - `cargo audit` runs on `Cargo.lock` changes and in weekly scheduled scans
  - Weekly security scans run every Monday at 09:00 UTC via `.github/workflows/security-scan.yml`
- **Automated Updates**: Dependabot configured for weekly dependency updates with security fixes prioritized
- **Supply Chain Security**: Enhanced deny.toml policies enforce strict dependency hygiene
- **Dependency Grouping**: Security updates are grouped separately from routine updates for faster triage

See [.github/workflows/security-scan.yml](.github/workflows/security-scan.yml) for the complete security scan implementation and [.github/dependabot.yml](.github/dependabot.yml) for automated update configuration.

### Operational Security

- **Bounded Memory**: Streaming I/O architecture with <256 MiB steady-state for multi-GB files
- **Input Validation**: Comprehensive COBOL parsing with error recovery and bounds checking
- **Data Isolation**: Field projection (`--select`) for selective data processing and minimization
- **Audit Support**: Experimental audit telemetry exists behind feature flags;
  it is not a compliance framework or attestation.

## Security Scanning Infrastructure

The canonical implementation is
[`.github/workflows/security-scan.yml`](.github/workflows/security-scan.yml).
It produces engineering evidence for the configured scan; it is not a
regulatory certification, compliance attestation, or proof that vulnerabilities
are absent beyond the executed scanner scope.

### Automated Security Scanning

**PR Quality Gate (cargo-deny + conditional cargo-audit)**:
- Every pull request runs `cargo deny check` (blocking)
- `cargo audit` runs when `Cargo.lock` changes (or when BASE/HEAD SHAs are available); skips otherwise per policy
- Scan results uploaded as GitHub Actions artifacts (90-day retention)
- CI fails on HIGH or CRITICAL vulnerabilities when `cargo audit` executes

**Weekly Proactive Scanning**:
- Scheduled Monday 09:00 UTC via `.github/workflows/security-scan.yml`
- Scheduled runs are configured to pass `dry-run=false` to the marker-based
  lifecycle adapter. A scheduled live-mutation witness is **NOT_PROVEN** here:
  no claim that a scheduled run created, updated, closed, or reopened an issue
  may be inferred from this policy document or from a manual dry run.
- Manual `workflow_dispatch` defaults to `dry_run=true` and performs discovery
  and planning with zero issue/comment writes. A manual run with
  `dry_run=false` is the explicit opt-in for live writes.
- The workflow requests `contents: read` and `issues: write`; checkout uses
  `persist-credentials: false`. Dry-run suppresses adapter write requests but
  does not reduce the declared token permissions.
- Raw `cargo audit --json` output uploaded as an artifact with 90-day retention
- A normalized v2 receipt is uploaded alongside the raw artifact as
  `security-receipt-v2-<workflow-run-id>` with 90-day retention. It is generated
  from the exact raw bytes, semantically validated, and JSON-Schema validated
  before upload; lifecycle mutation is gated on successful publication.
- Lifecycle eligibility is fail-closed. An empty report with audit exit `0` is
  classifier state `clean` and eligible for a planner `no-op` or `close`; a
  non-empty report with exit `1` is eligible `findings`. An empty report with
  any other exit is ineligible tool error, and a non-empty report with any
  other exit is ineligible findings. Malformed or inconsistent JSON fails
  classification. The v2 receipt separately records `clean`, `findings`, or
  `tool_error`.
- Marker-based pagination, duplicate rejection, trusted-author filtering,
  close-on-clean behavior, and serialized writes are implemented by the live
  adapter in `scripts/ci/security_issue_lifecycle_adapter.mjs` (merged in
  [#808](https://github.com/EffortlessMetrics/copybook-rs/pull/808)). Its pure
  decision contract was introduced in [#804](https://github.com/EffortlessMetrics/copybook-rs/pull/804).

The adapter selects only `security`-labeled issues and identifies the canonical
roll-up by the exact marker `<!-- copybook-security-rollup:v1 -->` (with a
legacy title-only adoption path). Findings markers are accepted only from the
hardcoded trusted author `github-actions[bot]`; malformed markers, duplicate
issue/comment IDs, multiple candidates, and invalid fingerprints fail closed.
It paginates issues and comments in pages of 100 and executes only the closed
planner action set (`create`, `adopt`, `update`, `no-op`, `close`, `reopen`).

**Dependency Automation (Dependabot)**:
- Weekly dependency update PRs for Cargo ecosystem (Monday 09:00 UTC)
- Weekly GitHub Actions version updates (Monday 09:00 UTC)
- Security updates grouped separately from routine patches for faster triage
- PR limits: 10 Cargo dependencies, 5 GitHub Actions
- Automatic rebase strategy for dependency updates

### Supply Chain Security Policies

Enhanced `deny.toml` policies enforce enterprise security requirements:

- **Yanked crates**: Automatically rejected (`yanked = "deny"`)
- **Wildcard dependencies**: Prohibited for deterministic builds (`wildcards = "deny"`)
- **Unknown registries**: Only crates.io allowed (`unknown-registry = "deny"`)
- **Unknown git sources**: Untrusted git dependencies prohibited (`unknown-git = "deny"`)

### Security Scan Artifacts

**Artifact Retention**:
- Raw cargo-audit results are retained for 90 days as
  `cargo-audit-raw-<workflow-run-id>` artifacts.
- Normalized v2 receipts are retained for 90 days as
  `security-receipt-v2-<workflow-run-id>` artifacts and link to the exact raw
  bytes through `identity.raw_audit_sha256`.
- GitHub records the workflow run and exact commit separately from the raw
  scanner output.
- These raw artifacts do not conform to
  `docs/reference/security-receipt-schema.json` (the compatibility v1 schema).
  The weekly normalized artifact conforms to the closed v2 contract in
  [`docs/reference/security-receipt-schema-v2.json`](docs/reference/security-receipt-schema-v2.json)
  after both semantic and JSON-Schema validation. Artifact publication is
  shipped by [#817](https://github.com/EffortlessMetrics/copybook-rs/pull/817).

The v1 reference remains for compatibility. V2 does not generate deprecated v1
`compliance_metadata` or `*_compliant` fields. The v2 `receipt_id` is a
deterministic identity for the explicit scan identity and scanner tuple; it is
not authentication or a digest of findings. `identity.raw_audit_sha256` hashes
the exact raw bytes consumed by the generator without line-ending
normalization.

Tracking status: [#761](https://github.com/EffortlessMetrics/copybook-rs/issues/761)
remains open as the normalized-receipt parent; publication shipped in
[#817](https://github.com/EffortlessMetrics/copybook-rs/pull/817).
[#763](https://github.com/EffortlessMetrics/copybook-rs/issues/763) remains open
for lifecycle follow-up; the pure planner shipped in
[#804](https://github.com/EffortlessMetrics/copybook-rs/pull/804) and the live
adapter shipped in [#808](https://github.com/EffortlessMetrics/copybook-rs/pull/808).
Those merged PRs do not constitute a witnessed scheduled live-mutation run.

Security scans and retention provide engineering evidence. They do not by
themselves establish regulatory compliance or certification.

### Responding to Security Findings

**Automated Process**:
1. A PR `cargo-audit` run may fail its configured CI check when the scanner
   executes and reports a vulnerability; skipped checks are not evidence of a
   clean audit.
2. An eligible weekly findings run may plan a marker-based roll-up create,
   adopt, update, or reopen action. An eligible clean run may plan `no-op` or
   `close`; ineligible tool/error states do not plan lifecycle mutation.
3. Review the raw artifact, normalized v2 receipt, classifier outputs, and
   lifecycle plan/execution separately. Apply fixes according to the response
   targets above, including the existing high/critical target; the workflow
   does not assign issues or prove remediation.
4. Dependabot PRs are reviewed and merged, or a manual patch is applied,
   according to maintainer review and release policy.
5. A later verification scan can provide evidence about that later execution;
   it does not retroactively prove a prior scheduled run.

The response timelines above remain the security-policy targets. They are not
implemented or measured by the scanning workflow and must not be inferred from
artifact retention, issue state, or a green check.

**Manual Procedures**:
- Review raw cargo-audit output in workflow artifacts
- Find the canonical roll-up by its exact marker and `security` label; do not
  rely on a legacy alert-title prefix
- Use reviewed, dated ignores in `deny.toml` for false positives or issues
  with no safe upgrade; cargo-deny 0.19.0 records the review date in the
  `reason` because it rejects an `expires` field

### Emergency Procedures

**Emergency handling**:
- Do not edit a stale or hypothetical `security-audit` job in `ci.yml`; the
  weekly owner is `.github/workflows/security-scan.yml`.
- Preserve raw and normalized evidence and inspect the final enforcement result
  when a scan or lifecycle step fails.
- Any workflow or policy change requires a separately reviewed, explicitly
  authorized CI/policy change with rollback and re-enablement evidence.

**Rollback Procedures**:
See [the security-scanning how-to](docs/how-to/configure-security-scanning.md)
for current trigger, artifact, validation, and lifecycle boundaries.

## Security Scope

### In Scope

Security issues within these copybook-rs workspace crates:

- **copybook-core**: COBOL parsing (lexer, parser, AST, layout resolution)
- **copybook-codec**: Data encoding/decoding, character conversion, structural validation
- **copybook-cli**: Command-line interface and subcommands
- **copybook-gen**: Test fixture generation (development-only, lower priority)
- **copybook-arrow**: Apache Arrow and Parquet format conversion (experimental)
- **copybook-bench**: Performance benchmarks (development-only, lower priority)

### Out of Scope

- **Dependency Vulnerabilities**: Issues in third-party crates (report upstream, we'll apply updates)
- **Deployment Security**: User's container/VM configuration, network security, access controls
- **Data Security**: User's data classification, encryption at rest, key management
- **COBOL Compiler Bugs**: Issues in COBOL compilers producing the copybooks
- **Mainframe Security**: Security of source mainframe systems

### Borderline Cases

- **Malformed Copybooks**: Parsing crashes or memory exhaustion may be bugs, not vulnerabilities (DoS potential evaluated case-by-case)
- **Data Validation**: Incorrect COBOL data decoding is typically a correctness bug unless it leaks sensitive data

### Disclosure Timeline

Our typical timeline for security vulnerability disclosure:

1. **Day 0** - Vulnerability reported
2. **Day 1-2** - Acknowledgment and initial triage
3. **Day 3-7** - Detailed investigation and impact assessment
4. **Day 7-30** - Development and testing of fix
5. **Day 30-60** - Release preparation and coordination
6. **Day 60+** - Public disclosure and security advisory

We aim for responsible disclosure within 90 days but may extend this timeline for complex vulnerabilities or if coordinated disclosure with other projects is required.

## Security Updates & Advisories

Security advisories and patches are published through:

- **GitHub Security Advisories**: [https://github.com/EffortlessMetrics/copybook-rs/security/advisories](https://github.com/EffortlessMetrics/copybook-rs/security/advisories)
- **Release Notes**: Security fixes noted in release changelogs
- **GitHub Issues**: Public security issues labeled with `security` (post-disclosure)

Subscribe to [GitHub repository notifications](https://github.com/EffortlessMetrics/copybook-rs/subscription) to receive security updates.

## Contact

For security-related questions that are not vulnerabilities:

- Open a [GitHub Discussion](https://github.com/EffortlessMetrics/copybook-rs/discussions)
- Create a GitHub issue with the `security` and `question` labels

For commercial licensing or enterprise security inquiries, see [README.md](README.md#license) for contact information.

---

**Last Updated**: 2026-08-20
**Security Contact**: Use GitHub Security Advisories (preferred) or GitHub Issues with `security` label

Thank you for helping keep copybook-rs and its users secure!
