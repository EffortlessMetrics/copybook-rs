<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# Contributing to copybook-rs

Thank you for your interest in contributing to copybook-rs. This guide will help you get started with development and submitting contributions.

## Getting Started

### Prerequisites

- **Rust 1.98+** (MSRV enforced at workspace level)
- **Git** for version control
- **Cargo** (comes with Rust)
- **[just](https://github.com/casey/just)** task runner (for `just ci-quick`, `just pr`) — `cargo install just`
- **[Changie](https://changie.dev/)** for release-note fragments when a change needs one

The remaining dev-only cargo subcommands used by the justfile
(`cargo-nextest`, `cargo-deny`, `cargo-watch`, `cargo-llvm-cov`,
`cargo-mutants`) can be installed one at a time, or all at once with:

```bash
just setup
```

`just setup` skips any tool that is already installed, and uses
[`cargo-binstall`](https://github.com/cargo-bins/cargo-binstall) for faster
installs when it's available on your `PATH`.

### Setting Up Your Development Environment

```bash
# Fork the repository on GitHub, then clone your fork
git clone https://github.com/YOUR_USERNAME/copybook-rs.git
cd copybook-rs

# Install the dev toolchain (nextest, cargo-deny, cargo-watch, ...)
just setup

# Build the workspace
cargo build --workspace

# Run tests to verify setup
cargo test --workspace
```

## Development Workflow

```bash
# Build and test
cargo build --workspace --release
cargo test --workspace                                      # 10,000+ tests
cargo nextest run --workspace                              # Preferred

# Full-workspace qualification receipt for docs verify-tests
just qualify

# Code quality
cargo clippy --workspace -- -D warnings -W clippy::pedantic
cargo fmt --all

# Benchmarks and fixtures
cargo bench --package copybook-bench
PERF=1 cargo bench -p copybook-bench
cargo test --test golden_fixtures_comprehensive

# Quick CI validation (matches CI Quick gate)
just ci-quick

# Full PR gate parity (CI Quick + security checks)
just pr
```

See [AGENTS.md](AGENTS.md) for the current command and maintenance contract.

### GitHub Actions validation

Run the pinned jactionlint from the repository root after workflow,
composite-action or Dependabot changes. CI Quick runs the same offline
correctness profile before Rust setup; no extra workflow or required check is
introduced.

```bash
uv tool install 'jactionlint==2.5.0'
jactionlint --version
jactionlint --config-file .github/jactionlint.yaml --profile correctness --no-online --shellcheck= --pyflakes=
```

The explicit repository config excludes user-global rule overrides and fails
closed if the config is missing; it adds no suppressions or inline-ignore changes.
`github-script-syntax` requires Node.js 20+ on PATH. Without it, jactionlint skips
that rule with a note, so a clean run does not prove embedded JavaScript syntax.

If a running agent shell does not see the installed executable, reopen it or
run the same pinned tool without adding application dependencies:

```bash
uvx --from jactionlint==2.5.0 jactionlint --config-file .github/jactionlint.yaml --profile correctness --no-online --shellcheck= --pyflakes=
```

The command is `jactionlint`, not `actionlint`; v2 uses double-dash flags. This
initial semantic gate explicitly excludes external ShellCheck and Pyflakes;
it does not claim embedded-script validation or remove any existing checks.
Report the version, command and exit status. A Python YAML parse is not an
equivalent check, and static lint does not establish hosted execution,
release independence, or cold/warm cache timings.

## Code Style

### Quality Standards

- **Zero unsafe code** in public APIs
- **Clippy pedantic compliance** enforced in CI
- **Comprehensive test coverage** for new features
- **MSRV compatibility** (Rust 1.98+)
- **Idiomatic Rust patterns** (div_ceil, is_empty, range contains)
- **Safe type conversions** (try_from() instead of unsafe casts)
- **Display trait** for user-facing types
- **Scratch buffer patterns** for performance optimization

### Error Handling

Use structured error taxonomy with stable codes:

- `CBKP*`: Parse errors (syntax, unsupported features)
- `CBKS*`: Schema validation (ODO counters, record limits, projection)
- `CBKD*`: Data errors (invalid decimals, truncated records, edited PIC decode)
- `CBKE*`: Encoding errors (type mismatches, bounds, edited PIC encode)
- `CBKR*`: Record format errors (RDW processing, fixed-length records)

See [ERROR_CODES.md](docs/reference/ERROR_CODES.md) for complete reference.

## Testing

### Test Categories

- **Unit tests**: Function-level validation in same file
- **Integration tests**: Cross-crate workflow validation in `tests/` directory
- **Golden fixtures**: Structural validation with SHA-256 verification (ODO, Level-88, REDEFINES)
- **Benchmarks**: Performance regression detection

### Adding Tests

- Add comprehensive tests for new functionality
- Name tests by feature: `cobol_*`, `enterprise_*`, `parsing_*`, `encoding_*`
- Update golden fixtures for end-to-end scenarios
- Generate crypto-shaped test inputs (PEM, DER, private keys, certificates) at runtime with the workspace `uselesskey` dev dependency instead of committing secret-like blobs under `fixtures/` or `tests/fixtures/`
- Prefer deterministic seeds derived from stable test scope, for example `module_path!()`, so CI output stays reproducible

## Pull Requests

### PR Process

1. **Fork** the repository and create a feature branch from `main`
2. **Make changes** with comprehensive tests
3. **Run validation**: `cargo clippy`, `cargo test`, `cargo fmt`
4. **Add a Changie fragment** with `changie new` when the change is notable, user-facing, compatibility/security relevant, or otherwise belongs in release notes. Ordinary PRs do not hand-edit `CHANGELOG.md`; see [Changelog Management](docs/CHANGELOG_GENERATION.md).
5. **Update docs** if you changed APIs or CLI commands
6. **Fill out PR template** completely (see [.github/PULL_REQUEST_TEMPLATE.md](.github/PULL_REQUEST_TEMPLATE.md))
7. **Submit PR** with descriptive title
8. **Complete the applicable contributor agreement**. Individual contributors
   use the hosted CLA Assistant link and wait for `license/cla` to pass;
   entity-owned contributions require the separate Corporate CLA and
   authorization process before the covered contribution is submitted. A
   covered corporate pull request remains blocked until maintainers verify the
   private authorization record and approve the audited, pull-request-only
   exception on the dedicated CLA ruleset. The contributor is not placed on the
   CLA Assistant allowlist, and every ordinary review and CI rule still applies.

### Commit Messages

Use [conventional commit format](https://www.conventionalcommits.org/): `<type>(<crate>): <description>`

Examples: `feat(core): add ODO support`, `fix(codec): correct COMP-3 decoding`, `docs(readme): update baseline`

**Types**: `feat`, `fix`, `docs`, `test`, `refactor`, `perf`, `chore`, `ci`

Conventional commits remain development metadata; Changie fragments are the source for public release notes.

### What Reviewers Look For

- Correctness and test coverage
- Adherence to code style and clippy pedantic
- Documentation updates for API changes
- Performance impact (benchmark results if applicable)
- Breaking changes documented with migration guide
- Error codes properly categorized (CBKP*/CBKS*/CBKD*/CBKE*/CBKR*)

## Issue Templates

### Bug Reports

Use [bug_report.yml](.github/ISSUE_TEMPLATE/bug_report.yml) template. Include:

- copybook-rs version, Rust version, OS
- Steps to reproduce with minimal example
- Expected vs. actual behavior
- Copybook snippet and test data (sanitized)
- Error code (e.g., CBKP021, CBKS301, CBKD421)

### Feature Requests

Use [feature_request.yml](.github/ISSUE_TEMPLATE/feature_request.yml) template. Include:

- Clear motivation and use case
- COBOL/mainframe context
- Expected behavior with examples
- Affected crate(s) and potential breaking changes
- Performance or compliance requirements

## Architecture Overview

copybook-rs is a multi-crate Cargo workspace. See [AGENTS.md](AGENTS.md) and
the root `Cargo.toml` for current architecture and membership. Key crates include:

- **copybook-core**: COBOL copybook parsing (lexer, parser, AST, layout resolution)
- **copybook-codec**: Data encoding/decoding, character conversion, record framing
- **copybook-arrow**: Apache Arrow and Parquet format conversion (experimental)
- **copybook-cli**: Command-line interface (parse, inspect, decode, encode, verify, determinism)
- **copybook-gen**: Test fixture and synthetic data generation (dev-only)
- **copybook-bench**: Performance benchmarks and regression detection (dev-only)

**Processing Flow**: copybook-core (parse) → copybook-codec (encode/decode) → copybook-cli (commands)

See [AGENTS.md](AGENTS.md) for architecture and ownership guidance.

## Release Process

See [RELEASE_RUNBOOK.md](docs/RELEASE_RUNBOOK.md) for detailed procedures and [Changelog Management](docs/CHANGELOG_GENERATION.md) for the Changie fragment/batching workflow.

**Release Train**: Minor releases every 6-8 weeks; patch releases as-needed

**Pre-release**: Build/test pass, Changie fragments batched into the target version and merged into `CHANGELOG.md`, GitHub release tagged through the documented release flow

## Performance Standards

Performance floors and receipts change as CI evidence evolves. See
[PERFORMANCE_GOVERNANCE.md](docs/PERFORMANCE_GOVERNANCE.md) and the canonical
receipt at `scripts/bench/perf.json`; benchmark methodology remains in
[BASELINE_METHODOLOGY.md](tools/copybook-bench/BASELINE_METHODOLOGY.md).

## Project Status & Resources

**Status**: Engineering Preview (v0.9.0)

**Key Documentation**:
- [ROADMAP.md](docs/ROADMAP.md) - Project status and adoption guidance
- [REPORT.md](docs/REPORT.md) - Detailed readiness assessment
- [USER_GUIDE.md](docs/USER_GUIDE.md) - Getting started guide
- [CLI_REFERENCE.md](docs/CLI_REFERENCE.md) - Command-line reference
- [COBOL_SUPPORT_MATRIX.md](docs/reference/COBOL_SUPPORT_MATRIX.md) - Feature coverage

## Contributor License Agreement

Every intentionally submitted contribution must be covered by the applicable
contributor agreement. Individual contributors sign the [Individual CLA](CLA.md)
through the hosted CLA Assistant integration. After a pull request opens, follow
the authenticated signing link, provide the required fields, and wait for
`license/cla` to pass. Do not paste a manual signature, email address, or signing
date into the pull request.

If an employer or another entity owns or controls the relevant rights, do not use
the individual form. Contact the maintainers privately before submitting the
covered contribution so the separate Corporate CLA and authorization process can
be completed.

After a Corporate CLA is executed, the covered pull request remains blocked until
maintainers verify the private authorization record and approve the audited,
pull-request-only exception on the dedicated CLA ruleset. Corporate contributors
are not placed on the CLA Assistant allowlist, and every ordinary review and CI
rule still applies. Until that exception path is configured and approved for the
pull request, the contribution cannot merge.

See [CLA Assistant Operations](docs/CLA_OPERATIONS.md) for the service
configuration, version record, corporate exception receipt, evidence exports,
and bot-exemption policy.

## License

This project is licensed under the **GNU Affero General Public License v3.0 or later** (AGPL-3.0-or-later). See [LICENSE](LICENSE) for full license text.

For commercial licensing or alternative arrangements, contact the maintainers.

## Getting Help

- **Documentation**: Comprehensive guides in [docs/](docs/) directory
- **Issues**: Search existing issues or file new ones using templates
- **Discussions**: Use GitHub Discussions for questions

Thank you for contributing to copybook-rs!
