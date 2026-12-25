<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# Release Process (Overview)

This document is the authority and policy overview for releasing copybook-rs.
For step-by-step execution, use the canonical runbook:
[RELEASE_RUNBOOK.md](RELEASE_RUNBOOK.md). This overview intentionally does not
duplicate the runbook's step list; where the two could disagree, the runbook and
the generated publish plan win.

## Authority model

| Question | Authoritative source |
| --- | --- |
| Step-by-step release execution | [RELEASE_RUNBOOK.md](RELEASE_RUNBOOK.md) |
| Changelog fragments and assembly | `.changie.yaml`, `.changes/`, `CHANGELOG.md` |
| Publishable package set and order | `cargo run -p xtask -- publish plan` |
| What the release automation does | `.github/workflows/publish.yml` |
| Hosted evidence for the release commit | [release_readiness.py](../scripts/ci/release_readiness.py) |
| Approved tag, source, dependency and toolchain identities | [release_preflight.py](../scripts/ci/release_preflight.py) |
| What the post-publish smoke proves | `scripts/ci/release_smoke.sh` |
| Versioning and compatibility policy | [STABILITY_GUARANTEES.md](STABILITY_GUARANTEES.md) |

The publish plan is generated from workspace metadata and
`docs/stability/surface-registry.json` at release time. The number of
publishable packages, their roles, compatibility status, and dependency order
come from the plan output — never from a hand-maintained list in documentation.
If documentation and the plan disagree, the plan is correct and the
documentation is stale.

For the 0.5.x maintenance line, the planner preserves
the established manifest-driven package set and dependency order. The
role-aware registry policy is applied to the 0.6 target line, so convergence
preconditions cannot block a supported 0.5.x release.

Package roles in the plan:

- Primary crates publish in generated dependency order. Conditional primary,
  adapter, and contract packages are omitted until their registry disposition
  selects them.
- Active compatibility packages publish only while their recorded 0.6
  migration window remains active; retiring and internal-tool packages are
  excluded.
- Compatibility windows are selected from explicit registry dispositions and
  exact active/deprecated plan tokens; arbitrary version-like text does not
  activate publication.
- `copybook` is the canonical facade crate: it re-exports the component crates
  and publishes after all of its component dependencies.
- `copybook-rs` is a redirect-only compatibility package that points users at
  the `copybook` facade. It publishes last.

The JSON form is a machine-readable array of objects containing `package`,
`version`, `role`, `dependency_reason`, and `compatibility_status`. Workflow
consumers extract `package` for publication while preserving the metadata for
audit, release notes, and resumable recovery.

The strict planner rejects a primary package that still depends on a
compatibility or retiring package. This is an intentional release precondition:
until the corresponding ownership PRs converge, `publish plan --check` reports
the owning package and publication must not proceed.
It also rejects a selected 0.6 package with a required dependency on any
workspace package omitted by the registry policy.

## Pre-Release Validation Gates

All of the following gates must pass on the exact release commit before
tagging. The canonical combined local gate is `just pr` (also `just ci`).

| Gate | Command | Pass Criteria |
|------|---------|---------------|
| Format | `just fmt-check` (`cargo fmt --all -- --check`) | Exit 0 |
| Lint | `just lint` (clippy, workspace, pedantic) | Exit 0 |
| Build | `cargo build --workspace --release` | Exit 0 |
| Test | `just test` (nextest; excludes BDD and bench crates) | All pass |
| Doctests | `cargo test --workspace --doc` | All pass |
| Docs | `just docs` (`cargo doc --workspace --no-deps`) | No warnings |
| Changelog | target version file + `changie merge --dry-run` | `.changes/v${VERSION}.md` exists and generated output matches `CHANGELOG.md` |
| Publish plan | `cargo run -p xtask -- publish plan --check` | Exit 0 |

The changelog gate is target-specific rather than global-latest-specific. That
keeps supported 0.5.x maintenance releases valid after a newer release line has
already been recorded.

### Hosted checks before tagging

Run **Publish Dry Run** manually on `main` for the selected commit. If path
filters omitted **Publish Plan Check**, dispatch it on the same commit too.
If **CI Quick** skipped its test job, run
`gh workflow run ci-quick.yml --ref main` while `main` still points to that
commit. Manual dispatch runs the tests even for a documentation-only change.
Use a checkout of that commit with authenticated, read-only Actions access
to check the results and record the JSON output in the release ticket.

```bash
python3 scripts/ci/release_readiness.py --repo EffortlessMetrics/copybook-rs \
  --sha "$(git rev-parse HEAD)"
```

The checker resolves the active workflow IDs by their files in the repository.
For each file it selects the highest run number from pushes or manual runs on
`main` at that SHA. Both the run and every required job in its latest attempt
must have completed successfully.

| Workflow | Required evidence |
| --- | --- |
| CI Quick | Path classification, the actual test job and its summary. A skipped test is insufficient. |
| CI | All non-advisory jobs, including each operating system, toolchain and feature combination in the test matrix. |
| Changelog | Change classification and Changie validation. |
| Publish Plan Check | Publish plan validation. |
| Publish Dry Run | Package rehearsal, archive matrix and native archive smoke tests for every [release target](../scripts/ci/release_assets.py). |

Missing, incomplete or unavailable evidence blocks the release. A rerun of
failed jobs alone can omit successful jobs from the latest attempt. In that
case rerun the entire workflow on the same commit. A new run or attempt during
verification also requires another check. Save the source SHA, workflow IDs,
run IDs and attempt numbers together. These results establish technical
readiness only. The approved annotated tag remains a separate requirement.

## Automated release flow

A release is a single automated pipeline driven by
`.github/workflows/publish.yml`:

1. **Trigger**. Push the protected annotated `v*` tag using the recorded
   approval from the [runbook](RELEASE_RUNBOOK.md). Retry failures from that
   same tag-push run.
2. **Hosted evidence**. The read-only `readiness` job repeats the checks above
   for the checked-out commit. The `publish` job depends on its success.
3. **Preflight**. Verify the tag, mainline ancestry, approved commit, workspace
   version, lockfile and clean checkout. Build and test the locked release
   workspace with the approved compiler, excluding `copybook-bench` and
   `copybook-bdd` from tests. Validate package metadata and rehearse the
   registry smoke tests.
4. **Publish plan**: `xtask publish plan --check` regenerates and validates the
   plan; the JSON plan (package set, order, count, sha256) is archived as a
   workflow artifact and is the recovery reference for resumes. Check the
   plan digest and revalidate the source, lockfile and compiler against the
   approval before exposing the registry credential.
5. **Publication**: crates publish in generated dependency order. The publisher
   honors crates.io rate limits (HTTP 429) with backoff derived from the
   registry's retry-after hint, treats an "already exists" response as a
   resume point, and waits for index propagation between crates.
6. **Blocking stable-core registry smoke** (`scripts/ci/release_smoke.sh`):
   installs `copybook-cli@<version>` from crates.io into a clean root and proves
   the published artifacts work: default CLI install, a clean-room consumer
   project exercising the `copybook` facade and the `copybook-rs` redirect
   (byte-identical behavior between them), fixed-length and RDW
   decode/encode/verify round-trips, and byte-identical output between
   single-worker and multi-worker runs. A failure here blocks the release.
7. **Advisory experimental-adapter smoke**: the same script in advisory mode
   (`RELEASE_SMOKE_ADVISORY=1`) installs the CLI with the `arrow` feature.
   Arrow and other experimental adapters are not part of the stable-core
   promise, so this job is non-blocking: a failure produces a follow-up issue,
   not a failed release.
8. **GitHub release**. Stage a draft after the registry smoke, docs availability
   check and native builds. Verify each attached archive and checksum before
   making the release public. The registry receipt, documentation status and
   archive checks prove separate outcomes. A later failure cannot undo
   crates.io publication.

The publish job still targets the `production` environment for continuity and
secrets scoping, but that environment has no required reviewers. The active
`release-tags` ruleset is the authorization boundary for `refs/tags/v*` and
limits who can create, delete, or move release tags.

## Failure and recovery policy

- **Fix forward.** Recovery from a partial publication is inspect-then-resume:
  classify the failure, verify crate visibility on crates.io, and resume from
  the first unpublished crate in the archived plan. The publisher already
  treats an existing version as a successful resume point.
- **Never yank as normal recovery.** Yank is reserved for legal/security
  exceptions and must be documented (reason, approver, exact crates and
  versions, replacement plan). For non-exceptional problems, prefer a patch
  release plus clear migration notes.
- **Never overwrite or move tags.** A published tag is immutable; a corrected
  release gets a new version and a new tag.

See [RELEASE_RUNBOOK.md](RELEASE_RUNBOOK.md) sections 5–7 for the detailed
recovery and rollback procedure.

## Version bumps and changelogs

Changie is the changelog preparation tool. Notable changes land as files under
`.changes/unreleased/`; a release-preparation PR batches them with the explicit
target version and runs `changie merge` to update the canonical `CHANGELOG.md`.
Changie does not choose the release version and is not a publication path. See
[CHANGELOG_GENERATION.md](CHANGELOG_GENERATION.md) and the runbook for the exact
commands.

`release.toml` configures optional `cargo-release` behavior for local version-
bump assistance. It is a convenience only — publication happens exclusively
through the automated flow above, from a tag on `main` whose version equals
`[workspace.package].version`.

## See Also

- [RELEASE_RUNBOOK.md](RELEASE_RUNBOOK.md) — canonical execution runbook
- [CHANGELOG_GENERATION.md](CHANGELOG_GENERATION.md) — Changie fragment and batching workflow
- [STABILITY_GUARANTEES.md](STABILITY_GUARANTEES.md) — stability commitments
- [SUPPORT_POLICY.md](SUPPORT_POLICY.md) — support policy
- [Conventional Commits](https://www.conventionalcommits.org/)
- [Semantic Versioning](https://semver.org/)

## License

Licensed under **AGPL-3.0-or-later**. See [LICENSE](../LICENSE).
