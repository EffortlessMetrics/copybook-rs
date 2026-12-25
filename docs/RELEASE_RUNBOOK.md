<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# Release Runbook

**Purpose**: Repeatable release process for publishing `copybook-rs` crates to crates.io.

**Canonical status**: `docs/ROADMAP.md`

---

## Scope and invariants

This runbook is for release execution only. It documents a resumable, ambiguity-safe process that
prefers inspection, checkpoints, and fix-forward recovery. It intentionally does not treat yank as the
default rollback mechanism.

Non-goals:

- publishing directly from a dirty worktree
- publishing from non-`main` branches
- blind recovery by re-running everything
- normal cleanup by yank

---

## 0) Prepare the release changelog in a reviewed PR

Changie preparation happens before selecting the exact release commit. It assembles public release
notes; it does not choose the version, tag the repository, or publish anything.

Choose the target version through the normal versioning decision, then batch the accumulated fragments
with that explicit version:

```bash
VERSION="X.Y.Z"
changie batch "v${VERSION}"
changie merge
```

Review `.changes/v${VERSION}.md` and `CHANGELOG.md`. Curate the batched version file when the release
needs clearer migration or compatibility context, then run `changie merge` again. Do not use
`changie batch auto` to substitute fragment categories for the release version decision.

Before merging the release-preparation PR, prove the target release file exists and the tracked
changelog is reproducible:

```bash
test -f ".changes/v${VERSION}.md"
changie merge --dry-run > /tmp/CHANGELOG.md
diff -u CHANGELOG.md /tmp/CHANGELOG.md
```

Do not require `changie latest` to equal the target. A supported maintenance release can legitimately
batch below a newer release line; the target version file plus reproducible merged output is the
release-line-specific proof.

The release-preparation PR should contain the target `.changes/v${VERSION}.md`, the merged
`CHANGELOG.md`, the corresponding version changes, and any required migration documentation. Once that
PR is merged to `main`, continue below using its exact commit.

See [CHANGELOG_GENERATION.md](CHANGELOG_GENERATION.md) for normal fragment authoring and the migration
baseline.

## 1) Choose the exact release commit

1. Ensure you are on a clean `main` branch:

```bash
git fetch --all --tags
git checkout main
git pull
git status
```

1. Confirm the commit you will tag is exactly what passed the required gates:

```bash
git rev-parse HEAD
```

1. Verify the commit is not dirty:

```bash
test -z "$(git status --porcelain)"
```

---

## 2) Run required gates on the exact commit

```bash
just ci
```

and at minimum:

```bash
just qualify
just e2e-release
bash scripts/ci/package-plan.sh --install-cli
cargo build --locked --release -p copybook-cli
COPYBOOK_CLI_BIN="$(pwd)/target/release/copybook" RELEASE_SMOKE_DEPS=local \
  bash scripts/ci/release_smoke.sh "v${VERSION}"
cargo run -p xtask -- docs sync-tests
cargo run -p xtask -- docs verify-all
cargo run -p xtask -- docs verify-support-matrix
cargo run -p xtask -- publish plan --check
cargo run -p xtask -- publish plan
cargo run -p xtask -- publish plan --format json
```

If any step fails, do not proceed.

The `release_smoke.sh` line rehearses the blocking post-publish smoke. The tag
fixes that script, so a stale probe found after publication cannot be corrected
for that release. The `Publish Dry Run` workflow runs the same rehearsal on
Linux, and `publish.yml` repeats it before the first upload. The rehearsal
also measures Linux peak RSS while verifying 52,428,800 fixed records
(2,621,440,000 bytes). The count must be complete with zero errors and peak
RSS below 256 MiB. This evidence covers the selected Fixed fixture only.

The binary archives ship `THIRD_PARTY_NOTICES.md`. Check that it still matches
the lockfile:

```bash
cargo about generate --all-features --manifest-path crates/copybook-cli/Cargo.toml \
  about.hbs -o THIRD_PARTY_NOTICES.md
git diff --exit-code THIRD_PARTY_NOTICES.md
```

Local `just ci` output is pre-push proof only. The release proof is the CI
output on the exact release commit: record the run IDs or URLs for the
CI Quick, Changelog validate, and Publish Plan Check runs in the release
ticket (for example with `gh run list --branch main --limit 5`). A release
must never cite a local-only gate run as its evidence.

## 3) Capture release plan and evidence

The runbook uses the xtask-generated publish plan as the single publishable
crate source of truth. Its JSON entries retain package role,
version, dependency reason, and compatibility status for recovery and audit;
the workflow publishes the `package` field from each entry. The planner keeps
the established manifest-driven package set for supported 0.5.x patch and
security releases.

```bash
RELEASE_TAG="vX.Y.Z" # no leading whitespace
mkdir -p "release-state/${RELEASE_TAG}"
cargo run --locked -p xtask -- publish plan --format json > "release-state/${RELEASE_TAG}/publish-plan.json"
wc -l "release-state/${RELEASE_TAG}/publish-plan.json"
python3 scripts/ci/release_preflight.py record \
  --plan "release-state/${RELEASE_TAG}/publish-plan.json" \
  --rustc "$(rustc --version)" > "release-state/${RELEASE_TAG}/tag-message.txt"
```

`tag-message.txt` is the candidate approval. It states the commit, version,
publish-plan digest, `Cargo.lock` digest and compiler release. Produce it once,
on the reviewed commit, when the technical GO is given, and keep it in the
release ticket. `record` refuses a commit that is not on `origin/main` or a
tree with changed tracked files. If any of these inputs changes, review the new
candidate and record it again.

Store the following next to the plan:

- `git rev-parse HEAD`
- CI run IDs or URLs for the quick, changelog, and publish-plan gates
- `git log --oneline -1 HEAD`
- a link to the release ticket or tag notes draft

These artifacts are the recovery point source for resumable publishes.

## 4) Tag and publish controls

1. Create the tag from the recorded approval, only after evidence capture is
   complete, and check it before pushing:

```bash
git tag -a "${RELEASE_TAG}" -F "release-state/${RELEASE_TAG}/tag-message.txt"
python3 scripts/ci/release_preflight.py verify --tag "${RELEASE_TAG}" \
  --plan "release-state/${RELEASE_TAG}/publish-plan.json" --rustc "$(rustc --version)"
git push origin "${RELEASE_TAG}"
```

Do not regenerate the message at this point: a message written for whatever
commit is checked out approves nothing.

The push starts `publish.yml` through its `push: tags: 'v*'` trigger. Publishing
is tag-only; if a run fails, retry that same tag-push workflow run through
GitHub Actions rather than opening a second publication entrance.

`publish.yml` uses `tools/xtask` plan output for publish order and count. There
is no approval click: the job still targets the `production` environment
(retained for continuity and secrets scoping), but the environment has no
required reviewers, so an authorized tag push publishes unattended.

The active `release-tags` repository ruleset is the authorization boundary. It
covers `refs/tags/v*`, blocks matching-tag creation/deletion/non-fast-forward
updates by default, and grants the intended Maintain/Admin repository roles the
release bypass. Verify that ruleset remains active before cutting a release.

### What the workflow verifies before the first upload

`publish.yml` runs the same `verify` twice: before the build, and again as the
last step before the registry token is exposed. A failure in either stops the
job with zero `cargo publish` calls. It rejects:

- a lightweight tag, or a missing, duplicated or malformed approval field;
- a commit other than the approved one, or one that is not on `main`;
- a different version in the tag, the workspace or any planned package;
- a different publish plan, lockfile or compiler release;
- tracked files changed by the build or the tests.

The workflow installs the approved compiler release, so a newer patch release
does not invalidate a candidate. The binary jobs build the approved commit with
the same compiler and with `--locked`.

The read-only readiness job verifies the selected main workflows before the
production job starts. It has only Actions and contents read access. Keep
the identities in the release ticket, including the manual Publish Dry Run
for the exact main commit. Use the same Rust 1.98.1 release as the dry run. Dispatch that run with
`gh workflow run publish-dry-run.yml --ref main`. It packages the plan and
smokes the native archives on all four target runners. If a path-filtered
Publish Plan Check did not run on that commit, dispatch it on main too.
Recheck `git rev-parse HEAD` against the selected main SHA and run
`python3 scripts/ci/release_readiness.py --sha "$(git rev-parse HEAD)" --repo EffortlessMetrics/copybook-rs`
before recording the approval.

The lockfile digest covers workspace builds and
the binaries. Each `cargo publish --locked` also resolves its own package
against the registry, where earlier crates of the plan now exist; the root
lockfile does not prove what a downstream consumer will resolve.

---

## 5) Recovery model (resume + fix-forward)

Treat each publish step as potentially ambiguous unless a post-step verification proves success.

### On timeout or interruption

1. Pause and classify the failure as **ambiguous** until checked.
1. Inspect workflow logs and capture the last checkpoint crate index.
1. Record the checkpoint under `release-state/${RELEASE_TAG}/` locally before continuing.
1. For every crate before the failed checkpoint, verify it is visible on crates.io:

```bash
CRATE_NAME="copybook-core"
VERSION="X.Y.Z"
curl -sf "https://crates.io/api/v1/crates/${CRATE_NAME}/${VERSION}" | jq -r '.version.num'
```

1. Rerun the failed jobs of the same tag-push run. The workflow repeats the
   approval checks, then skips a crate only if the checksum in the crates.io
   index equals the checksum of the package built from the approved commit. A
   mismatch means the version came from other source: stop and open an incident.

### On partial visibility

If a crate is present on crates.io at the target version but later crates failed, resume from the next
missing crate; do not republish prior crates.

### If crates.io state is unclear

If index lookups or API checks remain inconclusive:

- stop automated retries
- open an incident note on the release ticket
- do not yank as the first recovery action

---

## 6) Required post-release checks

Run clean-room verification for stable installation and docs references:

```bash
VERSION="X.Y.Z"
cargo install copybook-cli@${VERSION} --locked
cargo install copybook-cli@${VERSION} --locked --features arrow
```
For early local verification before crates are published, pass the workspace
binary explicitly; `RELEASE_SMOKE_DEPS=local` resolves only the fixture crate,
not the CLI, which otherwise installs from crates.io:

```bash
COPYBOOK_CLI_BIN="$(pwd)/target/release/copybook" \
RELEASE_SMOKE_DEPS=local \
  bash scripts/ci/release_smoke.sh "v${VERSION}"
```

This produces a `workspace-assisted` receipt, not the registry-only post-release
proof. Omit adapter feature flags in this local mode (the script requires
registry mode for the advisory adapter smoke).

Validate public visibility from `publish-plan.json` (all crates listed there, including `copybook` and
`copybook-rs`) on both crates.io and docs.rs. Docs availability is checked
from the plan by the `registry-docs` publish job
(`scripts/ci/docs_availability.py`): crate page versus built-docs URL per
package@version, with binary-only crates recorded as not-applicable and
pending builds as pending — never pass, never proven failure. docs.rs answers
404 until it has ingested a new version, so the job waits up to ten minutes in
total before it reports a crate page as missing.

## 6b) Acceptance evidence, durable archive, and retrieval

The blocking smoke job writes a bounded sanitized acceptance receipt
(`copybook-acceptance-receipt/1`: probe/comparison outcomes, step timings,
fixture/toolchain/executable identities as hashes — no record payload) to
`RECEIPT_OUT`, asserts registry-only completed execution, and uploads the
receipt as a 90-day transport artifact. The `registry-docs` job uploads the
docs-availability receipt the same way. The `github-release` job attaches
both as release assets: the release is the durable archive, independent of
Actions retention.

Completion states are distinct — published, accepted, docs available,
archived, closed — and each is recorded, none inferred. The draft notes
record acceptance and documentation. Pending documentation blocks promotion.

Retrieve the record after the local run directory is gone and after
Actions retention expires:

```bash
TAG="vX.Y.Z"
gh release download "${TAG}" \
  --pattern 'acceptance-receipt-*.json' \
  --pattern 'docs-availability-*.json'
python3 -c "import json,glob; [print(f, json.load(open(f))['status' if f.startswith('acceptance') else 'overall']) for f in sorted(glob.glob('acceptance-*.json') + glob.glob('docs-availability-*.json'))]"
```

A simulated unavailable Actions artifact does not destroy the release
record: re-download from the release above. A docs timeout yields a
resumable incomplete receipt (re-run the `registry-docs` job by re-running
the publish workflow's failed jobs); it never triggers republishing,
retagging, or a yank.

## 6c) Prebuilt CLI binaries

The target list in [release_assets.py](../scripts/ci/release_assets.py)
drives the rehearsal and the tag build. The Linux x86_64 and macOS Intel
and Apple Silicon archives use tar.gz. Windows x86_64 uses ZIP. Each
archive contains the executable, README, LICENSE, COPYING and third-party
notices. The release carries a checksum beside each archive and an aggregate
`SHA256SUMS`.

On Linux, verify the archives in an empty directory before installation.

```bash
TAG=v0.9.0
gh release download "$TAG" --repo EffortlessMetrics/copybook-rs \
  --pattern 'copybook-*.tar.gz*' --pattern 'copybook-*.zip*' --pattern SHA256SUMS
sha256sum -c SHA256SUMS
for sidecar in *.sha256; do sha256sum -c "$sidecar"; done
tar -xzf copybook-0.9.0-x86_64-unknown-linux-gnu.tar.gz
./copybook --version
```

On Windows, use the ZIP after comparing both checksum records.

```powershell
$zip = 'copybook-0.9.0-x86_64-pc-windows-msvc.zip'
gh release download v0.9.0 --repo EffortlessMetrics/copybook-rs --pattern "$zip*" --pattern SHA256SUMS
$line = (Get-FileHash -Algorithm SHA256 -LiteralPath $zip).Hash.ToLowerInvariant() + '  ' + $zip
if ((Get-Content -LiteralPath "$zip.sha256") -cne $line -or (Get-Content SHA256SUMS) -cnotcontains $line) { throw 'Checksum mismatch' }
Expand-Archive -LiteralPath $zip -DestinationPath .\copybook-cli
.\copybook-cli\copybook.exe --version
```

The tagged workflow retains the verified builds as transport artifacts,
stages a draft and downloads the attached bytes on each native runner.
The demo conversion must match the explicit expected values outside the
checkout. Completion requires all four attached smoke receipts, a matching
plan, registry-only acceptance and ready documentation. The workflow reads
back the published evidence before promoting the draft. Retrieve
`completion-v0.9.0.json` alongside the acceptance and docs receipts.

Use **Re-run failed jobs** to resume pending docs or a missing native
result. Reuse the retained builds. Upload skips an existing asset only after
a byte comparison. A conflict stops the run for investigation. Leave the
draft incomplete until all required receipts are available.

---

## 7) Rollback guidance

Normal recovery is resumable and fix-forward, not yank.

- Avoid yanking as a routine release recovery path.
- Use yank only when required by legal/security policy.
- For non-exceptional releases, prefer:
  - patch release over cleanup by yank
  - clear migration instructions in changelog and release notes

If yank is used, document:

- reason and approver
- exact crates and versions yanked
- whether a replacement patch release is planned

---

## License

Licensed under **AGPL-3.0-or-later**. See [LICENSE](../LICENSE).
