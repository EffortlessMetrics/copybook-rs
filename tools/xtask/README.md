<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# `xtask`

Internal build/maintenance tasks for `copybook-rs`.

`xtask` is a local CLI used by CI and release workflows to keep repository state synchronized.

## What it does

- Sync test status and support-matrix docs from CI artifacts.
- Validate repository reports and metadata consistency.
- Run perf workflows and generate baseline receipts (`perf.json`, `meta.json`).
- Summarize the last benchmark run on request.
- Generate PR Insights with test counts and a reference to the recorded benchmark commit.

## Commands

```bash
cargo run -p xtask -- docs sync-tests
cargo run -p xtask -- docs verify-tests
cargo run -p xtask -- docs verify-support-matrix
cargo run -p xtask -- perf --out-dir target/custom-bench
cargo run -p xtask -- perf --summarize-last
cargo run -p xtask -- pr-insights
```

`pr-insights` writes `pr_comment.md` and appends to `GITHUB_STEP_SUMMARY` when set.
The workflow runs tests without receiving benchmark results for the checkout.
It treats `scripts/bench/perf.json` as a historical reference. Only a full commit
matching `GITHUB_SHA` is identified as a match. That alone cannot verify the
workloads or the receipt's integrity, so the report shows no throughput or SLO
verdict. See the **Performance gate** check when it runs.

## Outputs

- `target/benchmarks/<timestamp>/perf.json`
- `target/benchmarks/<timestamp>/meta.json`
- Updated report blocks in docs when supported by the command.

## License

Licensed under **AGPL-3.0-or-later**. See [LICENSE](../LICENSE).
