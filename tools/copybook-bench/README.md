<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# `copybook-bench`

Benchmark harness and baseline tooling for `copybook-rs`.

`copybook-bench` holds deterministic performance checks, baseline workflows, and issue-specific
regression suites used by CI and release validation.

## What it does

- Define and run Criterion benches (`decode_performance`, `comp3`, etc.).
- Run regression/acceptance test suites in CI-like conditions.
- Produce performance receipts used by gating and reporting scripts.
- Support optional modes:
  - `progressive` for complexity ramp-up scenarios
  - `diagnostics` for infrastructure overhead measurement
  - `perf` for CI-style performance runs

## Quick start

```bash
cargo bench -p copybook-bench
cargo bench -p copybook-bench --bench comp3
cargo test -p copybook-bench --features perf

COPYBOOK_EXTERNAL_INPUT_MANIFEST="$(pwd)/tools/copybook-bench/test_fixtures/external_input/fixed-ascii.json" \
  cargo bench -p copybook-bench --features external-input --bench external_input_decode

cargo test -p copybook-bench --test baseline_reconciliation
cargo test -p copybook-bench --test regression_detection
cargo test -p copybook-bench --test ci_integration
```

The external-input target is an opt-in diagnostic measurement over one
validated manifest. It can run locally or through the manual
`.github/workflows/external-input-criterion.yml` workflow for the four checked-in
manifests. Both the `external-input` Cargo feature and the manifest environment
variable are required, so ordinary benchmark suites do not launch it. It
reports payload-byte throughput and does not define a threshold, SLO, receipt,
or scheduled performance claim.

To pair an existing generated dataset with its copybook, create a deterministic
schema-valid manifest beside both inputs:

```bash
cargo run -p copybook-bench --bin gen-external-input-manifest -- \
  --copybook record.cpy --dataset records.bin --format fixed --codepage ascii \
  --workload mixed --record-length 256 --output records.json
```

The utility validates framing, records exact copybook/dataset SHA-256 values,
and emits only relative paths. It describes input data; it does not run a
benchmark or establish a performance claim.

## Checked decode workloads

The SLO harness runs the default fixed-record CP037 decoder on both complete
inputs before either timer starts. Each version pins its input SHA-256 and
checks the schema width, bytes consumed, processed count, zero errors, JSONL
row count, row order and the first and last fields of every row.

| Criterion ID | Input | Record bytes | Records in and out |
| --- | --- | ---: | ---: |
| `slo_validation/display_cp037_v1` | Ten CP037 PIC X(50) fields | 500 | 10,000 |
| `slo_validation/comp3_packed_v1` | Ten packed S9(9)V99 fields | 60 | 10,000 |

Run these commands from the workspace root in a clean checkout. The script
replaces the local `scripts/bench/perf.json`. Save that measurement separately
for review and keep the checked-in receipt and baseline unchanged.

```bash
cargo test -p copybook-bench --lib --test gate_test --test ci_integration
cargo bench -p copybook-bench --bench decode_performance -- slo_validation
bash scripts/bench.sh
bash scripts/ci/validate-soak-receipt.sh scripts/bench/perf.json "$(git rev-parse HEAD)"
cargo build --release -p copybook-bench
./target/release/bench-report gate scripts/bench/perf.json \
  --baseline scripts/bench/baseline.json --regression-threshold 5.0
```

The gate refuses the historical baseline until a separately reviewed,
comparable baseline exists. The old DISPLAY series timed decoding errors.
Keep both old series separate from these measurements, including when
rolling back an individual fixture. Change a fixture's ID when its bytes or
decode semantics change. See the [measurement policy](../../docs/PERFORMANCE_GOVERNANCE.md#decode-measurement-boundary-1211).

## Historical performance context

The following legacy values are historical context from the 2025-09-30
measurement (commit `1fa63633`), not current external-input results or SLOs:

| Workload | Baseline | CI Floor |
|----------|----------|----------|
| DISPLAY-heavy | 205 MiB/s | 80 MiB/s |
| COMP-3-heavy | 58 MiB/s | 40 MiB/s |

Current performance claims and CI thresholds are governed by
[`scripts/bench/perf.json`](../../scripts/bench/perf.json),
[`scripts/bench/baseline.json`](../../scripts/bench/baseline.json), and
[`docs/PERFORMANCE_GOVERNANCE.md`](../../docs/PERFORMANCE_GOVERNANCE.md).
The external-input target above remains manual diagnostic telemetry only,
whether run locally or by the hosted workflow; it does not promote a baseline
or establish a threshold, SLO, receipt, or scheduled claim.
See [`BASELINE_METHODOLOGY.md`](BASELINE_METHODOLOGY.md) and
[`docs/PERFORMANCE_GOVERNANCE.md`](../../docs/PERFORMANCE_GOVERNANCE.md) for
the separate canonical baseline procedure and the evidence promotion boundary.
Any future promotion requires pinned input/environment identity, raw
integrity-checked measurements, independent-run variance evidence, baseline
review, and a separately approved threshold or SLO decision. The current
checked-in manifests do not satisfy that promotion boundary; generated
representativeness and scheduled execution remain separate follow-ups.

## License

Licensed under **AGPL-3.0-or-later**. See [LICENSE](../LICENSE).
