<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# Baseline Measurement Methodology

This document describes the canonical procedure for establishing and maintaining performance baselines for copybook-rs benchmark regression testing (Issue #49).

## Overview

Performance baselines provide a stable reference point for detecting performance regressions across code changes. The baseline measurement procedure ensures statistical reliability through multiple independent runs, variance analysis, and standardized measurement conditions.

The opt-in external-input Criterion target is outside this baseline contract:
it provides manual local or hosted telemetry for selected manifests and does
not establish a canonical receipt, baseline, threshold, SLO, gate, or scheduled
result. Use the canonical `scripts/bench/perf.json` and governed baseline
process for current performance claims.

### External-input promotion boundary

The external-input target is not a shortcut into the canonical baseline. Its
manual Criterion output remains diagnostic until a separate reviewed evidence
package satisfies both this methodology and the performance governance policy.
That package must pin the copybook, manifest, dataset, source commit, build
profile, target CPU, and environment; define the workload and its intended
representativeness; retain raw measurements with integrity hashes; complete the
independent-run and coefficient-of-variation analysis below; compare against
the current baseline; and obtain explicit approval for any threshold, gate, or
SLO claim. A receipt, baseline update, blocking gate, and SLO are distinct
decisions and must not be inferred from one another.

This section defines prerequisites only. It does not promote the checked-in
manifests, change `scripts/bench/perf.json` or `scripts/bench/baseline.json`,
set a new floor, or create a scheduled workflow. Generated representative
datasets and scheduling require separate #776 follow-up work.

## Baseline Measurement Procedure

### Prerequisites

1. **Clean Environment**:
   - No background processes consuming significant CPU/memory
   - System rebooted or idle for 5+ minutes
   - Consistent power settings (performance mode recommended)

2. **Required Tools**:
   - Rust 1.98+ toolchain
   - Cargo with release profile configuration
   - Criterion benchmark harness (v0.7+)
   - `bench-report` CLI tool (copybook-bench package)

3. **Hardware Documentation**:
   - Document hardware specifications before measurement
   - See `HARDWARE_SPECS.md` template for required fields
   - Record OS version, kernel version, Rust version

### Step 1: Clean Build Environment

Remove all previous build artifacts to ensure consistent compilation:

```bash
cd /path/to/copybook-rs
cargo clean
cargo build --release --workspace
```

**Validation**: Verify clean build completed without errors and produced optimized binaries.

### Step 2: Execute 5 Independent Measurement Runs

Use an isolated checkout on the same Linux runner class and toolchain for
each set of five independent measurements. Keep each sealed receipt and raw
Criterion directory together. The script checks both complete decode inputs
before timing and pins the CI target CPU. Do not mix the historical ASCII
failure path or per-record microbenchmarks into this study (#1211).

```bash
set -euo pipefail
evidence=$(mktemp -d)
echo "Saving decode evidence in $evidence"
for run in {1..5}; do
    directory="$evidence/run$run"
    CRITERION_HOME="$directory/criterion" PERF_RECEIPT_PATH="$directory/perf.json" \
        bash scripts/bench.sh
    bash scripts/ci/validate-soak-receipt.sh "$directory/perf.json" "$(git rev-parse HEAD)"
done
```

### Step 3: Extract and Analyze Results

Read each series separately. Verify the same workload IDs, input and copybook
digests, record counts, runner, compiler, profile and CPU target across runs.
Review the raw `sample.json`, `benchmark.json` and `estimates.json` alongside each
receipt. Each mean below is the duration in nanoseconds for 10,000 records.

```bash
for id in display_cp037_v1 comp3_packed_v1; do
    for run in {1..5}; do
        directory="$evidence/run$run"
        jq -er --arg name "slo_validation/$id" \
            '.benchmarks[] | select(.name == $name) | [.name, .sample_count, .mean_ns] | @tsv' \
            "$directory/perf.json"
        jq -er '.mean.point_estimate' \
            "$directory/criterion/slo_validation/$id/new/estimates.json"
    done
done
```

### Step 4: Calculate Statistical Variance

Calculate the mean, sample standard deviation and coefficient of variation
(CV) for each workload from the five verified runs.

```bash
python3 - "$evidence" <<'PY'
import json, statistics, sys
from pathlib import Path

runs = [json.loads((Path(sys.argv[1]) / f"run{i}/perf.json").read_text()) for i in range(1, 6)]
for key in ("commit", "runner", "toolchain", "build_profile", "target_cpu", "environment"):
    if any(run[key] != runs[0][key] for run in runs):
        raise SystemExit(f"Inconsistent {key}")
for name in ("display_cp037_v1", "comp3_packed_v1"):
    rows = [next(b for b in run["benchmarks"] if b["name"] == f"slo_validation/{name}") for run in runs]
    if any(row["preflight"] != rows[0]["preflight"] for row in rows):
        raise SystemExit(f"Inconsistent preflight for {name}")
    times = [row["mean_ns"] for row in rows]
    mean, sd = statistics.mean(times), statistics.stdev(times)
    cv = sd / mean * 100
    print(f"{name} mean {mean:.2f} ns, standard deviation {sd:.2f} ns, CV {cv:.2f}%")
    if cv >= 5 or any(abs(t - mean) > 2 * sd for t in times):
        raise SystemExit(f"Linux variance criteria failed for {name}")
PY
```

**Acceptance Criteria**:
- Coefficient of Variation (CV) < 5%
- All 5 runs completed successfully
- No outliers beyond 2 standard deviations

**WSL2 Exception**: CV up to 8% is acceptable for WSL2 environments due to virtualization overhead. Document this in `HARDWARE_SPECS.md`.

### Step 5: Review the baseline decision

Submit comparable Linux evidence for separate review before changing the
blocking baseline at `scripts/bench/baseline.json`. Keep its existing values
and the 5% regression threshold until then. See the [decode measurement
policy](../../docs/PERFORMANCE_GOVERNANCE.md#decode-measurement-boundary-1211).

### Historical promotion examples for issue #49

The following local baseline example and steps 6–8 describe the older report
format. They cannot establish a baseline for the checked decode workloads.

```bash
# Create baseline JSON
cat > /tmp/baseline.json << EOF
{
  "current": {
    "branch": "main",
    "commit": "$(git rev-parse --short HEAD)",
    "timestamp": "$(date -u +%Y-%m-%dT%H:%M:%SZ)",
    "display_gibs": $(python3 -c "print(round(205.56 / 1024, 2))"),
    "comp3_mibs": 57.83,
    "sample_count": 5
  },
  "history": [],
  "updated": "$(date -u +%Y-%m-%dT%H:%M:%SZ)"
}
EOF

# Copy to baseline location
mkdir -p target/baselines
cp /tmp/baseline.json target/baselines/performance.json

# Verify baseline promotion
cargo run --bin bench-report -p copybook-bench -- baseline show
```

**Expected Output**:
```
📊 Baseline (xxxxxxxx): DISPLAY 0.20 GiB/s COMP-3 58 MiB/s [main]
```

### Step 6: Update Documentation

Update the following documentation files with verified baseline numbers:

1. **CLAUDE.md** - Performance section:
   - Update "Targets vs Achieved" with measured throughput
   - Add baseline establishment date and commit
   - Reference hardware specifications

2. **docs/REPORT.md** - Performance Snapshot:
   - Update Executive Summary with baseline numbers
   - Replace "Current Measurements" with "Baseline Measurements"
   - Add measurement environment details

3. **HARDWARE_SPECS.md** - Baseline Update History:
   - Add entry to baseline update table
   - Update performance baselines section
   - Document variance analysis results

### Step 7: Commit Baseline Documentation

Commit the baseline updates to version control:

```bash
git add CLAUDE.md docs/REPORT.md copybook-bench/HARDWARE_SPECS.md
git add copybook-bench/BASELINE_METHODOLOGY.md
git commit -m "feat(bench): establish canonical baseline for Issue #49 AC2

- DISPLAY-heavy: 205 MiB/s (5.04% CV across 5 runs)
- COMP-3-heavy: 58 MiB/s (7.79% CV across 5 runs)
- Measurement environment: WSL2, AMD Ryzen 9 9950X3D
- Baseline commit: $(git rev-parse --short HEAD)

See copybook-bench/HARDWARE_SPECS.md for complete specifications.
See copybook-bench/BASELINE_METHODOLOGY.md for measurement procedures.

Resolves: #49 AC2"
```

### Step 8: Archive Baseline to CI Artifacts

For GitHub Actions integration (Issue #49 AC3):

```yaml
# .github/workflows/benchmark.yml
- name: Archive baseline measurements
  uses: actions/upload-artifact@v3
  with:
    name: performance-baseline
    path: target/baselines/performance.json
    retention-days: 90
```

## Baseline Maintenance

### When to Re-establish Baseline

Re-measure and promote a new baseline when:

1. **Major Performance Improvements**: Code changes that improve throughput by >10%
2. **Algorithm Changes**: Significant changes to encoding/decoding algorithms
3. **Dependency Updates**: Major version updates of performance-critical dependencies
4. **Hardware Changes**: New measurement environment or infrastructure
5. **Scheduled Review**: Quarterly baseline validation (every 3 months)

### Baseline Promotion Criteria

A new baseline should only be promoted if:

- ✅ All 5 measurement runs completed successfully
- ✅ Variance (CV) meets threshold (<5% for native Linux, <8% for WSL2)
- ✅ No regressions detected against previous baseline (unless intentional)
- ✅ Hardware specifications documented
- ✅ Code review approved for baseline promotion

### Baseline History Retention

- Current baseline: Always retained in `target/baselines/performance.json`
- Previous baselines: Archived to `history` array (retain last 10)
- CI artifacts: Retained for 90 days
- Git history: Full baseline history in `HARDWARE_SPECS.md` table

## Regression Detection Workflow

Once baseline is established, use it to detect regressions:

```bash
# Run current benchmarks
PERF=1 cargo bench -p copybook-bench --bench decode_performance

# Generate performance report JSON
cargo run --bin bench-report -p copybook-bench -- validate perf.json

# Compare against baseline
cargo run --bin bench-report -p copybook-bench -- compare perf.json
```

`bench-report compare` flags regressions when a metric is >5% slower than the stored baseline (advisory output; CI gating is handled separately).

## Statistical Methodology

### Measurement Approach

- **Sample Size**: n=5 independent runs provides statistical power for detecting medium-large effect sizes
- **Warmup Period**: 3 seconds eliminates cold-start effects and JIT warmup
- **Measurement Duration**: 10 seconds per benchmark provides stable measurements
- **Confidence Level**: 95% confidence intervals for mean estimates

### Variance Analysis

Coefficient of Variation (CV) is used as the primary variance metric:

```
CV = (Standard Deviation / Mean) × 100%
```

**Interpretation**:
- CV < 3%: Excellent reproducibility
- CV 3-5%: Good reproducibility (acceptable)
- CV 5-8%: Moderate reproducibility (WSL2 acceptable)
- CV > 8%: Poor reproducibility (investigate measurement environment)

### Outlier Detection

Measurements beyond 2 standard deviations from the mean are flagged as outliers. If >20% of measurements are outliers, re-run the baseline procedure with improved environmental control.

## Troubleshooting

### High Variance (CV > 5%)

**Symptoms**: Coefficient of variation exceeds 5% threshold

**Causes**:
- Background processes consuming CPU/memory
- Thermal throttling during measurement
- Inconsistent power settings
- WSL2 virtualization overhead

**Solutions**:
1. Close all unnecessary applications
2. Ensure system is idle before measurement
3. Verify CPU frequency scaling is disabled
4. For WSL2: Accept CV up to 8% and document in specs
5. Consider native Linux environment for production baselines

### Inconsistent Results Across Runs

**Symptoms**: Large variance between individual runs (>20% difference)

**Causes**:
- Non-deterministic code execution
- I/O contention
- Memory pressure

**Solutions**:
1. Verify benchmarks are pure computation (no I/O)
2. Ensure sufficient memory available (>8 GB free)
3. Run on dedicated hardware without other workloads

### Baseline Promotion Fails

**Symptoms**: `bench-report baseline promote` command fails

**Causes**:
- Invalid JSON format
- Missing required fields
- Insufficient permissions

**Solutions**:
1. Validate JSON with `jq .` before promotion
2. Ensure all required fields present (branch, commit, timestamp, metrics)
3. Check file permissions on `target/baselines/` directory

## References

- Issue #49: Benchmark Regression Testing Implementation
- AC2: Performance Baseline Reconciliation
- `HARDWARE_SPECS.md`: Hardware configuration and measurement environment
- `docs/archived/issue-49-tdd-handoff-package.md`: TDD specification and acceptance criteria
- Criterion.rs documentation: https://bheisler.github.io/criterion.rs/book/

## Supplementary Native-Linux Measurement (Issue #546)

> **Scope note.** The measurement below is a *supplementary reproducibility datapoint*
> captured on ephemeral cloud Linux hardware. It is **not** the canonical current metric
> and MUST NOT be cited as one — canonical receipts live in
> [`scripts/bench/perf.json`](../../scripts/bench/perf.json) and are produced on documented
> reference hardware per [`docs/PERFORMANCE_GOVERNANCE.md`](../../docs/PERFORMANCE_GOVERNANCE.md).
> This artifact exists so the profiling *method* is reproducible off the reference machine,
> and to rank the #188 optimization experiments by measured cost. It does **not** overwrite
> `perf.json` and does **not** move any CI floor.

The full receipt is committed at
[`scripts/bench/perf-linux-native.json`](../../scripts/bench/perf-linux-native.json)
(`artifact_class: supplementary-native-linux`).

### Historical reproduction

The commands below describe the original #546 study. The DISPLAY series
predates the CP037 correction and timed the failure path. Use steps 2–4
above for the versioned workloads.

```bash
# 1. Throughput (2+ runs for run-to-run variance)
RUSTFLAGS="-C target-cpu=x86-64-v3" PERF=1 cargo bench -p copybook-bench -- slo_validation --quiet
#    Read target/criterion/slo_validation/*/new/estimates.json for mean + confidence interval.

# 2. Peak RSS (getrusage on a real decode of a generated mixed workload)
python3 -c "import subprocess,resource;subprocess.run(['target/release/copybook','decode',CPY,BIN,'--output','/dev/null','--format','fixed','--codepage','cp037']);print(resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss/1024,'MiB')"

# 3. Hot paths (bounded callgrind over the decode-to-JSONL path)
valgrind --tool=callgrind --callgrind-out-file=cg.out target/release/copybook decode CPY BIN --output /dev/null --format fixed --codepage cp037
callgrind_annotate cg.out
```

### Observed (Intel Xeon @ 2.10 GHz, 4 cores, Linux 6.18.5, release, `target-cpu=native`)

| Workload | Run 1 | Run 2 | Mean | Spread | CI floor | Floor ratio |
|---|---|---|---|---|---|---|
| DISPLAY-heavy | 1747.84 | 1758.51 | 1753.2 MiB/s | 0.3% | 80 MiB/s | 21.9× |
| COMP-3-heavy | 12.25 | 11.54 | 11.9 MiB/s | 3.0% | 8 MiB/s | 1.5× |

Peak RSS decoding 50,000 mixed fixed records to JSONL: **10.0 MiB** (governed ceiling 256 MiB).
DISPLAY intra-run confidence interval is ±0.5%; COMP-3 shows higher run-to-run variance (~3%),
so COMP-3 experiments need ≥5 runs to clear the noise floor.

### Hot-path ranking → recommended #188 experiment order

Callgrind over the end-to-end CLI decode-to-JSONL path shows output I/O (~32%), JSON
serialization (~20%), and allocation/dealloc (~20%) dominate; the copybook decode logic itself
is minor (codepage conversion 2.3%, packed-decimal decode 1.6%, scalar field decode 1.8%).
Implication: **I/O buffering/batching (#547) and hot-path allocation reduction (#548) are the
material end-to-end limiters**, while portable SIMD for codepage conversion (#549) has limited
payoff on the full CLI pipeline and should be gated on a *pure-decode* profile rather than this
end-to-end path.

## Revision History

| Date | Version | Changes |
|------|---------|---------|
| 2025-09-30 | 1.0 | Initial methodology documentation (Issue #49 AC2) |
| 2026-07-19 | 1.1 | Supplementary native-Linux measurement + hot-path ranking (Issue #546) |
