#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

PERF_RECEIPT_PATH="${PERF_RECEIPT_PATH:-scripts/bench/perf.json}"
PERF_RECEIPT_TMP="${PERF_RECEIPT_PATH}.tmp"
CRITERION_ROOT="${CRITERION_ROOT:-${CRITERION_HOME:-${CARGO_TARGET_DIR:-target}/criterion}/slo_validation}"
PREFLIGHT="${PERF_RECEIPT_TMP}.preflight"
mkdir -p "$(dirname "${PERF_RECEIPT_PATH}")"

# A partial run must never reuse the prior receipt, preflight or estimates.
# Leave the historical Criterion directories intact.
rm -f -- "${PERF_RECEIPT_PATH}" "${PERF_RECEIPT_TMP}" "${PREFLIGHT}"
if [[ "$(basename "${CRITERION_ROOT}")" != slo_validation ]]; then
  echo "CRITERION_ROOT must end in the slo_validation group" >&2
  exit 1
fi
for series in display_cp037_v1 comp3_packed_v1; do
  rm -rf -- "${CRITERION_ROOT}/${series}/new"
done
trap 'rm -f -- "${PERF_RECEIPT_TMP}" "${PREFLIGHT}"' EXIT

if [[ "${COPYBOOK_BENCH_FORCE_FAILURE:-0}" == "1" ]]; then
  echo "forced benchmark failure after stale evidence cleanup" >&2
  exit 42
fi

# Run only the SLO validation benchmarks to capture throughput receipts by default.
# Allow callers to widen scope by exporting BENCH_FILTER. The documented value
# "all" means every benchmark: criterion treats the filter as a substring
# match, so passing the literal "all" would skip the slo_validation benches
# and break the receipt step below. Translate it to an empty filter instead.
BENCH_FILTER="${BENCH_FILTER:-slo_validation}"
bench_filter_args=()
bench_target=()
if [ "${BENCH_FILTER}" != "all" ]; then
  bench_target+=(--bench decode_performance)
  bench_filter_args+=("${BENCH_FILTER}")
fi

# Capture build profile and target CPU flags. Default is x86-64-v3 (not
# native): cached CI artifacts compiled for one runner CPU SIGILL when
# restored on a different CPU generation; override via TARGET_CPU locally.
# cargo bench always uses the optimized bench profile here.
BUILD_PROFILE=release
TARGET_CPU="${TARGET_CPU:-x86-64-v3}"
# Cargo runs each bench from its crate directory. Give Criterion and the
# receipt reader the same absolute location, including for a custom target.
mkdir -p "${CRITERION_ROOT}"
CRITERION_ROOT="$(cd "${CRITERION_ROOT}" && pwd)"
CRITERION_HOME="$(dirname "${CRITERION_ROOT}")" \
  COPYBOOK_SLO_PREFLIGHT="$(cd "$(dirname "${PREFLIGHT}")" && pwd)/$(basename "${PREFLIGHT}")" \
  RUSTFLAGS="-C target-cpu=${TARGET_CPU}" PERF=1 \
  cargo bench -p copybook-bench "${bench_target[@]}" -- "${bench_filter_args[@]}" --quiet

# Function to detect WSL2 environment
detect_wsl2() {
  if [[ -f /proc/version ]] && grep -q "Microsoft\|WSL" /proc/version; then
    echo "true"
  else
    echo "false"
  fi
}

# Function to get CPU information
get_cpu_info() {
  if command -v lscpu >/dev/null 2>&1; then
    lscpu | grep "Model name:" | cut -d':' -f2- | xargs
  elif [[ -f /proc/cpuinfo ]]; then
    grep "model name" /proc/cpuinfo | head -1 | cut -d':' -f2- | xargs
  else
    echo "Unknown CPU"
  fi
}

# Function to get CPU core count
get_cpu_cores() {
  if command -v nproc >/dev/null 2>&1; then
    nproc
  elif [[ -f /proc/cpuinfo ]]; then
    grep -c "^processor" /proc/cpuinfo
  else
    echo "1"
  fi
}

# Function to get OS information
get_os_info() {
  if [[ "$OSTYPE" == "linux-gnu"* ]]; then
    echo "Linux"
  elif [[ "$OSTYPE" == "darwin"* ]]; then
    echo "macOS"
  elif [[ "$OSTYPE" == "msys"* ]] || [[ "$OSTYPE" == "cygwin"* ]]; then
    echo "Windows"
  else
    echo "Unknown"
  fi
}

# Function to get kernel version
get_kernel_version() {
  if command -v uname >/dev/null 2>&1; then
    uname -r
  else
    echo "Unknown"
  fi
}

WSL2_DETECTED="$(detect_wsl2)" \
CPU_MODEL="$(get_cpu_info)" \
CPU_CORES="$(get_cpu_cores)" \
OS_NAME="$(get_os_info)" \
KERNEL_VERSION="$(get_kernel_version)" \
BUILD_PROFILE="${BUILD_PROFILE}" \
TARGET_CPU="${TARGET_CPU}" \
PREFLIGHT="${PREFLIGHT}" \
PERF_RECEIPT_TMP="${PERF_RECEIPT_TMP}" \
CRITERION_ROOT="${CRITERION_ROOT}" \
python3 <<'PY'
import datetime
import json
import math
import os
import pathlib
import subprocess

ROOT = pathlib.Path.cwd()
CRITERION_ROOT = pathlib.Path(os.environ["CRITERION_ROOT"])
OUTPUT_PATH = pathlib.Path(os.environ["PERF_RECEIPT_TMP"])
preflight = json.loads(pathlib.Path(os.environ["PREFLIGHT"]).read_text())
workloads = {"display_cp037_v1": 500, "comp3_packed_v1": 60}
if set(preflight) != set(workloads):
    raise SystemExit("missing or unexpected SLO preflight")

def load_throughput(name: str):
    bench_dir = CRITERION_ROOT / name / "new"
    try:
        estimates = json.loads((bench_dir / "estimates.json").read_text())
        benchmark = json.loads((bench_dir / "benchmark.json").read_text())
        sample = json.loads((bench_dir / "sample.json").read_text())
    except FileNotFoundError as err:
        raise SystemExit(f"missing Criterion output for {name}: {err}") from err

    mean_ns = estimates["mean"]["point_estimate"]
    bytes_processed = benchmark["throughput"]["Bytes"]
    checks = preflight[name]
    full_id = f"slo_validation/{name}"
    if (benchmark["full_id"] != full_id or benchmark["function_id"] != name
            or benchmark["group_id"] != "slo_validation"
            or bytes_processed != workloads[name] * 10_000
            or checks["record_bytes"] != workloads[name]
            or checks["codepage"] != "cp037"
            or checks["records_with_errors"] != 0
            or any(checks[key] != 10_000 for key in
                   ("input_records", "records_processed", "output_records"))
            or not math.isfinite(mean_ns) or mean_ns <= 0):
        raise SystemExit(f"invalid Criterion sample or preflight for {full_id}")
    # Independently bind the estimate to the raw samples from this run.
    iters, times = sample["iters"], sample["times"]
    if not times or len(iters) != len(times) or any(
            not math.isfinite(x) or x <= 0 for x in iters + times):
        raise SystemExit(f"invalid Criterion samples for {full_id}")
    durations = [t / i for t, i in zip(times, iters)]
    if not math.isclose(mean_ns, math.fsum(durations) / len(durations), rel_tol=1e-12):
        raise SystemExit(f"Criterion estimate disagrees with samples for {full_id}")
    mibps = bytes_processed / (mean_ns / 1e9) / (1024 ** 2)
    return {
        "name": full_id,
        "preflight": checks,
        "sample_count": len(durations),
        "mean_ns": mean_ns,
        "bytes_processed": bytes_processed,
        "mean_mibps": mibps,
    }, [bytes_processed / (ns / 1e9) / (1024 ** 2) for ns in durations]

def compute_percentiles(samples: list) -> dict:
    """Keep the aggregate restricted to the two validated series."""
    samples.sort()
    count = len(samples)

    def percentile(frac: float) -> float:
        rank = int(count * frac)
        if rank < 1:
            rank = 1
        if rank > count:
            rank = count
        return samples[rank - 1]

    return {
        "p50_mibps": percentile(0.50),
        "p90_mibps": percentile(0.90),
        "p99_mibps": percentile(0.99),
    }


# Get environment data from shell
build_profile = os.environ["BUILD_PROFILE"]
target_cpu = os.environ["TARGET_CPU"]
wsl2_detected = os.environ["WSL2_DETECTED"] == "true"
cpu_model = os.environ["CPU_MODEL"]
cpu_cores = int(os.environ["CPU_CORES"])
os_name = os.environ["OS_NAME"]
kernel_version = os.environ["KERNEL_VERSION"]

display, display_samples = load_throughput("display_cp037_v1")
comp3, comp3_samples = load_throughput("comp3_packed_v1")

timestamp = datetime.datetime.now(datetime.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")
commit = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip()

# Compute percentiles from criterion sample data BEFORE building report
percentiles = compute_percentiles(display_samples + comp3_samples)

# Create complete performance receipt with ALL metadata INCLUDING summary
# IMPORTANT: Build complete receipt BEFORE hashing - receipt is immutable after hash
summary = {
    "display_mibps": display["mean_mibps"],
    "comp3_mibps": comp3["mean_mibps"],
    "max_rss_mib": 0  # Unmeasured. Do not attribute a helper's RSS to the benchmark.
}
# Merge percentiles into summary if available
summary.update(percentiles)


report = {
    "format_version": "1.0.0",
    "timestamp": timestamp,
    "commit": commit,
    "build_profile": build_profile,
    "target_cpu": target_cpu,
    "environment": {
        "os": os_name,
        "kernel": kernel_version,
        "cpu_model": cpu_model,
        "cpu_cores": cpu_cores,
        "wsl2_detected": wsl2_detected
    },
    "toolchain": subprocess.check_output(["rustc", "-vV"], text=True).strip(),
    "runner": os.environ.get("ImageOS", "local"),
    # Receipt generation records measurements; `bench-report gate` owns the
    # separate pass/fail policy decision and never mutates this sealed receipt.
    "status": "measured",
    "display_mibps": display["mean_mibps"],
    "display_gibps": display["mean_mibps"] / 1024.0,
    "comp3_mibps": comp3["mean_mibps"],
    "benchmarks": [display, comp3],
    "summary": summary
}

# Also retain the run identity in the blocking job log on baseline refusal.
print(json.dumps({k: report[k] for k in (
    "commit", "runner", "environment", "toolchain", "target_cpu", "build_profile", "benchmarks"
)}))
OUTPUT_PATH.parent.mkdir(parents=True, exist_ok=True)
OUTPUT_PATH.write_text(json.dumps(report, indent=2) + "\n")
PY

cargo run --quiet --manifest-path tools/copybook-scripts/Cargo.toml -- seal-perf-receipt "${PERF_RECEIPT_TMP}"
mv "${PERF_RECEIPT_TMP}" "${PERF_RECEIPT_PATH}"

# Receipt is complete and immutable - no post-write modifications
# Note: Percentile aggregation is now done in the Python block above,
# before the integrity hash is computed. soak-aggregate.sh is no longer called.
