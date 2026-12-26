// SPDX-License-Identifier: AGPL-3.0-or-later
//! Tests for the blocking perf gate logic (`bench-report gate`).
//!
//! The gate's pure evaluation logic lives in `copybook_bench::slo` and is
//! exercised here directly. The binary's IO/exit-code wiring is thin and
//! mirrors these cases one-to-one.

#![allow(clippy::expect_used, clippy::unwrap_used, clippy::float_cmp)]

use copybook_bench::GateMetric;
use copybook_bench::decode_workload::{SLO_RECORDS, Workload};
use copybook_bench::evaluate_metric;
use copybook_bench::slo::{
    COMP3_CI_FLOOR_MIBPS, COMP3_FLOOR_MIBPS, DISPLAY_FLOOR_MIBPS, REGRESSION_THRESHOLD_PCT,
    evaluate_metric as eval,
};
use copybook_codec::DecodeOptions;
use serde_json::{Value, json};
use std::fs;
use std::process::Command;
use std::sync::LazyLock;
use tempfile::tempdir;

const THRESHOLD: f64 = REGRESSION_THRESHOLD_PCT;

// ---------------------------------------------------------------------------
// (a) Passing gate: both metrics above floor and within tolerance of baseline
// ---------------------------------------------------------------------------

#[test]
fn gate_passes_when_above_floor_and_within_regression_tolerance() {
    let display = GateMetric {
        label: "DISPLAY",
        current: 200.0,
        baseline: Some(200.0),
    };
    let comp3 = GateMetric {
        label: "COMP-3",
        current: 60.0,
        baseline: Some(60.0),
    };

    let d = evaluate_metric(&display, true, DISPLAY_FLOOR_MIBPS, THRESHOLD);
    let c = evaluate_metric(&comp3, true, COMP3_CI_FLOOR_MIBPS, THRESHOLD);

    assert!(!d.failed, "DISPLAY should pass: {}", d.reasons.join("; "));
    assert!(!c.failed, "COMP-3 should pass: {}", c.reasons.join("; "));
    // Delta should be ~0% (no regression).
    assert_eq!(d.delta_pct, Some(0.0));
    assert_eq!(c.delta_pct, Some(0.0));
}

// ---------------------------------------------------------------------------
// (b) DISPLAY absolute floor breach (no baseline needed)
// ---------------------------------------------------------------------------

#[test]
fn display_floor_breach_fails_without_baseline() {
    let display = GateMetric {
        label: "DISPLAY",
        current: 70.0,
        baseline: None,
    };
    let d = evaluate_metric(&display, true, DISPLAY_FLOOR_MIBPS, THRESHOLD);

    assert!(d.failed);
    assert!(d.reasons.iter().any(|r| r.contains("below absolute floor")));
    assert_eq!(d.floor_enforced, Some(DISPLAY_FLOOR_MIBPS));
}

// ---------------------------------------------------------------------------
// (c) DISPLAY regression > threshold vs baseline
// ---------------------------------------------------------------------------

#[test]
fn display_regression_beyond_threshold_fails() {
    // 10% slower than baseline 200 -> current 180, delta -10% < -5%.
    let display = GateMetric {
        label: "DISPLAY",
        current: 180.0,
        baseline: Some(200.0),
    };
    let d = evaluate_metric(&display, true, DISPLAY_FLOOR_MIBPS, THRESHOLD);

    assert!(d.failed);
    assert!(d.reasons.iter().any(|r| r.contains("regression")));
    assert_eq!(d.delta_pct, Some(-10.0));
}

#[test]
fn display_regression_within_threshold_passes() {
    // 4% slower than baseline 200 -> current 192, delta -4% > -5% threshold.
    let display = GateMetric {
        label: "DISPLAY",
        current: 192.0,
        baseline: Some(200.0),
    };
    let d = evaluate_metric(&display, true, DISPLAY_FLOOR_MIBPS, THRESHOLD);

    assert!(
        !d.failed,
        "within-threshold regression should not fail: {}",
        d.reasons.join("; ")
    );
}

// ---------------------------------------------------------------------------
// (d) COMP-3 absolute floor breach (CI-grounded floor of 8 MiB/s is enforced)
// ---------------------------------------------------------------------------

#[test]
fn comp3_floor_breach_fails_without_baseline() {
    // 5 MiB/s is below the CI floor of 8. No baseline needed to fail.
    let comp3 = GateMetric {
        label: "COMP-3",
        current: 5.0,
        baseline: None,
    };
    let c = evaluate_metric(&comp3, true, COMP3_CI_FLOOR_MIBPS, THRESHOLD);

    assert!(c.failed);
    assert!(c.reasons.iter().any(|r| r.contains("below absolute floor")));
    assert_eq!(c.floor_enforced, Some(COMP3_CI_FLOOR_MIBPS));
}

// ---------------------------------------------------------------------------
// (e) COMP-3 regression > threshold vs baseline (floor enforced too)
// ---------------------------------------------------------------------------

#[test]
fn comp3_regression_beyond_threshold_fails() {
    // Current 10 vs baseline 20 = -50% regression (fails relative gate).
    // 10 is above the 8 floor, so the floor does not fire; only regression.
    let comp3 = GateMetric {
        label: "COMP-3",
        current: 10.0,
        baseline: Some(20.0),
    };
    let c = evaluate_metric(&comp3, true, COMP3_CI_FLOOR_MIBPS, THRESHOLD);

    assert!(c.failed);
    assert!(c.reasons.iter().any(|r| r.contains("regression")));
    assert!(
        !c.reasons.iter().any(|r| r.contains("absolute floor")),
        "above-floor COMP-3 should not trip the absolute check"
    );
    assert_eq!(c.floor_enforced, Some(COMP3_CI_FLOOR_MIBPS));
}

// ---------------------------------------------------------------------------
// (f) Missing baseline: relative gate skipped, but absolute floor still holds
// ---------------------------------------------------------------------------

#[test]
fn missing_baseline_does_not_fail_when_above_floor() {
    // COMP-3 with no baseline and an above-floor value passes entirely
    // (floor satisfied, no baseline to compare for regression).
    let comp3 = GateMetric {
        label: "COMP-3",
        current: 15.0,
        baseline: None,
    };
    let c = evaluate_metric(&comp3, true, COMP3_CI_FLOOR_MIBPS, THRESHOLD);

    assert!(
        !c.failed,
        "COMP-3 above floor with no baseline must pass: {}",
        c.reasons.join("; ")
    );
    assert!(c.reasons.is_empty());
    assert_eq!(c.delta_pct, None);
}

#[test]
fn missing_baseline_still_fails_on_floor_breach() {
    // No baseline, but below floor -> absolute gate still fires.
    let comp3 = GateMetric {
        label: "COMP-3",
        current: 3.0,
        baseline: None,
    };
    let c = evaluate_metric(&comp3, true, COMP3_CI_FLOOR_MIBPS, THRESHOLD);
    assert!(c.failed);
    assert_eq!(c.delta_pct, None, "no baseline => no delta");
}

#[test]
fn zero_baseline_is_treated_as_missing() {
    // A zero/missing baseline value is skipped (graceful), not a failure —
    // provided the absolute floor is satisfied.
    let comp3 = GateMetric {
        label: "COMP-3",
        current: 15.0,
        baseline: Some(0.0),
    };
    let c = evaluate_metric(&comp3, true, COMP3_CI_FLOOR_MIBPS, THRESHOLD);
    assert!(!c.failed);
}

// ---------------------------------------------------------------------------
// Boundary: regression exactly at the threshold should pass (strict <)
// ---------------------------------------------------------------------------

#[test]
fn regression_exactly_at_threshold_passes() {
    // 5% regression exactly -> delta == -threshold, not < -threshold.
    // current = baseline * 0.95. Use baseline 200, current 190.
    let display = GateMetric {
        label: "DISPLAY",
        current: 190.0,
        baseline: Some(200.0),
    };
    let d = evaluate_metric(&display, true, DISPLAY_FLOOR_MIBPS, 5.0);
    assert!(
        !d.failed,
        "regression exactly at threshold should pass: {}",
        d.reasons.join("; ")
    );
}

#[test]
fn absolute_floor_boundaries_pass() {
    let display = GateMetric {
        label: "DISPLAY",
        current: DISPLAY_FLOOR_MIBPS,
        baseline: None,
    };
    let comp3 = GateMetric {
        label: "COMP-3",
        current: COMP3_CI_FLOOR_MIBPS,
        baseline: None,
    };

    assert!(!evaluate_metric(&display, true, DISPLAY_FLOOR_MIBPS, THRESHOLD).failed);
    assert!(!evaluate_metric(&comp3, true, COMP3_CI_FLOOR_MIBPS, THRESHOLD).failed);
}

// These synthetic outcomes must never overwrite the actual CI gate summary.
fn gate_command() -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_bench-report"));
    command.env_remove("GITHUB_STEP_SUMMARY");
    command
}

#[test]
fn gate_cli_fails_closed_for_missing_and_malformed_receipts() {
    let temp = tempdir().expect("create gate fixture directory");
    let missing = temp.path().join("missing.json");
    let malformed = temp.path().join("malformed.json");
    fs::write(&malformed, "{not-json").expect("write malformed gate fixture");

    for receipt in [&missing, &malformed] {
        let status = gate_command()
            .args(["gate", receipt.to_str().expect("fixture path is UTF-8")])
            .status()
            .expect("run bench-report gate");
        assert!(!status.success(), "invalid receipt must fail closed");
    }
}

// Reuse real preflights. Only durations and rates are synthetic for boundary tests.
fn measured(display: f64, comp3: f64) -> Value {
    static PROOF: LazyLock<[Value; 2]> = LazyLock::new(|| {
        [Workload::Display, Workload::Comp3].map(|kind| {
            kind.prepare(SLO_RECORDS, &DecodeOptions::default())
                .unwrap()
                .evidence
        })
    });
    let sample = |kind: Workload, proof: &Value, rate: f64| {
        let bytes = u32::try_from(kind.record_bytes() * SLO_RECORDS).unwrap();
        json!({
            "name": format!("slo_validation/{}", kind.id()),
            "preflight": proof, "bytes_processed": bytes, "sample_count": 100,
            "mean_ns": f64::from(bytes) * 1e9 / 1_048_576.0 / rate, "mean_mibps": rate,
        })
    };
    json!({
        "status": "measured",
        "benchmarks": [
            sample(Workload::Display, &PROOF[0], display),
            sample(Workload::Comp3, &PROOF[1], comp3)
        ],
        "display_mibps": display, "comp3_mibps": comp3,
        "summary": {"display_mibps": display, "comp3_mibps": comp3}
    })
}

fn gate(receipt: &Value, baseline: Option<&Value>) -> std::process::Output {
    let dir = tempdir().unwrap();
    let current = dir.path().join("perf.json");
    fs::write(&current, receipt.to_string()).unwrap();
    let mut command = gate_command();
    command.arg("gate").arg(current);
    if let Some(value) = baseline {
        let path = dir.path().join("baseline.json");
        fs::write(&path, value.to_string()).unwrap();
        command
            .arg("--baseline")
            .arg(path)
            .args(["--regression-threshold", "5.0"]);
    }
    command.output().unwrap()
}

#[test]
fn gate_cli_exit_status_matches_absolute_floor_decision() {
    assert!(gate(&measured(80.0, 8.0), None).status.success());
    assert!(!gate(&measured(79.9, 8.0), None).status.success());
    assert!(!gate(&measured(80.0, 7.9), None).status.success());
}

#[test]
fn gate_cli_requires_comparable_samples_and_keeps_five_percent_boundary() {
    let historical = json!({"display_mibps": 200.0, "comp3_mibps": 20.0});
    let baseline = measured(200.0, 20.0);
    assert!(!gate(&historical, None).status.success());
    let rejection = gate(&baseline, Some(&historical));
    assert!(!rejection.status.success());
    assert!(String::from_utf8_lossy(&rejection.stderr).contains("incompatible baseline"));
    let below = gate(&measured(70.0, 20.0), Some(&historical));
    assert!(!below.status.success());
    let errors = String::from_utf8_lossy(&below.stderr);
    assert!(errors.contains("incompatible baseline") && errors.contains("below absolute floor"));
    assert!(
        gate(&measured(190.0, 19.0), Some(&baseline))
            .status
            .success()
    );
    assert!(
        !gate(&measured(189.9, 19.0), Some(&baseline))
            .status
            .success()
    );
    assert!(
        !gate(&measured(190.0, 18.9), Some(&baseline))
            .status
            .success()
    );
}

#[test]
fn gate_cli_rejects_missing_policy_arguments_and_nonfinite_thresholds() {
    let dir = tempdir().unwrap();
    let receipt = dir.path().join("perf.json");
    fs::write(&receipt, measured(200.0, 20.0).to_string()).unwrap();
    for options in [
        &["--baseline"][..],
        &["--regression-threshold"],
        &["--regression-threshold", "NaN"],
        &["--regression-threshold", "inf"],
        &["--regression-threshold", "-1"],
    ] {
        let result = gate_command()
            .arg("gate")
            .arg(&receipt)
            .args(options)
            .output()
            .unwrap();
        assert!(!result.status.success(), "accepted {options:?}");
    }
}

#[test]
fn gate_cli_rejects_mismatched_or_incomplete_evidence_even_with_passing_totals() {
    for (field, wrong) in [
        ("/status", json!("pass")),
        (
            "/benchmarks/0/name",
            json!("slo_validation/display_heavy_slo_80mbps"),
        ),
        (
            "/benchmarks/1/name",
            json!("slo_validation/display_cp037_v1"),
        ),
        ("/benchmarks/0/preflight/codepage", json!("ascii")),
        ("/benchmarks/1/preflight/records_with_errors", json!(1)),
        ("/benchmarks/0/preflight/output_records", json!(0)),
        ("/benchmarks/1/preflight/records_processed", json!(9999)),
        ("/benchmarks/0/preflight/input_sha256", json!("wrong")),
        ("/benchmarks/1/preflight/copybook_sha256", json!("wrong")),
        ("/benchmarks/0/bytes_processed", json!(600_000)),
        ("/benchmarks/1/mean_ns", json!(1)),
        ("/benchmarks/0/sample_count", json!(0)),
        ("/display_mibps", json!(210.0)),
        ("/summary/comp3_mibps", json!(21.0)),
    ] {
        let mut receipt = measured(200.0, 20.0);
        *receipt.pointer_mut(field).unwrap() = wrong;
        let result = gate(&receipt, None);
        assert!(!result.status.success(), "accepted bad {field}");
        assert!(String::from_utf8_lossy(&result.stderr).contains("invalid decode receipt"));
    }
}

// ---------------------------------------------------------------------------
// Improvement is never a failure
// ---------------------------------------------------------------------------

#[test]
fn improvement_does_not_fail() {
    let display = GateMetric {
        label: "DISPLAY",
        current: 300.0,
        baseline: Some(200.0),
    };
    let d = evaluate_metric(&display, true, DISPLAY_FLOOR_MIBPS, THRESHOLD);
    assert!(!d.failed);
    assert_eq!(d.delta_pct, Some(50.0));
}

// ---------------------------------------------------------------------------
// Constants sanity (guard against accidental drift)
// ---------------------------------------------------------------------------

#[test]
fn slo_constants_match_documented_values() {
    assert_eq!(DISPLAY_FLOOR_MIBPS, 80.0);
    // Reference-hardware value, retained for documentation (not enforced).
    assert_eq!(COMP3_FLOOR_MIBPS, 40.0);
    // CI-grounded enforced floor.
    assert_eq!(COMP3_CI_FLOOR_MIBPS, 8.0);
    assert_eq!(REGRESSION_THRESHOLD_PCT, 5.0);
}

// ---------------------------------------------------------------------------
// Ensure the aliased re-export and direct path agree (regression guard
// against a future refactor that moves one but not the other).
// ---------------------------------------------------------------------------

#[test]
fn reexported_evaluate_metric_matches_direct_path() {
    let m = GateMetric {
        label: "DISPLAY",
        current: 100.0,
        baseline: Some(100.0),
    };
    let via_reexport = evaluate_metric(&m, true, DISPLAY_FLOOR_MIBPS, THRESHOLD);
    let via_path = eval(&m, true, DISPLAY_FLOOR_MIBPS, THRESHOLD);
    assert_eq!(via_reexport.failed, via_path.failed);
    assert_eq!(via_reexport.delta_pct, via_path.delta_pct);
}
