// SPDX-License-Identifier: AGPL-3.0-or-later
//! Source-to-source compatibility comparison domain.
//!
//! Compares two advisory evaluations and an optional resolved-schema diff,
//! emitting a versioned, stability-classified report with a closed finding
//! taxonomy. The CLI renders this value; it adds no verdict of its own.

use crate::schema_diff::{FieldChange, FieldChangeKind, SchemaDiff};
use copybook_support_matrix::advise::{
    AdviseResult, AssessmentStatus, ScenarioChange, Verdict, compare_assessments, status_rank,
};
use serde::{Deserialize, Serialize};

/// Machine-readable report contract version (`compat/2`).
pub const COMPAT_REPORT_SCHEMA_VERSION: &str = "compat/2";
/// Stability class for automation gates (beta until 1.0 freeze).
pub const COMPAT_REPORT_STABILITY_CLASS: &str = "beta";

/// Overall compatibility verdict under a `--fail-on` policy.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum CompatVerdict {
    /// No finding violates the active policy.
    Compatible,
    /// At least one finding violates the active policy.
    Incompatible,
    /// The comparison could not be established on both sides.
    Inconclusive,
}

/// CI policy consumed by [`compare_compat`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum FailOnPolicy {
    /// Fail on newly blocked input and layout breaks.
    Breaking,
    /// Fail on any worsening scenario or layout finding.
    Any,
}

/// Closed finding taxonomy (#1082 / #1099).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum FindingClassification {
    /// Byte layout refuses data the base accepted.
    Breaking,
    /// Representation changed without offset/length movement.
    Semantic,
    /// Scenario support worsened without a new hard refusal.
    Risky,
    /// Scenario newly refuses input the base accepted.
    Blocked,
    /// Non-regressive or informational movement.
    Cosmetic,
    /// Non-breaking layout addition (overlapping view or tail field).
    Additive,
}

/// What dimension produced a finding.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum FindingKind {
    /// Scenario ledger row changed.
    Scenario,
    /// Resolved field layout changed.
    SchemaField,
    /// Fixed record length changed.
    RecordLength,
}

/// One deterministic compatibility finding.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct CompatFinding {
    pub kind: FindingKind,
    pub classification: FindingClassification,
    /// Scenario id or field path (or `record.length`).
    pub identity: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub base_rank: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub head_rank: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub base_signature: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub head_signature: Option<String>,
}

/// Documented layout dimensions not compared by [`SchemaDiff`].
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct LayoutLimitation {
    pub dimension: String,
    pub detail: String,
}

/// Scenario row in report shape (legacy-compatible, ranks included).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct CompatScenarioChange {
    pub scenario_id: String,
    pub base: AssessmentStatus,
    pub head: AssessmentStatus,
    pub base_rank: u8,
    pub head_rank: u8,
    pub regression: bool,
    pub breaking: bool,
    pub improvement: bool,
}

/// Schema row in report shape (legacy-compatible).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct CompatSchemaChange {
    pub field: String,
    pub kind: String,
    pub breaking: bool,
    pub base_offset: Option<u32>,
    pub base_len: Option<u32>,
    pub head_offset: Option<u32>,
    pub head_len: Option<u32>,
}

/// Machine-readable compat report. Human and JSON renderers project this value.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct CompatReport {
    pub schema_version: String,
    pub stability_class: String,
    pub report_version: u32,
    pub verdict: CompatVerdict,
    pub fail_on: FailOnPolicy,
    pub base_fingerprint: Option<String>,
    pub head_fingerprint: Option<String>,
    pub findings: Vec<CompatFinding>,
    pub layout_limitations: Vec<LayoutLimitation>,
    pub changes: Vec<CompatScenarioChange>,
    pub schema_breaking: bool,
    pub base_lrecl: Option<u32>,
    pub head_lrecl: Option<u32>,
    pub schema_changes: Vec<CompatSchemaChange>,
}

impl CompatReport {
    /// Pretty-printed JSON with deterministic finding order (stable across runs).
    #[must_use]
    pub fn to_json_pretty(&self) -> String {
        serde_json::to_string_pretty(self).unwrap_or_else(|_| {
            format!(
                "{{\n  \"schema_version\": \"{COMPAT_REPORT_SCHEMA_VERSION}\",\n  \"verdict\": \"inconclusive\"\n}}"
            )
        })
    }
}

/// Stable sort for machine findings (classification, kind, identity).
fn sort_findings(findings: &mut [CompatFinding]) {
    findings.sort_by(finding_sort_key);
}

fn finding_sort_key(left: &CompatFinding, right: &CompatFinding) -> std::cmp::Ordering {
    let left_class = finding_class_rank(left.classification);
    let right_class = finding_class_rank(right.classification);
    left_class
        .cmp(&right_class)
        .then_with(|| left.kind.cmp(&right.kind))
        .then_with(|| left.identity.cmp(&right.identity))
}

const fn finding_class_rank(classification: FindingClassification) -> u8 {
    match classification {
        FindingClassification::Breaking => 0,
        FindingClassification::Blocked => 1,
        FindingClassification::Semantic => 2,
        FindingClassification::Risky => 3,
        FindingClassification::Additive => 4,
        FindingClassification::Cosmetic => 5,
    }
}

/// Layout dimensions excluded from field-by-field diff (#1099 handoff to #1121).
#[must_use]
pub fn layout_coverage_limitations() -> Vec<LayoutLimitation> {
    vec![
        LayoutLimitation {
            dimension: "level-88".to_owned(),
            detail: "Level-88 VALUE clauses are non-storage; resolved layout diff does not compare condition semantics.".to_owned(),
        },
        LayoutLimitation {
            dimension: "renames".to_owned(),
            detail: "Level-66 RENAMES aliases are non-storage; resolved layout diff does not compare rename spans.".to_owned(),
        },
    ]
}

/// Compare base vs head under `fail_on` and return the closed report.
#[must_use]
pub fn compare_compat(
    base: &AdviseResult,
    head: &AdviseResult,
    schema_diff: Option<&SchemaDiff>,
    fail_on: FailOnPolicy,
) -> CompatReport {
    let verdict = derive_verdict(base, head, schema_diff, fail_on);
    let scenario_changes = compare_assessments(&base.scenarios, &head.scenarios);
    let mut findings = Vec::new();
    let changes: Vec<CompatScenarioChange> = scenario_changes
        .iter()
        .map(|change| scenario_row(change, &mut findings))
        .collect();
    if let Some(diff) = schema_diff
        && diff.lrecl_changed()
    {
        findings.push(CompatFinding {
            kind: FindingKind::RecordLength,
            classification: FindingClassification::Breaking,
            identity: "record.length".to_owned(),
            base_rank: None,
            head_rank: None,
            base_signature: diff.base_lrecl.map(|value| value.to_string()),
            head_signature: diff.head_lrecl.map(|value| value.to_string()),
        });
    }
    let schema_changes: Vec<CompatSchemaChange> = schema_diff.map_or_else(Vec::new, |diff| {
        diff.changes
            .iter()
            .map(|change| schema_row(change, &mut findings))
            .collect()
    });
    let schema_breaking = schema_diff.is_some_and(SchemaDiff::is_breaking);
    let layout_limitations = layout_coverage_limitations();
    sort_findings(&mut findings);
    if verdict == CompatVerdict::Inconclusive {
        findings.clear();
    }
    CompatReport {
        schema_version: COMPAT_REPORT_SCHEMA_VERSION.to_owned(),
        stability_class: COMPAT_REPORT_STABILITY_CLASS.to_owned(),
        report_version: 2,
        verdict,
        fail_on,
        base_fingerprint: base.copybook_fingerprint.clone(),
        head_fingerprint: head.copybook_fingerprint.clone(),
        findings,
        layout_limitations,
        changes,
        schema_breaking,
        base_lrecl: schema_diff.and_then(|diff| diff.base_lrecl),
        head_lrecl: schema_diff.and_then(|diff| diff.head_lrecl),
        schema_changes,
    }
}

fn derive_verdict(
    base: &AdviseResult,
    head: &AdviseResult,
    schema_diff: Option<&SchemaDiff>,
    fail_on: FailOnPolicy,
) -> CompatVerdict {
    if matches!(base.verdict, Verdict::InvalidInput | Verdict::ToolFailure) {
        return CompatVerdict::Inconclusive;
    }
    if matches!(head.verdict, Verdict::InvalidInput | Verdict::ToolFailure) {
        return CompatVerdict::Incompatible;
    }
    let Some(schema_diff) = schema_diff else {
        return CompatVerdict::Inconclusive;
    };
    if schema_diff.is_breaking() {
        return CompatVerdict::Incompatible;
    }
    let scenario_changes = compare_assessments(&base.scenarios, &head.scenarios);
    let violates = scenario_changes
        .iter()
        .any(|change| scenario_violates_policy(change, fail_on));
    if violates {
        return CompatVerdict::Incompatible;
    }
    if schema_diff.lrecl_changed() {
        return CompatVerdict::Incompatible;
    }
    CompatVerdict::Compatible
}

fn scenario_violates_policy(change: &ScenarioChange, fail_on: FailOnPolicy) -> bool {
    let classification = classify_scenario_change(change);
    match fail_on {
        FailOnPolicy::Breaking => {
            classification == FindingClassification::Blocked
                || classification == FindingClassification::Breaking
        }
        FailOnPolicy::Any => matches!(
            classification,
            FindingClassification::Blocked
                | FindingClassification::Breaking
                | FindingClassification::Risky
                | FindingClassification::Semantic
        ),
    }
}

fn classify_scenario_change(change: &ScenarioChange) -> FindingClassification {
    if change.is_breaking() {
        FindingClassification::Blocked
    } else if change.is_regression() {
        FindingClassification::Risky
    } else {
        FindingClassification::Cosmetic
    }
}

fn classify_schema_field(change: &FieldChange) -> FindingClassification {
    match change.kind {
        FieldChangeKind::Removed => FindingClassification::Breaking,
        FieldChangeKind::Added => FindingClassification::Additive,
        FieldChangeKind::Changed => match (change.base.as_ref(), change.head.as_ref()) {
            (Some(base), Some(head)) if base.offset == head.offset && base.len == head.len => {
                FindingClassification::Semantic
            }
            _ => FindingClassification::Breaking,
        },
    }
}

fn scenario_row(
    change: &ScenarioChange,
    findings: &mut Vec<CompatFinding>,
) -> CompatScenarioChange {
    let classification = classify_scenario_change(change);
    findings.push(CompatFinding {
        kind: FindingKind::Scenario,
        classification,
        identity: change.scenario_id.clone(),
        base_rank: Some(status_rank(change.base)),
        head_rank: Some(status_rank(change.head)),
        base_signature: None,
        head_signature: None,
    });
    CompatScenarioChange {
        scenario_id: change.scenario_id.clone(),
        base: change.base,
        head: change.head,
        base_rank: status_rank(change.base),
        head_rank: status_rank(change.head),
        regression: change.is_regression(),
        breaking: change.is_breaking(),
        improvement: !change.is_regression(),
    }
}

fn schema_row(change: &FieldChange, findings: &mut Vec<CompatFinding>) -> CompatSchemaChange {
    let classification = classify_schema_field(change);
    let kind = match change.kind {
        FieldChangeKind::Added => "added".to_owned(),
        FieldChangeKind::Removed => "removed".to_owned(),
        FieldChangeKind::Changed => "changed".to_owned(),
    };
    let breaking = !matches!(change.kind, FieldChangeKind::Added);
    findings.push(CompatFinding {
        kind: FindingKind::SchemaField,
        classification,
        identity: change.path.clone(),
        base_rank: None,
        head_rank: None,
        base_signature: change.base.as_ref().map(|layout| layout.signature.clone()),
        head_signature: change.head.as_ref().map(|layout| layout.signature.clone()),
    });
    CompatSchemaChange {
        field: change.path.clone(),
        kind,
        breaking,
        base_offset: change.base.as_ref().map(|layout| layout.offset),
        base_len: change.base.as_ref().map(|layout| layout.len),
        head_offset: change.head.as_ref().map(|layout| layout.offset),
        head_len: change.head.as_ref().map(|layout| layout.len),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use copybook_support_matrix::advise::{
        ADVISE_RESULT_SCHEMA_VERSION, ADVISE_STABILITY_CLASS, AssessmentStatus, EffectiveOptions,
        RedactionState, ScenarioAssessment, Verdict,
    };

    fn assessment(id: &str, status: AssessmentStatus) -> ScenarioAssessment {
        ScenarioAssessment::bounded(id, status, "stable")
    }

    fn advise(scenarios: Vec<ScenarioAssessment>, verdict: Verdict) -> AdviseResult {
        let mut result = AdviseResult::bounded(
            EffectiveOptions::bounded("fixed", "cp037", "normative"),
            scenarios,
            0,
            RedactionState::locked_down(),
            "copybook test",
        );
        result.schema_version = ADVISE_RESULT_SCHEMA_VERSION.to_owned();
        result.stability_class = ADVISE_STABILITY_CLASS.to_owned();
        result.verdict = verdict;
        result
    }

    #[test]
    fn blocked_scenario_classifies_and_fails_breaking_policy() {
        use AssessmentStatus::{Rejected, Supported};
        let base = advise(
            vec![assessment("struct.odo.tail_fixed", Supported)],
            Verdict::Supported,
        );
        let head = advise(
            vec![assessment("struct.odo.tail_fixed", Rejected)],
            Verdict::Rejected,
        );
        let report = compare_compat(
            &base,
            &head,
            Some(&SchemaDiff {
                changes: vec![],
                base_lrecl: Some(10),
                head_lrecl: Some(10),
            }),
            FailOnPolicy::Breaking,
        );
        assert_eq!(report.verdict, CompatVerdict::Incompatible);
        assert!(
            report
                .findings
                .iter()
                .any(|finding| finding.classification == FindingClassification::Blocked)
        );
        let change = report
            .changes
            .iter()
            .find(|row| row.scenario_id == "struct.odo.tail_fixed")
            .expect("scenario row");
        assert_eq!(change.base_rank, 0);
        assert_eq!(change.head_rank, 4);
    }

    #[test]
    fn risky_scenario_regression_fails_any_not_breaking() {
        use AssessmentStatus::{Limited, Supported};
        let base = advise(
            vec![assessment("struct.odo.tail_fixed", Supported)],
            Verdict::Supported,
        );
        let head = advise(
            vec![assessment("struct.odo.tail_fixed", Limited)],
            Verdict::SupportedWithLimits,
        );
        let breaking = compare_compat(
            &base,
            &head,
            Some(&SchemaDiff {
                changes: vec![],
                base_lrecl: Some(4),
                head_lrecl: Some(4),
            }),
            FailOnPolicy::Breaking,
        );
        assert_eq!(breaking.verdict, CompatVerdict::Compatible);
        let any = compare_compat(
            &base,
            &head,
            Some(&SchemaDiff {
                changes: vec![],
                base_lrecl: Some(4),
                head_lrecl: Some(4),
            }),
            FailOnPolicy::Any,
        );
        assert_eq!(any.verdict, CompatVerdict::Incompatible);
        assert!(
            any.findings
                .iter()
                .any(|finding| finding.classification == FindingClassification::Risky)
        );
    }

    #[test]
    fn invalid_base_is_inconclusive_invalid_head_incompatible() {
        let base = advise(vec![], Verdict::InvalidInput);
        let head = advise(vec![], Verdict::Supported);
        assert_eq!(
            compare_compat(&base, &head, None, FailOnPolicy::Breaking).verdict,
            CompatVerdict::Inconclusive
        );
        assert_eq!(
            compare_compat(&head, &base, None, FailOnPolicy::Breaking).verdict,
            CompatVerdict::Incompatible
        );
    }

    #[test]
    fn findings_sort_is_independent_of_insertion_order() {
        let mut findings = vec![
            CompatFinding {
                kind: FindingKind::Scenario,
                classification: FindingClassification::Blocked,
                identity: "z.last".to_owned(),
                base_rank: Some(0),
                head_rank: Some(4),
                base_signature: None,
                head_signature: None,
            },
            CompatFinding {
                kind: FindingKind::SchemaField,
                classification: FindingClassification::Additive,
                identity: "a.first".to_owned(),
                base_rank: None,
                head_rank: None,
                base_signature: None,
                head_signature: None,
            },
            CompatFinding {
                kind: FindingKind::Scenario,
                classification: FindingClassification::Risky,
                identity: "m.mid".to_owned(),
                base_rank: Some(0),
                head_rank: Some(1),
                base_signature: None,
                head_signature: None,
            },
        ];
        sort_findings(&mut findings);
        let ranked: Vec<_> = findings
            .iter()
            .map(|item| {
                (
                    finding_class_rank(item.classification),
                    item.identity.as_str(),
                )
            })
            .collect();
        assert_eq!(ranked, vec![(1, "z.last"), (3, "m.mid"), (4, "a.first"),]);
    }

    #[test]
    fn json_pretty_is_byte_stable() {
        use AssessmentStatus::Supported;
        let base = advise(
            vec![assessment("struct.odo.tail_fixed", Supported)],
            Verdict::Supported,
        );
        let head = base.clone();
        let first = compare_compat(
            &base,
            &head,
            Some(&SchemaDiff {
                changes: vec![],
                base_lrecl: Some(8),
                head_lrecl: Some(8),
            }),
            FailOnPolicy::Breaking,
        );
        let second = compare_compat(
            &base,
            &head,
            Some(&SchemaDiff {
                changes: vec![],
                base_lrecl: Some(8),
                head_lrecl: Some(8),
            }),
            FailOnPolicy::Breaking,
        );
        assert_eq!(first.to_json_pretty(), second.to_json_pretty());
    }
}
