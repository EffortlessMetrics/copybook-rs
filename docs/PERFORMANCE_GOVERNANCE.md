<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# Performance Documentation Governance Policy

> **🎯 Objective**: Establish single canonical performance truth pipeline for copybook-rs to resolve inconsistencies between aspirational targets and actual implementation.

## Policy Statement

All performance claims in copybook-rs documentation MUST reference canonical receipts from [`scripts/bench/perf.json`](../scripts/bench/perf.json). Historical performance targets are archived in [`HISTORICAL_PERFORMANCE.md`](HISTORICAL_PERFORMANCE.md) and MUST NOT be referenced as current metrics.

### Decode measurement boundary (#1211)

The historical `slo_validation/display_heavy_slo_80mbps` fixture supplied ASCII
to the default CP037 decoder. Replaying the generator on `a0bd8aee` produced
10,000 errors, zero processed records and zero JSONL rows. The same text
encoded as CP037 produced 10,000 rows with zero errors. Retain the historical
receipt and baseline for traceability only. The old COMP-3 generator decoded
successfully on replay, but its timed series also lacked a success check.

Only the [versioned decode workloads](../tools/copybook-bench/README.md#checked-decode-workloads)
carry the new preflight evidence. Until comparable independent Linux samples
have been reviewed under the [baseline methodology](../tools/copybook-bench/BASELINE_METHODOLOGY.md),
the new timings are diagnostic. The blocking gate rejects a baseline without
matching workload identities and successful decode evidence. Keep the existing
baseline, floors and 5% tolerance in place pending a separate baseline decision.

## External-input Decode Telemetry

The manual-only `.github/workflows/external-input-preflight.yml` workflow emits
closed decode-preflight reports for the four checked-in external-input
manifests. These artifacts prove manifest validation, record consumption, byte
accounting, and commit/input identity only. They contain no clock, duration, or
throughput fields and are not performance receipts, benchmark results, gates,
baselines, thresholds, or SLO evidence.

The opt-in `copybook-bench` external-input Criterion target is a manual local or
hosted telemetry instrument for explicitly selected checked-in manifests. Its
payload-byte throughput is diagnostic only and is not a canonical receipt,
baseline, gate, threshold, SLO, or scheduled result. Current performance claims must instead use
`scripts/bench/perf.json` and the governed baseline/gate process below.

### External-input claim boundary

The evidence classes below are intentionally separate; evidence in one row does
not imply the claims in a later row.

| Evidence | Establishes | Does not establish |
| --- | --- | --- |
| Decode-preflight JSON from `external-input-preflight.yml` | Manifest validation, decode success, byte accounting, and commit/input identity | Timing, throughput, receipt, baseline, threshold, gate, SLO, or representativeness |
| Raw Criterion artifacts from the manual `external-input-criterion.yml` workflow or a local opt-in run | Diagnostic payload-byte measurements for the selected checked-in manifests | A canonical receipt, comparison with `baseline.json`, a blocking threshold/gate, an SLO, a scheduled result, or production representativeness |
| A validated entry in `scripts/bench/perf.json` | A canonical, integrity-checked measurement suitable for current performance references | Automatic baseline promotion, a new threshold, or an SLO decision |
| A reviewed change to `scripts/bench/baseline.json` following `BASELINE_METHODOLOGY.md` | The approved comparison reference used by the existing regression gate | Representativeness or an SLO outside the governed workload and gate contract |
| An explicitly approved threshold/gate or SLO decision | Only the named policy decision and its stated scope | Any broader claim not covered by that decision |

External-input telemetry may be proposed for promotion only after a separate,
reviewed evidence package identifies the copybook, manifest, dataset, commit,
environment, build profile, target CPU, workload definition, raw measurements,
and integrity hashes; demonstrates reproducibility with independent runs and
the applicable variance analysis; and records the baseline comparison and
separately approved threshold or SLO decision. Until that package exists, the
four checked-in manifests remain diagnostic telemetry only. Generated-dataset
representativeness and scheduled execution are separate follow-up concerns and
are not implied by this policy.

## Canonical Receipt Requirements

### Required Elements for Performance Claims

Every performance claim must include:
1. **Receipt Reference**: Direct link to specific [`scripts/bench/perf.json`](../scripts/bench/perf.json) with commit hash
2. **Timestamp**: When measurement was taken (from receipt)
3. **Environment Context**: Build profile, target-cpu, OS/kernel, WSL2 detection
4. **Measured Values**: Actual throughput numbers from canonical receipt
5. **Integrity Verification**: SHA-256 hash validation

### Forbidden Elements
Performance documentation MUST NOT contain:
- Unreferenced historical targets (GiB/s, 560+ MiB/s)
- Aspirational goals without receipt backing
- Measurements without environment context
- Performance numbers without commit hash reference

## Documentation Templates

### Performance Section Template
```markdown
## Performance

**Current Performance**: See [`scripts/bench/perf.json`](../scripts/bench/perf.json) for canonical measurements

**Latest Receipt**: [Commit HASH] - [YYYY-MM-DD]
- **DISPLAY Throughput**: [X.XX MiB/s] (from receipt)
- **COMP-3 Throughput**: [XXX MiB/s] (from receipt)
- **Environment**: [OS], [Kernel], [CPU], [WSL2: Yes/No]
- **Build Profile**: [release/debug], Target CPU: [native/generic]

**Historical Context**: See [`HISTORICAL_PERFORMANCE.md`](HISTORICAL_PERFORMANCE.md) for archived targets
```

### Inline Performance References
```markdown
Throughput measured at [X.XX MiB/s](../scripts/bench/perf.json) (commit: [HASH])
```

## Update Process

### When Adding Performance Claims
1. **Generate New Receipt**: Run [`scripts/bench-enhanced.sh`](../scripts/bench-enhanced.sh)
2. **Validate Receipt**: Use [`scripts/validate-perf-receipt.sh`](../scripts/validate-perf-receipt.sh)
3. **Reference Receipt**: Link to specific commit hash in documentation
4. **Include Environment**: Capture build profile, target-cpu, OS details
5. **Update Templates**: Use approved template formats

### When Updating Existing Claims
1. **Check Current Receipt**: Verify latest [`scripts/bench/perf.json`](../scripts/bench/perf.json)
2. **Compare Measurements**: Note significant changes (>5% regression or >10% improvement)
3. **Update References**: Change commit hash and timestamp in documentation
4. **Add Context**: Explain environment differences if applicable

## Validation Requirements

### Pre-Publish Checklist
- [ ] Receipt exists at [`scripts/bench/perf.json`](../scripts/bench/perf.json)
- [ ] Receipt validates with [`scripts/validate-perf-receipt.sh`](../scripts/validate-perf-receipt.sh)
- [ ] Performance claims reference specific commit hash
- [ ] Historical claims properly labeled as outdated
- [ ] Environment context included for measurements
- [ ] No stray performance numbers without receipt references

### Automated Validation
```bash
# Validate receipt before documentation updates
./scripts/validate-perf-receipt.sh scripts/bench/perf.json

# Extract current values for documentation
jq -r '.summary.display_mibps' scripts/bench/perf.json
jq -r '.summary.comp3_mibps' scripts/bench/perf.json
jq -r '.commit' scripts/bench/perf.json
```

## Enforcement Mechanisms

### CI/CD Integration
1. **Receipt Validation**: CI must validate receipt format and integrity
2. **Documentation Checks**: Prevent merges with undocumented performance claims
3. **Reference Validation**: Ensure all performance references point to actual receipts
4. **Historical Quarantine**: Flag any historical target references as errors

### Blocking Performance Gate (`perf-gate.yml`)

A blocking CI workflow enforces performance regressions on PRs touching perf-
sensitive paths (`crates/copybook-codec/**`, `tools/copybook-bench/**`, bench
scripts):

- **DISPLAY absolute floor**: ≥ 80 MiB/s (fails the build on breach).
- **COMP-3 absolute floor**: ≥ 8 MiB/s.
- **Relative regression gate**: > 5% slowdown versus the committed baseline at
  [`scripts/bench/baseline.json`](../scripts/bench/baseline.json), applied to
  both DISPLAY and COMP-3.

The gate runs `bench-report gate` (see `tools/copybook-bench/src/slo.rs` for
the canonical floor/threshold constants). To update the baseline after an
intentional algorithmic or dependency-driven change, edit
`scripts/bench/baseline.json` via a PR. Re-baseline triggers follow
[`BASELINE_METHODOLOGY.md`](../tools/copybook-bench/BASELINE_METHODOLOGY.md).

### Manual Review Process
1. **Receipt Verification**: Check SHA-256 hash matches content
2. **Reference Tracing**: Verify all performance numbers trace to receipts
3. **Template Compliance**: Ensure documentation follows approved templates
4. **Historical Segregation**: Confirm historical claims are properly quarantined

## Consequences

### Policy Violations
1. **Documentation Blocked**: PRs with undocumented performance claims
2. **Historical References**: Commits referencing historical targets without context
3. **Missing Receipts**: Performance claims without canonical receipt backing
4. **Invalid Formats**: Performance documentation not following templates

### Remediation Steps
1. **Generate Receipt**: Run canonical benchmark process
2. **Validate Receipt**: Ensure format and integrity compliance
3. **Update Documentation**: Use approved templates with receipt references
4. **Remove Violations**: Eliminate undocumented or historical claims

## Governance Roles

### Performance Maintainers
- **Receipt Generation**: Ensure [`scripts/bench-enhanced.sh`](../scripts/bench-enhanced.sh) produces valid receipts
- **Validation Oversight**: Maintain [`scripts/validate-perf-receipt.sh`](../scripts/validate-perf-receipt.sh) accuracy
- **Documentation Review**: Enforce governance policy in documentation updates

### Contributors
- **Reference Receipts**: Always link to specific commit hashes
- **Environment Context**: Include build and environment details
- **Template Usage**: Use approved documentation templates

## Exception Process

### Legitimate Exceptions
1. **Historical Analysis**: Explicitly labeled historical context with clear dates
2. **Environment Comparisons**: Documented differences between environments
3. **Regression Analysis**: Referencing multiple receipts for trend analysis

### Exception Requirements
- **Clear Labeling**: Mark as "HISTORICAL" or "COMPARATIVE"
- **Context Provided**: Explain why historical reference is relevant
- **Receipt Links**: Include canonical receipt references for current data

---

> **Status**: ENFORCED - All performance documentation must follow this policy.
> 
> **Effective**: 2025-12-19 - Applies to all subsequent documentation updates.
> 
> **Owner**: Performance Engineering Team - Responsible for policy maintenance and enforcement.
## License

Licensed under **AGPL-3.0-or-later**. See [LICENSE](../LICENSE).
