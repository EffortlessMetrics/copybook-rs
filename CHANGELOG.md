<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# Changelog

All notable changes to copybook-rs are documented here. This root file is the canonical source used by release workflows; `docs/CHANGELOG.md` now defers to it.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.9.0] — 2026-12-25

### Added

- **advise**: assess ordinary `PIC X` alphanumeric and unsigned `PIC 9` display-numeric fields (#980 first family) against two new reconciled scenario rows (`struct.field.alphanumeric`, `struct.field.display_numeric`) with direct parse/layout/decode/encode/round-trip evidence. The ordinary two-field shape now yields nonempty supported results stating the copybook-only limit explicitly; signed, scaled, and separate-sign zoned fields keep their existing mappings, and formats without a row stay unknown. No schema change.
- **advise**: assess COMP binary integers and COMP-3 packed decimals (#980 second family) against two new reconciled scenario rows (`struct.field.binary_int`, `struct.field.packed_decimal`) with direct parse/layout/decode/encode/round-trip evidence. Binary resolution states the big-endian convention; packed covers signed, scaled, and unsigned with sign-nibble conventions. Both state the copybook-only limit explicitly; formats without a row stay unknown. No schema change.
- **advise**: assess signed and V-scaled zoned decimals (#980 third family) against a new reconciled scenario row (`struct.field.signed_zoned`) with direct parse/layout/decode/encode/round-trip evidence. Resolution states the overpunch sign convention and the copybook-only limit explicitly; formats without a row stay unknown. No schema change.
- **docs**: map canonical facade paths to registry stability classes (#985). `docs/reference/LIBRARY_API.md` now records each `copybook::` module with its owner crate and class, including the stable advise envelope exception inside beta `copybook::support_matrix`.
- **governance**: pin governed-output determinism and path-freedom (#985). `support --format json --with-governance` is now covered by a regression test asserting byte-identical output across runs with no filesystem paths; the boundary decision records the exercised results and the explicitly unverified claims with next actions.
- **evidence**: reject `ledger:` shared-evidence cycles (#983). The scenario-ledger validator now fails rows that certify each other through a link cycle, with a deterministic diagnostic naming the path; a diamond-sharing test pins no false positives. Red-proven: the cycle test fails with the check disabled.
- **devex**: `just preflight` declares its static-only scope (#992). The recipe now states it establishes no test-execution evidence and names the nextest plus sync-tests commands that do; a recipe test pins the wording.
- **devex**: `docs sync-tests` reports its receipt and staleness (#992). A sync now names the junit receipt it consumed and warns, with the rerun command, when the receipt predates the newest test source — so a sync off an old receipt cannot silently certify unexecuted tests.
- **cli**: add `copybook explain <CODE>` for operator lookup of stable error identities (full `CBKE501_JSON_TYPE_MISMATCH` or short `CBKE501`, case-insensitive) with text and `--format json` rendering. Content is generated from `docs/reference/ERROR_CODES.md` into `copybook-error` and freshness-pinned by the new `explain-knowledge` verify lane, so explanations cannot drift from the documented taxonomy. Unknown identities exit 3.
- **cli**: add `copybook compat <BASE> <HEAD>` for CI gating on copybook changes. Both sides are evaluated under identical options through the advise domain, and scenario-level changes render as compatible/incompatible with `--fail-on breaking` (new refusals, the default) or `--fail-on any` (any worsening) policy in table and `--format json` output. Exit 0 on compatible, 3 on incompatible or inconclusive.
- **dist**: attach prebuilt `copybook` CLI binaries to GitHub releases (`copybook-<version>-<triple>.tar.gz` for Linux x86_64 and both macOS architectures, ZIP for Windows x86_64, individual `.sha256` files and aggregate `SHA256SUMS`). Each leg smokes its own binary (`--version`, `explain`, `doctor`, and `decode` over the bundled demo fixtures) before upload.
- **cli**: add `copybook doctor <COPYBOOK> [INPUT]` for operator diagnosis: copybook parse, record length, framing fit (confirm or probe fixed vs RDW, including ASCII-corruption detection), codepage fit over a byte window with stated confidence, and trial decode of the first records. Every failure names its stable error identity with remediation from the shared explain table and the exact next command to run; exit 0 on healthy, worst-failure taxonomy code otherwise.
- **cli**: add occurrence mode to `copybook explain` (`--copybook` plus `--input` with explicit `--record-format`): re-run decoding to the failing record and report record index, physical offset, field path, field byte range, and representation, with clean / beyond-end / scope-bound absences. `decode` and `verify` failures print a pasteable `copybook explain ...` next step. Exit 0 on explained or clean, 3 otherwise.
- **cli**: judge the resolved record layout in `copybook compat`: both sides are parsed through the same layout resolution advisory analysis uses and diffed field-by-field (`copybook-core::schema_diff`). A removed, moved, resized, or retyped field, or record-length drift, is incompatible under every `--fail-on` policy; an overlapping `REDEFINES`-only addition stays compatible. Table output gains a layout section; JSON gains additive `schema_breaking` / `schema_changes`.
- **cli**: every failure surface now prints a pasteable `copybook explain ...` next step: `parse` and `inspect` point a broken copybook at the identity explanation, `encode` points JSON-side failures (including `--fail-fast` bails) at theirs, sharing one `Explain a failure:` hint shape with the existing `decode`/`verify` occurrence hints.
- **options**: versioned interpretation profile domain (`copybook_options::profile::InterpretationProfile`): lowercase TOML parsing with unknown-key rejection, documented limit bounds, canonical rendering, and SHA-256 fingerprint.
- **options**: effective-option resolution (`copybook_options::resolve`): one value per field across explicit flag, reviewed profile, environment, and product default, with the supplying layer reported. A flag that disagrees with the profile fails with a `ConflictError` naming the field and both values instead of applying a silent precedence.
- **cli**: `decode` and `verify` accept `--profile <FILE>`, a reviewed TOML interpretation profile supplying framing, decode options, dialect, and error budget, so `copybook decode --profile customer.toml customer.cpy extract.dat` needs no `--format`. A flag that disagrees with the profile is a contradiction (exit 3, subcode 402), not a precedence decision; an unreadable or invalid profile is also exit 3 (subcode 403). `framing.reserved_bytes = "strict"` fails non-zero RDW/BDW reserved bytes without enabling full `--strict` record handling. `--codepage`, `--json-number`, and `--on-decode-unmappable` are now optional with unchanged defaults.
- **cli**: `encode` accepts `--profile <FILE>`, completing reviewed interpretation profiles across decode, verify, and encode. Framing, codepage, dialect, and error budget resolve flag over profile over environment over default with the same contradiction errors (exit 3); `--format` and `--codepage` are optional when the profile supplies them. `--strict`, fail-fast, and zoned options stay orthogonal.
- **cli**: `doctor --emit-profile <FILE>` drafts an interpretation profile from a healthy diagnosis. Keys the probes established (explicit flags, single probe fits, trial-corroborated codepage, exact LRECL) are marked `PINNED`; defaults and leading candidates are marked `REVIEW` for the operator to decide. Nothing is emitted when the diagnosis has failures, and the draft feeds back into `decode`/`verify`/`encode` `--profile` unchanged.
- **codec/cli**: `limits.maximum_record_length` is now enforced on decode/verify read paths. A fixed layout above the cap fails with `CBKF226_RECORD_BOUND_EXCEEDED` before input is consumed (output stays absent); an over-cap RDW/VB record fails with the same identity before allocation. Direct (profile-less) runs keep architectural behavior.
- **codec/cli**: `limits.maximum_record_length` is now enforced on encode paths, including `--use-raw` replay. A fixed layout above the cap fails with `CBKF226_RECORD_BOUND_EXCEEDED` before input is consumed (output stays absent); an over-cap produced or replayed payload fails with the same identity before its bytes reach the output. Per-record failures follow the fail-fast/error-budget policy with exact accounting on sequential and worker runs alike.
- **core**: new path-independent `SourceBundle` identity for copybook provenance (`copybook_core::SourceBundle`). One-source bundles reproduce the existing raw source fingerprint and add a distinct deterministic bundle fingerprint covering units, include state, text policy, and intrinsic dialect declaration -- never local paths or timestamps. Include collection is explicitly unsupported; dialect declaration/selection agreement and conflict resolve through `resolve_effective_dialect`. Foundation for the resolved-schema manifest.
- **codec**: new stable `ResolvedManifest` snapshot binding the four resolved-schema facts operators review: the input bundle fingerprint, the effective encoding/dialect/framing/record-bound values with resolution provenance, the flattened layout with physical offsets and bounds, and the static-matrix support classification (`copybook_codec::resolved_manifest`). Manifests serialize to fingerprinted JSON (`sha256-v1`) and verify on load, rejecting tampered bodies, unknown versions, and malformed documents.
- **cli**: `inspect --emit-manifest` writes a resolved-schema manifest for the reviewed interpretation (`--profile` required): effective encoding/dialect/framing/record-bound values with resolution provenance, the flattened layout with physical bounds, and the static-matrix support classification, bound by a `sha256-v1` self-fingerprint. Missing profiles, flag/profile conflicts, and stdin copybooks fail with exit 3. `inspect --codepage` is now an explicit layer over the `cp037` default so profile values can win with honest provenance. Toward #1122.
- **cli**: `inspect --emit-manifest` generation contract (#1117 slice 3). Emission is no-overwrite by default: an existing target is refused with exit 3 unless `--overwrite-manifest` is passed, `-` is refused as a manifest target, and both snapshot bounds (field count and serialized bytes) fail without leaving a partial file. The layout report on stdout is byte-identical to the profile-less legacy path.
- **inspect**: static ownership queries answer which field owns a payload-relative byte (`--payload-byte N`) or which byte range backs a field path (`--field PATH`, full dotted path or a unique short name, case-insensitive). Queries run over a `--manifest` document or a copybook/profile pair through the same manifest constructor, so both inputs answer byte-identically; `--output json` emits the same typed answer as machine output with fingerprints and no local paths. Fixed OCCURS bytes resolve to the true within-occurrence child with its occurrence index, ODO occurrences at or past the minimum report `possible` presence, REDEFINES bytes report one storage owner plus views, and RENAMES aliases and Level-88 relationships are reported truthfully. Unknown and ambiguous paths fail closed with exit 3 (subcode 408); contradictory selectors or inputs use subcode 407. Answered states, including `gap` and `out_of_range`, exit 0. Manifest wire items gain optional OCCURS repetition bounds; scalar-only manifests re-serialize byte-identically.
- **inspect**: record-specific ownership queries answer a `--payload-byte` or `--field` selector inside one decoded record (`--input FILE --record N`, 1-based to match decode's `record_index`). Records frame exactly as decode frames them; ODO tables clamp to the record's actual counts read off the decoded arrays, so later occurrences vanish, the query extent is the record payload length, clamped occurrences report `guaranteed` presence, and a zero-count table reports `absent`. Answers echo the interpreted record with its counts (a `Record: #N` line for humans, a `record` object for JSON); static answers omit it, so their machine output is unchanged. Half a selection, `--record 0`, `--manifest` with record selection, short inputs, unreadable inputs (subcode 411), undecodable records, and unusable ODO counts fail closed with exit 3, never a silent static answer.
- **inspect**: record queries over a selected record that fails to decode still answer instead of failing closed. The selector resolves over static repetition bounds with the decoder's refusal attached: a `Note:` line with the stable code, message, and field/byte location when the error context names one (plus a `decode_note` object in JSON), a static-bounds warning, and a runnable `copybook explain CODE --copybook … --input … --record N …` pointer on human output. ODO actuals are unknown, so ranges are bounds, never clamped extents. Framing failures with no bytes to interpret (unreadable inputs, truncated payloads) and unusable ODO counts stay closed with exit 3.
- **research**: external breadth decision packet for #1007 with a runnable JRecord differential seed for #1021. `docs/evidence/differential-breadth/` carries a machine-readable 11-row capability inventory (story, physical and layout organization, fixtures, external implementations, current behavior, oracle, read/write/accounting requirements, stability class, 0.10 / 0.11 / beta-later selection, rationale, stop rule) plus the executed-lane notes. `scripts/differential-jrecord.sh` provisions the pinned JRecord 0.93.2 bundle by digest into a verified cache and runs five lanes (varied VB, line-delimited text, short fixed tail, multi-01, generic prefix) with closed-vocabulary classifications. Selections: 0.10 takes line-delimited text, retained fixed-blocked policy, and varied-VB underflow policy; prefixes, field lengths, discriminator breadth, multisegment assembly, and the framing seam go to 0.11. Cobrix lanes stay inconclusive (no Spark).
- **decode/encode**: new `--format text` framing for line-delimited mainframe-unload text with fixed-width fields per line. Decode strips LF/CRLF terminators (excluded from payloads and raw capture), accepts a final line without a terminator, and rejects short/long lines with `CBKR101` naming expected and actual lengths instead of padding or truncating silently (evidenced against JRecord 0.93.2 `-IFS Text`; see `docs/evidence/differential-breadth/README.md`). Encode emits one terminated line per record with the configured `--text-terminator` (`lf`, default, or `crlf`). Profiles accept `framing.kind = "text"`; `diagnose` probes and confirms text framing alongside fixed/RDW/VB.
- **decode**: pinned the multi-block VB strictness policy end to end (`vb-multi-block-varied`, #1161). Framing holds across BDW blocks while a short payload is a classified per-record `CBKF221` naming actual and schema lengths (the JRecord short-record leniency stays rejected); truncated BDW blocks fail with `CBKF223` and RDW lengths escaping their block fail with `CBKF224`, both naming block, record, and offset, and framing never consumes bytes past a block end. Covered by `e2e_cli_vb_underflow` (varied sizes, truncated BDW, escaping RDW).
- **docs**: documented the multi-01 concatenation contract (`multi-01-layouts`, #1161): a copybook declaring several 01-level records decodes as one concatenated layout with accumulating offsets, `inspect` reports the concatenated width, and no per-record layout selection exists. The JRecord first-01 overlay pole is recorded as the explicit divergence (lane 5). Pinned by `e2e_cli_multi01`.

### Changed

- **Compatibility**. See the [0.8.1 migration guide](docs/migration/0.9.md) before upgrading. Rust consumers should update matches for `FieldKind::BinaryDecimal`, `RecordFormat::Text`, `CBKE532_RAW_LENGTH_MISMATCH` and `CBKF226_RECORD_BOUND_EXCEEDED`. Initialize the new `EncodeOptions::text_terminator` and run-summary fields through defaults. Determinism JSON now wraps the comparison in `result`.
- **Layouts and records**. Recheck offsets for column-seven comments, level 77, SYNCHRONIZED and nested REDEFINES. Unsupported clauses, ambiguous projections, storage after a variable tail, nonzero COMP-3 padding and invalid dialects can now fail. Strict verification checks nested reserved bytes. Decode and encode apply explicit error budgets in record order.

- **cli**: all pasted `copybook explain` / `decode` hint commands share one `shell_quote` helper (`copybook::codec::diagnose::shell_quote`); the `copybook-cli` duplicate is removed. No behavior change.
- **codec**: resolved-schema manifest v2 identity content (#1117 slice 2). `inputs` now binds the source bundle as a versioned object with root unit, the reviewed profile as version plus canonical fingerprint (absent for profile-less runs), and the generating tool name plus package version; the manifest adds the recomputed canonical schema fingerprint, static minimum extent (`record_len_min`, null for ODO-variable layouts), level-66 RENAMES aliases, REDEFINES storage groups, and an explicit `source_spans: unavailable` marker. Version 1 documents are rejected with their generation named. The reference schema (`schemas/resolved-manifest.json`) tracks the v2 wire shape.
- **codec**: harden the reviewed-profile contract (#1113 slice A). Profile structs are `#[non_exhaustive]` (construct through parsing, `product_defaults` overwrites, or a future builder; the doctor now drafts that way), the canonical TOML bytes are specified with golden fixtures proving byte-identical rendering across key order, comments, and CRLF endings, `fingerprint` returns its serialization failure instead of an empty-input fallback, and per-layer beta stability classes are recorded in module docs and the library API reference.
- **dist**: retain `copybook-error-reporter` as a publishable supporting package. The surface registry classified its real implementation as an implementation-free 0.6 forwarder, which excluded it from 0.9.0 publication; it is now a retained adapter with its own boundary and joins the publish plan (14 crates).

### Fixed

- **codec**: decimal scale handling is strict and overflow-safe. The exact-scale contract is unchanged (fraction must match, bare non-zero integers only at scale 0, `CBKE505` otherwise; bare `"0"` still accepted at any in-range scale including negative scales). New hardening: scales with `|scale| > 18` are rejected with `CBKE510_NUMERIC_OVERFLOW` before any power-of-ten is computed, and every scale multiplication uses checked arithmetic, so out-of-range and overflowing inputs fail closed instead of panicking or wrapping. Covered by exact-scale, short-fraction, zero, negative-scale, out-of-range, boundary, overflow, and packed/zoned-agreement regressions.
- **cli**: audit usage refusals now exit 3 (`Encode`) instead of 2 or 5. A non-JSON `audit report --format` (Data, 2) and `audit health` with neither `--audit-trail` nor `--audit-log` (Internal, 5 via `InvalidInput`) were both miscategorized; both are validation/usage refusals under the documented exit table, so both are now `Encode`. Pinned by `test_audit_report_non_json_format_exits_encode` and `test_audit_health_missing_trail_and_log_exits_encode`.
- **codec tests**: `test_performance_regression_preserve_zoned_encoding` no longer gates on a single-sample `Instant` ratio with a `CI`-dependent threshold; the ordinary suite now asserts deterministic zoned-preservation behavior (policy flags, exact decoded values, `_encoding_metadata` presence/absence, byte-identical round-trip), and the mode-cost comparison moves to the criterion benchmark `decode_zoned_preserve` with repeated measurements under the governed noise/budget policy.
- **core tests**: the AC7 framework-integration tests no longer fail on debug-build wall-clock bounds (`<100ms`, `<200ms`, `<1s`, `<5s`) under full parallel suite load. Timing is still reported; the bounds and gate timeout checks apply only when `COPYBOOK_TEST_PERF_ASSERT=1`, matching the codec performance-test convention. Structural parse, gate pass-rate, and deployment-shape assertions remain unconditional.
- **lane**: matrix and moving-stable CI jobs now execute their intended compiler instead of silently inheriting the 1.98 repository pin — job-level `RUSTUP_TOOLCHAIN` plus a `witness_toolchain.sh` step that fails closed unless rustup reports the env-var override (distinct even when channels resolve to the same release). Formatting stays deliberately pinned to 1.98.0. The pins checker now also requires the witness wherever a job sets `RUSTUP_TOOLCHAIN`, and its declaration-only claim is corrected.
- **release**: the ordered publisher no longer sleeps a fixed 60 seconds after every upload — cargo's own completion plus an exact-version sparse-index readiness probe (bounded, 12x10s) gates each dependent, the `copybook-rs` name literal is gone in favor of skipping the wait after the final plan entry whatever its name, and an `already exists` report only skips when the exact planned version resolves. 429 backoff is preserved separately. Decision logic lives in `scripts/ci/crates_index_ready.sh` with injected curl/sleep/index boundaries and deterministic tests.
- **devex**: CI status is now head-bound and reproducible. New read-only helper `scripts/ci/pr_head_status.py` (with `test_pr_head_status.py`, wired into `ci-quick.yml`) binds one assessment to the current PR head SHA from captured check-runs evidence: pass/fail/pending/canceled/skipped/advisory stay distinct, attempts resolve latest-wins, unmapped checks block a ready verdict until classified, and hosted ruleset contents are recorded as unknown rather than assumed. `docs/CI_GATING_POLICY.md` now inventories the actual PR checks instead of the retired lint/test/proptest-smoke job names, and `docs/design/AGENTIC_PR_OPERATIONS.md` documents the current-head observation procedure. Also normalized `.github/workflows/api-freeze.yml` to LF and pinned `*.yml`/`*.yaml` to LF in `.gitattributes`.
- **ci**: leak-detection analyzers no longer conflate missing evidence with clean results. Build/test/valgrind producers preserve exit status (no swallowed failures, `pipefail` on logging pipelines); new `scripts/ci/leak_result.py` (with `test_leak_result.py`, wired into `ci-quick.yml`) reports `clean`, `leak-found`, or `unavailable` with distinct exits, so a missing log, failed execution, or malformed XML can never certify a run. Valgrind uses structured XML plus an explicit `--errors-for-leak-kinds=definite,indirect` policy (reachable/possible reported, never blocking) instead of heading grep, and exercises a real fixed-record conversion whose output is byte-compared with the native run instead of `--help` smoke.
- **release**: extended the stable-core acceptance runner (`release_smoke.sh`, slice A of #988). New VB framing probes (beta positive with checked values, truncated/over-claimed blocks rejected with CBKF exit 4, semantic JSONL round-trip excluding BDW framing) and advise probes (supported exit 0, stable JSON envelope validation, VB effective options, invalid-input exit 3 with CBKP021 identity, governed-corpus agreement, honest partial-unknown literal, wrong-value refutations). Split timing markers keep payloads under active errexit (a wrapper would mask intermediate failures); every section is timed, and a bounded sanitized acceptance receipt (hashes/outcomes only, ephemeral paths relativized) is emitted on success and on failure via trap. The blocking smoke job persists the receipt outside the run directory, uploads it as a transport artifact, and rejects non-registry-only execution. Docs.rs checks and durable release-asset archiving follow in slice B.
- **hygiene**: normalized CRLF line endings to LF in 115 tracked text files (109 topology-map `claude.md` files plus `examples/README.md`, five `.rs` sources/tests, one `.cpy` fixture; byte-identical modulo line endings), pinned `*.md`/`*.rs`/`*.cpy` to `text eol=lf`, marked the two CRLF-bearing `test-data` binaries as binary, and re-synced the fixed/RDW evidence digest for the re-anchored blobs.
- **release**: durable acceptance evidence (slice B of #988). New `registry-docs` publish job checks docs.rs availability from the publish plan (`scripts/ci/docs_availability.py` with `test_docs_availability.py`, wired into `ci-quick.yml`): crate page versus built-docs URL per package@version with a measured redirect discriminator, binary-only crates as not-applicable, pending/timeout as resumable incomplete (never republish/retag/yank), and only a contradicted publish blocking. The smoke job persists the acceptance receipt outside the run directory, asserts registry-only execution, and uploads it; `github-release` embeds both states in the notes and attaches both receipts as durable release assets. Runbook documents retrieval independent of Actions retention.
- **advise**: derive the `support --advise` overall verdict from the complete evaluated scenario set before presentation truncation, so a bound can never discard a higher-precedence failure (an omitted tool failure or invalid input now dominates a retained rejection; an omitted negative with an otherwise supported retained set surfaces the negative). Counts still distinguish considered from reported scenarios; no schema change.
- **hygiene**: stripped whitespace-only lines repo-wide (LF files only; CRLF files, byte-exact fixtures, and the intentional Gherkin whitespace fixture excluded) and re-anchored the fixed/RDW evidence digest for the two covered sources (single registry line, no behavior change).
- **advise**: resolve `support --advise` assessments against a generated, compiled-in projection of the scenario ledger (`advise sync-projection`, freshness enforced by `docs verify-all`) instead of echoing requested options onto fixed-path verdicts. Tail ODO now resolves per format (`struct.odo.tail_fixed` for fixed, `struct.odo.tail_rdw_variable` for RDW, explicit unknown for unevaluated formats such as VB); nested ODO takes the ledger rejection over the coarse matrix partial; resolved rows carry applicable layers and direct evidence refs with construct location kept separate. No schema change.
- **advise**: carry the typed parse/layout error code in the `unparsed` assessment `error_identity` machine field via an additive `AdviseInput::with_parse_error_identity` entry point (CLI passes `error.code()`, never regex over `Display`), and emit valid recovery commands naming `--record-format` for framing with the evaluated values, checked against the real CLI parser. No prose consumer extracts codes; exit and schema contracts unchanged.
- **governance**: record the stable advise-envelope exception (#985) alongside the beta disposition. The `support --advise` machine envelope (`schemas/advise-result.json`, `schema_version` 1.0, stable since 0.7.1) sits outside the beta classification of `copybook-governance` and `copybook-support-matrix`; neither freeze disclaimer authorizes an incompatible envelope change. No code change.
- **governance**: distinguish dependency presence from runtime policy execution (#985). The CLI links `copybook-governance` as a normal dependency, but governance policy evaluates only under the explicit opt-in `--with-governance` flag; the documented stable advise path never receives governance state, pinned by a byte-identical-output regression test. No behavior change.
- **evidence**: give tail ODO a dedicated record round-trip proof (#983). `test_tail_odo_record_roundtrip_identity` encodes a JSONL record and requires full value identity after decoding the bytes; the `struct.odo.tail_fixed` row now declares `round_trip` as a required layer with that direct anchor instead of `not_applicable`.
- **evidence**: anchor scalar REDEFINES parse and layout directly (#983). The `struct.redefines.scalar` row claimed `not_applicable` for parse and layout while supported; both layers now declare direct anchors (`test_redefines_basic`, `test_offset_redefines_same_as_original`) as required evidence, and the compiled projection is re-synced.
- **evidence**: name the exact plane behind CLI shared proof (#983). All 17 `cli_evidence` rows that said only `covered at the format plane` now cite the row's own `fixed-rdw:` plane scenario IDs; the five rows with no plane link gain the IDs matching their applicability. No anchor copying; the verifier resolves every new target.
- **evidence**: name the exact error behind CLI exit ownership (#983). All 8 `cli_evidence` rows that said only `tracked at the error plane` now cite their own `stable-error:` identity; the two rows whose exact identity is pending #576 say so with the owner instead of a bare `anchor pending`.
- **evidence**: state genuine CLI inapplicability plainly (#983). The block-framing row now records that no CLI command addresses BDW blocks (framing executes inside record iteration) instead of `below the surface`; the beta projection-alias row records that no behavior exists to evidence until its anchoring lands.
- **evidence**: point the dialect link-row at its contract (#983). The `struct.odo.dialect_minimum` N/A reasons named `the dialect lever contract` without a path; each now cites `docs/internal/features/d0_dialect_lever_contract.md` explicitly so the shared reference resolves.
- **ci**: matrix legs fail independently without cancelling siblings (#992). The main CI test, examples, and exit-code matrices now set `fail-fast: false`, matching the extended lanes, so independent failures surface together. Failing PRs consume more runner minutes.
- **evidence**: anchor the RENAMES-over-REDEFINES unflagged rejection (#983). The `struct.renames.over_redefines` negative layer claimed coverage exists but left a pending N/A; it now cites `renames_r4_r6_bdd_tests.rs::test_r4_renames_over_redefines_rejected_when_flag_disabled` directly, which asserts the CBKS609 rejection with the flag disabled.
- **evidence**: anchor the REDEFINES group parse layer (#983). The `struct.redefines.group` parse layer claimed core coverage exists while leaving a pending N/A; it now cites `parser_comprehensive.rs::test_redefines_nested` directly, which asserts group-level `REDEFINES` linkage, group kind, and child shape at parse.
- **evidence**: scenario-ledger SHAs must resolve to commits (#981). `last_verified_full_sha` was syntax-checked only, so an invented SHA passed and five rows cited squash-orphaned branch heads. The verifier now resolves each SHA to a commit object (existence only, never ancestry, so equivalent content survives squash/rebase), reports explicitly unavailable in shallow checkouts instead of silently passing, and the five dead rows were re-verified anchor-by-anchor against main.
- **evidence**: prove ledger anchors against the claimed commit (#981). Direct anchors were checked against the working tree only, so a test added after the claimed SHA passed. The verifier now also resolves each anchor file and symbol inside the claimed commit tree (existence only, never ancestry), with an explicit skip when shallow history is absent. One live row (`struct.odo.tail_fixed`, whose round-trip anchor postdates its SHA) was re-verified anchor-by-anchor against main.
- **evidence**: scope ledger anchor freshness to the anchored symbol body (#981). A retained test name with changed assertions no longer passes: the verifier extracts each direct anchor's function item and requires it byte-identical between the claimed commit and the working tree. Prose edits and additive tests elsewhere in the anchor file leave the row valid, and identical bodies survive squash/rebase. No live rows changed: the one drifted anchor file since slice 2 grew additively, so all 29 scenarios still verify.
- **evidence**: record the inventory-vs-execution distinction in ledger output and contract (#981). `docs verify-scenario-ledger` now states on success that it performs inventory validation only: anchors resolved against their claimed commits, never executed. Execution receipts come from the owning test suites. Covered by an output-asserting integration test.
- **evidence**: validate linked ledger rows transitively (#981). A `ledger:` link certifies the target row's current proof, not its name: linked rows are now validated through the link, so a stale target fails the linker with shared-evidence context naming both rows instead of the linker passing on reference existence alone. Cycle rejection moved ahead of row validation so link-following always terminates. Covered by stale-link rejection and fresh-link acceptance regressions.
- **evidence**: pin the ledger validator state matrix with regression tests (#983). New coverage locks reasonless-N/A rejection, required-layer directness (N/A alone cannot satisfy an obligation), all four relationship-identity branches (missing namespace, unknown namespace, unknown plane targets including self-links), and byte-stable cycle diagnostics. No validator behavior changed; the matrix passes by design.
- **evidence**: add an executable CLI proof for VB record selection (#983). `test_cli_decode_vb_matches_fixed_corpus` decodes the governed `mini-vb-ascii` corpus through `copybook decode --format vb` and requires byte-identical JSONL to the fixed-framing decode, replacing the manual proof the `format.vb.basic` row cited. Row re-anchoring follows once this lands on mainline.
- **evidence**: anchor the `format.vb.basic` CLI layer to the corpus differential test (#983). The manual-proof N/A becomes a direct anchor to `test_cli_decode_vb_matches_fixed_corpus`, and the row SHA moves to the mainline merge that carries the executed proof. Generated ledger projection synced; row stays beta.
- **test**: stop enforcing the wall-clock variance floor on shared runners (#1061). The `test_performance_regression_detection` max/min bound flaked on a bursty macOS runner and passed on retry with identical code. The variance is still measured and printed, but enforced only with `COPYBOOK_TEST_PERF_ASSERT=1`, like every other timing floor in that file. The named replacement signal is the canonical bench-report gate per `docs/PERFORMANCE_GOVERNANCE.md`.
- **devex**: refuse stale test-evidence receipts in `docs verify-tests` (#992). The gate compared counts only, so a receipt older than the test sources passed whenever the old counts still agreed. It now fails with the receipt identity (sha256) plus the exact rerun and sync commands. `sync-tests` keeps its warn-and-continue policy; only gates refuse. New unit coverage pins the fresh/stale boundary and the report contents.
- **devex**: aggregate independent verify-all failures in one report (#992). The check runner stopped at the first failure, hiding sibling breakage. It now runs every check sequentially (deterministic order preserved) and reports all failures with a count and nonzero exit. Only gates aggregate this way; no check semantics changed.
- **devex**: aggregate `just preflight` failures in one report (#992). The recipe stopped at the first failing step, hiding sibling breakage. It now runs fmt, verify-all, architecture, freeze contracts, and publish plan to completion and reports every failure with a nonzero exit. Proven live: a stale-receipt refusal inside verify-all is reported alongside passing siblings instead of aborting the lane.
- **devex**: accept content-identical receipts in `docs verify-tests` (#992). The stale-mtime refusal fired on fresh checkouts, where git refreshes mtimes over unchanged content. A stale-mtime receipt is now accepted when its test inventory exactly matches the current runnable set (`cargo nextest list`, ignored tests excluded); genuinely changed inventories are still refused with the rerun/sync report.
- **cli**: keep `copybook doctor` probe hypotheses off stderr unless verbose. Trial framings and losing codepages necessarily warn inside the library primitives doctor reuses, so a healthy run printed a wall of WARN lines before its verdict. Probes now run under an error-only scoped dispatcher; genuine errors still reach stderr, `-v` restores full internals, and the findings on stdout remain the diagnosis. New e2e coverage pins the quiet default and the verbose escape hatch.
- **evidence**: reconcile the eight residual stable-error identities to an explicit `not_emitted` state and the final two scenario rows, and correct the REDEFINES summary drift. The registry (70 total: 62 direct, 8 not_emitted, 0 pending) and the 29-scenario ledger now agree with the code they certify, and the docs verifier pins the invariant so drift fails loudly instead of teaching operators to distrust the ledger.
- **codec**: the record iterator (`RecordIterator`, used by `verify` and occurrence paths) now validates RDW reserved bytes with the same contract as the bulk decode path: non-zero reserved bytes fail with `CBKR211_RDW_RESERVED_NONZERO` in strict framing mode and warn-and-continue otherwise. Previously the iterator never validated reserved bytes, so `verify` could not catch framing the bulk decoder rejects under `--strict`. Strict framing now follows `strict_mode` or the new `DecodeOptions::strict_reserved_bytes` knob (serde-defaulted, so stored option documents still parse).
- **codec**: removed the accidental required `DecodeOptions::strict_reserved_bytes` field (and its builder) introduced after 0.8.1, restoring the published construction surface for downstream struct literals. Reviewed framing/resource policy now travels in the codec-owned `ExecutionPolicy` sidecar, accepted by the additive `decode_file_to_jsonl_with_policy` and `RecordIterator::with_policy` entrypoints; legacy entrypoints behave exactly as before. The seam carries the record-length bound `#1129` will enforce and converges toward the future `InputPlan` (`#1008`).
- **api**: restored the public `Result`-contract annotations (`#[inline]` / `#[must_use]`) on the profile surface (`InterpretationProfile::parse`/`validate`/`to_canonical_toml`, `resolve_field`) and the encode `*_with_policy` entrypoints, so the public-Result documentation gate passes and dropped results fail closed at compile time.
- **deps**: refreshed the `fuzz`, `kafka_pipeline`, and `kafka_streaming` satellite lockfiles for the 0.9.0 version bump. Each diff is the `copybook-*` `0.8.1` → `0.9.0` edge with no unrelated upgrades. Added a local `just satellite-locks` preflight (`scripts/ci/check_satellite_locks.py`, derived from the Standalone MSRV workflow matrix) that fails when any inventoried satellite lock would change, plus deterministic fixture tests proving stale locks fail it.
- **codec**: harden the resolved-schema manifest wire contract (#1117 slice A). The manifest now declares `beta` maturity honestly, fingerprints canonical key-sorted bytes so stored key order never affects the digest, accepts forward-compatible additive properties when the fingerprint covers them while rejecting unfingerprinted extras as tampering, and the emitted wire form is validated against `schemas/resolved-manifest.json` in tests.
- **profile**: interpretation-profile and environment failures carry stable machine identities. An unreadable profile path reports `PROFILE_UNREADABLE` (405) instead of sharing `PROFILE_INVALID` (403) with invalid contents; an invalid `COPYBOOK_DIALECT` value is rejected with `ENV_INVALID` (406) instead of silently falling back to the normative default; profile documents past 1 MiB are refused before parsing. All paths exit Encode (3) with structured diagnostics.
- **profile**: publish a machine-checkable wire schema at `schemas/interpretation-profile.json` (beta; the `InterpretationProfile` Rust type stays authoritative). Every canonical profile fixture validates against it, and unknown keys, wrong enum spellings, missing sections, and out-of-range bounds are pinned as rejections. The CLI reference links the schema from Interpretation Profiles.
- **profile**: split the wire schema to version 2 with shared `[representation]` codepage authority and write-only `[encode]` policy. Version 1 documents migrate deterministically at parse (`[decode].codepage` moves, `[encode].unmappable` defaults to direct encode behavior) and fingerprint identically to their migrated form; misplaced spellings fail closed with migration hints. Doctor drafts version 2 with provenance for every key. `[encode].unmappable` is parsed, fingerprinted, and documented, but runtime enforcement is deferred: encode still uses direct error behavior.
- **encode**: enforce the profile write-side unmappable policy at runtime. `[encode].unmappable` now steers the string-to-bytes path: `error` fails the record naming the character and code (CBKC301), `replace` writes `?` with a warning, `skip` drops the character with a warning. ASCII targets stay transparent pass-through under every policy, mirroring decode. The default policy preserves the exact prior error identity, message, and exit mapping.
- **determinism**: consume the reviewed interpretation profile through the same resolution as the operating commands. `determinism decode`/`encode`/`round-trip` accept `--profile`, resolve framing, codepage, JSON numbers, and decode/encode unmappable policy from flag, profile, environment, then default (ODO dialect falls back through profile, environment, then default; determinism defines no `--dialect` flag), and run exactly what `decode`/`encode` would run; contradictory flags fail with exit 3 before any comparison. Every report names its comparison kind, profile identity (`sha256:<fingerprint>` or explicit `direct`), and input hash, and states its limitations: no manifest emission, single-record worker invariance, and round-trip as internal self-consistency rather than an external oracle. `--output json` emits one `{comparison, profile, input_hash, limitations, result}` envelope. Comparisons enforce the bound profile execution policy exactly as the operating commands do: over-cap fixed layouts and encoded payloads fail with `CBKF226_RECORD_BOUND_EXCEEDED` and strict-reserved RDW violations fail with `CBKR211_RDW_RESERVED_NONZERO` instead of reporting a verdict.
- **encode**: `--use-raw` replay under fixed-width framings (`fixed`, `text`) now refuses captured `raw_b64` bytes that do not match the layout width with `CBKE532_RAW_LENGTH_MISMATCH` (naming captured and expected lengths) instead of emitting a short tail or overlong record no fixed decoder accepts. Exact-width captures still round-trip byte-identically. This pins the `fixed-blocked-retained` 0.10 selection: exact multiples only, on both read and write paths.
- **cli**: bound interpretation-profile loading to a single snapshot read with an explicit byte cap (#1114). Oversize profiles are rejected with the existing `ProfileInputError::Invalid` typing instead of unbounded `read_to_string`, and the retained snapshot feeds both parsing and later identity use with no second read. No CLI surface or behavior change for in-bound profiles.
- **codec**: formatting a directly constructed `SmallDecimal` with `|scale| > 18` no longer panics. The public formatters (`to_string`, `to_fixed_scale_string`, `format_to_scratch_buffer`) now fall back to digit manipulation instead of computing `10^scale`; the parse-side `|scale| <= 18` contract is unchanged. Pinned by `formatting_scale_beyond_i64_power_does_not_panic`.
- **core**: edited PIC `B` insertion is now collected across the full picture (`9B9B9`, `99B99B99`, CR/DB and sign-edit suffixes) instead of silently truncating at the first `B` run. `S` is rejected in edited pictures because the codec has no sign-edit token; use `+`/`-` or `CR`/`DB`. Unconsumed same-line PIC tokens now fail with `CBKP101`; the display-only `JUSTIFIED`/`JUST` clause stays allowlisted. Pinned by parser-level width/layout tests.
- **cli**: `verify` now maps a missing or unreadable input file to `CBKF001_FILE_READ_ERROR` and exit 4, matching the documented exit table instead of falling through to internal exit 5. Pinned by `verify_nonexistent_file_exits_nonzero`.
- **release**: hosted qualification closeout hardening. The lockfile refreshes `parquet` 59.3.3 and `serde_json` 1.0.157 to clear current advisories; stable-toolchain Clippy compatibility and coverage-job CLI provisioning are wired in CI. B-led PIC continuations require adjacency after repetition counts and accept one implied decimal after blank insertion, edited BWZ values truncating to stored zero blank correctly, edited pictures reject `S` anywhere and unknown characters, and `9V`/`9BV` variants fail closed. Audit synthetic payloads are generated only without a data file and bounded to 64 MiB; candidate identity hashes binary fixtures raw while normalizing text; qualification receipts preserve timestamps and reject failed-test receipts; packaged CLI checks honor `CARGO_TARGET_DIR`; error docs scope packed/zoned scale rules precisely.
- Restore the codec documentation build on Rust 1.101 by using unambiguous links to the diagnosis finding and manifest stability constant.
- **Record integrity**. Preserve implied decimals in COMP, negative zoned signs ending in zero, repeated overlay offsets and unedited raw RDW frames. Read RDW headers and records across buffer boundaries. Refuse unsafe output replacement, invalid JSON types and over-precision numeric values.

## [0.8.1] — 2026-09-16

### Fixed

- **lane**: CI Quick `test` job fetches the parent commit on push events so the panic-policy gate resolves its `HEAD~1` baseline instead of failing on depth-1 checkouts; `scripts/ci/test_panic_policy_baseline.py` pins the gate contract (missing baseline fails loudly, clean diff passes, new `panic!` fails with location).
- **charset**: correct six wrong EBCDIC slots against independent references (glibc iconv primary, CPython cross-check, ICU UCM authority) — CP1140 Euro moves from `0xFF` to `0x9F` (`0xFF` is U+009F), CP273 `0x59`/`0xA1` become `~`/`ß`, CP1047 `0x5F`/`0xB0` become `^`/`¬`. Adds pinned 256-slot oracle fixtures plus red-first regressions, repairs dependent charset/codec/CLI expectations, strengthens the worker oracle, extends the release smoke with an installed-binary witness, and documents byte-output consequences under `docs/migration/0.8.1.md`.

## [0.8.0] — 2026-09-16

### Added

- **lane**: `just preflight` runs every sync --check mode in one local command; the toolchain is pinned to Rust 1.98 via `rust-toolchain.toml`; user-facing PRs without a changie fragment now fail the changelog lane with the rule cited.
- **evidence**: EBCDIC worker-determinism test across all supported codepages (#573); codepage support rows now link exact matrix test functions; #946 commercial-relicensing audit receipt committed under `docs/reports/`.

### Changed

- **surfaces**: #553 dispositions recorded for 0.8.0 — audit stays experimental opt-in, governance stays beta, Arrow stays experimental opt-in, Kafka stays experimental examples; concrete graduation criteria are now in the stability registry, the audit/governance boundary decision is documented, and `architecture check` rejects any `copybook-core` dependency on audit.

## [0.7.1] — 2026-09-16

### Changed

- **cli**: `support --advise` contract graduates from beta (`0.7.0-beta.1`) to stable (`1.0`); output shape is unchanged, automation should match `1.0` exactly.

## [0.7.0] — 2026-09-16

### Added

- **docs**: `docs/migration/0.7.md` covers every 0.6.x to 0.7.0 breaking and
  action-required change, written from the actual removal diff (#961).
- **cli**: `support --advise` evaluates parsed copybook constructs under the
  requested options and reports a closed verdict with remediation guidance;
  machine output follows the versioned beta contract
  `schemas/advise-result.json` (`0.7.0-beta.1`), never human prose (#954).
- **codec**: VB/BDW (variable-blocked) record framing works end to end across
  decode, encode, and verify paths (#953).
- **ledger**: scenario ledger contract with seed fixtures and verifier backs
  advisory assessments and corpus evidence with stable scenario IDs (#953).

### Changed

- **workspace**: MSRV raised from Rust 1.95 to Rust 1.98 workspace-wide
  (#959).

### Removed

- **facade**: the eight deprecated 0.6 compatibility aliases
  (`copybook::{codepage, contracts, determinism, fixed, options, overpunch,
  rdw, record_io}`) now resolve only through their canonical owner paths
  (#960).
- **workspace**: the 0.6 compatibility shims in `copybook-codepage`,
  `copybook-lexer`, and `copybook-dialect` are removed; the crates remain
  published under their names as empty shells (#960).

### Security

- **deps**: rustls raised to 0.23.45 for RUSTSEC-2026-0285 (#956).

## [0.6.1] — 2026-09-14

### Fixed

- **cli**: `copybook verify --report` now reports the canonical schema
  fingerprint. `schema_fingerprint` was an MD5 of the raw copybook source
  text; it is now the same SHA-256 value (over the canonical schema JSON plus
  parse options) that `decode`/`encode --emit-meta` emit, so verify reports
  can be cross-checked against codec metadata. A new `source_fingerprint`
  field carries SHA-256 of the raw copybook source text for byte-level source
  identity (#919).
- **core**: canonical schema fingerprints are now always fixed-width 64-hex.
  Digest bytes below `0x10` were previously emitted without zero-padding,
  producing variable-length fingerprints that violated the documented
  `^[a-f0-9]{64}$` contract in `schemas/record-format.json`.
- **cli**: the packaged `copybook-cli` README installation line now names the
  published version (0.6.1), closing the packaged-documentation drift recorded
  in #920.
- **workspace**: crates.io package metadata now describes deterministic
  fixed-length **and RDW** record conversion instead of only "fixed-record"
  conversion.
- **ci**: the fuzz evidence lane is reproducible again: the cargo-fuzz
  toolchain is pinned (`fuzz/cargo-fuzz-version`, installed with `--locked`
  and a toolchain-keyed cache) instead of resolving a floating dependency
  graph (#938).
- **tests/tooling**: the README exit-code table test parses the table
  structurally rather than by exact whitespace (#936), and the
  record-pipeline evidence digest excludes markdown inputs and names its
  inputs (#937). Lower-level repository corrections; no product behavior
  change.

## [0.6.0] — 2026-09-11

### Removed

- **workspace**: thirteen 0.5 crates retired ahead of 0.6.0. Internal helpers
  (`copybook-safe-ops`, `copybook-safe-index`, `copybook-safe-text`,
  `copybook-overflow`, `copybook-utils`, `copybook-corruption`,
  `copybook-corruption-detectors`, `copybook-corruption-predicates`,
  `copybook-rdw-predicates`) were folded into `pub(crate)` owning-crate
  internals with no public successor; governance satellites
  (`copybook-governance-contracts`, `copybook-governance-grid`,
  `copybook-governance-runtime`) collapsed into the single `copybook-governance`
  crate. `copybook-record-io` remains only as a compatibility forwarder over
  `copybook-codec::file::dispatch`. See `docs/migration/0.6.md`.
- **core**: `copybook_core::{utils, error_reporter}` compat re-exports removed
  (#655).
- **facade**: `copybook::error_reporter` removed. A primary package cannot
  depend on the compat `copybook-error-reporter` package and reporting has
  no single primary owner; depend on the `copybook-error-reporter` crate
  directly through the 0.6 compatibility window.
- **flags**: `sign_separate`, `comp_1`, and `comp_2` runtime flags removed
  (#656 Phase C). The behaviors are stable parser defaults; stale CLI names
  fail loudly and stale `COPYBOOK_FF_*` variables are ignored.

### Deprecated

- **facade**: eight `copybook::` module aliases deprecated since 0.6.0
  (`codepage`, `contracts`, `determinism`, `fixed`, `options`, `overpunch`,
  `rdw`, `record_io`); each names its replacement in the deprecation note.
  Removed after the 0.6 migration window. `copybook::contracts` now forwards
  through the true owner `copybook-core` instead of the compat
  `copybook-contracts` package, with identical re-exported names.
  See `docs/migration/0.6.md`.

### Changed

- **codec**: `FloatFormat`, `RecordFormat`, `JsonNumberMode`, and `RawMode` now
  return the inspectable `ParseCodecOptionError` from `FromStr` rather than an
  unstructured `String`. The error retains the original input and exposes the
  option family and accepted spellings; accepted values and display text are
  unchanged. This conversion-layer contract is separate from runtime `CBK*`
  errors and from Serde deserialization failures.

### Added
- **error**: `CBKF001_FILE_READ_ERROR` for a file named on the command line that
  cannot be opened or read. Severity Fatal; maps to exit code 4 like the rest of
  the `CBKF` family.
- **codec**: `RunSummary` now carries `failures`, the first `MAX_CAPTURED_FAILURES`
  (10) `RecordFailure` entries of a run, each naming the 1-based record index and
  the `Error` that failed it. `records_with_errors` remains the full count, and
  `undisclosed_failure_count()` reports how many failures were not retained.

### Fixed
- **cli**: `encode --fail-fast` can now be turned off. It was declared as a `bool`
  with `default_value = "true"`, which clap gives `ArgAction::SetTrue` — so the
  flag was permanently on and no invocation could disable it. Its own error text
  advised `--fail-fast=false`, a form clap rejects outright, and the lenient
  branch that reports skipped records was unreachable. Stopping at the first
  failure remains the default; `--no-fail-fast` encodes the remaining records and
  lists every failure at the end.
- **cli**: A file the CLI cannot read now names the file and the argument it came
  from, and exits 4 instead of 5. `copybook inspect /nope.cpy` printed a bare
  `No such file or directory (os error 2)` — no path, no indication whether the
  copybook or the data file was missing — and, carrying no `CBK*` family, mapped
  to `ExitCode::Internal`, reporting a mistyped path as an internal copybook-rs
  error. Applies to `inspect`, `parse`, `decode`, `encode`, and `verify`, for both
  the copybook and input arguments.
- **cli**: `encode` now exits 3 (`CBKE`) when input data fails to encode, instead
  of 5 (`CBKI`, "internal orchestration error"). The fail-fast bail read
  `"Encoding failed with N error(s) in fail-fast mode"`, and `parse_prefix_from_str`
  recovers a family only from the message's *first* whitespace-delimited token — so
  a message opening with prose carried no family and fell through to the internal
  default, reporting the user's bad input as a bug in copybook-rs. The message now
  leads with the failing record's stable code, which is what the top-level `--help`
  already documents ("3 encode/schema errors (CBKE)").
- **cli**: `decode` and `encode` now report which records failed and why. Both
  commands counted failures and discarded the errors themselves, so a run ended
  at `Records with errors: 3` with nothing to act on — the codec dropped each
  `Error` in lenient mode and kept only a counter. Failed records are now listed
  on stderr with their index and stable code. `encode` no longer advises
  `--fail-fast=false`, a form the flag does not accept, nor suggests re-running
  with `--fail-fast` for detail that is now printed either way.
- **codec**: `encode` no longer writes zeros over a numeric field whose JSON
  value it cannot use. Zoned, packed, edited-numeric, and binary fields skipped
  any present-but-unusable value and left the field at its default bytes, so
  `{"CUST-ID": 12345}` without `--coerce-numbers` produced a record of zeros and
  still reported success — silent corruption of the caller's data, including
  under `--strict`. These fields now raise the already-documented
  `CBKE501_JSON_TYPE_MISMATCH`, naming the field, the type found, and (for JSON
  numbers) the `--coerce-numbers` remedy. `COMP-1`/`COMP-2` already behaved this
  way; an absent field and an explicit `null` still keep their default bytes.
- **codec**: `RecordIterator` no longer discards a trailing partial record.
  `read_exact` reports `UnexpectedEof` both for a clean end of file and for a
  reader that ran dry mid-record, so a file that is not a multiple of LRECL had
  its trailing bytes dropped with no signal to the caller. `verify` therefore
  reported `PASS` on truncated data that `decode` refused to process. Fixed
  records now raise `CBKR101_FIXED_RECORD_ERROR` and truncated RDW headers raise
  `CBKF221_RDW_UNDERFLOW`; a file ending on a record boundary is still a clean
  end of file.
- **cli**: `support` now prints the feature IDs its own footer tells you to
  pass to `--check`; previously the identifiers were only reachable through
  `--format json`. Columns size to their contents instead of truncating at a
  fixed 25 characters, statuses are spelled the way `--status` and the JSON
  `status` field spell them rather than as Rust `Debug` output, an unknown
  `--check` value lists the known IDs, and output goes through the CLI's
  pipe-safe writer so `copybook support | head` no longer prints a panic
  backtrace.
- **docs**: State the current release in the status lines that declare it.
  `CLAUDE.md`, `CONTRIBUTING.md`, `docs/USER_GUIDE.md`, and the readiness
  assessment in `docs/REPORT.md` still said `v0.4.3` after the 0.5.0 release —
  `docs/REPORT.md` contradicted its own header — and `SECURITY.md` promised
  security updates for the `0.4.x` series rather than `0.5.x`.
  `xtask docs verify-all` gained a `status-versioning` check so these lines
  cannot drift from the workspace version again.
- **cli**: `inspect` now renders a layout an operator can act on. The `Type`
  column reproduces the source PIC clause instead of restating the stored total
  digit count (`PIC S9(7)V99 COMP-3` printed as `S9(9)V9(2)`), binary fields
  report their width and signedness instead of the malformed `COMP-S (16bit)` /
  `COMP- (32bit)`, and level-88 values, the fixed LRECL, and the codepage no
  longer leak Rust `Debug` formatting (`Some(31)`, `["A"]`). Columns size
  themselves to the content so long field paths no longer break alignment, and
  `OCCURS`, `REDEFINES`, `SYNCHRONIZED`, and `BLANK WHEN ZERO` are now reported
  in the `Details` column.
- **cli**: `copybook --help` opened with "Feature flag options for the CLI" —
  the doc comment of the flattened `FeatureFlagOpts` struct, which clap promotes
  to the program description when the command declares `about` but no
  `long_about`. Both help forms now describe the tool, and carry worked examples
  plus a note that `--format` is never auto-detected and `--codepage` defaults to
  `cp037`.
- **cli**: Map `CBKR*` record-framing errors to exit code 4 (`CBKF`) instead of
  5 (`CBKI`). `CBKR` was absent from the family-prefix table, so it fell through
  to the unmapped default and every fixed-record or RDW framing failure — a
  truncated input file being the common case — was reported as an internal
  orchestration error. The documented meaning of exit 4 ("Record format/RDW
  failure") now holds for the record-format family itself.

## [0.5.0] — 2026-07-28

**Highlights**: v0.5.0 makes the canonical `copybook` facade crate the default
onboarding path, with `copybook-rs` retained as a redirect-only compatibility
package that mirrors the facade. Decode and encode run multi-threaded with
byte-identical output across worker counts, and this cycle lands parsing and
codec corrections spanning fixed and RDW record formats, ODO, and REDEFINES
(including the ODO encode-length validation below), the CLI exit-code and
codepage fixes delivered in #607 (issues #600, #601, #605), and a blocking CI
performance-regression gate with machine-readable receipts.

### Added
- **ci**: Add blocking performance regression gate (`perf-gate.yml`) enforcing absolute floors (DISPLAY ≥80, COMP-3 ≥8 MiB/s) and >5% relative regression vs committed baseline; ships `bench-report gate` subcommand, `scripts/bench/baseline.json`, and canonical SLO constants in `copybook-bench::slo`. COMP-3 floor is CI-grounded (12–14 MiB/s observed on `ubuntu-latest`; throughput decreases with larger payloads, so 8 MiB/s gives ~35% headroom).
- **docs**: Add iterator reference (`docs/reference/iterators.md`) and streaming-decode how-to; fix fabricated `RecordDecoder` type in `LIBRARY_API.md`/`MIGRATION_GUIDE.md` and a file-open error-code bug in `iter_records_from_file`
- **audit**: Implement `Display` for `AuditEventType` and `AuditSeverity` enums
- **audit**: Add additional Clippy lint enforcement to audit module
- **feature-flags**: Promote COMP-1/COMP-2 and SIGN SEPARATE features to stable
- **test**: Add e2e tests for `support` CLI subcommand (8 tests covering table/JSON/filter/governance)
- **test**: Add e2e tests for `inspect` CLI flags (8 tests: codepage, strict, strict-comments, stdin)
- **test**: Add e2e tests for `--strict-comments` and `--emit-filler` flags (6 tests)
- **test**: Add e2e tests for `--emit-meta`, `--emit-raw`, `--on-decode-unmappable` flags (7 tests)
- **lint**: Add `clippy::dbg_macro` to workspace-wide lint config

### Changed
- **core**: Refactor `PicToken` methods for clarity and consistency
- **codec**: Improve JSON writer functionality
- **docs**: Add explicit pre-v1 migration/retention decision notes for deprecated Rust, CLI/schema/output surfaces in `docs/reports/deprecation-audit.json` and `docs/reports/surface-deprecation-audit.json`

### Fixed
- **cli**: Map CBKP*/CBKS* structural parse/schema rejections to exit code 3 (CBKE) instead of 5 (#600)
- **codec**: Check PIC X encode capacity in codepage output bytes instead of UTF-8 bytes, fixing false `CBKE515` rejections for non-ASCII input (#601)
- **contracts**: Include `Internal`/CBKI in the stable-surface exit-code contract (#605)
- **docs**: Correct panic exit-status mapping in the CLI reference (panics exit 5/CBKI, not 1/CBK?)
- **test**: Gate debug-build throughput floor assertions behind `COPYBOOK_TEST_PERF_ASSERT=1`; they flaked on shared CI runners and blocked main (perf gating remains with the canonical bench gate)
- **ci**: Pin bench builds to `x86-64-v3` instead of `target-cpu=native`; cached native-compiled artifacts SIGILLed on heterogeneous runner CPUs. Regression-gate baseline re-grounded for the v3 toolchain
- **deps**: Routine minor/patch dependency group updates
- **codec**: Reject ODO (OCCURS DEPENDING ON) encode input where the JSON counter value disagrees with the array length instead of silently writing extra elements that are unrecoverable on decode (`CBKE521_ARRAY_LEN_OOB`)
- **codec**: Keep `RawMode::Field` output scoped to `<field>_raw_b64` values instead of also emitting whole-record `raw_b64` and `__raw_b64` payloads
- Release prep: resolve clippy/rustdoc gate failures across core, codec, arrow examples, and test suites
- Release prep: stabilize enterprise throughput assertions in `enterprise_mainframe_production_scenarios` for CI-consistent performance checks
- **ci**: Add `workflow_dispatch` trigger to CI Quick and Feature Flags CI workflows
- **ci**: Harden `security.sh` SHA validation logic (explicit null checks)
- **ci**: Align justfile lint recipe with CI Quick (`missing_inline_in_public_items`)
- **ci**: Consistent nextest exclusions in justfile (`copybook-bdd`, `copybook-bench`)
- **lint**: Enforce `deny(clippy::unwrap_used, clippy::expect_used)` across all 36 publishable crates
- **lint**: Remove dead code in `ReportSectionFile` (audit.rs)
- **lint**: Replace `allow(dead_code)` with `cfg(test)` in copybook-overpunch
- **docs**: Resolve 14 broken intra-doc links in numeric module
- **docs**: Add missing SPDX license headers to 7 source files
- **docs**: Add doc comment for `numeric` module in copybook-codec

### Miscellaneous Tasks
- **docs**: Add a tool-neutral `AGENTS.md` hierarchy and align Claude, Gemini, Copilot, and contributor entry points
- Update GitHub Actions to use latest action versions
- **docs**: Update CLAUDE.md workspace structure (36 crates, 69 deps)
- **docs**: Update README test count (10,000+ passed, 15 ignored)
- **docs**: ROADMAP timeline fix (Phase 1 complete March 2026)
- **docs**: Update CHANGELOG unreleased with wave 1-4 changes
- **docs**: Update CONTRIBUTING.md prerequisites (just, cargo-nextest, cargo-deny) and test count
- **deps**: Remove unnecessary duplicate skip entries in deny.toml

## [0.4.3] — 2026-02-11

### Added

- V0.4.2 improvements - edited PIC, memory optimization, K8s deployment, stdout support ([#204](https://github.com/effortlessmetrics/copybook-rs/issues/204))
- Add Kubernetes jobs for copybook-rs operations including decode, encode, verify, and determinism validation
- **encode**: Support writing output to stdout with summary suppression
- **memory**: Implement SequenceRing and StreamingProcessor for ordered processing
- Support all edited PIC patterns including Space (B) insertion
- **tests**: Add custom generators for property testing in copybook format
- Add schema invariants tests and coverage workflow
- Update project description and topics in settings.yml; add GEMINI.md for project overview and structure

### Changed
- **decode**: Streamline stdout writing by removing unnecessary line breaks
- **memory**: Optimize chunk processing and buffer growth logic

### Documentation

- Update USER_GUIDE.md status and test counts
- Update README and documentation for comprehensive testing methodologies
- Add Copilot instructions for project overview, build, and testing guidelines

### Fixed
- **codec**: Fix iterator tests placed outside `mod tests` block causing compilation failures
- **codec**: Fix memory tests with incorrect blocking channel operations and threshold calculations
- **audit**: Fix formatting in compliance validation code

### Miscellaneous Tasks

- Add PR title validation workflow
- Update dependencies and MSRV to Rust 1.92
- Update dependencies across multiple packages to latest versions
- Fix clippy and tests for release prep

## [0.4.2] — 2025-12-31

### 0.4.2

- Phase 1 quality gates + RDW safety fixes ([#181](https://github.com/effortlessmetrics/copybook-rs/issues/181))

### Added

- Dialect Lever (D0) + Edited PIC Encode (E3) + CLI Utilities ([#197](https://github.com/effortlessmetrics/copybook-rs/issues/197))

### Fixed
- **codec**: Remove last production panic
- **fixtures**: Repair simple.bin EBCDIC padding (0x20 → 0x40) ([#200](https://github.com/effortlessmetrics/copybook-rs/issues/200))

### Miscellaneous Tasks

- Add SBOM workflow + clarify private distribution

### Release

- Dialect wiring + EBCDIC padding + E3 truth pass + error-code tests ([#198](https://github.com/effortlessmetrics/copybook-rs/issues/198))

### Testing

- Ignore perf test that requires --release

## [0.4.1] — 2025-12-23

### Added

- Implement binary round-trip fidelity for COBOL zoned decimal fields ([#55](https://github.com/effortlessmetrics/copybook-rs/issues/55))
- Implement Issue #50 Comprehensive Test Suite Enhancements for Enterprise Production ([#57](https://github.com/effortlessmetrics/copybook-rs/issues/57))
- Implement Issue #53 - Comprehensive Golden Fixtures Framework with Level-88 Support ([#58](https://github.com/effortlessmetrics/copybook-rs/issues/58))
- Comprehensive Enterprise Audit System for Regulatory Compliance ([#61](https://github.com/effortlessmetrics/copybook-rs/issues/61))
- Enhance documentation structure by adding pre-analysis step and clarifying comment guidelines
- Eliminate .unwrap() panics for enterprise production safety ([#33](https://github.com/effortlessmetrics/copybook-rs/issues/33)) ([#64](https://github.com/effortlessmetrics/copybook-rs/issues/64))
- Eliminate .unwrap() panics for enterprise production safety ([#63](https://github.com/effortlessmetrics/copybook-rs/issues/63)) ([#65](https://github.com/effortlessmetrics/copybook-rs/issues/65))
- **bench**: Machine-readable benchmark reporting ([#52](https://github.com/effortlessmetrics/copybook-rs/issues/52))
- Update dependencies to latest versions for improved stability and performance
- **bench**: Implement performance regression monitoring system (Issue #49 - Core System) ([#76](https://github.com/effortlessmetrics/copybook-rs/issues/76))
- **security**: Implement comprehensive dependency & security scanning infrastructure ([#35](https://github.com/effortlessmetrics/copybook-rs/issues/35))
- **codec**: Lock numeric hot paths (scratch emission), SLO receipts, and CI gates
- **core**: RENAMES resolver (Slice-2 PR A) — hierarchy fix + QNAME + positive tests ([#129](https://github.com/effortlessmetrics/copybook-rs/issues/129))
- **cli**: Add support matrix command ([#111](https://github.com/effortlessmetrics/copybook-rs/issues/111)) ([#154](https://github.com/effortlessmetrics/copybook-rs/issues/154))
- **infra**: Docs-truth guard + perf summarization ([#155](https://github.com/effortlessmetrics/copybook-rs/issues/155))
- **bench**: Add CI perf receipts infrastructure ([#66](https://github.com/effortlessmetrics/copybook-rs/issues/66)) ([#152](https://github.com/effortlessmetrics/copybook-rs/issues/152))
- **core/error**: Modernize error handling with thiserror best practices ([#151](https://github.com/effortlessmetrics/copybook-rs/issues/151))
- **codec**: Add determinism validation module (Issue #112 Phase 1)
- **cli**: Add determinism validation subcommand (Issue #112 Phase 2)
- **ci**: Add determinism smoke test workflow template (Issue #112 Phase 3)
- **renames**: Implement R2/R3 group resolver + alias API (Issue #133 Phase R2) ([#163](https://github.com/effortlessmetrics/copybook-rs/issues/163))
- **odo**: Reject nested ODO and ODO-in-REDEFINES (Issue #164 Phase N2) ([#172](https://github.com/effortlessmetrics/copybook-rs/issues/172))

### Documentation
- **license**: Clarify AGPL-3.0-or-later licensing and add CLA
- Update test counts to reflect current reality (615 passing, 54 skipped)
- Replace unlinked performance claims with baseline values
- Perf claims → baseline receipts; remove unlinked GiB/s (refs #74, #52)
- Align status to 'Engineering Preview' across 4 docs (refs #74, #75)
- COBOL Support Matrix; resolve Level-88 contradiction (refs #74, #44)
- MSRV/edition/benchmark path normalization ([#74](https://github.com/effortlessmetrics/copybook-rs/issues/74))
- Add comprehensive documentation & claims audit, test/benchmark analyses, and 5-PR closure plan
- Fix broken links, update CI test assertions, fix doctest
- Maintenance updates + determinism CLI specification

### Fixed

- Improve throughput test robustness for release mode optimizations
- Correct rust-version to match compatibility with dependencies
- **codec**: RDW field naming and COMP-3 decoding fixes ([#105](https://github.com/effortlessmetrics/copybook-rs/issues/105))
- Expose zoned overpunch module
- **ci**: Comprehensive CI pipeline fixes for 5 push failures ([#134](https://github.com/effortlessmetrics/copybook-rs/issues/134))
- **ci**: Resolve Cargo Deny, coverage, and perf test CI failures ([#135](https://github.com/effortlessmetrics/copybook-rs/issues/135))
- **ci**: Move comprehensive tests to non-blocking nightly workflow ([#136](https://github.com/effortlessmetrics/copybook-rs/issues/136))
- **ci**: Resolve Codecov upload and nextest report infra issues ([#137](https://github.com/effortlessmetrics/copybook-rs/issues/137))
- **ci**: Remove unsupported nextest JUnit report generation ([#138](https://github.com/effortlessmetrics/copybook-rs/issues/138))
- **ci**: Exclude copybook-bench from nextest and cargo test runs ([#139](https://github.com/effortlessmetrics/copybook-rs/issues/139))
- **ci**: Harden nextest pin and bench exclusion guards ([#140](https://github.com/effortlessmetrics/copybook-rs/issues/140))
- **ci**: Make nextest.toml compatible with v0.9.11 ([#141](https://github.com/effortlessmetrics/copybook-rs/issues/141))
- **lexer**: 88 VALUE list comma support ([#86](https://github.com/effortlessmetrics/copybook-rs/issues/86))
- **ci**: Remove unsupported nextest archive command
- **ci**: Configure nextest JUnit output for xtask docs sync
- **ci**: Correct nextest JUnit configuration syntax
- **ci**: Make xtask docs sync steps non-blocking
- **test**: Make audit error handling test cross-platform
- **test**: Cross-platform CLI path resolution for Windows compatibility
- **core**: Remove unnecessary serde rename_all attribute ([#157](https://github.com/effortlessmetrics/copybook-rs/issues/157))
- **parser**: Correct group structure around level-66 (Issue #133 Phase R2a) ([#162](https://github.com/effortlessmetrics/copybook-rs/issues/162))
- V0.4.1 release blockers - receipt integrity and cleanup

### Miscellaneous Tasks

- Remove obsolete binary test files
- Make historic perf SLOs advisory; add nextest CI steps, xtask sync, support cmd, and diagnostics/test hardening
- Implement local-first, cost-controlled CI infrastructure ([#117](https://github.com/effortlessmetrics/copybook-rs/issues/117))
- **ci/docs**: Cancel superseded runs + CI overview + align quick.sh
- **ci/docs**: CI Quick concurrency + Level-88 VALUE clause doc
- Bump version to 0.4.1

### Release
- **release**: V0.4.0 release hygiene ([#175](https://github.com/effortlessmetrics/copybook-rs/issues/175))

### Styling

- Apply cargo fmt to merged code ([#156](https://github.com/effortlessmetrics/copybook-rs/issues/156))

### Testing

- Fix LRECL validation; sync test counts across docs ([#74](https://github.com/effortlessmetrics/copybook-rs/issues/74))

### Cli

- Centralize exit codes and propagate ExitCode across CLI, tests, docs, and CI
- Structured diagnostics, strict-policy controls, resilient IO, and test/CI plumbing
- Add stage-aware structured diagnostics, resilient stderr, and strict-policy plumbing
- Normalize help/version diagnostic ops; default to warn when not verbose

### Codec

- Tidy docs & must_use hints, inline zoned-resolution, add tests, CLI/metrics tweaks

### Rdw

- Pedantic RDW iterator hardening; metrics exporter robustness, tests, and docs

### Telemetry

- Finalize Phase 6 rollout — CI, docs, and staging deployment

## [mantle/gen/gen-20250923-084655-e065a36-6101/003-spec-finalizer-pending-e065a36] — 2025-09-23

### Added

- Add comprehensive pr-integration-validator for pre-merge validation
- Add agent customizers for generative, integrative, and review flows to align with MergeCode standards
- Adapt doc-fixer agent for copybook-rs Generative flow
- Adapt test-creator agent for copybook-rs Generative flow with COBOL domain expertise
- Add comprehensive security scanner agent for Rust codebases
- Adapt review-hygiene-sweeper for copybook-rs enterprise standards

### Documentation

- Update roadmap status to reflect v0.3.1 shipment and release details
- Adapt review-docs-fixer agent for copybook-rs enterprise documentation standards
- Adapt review-docs-and-adr agent for copybook-rs enterprise standards

## [0.3.1] — 2025-09-23

### Added

- Port key improvements from feature branch to main ([#54](https://github.com/effortlessmetrics/copybook-rs/issues/54))

### Changed

- Replace hint_black_box with black_box for performance consistency in benchmarks

### Documentation

- Update project documentation for production readiness and performance metrics
- Enhance documentation with performance specifications and add golden fixture tests for ODO validation

### Release
- **release**: Prepare v0.3.1 for crates.io publishing with updated benchmarks and fixtures

## [0.3.0] — 2025-09-22

### Added

- Add zoned overpunch module and integrate into numeric codec
- Add COMP-3 fast path optimizations and benchmarks
- Implement COMP-3 fast path optimizations and add comprehensive property tests
- Enable COMP-3 fast path by default and update documentation
- Update inline comment handling to support COBOL-2002 specifications
- Implement inline comment handling and parser options for COBOL-2002 compliance
- Add strict comments mode to enforce COBOL-85 compatibility and update CLI options
- Add strict comments mode and finalize COBOL-2002 inline comment support
- **schema**: Schema-aware ODO counters across numeric encodings

### Changed

- Improve code formatting and readability across multiple files

### Documentation

- Add strict_comments field to verify report JSON schema

### Miscellaneous Tasks

- Update repository URLs to EffortlessMetrics organization

### Performance

- Optimize ASCII overpunch encoding with O(1) lookup tables

### Release

- ODO decode/verify parity + structural tail validation

## [0.2.0] — 2025-09-19

### Added

- Add new agents for PR management and validation
- Update architecture-validator, context-scout, and docs-updater agents for copybook-rs
- Update dependency-resolver agent for copybook-rs with improved context and examples
- Revise performance-analyzer agent to align with copybook-rs throughput targets and enhance benchmarking examples
- Implement record decoder
- Comprehensive parser stabilization and CLI enhancements

### Changed

- Improve COBOL lexer and parser handling for continuations and comments

### Documentation

- Update documentation for comprehensive field decoding implementation
- Update documentation for PR #12 JSON decoder improvements
- Update documentation for parser stability improvements
- Update documentation for code quality improvements and SmallDecimal Display trait
- Finalize documentation for ODO/REDEFINES implementation and PR completion
- Update documentation for binary field alignment and code quality improvements
- Update documentation for PR #15 project status report
- Update documentation for PR #14 finalization
- Update documentation with accurate clippy compliance status
- Finalize documentation for PR #5 safety improvements
- Update documentation to reflect current state post-PR #20
- Update documentation for PR #25 - JSON encoder schema threading and REDEFINES support
- Update Diátaxis documentation for PR #21 record decoding functionality
- Finalize performance evaluation documentation and fix compilation issues ([#30](https://github.com/effortlessmetrics/copybook-rs/issues/30))

### Fixed

- Resolve critical JSON null handling and enhance COBOL data type processing
- Resolve major clippy pedantic violations - cast issues, unnecessary wraps, match arms
- Complete clippy pedantic compliance - major violations resolved
- Final clippy pedantic compliance - safe cast operations
- Resolve clippy violations and async function cleanup
- Resolve remaining clippy pedantic violations
- Apply cargo fmt to roundtrip_repro.rs
- Remove needless borrow in copybook-gen test generation
- Comprehensive clippy pedantic fixes - remove needless raw string hashes in tests and benchmarks
- Post-merge clippy and formatting cleanup
- Finalize safety improvements for PR #5 - complete clippy pedantic compliance
- Resolve clippy pedantic violations in post-merge finalization
- Apply automatic formatting to benchmark code
- Pass schema through encoder helpers
- Add missing backticks in documentation for clippy compliance
- Skip offset-based filler fields
- Reorder imports for consistency and improve readability
- Add PartialEq derive to Error and ErrorContext for improved comparison
- Resolve clippy pedantic violations after PR #27 merge
- Resolve merge conflicts and apply formatting fixes
- Resolve clippy pedantic compliance in lib_api optimizations

### Miscellaneous Tasks

- Drop unused import in iterator
- **core**: Remove ignored tests
- Comprehensive code quality improvements and clippy pedantic compliance

### Performance

- Optimize decode_record with scratch buffers

### Release

- Bump to v0.2.0

### Styling

- Apply automatic code formatting
- Apply cargo fmt to comprehensive_parser_tests.rs

### Testing

- Use assert for ODO validation ([#27](https://github.com/effortlessmetrics/copybook-rs/issues/27))
- Enhance parser fixture tests with improved string formatting

### Checkpoint

- Intermediate clippy fixes before final automated pass

<!-- generated by git-cliff -->
