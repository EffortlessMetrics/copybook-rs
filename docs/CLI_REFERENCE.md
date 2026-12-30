<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# CLI Reference

Complete reference for the copybook command-line interface.

## Synopsis

```
copybook [GLOBAL OPTIONS] <COMMAND> [OPTIONS]
```

Global options (see [Global Options](#global-options)) must be placed before the subcommand.

## Commands

### parse
Parse a COBOL copybook and output schema JSON.

```
copybook parse <COPYBOOK> [OPTIONS]
```

**Arguments:**
- `<COPYBOOK>` - Path to COBOL copybook file

**Options:**
- `-o, --output <FILE>` - Output file (default: stdout)
- `--strict` - Enforce normative validation (ODO bounds/order, REDEFINES ambiguity as errors)
- `--strict-comments` - Disable inline comments (*>) - enforce COBOL-85 compatibility
- `--dialect <MODE>` - Dialect mode: n (normative), 0 (zero-tolerant), 1 (one-tolerant) (default: n)

**Examples:**
```bash
# Parse copybook to stdout
copybook parse customer.cpy

# Parse and save to file
copybook parse customer.cpy --output customer-schema.json

# Parse with strict validation
copybook parse customer.cpy --strict
```

### inspect
Display human-readable copybook layout information.

```
copybook inspect <COPYBOOK> [OPTIONS]
```

**Arguments:**
- `<COPYBOOK>` - Path to COBOL copybook file (required unless `--manifest` answers the query)

**Options:**
- `--format <FORMAT>` - Record format: fixed, rdw. Supplies framing for source-backed
  ownership queries unless `--profile` does; the legacy layout report needs no framing
- `--manifest <FILE>` - Answer an ownership query from a pre-generated manifest document.
  Reads no copybook and no record data; conflicts with `COPYBOOK` and `--profile`,
  which the manifest already binds
- `--payload-byte <N>` - Own a payload-relative byte. Exactly one of `--payload-byte`
  and `--field` starts query mode
- `--field <PATH>` - Locate a field path (full dotted path or a unique short name,
  case-insensitive). Exactly one of `--payload-byte` and `--field` starts query mode
- `--output <FORMAT>` - Query rendering: human, json (default: human). Query mode
  only; a non-default value without `--payload-byte` or `--field` is an error (exit 3)
- `--input <FILE>` - Record data file for a record-specific query. Requires `--record`
  and a selector; conflicts with `--manifest`, which binds no decode schema
- `--record <N>` - 1-based record number within `--input` to answer inside, matching
  the `record_index` decode envelopes report. Requires `--input` and a selector;
  without record selection queries answer over static repetition bounds
- `--codepage <CP>` - Character encoding (default: cp037)
- `--strict` - Enforce normative validation (ODO bounds/order, REDEFINES ambiguity as errors)
- `--strict-comments` - Disable inline comments (*>) - enforce COBOL-85 compatibility
- `--dialect <MODE>` - Dialect mode: n (normative), 0 (zero-tolerant), 1 (one-tolerant) (default: n)
- `--profile <PROFILE>` - Reviewed interpretation profile (TOML). Required for `--emit-manifest`;
  a flag that disagrees with the profile is an error (exit 3)
- `--emit-manifest <MANIFEST>` - Write a resolved-schema manifest binding the reviewed
  inputs with provenance, the layout bounds, and the support classification.
  Requires `--profile` and a copybook file (stdin has no stable source identity).
  Generation is atomic and never replaces an existing file unless
  `--overwrite-manifest` is passed; snapshots beyond the manifest size bound
  fail without leaving a partial file
- `--overwrite-manifest` - Allow `--emit-manifest` to replace an existing file.
  Requires `--emit-manifest`

**Binary widths:** `≤4 → 16-bit`, `5–9 → 32-bit`, `10–18 → 64-bit`.

**Ownership queries:** static field-to-byte and byte-to-field answers over payload-relative
schema offsets — no record data is read. Every answer names its coordinate system
(`payload-relative`), the manifest/profile/layout fingerprints, the record extent, an
explicit state (`owned`, `gap`, `out_of_range`), and role-tagged matches (one `primary`
storage owner, then `view`s, `container`s, and `alias`es in stable order). Fixed OCCURS
bytes resolve to the true within-occurrence child with its occurrence index; ODO
occurrences at or past the minimum report `possible` presence. Unknown and ambiguous
paths fail closed (exit 3); answered states exit 0. `--output json` emits the same
typed answer as machine output (fingerprints, never local paths). Manifest-backed and
source-backed queries answer byte-identically. Foreign (non-contract) properties are
verified by the fingerprint, then ignored: answers bind the contract body the query
interpreted. Manifests generated before the `occurs` field detail existed carry no
repetition bounds: queries over them still name a true covering owner, but repeated
tables answer at group granularity. Regenerate the manifest with the current tool to
restore leaf-level occurrence precision.

**Record-specific queries:** `--input FILE --record N` answers the same selector
inside the Nth decoded record instead of over static bounds. Records frame and
decode exactly as decode handles them (fixed strides by the schema length, RDW
by headers) under the same reviewed inputs: `--strict`, profile framing
strictness and record bounds, and decode options all apply. ODO tables clamp to
the record's actual counts read off the decoded arrays — later occurrences
vanish, the query extent is the record payload length, every reported range
stays inside it, and a table with zero occurrences in that record reports
`absent`. Clamped occurrences report `guaranteed` presence. The answer echoes
the record it interpreted (`Record: #N` with per-table counts in human output,
a `record` object with the 1-based index and actual counts in JSON). Selection
fails closed: half a selection, `--record 0`, a record past the end of the
input, an unreadable input file, and unusable ODO counts
(nested tables needing per-occurrence selection) are exit 3, never a silent
static answer.

**Failing records:** a selected record that fails to decode still answers.
The selector resolves over static repetition bounds with the decoder's
refusal attached (`Note:` with the stable code, message, and field/byte
location when known, plus a `decode_note` object in JSON), because ODO
actuals are unknown. No range outlives the payload: a byte or path past
its length is `out_of_range`, and every reported range clamps to it.
Human output points at the runnable deep dive, replaying the resolved
strict mode, comment policy, and dialect so the occurrence reproduces the
failure (`copybook explain CODE --copybook … --input … --record N …`);
framing failures with no bytes to interpret (unreadable inputs, truncated
payloads) stay closed.

**Exit codes:** 0 = layout printed or query answered (any state), 3 = usage, profile,
manifest, or query failure (contradictory selectors/inputs, unknown or ambiguous path,
unreadable or invalid manifest, unusable record selection).

**Examples:**
```bash
# Basic layout inspection
copybook inspect customer.cpy

# Inspect with strict validation
copybook inspect customer.cpy --strict

# Inspect with an alternate codepage
copybook inspect customer.cpy --codepage cp500

# Emit a resolved-schema manifest for the reviewed interpretation
copybook inspect customer.cpy --profile customer.toml --emit-manifest customer.manifest.json

# Own a payload byte (source-backed and manifest-backed agree byte-identically)
copybook inspect customer.cpy --profile customer.toml --payload-byte 38
copybook inspect --manifest customer.manifest.json --payload-byte 38

# Locate a field path as JSON
copybook inspect customer.cpy --profile customer.toml --field balance --output json

# Answer inside record 2 of a data file (ODO tables clamp to its actual counts)
copybook inspect customer.cpy --format fixed --field balance --input records.bin --record 2
```

**Output:** a header block followed by one row per field. The `Type` column
reproduces the source PIC clause (`digits` are split back into integer and
decimal positions), and the `Details` column carries the clauses that are not
part of the picture — `OCCURS`, `REDEFINES`, `SYNCHRONIZED`, and
`BLANK WHEN ZERO`. The `Details` column is omitted when no field has any.

```text
Copybook Layout
===============
Codepage: CP037 (EBCDIC Code Page 037 (US/Canada))
Fixed LRECL: 31 bytes
Fields: 4

Field Path                       Offset   Length   Type
------------------------------------------------------------------------
CUSTOMER-RECORD                  0        31       GROUP
CUSTOMER-RECORD.CUST-ID          0        6        PIC 9(6)
CUSTOMER-RECORD.CUST-NAME        6        20       PIC X(20)
CUSTOMER-RECORD.CUST-BALANCE     26       5        PIC S9(7)V9(2) COMP-3
```

### decode
Convert binary data to JSONL using copybook schema.

```
copybook decode <COPYBOOK> <DATA> [OPTIONS]
```

**Arguments:**
- `<COPYBOOK>` - Path to COBOL copybook file
- `<DATA>` - Path to binary data file

**Options:**

**Output:**
- `-o, --output <FILE>` - Output JSONL file (required; use `-` for stdout)
- `--profile <FILE>` - Reviewed interpretation profile (TOML); supplies framing, decode options, dialect, and error budget (see Interpretation Profiles)
- `--format <FORMAT>` - Record format: fixed, rdw, vb, text (required unless `--profile` supplies framing). `text` decodes LF/CRLF-terminated lines with fixed-width payloads; the final line may omit its terminator, and short/long lines fail with `CBKR101` naming expected/actual lengths
- `--select <FIELD[,FIELD...]>` - Include only specific fields in output (comma-separated or repeated); ODO counters and parent groups are included automatically

**Character Encoding:**
- `--codepage <CP>` - Character encoding: cp037, cp273, cp500, cp1047, cp1140, ascii (default: cp037)
- `--on-decode-unmappable <POLICY>` - Handle unmappable chars: error, replace, skip (default: error)

**Zoned Decimal Encoding (Experimental):**
- `--preserve-zoned-encoding` - Preserve original encoding format (ASCII/EBCDIC zones) for round-trip fidelity
- `--preferred-zoned-encoding <FORMAT>` - Preferred format when neither preserved nor overridden: preferred, ascii, ebcdic, auto (default: preferred)

**Floating Point:**
- `--float-format <FORMAT>` - COMP-1/COMP-2 binary format: ieee-be, ibm-hex (default: ieee-be)

**Error Handling:**
- `--strict` - Enable strict mode validation (default: false for lenient mode)
- `--fail-fast` - Stop on first error (default: false)
- `--max-errors <N>` - Stop on the Nth failed record. Zero stops on the first. Without a limit, lenient decode continues.

**Parsing Options:**
- `--strict-comments` - Disable inline comments (*>) - enforce COBOL-85 compatibility
- `--dialect <MODE>` - Dialect mode: n (normative), 0 (zero-tolerant), 1 (one-tolerant) (default: n)

**Output Control:**
- `--emit-filler` - Include FILLER fields in output
- `--emit-meta` - Add metadata keys (`schema_fingerprint`, `record_index`, `offset`, `length`)
- `--emit-raw <MODE>` - Capture raw bytes (`raw_b64`): off, record, field, record+rdw (default: off)
- `--json-number <MODE>` - JSON number format: lossless, native (default: lossless)

**Performance:**
- `--threads <N>` - Number of worker threads (default: 1)

**Examples:**
```bash
# Basic decode
copybook decode customer.cpy data.bin --format fixed --output data.jsonl

# Decode with EBCDIC CP037
copybook decode customer.cpy data.bin \
  --format fixed \
  --codepage cp037 \
  --output data.jsonl

# Decode RDW format with error tolerance
copybook decode customer.cpy data.bin \
  --format rdw \
  --max-errors 100 \
  --output data.jsonl

# Decode with metadata and raw capture
copybook decode customer.cpy data.bin \
  --format fixed \
  --emit-meta \
  --emit-raw record \
  --output data.jsonl

# Parallel processing
copybook decode customer.cpy large-data.bin \
  --format fixed \
  --threads 8 \
  --output data.jsonl

# Decode with zoned encoding preservation
copybook decode financial.cpy mainframe-data.bin \
  --format fixed \
  --codepage cp037 \
  --preserve-zoned-encoding \
  --output preserved.jsonl

# Decode with preferred encoding fallback
copybook decode legacy.cpy mixed-data.bin \
  --format fixed \
  --preferred-zoned-encoding ebcdic \
  --output detected.jsonl

# Decode only selected fields
copybook decode customer.cpy data.bin \
  --format fixed \
  --select "CUSTOMER-ID,BALANCE" \
  --output selected.jsonl

# Decode from a reviewed interpretation profile (no --format needed)
copybook decode --profile customer.toml customer.cpy data.bin \
  --output data.jsonl
```

### encode
Convert JSONL data to binary using copybook schema.

```
copybook encode <COPYBOOK> <JSONL> [OPTIONS]
```

**Arguments:**
- `<COPYBOOK>` - Path to COBOL copybook file
- `<JSONL>` - Path to JSONL input file

**Options:**

**Output:**
- `-o, --output <FILE>` - Output binary file (required; use `-` for stdout)
- `--profile <FILE>` - Reviewed interpretation profile (TOML); supplies framing, codepage, dialect, and error budget (see Interpretation Profiles)
- `--format <FORMAT>` - Record format: fixed, rdw, vb, text (required unless `--profile` supplies framing). `text` emits one LF/CRLF-terminated line per record (see `--text-terminator`)
- `--select <FIELD[,FIELD...]>` - Validate only specific fields during encoding (comma-separated or repeated); ODO counters and parent groups are included automatically

**Character Encoding:**
- `--codepage <CP>` - Character encoding: cp037, cp273, cp500, cp1047, cp1140, ascii (default: cp037)

**Encoding Options:**
- `--use-raw` - Replay `raw_b64` (or legacy `__raw_b64`). For RDW output with
  `raw_capture: "record+rdw"`, matching `fields` replay the exact frame. Changed
  fields rebuild the payload and length while retaining reserved bytes. Other
  whole-record captures take precedence over field edits. Omit `--use-raw` to
  encode from fields alone.
- `--bwz-encode` - Encode zero values as spaces for BLANK WHEN ZERO fields
- `--coerce-numbers` - Coerce non-string JSON numbers to strings before encoding
- `--text-terminator <TERM>` - Line terminator under `--format text`: lf, crlf (default: lf)

**Zoned Decimal Encoding (Experimental):**
- `--zoned-encoding-override <FORMAT>` - Override zoned decimal format: ascii, ebcdic (default: respect preserved formats)

**Floating Point:**
- `--float-format <FORMAT>` - COMP-1/COMP-2 binary format: ieee-be, ibm-hex (default: ieee-be)

**Error Handling:**
- `--fail-fast` - Stop on the first record that fails to encode (default)
- `--no-fail-fast` - Encode the remaining records and list the failures at the end
- `--strict` - Enable strict mode validation (default: false for lenient mode)
- `--max-errors <N>` - With `--no-fail-fast`, stop on the Nth failed record. Zero stops on the first.

**Parsing Options:**
- `--strict-comments` - Disable inline comments (*>) - enforce COBOL-85 compatibility
- `--dialect <MODE>` - Dialect mode: n (normative), 0 (zero-tolerant), 1 (one-tolerant) (default: n)

**Performance:**
- `--threads <N>` - Number of worker threads (default: 1)

**Examples:**
```bash
# Basic encode
copybook encode customer.cpy data.jsonl \
  --format fixed \
  --output data.bin

# Encode with raw byte preservation
copybook encode customer.cpy data.jsonl \
  --format rdw \
  --use-raw \
  --output data.bin

# Encode with BLANK WHEN ZERO policy
copybook encode customer.cpy data.jsonl \
  --format fixed \
  --bwz-encode \
  --output data.bin

# Encode with zoned encoding override
copybook encode financial.cpy data.jsonl \
  --format fixed \
  --zoned-encoding-override ascii \
  --output ascii-zones.bin

# Encode respecting preserved formats (default behavior)
copybook encode financial.cpy preserved.jsonl \
  --format fixed \
  --output roundtrip.bin

# Encode from a reviewed interpretation profile (no --format/--codepage needed)
copybook encode --profile customer.toml customer.cpy data.jsonl \
  --output data.bin
```

### verify
Verify data integrity and schema compliance.

```
copybook verify <COPYBOOK> <DATA> [OPTIONS]
```

**Arguments:**
- `<COPYBOOK>` - Path to COBOL copybook file
- `<DATA>` - Path to binary data file

**Options:**
- `--profile <FILE>` - Reviewed interpretation profile (TOML); supplies framing, codepage, dialect, and error budget (see Interpretation Profiles)
- `--format <FORMAT>` - Record format: fixed, rdw, vb, text (required unless `--profile` supplies framing)
- `--codepage <CP>` - Character encoding (default: cp037)
- `--strict` - Enable strict mode validation
- `--strict-comments` - Disable inline comments (*>) - enforce COBOL-85 compatibility (affects copybook parsing only, not data validation)
- `--dialect <MODE>` - Dialect mode: n (normative), 0 (zero-tolerant), 1 (one-tolerant) (default: n)
- `--report <FILE>` - Output verification report (JSON format)
- `--max-errors <N>` - Keep at most N error examples in the report (default 10). Verification continues counting failures.
- `--sample <N>` - Number of sample records to include in report (default: 5)
- `--select <FIELD[,FIELD...]>` - Validate only specific fields (comma-separated or repeated); ODO counters and parent groups are included automatically

**Examples:**
```bash
# Basic verification
copybook verify customer.cpy data.bin --format fixed --codepage cp037

# Generate detailed report
copybook verify customer.cpy data.bin \
  --format fixed \
  --codepage cp037 \
  --report verification-report.json
# Exit codes: 0 = ok, 3 = per-record validation/parse/schema/framing errors recorded, 4 = unable to start/unreadable input, 5 = internal
# Report schema: docs/VERIFY_REPORT.schema.json

# Validate only selected fields
copybook verify customer.cpy data.bin --format fixed --select "CUSTOMER-ID,BALANCE"
```

### support
Display the COBOL support matrix or check feature compatibility.

```
copybook support [OPTIONS]
```

**Options:**
- `--format <FORMAT>` - Output format: table, json (default: table)
- `--check <FEATURE_ID>` - Check support for a specific feature ID, e.g. `level-88`, `occurs-depending`, `edited-pic` (exit 0 only if supported)
- `--status <FILTER>` - Filter by support status: supported, partial, planned, not-planned
- `--with-governance` - Include governance and feature-flag linkage metadata
- `--advise <COPYBOOK>` - Advisory diagnostic for a copybook under the evaluated options (stable contract `1.0`; exit 0 only if the verdict is `supported`, exit 3 otherwise)
- `--record-format <FORMAT>` - Record format under evaluation for `--advise`: fixed, rdw, vb (default: fixed)
- `--codepage <CP>` - Character encoding under evaluation for `--advise` (default: cp037)
- `--dialect <N|0|1>` - Dialect lever under evaluation for `--advise` (default: normative)

Advisory output groups fields by scenario before applying the 64-scenario
limit. Each row can show up to eight evidence references, including field
locations. The JSON field `truncation.evidence_dropped` counts omitted
references. Repeated fields alone cannot weaken a verdict.

The COMP-3 limit is 18 digits including fractional digits. A wider field
returns `rejected` with `CBKD401_COMP3_INVALID_NIBBLE`. Under VB, constructs
whose evidence covers only fixed or RDW records return `unknown`.
For fixed and RDW records, `struct.field.binary_int` covers big-endian
COMP/BINARY fields with or without an implied decimal point.

**Examples:**
```bash
# Show the full support matrix
copybook support

# Support matrix as JSON
copybook support --format json

# Check a specific feature
copybook support --check level-88

# Show only supported features with governance metadata
copybook support --status supported --with-governance

# Advisory diagnostic for a copybook (human output)
copybook support --advise customer.cpy --record-format rdw --codepage cp037

# Advisory diagnostic as versioned JSON (automation reads schema_version, never prose)
copybook support --advise customer.cpy --format json
```

### determinism
Validate determinism of encode/decode operations (byte-identical output across runs).

```
copybook determinism <MODE> <COPYBOOK> <INPUT> [OPTIONS]
```

**Modes:**
- `decode <COPYBOOK> <DATA>` - Check decode determinism (binary -> JSON)
- `encode <COPYBOOK> <JSON>` - Check encode determinism (JSON -> binary; first line is used)
- `round-trip <COPYBOOK> <DATA>` - Check full round-trip determinism (binary -> JSON -> binary -> JSON)

**Options (shared by all modes):**
- `--profile <FILE>` - Reviewed interpretation profile (TOML); supplies framing, codepage, dialect, and decode/encode policy (see Interpretation Profiles). A flag that disagrees with the profile is a contradiction (exit 3)
- `--format <FORMAT>` - Record format: fixed, rdw, vb, text (required unless `--profile` supplies framing)
- `--codepage <CP>` - Character encoding (default: cp037)
- `--json-number <MODE>` - JSON number format: lossless, native (default: lossless)
- `--emit-meta` - Include metadata in JSON output (direct presentation-only flag, never from a profile)
- `--output <FORMAT>` - Output rendering: human, json (default: human)
- `--max-diffs <N>` - Maximum number of byte diffs to report

**Report identity:** every run names its comparison kind (`decode`, `encode`, `round-trip`), the profile identity (`sha256:<fingerprint>` of the bound profile, or explicit `direct` when no profile was given), and the BLAKE3 hash of the compared input bytes, followed by the verdict, the output hashes, and any byte diffs. The comparison enforces the bound profile's execution policy exactly as the operating commands do: a fixed layout over the reviewed record bound, an over-cap encoded payload, and a non-zero-reserved RDW record under a strict reserved policy fail with the same identities (`CBKF226_RECORD_BOUND_EXCEEDED`, `CBKR211_RDW_RESERVED_NONZERO`) instead of reporting a verdict. The report then states its limitations explicitly: no resolved manifest is emitted for determinism comparisons; the single-record comparison performs no worker scheduling, so worker count cannot change ordering or verdict; VB block structure and per-record bounds stay with the operating decode path; `round-trip` is internal self-consistency, not an independent external oracle.

**JSON envelope (`--output json`):** `profile` is either `{"kind":"profile","fingerprint":"..."}` or `{"kind":"direct"}`. The full envelope is `{"comparison": ..., "profile": ..., "input_hash": ..., "limitations": [...], "result": {"mode": ..., "round1_hash": ..., "round2_hash": ..., "is_deterministic": ..., "byte_differences": ...}}`; `byte_differences` is omitted on deterministic passes.

**Exit codes:** 0 = deterministic (hashes match), 2 = non-deterministic (drift detected), 3 = codec/usage/profile error, 4 = record-format rejection: a reviewed bound or strict reserved policy fails with the same identity (`CBKF226_RECORD_BOUND_EXCEEDED`, `CBKR211_RDW_RESERVED_NONZERO`) and exit code as `decode`/`encode` under the same profile.

**Examples:**
```bash
# Check decode determinism
copybook determinism decode customer.cpy data.bin --format fixed

# Check decode determinism under a reviewed profile
copybook determinism decode --profile customer.toml customer.cpy data.bin

# Check round-trip determinism with JSON output for CI
copybook determinism round-trip customer.cpy data.bin --output json
```

### explain
Explain one stable error code: what it means, which diagnostic context it carries, and how to fix it. Content is generated from `docs/reference/ERROR_CODES.md`, so explanations never drift from the documented taxonomy.

Occurrence mode (`--copybook` plus `--input`) re-runs decoding to the failing record and reports the strongest real context available: record index, physical file offset, field path, field byte range, and representation. Anything unknown stays unknown. The re-run uses a fixed decode profile (single-threaded, native JSON numbers unlike `decode`'s lossless default, no filler/meta/raw capture, unmappable bytes are errors); codepage, framing, strictness, and dialect follow the flags. When the `[CODE]` filter matches nothing but other failures were seen, the output names the identities that were seen so the command can be retried without the filter.

```
copybook explain <CODE> [--format text|json]
copybook explain [CODE] --copybook <CPY> --input <DATA> --record-format <fixed|rdw|vb> [--record N] [...]
```

**Arguments:**
- `<CODE>` - Stable error identity: full (`CBKE501_JSON_TYPE_MISMATCH`) or short (`CBKE501`), case-insensitive. In occurrence mode it filters to that identity.

**Options:**
- `--format <FORMAT>` - Output rendering: text, json (default: text)
- `--copybook <CPY>` - Copybook file path (occurrence mode)
- `--input <DATA>` - Input data file path (occurrence mode)
- `--record <N>` - 1-based record to explain (occurrence mode; default: first failure)
- `--record-format <FORMAT>` - Record framing, explicit with no auto-detection (occurrence mode; required with files)
- `--codepage <CP>` - Character encoding (occurrence mode; default: cp037)
- `--strict`, `--strict-comments`, `--dialect` - Same decode-side policy as `decode` (occurrence mode)
- `--byte-evidence` - Include a bounded hex byte window around the failure in occurrence text/JSON (opt-in; full record payloads are never emitted). Default occurrence JSON still carries redaction posture, attempted interpretation, and evidence limitations.

**Exit codes:** 0 = explained (or the target record is clean), 3 = unknown identity, missing `--record-format`, record out of range, or no matching failure inside the scan scope.

**Examples:**
```bash
# What does this decode failure mean?
copybook explain CBKE501_JSON_TYPE_MISMATCH

# Machine-readable explanation for tooling
copybook explain cbkd411 --format json

# Why did record 1 fail here? (hint printed by decode/verify failures)
copybook explain CBKD401 --copybook customer.cpy --input data.bin --record-format fixed
```

### compat
Compare two copybooks (base vs head) and fail CI on breaking changes. Both sides are evaluated under identical options, so a reported change is always a copybook change, never an option skew. Two dimensions are judged: scenario assessments (what newly passes or fails) and the resolved record layout (added, removed, or moved/resized/retyped fields plus record-length drift). A layout break fails under every `--fail-on` policy; either side failing to resolve is inconclusive, never compatible.

```
copybook compat <BASE> <HEAD> [OPTIONS]
```

**Arguments:**
- `<BASE>` - Base (old) copybook file path
- `<HEAD>` - Head (new) copybook file path

**Options:**
- `--record-format <FORMAT>` - Record format under evaluation for both sides: fixed, rdw (default: fixed)
- `--codepage <CP>` - Character encoding under evaluation for both sides (default: cp037)
- `--dialect <MODE>` - Dialect lever under evaluation for both sides: n, 0, 1
- `--fail-on <LEVEL>` - Which changes fail: breaking (new refusals: Rejected, Invalid, ToolFailure), any (any worsening, including new limits, beta, or unknown) (default: breaking)
- `--format <FORMAT>` - Output rendering: table, json (default: table). JSON uses the pretty-printed `compat/2` envelope with a finding taxonomy (`breaking`, `semantic`, `risky`, `blocked`, `cosmetic`, `additive`) in `findings`, per-scenario severity ranks in `changes`, Level-88/RENAMES coverage notes in `layout_limitations` (not duplicated as findings), and byte-stable key ordering.

**Exit codes:** 0 = compatible under the `--fail-on` policy; **2** = inconclusive (the base copybook does not analyze cleanly or layout cannot be compared on both sides)—this is a **breaking change** from earlier previews that lumped inconclusive with incompatible (exit 3); 3 = incompatible under the `--fail-on` policy; 4 = tool/IO failure (unreadable copybook path). Usage and flag errors remain exit 3 (`CBKE`).

With `--fail-on any`, adding a limited, beta or unknown scenario counts as a
regression. Removing a scenario alone does not. The JSON fields `base_lrecl`
and `head_lrecl` show the compared record lengths in bytes, or `null` when
the comparison cannot establish a length.

**Examples:**
```bash
# Gate a copybook change in CI (breaking refusals fail the build)
copybook compat main.cpy feature.cpy

# Strictest policy with machine-readable output
copybook compat main.cpy feature.cpy --fail-on any --format json
```

### doctor
Diagnose a copybook and data file the way a frustrated operator would: parse, record length, framing fit, codepage fit, and a trial decode of the first records. Every failure names its stable error identity with a fix and the exact next command to run. Probes state their confidence and evidence; a guess is never certainty.

```
copybook doctor <COPYBOOK> [INPUT] [OPTIONS]
```

**Arguments:**
- `<COPYBOOK>` - Path to COBOL copybook file
- `[INPUT]` - Path to data file (omit for copybook-only diagnosis)

**Options:**
- `--format <FORMAT>` - Record format: fixed, rdw, vb, text (omit to probe all four framings; an ambiguous probe stays inconclusive instead of guessing)
- `--codepage <CP>` - Character encoding: ascii, cp037, cp273, cp500, cp1047, cp1140 (omit to probe)
- `--sample <N>` - Trial-decode this many leading records, 0 skips trial decode (default: 3)
- `--json` - Emit a machine-readable JSON report
- `--strict-comments` - Disable inline comments (*>) - enforce COBOL-85 compatibility
- `--dialect <MODE>` - Dialect mode: n (normative), 0 (zero-tolerant), 1 (one-tolerant)
- `--emit-profile <PROFILE>` - Draft an interpretation profile from a healthy diagnosis and write it to this path. Keys the probes established are marked `PINNED`; defaults and leading candidates are marked `REVIEW` for the operator to decide. Nothing is emitted when the diagnosis has failures.
- `--overwrite-profile` - Permit replacing an existing profile. The command follows symlinks and replaces only the chosen target. Other hard links retain their original contents.

**Exit codes:** 0 = healthy (warnings do not fail), 2/3/4/5 = worst failure mapped to its taxonomy family.

**Examples:**
```bash
# What is wrong with my extract?
copybook doctor customer.cpy data.bin

# Copybook-only check, machine-readable full diagnosis
copybook doctor customer.cpy --json

# Draft a profile from a healthy diagnosis, then review and reuse it
copybook doctor customer.cpy data.bin --format fixed --codepage cp037 --emit-profile customer.toml
copybook decode customer.cpy data.bin --profile customer.toml --output out.jsonl
```

### audit
Enterprise audit system for regulatory compliance (SOX, HIPAA, GDPR, PCI DSS), performance auditing, security monitoring, and data lineage tracking.

The `audit` subcommand requires the non-default `audit` Cargo feature
(`cargo build -p copybook-cli --features audit`). The [stability registry](stability/surface-registry.json)
classifies this CLI feature as `internal-dev-only`. Enabling `audit_system`
at runtime cannot add the subcommand to a default build.

```
copybook audit <SUBCOMMAND> [OPTIONS]
```

**Subcommands:**
- `report` - Generate comprehensive audit reports
- `validate` - Validate compliance against regulatory frameworks
- `lineage` - Analyze data lineage and transformation impact
- `performance` - Audit decode performance (synthetic data when no data file is given)
- `security` - Scan for security findings
- `health` - Report on an audit trail, an audit log, or both. Supply at least
  one path. The trail path is positional (`[AUDIT_TRAIL]`). Pass the log path
  with `--audit-log <AUDIT_LOG>`.

**Exit codes:** 0 = success, 3 = usage/validation refusal (including a non-JSON
`report --format` and `health` without a trail or log), 2/4/5 = data,
framing/I-O, or internal failures.

**Examples:**
```bash
copybook audit validate --compliance sox,gdpr schema.cpy -o validate.json
copybook audit report --include-performance schema.cpy data.bin -o report.json
copybook audit lineage source.cpy --source-system mainframe -o lineage.json
copybook audit health trail.jsonl -o trail-health.json
copybook audit health --audit-log log.jsonl -o log-health.json
```

## Global Options

These options are defined at the top level and must be placed **before** the subcommand (e.g. `copybook -v decode ...`):

- `-h, --help` - Show help information
- `-V, --version` - Show version information
- `-v, --verbose` - Enable verbose logging
- `--strict-policy` - Enforce policy checks. Precedence: `--strict-policy` > `--no-strict-policy` > `COPYBOOK_STRICT_POLICY`
- `--no-strict-policy` - Disable strict checks for this run, even if `COPYBOOK_STRICT_POLICY=1`

**Feature Flags:**
- `--enable-features <FEATURE[,FEATURE...]>` - Enable specific feature flags (comma-separated)
- `--disable-features <FEATURE[,FEATURE...]>` - Disable specific feature flags (takes precedence over `--enable-features` and environment variables)
- `--enable-category <CATEGORY>` - Enable all features in a category: experimental, enterprise, performance, debug, testing
- `--disable-category <CATEGORY>` - Disable all features in a category
- `--feature-flags-config <PATH>` - Load feature flags from a TOML or JSON configuration file
- `--list-features` - List all available feature flags and their status, then exit

**Metrics (only when built with the non-default `metrics` cargo feature):**
- `--metrics-listen <ADDR>` - Expose Prometheus metrics at this address (e.g. `0.0.0.0:9300`)
- `--metrics-grace-ms <MS>` - Delay after run completion so scrapes can observe final metrics (default: 0)

## Feature Flags Configuration File

Feature flags can be loaded from a configuration file with `--feature-flags-config <PATH>`. The file can be in TOML or JSON format:

```toml
# feature-flags.toml
[feature_flags]
enabled = ["renames_r4_r6", "verbose_logging"]
disabled = ["lru_cache"]
```

```json
{
  "feature_flags": {
    "enabled": ["renames_r4_r6", "verbose_logging"],
    "disabled": ["lru_cache"]
  }
}
```

CLI flags (`--enable-features`, `--disable-features`, `--enable-category`, `--disable-category`) are applied on top of the config file. Use `copybook --list-features` to see all available flags and their current status.

## Dialect Lever

The dialect lever controls how `min_count` is interpreted for `OCCURS DEPENDING ON` (ODO) arrays. Different COBOL dialects have different requirements for the minimum bound in ODO declarations.

### Dialect Modes

| Mode | Flag | Description | Behavior |
|------|------|-------------|----------|
| **Normative** (default) | `--dialect n` | Strict enforcement | `min_count` is enforced as declared |
| **Zero-Tolerant** | `--dialect 0` | IBM Enterprise mode | `min_count` is ignored (always treated as 0) |
| **One-Tolerant** | `--dialect 1` | Micro Focus mode | `min_count` is clamped to 1 (min ≥ 1) |

### When to Use

- **Normative (`n`)**: Default behavior, suitable for most use cases
- **Zero-Tolerant (`0`)**: For IBM Enterprise COBOL copybooks where `min_count` should always be 0
- **One-Tolerant (`1`)**: For Micro Focus COBOL copybooks where minimum count is always at least 1

### Configuration

**CLI Flag** (highest precedence):
```bash
copybook decode schema.cpy data.bin --dialect 0 --format fixed --output data.jsonl
```

**Environment Variable**:
```bash
export COPYBOOK_DIALECT=0
copybook decode schema.cpy data.bin --format fixed --output data.jsonl
```

**Precedence Order**:
1. CLI `--dialect` flag (highest priority)
2. `COPYBOOK_DIALECT` environment variable
3. Default value (`n` - Normative)

### Examples

```bash
# Use normative dialect (default)
copybook parse schema.cpy --dialect n

# Use zero-tolerant dialect for IBM Enterprise COBOL
copybook decode schema.cpy data.bin --format fixed --codepage cp037 --dialect 0 --output data.jsonl

# Use one-tolerant dialect for Micro Focus COBOL
copybook encode schema.cpy data.jsonl --output output.bin --format fixed --dialect 1

# Environment variable override
export COPYBOOK_DIALECT=0
copybook verify schema.cpy data.bin --format fixed

# CLI flag takes precedence over environment variable
export COPYBOOK_DIALECT=0
copybook decode schema.cpy data.bin --format fixed --dialect 1 --output data.jsonl  # Uses one-tolerant
```

### COBOL Copybook Impact

```cobol
      * Example: ODO array with min_count > 0
       01  RECORD.
           05  COUNTER      PIC 9(3).
           05  ITEMS        OCCURS 1 TO 10 DEPENDING ON COUNTER
                            PIC X(10).
```

**Behavior by Dialect**:
- `--dialect n`: `min_count=1` enforced (counter must be ≥ 1)
- `--dialect 0`: `min_count` ignored (counter can be 0-10)
- `--dialect 1`: `min_count=1` enforced (counter must be ≥ 1)

```cobol
      * Example: ODO array with min_count = 0
       01  RECORD.
           05  COUNTER      PIC 9(3).
           05  ITEMS        OCCURS 0 TO 10 DEPENDING ON COUNTER
                            PIC X(10).
```

**Behavior by Dialect**:
- `--dialect n`: `min_count=0` allowed (counter can be 0-10)
- `--dialect 0`: `min_count=0` allowed (counter can be 0-10)
- `--dialect 1`: `min_count` raised to 1 (counter must be ≥ 1)

### Available on All Commands

The `--dialect` flag is supported on all copybook-processing commands:
- `parse`
- `inspect`
- `decode`
- `encode`
- `verify`

## Interpretation Profiles

`decode`, `encode`, `verify`, and `determinism` accept `--profile <FILE>`,
a reviewed TOML document that records what a copybook and its bytes mean:
framing, codepage, dialect, decode/encode policy, and error budget. The
machine-checkable wire contract is
`schemas/interpretation-profile.json` (beta; the
`copybook_codec::options::profile::InterpretationProfile` type is
authoritative). The profile is the reviewed intent; command
flags are the per-run overrides. Exactly one value wins per field:

1. Explicit command flag (strongest)
2. Reviewed profile
3. Ambient environment (`COPYBOOK_DIALECT` only)
4. Product default

A flag that disagrees with the profile is a contradiction, not a
precedence decision: the run stops with exit code 3 and subcode `402`,
naming the profile key and both values. An invalid profile is also exit 3
(subcode `403`); an unreadable profile path is exit 3 with the distinct
subcode `405`, and a set-but-unknown `COPYBOOK_DIALECT` value is exit 3
with subcode `406` — the environment is only consulted (and only rejected)
when neither the flag nor the profile supplies the value. A flag equal to
the profile value agrees and the run proceeds. `--strict` and `--fail-fast`
are orthogonal to the profile and pass through unchanged (there is no
profile counterpart yet).

Profile keys and their flag equivalents:

| Profile key | Flag | Default without profile |
| --- | --- | --- |
| `framing.kind` (`fixed`, `rdw`, `vb`, `text`) | `--format` | none (`--format` required) |
| `representation.codepage` | `--codepage` | `cp037` |
| `decode.unmappable` | `--on-decode-unmappable` | `error` |
| `decode.json_numbers` (`decode` only) | `--json-number` | `lossless` |
| `source.dialect` | `--dialect` | `n` (normative) |
| `limits.maximum_errors` | `--max-errors` | unlimited for lenient decode and `encode --no-fail-fast`, 10 report examples for verify |
| `limits.maximum_record_length` | none | uncapped without a profile; every profile states its bound explicitly (`32760` is the `doctor --emit-profile` draft starting point, the RDW architectural maximum, not a claim about fixed layouts) |

`limits.maximum_errors` and `--max-errors` count failed records in input order.
Strict mode and fail-fast always stop on the first failure. A run stopped at
the limit leaves the destination file untouched. Stdout can contain the
successful records before that point. For `verify` this limit controls only
how many examples the report stores.

`framing.reserved_bytes = "strict"` fails non-zero RDW/BDW reserved bytes
(`CBKR211_RDW_RESERVED_NONZERO` / `CBKF225_BDW_RESERVED_NONZERO`) without
enabling full `--strict` record handling. `"lenient"` keeps the current
warn-and-continue behavior. `limits.maximum_record_length` is enforced
on decode/verify read paths: a fixed layout above the cap fails before
input is consumed and an over-cap RDW/VB record fails with
`CBKF226_RECORD_BOUND_EXCEEDED`, and on encode paths: a fixed layout
above the cap fails before input is consumed and an over-cap produced
or replayed payload fails with the same code.

`encode` consumes exactly five profile intents: `source.dialect`,
`framing.kind`, `representation.codepage`, `encode.unmappable`, and `limits.*` (both bounds enforced:
a fixed layout above the cap fails before input is consumed and an
over-cap produced or replayed payload fails with
`CBKF226_RECORD_BOUND_EXCEEDED`). Everything else is direct-only:
`decode.unmappable` and `decode.json_numbers` are ignored by `encode`
(no Encode decision is inferred from a decode-named field), and
`--use-raw`, `--bwz-encode`, `--strict`, `--coerce-numbers`,
`--zoned-encoding-override`, `--float-format`, `--threads`, `--select`,
and the fail-fast/continue policy have no profile counterpart (the
profile supplies only the `maximum_errors` budget). Schema version 1
spelled the shared codepage `[decode].codepage`; version 2 reads only
`[representation].codepage` and fails the old spelling closed, while
version 1 documents still parse by deterministic migration (see
`schemas/interpretation-profile.json`). `framing.reserved_bytes` has no effect on canonical
emission (writers emit zero reserved bytes) and does not govern
`--use-raw` replay of stored `record+rdw` bytes, which is direct-only.

```toml
schema_version = 2
[source]
dialect = "normative"
[framing]
kind = "fixed"
reserved_bytes = "lenient"
[representation]
codepage = "cp037"
[decode]
unmappable = "error"
json_numbers = "lossless"
[encode]
unmappable = "error"
[limits]
maximum_record_length = 32760
maximum_errors = 100
```

(`[encode].unmappable` is enforced on the string-to-bytes path:
`error` fails the record naming the character, `replace` writes `?`,
`skip` drops the character. `ASCII` targets stay transparent
pass-through under every policy.)

```bash
# Decode entirely from reviewed intent (no --format needed)
copybook decode --profile customer.toml customer.cpy extract.dat -o extract.jsonl

# Verify against the same reviewed intent
copybook verify --profile customer.toml customer.cpy extract.dat
```

## Environment Variables

- `COPYBOOK_DIALECT` - Set default dialect mode (n, 0, or 1); overridden by the `--dialect` flag
- `COPYBOOK_STRICT_POLICY` - Enforce policy checks (`1`, `true`, `yes`, or `on`); overridden by `--strict-policy`/`--no-strict-policy`
- `COPYBOOK_FF_<FEATURE>` - Enable a feature flag by name, e.g. `COPYBOOK_FF_SIGN_SEPARATE=1` (historical example: the `sign_separate` flag was removed in v0.6.0 and the variable is now ignored; see `FEATURE_FLAGS.md` for the current flag list)
- `RUST_LOG` - Tracing filter for log output (overrides the default `warn`, or `debug` with `-v/--verbose`)

## Validation Modes

### `--strict`
Enforces normative validation and hard failures.

- **ODO (OCCURS DEPENDING ON)**: Counter must exist, precede the array, and be in range. Violations → error.
- **REDEFINES**: Single unambiguous view may encode; ambiguity → error.
- **Edited PIC**: Supported for the documented E1/E2/E3 tokens, including Space (`B`) insertion. Sign-edit uses `+`/`-` or `CR`/`DB`; `S` inside an edited picture is rejected with `CBKP101`.
- **Fixed-form**: Column-7 continuation and sequence areas handled; tokens after the terminating `.` on the same line are ignored.

### Default (lenient)
Designed for exploration and ingestion of imperfect copybooks.

- **ODO** out-of-range: clamped with a warning in encoder paths; schema still loads.
- **REDEFINES** ambiguity: warn and refuse encoding, but schema loads.
- **Edited PIC**: Supported for the documented E1/E2/E3 tokens, including Space (`B`) insertion. Sign-edit uses `+`/`-` or `CR`/`DB`; `S` inside an edited picture is rejected with `CBKP101`.

## Comment Modes

### Default (allow inline comments)
Supports COBOL-2002 inline comments (`*>`) for modern copybooks.

- **Inline comments**: `*>` comments allowed anywhere on a line after column 7
- **End-of-line comments**: `*>` consumes the rest of the line
- **Backward compatible**: Still supports traditional full-line comments (`*` in column 7)

### `--strict-comments`
Enforces COBOL-85 compatibility by disabling inline comments.

- **Inline comments disabled**: `*>` treated as regular tokens, causing parse errors if used
- **COBOL-85 compatible**: Only traditional full-line comments (`*` in column 7) are supported
- **Legacy copybooks**: Use this flag for strict compliance with older COBOL standards
- **Library equivalent**: Maps to `ParseOptions::allow_inline_comments = false` when using the library API

### Examples
```bash
# Parse & inspect copybook (strict validation)
copybook inspect --strict path/to/schema.cpy

# Parse & inspect copybook (lenient default)
copybook inspect path/to/schema.cpy

# Parse copybook (strict validation)
copybook parse --strict path/to/schema.cpy

# Parse copybook (lenient default)
copybook parse path/to/schema.cpy

# Parse copybook with COBOL-85 comment compatibility
copybook parse --strict-comments path/to/legacy-schema.cpy

# Parse copybook with both strict validation and strict comments
copybook parse --strict --strict-comments path/to/legacy-schema.cpy

# Decode with strict comment mode for legacy copybooks
copybook decode legacy-schema.cpy data.bin --format fixed --strict-comments --output data.jsonl
```

## Exit Codes

| Code | Tag | Meaning |
|-----:|:---:|---------|
| 0 | OK | Success |
| 1 | CBK? | Unknown/unclassified failure (e.g. unknown `support --check` feature ID) |
| 2 | CBKD | Data quality failure |
| 3 | CBKE | Encode/validation failure (including structural parse/schema rejections) |
| 4 | CBKF | Unreadable input file (`CBKF001`), or record format/RDW failure (also `CBKR*` fixed-record and RDW framing errors) |
| 5 | CBKI | Internal orchestration error (including panics and otherwise unmapped errors) |

Some subcommands document additional command-specific semantics: `verify` records any per-record data/validation/framing error as exit 3, reserves 4 for an unreadable/startup failure, and 5 for internal errors; `determinism` reports 0 for deterministic, 2 for drift detected, and otherwise follows the same table.

## Character Encodings

### EBCDIC Code Pages

| Code Page | Description | Regions |
|-----------|-------------|---------|
| cp037 | US/Canada EBCDIC | North America |
| cp273 | Germany/Austria EBCDIC | Central Europe |
| cp500 | International EBCDIC | International |
| cp1047 | Open Systems EBCDIC | Unix/Linux mainframes |
| cp1140 | US/Canada Euro EBCDIC | North America with Euro |

### ASCII Mode
- `ascii` - Preserve UTF-8 text bytes and use ASCII overpunch. Invalid UTF-8
  in a field fails with `CBKC301_INVALID_EBCDIC_BYTE` by default. Choose
  `--on-decode-unmappable replace` to substitute U+FFFD or `skip` to omit
  malformed sequences.
- Uses ASCII overpunch sign table for zoned decimals
- No character conversion applied

### Binary Widths
Binary field sizes are determined by PIC digits: ≤4→16b, 5–9→32b, 10–18→64b

## Record Formats

### Fixed-Length Records
- Constant LRECL (Logical Record Length)
- Records stored back-to-back
- Length determined by copybook schema
- Use `--format fixed`

### Variable-Length Records (RDW)
- 4-byte Record Descriptor Word header
- Bytes 0-1: big-endian data length (excluding RDW)
- Bytes 2-3: reserved (should be 0x0000)
- Use `--format rdw`

### Line-Delimited Text Records
- One fixed-width payload per LF/CRLF-terminated line
- Terminators are framing: excluded from payloads and raw capture
- Final line may omit its terminator; short/long lines fail with `CBKR101`
- Use `--format text` (encode terminator: `--text-terminator lf|crlf`)

### Multiple 01-Level Layouts
- A copybook declaring several 01-level records decodes as one concatenated
  layout: field offsets accumulate across 01s (`A-REC X(4)` + `B-REC 9(4)`
  reads 8-byte records with `B-FIELD` at bytes 4..8)
- `inspect` reports the concatenated width (`Fixed LRECL: 8 bytes`)
- No per-record layout selection exists: every record decodes under the one
  concatenated layout, and no discriminator chooses between 01s
- Divergence note: JRecord strides by the first 01 and overlays every field
  at offset 0; copybook-rs concatenates instead. Neither side selects per
  record (evidenced in `docs/evidence/differential-breadth/README.md`, lane 5)

## JSON Output Format

### Field Ordering
- Fields output in schema order (pre-order traversal)
- Groups before children, declaration order within groups
- REDEFINES: scalar views in declaration order; nested scalar-target groups without `OCCURS`
  flatten children in the immediate enclosing map at the group's declaration position and retain
  a named view after the enclosing sibling scan. A level-01 redefining group is flattened without
  a named wrapper. Any fixed-`OCCURS` group view is emitted through the array path as a named array;
  group-over-group views without `OCCURS` are omitted when the original group
  is complete. A projection that drops or trims the original group exposes
  the selected view.

### Numeric Representation

**Lossless Mode (default):**
- Packed/zoned decimals as strings with fixed scale
- Binary integers and scaled binary decimals as strings
- Finite COMP-1 and COMP-2 values as JSON numbers, non-finite values as `null`

**Native Mode:**
- Integers with magnitude above 2^53 remain strings. Decimal values that
  exceed this range or fail the decimal round-trip check also remain strings.
- Native numbers can lose trailing zeros. Use lossless mode when re-encoding
  a fixed-scale picture.

### Special Fields

**Envelope (always present):**
- `schema` - JSONL schema version (currently `copybook.v1`)
- `record_index` - One-based record number in the decoded stream (the first record is `1`)
- `codepage` - Code page identifier used for decoding
- `fields` - Object containing decoded field values

**Metadata (--emit-meta):**
- `schema_fingerprint` - Schema fingerprint (SHA-256)
- `offset` - Byte offset in file
- `length` - Record length in bytes

**Raw Bytes (--emit-raw):**
- `raw_b64` - Canonical base64-encoded raw record bytes (record/record+rdw modes); legacy `__raw_b64` is also emitted for backward compatibility
- `raw_capture` - Whole-record raw provenance: `record` for payload bytes or `record+rdw` for an RDW header plus payload
- `<FIELD>_raw_b64` - Base64 payload for individual fields (field mode); scalar `OCCURS` fields use an element-aligned array, group `OCCURS` child sidecars remain inside each element, and duplicate emitted names retain separate sidecar values
- To preserve RDW reserved bytes, capture `record+rdw` and replay with `--use-raw`
  under the same schema, codepage and float format.

**FILLER Fields (--emit-filler):**
- `_filler_<offset>` - FILLER field at an eight-digit, zero-padded byte offset
- Normally omitted from output
- Useful for debugging layout issues

## Performance Tuning

### Thread Count
- Default: 1 (set `--threads <N>` to parallelize)
- Increase for I/O-bound workloads
- Decrease if memory-constrained
- Output remains deterministic regardless of thread count

### Memory Usage
- Streaming architecture maintains bounded memory
- Typical usage: <256 MiB for multi-GB files
- Memory scales with thread count and record size

### Throughput Targets
- DISPLAY-heavy data: ≥80 MB/s
- COMP-3-heavy data: ≥40 MB/s
- Actual performance depends on hardware and data characteristics

The codec uses an optimized fast path for COMP-3 processing by default, providing enhanced performance with no behavior changes.

## Common Patterns

### ETL Pipeline Integration
```bash
# Extract mainframe data
copybook decode schema.cpy mainframe-data.bin \
  --format fixed \
  --codepage cp037 \
  --emit-meta \
  --threads 8 \
  --output extracted.jsonl

# Edit the authoritative fields object and keep one JSON record per line.
# Use the field name and group path emitted by your schema.
jq -c '.fields["CUSTOMER-NAME"] |= ascii_upcase' extracted.jsonl > transformed.jsonl

# Load back to mainframe format
copybook encode schema.cpy transformed.jsonl \
  --format fixed \
  --codepage cp037 \
  --output mainframe-data-new.bin
```

### Data Quality Validation
```bash
# Strict validation
copybook decode schema.cpy data.bin \
  --format fixed \
  --strict \
  --output /dev/null

# Lenient with error reporting (note: -v/--verbose is a global flag
# and goes before the subcommand)
copybook -v decode schema.cpy data.bin \
  --format fixed \
  --max-errors 1000 \
  --output validated.jsonl 2> errors.log
```

### Round-Trip Testing
```bash
# Decode with raw capture
copybook decode schema.cpy original.bin \
  --format fixed \
  --emit-raw record \
  --output data.jsonl

# Encode with raw preservation
copybook encode schema.cpy data.jsonl \
  --format fixed \
  --use-raw \
  --output roundtrip.bin

# Verify identical
diff original.bin roundtrip.bin
```

## Troubleshooting

### Common Issues

**"No such file or directory"**
- Check file paths are correct
- Ensure files are readable
- Use absolute paths if needed

**"Invalid record format"**
- Specify `--format fixed` or `--format rdw`
- Check data file format matches expectation

**"Unsupported COBOL feature"**
- See [ERROR_CODES.md](reference/ERROR_CODES.md) for details
- Modify copybook to use supported features

**"Character encoding errors"**
- Verify correct `--codepage` setting
- Use `--on-decode-unmappable replace` for tolerance
- Check for binary data in text fields

### Getting Help

1. Use `copybook <command> --help` for command-specific help
2. Check error codes in [ERROR_CODES.md](reference/ERROR_CODES.md)
3. Use `-v/--verbose` (before the subcommand) for detailed diagnostics
4. Test with small data samples first
5. Refer to examples in [README.md](../README.md)
## License

Licensed under **AGPL-3.0-or-later**. See [LICENSE](../LICENSE).
