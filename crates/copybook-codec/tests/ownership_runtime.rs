// SPDX-License-Identifier: AGPL-3.0-or-later
//! Regressions for layout ownership, manifest facts, determinism framing, and
//! worker-pool failure handling. Expected offsets are counted by hand from the
//! copybook clauses; expected bytes are literals.

#![allow(clippy::expect_used, clippy::unwrap_used)]

use copybook_codec::determinism::{
    check_decode_determinism, check_round_trip_determinism,
    check_round_trip_determinism_with_policy, compare_outputs,
};
use copybook_codec::options::resolve::{OptionSource, Resolved};
use copybook_codec::ownership::{
    MatchRole, OccurrencePresence, OdoCount, OwnershipError, OwnershipMatch, OwnershipReport,
    OwnershipState, RecordPresence, query_byte_owner, query_byte_owner_in_record,
    query_field_range, query_field_range_in_record,
};
use copybook_codec::resolved_manifest::{GenerateInputs, ManifestTool, ResolvedManifest};
use copybook_codec::runtime::{ScratchBuffers, SequenceRing, SequencedRecord, WorkerPool};
use copybook_codec::{
    Codepage, DecodeOptions, DeterminismMode, EncodeOptions, ExecutionPolicy, RecordFormat,
};
use copybook_core::dialect::Dialect;
use copybook_core::layout::resolve_layout;
use copybook_core::source_bundle::SourceBundle;
use copybook_core::{ErrorCode, parse_copybook};
use std::sync::mpsc;
use std::sync::{Arc, Mutex};
use std::time::Duration;

fn manifest_for(copybook: &str) -> ResolvedManifest {
    manifest_under(copybook, Dialect::Normative)
}

fn manifest_under(copybook: &str, dialect: Dialect) -> ResolvedManifest {
    let schema = parse_copybook(copybook).expect("copybook parses");
    manifest_from_schema(copybook, schema, dialect)
}

fn manifest_from_schema(
    copybook: &str,
    mut schema: copybook_core::Schema,
    dialect: Dialect,
) -> ResolvedManifest {
    let bundle = SourceBundle::single("REC", copybook.as_bytes()).expect("bundle builds");
    resolve_layout(&mut schema, dialect).expect("layout resolves");
    ResolvedManifest::generate(GenerateInputs {
        bundle: &bundle,
        profile: None,
        tool: ManifestTool {
            name: "copybook-test".to_owned(),
            version: "0.0.0".to_owned(),
        },
        encoding: Resolved {
            value: "ascii".to_owned(),
            source: OptionSource::Default,
        },
        dialect: Resolved {
            value: dialect,
            source: OptionSource::Default,
        },
        framing: Resolved {
            value: "fixed".to_owned(),
            source: OptionSource::Default,
        },
        record_bound: None,
        schema: &schema,
    })
    .expect("manifest generates")
}

fn primary(report: &OwnershipReport) -> &OwnershipMatch {
    report
        .matches
        .iter()
        .find(|item| item.role == MatchRole::Primary)
        .expect("one primary match")
}

fn spans(report: &OwnershipReport) -> Vec<(&str, u32, u32)> {
    let mut spans: Vec<_> = report
        .matches
        .iter()
        .map(|item| (item.path.as_str(), item.offset, item.end))
        .collect();
    spans.sort_unstable();
    spans
}

// ---------------------------------------------------------------------------
// B16: sibling FILLER groups share one path
// ---------------------------------------------------------------------------

/// CUST-ID 0..4, CUST-NM 4..8, AMT 8..13 (S9(9) COMP-3 = 5 bytes), QTY 13..17.
const SIBLING_FILLER_GROUPS: &str = r"
       01 REC.
          05 FILLER.
             10 CUST-ID PIC X(4).
             10 CUST-NM PIC X(4).
          05 FILLER.
             10 AMT PIC S9(9) COMP-3.
             10 QTY PIC 9(4).
";

#[test]
fn byte_owner_joins_children_to_their_own_filler_group() {
    let manifest = manifest_for(SIBLING_FILLER_GROUPS);
    let expected = [
        (0, "REC.FILLER.CUST-ID", 0, 4, (0, 8)),
        (7, "REC.FILLER.CUST-NM", 4, 8, (0, 8)),
        (8, "REC.FILLER.AMT", 8, 13, (8, 17)),
        (9, "REC.FILLER.AMT", 8, 13, (8, 17)),
        (16, "REC.FILLER.QTY", 13, 17, (8, 17)),
    ];
    for (byte, path, start, end, group) in expected {
        let report = query_byte_owner(&manifest, byte);
        assert_eq!(primary(&report).path, path, "byte {byte}");
        assert_eq!(
            spans(&report),
            vec![
                ("REC", 0, 17),
                ("REC.FILLER", group.0, group.1),
                (path, start, end),
            ],
            "byte {byte}"
        );
    }
}

#[test]
fn byte_owner_keeps_repeating_filler_groups_apart() {
    // First table: A 0..1, B 1..3, twice = 0..6. Second: C 6..10, twice = 6..14.
    let manifest = manifest_for(
        r"
       01 REC.
          05 FILLER OCCURS 2 TIMES.
             10 A PIC X(1).
             10 B PIC X(2).
          05 FILLER OCCURS 2 TIMES.
             10 C PIC X(4).
",
    );
    let report = query_byte_owner(&manifest, 11);
    let owner = primary(&report);
    assert_eq!(
        (owner.path.as_str(), owner.offset, owner.end),
        ("REC.FILLER.C", 10, 14)
    );
    assert_eq!(owner.occurrences.len(), 1);
    assert_eq!(owner.occurrences[0].index, 1);
    assert_eq!(report.matches.len(), 3, "{:?}", spans(&report));
}

#[test]
fn numeric_details_and_conditions_follow_the_field_not_the_path() {
    // F: X(2) 0..2 without numeric facts, then 9(3) at 2..5, then S9(5) COMP-3
    // at 5..8, all three at the path REC.FILLER.F.
    let manifest = manifest_for(
        r"
       01 REC.
          05 FILLER.
             10 F PIC X(2).
                88 IS-TEXT VALUE 'AB'.
          05 FILLER.
             10 F PIC 9(3).
                88 IS-ZONED VALUE 1.
          05 FILLER.
             10 F PIC S9(5) COMP-3.
",
    );
    let text = query_byte_owner(&manifest, 1);
    assert!(primary(&text).numeric.is_none());
    assert_eq!(primary(&text).conditions, ["REC.FILLER.F.IS-TEXT"]);

    let zoned = query_byte_owner(&manifest, 2);
    let numeric = primary(&zoned).numeric.as_ref().expect("zoned facts");
    assert_eq!(
        (numeric.digits, numeric.encoding.as_str(), numeric.signed),
        (3, "zoned", false)
    );
    assert_eq!(primary(&zoned).conditions, ["REC.FILLER.F.IS-ZONED"]);

    let packed = query_byte_owner(&manifest, 5);
    let numeric = primary(&packed).numeric.as_ref().expect("packed facts");
    assert_eq!(
        (numeric.digits, numeric.encoding.as_str(), numeric.signed),
        (5, "packed-decimal", true)
    );
    assert!(primary(&packed).conditions.is_empty());

    let condition = query_field_range(&manifest, "IS-ZONED").expect("condition answers");
    assert_eq!(primary(&condition).members, ["REC.FILLER.F"]);
    assert!(primary(&condition).conditions.is_empty());
}

/// STATUS-CD 0..2, BAL 2..8, STATUS-CD 8..10, BAL 10..16.
const DUPLICATE_PATHS: &str = r"
       01 REC.
          05 FILLER.
             10 STATUS-CD PIC X(2).
             10 BAL PIC 9(6).
          05 FILLER.
             10 STATUS-CD PIC X(2).
             10 BAL PIC 9(6).
";

#[test]
fn field_query_refuses_a_path_several_entries_share() {
    let manifest = manifest_for(DUPLICATE_PATHS);
    let record = RecordPresence {
        odo_counts: Vec::new(),
        record_len: 16,
    };
    for query in ["BAL", "bal", "REC.FILLER.BAL"] {
        for answer in [
            query_field_range(&manifest, query),
            query_field_range_in_record(&manifest, query, &record),
        ] {
            assert_eq!(
                answer.expect_err("shared path is ambiguous"),
                OwnershipError::AmbiguousField {
                    query: query.to_owned(),
                    candidates: vec![
                        "REC.FILLER.BAL [2..8]".to_owned(),
                        "REC.FILLER.BAL [10..16]".to_owned(),
                    ],
                }
            );
        }
    }
}

#[test]
fn record_queries_find_the_odo_table_inside_a_later_filler_group() {
    // KIND 0..1, N 1..2, T X(3) from 2, one to three times.
    let manifest = manifest_for(
        r"
       01 REC.
          05 FILLER.
             10 KIND PIC X(1).
          05 FILLER.
             10 N PIC 9(1).
             10 T PIC X(3) OCCURS 1 TO 3 TIMES DEPENDING ON N.
",
    );
    let record = RecordPresence {
        odo_counts: vec![OdoCount {
            table_path: "REC.FILLER.T".to_owned(),
            actual: 2,
        }],
        record_len: 8,
    };
    let report = query_byte_owner_in_record(&manifest, 6, &record).expect("byte answers");
    let owner = primary(&report);
    assert_eq!(
        (owner.path.as_str(), owner.offset, owner.end),
        ("REC.FILLER.T", 2, 8)
    );
    assert_eq!(owner.occurrences[0].index, 1);
    let odo = owner.odo.as_ref().expect("bounds joined");
    assert_eq!((odo.min_count, odo.max_count), (1, 3));
}

/// N 0..1, then T X(3) one to three times at 1..10 and another T X(3) two to
/// three times at 10..19, both at the path REC.FILLER.T.
fn twin_odo_manifest(dialect: Dialect) -> anyhow::Result<ResolvedManifest> {
    // The parser forbids new storage after an ODO. Exercise ambiguous paths
    // via the programmatic schema API, starting with two equal-width tables.
    let source = r"
       01 REC.
          05 N PIC 9(1).
          05 FILLER.
             10 T PIC X(3) OCCURS 3 TIMES.
          05 FILLER.
             10 T PIC X(3) OCCURS 2 TO 3 TIMES DEPENDING ON N.
";
    let mut schema = parse_copybook(source)?;
    let Some(table) = schema
        .fields
        .iter_mut()
        .flat_map(|record| &mut record.children)
        .flat_map(|group| &mut group.children)
        .find(|item| item.path == "REC.FILLER.T")
    else {
        anyhow::bail!("missing first table");
    };
    table.occurs = Some(copybook_core::Occurs::ODO {
        min: 1,
        max: 3,
        counter_path: "N".to_owned(),
    });
    Ok(manifest_from_schema(source, schema, dialect))
}

/// Path, minimum, maximum, and tail flag of every ODO row.
fn odo_rows(manifest: &ResolvedManifest) -> Vec<(&str, u32, u32, bool)> {
    manifest
        .odo_details
        .iter()
        .map(|row| (row.path.as_str(), row.min_count, row.max_count, row.is_tail))
        .collect()
}

#[test]
fn odo_tables_sharing_a_path_keep_their_own_bounds() -> anyhow::Result<()> {
    let manifest = twin_odo_manifest(Dialect::Normative)?;
    assert_eq!(
        odo_rows(&manifest),
        [("REC.FILLER.T", 1, 3, false), ("REC.FILLER.T", 2, 3, true)]
    );
    // Bytes 5 and 14 are both in the second occurrence of their table, which
    // only the second table's minimum of two guarantees.
    for (byte, start, end, min, presence) in [
        (5, 1, 10, 1, OccurrencePresence::Possible),
        (14, 10, 19, 2, OccurrencePresence::Guaranteed),
    ] {
        let report = query_byte_owner(&manifest, byte);
        let owner = primary(&report);
        assert_eq!(
            (owner.path.as_str(), owner.offset, owner.end),
            ("REC.FILLER.T", start, end),
            "byte {byte}"
        );
        let odo = owner.odo.as_ref().expect("bounds joined");
        assert_eq!((odo.min_count, odo.max_count), (min, 3), "byte {byte}");
        assert_eq!(owner.occurrences[0].index, 1, "byte {byte}");
        assert_eq!(owner.occurrences[0].presence, presence, "byte {byte}");
    }
    Ok(())
}

#[test]
fn record_queries_refuse_odo_tables_sharing_a_path() -> anyhow::Result<()> {
    let manifest = twin_odo_manifest(Dialect::Normative)?;
    let record = RecordPresence {
        odo_counts: vec![OdoCount {
            table_path: "REC.FILLER.T".to_owned(),
            actual: 2,
        }],
        record_len: 13,
    };
    let decoded = serde_json::json!({"N": "2", "FILLER": {"T": ["AAA", "BBB"]}});
    let refusals = [
        query_byte_owner_in_record(&manifest, 0, &record).expect_err("byte query refused"),
        query_field_range_in_record(&manifest, "N", &record).expect_err("field query refused"),
        RecordPresence::from_decoded(&manifest, &decoded, 13).expect_err("presence refused"),
    ];
    for refusal in refusals {
        assert_eq!(
            refusal,
            OwnershipError::AmbiguousField {
                query: "REC.FILLER.T".to_owned(),
                candidates: vec![
                    "REC.FILLER.T [1..10]".to_owned(),
                    "REC.FILLER.T [10..19]".to_owned(),
                ],
            }
        );
    }
    Ok(())
}

#[test]
fn each_filler_view_redefines_its_own_storage() {
    // A 0..4 with A1/A2 over it; B 4..12 with B1/B2 over it.
    let manifest = manifest_for(
        r"
       01 REC.
          05 A PIC X(4).
          05 FILLER REDEFINES A.
             10 A1 PIC X(2).
             10 A2 PIC X(2).
          05 B PIC X(8).
          05 FILLER REDEFINES B.
             10 B1 PIC X(4).
             10 B2 PIC X(4).
",
    );
    let owners: Vec<(u32, Option<&str>)> = manifest
        .fields
        .iter()
        .filter(|field| field.path == "REC.FILLER")
        .map(|field| (field.offset, field.redefines.as_deref()))
        .collect();
    assert_eq!(owners, [(0, Some("REC.A")), (4, Some("REC.B"))]);
    let groups: Vec<(&str, Vec<&str>)> = manifest
        .redefines_groups
        .iter()
        .map(|group| {
            (
                group.storage.as_str(),
                group.views.iter().map(String::as_str).collect(),
            )
        })
        .collect();
    assert_eq!(
        groups,
        [
            ("REC.A", vec!["REC.A", "REC.FILLER"]),
            ("REC.B", vec!["REC.B", "REC.FILLER"]),
        ]
    );
    let json = manifest.to_json().expect("serializes");
    ResolvedManifest::from_json(&json).expect("verifies");

    for (byte, storage, view) in [(1, "REC.A", "REC.FILLER.A1"), (9, "REC.B", "REC.FILLER.B2")] {
        let report = query_byte_owner(&manifest, byte);
        assert_eq!(primary(&report).path, storage, "byte {byte}");
        let view = report
            .matches
            .iter()
            .find(|item| item.path == view)
            .expect("overlaid child reported");
        assert_eq!(view.role, MatchRole::View);
        assert_eq!(view.redefines.as_deref(), Some(storage));
    }
}

#[test]
fn redefines_chains_in_sibling_filler_groups_stay_in_scope() {
    // Both groups hold storage A, with V viewing A and W viewing V.
    let manifest = manifest_for(
        r"
       01 REC.
          05 FILLER.
             10 A PIC X(2).
             10 V REDEFINES A PIC X(2).
             10 W REDEFINES V PIC 9(2).
          05 FILLER.
             10 A PIC X(2).
             10 V REDEFINES A PIC X(2).
             10 W REDEFINES V PIC 9(2).
",
    );
    let owners: Vec<(&str, Option<&str>)> = manifest
        .fields
        .iter()
        .filter(|field| field.redefines.is_some())
        .map(|field| (field.path.as_str(), field.redefines.as_deref()))
        .collect();
    let views = [
        ("REC.FILLER.V", Some("REC.FILLER.A")),
        ("REC.FILLER.W", Some("REC.FILLER.A")),
    ];
    assert_eq!(owners, [views, views].concat());
    // Two storage locations, so two groups, although their paths coincide.
    assert_eq!(manifest.redefines_groups.len(), 2);
    for group in &manifest.redefines_groups {
        assert_eq!(group.storage, "REC.FILLER.A");
        assert_eq!(
            group.views,
            ["REC.FILLER.A", "REC.FILLER.V", "REC.FILLER.W"]
        );
    }
}

// ---------------------------------------------------------------------------
// B17: manifest facts
// ---------------------------------------------------------------------------

#[test]
fn tail_odo_table_is_listed_once_and_marked() {
    let manifest = manifest_for(
        r"
       01 REC.
          05 N PIC 9(1).
          05 G.
             10 T PIC X(2) OCCURS 1 TO 3 TIMES DEPENDING ON N.
",
    );
    assert_eq!(odo_rows(&manifest), [("REC.G.T", 1, 3, true)]);
    let support: Vec<&str> = manifest
        .support
        .iter()
        .map(|entry| entry.feature.as_str())
        .collect();
    assert_eq!(support, ["occurs-depending"]);
}

#[test]
fn tail_odo_minimum_follows_the_dialect() -> anyhow::Result<()> {
    use OccurrencePresence::{Guaranteed, Possible};
    // T starts at byte 1; its first occurrence is guaranteed only when the
    // minimum in effect is at least one.
    for (dialect, declared, effective, presence) in [
        (Dialect::Normative, 2, 2, Guaranteed),
        (Dialect::ZeroTolerant, 2, 0, Possible),
        (Dialect::OneTolerant, 2, 2, Guaranteed),
        (Dialect::Normative, 0, 0, Possible),
        (Dialect::OneTolerant, 0, 1, Guaranteed),
    ] {
        let case = format!("{dialect:?}, declared {declared}");
        let manifest = manifest_under(
            &format!(
                r"
       01 REC.
          05 N PIC 9(1).
          05 T PIC X(2) OCCURS {declared} TO 3 TIMES DEPENDING ON N.
"
            ),
            dialect,
        );
        assert_eq!(
            odo_rows(&manifest),
            [("REC.T", effective, 3, true)],
            "{case}"
        );
        let report = query_byte_owner(&manifest, 1);
        let owner = primary(&report);
        assert_eq!(owner.occurrences[0].presence, presence, "{case}");
        let repetition = owner.repetition.as_ref().expect("repeats");
        assert_eq!(repetition.min_count, effective, "{case}");
    }
    // The effective minimum belongs to each table, including the non-tail one.
    anyhow::ensure!(
        odo_rows(&twin_odo_manifest(Dialect::ZeroTolerant)?)
            == [("REC.FILLER.T", 0, 3, false), ("REC.FILLER.T", 0, 3, true)]
    );
    Ok(())
}

#[test]
fn record_len_counts_every_repetition_of_a_rootless_table() {
    // CNT 0..1, then four 3-byte occurrences: 13 bytes in all.
    let manifest = manifest_for(
        r"
       05 CNT PIC 9(1).
       05 T PIC X(3) OCCURS 4 TIMES.
",
    );
    assert_eq!(manifest.record_len, 13);
    assert_eq!(manifest.record_len_min, Some(13));
    assert_eq!(manifest.lrecl, Some(13));
    let report = query_byte_owner(&manifest, 8);
    assert_eq!(report.state, OwnershipState::Owned);
    assert_eq!(primary(&report).path, "T");
    assert_eq!(primary(&report).occurrences[0].index, 2);
    assert_eq!(
        query_byte_owner(&manifest, 13).state,
        OwnershipState::OutOfRange
    );
}

// ---------------------------------------------------------------------------
// C33: determinism framing
// ---------------------------------------------------------------------------

const NAME_AMT: &str = r"
       01 REC.
          05 NAME PIC X(5).
          05 AMT PIC 9(3).
";

fn ascii_decode(format: RecordFormat) -> DecodeOptions {
    DecodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(format)
}

fn ascii_encode(format: RecordFormat) -> EncodeOptions {
    EncodeOptions::new()
        .with_codepage(Codepage::ASCII)
        .with_format(format)
}

/// BDW 0010 (16 bytes), RDW 000C (12 bytes), then the 8 payload bytes.
const VB_ONE_RECORD: &[u8] = b"\x00\x10\x00\x00\x00\x0C\x00\x00ALICE100";
/// BDW 001C (28 bytes) around two 12-byte records.
const VB_TWO_RECORDS: &[u8] = b"\x00\x1C\x00\x00\x00\x0C\x00\x00ALICE100\x00\x0C\x00\x00BOBBY200";

#[test]
fn vb_determinism_compares_the_record_not_its_headers() {
    let schema = parse_copybook(NAME_AMT).expect("copybook parses");
    let bare = check_decode_determinism(&schema, b"ALICE100", &ascii_decode(RecordFormat::Fixed))
        .expect("bare record checks");
    let framed = check_decode_determinism(&schema, VB_ONE_RECORD, &ascii_decode(RecordFormat::Vb))
        .expect("valid VB record checks");
    assert!(framed.is_deterministic);
    assert_eq!(framed.round1_hash, bare.round1_hash);

    let round_trip = check_round_trip_determinism(
        &schema,
        VB_ONE_RECORD,
        &ascii_decode(RecordFormat::Vb),
        &ascii_encode(RecordFormat::Vb),
    )
    .expect("VB round trip checks");
    assert!(round_trip.is_deterministic);
    assert_eq!(round_trip.round1_hash, bare.round1_hash);
}

#[test]
fn determinism_refuses_input_beyond_the_compared_record() {
    let schema = parse_copybook(NAME_AMT).expect("copybook parses");
    let cases: [(RecordFormat, &[u8], ErrorCode); 5] = [
        (
            RecordFormat::Fixed,
            b"ALICE100BOB  XY!",
            ErrorCode::CBKR101_FIXED_RECORD_ERROR,
        ),
        (
            RecordFormat::Fixed,
            b"ALICE100X",
            ErrorCode::CBKR101_FIXED_RECORD_ERROR,
        ),
        (
            RecordFormat::Fixed,
            b"ALICE10",
            ErrorCode::CBKR101_FIXED_RECORD_ERROR,
        ),
        (
            RecordFormat::Vb,
            VB_TWO_RECORDS,
            ErrorCode::CBKR101_FIXED_RECORD_ERROR,
        ),
        (RecordFormat::Vb, b"", ErrorCode::CBKF223_BDW_UNDERFLOW),
    ];
    for (format, data, code) in cases {
        let decode =
            check_decode_determinism(&schema, data, &ascii_decode(format)).expect_err("refused");
        assert_eq!(decode.code(), code, "{format:?}");
        let round_trip = check_round_trip_determinism(
            &schema,
            data,
            &ascii_decode(format),
            &ascii_encode(format),
        )
        .expect_err("refused");
        assert_eq!(round_trip.code(), code, "{format:?}");
    }
}

#[test]
fn vb_determinism_enforces_the_reviewed_policy() {
    let schema = parse_copybook(NAME_AMT).expect("copybook parses");
    let check = |data: &[u8], policy| {
        check_round_trip_determinism_with_policy(
            &schema,
            data,
            &ascii_decode(RecordFormat::Vb),
            &ascii_encode(RecordFormat::Vb),
            policy,
            10,
        )
    };
    let over_bound = ExecutionPolicy::reviewed(false, 7).expect("policy builds");
    assert_eq!(
        check(VB_ONE_RECORD, over_bound).expect_err("bound").code(),
        ErrorCode::CBKF226_RECORD_BOUND_EXCEEDED
    );
    let mut reserved = VB_ONE_RECORD.to_vec();
    reserved[3] = 1;
    let strict = ExecutionPolicy::reviewed(true, 8).expect("policy builds");
    assert_eq!(
        check(&reserved, strict).expect_err("reserved").code(),
        ErrorCode::CBKF225_BDW_RESERVED_NONZERO
    );
}

#[test]
fn max_diffs_above_the_default_is_honoured() {
    // Decoding CP037 but re-encoding ASCII drifts every one of 150 characters.
    let schema =
        parse_copybook("       01 REC.\n          05 T PIC X(150).\n").expect("copybook parses");
    let decode = DecodeOptions::new()
        .with_codepage(Codepage::CP037)
        .with_format(RecordFormat::Fixed);
    let data = [0xC1_u8; 150];
    let check = |max_diffs| {
        check_round_trip_determinism_with_policy(
            &schema,
            &data,
            &decode,
            &ascii_encode(RecordFormat::Fixed),
            ExecutionPolicy::direct(false),
            max_diffs,
        )
        .expect("comparison runs")
    };
    assert_eq!(check(1).diff_count(), 1);
    assert_eq!(check(0).diff_count(), 0);
    assert!(check(500).diff_count() >= 150);
    // The primitive keeps its documented default cap.
    assert_eq!(
        compare_outputs(DeterminismMode::DecodeOnly, &[0; 150], &[1; 150]).diff_count(),
        100
    );
}

// ---------------------------------------------------------------------------
// C32: worker pool panics and reorder warnings
// ---------------------------------------------------------------------------

/// Run `body` on its own thread so a hang fails the test instead of the run.
fn within_deadline<T: Send + 'static>(body: impl FnOnce() -> T + Send + 'static) -> T {
    let (sender, receiver) = mpsc::channel();
    std::thread::spawn(move || sender.send(body()));
    receiver
        .recv_timeout(Duration::from_secs(20))
        .expect("body finishes without hanging")
}

fn pool_failing_on_two(workers: usize) -> WorkerPool<u32, u32> {
    WorkerPool::new(workers, 8, 4, |value: u32, _: &mut ScratchBuffers| {
        assert!(value != 2, "record two is hostile");
        value * 10
    })
}

#[test]
fn worker_panic_fails_its_own_record_and_the_shutdown() {
    for workers in [1, 3] {
        let (results, shutdown) = within_deadline(move || {
            let mut pool = pool_failing_on_two(workers);
            for value in 1..=4 {
                pool.submit(value).expect("submits");
            }
            let results: Vec<_> = (0..4).map(|_| pool.recv_ordered().ok()).collect();
            (results, pool.shutdown().is_err())
        });
        assert_eq!(
            results,
            [Some(Some(10)), None, Some(Some(30)), Some(Some(40))]
        );
        assert!(shutdown, "shutdown reports the panic");
    }
}

#[test]
fn polling_reports_a_worker_panic_as_disconnected() {
    let error = within_deadline(|| {
        let mut pool = pool_failing_on_two(1);
        pool.submit(2).expect("submits");
        loop {
            match pool.try_recv_ordered() {
                Err(crossbeam_channel::TryRecvError::Empty) => std::thread::yield_now(),
                other => return other,
            }
        }
    });
    assert_eq!(error, Err(crossbeam_channel::TryRecvError::Disconnected));
}

#[test]
fn shutdown_with_unread_results_finishes() {
    let clean = within_deadline(|| {
        // One output slot: the worker blocks on the second unread result.
        let mut pool = WorkerPool::new(1, 1, 1, |value: u32, _: &mut ScratchBuffers| value);
        for value in 0..3 {
            pool.submit(value).expect("submits");
        }
        pool.shutdown().is_ok()
    });
    assert!(clean);
}

#[derive(Clone, Default)]
struct Captured(Arc<Mutex<Vec<u8>>>);

impl std::io::Write for Captured {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.0.lock().expect("log lock").extend_from_slice(bytes);
        Ok(bytes.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

/// Receive `records` results that arrive in exactly reverse order through a
/// ring of capacity 8 and window 4, returning the warnings logged meanwhile.
fn warnings_for_reversed_arrival(records: u64) -> String {
    let log = Captured::default();
    let writer = log.clone();
    let subscriber = tracing_subscriber::fmt()
        .with_max_level(tracing_subscriber::filter::LevelFilter::WARN)
        .with_writer(move || writer.clone())
        .finish();
    tracing::subscriber::with_default(subscriber, || {
        let mut ring = SequenceRing::new(8, 4);
        let sender = ring.sender();
        let feeder = std::thread::spawn(move || {
            for id in (1..=records).rev() {
                sender.send(SequencedRecord::new(id, id)).expect("sends");
            }
        });
        for expected in 1..=records {
            assert_eq!(ring.recv_ordered().expect("receives"), Some(expected));
        }
        feeder.join().expect("feeder finishes");
    });
    let bytes = log.0.lock().expect("log lock").clone();
    String::from_utf8(bytes).expect("log is UTF-8")
}

#[test]
fn a_full_channel_of_early_records_is_not_a_memory_warning() {
    assert_eq!(warnings_for_reversed_arrival(8), "");
    assert!(
        warnings_for_reversed_arrival(10).contains("Reorder buffer size (9) exceeds maximum (8)")
    );
}
