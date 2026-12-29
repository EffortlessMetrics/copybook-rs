// SPDX-License-Identifier: AGPL-3.0-or-later
//! `RecordIterator`, occurrence explanation, and diagnosis agree with bulk
//! decode about which framed records are unusable.
//!
//! Every frame below is written out by hand: a bare RDW counts payload bytes
//! only, while BDW lengths and RDWs nested in a VB block include their own
//! four header bytes.

#![allow(clippy::expect_used, clippy::unwrap_used)]

use copybook_codec::diagnose::{DiagnoseOptions, DiagnosisInput, DiagnosisStatus, diagnose};
use copybook_codec::occurrence::{
    Occurrence, OccurrenceAbsence, OccurrenceOptions, OccurrenceOutcome, explain_occurrence,
};
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, ExecutionPolicy, RecordFormat, RecordIterator,
    decode_file_to_jsonl, encode_record,
};
use copybook_core::{Dialect, Error, ErrorCode, Schema, parse_copybook, project_schema};
use std::io::Cursor;
use std::path::Path;

/// 8 bytes: ID at 0..3, NM at 3..8.
const FLAT: &str = "       01  REC.\n           05  ID  PIC 9(3).\n           05  NM  PIC X(5).\n";

/// Payloads `001ALICE`, `002BO` (three bytes short), `003BOBBY`.
const SHORT_RDW: &[u8] = b"\x00\x08\x00\x00001ALICE\x00\x05\x00\x00002BO\x00\x08\x00\x00003BOBBY";
/// The same payloads in one block: 4 + 12 + 9 + 12 = 37 (0x25) bytes.
const SHORT_VB: &[u8] =
    b"\x00\x25\x00\x00\x00\x0C\x00\x00001ALICE\x00\x09\x00\x00002BO\x00\x0C\x00\x00003BOBBY";

fn options(format: RecordFormat) -> DecodeOptions {
    DecodeOptions::new()
        .with_format(format)
        .with_codepage(Codepage::ASCII)
}

/// Collect at most ten items, so an iterator that never ends fails the test
/// instead of hanging it.
fn outcomes(schema: &Schema, data: &[u8], options: &DecodeOptions) -> Vec<Result<String, Error>> {
    outcomes_with_policy(
        schema,
        data,
        options,
        ExecutionPolicy::direct(options.strict_mode),
    )
}

fn outcomes_with_policy(
    schema: &Schema,
    data: &[u8],
    options: &DecodeOptions,
    policy: ExecutionPolicy,
) -> Vec<Result<String, Error>> {
    RecordIterator::with_policy(Cursor::new(data), schema, options, policy)
        .unwrap()
        .take(10)
        .map(|item| item.map(|value| value.to_string()))
        .collect()
}

fn explain(
    schema: &Schema,
    data: &[u8],
    options: &DecodeOptions,
    target_record: Option<u64>,
) -> OccurrenceOutcome {
    explain_occurrence(
        Cursor::new(data),
        schema,
        options,
        &OccurrenceOptions {
            format: options.format,
            codepage: options.codepage,
            target_record,
            code_filter: None,
            include_byte_evidence: false,
        },
    )
    .unwrap()
}

fn explained(schema: &Schema, data: &[u8], options: &DecodeOptions) -> Occurrence {
    match explain(schema, data, options, None) {
        OccurrenceOutcome::Found(occurrence) => Some(occurrence),
        OccurrenceOutcome::Absent(_) => None,
    }
    .expect("a located failure")
}

fn record_index(error: &Error) -> Option<u64> {
    error.context.as_ref()?.record_index
}

#[test]
fn short_variable_payload_is_rejected_on_every_path() {
    let schema = parse_copybook(FLAT).unwrap();
    for (format, data) in [(RecordFormat::RDW, SHORT_RDW), (RecordFormat::Vb, SHORT_VB)] {
        let options = options(format);

        let mut jsonl = Vec::new();
        let summary = decode_file_to_jsonl(&schema, Cursor::new(data), &mut jsonl, &options)
            .expect("lenient bulk decode completes");
        assert_eq!(summary.records_processed, 2, "{format}");
        assert_eq!(summary.records_with_errors, 1, "{format}");

        let items = outcomes(&schema, data, &options);
        assert_eq!(items.len(), 3, "{format}: {items:?}");
        assert!(items[0].as_ref().unwrap().contains("ALICE"));
        let error = items[1].as_ref().unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKF221_RDW_UNDERFLOW, "{format}");
        assert_eq!(record_index(error), Some(2), "{format}");
        assert!(items[2].as_ref().unwrap().contains("BOBBY"));

        let occurrence = explained(&schema, data, &options);
        assert_eq!(occurrence.code, "CBKF221_RDW_UNDERFLOW", "{format}");
        assert_eq!(occurrence.record_index, 2, "{format}");

        let diagnosis = diagnose(
            FLAT,
            Path::new("flat.cpy"),
            Some(DiagnosisInput {
                path: Path::new("short.bin"),
                prefix: data,
                total_bytes: data.len() as u64,
            }),
            &DiagnoseOptions {
                format: Some(format),
                codepage: Some(Codepage::ASCII),
                sample: 3,
                strict_comments: false,
                dialect: Dialect::Normative,
            },
        );
        assert!(
            diagnosis.findings.iter().any(|finding| {
                finding.check == "trial-decode"
                    && finding.status == DiagnosisStatus::Fail
                    && finding.code.as_deref() == Some("CBKF221_RDW_UNDERFLOW")
            }),
            "{format}: {:?}",
            diagnosis.findings
        );
    }
}

#[test]
fn tail_odo_record_below_the_maximum_is_still_valid() {
    let schema = parse_copybook(
        "       01  REC.\n           05  CNT  PIC 9.\n           05  ITEM PIC X(2) OCCURS 1 TO 3 DEPENDING ON CNT.\n",
    )
    .unwrap();
    let items = outcomes(&schema, b"\x00\x03\x00\x001AB", &options(RecordFormat::RDW));
    assert_eq!(items.len(), 1);
    assert!(items[0].as_ref().unwrap().contains("AB"));
}

// A owns 0..5 even when its table is short. B always starts at byte 5.
const FIRST_RECORD: &str =
    "01 A.\n 05 CNT PIC 9(3).\n 05 T PIC X OCCURS 1 TO 2 DEPENDING ON CNT.\n";

#[test]
fn an_earlier_odo_does_not_excuse_a_truncated_later_record() -> anyhow::Result<()> {
    let schema = parse_copybook(&format!("{FIRST_RECORD}01 B.\n 05 Z PIC X(3)."))?;
    let tail = project_schema(&schema, &["B.Z".to_string()])?;
    let overlay = parse_copybook(&format!(
        "{FIRST_RECORD}01 B.\n 05 X PIC X(2).\n 05 Z REDEFINES X PIC X(3)."
    ))?;
    let view = project_schema(&overlay, &["B.Z".to_string()])?;
    let rdw: &[u8] = b"\x00\x08\x00\x00001ALICE\x00\x05\x00\x00002BO\x00\x08\x00\x00002BOBBY";
    let vb: &[u8] =
        b"\x00\x25\x00\x00\x00\x0c\x00\x00001ALICE\x00\x09\x00\x00002BO\x00\x0c\x00\x00002BOBBY";
    for (format, stream, partial) in [
        (
            RecordFormat::RDW,
            rdw,
            b"\x00\x07\x00\x00002BOB ".as_slice(),
        ),
        (
            RecordFormat::Vb,
            vb,
            b"\x00\x0f\x00\x00\x00\x0b\x00\x00002BOB ",
        ),
    ] {
        let opts = options(format).with_strict_mode(true);
        for selected in [&schema, &tail, &overlay, &view] {
            let items = outcomes(selected, stream, &opts);
            let [Ok(first), Err(error), Ok(last)] = items.as_slice() else {
                anyhow::bail!("{format} accepted a missing Z or lost framing: {items:?}");
            };
            anyhow::ensure!(first.contains(r#""Z":"ICE""#) && last.contains(r#""Z":"BBY""#));
            anyhow::ensure!(error.code == ErrorCode::CBKF221_RDW_UNDERFLOW);
            anyhow::ensure!(record_index(error) == Some(2));
            let mut out = Vec::new();
            let Err(error) = decode_file_to_jsonl(selected, partial, &mut out, &opts) else {
                anyhow::bail!("{format} accepted two of the three bytes in Z");
            };
            anyhow::ensure!(error.code == ErrorCode::CBKF221_RDW_UNDERFLOW && out.is_empty());
        }
    }
    Ok(())
}

#[test]
fn only_the_last_selected_table_can_end_a_short_payload() -> anyhow::Result<()> {
    let schema = parse_copybook(&format!(
        "{FIRST_RECORD}01 B.\n 05 M PIC 9.\n 05 U PIC X OCCURS 1 TO 2 DEPENDING ON M."
    ))?;
    let head = project_schema(&schema, &["A".to_string()])?;
    for (format, both, first_only) in [
        (
            RecordFormat::RDW,
            b"\x00\x07\x00\x00001A 1X".as_slice(),
            b"\x00\x04\x00\x00001A".as_slice(),
        ),
        (
            RecordFormat::Vb,
            b"\x00\x0f\x00\x00\x00\x0b\x00\x00001A 1X",
            b"\x00\x0c\x00\x00\x00\x08\x00\x00001A",
        ),
    ] {
        let strict = options(format).with_strict_mode(true);
        for (selected, data, expected) in [
            (&schema, both, r#""U":["X"]"#),
            (&head, first_only, r#""T":["A"]"#),
        ] {
            let items = outcomes(selected, data, &strict);
            anyhow::ensure!(
                matches!(items.as_slice(), [Ok(record)] if record.contains(expected)),
                "{format}: {items:?}"
            );
        }
    }
    Ok(())
}

/// 9 bytes at most: ID 0..2, CNT 2..3, ITEM(1..3) from 3.
const TAIL_ODO: &str = "       01  REC.\n           05  ID   PIC 9(2).\n           05  CNT  PIC 9.\n           05  ITEM PIC X(2) OCCURS 1 TO 3 DEPENDING ON CNT.\n";

#[test]
fn projection_without_the_odo_array_accepts_short_valid_records() {
    let schema = parse_copybook(TAIL_ODO).unwrap();
    let projected = project_schema(&schema, &["ID".to_string()]).unwrap();
    // `111AB` (5 bytes), `223ABCDEF` (9 bytes), then a lone `3` that does not
    // even hold ID.
    let rdw: &[u8] = b"\x00\x05\x00\x00111AB\x00\x09\x00\x00223ABCDEF\x00\x01\x00\x003";
    let vb: &[u8] =
        b"\x00\x1F\x00\x00\x00\x09\x00\x00111AB\x00\x0D\x00\x00223ABCDEF\x00\x05\x00\x003";
    for (format, data) in [(RecordFormat::RDW, rdw), (RecordFormat::Vb, vb)] {
        let options = options(format);

        let mut jsonl = Vec::new();
        let summary =
            decode_file_to_jsonl(&projected, Cursor::new(data), &mut jsonl, &options).unwrap();
        assert_eq!(summary.records_processed, 2, "{format}");
        assert_eq!(summary.records_with_errors, 1, "{format}");

        let items = outcomes(&projected, data, &options);
        assert_eq!(items.len(), 3, "{format}: {items:?}");
        assert!(items[0].as_ref().unwrap().contains(r#""ID":"11""#));
        assert!(items[1].as_ref().unwrap().contains(r#""ID":"22""#));
        let error = items[2].as_ref().unwrap_err();
        assert_eq!(error.code, ErrorCode::CBKF221_RDW_UNDERFLOW, "{format}");
        assert!(error.message.contains("requires 2 bytes"), "{error}");
    }
}

#[test]
fn projection_without_the_odo_array_still_rejects_an_empty_record() {
    let schema = parse_copybook(TAIL_ODO).unwrap();
    let projected = project_schema(&schema, &["ID".to_string()]).unwrap();
    let items = outcomes(&projected, b"\x00\x00\x00\x00", &options(RecordFormat::RDW));
    let error = items[0].as_ref().unwrap_err();
    assert_eq!(error.code, ErrorCode::CBKF221_RDW_UNDERFLOW);
    assert!(error.message.contains("2 bytes"), "{error}");
}

#[test]
fn projection_without_the_odo_array_still_encodes() {
    let schema = parse_copybook(TAIL_ODO).unwrap();
    let projected = project_schema(&schema, &["ID".to_string()]).unwrap();
    let options = EncodeOptions::new()
        .with_format(RecordFormat::Fixed)
        .with_codepage(Codepage::ASCII);
    let bytes = encode_record(&projected, &serde_json::json!({"ID": "11"}), &options).unwrap();
    assert_eq!(bytes.len(), 9);
    assert!(bytes.starts_with(b"11"));
}

#[test]
fn explain_locates_the_first_missing_odo_occurrence() {
    let schema = parse_copybook(TAIL_ODO).unwrap();
    // CNT = 3. ITEM(3) at 7..9 is absent, or holds only its first byte.
    for data in [
        b"\x00\x07\x00\x00113ABCD".as_slice(),
        b"\x00\x08\x00\x00113ABCDE",
    ] {
        let occurrence = explained(&schema, data, &options(RecordFormat::RDW));
        assert_eq!(occurrence.code, "CBKD301_RECORD_TOO_SHORT");
        assert_eq!(occurrence.field_path.as_deref(), Some("REC.ITEM"));
        assert_eq!(occurrence.field_range, Some((7, 2)));
    }
}

#[test]
fn explain_locates_an_unusable_odo_counter() {
    let copybook = |counter: &str| {
        format!(
            "       01  REC.\n           05  ID   PIC X.\n           05  CNT  PIC {counter}.\n           05  ITEM PIC X(2) OCCURS 1 TO 3 DEPENDING ON CNT.\n"
        )
    };
    let options = options(RecordFormat::RDW);
    // CNT occupies 1..3 in every layout.
    for (counter, data) in [
        // -1
        ("S9(4) COMP", b"\x00\x05\x00\x00A\xFF\xFFBC".as_slice()),
        // Not packed digits.
        ("S9(3) COMP-3", b"\x00\x05\x00\x00A\xFF\xFFBC"),
        // The record ends inside the counter.
        ("9(2)", b"\x00\x02\x00\x00A0"),
    ] {
        let schema = parse_copybook(&copybook(counter)).unwrap();
        let occurrence = explained(&schema, data, &options);
        assert_eq!(
            occurrence.field_path.as_deref(),
            Some("REC.CNT"),
            "{counter}"
        );
        assert_eq!(occurrence.field_range, Some((1, 2)), "{counter}");
    }
}

#[test]
fn digit_like_binary_rdw_lengths_match_bulk_decode() -> anyhow::Result<()> {
    let schema = parse_copybook(FLAT)?;
    let options = options(RecordFormat::RDW);
    // The bytes for "08" are also a legitimate 12,344-byte payload length.
    let mut data = b"08\x00\x00".to_vec();
    data.resize(4 + 0x3038, b'1');
    let mut output = Vec::new();
    let bulk = decode_file_to_jsonl(&schema, Cursor::new(&data), &mut output, &options)?;
    anyhow::ensure!(bulk.records_processed == 1 && !bulk.has_errors());
    let items = outcomes(&schema, &data, &options);
    let [Ok(record)] = items.as_slice() else {
        anyhow::bail!("expected a single complete record");
    };
    anyhow::ensure!(record == std::str::from_utf8(&output)?.trim_end());

    let mut text_header = data.clone();
    text_header.splice(2..4, *b"00");
    data.pop();
    for invalid in [data, text_header] {
        let failure = decode_file_to_jsonl(&schema, Cursor::new(&invalid), Vec::new(), &options);
        let Err(bulk) = failure else {
            anyhow::bail!("bulk accepted a suspect RDW header");
        };
        anyhow::ensure!(bulk.code == ErrorCode::CBKF104_RDW_SUSPECT_ASCII);
        let items = outcomes(&schema, &invalid, &options);
        let [Err(error)] = items.as_slice() else {
            anyhow::bail!("iterator accepted a suspect RDW header");
        };
        anyhow::ensure!(error.code == bulk.code && record_index(error) == Some(1));
    }
    Ok(())
}

/// The good record is never resynthesised from misframed bytes: iteration
/// yields `leading` records, one error, and then ends.
fn assert_ends_with(items: &[Result<String, Error>], leading: usize, code: ErrorCode) {
    assert_eq!(items.len(), leading + 1, "{items:?}");
    assert!(items[..leading].iter().all(Result::is_ok), "{items:?}");
    assert_eq!(items[leading].as_ref().unwrap_err().code, code);
}

#[test]
fn vb_framing_errors_end_iteration() {
    let schema = parse_copybook(FLAT).unwrap();
    let options = options(RecordFormat::Vb);

    // Second record declares 12 bytes; the file ends two payload bytes in.
    let truncated = b"\x00\x1C\x00\x00\x00\x0C\x00\x00001ALICE\x00\x0C\x00\x0000";
    assert_ends_with(
        &outcomes(&schema, truncated, &options),
        1,
        ErrorCode::CBKF223_BDW_UNDERFLOW,
    );

    // Block of 18 bytes: one record, then two stray bytes.
    let stray = b"\x00\x12\x00\x00\x00\x0C\x00\x00001ALICE\x40\x40";
    assert_ends_with(
        &outcomes(&schema, stray, &options),
        1,
        ErrorCode::CBKF223_BDW_UNDERFLOW,
    );
}

#[test]
fn rdw_header_rejections_end_iteration_instead_of_misframing() {
    let schema = parse_copybook(FLAT).unwrap();

    // Record 1 carries a non-zero reserved byte; record 2 is well formed.
    let reserved = b"\x00\x08\x00\x01001ALICE\x00\x08\x00\x00002BOBBY";
    assert_ends_with(
        &outcomes(
            &schema,
            reserved,
            &options(RecordFormat::RDW).with_strict_mode(true),
        ),
        0,
        ErrorCode::CBKR211_RDW_RESERVED_NONZERO,
    );

    // Record 1 declares nine bytes against a cap of eight.
    let over_cap = b"\x00\x09\x00\x00001ALICE!\x00\x08\x00\x00002BOBBY";
    assert_ends_with(
        &outcomes_with_policy(
            &schema,
            over_cap,
            &options(RecordFormat::RDW),
            ExecutionPolicy::reviewed(false, 8).unwrap(),
        ),
        0,
        ErrorCode::CBKF226_RECORD_BOUND_EXCEEDED,
    );
}

#[test]
fn unusable_iterator_state_is_reported_once() {
    let mut schema = parse_copybook(FLAT).unwrap();
    schema.lrecl_fixed = None;
    for format in [RecordFormat::Fixed, RecordFormat::Text] {
        assert_ends_with(
            &outcomes(&schema, b"001ALICE", &options(format)),
            0,
            ErrorCode::CBKI001_INVALID_STATE,
        );
    }
}

#[test]
fn raw_reads_end_after_a_framing_error() {
    let schema = parse_copybook(FLAT).unwrap();
    let options = options(RecordFormat::Vb);
    let data = b"\x00\x12\x00\x00\x00\x0C\x00\x00001ALICE\x40\x40";
    let mut iterator = RecordIterator::new(Cursor::new(data), &schema, &options).unwrap();

    assert_eq!(iterator.read_raw_record().unwrap().unwrap(), b"001ALICE");
    assert!(!iterator.is_eof());
    assert!(iterator.read_raw_record().is_err());
    assert!(iterator.is_eof());
    assert!(iterator.read_raw_record().unwrap().is_none());
    assert_eq!(iterator.current_record_index(), 1);
}

#[test]
fn explain_locates_the_failing_group_occurrence() {
    let schema = parse_copybook(
        "       01  REC.\n           05  ID  PIC 9(2).\n           05  T OCCURS 3 TIMES.\n               10  A  PIC S9(3) COMP-3.\n               10  B  PIC XX.\n",
    )
    .unwrap();
    // ID 0..2; T(1) 2..6, T(2) 6..10, T(3) 10..14. T(3).A holds FF FF.
    let occurrence = explained(
        &schema,
        b"01\x12\x3CAA\x12\x3CBB\xFF\xFFCC",
        &options(RecordFormat::Fixed),
    );
    assert_eq!(occurrence.field_path.as_deref(), Some("REC.T.A"));
    assert_eq!(occurrence.field_range, Some((10, 2)));
}

#[test]
fn explain_locates_the_failing_elementary_occurrence() {
    let schema = parse_copybook(
        "       01  REC.\n           05  ID  PIC 9(2).\n           05  G OCCURS 2 TIMES.\n               10  N  PIC S9(3) COMP-3 OCCURS 3 TIMES.\n",
    )
    .unwrap();
    // G(1) 2..8, G(2) 8..14; G(2).N(2) is 10..12 and holds FF FF.
    let occurrence = explained(
        &schema,
        b"01\x12\x3C\x12\x3C\x12\x3C\x12\x3C\xFF\xFF\x12\x3C",
        &options(RecordFormat::Fixed),
    );
    assert_eq!(occurrence.field_path.as_deref(), Some("REC.G.N"));
    assert_eq!(occurrence.field_range, Some((10, 2)));
}

#[test]
fn explain_does_not_present_counter_bytes_as_the_array() {
    let schema = parse_copybook(
        "       01  REC.\n           05  CNT  PIC 9.\n           05  ITEM PIC X(2) OCCURS 1 TO 3 DEPENDING ON CNT.\n",
    )
    .unwrap();
    // CNT = 9 exceeds the maximum of 3. The culprit is byte 0, not an ITEM.
    let occurrence = explained(
        &schema,
        b"\x00\x07\x00\x009AABBCC",
        &options(RecordFormat::RDW).with_strict_mode(true),
    );
    assert_eq!(occurrence.code, "CBKS301_ODO_CLIPPED");
    assert_eq!(occurrence.field_range, None);
}

#[test]
fn explain_reports_a_target_that_framing_never_reached() {
    let schema = parse_copybook(FLAT).unwrap();
    // Two good records and a truncated third, in fixed and RDW framing.
    let fixed: &[u8] = b"001ALICE002BOBBY003";
    let rdw: &[u8] = b"\x00\x08\x00\x00001ALICE\x00\x08\x00\x00002BOBBY\x00\x08\x00\x00003";
    for (format, data, expected) in [
        (RecordFormat::Fixed, fixed, "CBKR101_FIXED_RECORD_ERROR"),
        (RecordFormat::RDW, rdw, "CBKF221_RDW_UNDERFLOW"),
    ] {
        let options = options(format);
        let outcome = explain(&schema, data, &options, Some(5));
        assert!(
            matches!(
                &outcome,
                OccurrenceOutcome::Absent(OccurrenceAbsence::Unreached {
                    requested: 5,
                    stopped_at: 3,
                    code,
                    ..
                }) if code == expected
            ),
            "{format}: {outcome:?}"
        );
        // The record that broke framing is still explained when asked for.
        assert!(matches!(
            explain(&schema, data, &options, Some(3)),
            OccurrenceOutcome::Found(occurrence) if occurrence.code == expected
        ));
    }
}
