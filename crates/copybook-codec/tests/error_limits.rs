// SPDX-License-Identifier: AGPL-3.0-or-later
//! Error limits apply in input order, including when a later framing problem
//! is discovered before an earlier worker reports a bad field.

use anyhow::{Context, Result, ensure};
use copybook_codec::{
    Codepage, DecodeOptions, EncodeOptions, RecordFormat, decode_file_to_jsonl,
    encode_jsonl_to_file,
};
use copybook_core::{ErrorCode, parse_copybook};

fn framed(format: RecordFormat, records: &[&[u8]]) -> Result<Vec<u8>> {
    let mut input = Vec::new();
    for record in records {
        let length = u16::try_from(record.len())?;
        match format {
            RecordFormat::RDW => input.extend_from_slice(&[length.to_be_bytes(), [0; 2]].concat()),
            RecordFormat::Vb => {
                input.extend_from_slice(&(length + 8).to_be_bytes());
                input.extend_from_slice(&[0; 2]);
                input.extend_from_slice(&(length + 4).to_be_bytes());
                input.extend_from_slice(&[0; 2]);
            }
            RecordFormat::Fixed | RecordFormat::Text => {}
        }
        input.extend_from_slice(record);
        if format == RecordFormat::Text {
            input.push(b'\n');
        }
    }
    Ok(input)
}

#[test]
fn decode_stops_at_the_nth_failure_in_input_order() -> Result<()> {
    let schema = parse_copybook("01 N PIC 99.")?;
    for format in [
        RecordFormat::Fixed,
        RecordFormat::Text,
        RecordFormat::RDW,
        RecordFormat::Vb,
    ] {
        let variable = matches!(format, RecordFormat::RDW | RecordFormat::Vb);
        let bad: &[u8] = if variable { b"1" } else { b"XX" };
        let input = framed(format, &[b"12", b"XX", b"34", bad, b"56"])?;
        for threads in [1, 4] {
            for (limit, position, expected) in [(0, 2, 1), (1, 2, 1), (2, 4, 2)] {
                let options = DecodeOptions::new()
                    .with_codepage(Codepage::ASCII)
                    .with_format(format)
                    .with_threads(threads)
                    .with_max_errors(Some(limit));
                let mut output = Vec::new();
                let error = decode_file_to_jsonl(&schema, input.as_slice(), &mut output, &options)
                    .err()
                    .with_context(|| {
                        format!("{format:?}, {threads} workers ignored limit {limit}")
                    })?;
                ensure!(
                    error.context.as_ref().and_then(|c| c.record_index) == Some(position),
                    "{format:?}, {threads} workers, limit {limit}: {error:?}"
                );
                ensure!(
                    (error.code == ErrorCode::CBKF221_RDW_UNDERFLOW) == (variable && limit == 2)
                );
                ensure!(std::str::from_utf8(&output)?.lines().count() == expected);
            }
        }
    }
    Ok(())
}

#[test]
fn encode_stops_at_the_nth_failure_and_discards_later_results() -> Result<()> {
    let schema = parse_copybook("01 N PIC 99.")?;
    let input = br#"{"N":"12"}
{"N":"XX"}
{"N":"34"}
{"N":"XX"}
{"N":"56"}
"#;
    for threads in [1, 4] {
        for (limit, failed, expected) in [
            (Some(0), 1, b"12".as_slice()),
            (Some(1), 1, b"12"),
            (Some(2), 2, b"1234"),
            (Some(3), 2, b"123456"),
            (None, 2, b"123456"),
        ] {
            let options = EncodeOptions::new()
                .with_codepage(Codepage::ASCII)
                .with_format(RecordFormat::Fixed)
                .with_threads(threads)
                .with_max_errors(limit);
            let mut output = Vec::new();
            let summary = encode_jsonl_to_file(&schema, input.as_slice(), &mut output, &options)?;
            ensure!(
                summary.records_with_errors == failed && output == expected,
                "{threads} workers, limit {limit:?}: {summary}, {output:?}"
            );
            ensure!(summary.failures.last().map(|f| f.record_index) == Some(failed * 2));
        }
    }
    Ok(())
}
