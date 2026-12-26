// SPDX-License-Identifier: AGPL-3.0-or-later
//! Versioned, successful fixed-record decode fixtures for Criterion and its gate.

use anyhow::{Context, Result, ensure};
use copybook_codec::{
    Codepage, DecodeOptions, charset::utf8_to_ebcdic, decode_file_to_jsonl, decode_record,
};
use copybook_core::{Schema, parse_copybook};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{fmt::Write as _, io::Cursor};

const DISPLAY_HEAVY_COPYBOOK: &str = r"
       01  TEXT-RECORD.
           05  FIELD-01            PIC X(50).
           05  FIELD-02            PIC X(50).
           05  FIELD-03            PIC X(50).
           05  FIELD-04            PIC X(50).
           05  FIELD-05            PIC X(50).
           05  FIELD-06            PIC X(50).
           05  FIELD-07            PIC X(50).
           05  FIELD-08            PIC X(50).
           05  FIELD-09            PIC X(50).
           05  FIELD-10            PIC X(50).
";

const COMP3_HEAVY_COPYBOOK: &str = r"
       01  NUMERIC-RECORD.
           05  FIELD-01            PIC S9(9)V99 COMP-3.
           05  FIELD-02            PIC S9(9)V99 COMP-3.
           05  FIELD-03            PIC S9(9)V99 COMP-3.
           05  FIELD-04            PIC S9(9)V99 COMP-3.
           05  FIELD-05            PIC S9(9)V99 COMP-3.
           05  FIELD-06            PIC S9(9)V99 COMP-3.
           05  FIELD-07            PIC S9(9)V99 COMP-3.
           05  FIELD-08            PIC S9(9)V99 COMP-3.
           05  FIELD-09            PIC S9(9)V99 COMP-3.
           05  FIELD-10            PIC S9(9)V99 COMP-3.
";

pub const SLO_RECORDS: usize = 10_000;

#[derive(Clone, Copy, Debug)]
pub enum Workload {
    Display,
    Comp3,
}

/// The exact bytes and schema checked before entering the timed loop.
pub struct Prepared {
    pub schema: Schema,
    pub data: Vec<u8>,
    pub evidence: Value,
}

impl Workload {
    /// Criterion function IDs. Change the ID when changing the fixture.
    #[must_use]
    pub const fn id(self) -> &'static str {
        match self {
            Self::Display => "display_cp037_v1",
            Self::Comp3 => "comp3_packed_v1",
        }
    }

    #[must_use]
    pub const fn copybook(self) -> &'static str {
        match self {
            Self::Display => DISPLAY_HEAVY_COPYBOOK,
            Self::Comp3 => COMP3_HEAVY_COPYBOOK,
        }
    }

    #[must_use]
    pub const fn record_bytes(self) -> usize {
        match self {
            Self::Display => 500,
            Self::Comp3 => 60,
        }
    }

    // Independently encoded 10,000-record inputs, fixed for each versioned ID.
    const fn expected_sha256(self) -> &'static str {
        match self {
            Self::Display => "81fa63e04aee3cfdfc4002de08313649cbcbfae6eed4625ebc526d4aa78ce133",
            Self::Comp3 => "b19b0920fadbe61fa7dd8da3588866ef1ec972ea434802b6e5e3be20d5adf393",
        }
    }

    fn generate(self, records: usize) -> Result<Vec<u8>> {
        let capacity = records * self.record_bytes();
        match self {
            Self::Display => {
                // Keep the exact 50 characters per field from the original text.
                let mut text = String::with_capacity(capacity);
                for row in 0..records {
                    for field in 0..10 {
                        write!(
                            text,
                            "FIELD{field:02}_{row:06}_ABCDEFGHIJKLMNOPQRSTUVWXYZ123456789"
                        )?;
                    }
                }
                Ok(utf8_to_ebcdic(&text, Codepage::CP037)?)
            }
            Self::Comp3 => {
                let mut bytes = Vec::with_capacity(capacity);
                for value in 0..records * 10 {
                    // Eleven decimal nibbles followed by the positive sign.
                    let digits = format!("{value:011}C");
                    for pair in digits.as_bytes().as_chunks::<2>().0 {
                        bytes.push(u8::from_str_radix(std::str::from_utf8(pair)?, 16)?);
                    }
                }
                Ok(bytes)
            }
        }
    }

    fn check_fields(self, record: &Value, row: usize) -> Result<()> {
        for (key, field) in [("FIELD-01", 0), ("FIELD-10", 9)] {
            let expected = match self {
                Self::Display => {
                    format!("FIELD{field:02}_{row:06}_ABCDEFGHIJKLMNOPQRSTUVWXYZ123456789")
                }
                Self::Comp3 => {
                    let cents = row * 10 + field;
                    format!("{}.{:02}", cents / 100, cents % 100)
                }
            };
            ensure!(
                record["fields"][key] == expected,
                "{} wrong {key} at row {row}",
                self.id()
            );
        }
        Ok(())
    }

    /// Build and fully check the input, output, and representative values.
    ///
    /// # Errors
    ///
    /// Fails before Criterion timing if input or decoded evidence differs.
    pub fn prepare(self, records: usize, options: &DecodeOptions) -> Result<Prepared> {
        ensure!(
            (1..=SLO_RECORDS).contains(&records),
            "unsupported record count"
        );
        let schema = parse_copybook(self.copybook())?;
        let data = self.generate(records)?;
        let evidence = self.check(&schema, &data, records, options)?;
        Ok(Prepared {
            schema,
            data,
            evidence,
        })
    }

    fn check(
        self,
        schema: &Schema,
        data: &[u8],
        records: usize,
        options: &DecodeOptions,
    ) -> Result<Value> {
        let width = self.record_bytes();
        ensure!(options.codepage == Codepage::CP037, "expected CP037");
        ensure!(
            schema.lrecl_fixed == Some(u32::try_from(width)?),
            "incorrect schema record size"
        );
        ensure!(
            records > 0 && records.checked_mul(width) == Some(data.len()),
            "incorrect input length"
        );
        let mut output = Vec::new();
        let summary = decode_file_to_jsonl(schema, Cursor::new(data), &mut output, options)?;
        ensure!(
            summary.records_with_errors == 0,
            "{} decode errors: {}. First failure: {:?}",
            self.id(),
            summary.records_with_errors,
            summary.failures.first()
        );
        ensure!(
            summary.records_processed == u64::try_from(records)?
                && summary.bytes_processed == u64::try_from(data.len())?,
            "incomplete decode"
        );
        let mut output_records = 0;
        for (row, line) in std::str::from_utf8(&output)?.lines().enumerate() {
            let record: Value = serde_json::from_str(line)?;
            ensure!(
                record["record_index"] == row + 1,
                "unexpected JSONL record index"
            );
            self.check_fields(&record, row)?;
            output_records += 1;
        }
        ensure!(output_records == records, "incorrect JSONL record count");
        for row in [0, records / 2, records - 1] {
            let bytes = &data[row * width..(row + 1) * width];
            self.check_fields(&decode_record(schema, bytes, options)?, row)?;
        }
        let input_sha256 = format!("{:x}", Sha256::digest(data));
        if records == SLO_RECORDS {
            ensure!(
                input_sha256 == self.expected_sha256(),
                "fixture bytes changed for {}",
                self.id()
            );
        }
        Ok(json!({
            "codepage": options.codepage.to_string(),
            "record_bytes": width,
            "input_records": records,
            "input_sha256": input_sha256,
            "copybook_sha256": format!("{:x}", Sha256::digest(self.copybook())),
            "records_processed": summary.records_processed,
            "records_with_errors": summary.records_with_errors,
            "output_records": output_records,
        }))
    }
}

/// Read only the checked decode series. Historical DISPLAY timings represent
/// failed records, so the old scalar totals cannot identify a comparable run.
///
/// # Errors
///
/// Refuses missing, duplicate or inconsistent samples, including a matching
/// summary attached to different fixture bytes or a partial decode.
pub fn verified_metrics(receipt: &Value) -> Result<(f64, f64)> {
    let samples = receipt["benchmarks"]
        .as_array()
        .context("missing named decode samples")?;
    ensure!(
        samples.len() == 2 && receipt["status"] == "measured",
        "expected exactly two measured decode samples"
    );
    let metric = |kind: Workload, key: &str| -> Result<f64> {
        let name = format!("slo_validation/{}", kind.id());
        let row = samples
            .iter()
            .find(|row| row["name"] == name)
            .with_context(|| format!("missing validated sample {name}"))?;
        let proof = &row["preflight"];
        let bytes = u32::try_from(kind.record_bytes() * SLO_RECORDS)?;
        ensure!(
            row["bytes_processed"] == bytes
                && row["sample_count"].as_u64().is_some_and(|n| n > 0)
                && proof["record_bytes"] == kind.record_bytes()
                && proof["input_sha256"] == kind.expected_sha256()
                && proof["copybook_sha256"] == format!("{:x}", Sha256::digest(kind.copybook()))
                && proof["codepage"] == "cp037"
                && proof["input_records"] == SLO_RECORDS
                && proof["records_processed"] == SLO_RECORDS
                && proof["records_with_errors"] == 0
                && proof["output_records"] == SLO_RECORDS,
            "invalid decode evidence for {name}"
        );
        let ns = row["mean_ns"].as_f64().context("missing mean duration")?;
        let rate = row["mean_mibps"].as_f64().context("missing sample rate")?;
        // Only allow floating-point roundoff in the unit conversion. Gate
        // thresholds are applied separately to the unrounded sample rate.
        let calculated = f64::from(bytes) / (ns / 1e9) / 1_048_576.0;
        ensure!(
            ns > 0.0
                && rate > 0.0
                && (rate - calculated).abs() <= rate * 8.0 * f64::EPSILON
                && receipt[key] == row["mean_mibps"]
                && receipt["summary"][key] == row["mean_mibps"],
            "inconsistent measurement for {name}"
        );
        Ok(rate)
    };
    Ok((
        metric(Workload::Display, "display_mibps")?,
        metric(Workload::Comp3, "comp3_mibps")?,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn both_slo_fixtures_decode_completely() -> Result<()> {
        for kind in [Workload::Display, Workload::Comp3] {
            assert!(kind.prepare(0, &DecodeOptions::default()).is_err());
            let prepared = kind.prepare(SLO_RECORDS, &DecodeOptions::default())?;
            assert_eq!(prepared.evidence["output_records"], SLO_RECORDS);
            assert_eq!(prepared.evidence["records_with_errors"], 0);
            assert_eq!(prepared.data.len(), SLO_RECORDS * kind.record_bytes());
        }
        Ok(())
    }

    #[test]
    fn a_valid_change_to_an_unchecked_middle_field_is_refused_by_the_digest() -> Result<()> {
        let options = DecodeOptions::default();
        for (kind, replacement) in [(Workload::Display, 0xc1), (Workload::Comp3, 0x10)] {
            let schema = parse_copybook(kind.copybook())?;
            let mut data = kind.generate(SLO_RECORDS)?;
            data[kind.record_bytes() / 2] = replacement;
            let error = kind
                .check(&schema, &data, SLO_RECORDS, &options)
                .err()
                .context("modified input accepted")?;
            assert!(
                error.to_string().contains("fixture bytes changed"),
                "{error}"
            );
        }
        Ok(())
    }

    #[test]
    fn corrupt_record_is_refused_before_timing() -> Result<()> {
        let options = DecodeOptions::default();
        for (kind, invalid) in [(Workload::Display, 0x32), (Workload::Comp3, 0xfa)] {
            let schema = parse_copybook(kind.copybook())?;
            let mut data = kind.generate(3)?;
            data[kind.record_bytes()] = invalid;
            let error = kind
                .check(&schema, &data, 3, &options)
                .err()
                .context("invalid input accepted")?;
            assert!(error.to_string().contains("decode errors: 1."), "{error}");
        }
        Ok(())
    }

    #[test]
    fn successful_but_wrong_fields_or_framing_are_refused() -> Result<()> {
        let options = DecodeOptions::default();
        for (kind, valid) in [(Workload::Display, 0xc1), (Workload::Comp3, 0x10)] {
            let schema = parse_copybook(kind.copybook())?;
            let mut data = kind.generate(3)?;
            assert!(kind.check(&schema, &data, 2, &options).is_err());
            assert!(kind.check(&schema, &data[1..], 3, &options).is_err());
            assert!(
                kind.check(&parse_copybook("01 REC. 05 A PIC X.")?, &data, 3, &options)
                    .is_err()
            );
            data[kind.record_bytes()] = valid;
            let error = kind
                .check(&schema, &data, 3, &options)
                .err()
                .context("invalid input accepted")?;
            assert!(error.to_string().contains("wrong FIELD-01"), "{error}");
        }
        Ok(())
    }
}
