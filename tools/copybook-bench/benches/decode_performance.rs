#![allow(clippy::unwrap_used, clippy::expect_used, clippy::unreachable)]
// SPDX-License-Identifier: AGPL-3.0-or-later
#![allow(
    clippy::cast_possible_truncation,
    clippy::cast_possible_wrap,
    clippy::too_many_lines,
    clippy::similar_names,
    clippy::shadow_unrelated,
    clippy::field_reassign_with_default,
    clippy::unnecessary_unwrap
)]

use copybook_bench::decode_workload::{Prepared, SLO_RECORDS, Workload};
use copybook_codec::{DecodeOptions, decode_file_to_jsonl, decode_record};
use copybook_core::parse_copybook;
use criterion::{BenchmarkId, Criterion, Throughput, criterion_group, criterion_main};
use std::hint::black_box;
use std::io::Cursor;

const SIMPLE_COPYBOOK: &str = r"
       01  CUSTOMER-RECORD.
           05  CUSTOMER-ID         PIC 9(6).
           05  CUSTOMER-NAME       PIC X(30).
           05  ACCOUNT-BALANCE     PIC S9(7)V99 COMP-3.
           05  LAST-ACTIVITY-DATE  PIC 9(8).
           05  STATUS-CODE         PIC X(1).
";

const BINARY_HEAVY_COPYBOOK: &str = r"
       01  BINARY-RECORD.
           05  FIELD-01            PIC S9(4) COMP.
           05  FIELD-02            PIC S9(9) COMP.
           05  FIELD-03            PIC S9(18) COMP.
           05  FIELD-04            PIC S9(4) COMP.
           05  FIELD-05            PIC S9(9) COMP.
           05  FIELD-06            PIC S9(18) COMP.
           05  FIELD-07            PIC S9(4) COMP.
           05  FIELD-08            PIC S9(9) COMP.
           05  FIELD-09            PIC S9(18) COMP.
           05  FIELD-10            PIC S9(4) COMP.
";

fn generate_binary_heavy_data(record_count: usize) -> Vec<u8> {
    // Generate binary-heavy test data (64 bytes per record)
    let mut data = Vec::new();
    for i in 0..record_count {
        // Generate mixed binary fields: 2-byte, 4-byte, 8-byte
        for field in 0..10 {
            let value = (i * 10 + field) as i64;
            match field % 3 {
                0 => {
                    // 16-bit binary (2 bytes)
                    data.extend_from_slice(&(value as i16).to_be_bytes());
                }
                1 => {
                    // 32-bit binary (4 bytes)
                    data.extend_from_slice(&(value as i32).to_be_bytes());
                }
                2 => {
                    // 64-bit binary (8 bytes)
                    data.extend_from_slice(&value.to_be_bytes());
                }
                _ => unreachable!(),
            }
        }
    }
    data
}

fn bench_decode_heavy(c: &mut Criterion) {
    let options = DecodeOptions::default();
    for workload in [Workload::Display, Workload::Comp3] {
        let mut group = c.benchmark_group(format!("decode_{}", workload.id()));
        for records in [100, 1000, SLO_RECORDS] {
            let fixture = workload
                .prepare(records, &options)
                .expect("validate decode fixture");
            group.throughput(Throughput::Bytes(fixture.data.len() as u64));
            group.bench_function(BenchmarkId::new("single_threaded", records), |b| {
                b.iter(|| {
                    for chunk in fixture.data.chunks_exact(workload.record_bytes()) {
                        black_box(
                            decode_record(
                                black_box(&fixture.schema),
                                black_box(chunk),
                                black_box(&options),
                            )
                            .expect("validated record"),
                        );
                    }
                });
            });
            if records >= 1000 {
                group.bench_function(BenchmarkId::new("streaming_processor", records), |b| {
                    b.iter(|| decode_stream(&fixture, &options));
                });
            }
        }
        group.finish();
    }
}

fn decode_stream(fixture: &Prepared, options: &DecodeOptions) {
    let input = Cursor::new(black_box(&fixture.data));
    let mut output = Vec::new();
    let result = decode_file_to_jsonl(
        black_box(&fixture.schema),
        input,
        &mut output,
        black_box(options),
    )
    .expect("validated decode");
    black_box(result);
}

fn bench_decode_binary_heavy(c: &mut Criterion) {
    let schema = parse_copybook(BINARY_HEAVY_COPYBOOK).expect("Failed to parse copybook");
    let options = DecodeOptions::default();

    let mut group = c.benchmark_group("decode_binary_heavy");

    // Test different record counts to measure throughput scaling
    for record_count in &[100, 1000, 10000] {
        let test_data = generate_binary_heavy_data(*record_count);
        let record_size = 64; // Mixed binary fields totaling 64 bytes

        group.throughput(Throughput::Bytes(test_data.len() as u64));

        group.bench_with_input(
            BenchmarkId::new("single_threaded", record_count),
            record_count,
            |b, &_record_count| {
                b.iter(|| {
                    for chunk in test_data.chunks(record_size) {
                        let result = decode_record(
                            black_box(&schema),
                            black_box(chunk),
                            black_box(&options),
                        );
                        let _ = black_box(result);
                    }
                });
            },
        );
    }

    group.finish();
}

fn bench_parse_copybook(c: &mut Criterion) {
    let mut group = c.benchmark_group("parse_copybook");

    group.bench_function("simple_copybook", |b| {
        b.iter(|| {
            let result = parse_copybook(black_box(SIMPLE_COPYBOOK));
            let _ = black_box(result);
        });
    });

    group.bench_function("comp3_heavy_copybook", |b| {
        b.iter(|| {
            let result = parse_copybook(black_box(Workload::Comp3.copybook()));
            let _ = black_box(result);
        });
    });

    group.finish();
}

fn bench_throughput_slo_validation(c: &mut Criterion) {
    let options = DecodeOptions::default();
    // Both complete preflights must pass before either SLO timer can start.
    let fixtures = [Workload::Display, Workload::Comp3].map(|kind| {
        let fixture = kind
            .prepare(SLO_RECORDS, &options)
            .expect("validate SLO fixture");
        (kind.id(), fixture)
    });
    let preflight: serde_json::Map<_, _> = fixtures
        .iter()
        .map(|(id, fixture)| (id.to_string(), fixture.evidence.clone()))
        .collect();
    let json = serde_json::Value::Object(preflight).to_string();
    eprintln!("Validated decode fixtures: {json}");
    if let Some(path) = std::env::var_os("COPYBOOK_SLO_PREFLIGHT") {
        std::fs::write(path, json).expect("write SLO preflight evidence");
    }
    let mut group = c.benchmark_group("slo_validation");
    for (id, fixture) in fixtures {
        group.throughput(Throughput::Bytes(fixture.data.len() as u64));
        group.bench_function(id, |b| b.iter(|| decode_stream(&fixture, &options)));
    }
    group.finish();
}

fn bench_parallel_scaling(c: &mut Criterion) {
    let mut group = c.benchmark_group(format!("parallel_scaling_{}", Workload::Display.id()));
    for threads in [1, 2, 4, 8] {
        let options = DecodeOptions {
            threads,
            ..DecodeOptions::default()
        };
        let fixture = Workload::Display
            .prepare(SLO_RECORDS, &options)
            .expect("validate parallel fixture");
        group.throughput(Throughput::Bytes(fixture.data.len() as u64));
        group.bench_function(BenchmarkId::new("threads", threads), |b| {
            b.iter(|| decode_stream(&fixture, &options));
        });
    }
    group.finish();
}

/// Zoned-preservation decode cost comparison (#990).
///
/// Relocated from a single-sample `Instant` ratio in the ordinary test suite:
/// criterion supplies repeated measurements and variance, and the governed
/// noise/budget policy in `bench-report gate` applies. Both modes decode the
/// same 5×S9(9) record; outputs are verified once up front so the benchmark
/// measures conversion cost, not divergent behavior.
fn bench_decode_zoned_preserve(c: &mut Criterion) {
    const ZONED_COPYBOOK: &str = r"
       01  ZONED-RECORD.
           05  FIELD-01            PIC S9(9).
           05  FIELD-02            PIC S9(9).
           05  FIELD-03            PIC S9(9).
           05  FIELD-04            PIC S9(9).
           05  FIELD-05            PIC S9(9).
";
    let schema = parse_copybook(ZONED_COPYBOOK).expect("zoned copybook parses");
    let mut data = Vec::new();
    for _field in 0..5 {
        for i in 0..8 {
            data.push(0xF0 + (i % 10) as u8);
        }
        data.push(0xF0);
    }

    let default_opts = DecodeOptions::default();
    let preserve_opts = DecodeOptions::default().with_preserve_zoned_encoding(true);
    let default_json = decode_record(&schema, &data, &default_opts).expect("default decodes");
    let preserve_json = decode_record(&schema, &data, &preserve_opts).expect("preserve decodes");
    assert_eq!(
        default_json.get("fields"),
        preserve_json.get("fields"),
        "preservation must not alter decoded values"
    );
    assert!(
        preserve_json.get("_encoding_metadata").is_some(),
        "preserve mode must emit zoned-encoding metadata"
    );

    let mut group = c.benchmark_group("decode_zoned_preserve");
    group.throughput(Throughput::Bytes(data.len() as u64));
    for (id, opts) in [("default", default_opts), ("preserve", preserve_opts)] {
        group.bench_with_input(BenchmarkId::new("mode", id), &opts, |b, opts| {
            b.iter(|| {
                let result = decode_record(black_box(&schema), black_box(&data), black_box(opts));
                let _ = black_box(result);
            });
        });
    }
    group.finish();
}

criterion_group!(
    benches,
    bench_decode_heavy,
    bench_decode_binary_heavy,
    bench_parse_copybook,
    bench_throughput_slo_validation,
    bench_parallel_scaling,
    bench_decode_zoned_preserve
);

criterion_main!(benches);
