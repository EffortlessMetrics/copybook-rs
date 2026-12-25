<!-- SPDX-License-Identifier: AGPL-3.0-or-later -->
# copybook-arrow

> **Experimental, opt-in.** This crate is outside the stable core: its API,
> schema mapping, and output payloads may change in place. Build the CLI with
> `cargo build -p copybook-cli --features arrow`. Graduation criteria are tracked in
> `docs/stability/surface-registry.json` (#986).

Typed conversion layer between `copybook-rs` schemas/records and Apache Arrow/Parquet.

## What it does

- Convert `copybook_core::Schema` to Arrow schema (`cobol_schema_to_arrow`).
- Build typed Arrow record batches via `stream_to_batches` and `RecordBatchBuilder`.
- Write Arrow IPC and Parquet output (`write_ipc`, `write_parquet`).

Use complete fixed-length records. The streaming reader stops at an incomplete
final record. Avoid groups with `OCCURS` and numeric fields with `SIGN SEPARATE`
in the typed conversion path. Repeated groups can lose occurrences and
separate signs can be misread.

The legacy JSON-based API is still available (`json_to_schema`, `json_to_record_batch`,
`ArrowWriter`, `ParquetFileWriter`) but marked deprecated in favor of the typed API.

## Example

```rust
use copybook_arrow::{stream_to_batches, ArrowOptions};
use copybook_core::parse_copybook;
use std::io::Cursor;

let schema = parse_copybook("01 EMPLOYEE.\n   05 EMPLOYEE-ID PIC 9(9).\n   05 EMPLOYEE-NAME PIC X(20).\n")?;
let opts = ArrowOptions::default();

// One 29-byte CP037 record with employee ID 123456789 and a blank name.
let mut record = [0x40_u8; 29];
for (byte, digit) in record.iter_mut().zip(0xF1..=0xF9) {
    *byte = digit;
}
let source = Cursor::new(record);
let batches = stream_to_batches(source, &schema, &opts)?;
```

## Examples and CLI

- `examples/decode_to_arrow.rs` — decode a single record to Arrow structures.
- `examples/decode_to_parquet.rs` — decode and write Parquet with compression.
- `examples/batch_processing.rs` — batched write workflow.

## API docs

See [docs.rs/copybook-arrow](https://docs.rs/copybook-arrow) for full API reference.

## License

Licensed under **AGPL-3.0-or-later**. See [LICENSE](https://github.com/EffortlessMetrics/copybook-rs/blob/main/LICENSE).
