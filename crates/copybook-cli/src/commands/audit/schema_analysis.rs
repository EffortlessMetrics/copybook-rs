//! Copybook schema parsing and field analysis helpers.

use super::*;

pub(super) fn parse_copybook_schema(
    path: &Path,
    feature_flags: &FeatureFlags,
) -> AuditResult<Schema> {
    let copybook_text = fs::read_to_string(path)?;
    // #656 Phase D: CLI-resolved flags passed explicitly; no global state.
    Ok(copybook::core::parse_copybook_with_feature_flags(
        &copybook_text,
        &copybook::core::ParseOptions::default(),
        feature_flags,
    )?)
}

pub(super) fn collect_leaf_fields<'a>(fields: &'a [Field], out: &mut Vec<&'a Field>) {
    for field in fields {
        if field.children.is_empty() {
            out.push(field);
        } else {
            collect_leaf_fields(&field.children, out);
        }
    }
}

pub(super) fn map_field_type_name(field: &Field) -> String {
    match &field.kind {
        copybook::core::FieldKind::Alphanum { len } => format!("alphanum[{len}]"),
        copybook::core::FieldKind::ZonedDecimal { digits, .. } => {
            format!("zoned-decimal[{digits}]")
        }
        copybook::core::FieldKind::BinaryDecimal { bits, scale, .. } => {
            format!("binary-decimal[{bits},{scale}]")
        }
        copybook::core::FieldKind::BinaryInt { bits, .. } => format!("binary-int[{bits}]"),
        copybook::core::FieldKind::PackedDecimal { digits, .. } => {
            format!("packed-decimal[{digits}]")
        }
        copybook::core::FieldKind::Group => "group".to_string(),
        copybook::core::FieldKind::Condition { .. } => "condition".to_string(),
        copybook::core::FieldKind::Renames { .. } => "renames".to_string(),
        copybook::core::FieldKind::EditedNumeric { width, .. } => {
            format!("edited-numeric[{width}]")
        }
        copybook::core::FieldKind::FloatSingle => "float-single".to_string(),
        copybook::core::FieldKind::FloatDouble => "float-double".to_string(),
    }
}

pub(super) fn estimate_schema_bytes(schema: &Schema) -> (u64, u64, u64) {
    let mut display_bytes = 0u64;
    let mut comp3_bytes = 0u64;
    let mut total_bytes = 0u64;

    let mut fields = Vec::new();
    collect_leaf_fields(&schema.fields, &mut fields);
    for field in fields {
        let (display, comp3) = match &field.kind {
            FieldKind::Alphanum { len } => (*len as u64, 0),
            FieldKind::PackedDecimal { digits, .. } => (0, u64::from(*digits) / 2 + 1),
            FieldKind::BinaryInt { bits, .. } | FieldKind::BinaryDecimal { bits, .. } => {
                (0, u64::from(*bits) / 8)
            }
            FieldKind::ZonedDecimal { digits, .. } => (0, (u64::from(*digits) + 1) / 2),
            FieldKind::EditedNumeric { width, .. } => (*width as u64, 0),
            FieldKind::FloatSingle => (0, 4),
            FieldKind::FloatDouble => (0, 8),
            _ => (0, 0),
        };

        display_bytes += display;
        comp3_bytes += comp3;
        total_bytes += display + comp3;
    }

    if total_bytes == 0 {
        total_bytes = schema.lrecl_fixed.unwrap_or(128) as u64;
        display_bytes = (total_bytes * 80) / 100;
        comp3_bytes = total_bytes - display_bytes;
    }

    (display_bytes, comp3_bytes, total_bytes)
}

fn is_sensitive_field_name(name: &str) -> bool {
    let candidate = name.to_ascii_uppercase();
    candidate.contains("SSN")
        || candidate.contains("SOCIAL")
        || candidate.contains("PASSWORD")
        || candidate.contains("CREDIT")
        || candidate.contains("CARD")
        || candidate.contains("ACCOUNT")
        || candidate.contains("DOB")
        || candidate.contains("BIRTH")
        || candidate.contains("SALARY")
        || candidate.contains("BALANCE")
        || candidate.contains("ROUTING")
        || candidate.contains("TAX-ID")
        || candidate.contains("MEDICAL")
        || candidate.contains("PATIENT")
        || candidate.contains("DIAGNOSIS")
        || candidate.contains("PIN")
        || candidate.contains("ENCRYPT")
        || candidate.contains("SECRET")
}

pub(super) fn collect_sensitive_fields(schema: &Schema) -> Vec<String> {
    let mut sensitive = Vec::new();
    let mut leaf_fields = Vec::new();
    collect_leaf_fields(&schema.fields, &mut leaf_fields);

    for field in leaf_fields {
        if is_sensitive_field_name(&field.name) {
            sensitive.push(field.name.clone());
        }
    }

    sensitive
}

const MAX_SYNTHETIC_BENCHMARK_BYTES: usize = 64 * 1024 * 1024;

fn bounded_synthetic_records(record_size: usize, requested: usize) -> usize {
    let record_size = record_size.max(1);
    let max_records = (MAX_SYNTHETIC_BENCHMARK_BYTES / record_size).max(1);
    requested.max(1).min(max_records)
}

pub(super) fn generate_synthetic_benchmark_data(schema: &Schema, records: usize) -> Vec<u8> {
    // Fixed-format decode consumes whole LRECL records, so the synthetic
    // payload must be an exact multiple of the schema record length.
    let (_, _, estimated) = estimate_schema_bytes(schema);
    let record_size = schema
        .lrecl_fixed
        .and_then(|n| usize::try_from(n).ok())
        .filter(|n| *n > 0)
        .unwrap_or_else(|| usize::try_from(estimated).unwrap_or(usize::MAX).max(1));
    let total_records = bounded_synthetic_records(record_size, records);
    let total_bytes = record_size.saturating_mul(total_records);
    vec![0xF0; total_bytes]
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn synthetic_benchmark_data_is_bounded_for_large_fixed_records() {
        let schema = copybook::core::parse_copybook(
            "01 BIG.\n   05 PAYLOAD PIC X(1000) OCCURS 10000 TIMES.",
        )
        .expect("large fixed layout parses");
        let record_size = schema
            .lrecl_fixed
            .and_then(|n| usize::try_from(n).ok())
            .expect("fixed layout has LRECL");
        assert!(record_size > MAX_SYNTHETIC_BENCHMARK_BYTES / 512);
        let records = bounded_synthetic_records(record_size, 512);
        assert_eq!(records, MAX_SYNTHETIC_BENCHMARK_BYTES / record_size);
        assert!(
            record_size.saturating_mul(records) <= MAX_SYNTHETIC_BENCHMARK_BYTES,
            "bounded allocation stays within the cap"
        );
        assert_eq!(bounded_synthetic_records(4, 512), 512);
    }
}
