// SPDX-License-Identifier: AGPL-3.0-or-later
//! Layout resolution and field offset calculation
//!
//! This module handles the computation of field byte offsets,
//! alignment padding, and REDEFINES cluster sizing.

use crate::dialect::{Dialect, effective_min_count};
use crate::feature_flags::{Feature, FeatureFlags};
use crate::internal::bounds;
use crate::{Error, ErrorCode, Field, FieldKind, Occurs, Result, Schema, TailODO, error::error};
use tracing::debug;

/// Maximum theoretical record size (16 MiB by default)
const MAX_RECORD_SIZE: u64 = 16 * 1024 * 1024;

/// Layout resolution context
#[derive(Debug, Default)]
struct LayoutContext {
    /// Every field placed so far, in declaration order.
    placed: Vec<PlacedField>,
    /// Track ODO arrays for tail validation
    odo_arrays: Vec<OdoInfo>,
}

/// A field whose offset has been resolved.
#[derive(Debug)]
struct PlacedField {
    name: String,
    path: String,
    offset: u64,
    /// Index of the enclosing group in [`LayoutContext::placed`].
    parent: Option<usize>,
}

/// The list of siblings being laid out.
#[derive(Debug, Clone, Copy)]
struct Scope {
    /// Index of the enclosing group in [`LayoutContext::placed`].
    parent: Option<usize>,
    /// Offset of the first byte of the scope.
    start: u64,
    /// Offset that SYNCHRONIZED boundaries are measured from: the start of the
    /// enclosing level-01 record.
    origin: u64,
    /// Whether an enclosing level-01 item carries SYNCHRONIZED.
    synchronized: bool,
}

/// Storage taken by a field or a list of siblings.
#[derive(Debug, Clone, Copy)]
struct Extent {
    /// Offset of the first byte after the storage, occurrences included.
    end: u64,
    /// Largest SYNCHRONIZED boundary required by any elementary item inside.
    alignment: u64,
}

/// Information about ODO arrays for validation
#[derive(Debug, Clone)]
struct OdoInfo {
    /// Path to the ODO array field
    array_path: String,
    /// Path to the counter field
    counter_path: String,
    /// Byte offset of the array
    array_offset: u64,
    /// Index of the array in [`LayoutContext::placed`]
    placed_index: usize,
    /// Maximum count for space allocation
    max_count: u32,
    /// Minimum count
    min_count: u32,
}

impl PlacedField {
    /// Whether a REDEFINES or DEPENDING ON reference can mean this field.
    ///
    /// Duplicate siblings are stored as `NAME__dupN`, but the copybook still
    /// refers to them as `NAME`.
    fn is_named(&self, reference: &str) -> bool {
        self.name == reference
            || self.path == reference
            || self
                .name
                .strip_prefix(reference)
                .and_then(|suffix| suffix.strip_prefix("__dup"))
                .is_some_and(|n| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
    }
}

impl LayoutContext {
    /// Find the offset that `field_name` redefines.
    ///
    /// COBOL requires the target to be a preceding item at the same level, so
    /// the nearest preceding sibling wins. An enclosing group is accepted next,
    /// then any other field, provided that only one matches.
    fn redefines_target(&self, target: &str, field_name: &str, scope: Scope) -> Result<u64> {
        let sibling = self
            .placed
            .iter()
            .rev()
            .find(|placed| placed.parent == scope.parent && placed.is_named(target));
        let enclosing = || {
            std::iter::successors(scope.parent, |&index| self.placed[index].parent)
                .map(|index| &self.placed[index])
                .find(|placed| placed.is_named(target))
        };

        let found = if let Some(placed) = sibling.or_else(enclosing) {
            placed
        } else {
            let mut matches = self.placed.iter().filter(|placed| placed.is_named(target));
            let first = matches.next().ok_or_else(|| {
                error!(
                    ErrorCode::CBKP001_SYNTAX,
                    "REDEFINES target '{}' not found for field '{}'", target, field_name
                )
            })?;
            if let Some(second) = matches.next() {
                return Err(error!(
                    ErrorCode::CBKP001_SYNTAX,
                    "REDEFINES target '{}' for field '{}' is ambiguous: it matches '{}' and '{}', and neither is at the same level",
                    target,
                    field_name,
                    first.path,
                    second.path
                ));
            }
            first
        };

        if found.offset < scope.start {
            return Err(error!(
                ErrorCode::CBKP001_SYNTAX,
                "REDEFINES target '{}' for field '{}' starts before the group that contains the field",
                target,
                field_name
            ));
        }
        Ok(found.offset)
    }
}

/// Resolve field layouts and compute byte offsets
///
/// This function implements the complete layout resolution algorithm including:
/// - Field byte offset calculation with SYNCHRONIZED alignment
/// - REDEFINES cluster sizing (max of all variants)
/// - OCCURS fixed arrays and ODO space allocation
/// - Alignment padding insertion and tracking
/// - Overflow protection with u64 arithmetic
///
/// The `dialect` parameter controls how ODO `min_count` is interpreted:
/// - `Normative`: `min_count` enforced as declared
/// - `ZeroTolerant`: `min_count` always treated as 0
/// - `OneTolerant`: `min_count` clamped to at least 1
///
/// Flag state comes from a fresh `FeatureFlags::from_env()` read performed
/// for this call only (#656 Phase D: no process-global state). Callers with
/// resolved configuration should prefer `resolve_layout_with_feature_flags`.
///
/// # Errors
/// Returns an error if field configuration is invalid or the record size exceeds limits.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn resolve_layout(schema: &mut Schema, dialect: Dialect) -> Result<()> {
    resolve_layout_with_feature_flags(schema, dialect, &FeatureFlags::from_env())
}

pub(crate) fn resolve_layout_with_feature_flags(
    schema: &mut Schema,
    dialect: Dialect,
    feature_flags: &FeatureFlags,
) -> Result<()> {
    let mut context = LayoutContext::default();

    let scope = Scope {
        parent: None,
        start: 0,
        origin: 0,
        synchronized: false,
    };
    let record_size = layout_siblings(&mut schema.fields, &mut context, scope)?.end;

    // The end of the layout includes every REDEFINES view and maximum ODO count.
    if record_size > MAX_RECORD_SIZE {
        return Err(error!(
            ErrorCode::CBKS141_RECORD_TOO_LARGE,
            "Theoretical maximum record size {} bytes exceeds limit of {} bytes",
            record_size,
            MAX_RECORD_SIZE
        ));
    }

    // Validate ODO constraints (counter existence, not tail position)
    validate_odo_constraints(&context)?;

    // ODO arrays are allocated at their maximum count, so `--format fixed` works
    // with ODO schemas using the max-count LRECL.
    schema.lrecl_fixed = Some(bounds::u64_to_u32(
        record_size,
        "fixed record length calculation",
    )?);

    // Detect and set tail ODO information (applying dialect to min_count)
    detect_tail_odo(schema, &context, dialect);
    apply_dialect_to_odo_arrays(&mut schema.fields, dialect);

    // Resolve RENAMES (level-66) aliases
    resolve_renames_aliases(&mut schema.fields, feature_flags)
}

/// Lay out sibling fields from the start of their scope.
///
/// Each field starts at the first byte not used by the fields before it. A
/// REDEFINES view starts at its target instead, and moves that byte forward only
/// when it is longer than the storage it overlays.
fn layout_siblings(
    fields: &mut [Field],
    context: &mut LayoutContext,
    scope: Scope,
) -> Result<Extent> {
    let mut extent = Extent {
        end: scope.start,
        alignment: 1,
    };
    for field in fields {
        let placed = layout_field(field, context, scope, extent.end)?;
        extent.end = extent.end.max(placed.end);
        extent.alignment = extent.alignment.max(placed.alignment);
    }
    Ok(extent)
}

/// Resolve layout for a single field and its children
fn layout_field(
    field: &mut Field,
    context: &mut LayoutContext,
    scope: Scope,
    next_free: u64,
) -> Result<Extent> {
    field.path = match scope.parent {
        Some(parent) => format!("{}.{}", context.placed[parent].path, field.name),
        None => field.name.clone(),
    };
    field.synchronized |= scope.synchronized;
    // SYNCHRONIZED on a level-01 group applies to every elementary item in it.
    let children_synchronized = field.synchronized && (field.level == 1 || scope.synchronized);

    let base = match &field.redefines_of {
        Some(target) => context.redefines_target(target, &field.name, scope)?,
        None => next_free,
    };
    // A level-01 or level-77 item is aligned storage of its own, so it takes no
    // slack bytes and restarts the boundaries for the items inside it.
    let origin = if matches!(field.level, 1 | 77) {
        base
    } else {
        scope.origin
    };
    let offset = origin
        + apply_alignment(
            base - origin,
            leading_alignment(field, children_synchronized),
        );
    field.sync_padding = if offset > base {
        Some(bounds::u64_to_u16(
            offset - base,
            "sync padding calculation",
        )?)
    } else {
        None
    };
    field.offset = bounds::u64_to_u32(offset, "field offset calculation")?;

    let placed_index = context.placed.len();
    context.placed.push(PlacedField {
        name: field.name.clone(),
        path: field.path.clone(),
        offset,
        parent: scope.parent,
    });

    let max_count = match &field.occurs {
        Some(Occurs::Fixed { count }) => *count,
        Some(Occurs::ODO {
            min,
            max,
            counter_path,
        }) => {
            context.odo_arrays.push(OdoInfo {
                array_path: field.path.clone(),
                counter_path: counter_path.clone(),
                array_offset: offset,
                placed_index,
                max_count: *max,
                min_count: *min,
            });
            *max
        }
        None => 1,
    };

    let (alignment, len) = if matches!(field.kind, FieldKind::Group) {
        let children = layout_siblings(
            &mut field.children,
            context,
            Scope {
                parent: Some(placed_index),
                start: offset,
                origin,
                synchronized: children_synchronized,
            },
        )?;
        let mut size = children.end - offset;
        if field.occurs.is_some() {
            // Slack bytes end each occurrence, so that every occurrence has the
            // same alignment as the first.
            size = apply_alignment(size, children.alignment);
        }
        (
            children.alignment,
            bounds::u64_to_u32(size, "group field length calculation")?,
        )
    } else {
        calculate_field_size_and_alignment(&field.kind, field.synchronized)
    };
    field.len = len;

    if field.occurs.is_some() && len == 0 {
        return Err(error!(
            ErrorCode::CBKP001_SYNTAX,
            "OCCURS field '{}' has no storage: it needs a PIC, a USAGE, or subordinate fields",
            field.path
        ));
    }

    // Two u32 factors cannot overflow u64, and `offset` fits in u32.
    Ok(Extent {
        end: offset + u64::from(len) * u64::from(max_count),
        alignment,
    })
}

/// Boundary required by the first elementary item of a field.
///
/// IBM places the slack bytes for a synchronized item that starts a group before
/// the group, not inside it.
fn leading_alignment(field: &Field, synchronized: bool) -> u64 {
    if matches!(field.kind, FieldKind::Group) {
        field
            .children
            .iter()
            .find(|child| !matches!(child.level, 66 | 88))
            .map_or(1, |child| leading_alignment(child, synchronized))
    } else {
        calculate_field_size_and_alignment(&field.kind, field.synchronized || synchronized).0
    }
}

/// Calculate field size and alignment requirements
///
/// Boundaries follow the IBM Enterprise COBOL SYNCHRONIZED rules: a halfword for
/// 2-byte binary items, a fullword for longer binary items (including 8-byte
/// ones) and COMP-1, and a doubleword for COMP-2.
fn calculate_field_size_and_alignment(kind: &FieldKind, synchronized: bool) -> (u64, u32) {
    let (size, natural_alignment) = match kind {
        FieldKind::Alphanum { len } => (*len, 1u64),
        FieldKind::ZonedDecimal {
            digits,
            sign_separate,
            ..
        } => {
            // SIGN SEPARATE adds an extra byte for the sign
            let base_size = u32::from(*digits);
            let size = if sign_separate.is_some() {
                base_size + 1 // Add 1 byte for separate sign
            } else {
                base_size
            };
            (size, 1u64)
        }
        FieldKind::BinaryInt { bits, .. } | FieldKind::BinaryDecimal { bits, .. } => {
            let bytes = u32::from(*bits) / 8;
            let alignment = if synchronized {
                u64::from(bytes.min(4))
            } else {
                1u64
            };
            (bytes, alignment)
        }
        FieldKind::PackedDecimal { digits, .. } => {
            // Packed decimal: ceil((digits + 1) / 2) bytes
            #[allow(clippy::manual_midpoint)] // This is ceiling division, not midpoint
            let bytes = (u32::from(*digits) + 2) / 2; // ceil((digits + 1) / 2)
            (bytes, 1u64)
        }
        FieldKind::Group => (0, 1u64), // Groups don't have inherent size
        FieldKind::Condition { .. } => (0, 1u64), // Level-88 fields don't consume storage
        FieldKind::Renames { .. } => (0, 1u64), // Level-66 fields don't consume storage
        FieldKind::EditedNumeric { width, .. } => (u32::from(*width), 1u64), // Phase E1: use display width
        FieldKind::FloatSingle => (4, if synchronized { 4u64 } else { 1u64 }),
        FieldKind::FloatDouble => (8, if synchronized { 8u64 } else { 1u64 }),
    };

    let alignment = if synchronized && natural_alignment > 1 {
        natural_alignment
    } else {
        1u64
    };

    (alignment, size)
}

/// Apply alignment to an offset
fn apply_alignment(offset: u64, alignment: u64) -> u64 {
    if alignment <= 1 {
        offset
    } else {
        offset.div_ceil(alignment) * alignment
    }
}

/// Validate ODO constraints with comprehensive error handling
fn validate_odo_constraints(context: &LayoutContext) -> Result<()> {
    for odo in &context.odo_arrays {
        // The nearest match declared before the array is the counter. A match
        // after the array is kept only to report the ordering problem below.
        let (before, after) = context.placed.split_at(odo.placed_index);
        let counter_offset = before
            .iter()
            .rev()
            .chain(after)
            .find(|placed| placed.is_named(&odo.counter_path))
            .map(|placed| placed.offset)
            .ok_or_else(|| {
                // Create comprehensive error for missing counter field
                Error::new(
                    ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                    format!(
                        "ODO counter field '{}' not found for array '{}'",
                        odo.counter_path, odo.array_path
                    ),
                )
                .with_context(crate::error::ErrorContext {
                    record_index: None,
                    field_path: Some(odo.array_path.clone()),
                    byte_offset: Some(odo.array_offset),
                    line_number: None,
                    details: Some(format!(
                        "counter_field={}, searched_paths=[{}]",
                        odo.counter_path,
                        context
                            .placed
                            .iter()
                            .map(|placed| placed.path.as_str())
                            .collect::<Vec<_>>()
                            .join(", ")
                    )),
                })
            })?;

        // Validate that counter precedes array (NORMATIVE)
        if counter_offset >= odo.array_offset {
            return Err(Error::new(
                ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                format!(
                    "ODO counter '{}' (offset {}) must precede array '{}' (offset {}) in byte order", 
                    odo.counter_path, counter_offset, odo.array_path, odo.array_offset
                )
            ).with_context(crate::error::ErrorContext {
                record_index: None,
                field_path: Some(odo.array_path.clone()),
                byte_offset: Some(odo.array_offset),
                line_number: None,
                details: Some(format!("counter_offset={}, array_offset={}, min_count={}, max_count={}", 
                                    counter_offset, odo.array_offset, odo.min_count, odo.max_count)),
            }));
        }

        debug!(
            "ODO validation passed: array='{}', counter='{}', array_offset={}, counter_offset={}",
            odo.array_path, odo.counter_path, odo.array_offset, counter_offset
        );
    }

    Ok(())
}

/// Detect and set tail ODO information
///
/// The `dialect` parameter controls how `min_count` is interpreted:
/// - `Normative`: `min_count` stored as declared
/// - `ZeroTolerant`: `min_count` stored as 0
/// - `OneTolerant`: `min_count` stored as max(1, declared)
fn detect_tail_odo(schema: &mut Schema, context: &LayoutContext, dialect: Dialect) {
    // Find the ODO array with the highest offset (tail position)
    if let Some(tail_odo) = context.odo_arrays.iter().max_by_key(|odo| odo.array_offset) {
        // Extract just the field name from the full path for consistency
        let array_field_name = tail_odo
            .array_path
            .split('.')
            .next_back()
            .unwrap_or(&tail_odo.array_path)
            .to_string();
        let counter_field_name = tail_odo
            .counter_path
            .split('.')
            .next_back()
            .unwrap_or(&tail_odo.counter_path)
            .to_string();

        // Apply dialect to min_count: this is where dialect affects runtime behavior
        let effective_min = effective_min_count(dialect, tail_odo.min_count);

        schema.tail_odo = Some(TailODO {
            counter_path: counter_field_name,
            min_count: effective_min,
            max_count: tail_odo.max_count,
            array_path: array_field_name,
        });
    }
}

/// Store the minimum in effect under `dialect` on every ODO array.
///
/// Each array carries its own minimum, so that it still applies when a
/// projection drops the other arrays.
fn apply_dialect_to_odo_arrays(fields: &mut [Field], dialect: Dialect) {
    for field in fields {
        if let Some(Occurs::ODO { min, .. }) = &mut field.occurs {
            *min = effective_min_count(dialect, *min);
        }
        apply_dialect_to_odo_arrays(&mut field.children, dialect);
    }
}

fn qname_parts(q: &str) -> Vec<&str> {
    q.split_whitespace()
        .filter(|part| !part.eq_ignore_ascii_case("OF"))
        .collect()
}

fn qname_matches_field(qname: &str, field: &crate::schema::Field) -> bool {
    let parts = qname_parts(qname);
    if parts.len() == 1 {
        return field.name.trim().eq_ignore_ascii_case(parts[0].trim());
    }

    let path_parts: Vec<&str> = field.path.split('.').collect();
    if parts.len() > path_parts.len() {
        return false;
    }

    parts
        .iter()
        .zip(path_parts.iter().rev())
        .all(|(requested, actual)| requested.eq_ignore_ascii_case(actual))
}

fn is_qualified_qname(q: &str) -> bool {
    qname_parts(q).len() > 1
}

fn qnames_equivalent(left: &str, right: &str) -> bool {
    let left_parts = qname_parts(left);
    let right_parts = qname_parts(right);
    left_parts.len() == right_parts.len()
        && left_parts
            .iter()
            .zip(right_parts.iter())
            .all(|(left, right)| left.eq_ignore_ascii_case(right))
}

fn find_sibling_index_by_qname(siblings: &[crate::schema::Field], qname: &str) -> Option<usize> {
    siblings
        .iter()
        .enumerate()
        .filter(|(_, f)| f.level != 66 && f.level != 88) // storage-bearing fields only
        .find(|(_, f)| qname_matches_field(qname, f))
        .map(|(i, _)| i)
}

/// Find a field anywhere in the tree by name (for RENAMES R2/R3 support).
/// Returns the enclosing groups from the outermost inwards, then the field.
fn find_field_chain<'a>(fields: &'a [Field], name: &str) -> Option<Vec<&'a Field>> {
    for field in fields {
        // Check current field (exclude non-storage: 66, 88)
        if field.level != 66 && field.level != 88 && qname_matches_field(name, field) {
            return Some(vec![field]);
        }

        if let Some(mut chain) = find_field_chain(&field.children, name) {
            chain.insert(0, field);
            return Some(chain);
        }
    }

    None
}

/// Apply the R4/R5 checks to a RENAMES target nested inside other groups.
///
/// An enclosing table matters because it repeats the target. An enclosing
/// REDEFINES view does not: the alias covers only the target's own storage.
fn validate_nested_renames_target(
    alias: &Field,
    target: &Field,
    enclosing: &[&Field],
    r4_r6_enabled: bool,
) -> Result<()> {
    if let Some(array) = enclosing
        .iter()
        .copied()
        .chain([target])
        .find(|field| field_is_occurs(field))
    {
        if field_is_odo(array) {
            return Err(error!(
                ErrorCode::CBKS612_RENAME_ODO_NOT_SUPPORTED,
                "RENAMES alias '{}' spans ODO array '{}'. This pattern is not supported.",
                alias.name,
                array.name
            ));
        }
        if !r4_r6_enabled {
            return Err(error!(
                ErrorCode::CBKS607_RENAME_CROSSES_OCCURS,
                "RENAMES alias '{}' crosses OCCURS boundary at field '{}'. Enable RenamesR4R6 feature flag to support this pattern.",
                alias.name,
                array.name
            ));
        }
        if !std::ptr::eq(array, target) {
            return Err(error!(
                ErrorCode::CBKS611_RENAME_PARTIAL_OCCURS,
                "RENAMES alias '{}' spans partial array elements. Only single-array RENAMES (FROM==THRU pointing to OCCURS field) is supported.",
                alias.name
            ));
        }
    }

    if !r4_r6_enabled && field_has_redefines(target) {
        return Err(error!(
            ErrorCode::CBKS609_RENAME_OVER_REDEFINES,
            "RENAMES alias '{}' spans REDEFINES field(s). Enable RenamesR4R6 feature flag to support this pattern.",
            alias.name
        ));
    }

    Ok(())
}

/// Collect all storage-bearing field paths from a group (recursive).
/// Used for R2/R3 RENAMES over groups/subtrees.
fn collect_storage_paths(field: &crate::schema::Field, paths: &mut Vec<String>) {
    // If this field has storage (not a group-only node), add its path
    if !matches!(field.kind, crate::schema::FieldKind::Group) {
        paths.push(field.path.clone());
    }

    // Recurse into children to collect their storage paths
    for child in &field.children {
        if child.level != 66 && child.level != 88 {
            collect_storage_paths(child, paths);
        }
    }
}

/// Check if a field is a REDEFINES field (has redefines_of set)
/// Used for R4 pattern detection
fn field_is_redefines(field: &crate::schema::Field) -> bool {
    field.redefines_of.is_some()
}

/// Check if a field or any of its descendants have REDEFINES
/// Used for R4 pattern detection
fn field_has_redefines(field: &crate::schema::Field) -> bool {
    // Check if this field is a REDEFINES field
    if field_is_redefines(field) {
        return true;
    }
    // Check if any child has REDEFINES
    for child in &field.children {
        if field_has_redefines(child) {
            return true;
        }
    }
    false
}

/// Check if a field is an OCCURS array (fixed or ODO)
/// Used for R5 pattern detection
fn field_is_occurs(field: &crate::schema::Field) -> bool {
    matches!(
        field.occurs,
        Some(Occurs::Fixed { .. } | Occurs::ODO { .. })
    )
}

/// Check if a field is an ODO array specifically
/// Used for R5 pattern detection (ODO is not supported even with feature flag)
fn field_is_odo(field: &crate::schema::Field) -> bool {
    matches!(field.occurs, Some(Occurs::ODO { .. }))
}

/// Count how many REDEFINES alternatives exist in a range of fields
/// Used for R4 pattern validation
fn count_redefines_alternatives(
    fields: &[crate::schema::Field],
    from_idx: usize,
    thru_idx: usize,
) -> usize {
    let mut count = 0;
    for f in &fields[from_idx..=thru_idx] {
        if field_has_redefines(f) {
            count += 1;
        }
    }
    count
}

/// Resolve RENAMES (level-66) aliases (post-order).
/// Current implementation: same-scope resolution + contiguous slice → (offset, length, members).
/// Extended to detect and reject R4-R6 patterns unless feature flag is enabled.
fn resolve_renames_aliases(
    fields: &mut [crate::schema::Field],
    feature_flags: &FeatureFlags,
) -> Result<()> {
    use crate::error::ErrorCode;
    use crate::schema::{FieldKind, ResolvedRenames};

    // Check if R4-R6 feature flag is enabled
    let r4_r6_enabled = feature_flags.is_enabled(Feature::RenamesR4R6);

    // 1) Recurse first (post-order)
    for f in fields.iter_mut() {
        if !f.children.is_empty() {
            resolve_renames_aliases(&mut f.children, feature_flags)?;
        }
    }

    // 2) Resolve at this scope
    let mut resolutions: Vec<(usize, u32, u32, Vec<String>)> = Vec::new();
    for (idx, field) in fields.iter().enumerate() {
        if let FieldKind::Renames {
            ref from_field,
            ref thru_field,
        } = field.kind
        {
            // Try sibling lookup first (R1/R2 case)
            let from_i_opt = find_sibling_index_by_qname(fields, from_field);
            let thru_i_opt = find_sibling_index_by_qname(fields, thru_field);

            // Check if this is a nested single-group RENAMES (R3 case)
            let is_nested_single_group = from_i_opt.is_none()
                && thru_i_opt.is_none()
                && qnames_equivalent(from_field, thru_field);

            if is_nested_single_group {
                // R3: Nested group RENAMES - find target anywhere in subtree
                let chain = find_field_chain(fields, from_field).unwrap_or_default();
                let (target_field, enclosing) = chain.split_last().ok_or_else(|| {
                    let code = if is_qualified_qname(from_field) {
                        ErrorCode::CBKS608_RENAME_QUALIFIED_NAME_NOT_FOUND
                    } else {
                        ErrorCode::CBKS601_RENAME_UNKNOWN_FROM
                    };
                    error!(
                        code,
                        "RENAMES nested target field '{}' not found", from_field
                    )
                })?;

                validate_nested_renames_target(field, target_field, enclosing, r4_r6_enabled)?;

                // R6 check: Level-88 fields are naturally excluded (non-storage)
                // No special handling needed - Level-88 is already excluded in collect_storage_paths

                // Compute offset, length, and members from target group
                let offset = target_field.offset;
                let length = target_field.effective_length();
                let mut members = Vec::new();
                collect_storage_paths(target_field, &mut members);

                // Store resolution for this alias
                resolutions.push((idx, offset, length, members));
                continue; // Skip to next field
            }

            // R1/R2: Same-scope RENAMES - use sibling lookup
            let from_i = from_i_opt.ok_or_else(|| {
                let code = if is_qualified_qname(from_field) {
                    ErrorCode::CBKS608_RENAME_QUALIFIED_NAME_NOT_FOUND
                } else {
                    ErrorCode::CBKS601_RENAME_UNKNOWN_FROM
                };
                error!(code, "RENAMES from field '{}' not found", from_field)
            })?;
            let thru_i = thru_i_opt.ok_or_else(|| {
                let code = if is_qualified_qname(thru_field) {
                    ErrorCode::CBKS608_RENAME_QUALIFIED_NAME_NOT_FOUND
                } else {
                    ErrorCode::CBKS602_RENAME_UNKNOWN_THRU
                };
                error!(code, "RENAMES thru field '{}' not found", thru_field)
            })?;

            if from_i > thru_i {
                return Err(error!(
                    ErrorCode::CBKS604_RENAME_REVERSED_RANGE,
                    "RENAMES from '{}' comes after thru '{}'", from_field, thru_field
                ));
            }

            // R5 check: Validate no OCCURS boundary (or ODO) within the range
            // This must be checked first before other validations
            for f in &fields[from_i..=thru_i] {
                if field_is_occurs(f) {
                    if field_is_odo(f) {
                        // R5: ODO arrays are not supported even with feature flag
                        return Err(error!(
                            ErrorCode::CBKS612_RENAME_ODO_NOT_SUPPORTED,
                            "RENAMES alias '{}' spans ODO array '{}'. This pattern is not supported.",
                            field.name,
                            f.name
                        ));
                    }
                    if !r4_r6_enabled {
                        // R5: OCCURS arrays are rejected when feature flag is disabled
                        return Err(error!(
                            ErrorCode::CBKS607_RENAME_CROSSES_OCCURS,
                            "RENAMES alias '{}' crosses OCCURS boundary at field '{}'. Enable RenamesR4R6 feature flag to support this pattern.",
                            field.name,
                            f.name
                        ));
                    }
                    // When feature flag is enabled, check for partial array span
                    if from_i != thru_i {
                        // R5: Partial array span is not supported even with feature flag
                        return Err(error!(
                            ErrorCode::CBKS611_RENAME_PARTIAL_OCCURS,
                            "RENAMES alias '{}' spans partial array elements. Only single-array RENAMES (FROM==THRU pointing to OCCURS field) is supported.",
                            field.name
                        ));
                    }
                    // R5: Single-array RENAMES is allowed when feature flag is enabled
                    // Continue with normal resolution
                }
            }

            // R4 check: Validate no REDEFINES within the range
            // This must be checked before group boundary validation
            if r4_r6_enabled {
                // When feature flag is enabled, check for multiple REDEFINES alternatives
                let redefines_count = count_redefines_alternatives(fields, from_i, thru_i);
                if redefines_count > 1 {
                    // R4: Multiple REDEFINES alternatives are not supported even with feature flag
                    return Err(error!(
                        ErrorCode::CBKS610_RENAME_MULTIPLE_REDEFINES,
                        "RENAMES alias '{}' spans multiple REDEFINES alternatives. Only single-alternative RENAMES is supported.",
                        field.name
                    ));
                }
                // R4: Single REDEFINES alternative is allowed when feature flag is enabled
                // Continue with normal resolution
            } else {
                // R4: REDEFINES are rejected when feature flag is disabled
                let redefines_count = count_redefines_alternatives(fields, from_i, thru_i);
                if redefines_count > 0 {
                    return Err(error!(
                        ErrorCode::CBKS609_RENAME_OVER_REDEFINES,
                        "RENAMES alias '{}' spans REDEFINES field(s). Enable RenamesR4R6 feature flag to support this pattern.",
                        field.name
                    ));
                }
            }

            // Helper: check if a field has storage-bearing children (not just level-88)
            let has_storage_children = |field: &Field| {
                field
                    .children
                    .iter()
                    .any(|child| child.level != 88 && child.level != 66)
            };

            // R2/R3 support: Detect single-group RENAMES (FROM==THRU and it's a group)
            // This is valid for same-scope groups (R2) and nested groups (R3)
            let is_single_group_rename = from_i == thru_i && has_storage_children(&fields[from_i]);

            // Validate no cross-branch: from/thru must not span across groups
            // UNLESS it's a single-group rename (R2/R3 case)
            if !is_single_group_rename {
                // Check if from is a group with storage-bearing children
                if has_storage_children(&fields[from_i]) {
                    return Err(error!(
                        ErrorCode::CBKS605_RENAME_FROM_CROSSES_GROUP,
                        "RENAMES from field '{}' is a group with storage-bearing children; cannot span groups",
                        from_field
                    ));
                }
                // Check if thru is a group with storage-bearing children
                if has_storage_children(&fields[thru_i]) {
                    return Err(error!(
                        ErrorCode::CBKS606_RENAME_THRU_CROSSES_GROUP,
                        "RENAMES thru field '{}' is a group with storage-bearing children; cannot span groups",
                        thru_field
                    ));
                }
                // Check if any field in between is a group with storage-bearing children (would create cross-branch)
                if from_i + 1 < thru_i {
                    for f in &fields[(from_i + 1)..thru_i] {
                        if has_storage_children(f) {
                            return Err(error!(
                                ErrorCode::CBKS605_RENAME_FROM_CROSSES_GROUP,
                                "RENAMES range from '{}' to '{}' crosses group boundary at field '{}'",
                                from_field,
                                thru_field,
                                f.name
                            ));
                        }
                    }
                }
            }

            // Validate byte-level contiguity for ranges. Positive gaps are invalid,
            // while overlapping offsets remain valid for supported REDEFINES layouts.
            // Level-88 conditions and level-66 aliases consume no storage and do not
            // interrupt the range.
            if !is_single_group_rename {
                let mut previous_storage_field: Option<&Field> = None;
                for current in &fields[from_i..=thru_i] {
                    if current.level == 66 || current.level == 88 {
                        continue;
                    }
                    if let Some(previous) = previous_storage_field {
                        let previous_end = u64::from(previous.offset) + u64::from(previous.len);
                        if u64::from(current.offset) > previous_end {
                            return Err(error!(
                                ErrorCode::CBKS603_RENAME_NOT_CONTIGUOUS,
                                "RENAMES alias '{}' has a byte gap between '{}' and '{}'",
                                field.name,
                                previous.name,
                                current.name
                            ));
                        }
                    }
                    previous_storage_field = Some(current);
                }
            }

            // Compute (offset, length) and members (storage-bearing only).
            let offset = fields[from_i].offset;
            let end_offset_u64 =
                u64::from(fields[thru_i].offset) + u64::from(fields[thru_i].effective_length());
            let length = end_offset_u64
                .checked_sub(u64::from(offset))
                .ok_or_else(|| {
                    // A REDEFINES view can end before the FROM field starts.
                    error!(
                        ErrorCode::CBKS604_RENAME_REVERSED_RANGE,
                        "RENAMES alias '{}': thru '{}' ends before from '{}' starts",
                        field.name,
                        thru_field,
                        from_field
                    )
                })?;
            let length = bounds::u64_to_u32(length, "RENAMES alias length calculation")?;

            // Collect members based on whether this is a single-group RENAMES (R2/R3) or range (R1)
            let mut members = Vec::new();
            if is_single_group_rename {
                // R2/R3: Single group RENAMES - collect storage paths from group's children
                collect_storage_paths(&fields[from_i], &mut members);
            } else {
                // R1: Range RENAMES - collect paths from the sibling range
                for field in &fields[from_i..=thru_i] {
                    let lvl = field.level;
                    if lvl != 66 && lvl != 88 {
                        // storage-bearing only (exclude non-storage fields: 66, 88)
                        members.push(field.path.clone());
                    }
                }
            }

            resolutions.push((idx, offset, length, members));
        }
    }

    // Second pass: apply resolutions
    for (idx, offset, length, members) in resolutions {
        fields[idx].resolved_renames = Some(ResolvedRenames {
            offset,
            length,
            members,
        });
    }

    Ok(())
}

#[cfg(test)]
#[allow(clippy::expect_used)]
#[allow(clippy::unwrap_used)]
#[allow(clippy::unwrap_used, clippy::expect_used)]
mod tests {
    use super::*;
    use crate::schema::{Field, FieldKind, Occurs};

    // Default dialect for tests (Normative = min_count enforced as declared)
    const TEST_DIALECT: Dialect = Dialect::Normative;

    #[test]
    fn test_simple_field_layout() {
        let mut schema = Schema::new();
        let field = Field::with_kind(1, "TEST-FIELD".to_string(), FieldKind::Alphanum { len: 10 });
        schema.fields.push(field);

        resolve_layout(&mut schema, TEST_DIALECT).unwrap();

        let field = &schema.fields[0];
        assert_eq!(field.offset, 0);
        assert_eq!(field.len, 10);
        assert_eq!(schema.lrecl_fixed, Some(10));
    }

    #[test]
    fn test_binary_field_alignment() {
        let mut schema = Schema::new();

        // Add a char field first to create misalignment
        let char_field =
            Field::with_kind(5, "CHAR-FIELD".to_string(), FieldKind::Alphanum { len: 1 });
        let mut record = Field::with_kind(1, "RECORD".to_string(), FieldKind::Group);
        record.children.push(char_field);

        // Add synchronized binary field
        let mut binary_field = Field::with_kind(
            5,
            "BINARY-FIELD".to_string(),
            FieldKind::BinaryInt {
                bits: 32,
                signed: false,
            },
        );
        binary_field.synchronized = true;
        record.children.push(binary_field);
        schema.fields.push(record);

        resolve_layout(&mut schema, TEST_DIALECT).unwrap();

        let char_field = &schema.fields[0].children[0];
        assert_eq!(char_field.offset, 0);
        assert_eq!(char_field.len, 1);

        let binary_field = &schema.fields[0].children[1];
        assert_eq!(binary_field.offset, 4); // Aligned to 4-byte boundary
        assert_eq!(binary_field.len, 4);
        assert_eq!(binary_field.sync_padding, Some(3)); // 3 padding bytes
    }

    #[test]
    fn test_occurs_fixed_array() {
        let mut schema = Schema::new();
        let mut field =
            Field::with_kind(1, "ARRAY-FIELD".to_string(), FieldKind::Alphanum { len: 5 });
        field.occurs = Some(Occurs::Fixed { count: 10 });
        schema.fields.push(field);

        resolve_layout(&mut schema, TEST_DIALECT).unwrap();

        let field = &schema.fields[0];
        assert_eq!(field.offset, 0);
        assert_eq!(field.len, 5); // Base field size
        assert_eq!(schema.lrecl_fixed, Some(50)); // 5 * 10
    }

    #[test]
    fn test_odo_array() {
        let mut schema = Schema::new();

        // Counter field
        let counter = Field::with_kind(
            1,
            "COUNTER".to_string(),
            FieldKind::ZonedDecimal {
                digits: 3,
                scale: 0,
                signed: false,
                sign_separate: None,
            },
        );
        schema.fields.push(counter);

        // ODO array field
        let mut array_field = Field::with_kind(
            1,
            "ARRAY-FIELD".to_string(),
            FieldKind::Alphanum { len: 10 },
        );
        array_field.occurs = Some(Occurs::ODO {
            min: 0,
            max: 5,
            counter_path: "COUNTER".to_string(),
        });
        schema.fields.push(array_field);

        resolve_layout(&mut schema, TEST_DIALECT).unwrap();

        let counter = &schema.fields[0];
        assert_eq!(counter.offset, 0);
        assert_eq!(counter.len, 3);

        let array_field = &schema.fields[1];
        assert_eq!(array_field.offset, 3);
        assert_eq!(array_field.len, 10); // Base field size

        // Should have tail ODO info
        assert!(schema.tail_odo.is_some());
        let tail_odo = schema.tail_odo.as_ref().unwrap();
        assert_eq!(tail_odo.counter_path, "COUNTER");
        assert_eq!(tail_odo.max_count, 5);

        // ODO schemas now have lrecl_fixed based on max_count allocation
        // counter(3) + max_count(5) * element(10) = 53
        assert_eq!(schema.lrecl_fixed, Some(53));
    }

    #[test]
    fn test_redefines_cluster_sizing() {
        let mut schema = Schema::new();

        // Original field
        let field_a = Field::with_kind(1, "FIELD-A".to_string(), FieldKind::Alphanum { len: 10 });
        schema.fields.push(field_a);

        // Shorter redefines
        let mut field_b =
            Field::with_kind(1, "FIELD-B".to_string(), FieldKind::Alphanum { len: 5 });
        field_b.redefines_of = Some("FIELD-A".to_string());
        schema.fields.push(field_b);

        // Longer redefines
        let mut field_c =
            Field::with_kind(1, "FIELD-C".to_string(), FieldKind::Alphanum { len: 15 });
        field_c.redefines_of = Some("FIELD-A".to_string());
        schema.fields.push(field_c);

        resolve_layout(&mut schema, TEST_DIALECT).unwrap();

        let field_a = &schema.fields[0];
        assert_eq!(field_a.offset, 0);
        assert_eq!(field_a.len, 10);

        let field_b = &schema.fields[1];
        assert_eq!(field_b.offset, 0); // Same offset as FIELD-A
        assert_eq!(field_b.len, 5);

        let field_c = &schema.fields[2];
        assert_eq!(field_c.offset, 0); // Same offset as FIELD-A
        assert_eq!(field_c.len, 15);

        // Total record size should be based on largest variant (15)
        assert_eq!(schema.lrecl_fixed, Some(15));
    }

    #[test]
    fn test_record_size_overflow() {
        let mut schema = Schema::new();

        // Create a field that would cause overflow
        let mut huge_field = Field::with_kind(
            1,
            "HUGE-FIELD".to_string(),
            FieldKind::Alphanum { len: u32::MAX },
        );
        huge_field.occurs = Some(Occurs::Fixed { count: 1000 });
        schema.fields.push(huge_field);

        let result = resolve_layout(&mut schema, TEST_DIALECT);
        assert!(result.is_err());
        assert!(matches!(
            result.unwrap_err().code,
            ErrorCode::CBKS141_RECORD_TOO_LARGE
        ));
    }

    #[test]
    fn test_odo_counter_validation() {
        let mut schema = Schema::new();

        // ODO array without counter field
        let mut array_field = Field::with_kind(
            1,
            "ARRAY-FIELD".to_string(),
            FieldKind::Alphanum { len: 10 },
        );
        array_field.occurs = Some(Occurs::ODO {
            min: 0,
            max: 5,
            counter_path: "NONEXISTENT".to_string(),
        });
        schema.fields.push(array_field);

        let result = resolve_layout(&mut schema, TEST_DIALECT);
        assert!(result.is_err());
        assert!(matches!(
            result.unwrap_err().code,
            ErrorCode::CBKS121_COUNTER_NOT_FOUND
        ));
    }

    #[test]
    fn test_packed_decimal_size() {
        let mut schema = Schema::new();

        // 7-digit packed decimal should be 4 bytes: ceil((7+1)/2) = 4
        let field = Field::with_kind(
            1,
            "PACKED-FIELD".to_string(),
            FieldKind::PackedDecimal {
                digits: 7,
                scale: 2,
                signed: true,
            },
        );
        schema.fields.push(field);

        resolve_layout(&mut schema, TEST_DIALECT).unwrap();

        let field = &schema.fields[0];
        assert_eq!(field.len, 4);
    }

    #[test]
    fn test_binary_width_mapping() {
        let mut schema = Schema::new();

        // Test different binary widths
        let test_cases = vec![
            (4, 16),  // ≤4 digits → 2 bytes (16 bits)
            (9, 32),  // 5-9 digits → 4 bytes (32 bits)
            (18, 64), // 10-18 digits → 8 bytes (64 bits)
        ];

        for (digits, expected_bits) in test_cases {
            let field = Field::with_kind(
                1,
                format!("BINARY-{}", digits),
                FieldKind::BinaryInt {
                    bits: expected_bits,
                    signed: false,
                },
            );
            schema.fields.push(field);
        }

        resolve_layout(&mut schema, TEST_DIALECT).unwrap();

        assert_eq!(schema.fields[0].len, 2); // 16 bits = 2 bytes
        assert_eq!(schema.fields[1].len, 4); // 32 bits = 4 bytes
        assert_eq!(schema.fields[2].len, 8); // 64 bits = 8 bytes
    }
}
