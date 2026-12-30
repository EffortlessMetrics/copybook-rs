// SPDX-License-Identifier: AGPL-3.0-or-later
//! Core parsing and schema types for COBOL copybooks
//!
//! This crate provides the fundamental types and parsing logic for COBOL copybook
//! processing, including AST construction, layout resolution, and schema validation.
//!

#![cfg_attr(not(test), deny(clippy::unwrap_used, clippy::expect_used))]
#![cfg_attr(
    test,
    allow(
        clippy::expect_used,
        clippy::unwrap_used,
        clippy::panic,
        clippy::duplicated_attributes
    )
)]
// Allow missing inline for public methods in this library - too many methods to inline individually
#![allow(clippy::missing_inline_in_public_items)]
#![allow(clippy::missing_errors_doc)]
#![allow(clippy::missing_panics_doc)]
#![allow(clippy::format_push_string)]
#![allow(clippy::uninlined_format_args)]
#![allow(clippy::match_same_arms)]
#![allow(clippy::module_name_repetitions)]
#![allow(clippy::too_many_lines)]
#![allow(clippy::must_use_candidate)]
#![allow(clippy::collapsible_else_if)]
#![allow(clippy::unused_self)]
#![allow(clippy::doc_markdown)]
#![allow(clippy::unnecessary_wraps)]
#![allow(clippy::cast_possible_wrap)]
#![allow(clippy::bool_to_int_with_if)]
#![allow(clippy::cast_lossless)]
#![allow(clippy::cast_sign_loss)]
#![allow(clippy::assigning_clones)]
#![allow(clippy::cast_possible_truncation)]
#![allow(clippy::manual_midpoint)]
#![allow(clippy::redundant_closure_for_method_calls)]
#![allow(clippy::single_match_else)]
#![allow(clippy::ignored_unit_patterns)]

//! ## Key Features
//!
//! ### Enhanced COBOL Support
//! - **Level-88 Condition Values**: Full support for condition name definitions with VALUE clauses
//! - **Binary Width Syntax**: Support for explicit `BINARY(n)` widths of 2, 4 and 8 bytes
//! - **Comprehensive Numeric Types**: Full parsing of zoned, packed, and binary field definitions
//! - **Recursion Limits**: Parser protection against deeply nested or malformed copybooks
//! - **Error Context**: Detailed error reporting with field paths and source locations
//!
//! ### Schema Generation
//! - **Field Hierarchy**: Complete representation of COBOL data structures with Level-88 conditions
//! - **Layout Resolution**: Accurate byte offset and size calculations
//! - **Structural Validation**: Comprehensive checks for ODO positioning, Level-88 placement, REDEFINES compatibility
//!
//! ### Parser Improvements
//! - **Robustness**: Enhanced handling of edge cases and malformed input
//! - **Performance**: Efficient parsing with minimal memory allocation
//! - **Standards Compliance**: Adherence to COBOL copybook syntax standards
//! - **Safety**: Zero unsafe code with comprehensive validation
//!
//! ## Usage Example
//!
//! ```rust
//! use copybook_core::{parse_copybook, parse_copybook_with_options, ParseOptions, FieldKind};
//!
//! // Parse a copybook with Level-88 condition values
//! let copybook_text = r#"
//!        01  CUSTOMER-RECORD.
//!            05  CUSTOMER-STATUS     PIC X(1).
//!                88  STATUS-ACTIVE   VALUE 'A'.
//!                88  STATUS-INACTIVE VALUE 'I'.
//!                88  STATUS-PENDING  VALUE 'P'.
//!            05  CUSTOMER-ID         PIC 9(6).
//!            05  ORDER-COUNT         PIC 9(3).
//!            05  ORDERS OCCURS 1 TO 100 TIMES
//!                    DEPENDING ON ORDER-COUNT.
//!                10  ORDER-ID        PIC 9(8).
//!                88  RUSH-ORDER      VALUE 99999999.
//! "#;
//!
//! // Parse with default options and handle any errors gracefully
//! let schema_default = match parse_copybook(copybook_text) {
//!     Ok(schema) => schema,
//!     Err(error) => {
//!         eprintln!("Failed to parse copybook: {error}");
//!         return;
//!     }
//! };
//! println!(
//!     "Default parsing produced {} top-level fields",
//!     schema_default.fields.len()
//! );
//!
//! // Parse with custom options for enhanced validation
//! let options = ParseOptions {
//!     allow_inline_comments: true,
//!     strict: true,
//!     ..Default::default()
//! };
//! let schema_strict = match parse_copybook_with_options(copybook_text, &options) {
//!     Ok(schema) => schema,
//!     Err(error) => {
//!         eprintln!("Strict parsing failed: {error}");
//!         return;
//!     }
//! };
//!
//! // Examine the parsed schema including Level-88 conditions
//! for field in &schema_strict.fields {
//!     match &field.kind {
//!         FieldKind::Condition { values } => {
//!             println!("Level-88 condition '{}' with values: {:?}", field.name, values);
//!         }
//!         FieldKind::Group => {
//!             println!("Group field: {}", field.name);
//!         }
//!         _ => {
//!             println!(
//!                 "Data field: {} (offset: {}, size: {})",
//!                 field.name, field.offset, field.len
//!             );
//!         }
//!     }
//! }
//! ```

/// Dialect contract for ODO `min_count` semantics (Normative, ZeroTolerant, OneTolerant).
pub mod dialect;
/// Re-export of all error types from [`copybook_error`].
pub mod error {
    pub use copybook_error::*;
}
/// Source-to-source compatibility findings and report contract.
pub mod compat_compare;
/// Compile-time and runtime feature flag governance.
pub mod feature_flags;
/// Crate-internal semantic helpers; no public API surface.
pub(crate) mod internal;
/// Layout resolution: byte offsets, REDEFINES, and OCCURS DEPENDING ON.
pub mod layout;
/// Lexical analysis of COBOL copybook source text.
pub mod lexer;
/// Recursive-descent parser producing the [`Schema`] AST from tokens.
pub mod parser;
/// PICTURE clause analysis and field-size computation.
pub mod pic;
/// Field projection for selective decode/encode (`--select`).
pub mod projection;
/// Core schema types: [`Schema`], [`Field`], [`FieldKind`], and related structures.
pub mod schema;
/// Resolved-schema compatibility: layout diffs between two copybooks.
pub mod schema_diff;
/// Path-independent source bundle identity for copybook provenance.
pub mod source_bundle;
/// COBOL feature support matrix and status registry.
pub mod support_matrix;

pub use dialect::Dialect;
pub use error::{Error, ErrorCode, ErrorContext, Result};
pub use feature_flags::{Feature, FeatureCategory, FeatureFlags, FeatureFlagsHandle, all_features};
pub use parser::ParseOptions;
pub use projection::project_schema;
pub use schema::{Field, FieldKind, Occurs, Schema, SignPlacement, SignSeparateInfo, TailODO};
pub use source_bundle::{
    BundleError, DialectProvenance, EffectiveDialect, IncludeEdge, IncludeSupport,
    LineEndingHandling, SourceBundle, SourceUnit, TextPolicy, logical_id_for_path,
    resolve_effective_dialect,
};

/// Parse a COBOL copybook into a structured schema
///
/// # Examples
///
/// ```
/// use copybook_core::parse_copybook;
///
/// let schema = parse_copybook("01 REC.\n   05 FLD PIC X(10).").unwrap();
/// assert_eq!(schema.fields.len(), 1);
/// assert_eq!(schema.fields[0].name, "REC");
/// assert_eq!(schema.lrecl_fixed, Some(10));
/// ```
///
/// # Errors
/// Returns an error if the copybook contains syntax errors or unsupported features.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn parse_copybook(text: &str) -> Result<Schema> {
    parser::parse(text)
}

/// Parse a COBOL copybook with specific options
///
/// # Examples
///
/// ```
/// use copybook_core::{parse_copybook_with_options, ParseOptions, Dialect};
///
/// let options = ParseOptions {
///     dialect: Dialect::ZeroTolerant,
///     ..ParseOptions::default()
/// };
/// let schema = parse_copybook_with_options(
///     "01 REC.\n   05 CNT PIC 9.\n   05 ARR OCCURS 0 TO 5 DEPENDING ON CNT PIC X(3).",
///     &options,
/// ).unwrap();
/// assert_eq!(schema.lrecl_fixed, Some(16)); // 1 + 5*3
/// ```
///
/// # Errors
/// Returns an error if the copybook contains syntax errors or unsupported features.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn parse_copybook_with_options(text: &str, options: &ParseOptions) -> Result<Schema> {
    parser::parse_with_options(text, options)
}

/// Parse a COBOL copybook with specific options and feature flags
///
/// SIGN SEPARATE, COMP-1, and COMP-2 are stable behavior and parse
/// unconditionally (#656 Phase C); remaining flags (e.g. `RenamesR4R6`)
/// still gate their respective behaviors.
///
/// # Examples
///
/// ```
/// use copybook_core::{parse_copybook_with_feature_flags, ParseOptions, FeatureFlags, Feature};
///
/// let options = ParseOptions::default();
/// let mut feature_flags = FeatureFlags::default();
/// feature_flags.disable(Feature::RenamesR4R6);
/// let source = "01 AMOUNT PIC S9(5) SIGN IS LEADING SEPARATE.";
/// assert!(parse_copybook_with_feature_flags(source, &options, &feature_flags).is_ok());
/// ```
///
/// # Errors
/// Returns an error if the copybook contains syntax errors or unsupported features.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn parse_copybook_with_feature_flags(
    text: &str,
    options: &ParseOptions,
    feature_flags: &FeatureFlags,
) -> Result<Schema> {
    parser::parse_with_feature_flags(text, options, feature_flags)
}
