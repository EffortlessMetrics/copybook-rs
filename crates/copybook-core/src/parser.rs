// SPDX-License-Identifier: AGPL-3.0-or-later
//! COBOL copybook parser
//!
//! This module implements the parsing logic for COBOL copybooks,
//! including lexical analysis and AST construction.

use crate::error::ErrorCode;
use crate::error::error;
use crate::feature_flags::FeatureFlags;
use crate::internal::collections::pop_or_error;
use crate::lexer::{Lexer, Token, TokenPos};
use crate::pic::PicClause;
use crate::schema::{Field, FieldKind, Occurs, Schema, SignPlacement, SignSeparateInfo};
use crate::{Error, Result};

mod field;

/// Returns true if `s` is a valid COBOL data name (letter-start, alphanumeric + hyphen).
fn is_cobol_data_name(s: &str) -> bool {
    let mut chars = s.chars();
    match chars.next() {
        Some(c) if c.is_ascii_alphabetic() => {}
        _ => return false,
    }
    chars.all(|c| c.is_ascii_alphanumeric() || c == '-')
}

/// True for a word that stands for a literal in a VALUE clause (`ZERO` has its
/// own token).
fn is_figurative_constant(word: &str) -> bool {
    [
        "ALL",
        "HIGH-VALUE",
        "HIGH-VALUES",
        "LOW-VALUE",
        "LOW-VALUES",
        "NULL",
        "NULLS",
        "QUOTE",
        "QUOTES",
        "SPACE",
        "SPACES",
    ]
    .iter()
    .any(|constant| constant.eq_ignore_ascii_case(word))
}

/// True for a token that can start or continue a numeric literal: digits, signs
/// and the commas that the lexer keeps inside an edited picture. Numbers too
/// large for the lexer arrive as identifiers.
fn is_number_part(token: &Token) -> bool {
    match token {
        Token::Number(_) | Token::Level(_) | Token::Level66 | Token::Level77 | Token::Level88 => {
            true
        }
        Token::EditedPic(text) | Token::PicClause(text) | Token::Identifier(text) => text
            .bytes()
            .all(|b| b.is_ascii_digit() || matches!(b, b'+' | b'-' | b',')),
        _ => false,
    }
}

/// True for the exponent of a floating-point literal, such as `E3` or the `E`
/// of `E+3`.
fn is_exponent(token: &Token) -> bool {
    matches!(token, Token::Identifier(text) if text
        .strip_prefix(['E', 'e'])
        .is_some_and(|rest| rest.bytes().all(|b| b.is_ascii_digit() || b == b'-')))
}

/// True for a `B`-led identifier that continues a numeric PIC.
///
/// The lexer emits a blank-insertion run such as `B999`, `B9B9`, or
/// `B99CR` as a single `Identifier`. `B`, digits, repeated `B`, one implied
/// decimal `V` with a nonempty fractional run, and a trailing sign suffix
/// (`+`, `-`, `CR`, `DB`) qualify, so ordinary identifiers (including
/// `BALANCE`) still terminate PIC collection.
fn is_blank_insertion_pic_part(id: &str) -> bool {
    let mut chars = id.chars();
    if !matches!(chars.next(), Some('B' | 'b')) {
        return false;
    }
    let rest = chars.collect::<String>().to_ascii_uppercase();
    let rest = rest
        .strip_suffix('+')
        .or_else(|| rest.strip_suffix('-'))
        .unwrap_or(&rest);
    let body = rest
        .strip_suffix("CR")
        .or_else(|| rest.strip_suffix("DB"))
        .unwrap_or(rest);
    let (integer, fraction) = match body.split_once('V') {
        Some((integer, fraction)) => (integer, Some(fraction)),
        None => (body, None),
    };
    integer.chars().all(|c| c == 'B' || c.is_ascii_digit())
        && fraction.is_none_or(|digits| {
            !digits.is_empty() && digits.chars().all(|c| c == 'B' || c.is_ascii_digit())
        })
}

/// Extract a data name from a token, accepting `Identifier` directly and
/// `EditedPic`/`PicClause` when the text is a valid COBOL data name.
fn try_extract_data_name(token_pos: &TokenPos) -> Option<String> {
    match &token_pos.token {
        Token::Identifier(name) => Some(name.clone()),
        Token::EditedPic(text) | Token::PicClause(text) if is_cobol_data_name(text) => {
            Some(text.clone())
        }
        _ => None,
    }
}

/// Turn a completed field with storage-bearing children into a group.
///
/// Level-88 conditions are non-storage and do not promote their parent. A
/// group-level `COMP-1` or `COMP-2` applies to every elementary item below it;
/// that is not implemented, and dropping it here would change the layout.
fn promote_parent_to_group(field: &mut Field) -> Result<()> {
    if field.children.iter().all(|child| child.level == 88) {
        return Ok(());
    }

    if matches!(field.kind, FieldKind::FloatSingle | FieldKind::FloatDouble) {
        return Err(Error::new(
            ErrorCode::CBKP011_UNSUPPORTED_CLAUSE,
            format!(
                "Group-level USAGE on '{}' is not supported; put the usage on each elementary item",
                field.path
            ),
        ));
    }

    field.kind = FieldKind::Group;
    Ok(())
}

fn require_pic_repetition_adjacency(
    previous_end: Option<usize>,
    token: &TokenPos,
    part: &str,
) -> Result<()> {
    if previous_end == Some(token.span.start) {
        return Ok(());
    }
    Err(Error::new(
        ErrorCode::CBKP101_INVALID_PIC,
        format!("PIC repetition {part} must be attached to the preceding token"),
    ))
}

/// Parse a COBOL copybook text into a schema
///
/// # Errors
/// Returns an error if the copybook contains syntax errors or unsupported features.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn parse(text: &str) -> Result<Schema> {
    parse_with_options(text, &ParseOptions::default())
}

/// Parse a COBOL copybook text into a schema with specific options
///
/// # Errors
/// Returns an error if the copybook contains syntax errors or unsupported features.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn parse_with_feature_flags(
    text: &str,
    options: &ParseOptions,
    feature_flags: &FeatureFlags,
) -> Result<Schema> {
    parse_with_options_and_feature_flags(text, options, feature_flags)
}

/// Parse a COBOL copybook with explicit options and feature flags.
///
/// # Errors
/// Returns an error if the copybook contains syntax errors or unsupported features.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn parse_with_options_and_feature_flags(
    text: &str,
    options: &ParseOptions,
    feature_flags: &FeatureFlags,
) -> Result<Schema> {
    if text.trim().is_empty() {
        return Err(error!(ErrorCode::CBKP001_SYNTAX, "Empty copybook text"));
    }

    let tokens = Lexer::new_with_options(text, options).tokenize();
    let mut parser = Parser::with_options(tokens, options.clone(), feature_flags.clone());
    parser.parse_schema()
}

/// Parse a COBOL copybook text into a schema with specific options
///
/// Flag state comes from a fresh `FeatureFlags::from_env()` read performed
/// for this call only (#656 Phase D: no process-global state). Embedders
/// that resolve configuration themselves should prefer
/// [`parse_with_options_and_feature_flags`] with an explicit value.
/// The CLI always passes explicit flags; it never relies on this fallback.
///
/// # Errors
/// Returns an error if the copybook contains syntax errors or unsupported features.
#[inline]
#[must_use = "Handle the Result or propagate the error"]
pub fn parse_with_options(text: &str, options: &ParseOptions) -> Result<Schema> {
    parse_with_options_and_feature_flags(text, options, &FeatureFlags::from_env())
}

/// Options for controlling COBOL copybook parsing behavior.
///
/// Configures how the parser handles various COBOL dialect features,
/// comment styles, and validation strictness.
///
/// # Examples
///
/// ```
/// use copybook_core::ParseOptions;
/// use copybook_core::dialect::Dialect;
///
/// let opts = ParseOptions::new()
///     .with_strict(true)
///     .with_dialect(Dialect::ZeroTolerant)
///     .with_emit_filler(true);
/// ```
#[derive(Debug, Clone)]
#[allow(clippy::struct_excessive_bools)]
pub struct ParseOptions {
    /// Whether to emit FILLER fields in the parsed schema output.
    pub emit_filler: bool,
    /// Codepage identifier used for fingerprint calculation (e.g., `"cp037"`).
    pub codepage: String,
    /// Whether to allow COBOL-2002 inline comments (`*>`).
    pub allow_inline_comments: bool,
    /// Whether to run in strict mode with less error tolerance.
    pub strict: bool,
    /// Whether to enforce strict comment parsing rules.
    pub strict_comments: bool,
    /// Dialect for ODO `min_count` interpretation.
    pub dialect: crate::dialect::Dialect,
}

impl Default for ParseOptions {
    fn default() -> Self {
        Self {
            emit_filler: false,
            codepage: "cp037".to_string(),
            allow_inline_comments: true,
            strict: false,
            strict_comments: false,
            dialect: crate::dialect::Dialect::Normative,
        }
    }
}

impl ParseOptions {
    /// Create a new `ParseOptions` with default values.
    #[inline]
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Set whether to emit FILLER fields in the parsed schema output.
    #[inline]
    #[must_use]
    pub fn with_emit_filler(mut self, emit_filler: bool) -> Self {
        self.emit_filler = emit_filler;
        self
    }

    /// Set the codepage identifier used for fingerprint calculation.
    #[inline]
    #[must_use]
    pub fn with_codepage(mut self, codepage: impl Into<String>) -> Self {
        self.codepage = codepage.into();
        self
    }

    /// Set whether to allow COBOL-2002 inline comments (`*>`).
    #[inline]
    #[must_use]
    pub fn with_allow_inline_comments(mut self, allow: bool) -> Self {
        self.allow_inline_comments = allow;
        self
    }

    /// Set strict mode (less error tolerance).
    #[inline]
    #[must_use]
    pub fn with_strict(mut self, strict: bool) -> Self {
        self.strict = strict;
        self
    }

    /// Set whether to enforce strict comment parsing rules.
    #[inline]
    #[must_use]
    pub fn with_strict_comments(mut self, strict_comments: bool) -> Self {
        self.strict_comments = strict_comments;
        self
    }

    /// Set the dialect for ODO `min_count` interpretation.
    #[inline]
    #[must_use]
    pub fn with_dialect(mut self, dialect: crate::dialect::Dialect) -> Self {
        self.dialect = dialect;
        self
    }
}

/// Parser state for COBOL copybook parsing
struct Parser {
    tokens: Vec<TokenPos>,
    current: usize,
    options: ParseOptions,
    feature_flags: FeatureFlags,
}

impl Parser {
    fn with_options(
        tokens: Vec<TokenPos>,
        options: ParseOptions,
        feature_flags: FeatureFlags,
    ) -> Self {
        Self {
            tokens,
            current: 0,
            options,
            feature_flags,
        }
    }

    /// Parse the complete schema
    fn parse_schema(&mut self) -> Result<Schema> {
        // Skip any leading comments or empty lines
        self.skip_comments_and_newlines()?;

        // Parse all field definitions into a flat list first
        let mut flat_fields = Vec::new();
        while !self.is_at_end() {
            if let Some(field) = self.parse_field()? {
                flat_fields.push(field);
            }
            self.skip_comments_and_newlines()?;
        }

        if flat_fields.is_empty() {
            return Err(error!(
                ErrorCode::CBKP001_SYNTAX,
                "No valid field definitions found"
            ));
        }

        // Build hierarchical structure from flat fields
        let mut hierarchical_fields = self.build_hierarchy(flat_fields)?;

        // Disambiguate duplicate sibling names and recompute paths
        finalize_names_and_paths(&mut hierarchical_fields, None, self.options.emit_filler);

        // Validate the structure (REDEFINES targets, ODO constraints, etc.)
        self.validate_structure(&hierarchical_fields)?;

        // Create schema with fingerprint
        let mut schema = Schema::from_fields(hierarchical_fields);

        // Resolve field layouts and compute offsets (dialect affects ODO min_count)
        crate::layout::resolve_layout_with_feature_flags(
            &mut schema,
            self.options.dialect,
            &self.feature_flags,
        )?;

        self.calculate_schema_fingerprint(&mut schema);

        Ok(schema)
    }

    /// Build hierarchical structure from flat field list
    fn build_hierarchy(&mut self, mut flat_fields: Vec<Field>) -> Result<Vec<Field>> {
        if flat_fields.is_empty() {
            return Ok(Vec::new());
        }

        // Handle duplicate names and FILLER fields
        self.process_field_names(&mut flat_fields);

        // Build hierarchical structure using a stack-based approach
        let mut stack: Vec<Field> = Vec::new();
        let mut result: Vec<Field> = Vec::new();

        for mut field in flat_fields {
            // Set initial path
            field.path = field.name.clone();

            // Special handling for level-88 (condition values) and level-66 (RENAMES)
            if field.level == 88 {
                // Level-88 is a child of the immediately preceding field
                if let Some(parent) = stack.last_mut() {
                    field.path = format!("{}.{}", parent.path, field.name);
                    parent.children.push(field);
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        "Level-88 condition must follow a data field".to_string(),
                    ));
                }
                continue;
            }

            // Level-66 (RENAMES) is a non-storage sibling under the same parent group
            let is_renames = field.level == 66;

            // Special handling for RENAMES: close all scopes back to level-01
            if is_renames {
                // Level-66 should trigger closing of all open scopes (groups and leaf fields)
                // back to the level-01 record, just like encountering a new level-01 sibling would.
                // We pop fields and attach each to its parent as we go (like normal field processing),
                // stopping when we reach the level-01 record.
                while let Some(top) = stack.last() {
                    // Stop at level-01 (always keep it on stack)
                    if top.level == 1 {
                        break;
                    }

                    // Pop this field and attach it to its parent
                    let mut completed_field = pop_or_error(
                        &mut stack,
                        ErrorCode::CBKP001_SYNTAX,
                        "Parser stack underflow while attaching RENAMES",
                    )?;

                    promote_parent_to_group(&mut completed_field)?;

                    // Attach to parent (like normal field processing at lines 220-223)
                    if let Some(parent) = stack.last_mut() {
                        completed_field.path = format!("{}.{}", parent.path, completed_field.name);
                        parent.children.push(completed_field);
                    } else {
                        return Err(Error::new(
                            ErrorCode::CBKP001_SYNTAX,
                            "Level-66 RENAMES must be within a record group".to_string(),
                        ));
                    }
                }

                // Now attach the level-66 field itself as a sibling
                let parent = stack.last_mut().ok_or_else(|| {
                    Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        "Level-66 RENAMES must be within a record group".to_string(),
                    )
                })?;

                field.path = format!("{}.{}", parent.path, field.name);
                parent.children.push(field);
                continue;
            }

            // Level-77 is an independent item: like a new level-01 record, it
            // closes every open scope.
            let scope_level = if field.level == 77 { 1 } else { field.level };

            // Pop fields from stack that are at same or higher level (normal fields)
            while let Some(top) = stack.last() {
                if top.level >= scope_level {
                    let mut completed_field = pop_or_error(
                        &mut stack,
                        ErrorCode::CBKP001_SYNTAX,
                        "Parser stack underflow: expected field to pop but stack was empty",
                    )?;

                    promote_parent_to_group(&mut completed_field)?;

                    // Add to parent or result
                    if let Some(parent) = stack.last_mut() {
                        // Update path to include parent
                        completed_field.path = format!("{}.{}", parent.path, completed_field.name);
                        parent.children.push(completed_field);
                    } else {
                        result.push(completed_field);
                    }
                } else {
                    break;
                }
            }

            // Update path if we have a parent
            if let Some(parent) = stack.last() {
                field.path = format!("{}.{}", parent.path, field.name);
            }

            stack.push(field);
        }

        // Pop remaining fields from stack
        while let Some(mut field) = stack.pop() {
            promote_parent_to_group(&mut field)?;

            // Add to parent or result
            if let Some(parent) = stack.last_mut() {
                parent.children.push(field);
            } else {
                result.push(field);
            }
        }

        Ok(result)
    }

    /// Process field names for FILLER handling (on flat list before hierarchy)
    fn process_field_names(&mut self, fields: &mut [Field]) {
        for field in fields.iter_mut() {
            if field.name.to_uppercase() == "FILLER" {
                if self.options.emit_filler {
                    // Replace FILLER with _filler_<offset> (offset will be calculated later in layout resolution)
                    // For now, use a placeholder that will be updated
                    field.name = format!("_filler_{}", 0);
                } else {
                    // Keep FILLER name for now, will be filtered out in layout resolution
                    field.name = "FILLER".to_string();
                }
            }
        }
    }

    /// Validate the parsed structure
    fn validate_structure(&self, fields: &[Field]) -> Result<()> {
        // Validate REDEFINES targets
        self.validate_redefines(fields)?;

        // Validate ODO constraints
        self.validate_odo_constraints(fields)?;

        Ok(())
    }

    /// Validate REDEFINES relationships
    fn validate_redefines(&self, fields: &[Field]) -> Result<()> {
        let all_fields = Self::collect_all_fields(fields);

        for field in &all_fields {
            if let Some(ref target) = field.redefines_of {
                // Find the target field
                let target_found = all_fields
                    .iter()
                    .any(|f| f.name == *target || f.path == *target);

                if !target_found {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        format!(
                            "REDEFINES target '{}' not found for field '{}'",
                            target, field.name
                        ),
                    ));
                }
            }
        }

        Ok(())
    }

    /// Validate ODO constraints using hierarchical structure
    fn validate_odo_constraints(&self, fields: &[Field]) -> Result<()> {
        // Collect all fields for counter lookups
        let all_fields = Self::collect_all_fields(fields);

        self.validate_odo_in_siblings(fields, None, &all_fields, false)
    }

    /// Check if a field is inside a REDEFINES region by walking the path
    fn is_inside_redefines(&self, field_path: &str, all_fields: &[&Field]) -> bool {
        // Check all ancestor paths to see if any have redefines_of
        for ancestor in all_fields {
            if field_path.starts_with(&format!("{}.", ancestor.path))
                && ancestor.redefines_of.is_some()
            {
                return true;
            }
        }
        false
    }

    /// Recursively validate ODO constraints within a field group
    ///
    /// # Arguments
    /// * `field` - The field to validate
    /// * `all_fields` - All fields for counter lookups
    /// * `inside_occurs` - Whether we're already inside an OCCURS/ODO array
    fn validate_odo_in_group(
        &self,
        field: &Field,
        all_fields: &[&Field],
        inside_occurs: bool,
    ) -> Result<()> {
        // Check if this field is an ODO array
        if let Some(Occurs::ODO { counter_path, .. }) = &field.occurs {
            // O5: Check for nested ODO (ODO inside OCCURS/ODO)
            if inside_occurs {
                return Err(Error::new(
                    ErrorCode::CBKP022_NESTED_ODO,
                    format!(
                        "Nested ODO not supported: field '{}' has OCCURS DEPENDING ON inside another OCCURS/ODO array",
                        field.path
                    ),
                ));
            }

            // O6: Check for ODO inside REDEFINES region
            if self.is_inside_redefines(&field.path, all_fields) || field.redefines_of.is_some() {
                return Err(Error::new(
                    ErrorCode::CBKP023_ODO_REDEFINES,
                    format!(
                        "ODO over REDEFINES not supported: field '{}' has OCCURS DEPENDING ON inside a REDEFINES region",
                        field.path
                    ),
                ));
            }
            // Find the counter field
            let counter_field = all_fields
                .iter()
                .find(|f| f.name == *counter_path || f.path == *counter_path);

            if counter_field.is_none() {
                return Err(Error::new(
                    ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                    format!(
                        "ODO counter field '{}' not found for array '{}'",
                        counter_path, field.name
                    ),
                ));
            }

            // Validate that counter is not inside REDEFINES or ODO region
            if let Some(counter) = counter_field {
                if counter.redefines_of.is_some() {
                    return Err(Error::new(
                        ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                        format!(
                            "ODO counter '{}' cannot be inside a REDEFINES region",
                            counter_path
                        ),
                    ));
                }

                if self.is_inside_redefines(&counter.path, all_fields) {
                    return Err(Error::new(
                        ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                        format!(
                            "ODO counter '{}' cannot be inside a REDEFINES region",
                            counter_path
                        ),
                    ));
                }

                if counter.occurs.is_some() {
                    return Err(Error::new(
                        ErrorCode::CBKS121_COUNTER_NOT_FOUND,
                        format!(
                            "ODO counter '{}' cannot be inside an ODO region",
                            counter_path
                        ),
                    ));
                }
            }
        }

        // Determine if we're now inside an OCCURS/ODO region
        let child_inside_occurs = inside_occurs || field.occurs.is_some();

        self.validate_odo_in_siblings(
            &field.children,
            Some(field),
            all_fields,
            child_inside_occurs,
        )
    }

    /// Validate a sibling list (`parent` is `None` for the top-level items),
    /// including that no storage follows an ODO array. The array may end a
    /// sibling's subtree at any depth: whatever comes after that sibling still
    /// moves with the array's length.
    fn validate_odo_in_siblings(
        &self,
        siblings: &[Field],
        parent: Option<&Field>,
        all_fields: &[&Field],
        inside_occurs: bool,
    ) -> Result<()> {
        for (i, sibling) in siblings.iter().enumerate() {
            let mut later_storage = siblings
                .iter()
                .skip(i + 1)
                .filter(|later| self.is_storage_field(later));

            if matches!(sibling.occurs, Some(Occurs::ODO { .. })) && later_storage.next().is_some()
            {
                return Err(Error::new(
                    ErrorCode::CBKP021_ODO_NOT_TAIL,
                    match parent {
                        Some(parent) => format!(
                            "ODO array '{}' must be last storage field under '{}'",
                            sibling.path, parent.path
                        ),
                        None => format!(
                            "ODO array '{}' must be the last storage in the copybook",
                            sibling.path
                        ),
                    },
                ));
            }

            self.validate_odo_in_group(sibling, all_fields, inside_occurs)?;

            // A REDEFINES view shares the storage of an earlier sibling, so it
            // does not follow the array.
            if let Some(array) = Self::find_nested_odo(sibling)
                && let Some(later) = later_storage.find(|later| later.redefines_of.is_none())
            {
                return Err(Error::new(
                    ErrorCode::CBKP021_ODO_NOT_TAIL,
                    format!(
                        "ODO array '{}' must be last, but storage field '{}' follows '{}'",
                        array.path, later.path, sibling.path
                    ),
                ));
            }
        }

        Ok(())
    }

    /// Find an ODO array below `field`
    fn find_nested_odo(field: &Field) -> Option<&Field> {
        field.children.iter().find_map(|child| {
            if matches!(child.occurs, Some(Occurs::ODO { .. })) {
                Some(child)
            } else {
                Self::find_nested_odo(child)
            }
        })
    }

    /// Check if a field is a storage field (excludes level 88 and non-storage field types)
    fn is_storage_field(&self, field: &Field) -> bool {
        // Exclude level 88 (condition names)
        if field.level == 88 {
            return false;
        }

        // Check if field kind would have storage (independent of calculated length)
        match &field.kind {
            FieldKind::Group => {
                // Groups have storage if they have storage children or aren't just containers
                // For validation purposes, consider groups as having potential storage
                true
            }
            FieldKind::Alphanum { .. }
            | FieldKind::ZonedDecimal { .. }
            | FieldKind::BinaryInt { .. }
            | FieldKind::BinaryDecimal { .. }
            | FieldKind::PackedDecimal { .. }
            | FieldKind::EditedNumeric { .. }
            | FieldKind::FloatSingle
            | FieldKind::FloatDouble => true,
            FieldKind::Condition { .. } => false, // Level-88 fields don't have storage
            FieldKind::Renames { .. } => false,   // Level-66 fields don't have storage
        }
    }

    /// Collect all fields in a flat list
    fn collect_all_fields(fields: &[Field]) -> Vec<&Field> {
        let mut result = Vec::new();
        for field in fields {
            result.push(field);
            let children = Self::collect_all_fields(&field.children);
            result.extend(children);
        }
        result
    }

    /// Calculate schema fingerprint using SHA-256 including parse options
    fn calculate_schema_fingerprint(&self, schema: &mut Schema) {
        use sha2::{Digest, Sha256};

        // Use schema's canonical JSON representation
        let canonical_json = schema.create_canonical_json();

        // Create hasher and add canonical JSON
        let mut hasher = Sha256::new();
        hasher.update(canonical_json.as_bytes());

        // Add parse-specific options that affect fingerprint
        hasher.update(self.options.codepage.as_bytes());
        hasher.update([if self.options.emit_filler { 1 } else { 0 }]);

        // Compute final hash
        let result = hasher.finalize();
        schema.fingerprint = crate::schema::sha256_hex(&result);
    }

    /// Parse PIC clause
    fn parse_pic_clause(&mut self, field: &mut Field) -> Result<()> {
        // Collect PIC clause tokens - might be split across multiple tokens
        let mut pic_parts = Vec::new();

        // Track the starting line for same-line checks
        let token_line = self.current_token().map_or(0, |t| t.line);
        let mut previous_pic_end = self.current_token().map(|t| t.span.end);

        // First token should be a PIC clause or identifier
        match self.current_token() {
            Some(TokenPos {
                token: Token::PicClause(pic),
                ..
            }) => {
                pic_parts.push(pic.clone());
                self.advance();
            }
            Some(TokenPos {
                token: Token::EditedPic(pic),
                ..
            }) => {
                // Phase E1: Accept edited PIC and push to parts for parsing
                pic_parts.push(pic.clone());
                self.advance();
            }
            Some(TokenPos {
                token: Token::Identifier(id),
                ..
            }) => {
                // This might be part of a PIC clause like "S9(7)" followed by "V99"
                pic_parts.push(id.clone());
                self.advance();
            }
            Some(TokenPos {
                token: Token::Number(n),
                ..
            }) => {
                // Lexer tokenizes e.g. "999" as Number (priority 4 > PicClause priority 3)
                pic_parts.push(n.to_string());
                self.advance();
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Expected PIC clause after PIC keyword",
                ));
            }
        }

        // Track whether we're inside parentheses
        let mut paren_depth: i32 = 0;

        // Collect repetition count and sign indicators if present
        while let Some(token) = self.current_token() {
            match &token.token {
                Token::LeftParen => {
                    require_pic_repetition_adjacency(previous_pic_end, token, "opening `(`")?;
                    previous_pic_end = Some(token.span.end);
                    paren_depth += 1;
                    pic_parts.push("(".to_string());
                    self.advance();
                }
                Token::Number(n) if paren_depth > 0 => {
                    require_pic_repetition_adjacency(previous_pic_end, token, "count digits")?;
                    previous_pic_end = Some(token.span.end);
                    pic_parts.push(n.to_string());
                    self.advance();
                }
                Token::RightParen if paren_depth > 0 => {
                    require_pic_repetition_adjacency(previous_pic_end, token, "closing `)`")?;
                    previous_pic_end = Some(token.span.end);
                    paren_depth -= 1;
                    pic_parts.push(")".to_string());
                    self.advance();
                }
                Token::Comma => {
                    previous_pic_end = Some(token.span.end);
                    // Comma in edited PIC patterns like $ZZ,ZZZ.99
                    pic_parts.push(",".to_string());
                    self.advance();
                }
                Token::EditedPic(ep) => {
                    if pic_parts.last().is_some_and(|part| part.ends_with(')')) {
                        require_pic_repetition_adjacency(
                            previous_pic_end,
                            token,
                            "continued picture symbol",
                        )?;
                    }
                    previous_pic_end = Some(token.span.end);
                    // Continuation of edited PIC after comma/period
                    pic_parts.push(ep.clone());
                    self.advance();
                }
                Token::PicClause(pic) if token.line == token_line => {
                    if pic_parts.last().is_some_and(|part| part.ends_with(')')) {
                        require_pic_repetition_adjacency(
                            previous_pic_end,
                            token,
                            "continued PIC clause",
                        )?;
                    }
                    previous_pic_end = Some(token.span.end);
                    pic_parts.push(pic.clone());
                    self.advance();
                }
                Token::Period => {
                    // Period could be decimal point or sentence terminator.
                    // Only treat as decimal point if:
                    // 1. On the same line as the PIC start
                    // 2. The last part is NOT a closing paren (e.g., `PIC X(20).` → terminator)
                    // 3. Something follows on the same line that looks like more PIC
                    let t = token.clone();
                    let last_is_rparen = pic_parts
                        .last()
                        .is_some_and(|s| s == ")" || s.ends_with(')'));
                    if !last_is_rparen
                        && t.line == token_line
                        && let Some(next) = self.peek_next()
                    {
                        let is_pic_continuation = matches!(
                            next.token,
                            Token::Number(_)
                                | Token::PicClause(_)
                                | Token::EditedPic(_)
                                | Token::Identifier(_)
                        );
                        if next.line == token_line && is_pic_continuation {
                            previous_pic_end = Some(token.span.end);
                            pic_parts.push(".".to_string());
                            self.advance();
                            continue;
                        }
                    }
                    break;
                }
                Token::Number(n) => {
                    // Number outside parens on same line (e.g., "ZZZ9" split as EditedPic + Number)
                    let t = token.clone();
                    if t.line == token_line {
                        previous_pic_end = Some(token.span.end);
                        pic_parts.push(n.to_string());
                        self.advance();
                    } else {
                        break;
                    }
                }
                Token::Identifier(id) if id.starts_with('V') || id.starts_with('v') => {
                    previous_pic_end = Some(token.span.end);
                    pic_parts.push(id.clone());
                    self.advance();
                }
                // `B` / `B999` is blank insertion inside a numeric PIC. The
                // lexer returns the run as an identifier, and stopping here
                // would silently truncate `PIC 99B99` to `99`.
                Token::Identifier(id) if is_blank_insertion_pic_part(id) => {
                    require_pic_repetition_adjacency(previous_pic_end, token, id)?;
                    previous_pic_end = Some(token.span.end);
                    pic_parts.push(id.clone());
                    self.advance();
                }
                // Collect sign-related identifiers (CR, DB, etc.)
                Token::Identifier(id) => {
                    let id_upper = id.to_ascii_uppercase();
                    if id_upper == "CR" || id_upper == "DB" {
                        previous_pic_end = Some(token.span.end);
                        pic_parts.push(id.clone());
                        self.advance();
                    } else {
                        break;
                    }
                }
                _ => break,
            }
        }

        let unconsumed_pic_token = self.current_token().is_some_and(|token| {
            token.line == token_line
                && match &token.token {
                    Token::Identifier(id) => {
                        let id = id.to_ascii_uppercase();
                        id != "JUSTIFIED" && id != "JUST"
                    }
                    Token::PicClause(_) | Token::EditedPic(_) | Token::Number(_) => true,
                    _ => false,
                }
        });
        if paren_depth == 0
            && unconsumed_pic_token
            && let Some(token) = self.current_token()
        {
            return Err(Error::new(
                ErrorCode::CBKP101_INVALID_PIC,
                format!(
                    "Unexpected token after PIC clause: {:?}; the picture is incomplete or unsupported",
                    token.token
                ),
            ));
        }

        let pic_str = pic_parts.join("");
        let pic = PicClause::parse(&pic_str).map_err(|mut err| {
            if err.code == ErrorCode::CBKP001_SYNTAX {
                err.code = ErrorCode::CBKP101_INVALID_PIC;
            }
            err
        })?;

        field.kind = match pic.kind {
            crate::pic::PicKind::Alphanumeric => FieldKind::Alphanum {
                len: pic.digits as u32,
            },
            crate::pic::PicKind::NumericDisplay => FieldKind::ZonedDecimal {
                digits: pic.digits,
                scale: pic.scale,
                signed: pic.signed,
                sign_separate: None,
            },
            crate::pic::PicKind::Edited => {
                // Phase E2: Parse edited PIC into schema with scale
                FieldKind::EditedNumeric {
                    pic_string: pic_str.clone(),
                    width: pic.digits,
                    scale: pic.scale as u16,
                    signed: pic.signed,
                }
            }
        };

        Ok(())
    }

    /// Parse USAGE clause
    fn parse_usage_clause(&mut self, field: &mut Field) -> Result<()> {
        // Optional IS keyword
        self.skip_line_breaks();
        self.consume(&Token::Is);
        self.skip_line_breaks();

        match self.current_token() {
            Some(TokenPos {
                token: Token::Display,
                ..
            }) => {
                self.advance();
                // USAGE DISPLAY is the default, no change needed
            }
            Some(TokenPos {
                token: Token::Comp, ..
            }) => {
                self.advance();
                self.convert_to_binary_field(field)?;
            }
            Some(TokenPos {
                token: Token::Comp3,
                ..
            }) => {
                self.advance();
                self.convert_to_packed_field(field)?;
            }
            Some(TokenPos {
                token: Token::Comp1,
                ..
            }) => {
                // #656 Phase C: COMP-1 is stable behavior, parsed unconditionally.
                self.advance();
                field.kind = FieldKind::FloatSingle;
            }
            Some(TokenPos {
                token: Token::Comp2,
                ..
            }) => {
                // #656 Phase C: COMP-2 is stable behavior, parsed unconditionally.
                self.advance();
                field.kind = FieldKind::FloatDouble;
            }
            Some(TokenPos {
                token: Token::Binary,
                ..
            }) => {
                self.advance();
                self.convert_to_binary_field(field)?;
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Expected USAGE type after USAGE keyword",
                ));
            }
        }
        Ok(())
    }

    /// Parse REDEFINES clause
    fn parse_redefines_clause(&mut self, field: &mut Field) -> Result<()> {
        self.skip_line_breaks();
        let target = match self.current_token().and_then(try_extract_data_name) {
            Some(n) => {
                self.advance();
                n
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Expected field name after REDEFINES",
                ));
            }
        };

        field.redefines_of = Some(target);
        Ok(())
    }

    /// Parse OCCURS clause
    fn parse_occurs_clause(&mut self, field: &mut Field) -> Result<()> {
        self.skip_line_breaks();
        let min = match self.current_token() {
            Some(TokenPos {
                token: Token::Number(n),
                ..
            }) => {
                let min = *n;
                self.advance();
                min
            }
            // Accept Level tokens as numbers in OCCURS context (01-49 are lexed as Level)
            Some(TokenPos {
                token: Token::Level(n),
                ..
            }) => {
                let min = u32::from(*n);
                self.advance();
                min
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Expected number after OCCURS",
                ));
            }
        };

        // Check for TO keyword (range syntax)
        self.skip_line_breaks();
        let has_range = self.check(&Token::To);
        let max = if has_range {
            self.advance(); // consume TO
            self.skip_line_breaks();
            match self.current_token() {
                Some(TokenPos {
                    token: Token::Number(n),
                    ..
                }) => {
                    let max = *n;
                    self.advance();
                    max
                }
                // Accept Level tokens as numbers in OCCURS context (01-49 are lexed as Level)
                Some(TokenPos {
                    token: Token::Level(n),
                    ..
                }) => {
                    let max = u32::from(*n);
                    self.advance();
                    max
                }
                _ => {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        "Expected number after TO in OCCURS clause",
                    ));
                }
            }
        } else {
            min // If no TO, then min == max (fixed count)
        };

        // Skip optional TIMES keyword
        self.skip_line_breaks();
        self.consume(&Token::Times);

        self.skip_line_breaks();
        if self.consume(&Token::Depending) {
            self.skip_line_breaks();
            if !self.consume(&Token::On) {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Expected ON after DEPENDING",
                ));
            }

            self.skip_line_breaks();
            let counter_field = match self.current_token().and_then(try_extract_data_name) {
                Some(n) => {
                    self.advance();
                    n
                }
                _ => {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        "Expected field name after DEPENDING ON",
                    ));
                }
            };

            field.occurs = Some(Occurs::ODO {
                // Without `n TO`, the number is the maximum and COBOL assumes a
                // minimum of one.
                min: if has_range { min } else { min.min(1) },
                max,
                counter_path: counter_field,
            });
        } else {
            // No DEPENDING ON found
            if min != max {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Range syntax (min TO max) requires DEPENDING ON clause",
                ));
            }
            field.occurs = Some(Occurs::Fixed { count: min });
        }

        Ok(())
    }

    /// Skip line breaks and comments inside an entry
    fn skip_line_breaks(&mut self) {
        while self.check(&Token::Newline)
            || matches!(
                self.current_token().map(|t| &t.token),
                Some(Token::InlineComment(_))
            )
        {
            self.advance();
        }
    }

    /// Parse BLANK WHEN ZERO clause
    fn parse_blank_when_zero_clause(&mut self, field: &mut Field) -> Result<()> {
        self.skip_line_breaks();
        if !self.consume(&Token::When) {
            return Err(Error::new(
                ErrorCode::CBKP001_SYNTAX,
                "Expected WHEN after BLANK",
            ));
        }

        self.skip_line_breaks();
        if !self.consume(&Token::Zero) {
            return Err(Error::new(
                ErrorCode::CBKP001_SYNTAX,
                "Expected ZERO after BLANK WHEN",
            ));
        }

        field.blank_when_zero = true;
        Ok(())
    }

    /// Parse SIGN clause (`SIGN [IS] [LEADING|TRAILING] [SEPARATE]` or
    /// `SIGN [IS] SEPARATE [LEADING|TRAILING]`).
    fn parse_sign_clause(&mut self, field: &mut Field) -> Result<()> {
        // Optional IS keyword
        self.skip_line_breaks();
        self.consume(&Token::Is);

        // Parse SIGN clause components in either order:
        //   SIGN [IS] [SEPARATE] [LEADING|TRAILING]
        //   SIGN [IS] [LEADING|TRAILING] [SEPARATE]
        // COBOL's standard action for an omitted placement is trailing.
        let mut placement = SignPlacement::Trailing;
        let mut saw_placement = false;
        let mut saw_separate = false;

        for _ in 0..2 {
            self.skip_line_breaks();
            if self.consume(&Token::Separate) {
                if saw_separate {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        "Invalid SIGN clause syntax: duplicate SEPARATE",
                    ));
                }
                saw_separate = true;
                self.consume_word("CHARACTER");
                continue;
            }

            if self.consume(&Token::Leading) {
                if saw_placement {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        "Invalid SIGN clause syntax: duplicate LEADING/TRAILING",
                    ));
                }
                placement = SignPlacement::Leading;
                saw_placement = true;
                continue;
            }

            if self.consume(&Token::Trailing) {
                if saw_placement {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        "Invalid SIGN clause syntax: duplicate LEADING/TRAILING",
                    ));
                }
                placement = SignPlacement::Trailing;
                saw_placement = true;
                continue;
            }

            break;
        }

        if matches!(
            &field.kind,
            FieldKind::ZonedDecimal {
                sign_separate: Some(_),
                ..
            }
        ) {
            return Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                format!("Duplicate SIGN clause for '{}'", field.name),
            ));
        }

        if !saw_separate {
            // TRAILING without SEPARATE is the default sign position, so it
            // changes nothing. A group is an entry whose PIC is still to come,
            // or one whose items all have that default.
            if saw_placement
                && placement == SignPlacement::Trailing
                && matches!(
                    &field.kind,
                    FieldKind::ZonedDecimal { signed: true, .. } | FieldKind::Group
                )
            {
                return Ok(());
            }
            return Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                "SIGN clause without SEPARATE is supported only as TRAILING on a signed DISPLAY field",
            ));
        }

        // Validate that field is a numeric display field
        match &mut field.kind {
            FieldKind::ZonedDecimal {
                digits,
                scale,
                signed,
                sign_separate: _,
            } => {
                *signed = true;
                // Add sign separate info to the field
                let sign_separate_info = SignSeparateInfo { placement };
                // Update field kind to include sign separate info
                field.kind = FieldKind::ZonedDecimal {
                    digits: *digits,
                    scale: *scale,
                    signed: true,
                    sign_separate: Some(sign_separate_info),
                };
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    format!(
                        "SIGN SEPARATE clause can only be used with numeric display fields (PIC 9 or PIC S9), not field '{}'",
                        field.name
                    ),
                ));
            }
        }

        // Cannot combine SIGN SEPARATE with BLANK WHEN ZERO
        if field.blank_when_zero {
            return Err(Error::new(
                ErrorCode::CBKP001_SYNTAX,
                "SIGN SEPARATE clause cannot be combined with BLANK WHEN ZERO",
            ));
        }

        Ok(())
    }

    /// Parse Level-88 VALUE clause: literals and `THRU` ranges, separated by
    /// spaces, commas or line breaks
    fn parse_level88_value_clause(&mut self, field: &mut Field) -> Result<()> {
        let mut values: Vec<String> = Vec::new();

        self.skip_line_breaks();
        if !self.consume(&Token::Is) {
            self.consume_word("ARE");
        }

        let mut range_keyword = None;
        let mut last_is_range = false;
        loop {
            self.skip_line_breaks();
            // Without the period, the next entry's level number is no value.
            if range_keyword.is_none() && self.starts_data_entry() {
                break;
            }
            let literals = self.parse_literals()?;
            if literals.is_empty() {
                break;
            }
            for literal in literals {
                last_is_range = false;
                match (range_keyword.take(), values.last_mut()) {
                    (Some(keyword), Some(start)) => {
                        *start = format!("{start} {keyword} {literal}");
                        last_is_range = true;
                    }
                    _ => values.push(literal),
                }
            }

            self.skip_line_breaks();
            if !last_is_range {
                if self.consume(&Token::Through) {
                    range_keyword = Some("THROUGH");
                } else if self.consume(&Token::Thru) {
                    range_keyword = Some("THRU");
                }
            }
            if range_keyword.is_none() {
                // Optionally consume a comma before the next value
                self.consume(&Token::Comma);
            }
        }

        if let Some(range_keyword) = range_keyword {
            return Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                format!("Expected a literal after {range_keyword}"),
            ));
        }

        if values.is_empty() {
            return Err(Error::new(
                ErrorCode::CBKP001_SYNTAX,
                "Level-88 VALUE clause requires at least one value",
            ));
        }

        self.skip_false_phrase()?;

        // Set field kind to Condition
        field.kind = FieldKind::Condition { values };

        Ok(())
    }

    /// Skip an optional `[WHEN SET TO] FALSE [IS] literal` phrase. It names the
    /// value that `SET ... TO FALSE` stores, which is not a condition value.
    fn skip_false_phrase(&mut self) -> Result<()> {
        self.skip_line_breaks();
        let mut started = self.consume(&Token::When);
        if self.consume_word("SET") {
            started = true;
            self.skip_line_breaks();
            self.consume(&Token::To);
        }
        if self.consume_word("FALSE") {
            self.skip_line_breaks();
            self.consume(&Token::Is);
            self.skip_line_breaks();
            if self.parse_literals()?.is_empty() {
                return Err(
                    self.error_here(ErrorCode::CBKP001_SYNTAX, "Expected a literal after FALSE")
                );
            }
        } else if started {
            return Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                "Expected WHEN SET TO FALSE after the level-88 values",
            ));
        }
        Ok(())
    }

    /// Parse a qualified name (QNAME): `IDENT ((OF | IN) IDENT)*`
    ///
    /// `IN` is a synonym of `OF` and is stored as `OF`.
    fn parse_qualified_name(&mut self) -> Result<String> {
        let mut parts = Vec::new();

        // Parse first identifier
        match self.current_token().and_then(try_extract_data_name) {
            Some(n) => {
                parts.push(n);
                self.advance();
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Expected identifier in qualified name",
                ));
            }
        }

        // Parse optional "OF IDENT" or "IN IDENT" sequences
        loop {
            self.skip_line_breaks();
            match self.current_token() {
                Some(TokenPos {
                    token: Token::Identifier(name),
                    ..
                }) if ["OF", "IN"]
                    .iter()
                    .any(|qualifier| name.eq_ignore_ascii_case(qualifier)) =>
                {
                    self.advance(); // consume OF or IN
                    self.skip_line_breaks();
                    match self.current_token().and_then(try_extract_data_name) {
                        Some(n) => {
                            parts.push("OF".to_string());
                            parts.push(n);
                            self.advance();
                        }
                        _ => {
                            return Err(Error::new(
                                ErrorCode::CBKP001_SYNTAX,
                                "Expected identifier after OF or IN in qualified name",
                            ));
                        }
                    }
                }
                _ => break,
            }
        }

        Ok(parts.join(" "))
    }

    /// Parse Level-66 RENAMES clause
    ///
    /// Syntax: 66 NAME RENAMES from-field THROUGH|THRU thru-field.
    /// Field names can be qualified: `IDENT ((OF | IN) IDENT)*`
    fn parse_renames(&mut self, field: &mut Field) -> Result<()> {
        // Expect RENAMES keyword
        match self.current_token() {
            Some(TokenPos {
                token: Token::Renames,
                ..
            }) => {
                self.advance();
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "Expected RENAMES keyword after level-66 field name",
                ));
            }
        }

        // Parse from-field qualified name
        self.skip_line_breaks();
        let from_field = self.parse_qualified_name()?;

        let thru_field = if self.check(&Token::Through) || self.check(&Token::Thru) {
            self.advance();
            self.skip_line_breaks();
            self.parse_qualified_name()?
        } else {
            // R5 support uses single-field RENAMES without explicit THROUGH/THRU.
            from_field.clone()
        };

        // Set field kind to Renames
        field.kind = FieldKind::Renames {
            from_field,
            thru_field,
        };

        Ok(())
    }

    /// Skip VALUE clause (not needed for layout)
    ///
    /// Exactly one literal is skipped, so that whatever follows it is still
    /// parsed as a clause of its own (`VALUE ZERO COMP-3`).
    fn skip_value_clause(&mut self) -> Result<()> {
        self.advance(); // consume VALUE
        self.skip_line_breaks();
        self.consume(&Token::Is);
        self.skip_line_breaks();

        if self.parse_literals()?.is_empty() {
            return Err(
                self.error_here(ErrorCode::CBKP001_SYNTAX, "Expected a literal after VALUE")
            );
        }
        Ok(())
    }

    /// Parse a literal or figurative constant, or return an empty list without
    /// consuming anything when the current token does not start one
    ///
    /// The lexer splits literals such as `-1.25`, `X'00'` and `'it''s'` into
    /// several adjacent tokens. Only tokens that belong to the same literal are
    /// joined, so `'A'COMP-3` leaves the usage to be parsed as a clause.
    ///
    /// A comma between digits (`1,2,3`) separates values, and the lexer may
    /// hide it inside an edited picture (`9,99`), so numbers can yield several
    /// literals at once.
    fn parse_literals(&mut self) -> Result<Vec<String>> {
        if !self.starts_literal() {
            return Ok(Vec::new());
        }

        let mut text = String::new();
        let mut previous: Option<TokenPos> = None;
        let mut is_number = false;
        while let Some(token) = self.current_token().cloned() {
            if let Some(previous) = &previous {
                let continues = match (&previous.token, &token.token) {
                    (Token::StringLiteral(_), Token::StringLiteral(_)) => true,
                    // A typed literal such as `X'00'`
                    (Token::Identifier(prefix) | Token::PicClause(prefix), next) if !is_number => {
                        !is_figurative_constant(prefix) && matches!(next, Token::StringLiteral(_))
                    }
                    (_, Token::Period | Token::Comma) => is_number && self.is_decimal_point(),
                    (_, next) => is_number && (is_number_part(next) || is_exponent(next)),
                };
                if !continues || previous.span.end != token.span.start {
                    break;
                }
            } else {
                is_number = is_number_part(&token.token) || token.token == Token::Period;
            }

            match (previous.map(|previous| previous.token), &token.token) {
                // A valid literal never spans lines: column-7 continuations are
                // already joined. The closing quote of this one is missing, and
                // the text up to the next quote may hold whole entries.
                (_, Token::StringLiteral(value)) if value.contains('\n') => {
                    return Err(self.error_here(
                        ErrorCode::CBKP001_SYNTAX,
                        "Missing closing quote in a VALUE literal",
                    ));
                }
                (None, Token::StringLiteral(value)) => text.push_str(value),
                // A doubled quote stands for one quote character.
                (Some(Token::StringLiteral(_)), Token::StringLiteral(value)) => {
                    text.push('\'');
                    text.push_str(value);
                }
                (_, Token::Zero) => text.push_str("ZEROS"),
                // Leading zeros are significant after the decimal point.
                (Some(Token::Period), Token::Number(number)) => {
                    let width = token.span.len();
                    text.push_str(&format!("{number:0width$}"));
                }
                (_, other) => text.push_str(&other.to_string()),
            }
            previous = Some(token);
            self.advance();
        }

        if is_number {
            return Ok(text
                .split(',')
                .filter(|literal| !literal.is_empty())
                .map(str::to_string)
                .collect());
        }

        if text.eq_ignore_ascii_case("ALL")
            && matches!(
                previous.map(|token| token.token),
                Some(Token::Identifier(_))
            )
        {
            self.skip_line_breaks();
            // A second `ALL` is not a literal; not descending keeps this flat.
            let repeats_all = matches!(
                self.current_token().map(|t| &t.token),
                Some(Token::Identifier(word)) if word.eq_ignore_ascii_case("ALL")
            );
            if !repeats_all {
                let mut repeated = self.parse_literals()?;
                if let Some(first) = repeated.first_mut() {
                    *first = format!("ALL {first}");
                    return Ok(repeated);
                }
            }
        }
        Ok(vec![text])
    }

    /// Whether the current token is a level number followed by a data name
    fn starts_data_entry(&self) -> bool {
        matches!(
            self.current_token().map(|t| &t.token),
            Some(
                Token::Number(_)
                    | Token::Level(_)
                    | Token::Level66
                    | Token::Level77
                    | Token::Level88
            )
        ) && matches!(
            self.peek_next().map(|t| &t.token),
            Some(Token::Identifier(name)) if is_cobol_data_name(name)
                && !is_figurative_constant(name)
        )
    }

    /// Whether the current token starts a literal or a figurative constant
    fn starts_literal(&self) -> bool {
        let Some(current) = self.current_token() else {
            return false;
        };
        match &current.token {
            Token::StringLiteral(_)
            | Token::Number(_)
            | Token::Level(_)
            | Token::Level66
            | Token::Level77
            | Token::Level88
            | Token::Zero => true,
            Token::Period => self.is_decimal_point(),
            token @ (Token::Identifier(text) | Token::PicClause(text) | Token::EditedPic(text)) => {
                is_number_part(token)
                    || is_figurative_constant(text)
                    // A typed literal such as `X'00'`; its prefix has one or
                    // two letters.
                    || (text.len() <= 2
                        && text.bytes().all(|b| b.is_ascii_alphabetic())
                        && self.peek_next().is_some_and(|next| {
                            matches!(next.token, Token::StringLiteral(_))
                                && next.span.start == current.span.end
                        }))
            }
            _ => false,
        }
    }

    /// Whether the current period or comma is a decimal point, that is, directly
    /// followed by a digit, rather than punctuation
    fn is_decimal_point(&self) -> bool {
        let (Some(point), Some(next)) = (self.current_token(), self.peek_next()) else {
            return false;
        };
        point.span.end == next.span.start
            && match &next.token {
                Token::Number(_)
                | Token::Level(_)
                | Token::Level66
                | Token::Level77
                | Token::Level88 => true,
                Token::EditedPic(text) | Token::PicClause(text) | Token::Identifier(text) => {
                    text.starts_with(|c: char| c.is_ascii_digit())
                }
                _ => false,
            }
    }

    /// Parse the optional width in `BINARY(n)`, given in bytes, and return bits
    fn parse_explicit_binary_width(&mut self) -> Result<Option<u16>> {
        if !self.consume(&Token::LeftParen) {
            return Ok(None);
        }

        let bits = match self.current_token().map(|t| &t.token) {
            Some(Token::Number(2)) => 16,
            Some(Token::Number(4)) => 32,
            Some(Token::Number(8)) => 64,
            _ => {
                return Err(self.error_here(
                    ErrorCode::CBKP011_UNSUPPORTED_CLAUSE,
                    "Unsupported BINARY(n) width; the supported widths are 2, 4 and 8 bytes",
                ));
            }
        };
        self.advance();

        if !self.consume(&Token::RightParen) {
            return Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                "Expected ')' after the BINARY(n) width",
            ));
        }
        Ok(Some(bits))
    }

    /// Convert numeric field to binary
    fn convert_to_binary_field(&mut self, field: &mut Field) -> Result<()> {
        let explicit_bits = self.parse_explicit_binary_width()?;
        match &field.kind {
            FieldKind::ZonedDecimal {
                digits,
                signed,
                scale,
                ..
            } => {
                let inferred_bits = match digits {
                    1..=4 => 16,
                    5..=9 => 32,
                    10..=18 => 64,
                    _ => {
                        return Err(Error::new(
                            ErrorCode::CBKP001_SYNTAX,
                            format!("Binary field with {} digits not supported", digits),
                        ));
                    }
                };

                let bits = explicit_bits.unwrap_or(inferred_bits);
                field.kind = if *scale == 0 {
                    FieldKind::BinaryInt {
                        bits,
                        signed: *signed,
                    }
                } else if *scale > 0 && scale.unsigned_abs() <= *digits {
                    FieldKind::BinaryDecimal {
                        bits,
                        digits: *digits,
                        scale: *scale,
                        signed: *signed,
                    }
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKP011_UNSUPPORTED_CLAUSE,
                        "COMP/BINARY requires an integer or an implied decimal picture",
                    ));
                };
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "USAGE COMP/BINARY can only be applied to numeric fields",
                ));
            }
        }
        Ok(())
    }

    /// Convert numeric field to packed decimal
    fn convert_to_packed_field(&mut self, field: &mut Field) -> Result<()> {
        match &field.kind {
            FieldKind::ZonedDecimal {
                digits,
                scale,
                signed,
                ..
            } => {
                field.kind = FieldKind::PackedDecimal {
                    digits: *digits,
                    scale: *scale,
                    signed: *signed,
                };
            }
            _ => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    "USAGE COMP-3 can only be applied to numeric fields",
                ));
            }
        }
        Ok(())
    }

    /// Skip comments and newlines
    fn skip_comments_and_newlines(&mut self) -> Result<()> {
        while let Some(token) = self.current_token() {
            match &token.token {
                Token::InlineComment(_) => {
                    if self.options.strict_comments {
                        return Err(Error::new(
                            ErrorCode::CBKP001_SYNTAX,
                            "Inline comments (*>) are not allowed in strict mode",
                        ));
                    }
                    self.advance();
                }
                Token::Newline => {
                    self.advance();
                }
                _ => break,
            }
        }
        Ok(())
    }

    /// Get current token
    fn current_token(&self) -> Option<&TokenPos> {
        self.tokens.get(self.current)
    }

    /// Peek at the next token without advancing
    fn peek_next(&self) -> Option<&TokenPos> {
        self.tokens.get(self.current + 1)
    }

    /// Advance to next token
    fn advance(&mut self) {
        if !self.is_at_end() {
            self.current += 1;
        }
    }

    /// Check if we're at the end
    fn is_at_end(&self) -> bool {
        matches!(
            self.current_token().map(|t| &t.token),
            Some(Token::Eof) | None
        )
    }

    /// Check if current token matches the given token
    fn check(&self, token: &Token) -> bool {
        if let Some(current) = self.current_token() {
            std::mem::discriminant(&current.token) == std::mem::discriminant(token)
        } else {
            false
        }
    }

    /// Consume token if it matches, return true if consumed
    fn consume(&mut self, token: &Token) -> bool {
        if self.check(token) {
            self.advance();
            true
        } else {
            false
        }
    }
}

/// Disambiguate duplicate names among true siblings (post-hierarchy) and recompute paths.
///
/// Walks the hierarchical field tree. At each level, siblings sharing a name
/// get `__dup2`, `__dup3`, … suffixes. Paths are rebuilt from the parent path
/// after renaming so they stay consistent.
fn finalize_names_and_paths(fields: &mut [Field], parent_path: Option<&str>, emit_filler: bool) {
    use std::collections::HashMap;

    let mut counts: HashMap<String, u32> = HashMap::new();

    for field in fields.iter_mut() {
        // Skip FILLER fields that won't be emitted — they don't need unique names
        if field.name == "FILLER" && !emit_filler {
            field.path = match parent_path {
                Some(parent) => format!("{parent}.{}", field.name),
                None => field.name.clone(),
            };
            continue;
        }

        let base = field.name.clone();
        let count = counts.entry(base.clone()).or_insert(0);
        *count += 1;
        if *count > 1 {
            field.name = format!("{base}__dup{count}");
        }

        field.path = match parent_path {
            Some(parent) => format!("{parent}.{}", field.name),
            None => field.name.clone(),
        };
    }

    for field in fields.iter_mut() {
        let parent = field.path.clone();
        finalize_names_and_paths(&mut field.children, Some(&parent), emit_filler);
    }
}

#[cfg(test)]
#[allow(clippy::expect_used)]
#[allow(clippy::unwrap_used)]
#[allow(clippy::unwrap_used, clippy::expect_used, clippy::panic)]
mod tests {
    use super::*;

    #[test]
    fn test_simple_field_parsing() {
        let input = "01 CUSTOMER-ID PIC X(10).";
        let schema = parse(input)
            .map_err(|e| {
                Error::new(
                    ErrorCode::CBKS141_RECORD_TOO_LARGE,
                    format!("Failed to parse copybook: {}", e),
                )
            })
            .expect("Failed to parse copybook");

        assert_eq!(schema.fields.len(), 1);
        let field = &schema.fields[0];
        assert_eq!(field.name, "CUSTOMER-ID");
        assert_eq!(field.level, 1);
        assert!(matches!(field.kind, FieldKind::Alphanum { len: 10 }));
    }

    #[test]
    fn test_numeric_field_parsing() {
        let input = "01 AMOUNT PIC S9(7)V99.";

        // Debug: test tokenization
        let mut lexer = crate::lexer::Lexer::new(input);
        let tokens = lexer.tokenize();
        for (i, token) in tokens.iter().enumerate() {
            println!("Token {}: {:?}", i, token.token);
        }

        // Debug: test PIC parsing directly
        let pic_result = crate::pic::PicClause::parse("S9(7)V99");
        println!("PIC parse result: {:?}", pic_result);

        let schema = parse(input).unwrap();

        assert_eq!(schema.fields.len(), 1);
        let field = &schema.fields[0];
        assert_eq!(field.name, "AMOUNT");

        // Debug print the actual field kind
        println!("Field kind: {:?}", field.kind);

        assert!(matches!(
            field.kind,
            FieldKind::ZonedDecimal {
                digits: 9,
                scale: 2,
                signed: true,
                ..
            }
        ));
    }

    #[test]
    fn test_binary_field_parsing() {
        let input = "01 COUNT PIC 9(5) USAGE COMP.";
        let schema = parse(input).unwrap();

        assert_eq!(schema.fields.len(), 1);
        let field = &schema.fields[0];
        assert!(matches!(
            field.kind,
            FieldKind::BinaryInt {
                bits: 32,
                signed: false
            }
        ));
    }

    #[test]
    fn test_occurs_parsing() {
        let input = "01 ARRAY-FIELD PIC X(10) OCCURS 5 TIMES.";
        let schema = parse(input).unwrap();

        assert_eq!(schema.fields.len(), 1);
        let field = &schema.fields[0];
        assert!(matches!(field.occurs, Some(Occurs::Fixed { count: 5 })));
    }

    #[test]
    fn test_redefines_parsing() {
        let input = r"
01 FIELD-A PIC X(10).
01 FIELD-B REDEFINES FIELD-A PIC 9(10).
";
        let schema = parse(input).unwrap();

        assert_eq!(schema.fields.len(), 2);
        let field_b = &schema.fields[1];
        assert_eq!(field_b.redefines_of, Some("FIELD-A".to_string()));
    }

    #[test]
    fn test_edited_pic_acceptance() {
        // Phase E1: Edited PIC is now supported and should parse successfully
        // Note: Complex decimal patterns not yet supported; using simple pattern
        let input = "01 AMOUNT PIC ZZZZ.";
        let result = parse(input);

        assert!(result.is_ok(), "Edited PIC should parse successfully");
        let schema = result.unwrap();
        assert_eq!(schema.fields.len(), 1);
        assert!(matches!(
            schema.fields[0].kind,
            FieldKind::EditedNumeric { .. }
        ));
    }

    #[test]
    fn test_sign_clause_without_separate_rejected() {
        // SIGN LEADING without SEPARATE is invalid — overpunching is handled by S in PIC.
        // #656 Phase C: SIGN SEPARATE parses unconditionally; no flag can disable it.
        let input = "01 AMOUNT PIC S9(5) SIGN LEADING.";
        let result = parse(input);

        assert!(
            result.is_err(),
            "SIGN clause without SEPARATE should be rejected"
        );
        let error = result.unwrap_err();
        // SIGN SEPARATE is enabled by default; rejection is a syntax error, not feature-flag error
        assert_eq!(error.code, ErrorCode::CBKP001_SYNTAX);
    }

    #[test]
    fn test_sign_leading_separate_accepted() {
        // SIGN IS LEADING SEPARATE is always accepted (stable behavior, #656 Phase C).
        let input = "01 AMOUNT PIC S9(5) SIGN IS LEADING SEPARATE.";
        let result = parse(input);
        assert!(
            result.is_ok(),
            "SIGN IS LEADING SEPARATE should be accepted"
        );
    }

    #[test]
    fn test_sign_trailing_separate_accepted() {
        // SIGN TRAILING SEPARATE is always accepted (stable behavior, #656 Phase C).
        let input = "01 AMOUNT PIC S9(5) SIGN TRAILING SEPARATE.";
        let result = parse(input);
        assert!(result.is_ok(), "SIGN TRAILING SEPARATE should be accepted");
    }

    #[test]
    fn test_schema_fingerprint() {
        let input = "01 CUSTOMER-ID PIC X(10).";
        let schema = parse(input).unwrap();

        // Should have a non-empty fingerprint
        assert!(!schema.fingerprint.is_empty());
        assert_ne!(schema.fingerprint, "placeholder");

        // Same input should produce same fingerprint
        let schema2 = parse(input).unwrap();
        assert_eq!(schema.fingerprint, schema2.fingerprint);
    }

    #[test]
    fn test_duplicate_name_handling() {
        let input = r"
01 RECORD-A.
   05 FIELD-NAME PIC X(10).
   05 FIELD-NAME PIC 9(5).
";
        let schema = parse(input).unwrap();

        // Should have one root field with hierarchical structure
        assert_eq!(schema.fields.len(), 1);
        let root = &schema.fields[0];
        assert_eq!(root.name, "RECORD-A");
        assert!(matches!(root.kind, FieldKind::Group));

        // Root should have 2 children with disambiguated names
        assert_eq!(root.children.len(), 2);
        assert_eq!(root.children[0].name, "FIELD-NAME");
        assert_eq!(root.children[1].name, "FIELD-NAME__dup2");
    }

    #[test]
    fn test_parent_child_same_name_does_not_get_dup_suffix() {
        let input = "01 U-J.\n   05 U-J PIC X(5).";
        let schema = parse(input).unwrap();
        let group = &schema.fields[0];
        let child = &group.children[0];
        assert_eq!(child.name, "U-J");
        assert_eq!(child.path, "U-J.U-J");
    }

    #[test]
    fn test_odo_validation() {
        let input = r"
01 COUNTER PIC 9(3).
01 ARRAY-FIELD PIC X(10) OCCURS 5 TIMES DEPENDING ON COUNTER.
";
        let result = parse(input);

        // Should succeed with valid ODO structure
        assert!(result.is_ok());
        let schema = result.unwrap();
        assert_eq!(schema.fields.len(), 2);

        // Check ODO field
        let odo_field = &schema.fields[1];
        if let Some(Occurs::ODO {
            max, counter_path, ..
        }) = &odo_field.occurs
        {
            assert_eq!(*max, 5);
            assert_eq!(counter_path, "COUNTER");
        } else {
            panic!("Expected ODO occurs, got {:?}", odo_field.occurs);
        }
    }

    #[test]
    fn test_redefines_validation() {
        let input = r"
01 FIELD-A PIC X(10).
01 FIELD-B REDEFINES FIELD-A PIC 9(10).
";
        let result = parse(input);

        // Should succeed with valid REDEFINES
        assert!(result.is_ok());
        let schema = result.unwrap();
        assert_eq!(schema.fields.len(), 2);

        let field_b = &schema.fields[1];
        assert_eq!(field_b.redefines_of, Some("FIELD-A".to_string()));
    }

    #[test]
    fn test_hierarchical_structure() {
        let input = r"
01 CUSTOMER-RECORD.
   05 CUSTOMER-ID PIC X(10).
   05 CUSTOMER-NAME.
      10 FIRST-NAME PIC X(20).
      10 LAST-NAME PIC X(30).
   05 CUSTOMER-ADDRESS.
      10 STREET PIC X(38).
      10 CITY PIC X(30).
";
        let schema = parse(input).unwrap();

        // Should have one root field
        assert_eq!(schema.fields.len(), 1);
        let root = &schema.fields[0];
        assert_eq!(root.name, "CUSTOMER-RECORD");
        assert!(matches!(root.kind, FieldKind::Group));

        // Root should have 3 children
        assert_eq!(root.children.len(), 3);

        // Check first child
        let customer_id = &root.children[0];
        assert_eq!(customer_id.name, "CUSTOMER-ID");
        assert_eq!(customer_id.path, "CUSTOMER-RECORD.CUSTOMER-ID");
        assert!(matches!(customer_id.kind, FieldKind::Alphanum { len: 10 }));

        // Check second child (group)
        let customer_name = &root.children[1];
        assert_eq!(customer_name.name, "CUSTOMER-NAME");
        assert_eq!(customer_name.path, "CUSTOMER-RECORD.CUSTOMER-NAME");
        assert!(matches!(customer_name.kind, FieldKind::Group));
        assert_eq!(customer_name.children.len(), 2);

        // Check nested children
        let first_name = &customer_name.children[0];
        assert_eq!(first_name.name, "FIRST-NAME");
        assert_eq!(first_name.path, "CUSTOMER-RECORD.CUSTOMER-NAME.FIRST-NAME");
    }

    #[test]
    fn test_sha256_fingerprint() {
        let input = "01 CUSTOMER-ID PIC X(10).";
        let schema = parse(input).unwrap();

        // Should have a SHA-256 fingerprint (64 hex characters)
        assert_eq!(schema.fingerprint.len(), 64);
        assert!(schema.fingerprint.chars().all(|c| c.is_ascii_hexdigit()));

        // Same input should produce same fingerprint
        let schema2 = parse(input).unwrap();
        assert_eq!(schema.fingerprint, schema2.fingerprint);

        // Different input should produce different fingerprint
        let input2 = "01 CUSTOMER-ID PIC X(20).";
        let schema3 = parse(input2).unwrap();
        assert_ne!(schema.fingerprint, schema3.fingerprint);
    }

    #[test]
    fn test_invalid_redefines_target() {
        let input = r"
01 FIELD-A PIC X(10).
01 FIELD-B REDEFINES NONEXISTENT PIC 9(10).
";
        let result = parse(input);

        // Should fail with invalid REDEFINES target
        assert!(result.is_err());
        assert!(matches!(
            result.unwrap_err().code,
            ErrorCode::CBKP001_SYNTAX
        ));
    }

    #[test]
    fn test_blank_when_zero() {
        let input = "01 AMOUNT PIC 9(5) BLANK WHEN ZERO.";
        let schema = parse(input).unwrap();

        assert_eq!(schema.fields.len(), 1);
        let field = &schema.fields[0];
        assert!(field.blank_when_zero);
    }

    #[test]
    fn test_synchronized_field() {
        let input = "01 BINARY-FIELD PIC 9(5) USAGE COMP SYNCHRONIZED.";
        let schema = parse(input).unwrap();

        assert_eq!(schema.fields.len(), 1);
        let field = &schema.fields[0];
        assert!(field.synchronized);
        assert!(matches!(field.kind, FieldKind::BinaryInt { .. }));
    }

    #[test]
    fn test_edited_pic_ambiguous_field_name() {
        // "Z-Z" is tokenized as EditedPic but is a valid COBOL data name
        let input = "01 Z-Z PIC X(10).";
        let schema = parse(input).expect("should parse Z-Z as field name");
        assert_eq!(schema.fields.len(), 1);
        assert_eq!(schema.fields[0].name, "Z-Z");
    }

    #[test]
    fn test_pic_clause_ambiguous_field_name() {
        // "ZZ" is tokenized as PicClause/EditedPic but is a valid COBOL data name
        let input = "01 ZZ PIC X(5).";
        let schema = parse(input).expect("should parse ZZ as field name");
        assert_eq!(schema.fields.len(), 1);
        assert_eq!(schema.fields[0].name, "ZZ");
    }

    #[test]
    fn test_redefines_target_ambiguous_name() {
        let input = "01 Z-Z PIC X(10).\n01 ALT REDEFINES Z-Z PIC X(10).";
        let schema = parse(input).expect("should parse REDEFINES Z-Z");
        assert_eq!(schema.fields[1].redefines_of.as_deref(), Some("Z-Z"));
    }

    #[test]
    fn test_depending_on_ambiguous_name() {
        let input = "01 Z-Z PIC 9(3).\n01 ITEMS PIC X(5) OCCURS 5 TIMES DEPENDING ON Z-Z.";
        let schema = parse(input).expect("should parse DEPENDING ON Z-Z");
        let items = &schema.fields[1];
        match &items.occurs {
            Some(Occurs::ODO { counter_path, .. }) => {
                assert_eq!(counter_path, "Z-Z");
            }
            other => panic!("Expected ODO occurs, got {:?}", other),
        }
    }
}
