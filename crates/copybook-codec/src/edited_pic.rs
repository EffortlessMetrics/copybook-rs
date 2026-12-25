// SPDX-License-Identifier: AGPL-3.0-or-later
//! Edited PIC (Phase E2 + E3) decode and encode support
//!
//! This module implements decode and encode for edited numeric PICTURE clauses following IBM COBOL specifications.
//! Edited PICs include formatting symbols like Z (zero suppression), $ (currency), comma, decimal point,
//! B (blank space insertion), and sign editing (+, -, CR, DB).
//!
//! The decode algorithm walks the input string and PIC pattern in lockstep, extracting numeric digits
//! and validating formatting symbols. The encode algorithm formats numeric values according to the pattern.
//!
//! Until the first significant digit or the decimal point, insertion characters (`,` `/` `B`) inside a
//! suppression string take its fill character, and a floating string (two or more `$`, `+` or `-`)
//! shows a single symbol next to that digit.

use copybook_core::{Error, ErrorCode, Result};
use tracing::warn;

/// Pattern tokens for edited PIC clauses.
///
/// Each variant represents a formatting symbol in an edited PICTURE clause,
/// used during decode and encode of edited numeric fields.
#[derive(Debug, Clone, PartialEq)]
pub enum PicToken {
    /// Numeric digit (9) - always displays
    Digit,
    /// Zero suppression (Z) - displays space if leading zero
    ZeroSuppress,
    /// Zero insert (0) - always displays '0'
    ZeroInsert,
    /// Asterisk fill (*) - displays '*' for leading zeros
    AsteriskFill,
    /// Blank space (B)
    Space,
    /// Literal comma
    Comma,
    /// Literal slash
    Slash,
    /// Decimal point
    DecimalPoint,
    /// Currency symbol ($)
    Currency,
    /// Leading plus sign
    LeadingPlus,
    /// Leading minus sign
    LeadingMinus,
    /// Trailing plus sign
    TrailingPlus,
    /// Trailing minus sign
    TrailingMinus,
    /// Credit (CR) - two characters
    Credit,
    /// Debit (DB) - two characters
    Debit,
}

impl std::fmt::Display for PicToken {
    #[inline]
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Digit => write!(f, "9"),
            Self::ZeroSuppress => write!(f, "Z"),
            Self::ZeroInsert => write!(f, "0"),
            Self::AsteriskFill => write!(f, "*"),
            Self::Space => write!(f, "B"),
            Self::Comma => write!(f, ","),
            Self::Slash => write!(f, "/"),
            Self::DecimalPoint => write!(f, "."),
            Self::Currency => write!(f, "$"),
            Self::LeadingPlus | Self::TrailingPlus => write!(f, "+"),
            Self::LeadingMinus | Self::TrailingMinus => write!(f, "-"),
            Self::Credit => write!(f, "CR"),
            Self::Debit => write!(f, "DB"),
        }
    }
}

/// Sign extracted from an edited PIC field during decode.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Sign {
    /// Positive or unsigned value.
    Positive,
    /// Negative value.
    Negative,
}

/// Tokenize an edited PIC pattern into tokens
///
/// # Errors
/// Returns error if the PIC pattern is malformed
#[inline]
#[allow(clippy::too_many_lines)]
#[must_use = "Handle the Result or propagate the error"]
pub fn tokenize_edited_pic(pic_str: &str) -> Result<Vec<PicToken>> {
    let mut tokens = Vec::new();
    let mut chars = pic_str.chars().peekable();
    let mut found_decimal = false;

    // Skip leading 'S' if present (sign is handled separately via sign editing symbols)
    if chars.peek() == Some(&'S') || chars.peek() == Some(&'s') {
        chars.next();
    }

    while let Some(ch) = chars.next() {
        match ch.to_ascii_uppercase() {
            '9' => {
                let count = parse_repetition(&mut chars)?;
                for _ in 0..count {
                    tokens.push(PicToken::Digit);
                }
            }
            'Z' => {
                let count = parse_repetition(&mut chars)?;
                for _ in 0..count {
                    tokens.push(PicToken::ZeroSuppress);
                }
            }
            '0' => {
                let count = parse_repetition(&mut chars)?;
                for _ in 0..count {
                    tokens.push(PicToken::ZeroInsert);
                }
            }
            '*' => {
                let count = parse_repetition(&mut chars)?;
                for _ in 0..count {
                    tokens.push(PicToken::AsteriskFill);
                }
            }
            'B' => {
                let count = parse_repetition(&mut chars)?;
                for _ in 0..count {
                    tokens.push(PicToken::Space);
                }
            }
            ',' => tokens.push(PicToken::Comma),
            '/' => tokens.push(PicToken::Slash),
            '.' => {
                if found_decimal {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        format!("Multiple decimal points in edited PIC: {pic_str}"),
                    ));
                }
                found_decimal = true;
                tokens.push(PicToken::DecimalPoint);
            }
            '$' => tokens.push(PicToken::Currency),
            '+' => {
                // Check if at beginning (leading) or end (trailing)
                if tokens.is_empty() {
                    tokens.push(PicToken::LeadingPlus);
                } else {
                    tokens.push(PicToken::TrailingPlus);
                }
            }
            '-' => {
                // Check if at beginning (leading) or end (trailing)
                if tokens.is_empty() {
                    tokens.push(PicToken::LeadingMinus);
                } else {
                    tokens.push(PicToken::TrailingMinus);
                }
            }
            'C' => {
                // Check for CR
                if let Some(&next_ch) = chars.peek()
                    && (next_ch == 'R' || next_ch == 'r')
                {
                    chars.next(); // consume 'R'
                    tokens.push(PicToken::Credit);
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        format!("Invalid character 'C' in edited PIC: {pic_str}"),
                    ));
                }
            }
            'D' => {
                // Check for DB
                if let Some(&next_ch) = chars.peek()
                    && (next_ch == 'B' || next_ch == 'b')
                {
                    chars.next(); // consume 'B'
                    tokens.push(PicToken::Debit);
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKP001_SYNTAX,
                        format!("Invalid character 'D' in edited PIC: {pic_str}"),
                    ));
                }
            }
            '(' | ')' => {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    format!("Unexpected '{ch}' in edited PIC: {pic_str}"),
                ));
            }
            _ => {
                // Skip implicit decimal point markers (V), whitespace, or unknown characters
            }
        }
    }

    if tokens.is_empty() {
        return Err(Error::new(
            ErrorCode::CBKP001_SYNTAX,
            format!("Empty or invalid edited PIC pattern: {pic_str}"),
        ));
    }

    Ok(tokens)
}

/// Parse repetition count from chars like (5)
fn parse_repetition<I>(chars: &mut std::iter::Peekable<I>) -> Result<usize>
where
    I: Iterator<Item = char>,
{
    if chars.peek() == Some(&'(') {
        chars.next(); // consume '('
        let mut count_str = String::new();
        while let Some(&ch) = chars.peek() {
            if ch == ')' {
                chars.next(); // consume ')'
                break;
            } else if ch.is_ascii_digit() {
                count_str.push(ch);
                chars.next();
            } else {
                return Err(Error::new(
                    ErrorCode::CBKP001_SYNTAX,
                    format!("Invalid repetition count: {count_str}"),
                ));
            }
        }
        count_str.parse::<usize>().map_err(|_| {
            Error::new(
                ErrorCode::CBKP001_SYNTAX,
                format!("Invalid repetition count: {count_str}"),
            )
        })
    } else {
        Ok(1)
    }
}

/// Decoded numeric value extracted from an edited PIC field.
///
/// Contains the sign, raw digit string, and scale needed to
/// produce a JSON numeric representation.
#[derive(Debug, Clone, PartialEq)]
pub struct NumericValue {
    /// Sign of the number
    pub sign: Sign,
    /// Digits without decimal point (e.g., "12345" for 123.45 with scale=2)
    pub digits: String,
    /// Number of decimal places
    pub scale: u16,
}

impl NumericValue {
    /// Format as decimal string for JSON output
    #[must_use]
    #[inline]
    pub fn to_decimal_string(&self) -> String {
        if self.digits.is_empty() || self.digits.chars().all(|c| c == '0') {
            return "0".to_string();
        }

        let sign_prefix = match self.sign {
            Sign::Positive => "",
            Sign::Negative => "-",
        };

        if self.scale == 0 {
            // Integer - just return digits with sign
            format!("{sign_prefix}{}", self.digits)
        } else {
            // Decimal - insert decimal point
            let scale = self.scale as usize;
            let digits_len = self.digits.len();

            if scale >= digits_len {
                // Need leading zeros (e.g., 0.0123)
                let zeros = "0".repeat(scale - digits_len);
                format!("{sign_prefix}0.{zeros}{}", self.digits)
            } else {
                // Split at decimal point
                let (int_part, frac_part) = self.digits.split_at(digits_len - scale);
                if int_part.is_empty() {
                    format!("{sign_prefix}0.{frac_part}")
                } else {
                    format!("{sign_prefix}{int_part}.{frac_part}")
                }
            }
        }
    }
}

/// Floating insertion string: two or more `$`, `+` or `-` symbols, optionally
/// separated by `,`, `/` or `B`.
///
/// The first symbol only reserves room for the inserted character. Each later
/// one is a digit position that suppresses leading zeros.
#[derive(Debug, Clone, Copy)]
struct FloatingRun {
    /// Pattern index of the first symbol
    first: usize,
    /// Floating symbol (`$`, `+` or `-`)
    symbol: char,
}

/// Symbol that floats when repeated in a pattern
fn floating_symbol(token: &PicToken) -> Option<char> {
    match token {
        PicToken::Currency => Some('$'),
        PicToken::LeadingPlus | PicToken::TrailingPlus => Some('+'),
        PicToken::LeadingMinus | PicToken::TrailingMinus => Some('-'),
        _ => None,
    }
}

/// Find the floating insertion string of a pattern.
///
/// Repeated symbols that do not form one string left of the digits and the
/// decimal point are rejected, because writing them literally would produce
/// data no COBOL program can read.
fn find_floating_run(pattern: &[PicToken]) -> Result<Option<FloatingRun>> {
    let is_insertion =
        |token: &PicToken| matches!(token, PicToken::Comma | PicToken::Slash | PicToken::Space);
    let is_digit_or_point = |token: &PicToken| {
        matches!(
            token,
            PicToken::Digit
                | PicToken::ZeroSuppress
                | PicToken::ZeroInsert
                | PicToken::AsteriskFill
                | PicToken::DecimalPoint
        )
    };

    let mut run = None;
    for symbol in ['$', '+', '-'] {
        let is_symbol = |token: &PicToken| floating_symbol(token) == Some(symbol);
        let (Some(first), Some(last)) = (
            pattern.iter().position(is_symbol),
            pattern.iter().rposition(is_symbol),
        ) else {
            continue;
        };
        if first == last {
            continue;
        }

        let (head, tail) = (&pattern[..first], &pattern[last + 1..]);
        let next_digit = tail.iter().position(is_digit_or_point).unwrap_or(0);
        let supported = run.is_none()
            && !head.iter().any(is_digit_or_point)
            && pattern[first..=last]
                .iter()
                .all(|token| is_symbol(token) || is_insertion(token))
            && tail[..next_digit].iter().all(is_insertion)
            && !tail
                .iter()
                .any(|token| matches!(token, PicToken::ZeroSuppress | PicToken::AsteriskFill));
        if !supported {
            return Err(Error::new(
                ErrorCode::CBKP051_UNSUPPORTED_EDITED_PIC,
                format!(
                    "Repeated '{symbol}' is supported only as one floating string left of the 9 positions and the decimal point"
                ),
            ));
        }
        run = Some(FloatingRun { first, symbol });
    }
    Ok(run)
}

/// Whether the token at `idx` holds a digit of the value
fn is_digit_position(pattern: &[PicToken], run: Option<FloatingRun>, idx: usize) -> bool {
    match &pattern[idx] {
        PicToken::Digit
        | PicToken::ZeroSuppress
        | PicToken::ZeroInsert
        | PicToken::AsteriskFill => true,
        token => {
            run.is_some_and(|run| idx > run.first && floating_symbol(token) == Some(run.symbol))
        }
    }
}

/// Whether the token at `idx` is a `0` with `Z` or `*` still to come before the
/// next `9` or decimal point. Such a `0` does not end zero suppression.
fn is_suppressible_zero_insert(pattern: &[PicToken], idx: usize) -> bool {
    pattern[idx] == PicToken::ZeroInsert
        && pattern[idx..]
            .iter()
            .find(|token| {
                matches!(
                    token,
                    PicToken::Digit
                        | PicToken::ZeroSuppress
                        | PicToken::AsteriskFill
                        | PicToken::DecimalPoint
                )
            })
            .is_some_and(|token| matches!(token, PicToken::ZeroSuppress | PicToken::AsteriskFill))
}

/// Image of zero when every digit position can be suppressed: all spaces, or
/// all asterisks except for the decimal point. Signs and currency are replaced
/// too. `None` when the pattern always shows a digit.
fn fully_suppressed_zero(pattern: &[PicToken], run: Option<FloatingRun>) -> Option<String> {
    if pattern.iter().enumerate().any(|(idx, token)| match token {
        PicToken::Digit => true,
        PicToken::ZeroInsert => !is_suppressible_zero_insert(pattern, idx),
        _ => false,
    }) || !(0..pattern.len()).any(|idx| is_digit_position(pattern, run, idx))
    {
        return None;
    }

    let asterisks = pattern.contains(&PicToken::AsteriskFill);
    Some(
        pattern
            .iter()
            .map(|token| match token {
                PicToken::DecimalPoint if asterisks => ".",
                PicToken::Credit | PicToken::Debit if asterisks => "**",
                PicToken::Credit | PicToken::Debit => "  ",
                _ if asterisks => "*",
                _ => " ",
            })
            .collect(),
    )
}

/// Progress through the suppressed part of an edited value during decode
#[derive(Debug, Clone, Copy, PartialEq)]
enum Suppression {
    /// No digit position seen yet
    Before,
    /// The last digit position held this fill character
    Filled(char),
    /// The floating symbol was read, so a digit or the decimal point must follow
    SymbolPlaced,
    /// A digit or the decimal point ended suppression
    Ended,
}

/// End suppression at the first digit or the decimal point, where a floating
/// currency or plus symbol must already have been read. An absent floating
/// minus means a positive value.
fn end_suppression(
    state: Suppression,
    run: Option<FloatingRun>,
    input_idx: usize,
) -> Result<Suppression> {
    if let Some(run) = run
        && run.symbol != '-'
        && !matches!(state, Suppression::SymbolPlaced | Suppression::Ended)
    {
        let code = if run.symbol == '$' {
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT
        } else {
            ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH
        };
        return Err(Error::new(
            code,
            format!(
                "Expected floating '{}' before position {input_idx}",
                run.symbol
            ),
        ));
    }
    Ok(Suppression::Ended)
}

/// Decode edited numeric string according to PICTURE pattern
///
/// # Errors
/// Returns error if the input doesn't match the pattern
#[inline]
#[allow(clippy::too_many_lines)]
#[must_use = "Handle the Result or propagate the error"]
pub fn decode_edited_numeric(
    input: &str,
    pattern: &[PicToken],
    scale: u16,
    blank_when_zero: bool,
) -> Result<NumericValue> {
    // Check for BLANK WHEN ZERO
    if blank_when_zero && input.chars().all(|c| c == ' ') {
        warn!("CBKD423_EDITED_PIC_BLANK_WHEN_ZERO: Edited PIC field is blank, decoding as zero");
        crate::lib_api::increment_warning_counter();
        return Ok(NumericValue {
            sign: Sign::Positive,
            digits: "0".to_string(),
            scale,
        });
    }

    let run = find_floating_run(pattern)?;
    if fully_suppressed_zero(pattern, run).is_some_and(|image| image == input) {
        return Ok(NumericValue {
            sign: Sign::Positive,
            digits: "0".to_string(),
            scale,
        });
    }

    let input_chars: Vec<char> = input.chars().collect();
    let mut pattern_idx = 0;
    let mut input_idx = 0;
    let mut digits = String::new();
    let mut sign = Sign::Positive;
    let mut suppression = Suppression::Before;

    // Extract sign from pattern and input
    while pattern_idx < pattern.len() {
        let token = &pattern[pattern_idx];

        if input_idx >= input_chars.len() {
            return Err(Error::new(
                ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                format!(
                    "Input too short for edited PIC pattern (expected {} characters, got {})",
                    pattern.len(),
                    input.len()
                ),
            ));
        }

        let input_char = input_chars[input_idx];

        // Floating string, up to the first digit: blanks, then one symbol.
        // A `9` always shows a digit, so it is never part of the string.
        if let Some(run) = run
            && pattern_idx >= run.first
            && suppression != Suppression::Ended
            && !matches!(token, PicToken::Digit | PicToken::DecimalPoint)
            && !input_char.is_ascii_digit()
        {
            let is_symbol = input_char == run.symbol || (run.symbol == '+' && input_char == '-');
            suppression = match suppression {
                Suppression::Before | Suppression::Filled(_) if input_char == ' ' => {
                    Suppression::Filled(' ')
                }
                Suppression::Before | Suppression::Filled(_) if is_symbol => {
                    if input_char == '-' {
                        sign = Sign::Negative;
                    }
                    Suppression::SymbolPlaced
                }
                _ => {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!(
                            "Unexpected '{input_char}' in floating '{}' string at position {input_idx}",
                            run.symbol
                        ),
                    ));
                }
            };
            input_idx += 1;
            pattern_idx += 1;
            continue;
        }

        if is_digit_position(pattern, run, pattern_idx) {
            if input_char.is_ascii_digit() {
                if input_char != '0' || !is_suppressible_zero_insert(pattern, pattern_idx) {
                    suppression = end_suppression(suppression, run, input_idx)?;
                }
                digits.push(input_char);
            } else if input_char == ' ' || input_char == '*' {
                // Fill characters stand for leading zeros only
                if matches!(token, PicToken::Digit) || suppression == Suppression::Ended {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!("Expected digit but found '{input_char}' at position {input_idx}"),
                    ));
                }
                // A `0` right of a `*` string shares its fill character
                let asterisk_allowed = match token {
                    PicToken::AsteriskFill => true,
                    PicToken::ZeroInsert => suppression == Suppression::Filled('*'),
                    _ => false,
                };
                if input_char == '*' && !asterisk_allowed {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!("Unexpected asterisk at position {input_idx}"),
                    ));
                }
                suppression = Suppression::Filled(input_char);
                digits.push('0');
            } else {
                return Err(Error::new(
                    ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                    format!(
                        "Expected digit, space, or asterisk but found '{input_char}' at position {input_idx}"
                    ),
                ));
            }
            input_idx += 1;
            pattern_idx += 1;
            continue;
        }

        match token {
            // Handled above as digit positions
            PicToken::Digit
            | PicToken::ZeroSuppress
            | PicToken::ZeroInsert
            | PicToken::AsteriskFill => {}
            PicToken::Space => {
                if input_char != ' '
                    && input_char != 'B'
                    && suppression != Suppression::Filled(input_char)
                {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!("Expected space but found '{input_char}' at position {input_idx}"),
                    ));
                }
                input_idx += 1;
            }
            PicToken::Comma => {
                if input_char != ',' && suppression != Suppression::Filled(input_char) {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!("Expected comma but found '{input_char}' at position {input_idx}"),
                    ));
                }
                input_idx += 1;
            }
            PicToken::Slash => {
                if input_char != '/' && suppression != Suppression::Filled(input_char) {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!("Expected slash but found '{input_char}' at position {input_idx}"),
                    ));
                }
                input_idx += 1;
            }
            PicToken::DecimalPoint => {
                if input_char != '.' {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!(
                            "Expected decimal point but found '{input_char}' at position {input_idx}"
                        ),
                    ));
                }
                suppression = end_suppression(suppression, run, input_idx)?;
                input_idx += 1;
            }
            PicToken::Currency => {
                if input_char != '$' && input_char != ' ' {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        format!(
                            "Expected currency symbol but found '{input_char}' at position {input_idx}"
                        ),
                    ));
                }
                input_idx += 1;
            }
            PicToken::LeadingPlus => {
                if input_char == '+' || input_char == ' ' {
                    sign = Sign::Positive;
                } else if input_char == '-' {
                    sign = Sign::Negative;
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH,
                        format!("Expected '+' or '-' for leading plus but found '{input_char}'"),
                    ));
                }
                input_idx += 1;
            }
            PicToken::LeadingMinus => {
                if input_char == '-' {
                    sign = Sign::Negative;
                } else if input_char == ' ' {
                    sign = Sign::Positive;
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH,
                        format!("Expected '-' for leading minus but found '{input_char}'"),
                    ));
                }
                input_idx += 1;
            }
            PicToken::TrailingPlus => {
                if input_char == '+' || input_char == ' ' {
                    sign = Sign::Positive;
                } else if input_char == '-' {
                    sign = Sign::Negative;
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH,
                        format!("Expected '+' or '-' for trailing plus but found '{input_char}'"),
                    ));
                }
                input_idx += 1;
            }
            PicToken::TrailingMinus => {
                if input_char == '-' {
                    sign = Sign::Negative;
                } else if input_char == ' ' {
                    sign = Sign::Positive;
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH,
                        format!("Expected '-' for trailing minus but found '{input_char}'"),
                    ));
                }
                input_idx += 1;
            }
            PicToken::Credit => {
                // CR requires two characters
                if input_idx + 1 >= input_chars.len() {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        "Input too short for CR symbol".to_string(),
                    ));
                }
                let cr_str: String = input_chars[input_idx..input_idx + 2].iter().collect();
                if cr_str == "CR" {
                    sign = Sign::Negative;
                } else if cr_str == "  " {
                    sign = Sign::Positive;
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH,
                        format!("Expected 'CR' or spaces but found '{cr_str}'"),
                    ));
                }
                input_idx += 2;
            }
            PicToken::Debit => {
                // DB requires two characters
                if input_idx + 1 >= input_chars.len() {
                    return Err(Error::new(
                        ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                        "Input too short for DB symbol".to_string(),
                    ));
                }
                let db_str: String = input_chars[input_idx..input_idx + 2].iter().collect();
                if db_str == "DB" {
                    sign = Sign::Negative;
                } else if db_str == "  " {
                    sign = Sign::Positive;
                } else {
                    return Err(Error::new(
                        ErrorCode::CBKD422_EDITED_PIC_SIGN_MISMATCH,
                        format!("Expected 'DB' or spaces but found '{db_str}'"),
                    ));
                }
                input_idx += 2;
            }
        }

        pattern_idx += 1;
    }

    // Check if we consumed all input
    if input_idx != input_chars.len() {
        return Err(Error::new(
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            format!(
                "Input longer than expected (pattern consumed {} chars, input has {} chars)",
                input_idx,
                input_chars.len()
            ),
        ));
    }

    if run.is_some() && suppression != Suppression::Ended {
        return Err(Error::new(
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            "No digit follows the floating symbol",
        ));
    }

    // Clean up digits - remove leading zeros but preserve at least one digit
    let digits = digits.trim_start_matches('0');
    let digits = if digits.is_empty() {
        "0".to_string()
    } else {
        digits.to_string()
    };

    // If all zeros, force positive sign
    if digits == "0" {
        sign = Sign::Positive;
    }

    Ok(NumericValue {
        sign,
        digits,
        scale,
    })
}

/// Parsed numeric value for encoding
#[derive(Debug, Clone)]
struct ParsedNumeric {
    /// Sign of the number
    sign: Sign,
    /// All digits without decimal point (e.g., "12345" for 123.45)
    digits: Vec<u8>,
    /// Position of decimal point from right (0 for integers, 2 for 2 decimal places)
    decimal_places: usize,
}

/// Parse a numeric string into its components for encoding
fn parse_numeric_value(value: &str) -> Result<ParsedNumeric> {
    let trimmed = value.trim();
    if trimmed.is_empty() {
        return Err(Error::new(
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            "Empty numeric value",
        ));
    }

    let mut chars = trimmed.chars().peekable();
    let sign = if chars.peek() == Some(&'-') {
        chars.next();
        Sign::Negative
    } else if chars.peek() == Some(&'+') {
        chars.next();
        Sign::Positive
    } else {
        Sign::Positive
    };

    let mut digits = Vec::new();
    let mut found_decimal = false;
    let mut decimal_places = 0;
    let mut found_digit = false;

    for ch in chars {
        if ch.is_ascii_digit() {
            digits.push(ch as u8 - b'0');
            if found_decimal {
                decimal_places += 1;
            }
            found_digit = true;
        } else if ch == '.' {
            if found_decimal {
                return Err(Error::new(
                    ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                    format!("Multiple decimal points in value: {value}"),
                ));
            }
            found_decimal = true;
        } else {
            return Err(Error::new(
                ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
                format!("Invalid character '{ch}' in numeric value: {value}"),
            ));
        }
    }

    if !found_digit {
        return Err(Error::new(
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            format!("No digits found in value: {value}"),
        ));
    }

    Ok(ParsedNumeric {
        sign,
        digits,
        decimal_places,
    })
}

/// Encode a numeric value to an edited PIC string
///
/// # Errors
/// Returns error if the value cannot be encoded to the pattern, including a
/// value whose sign or non-zero decimals the pattern cannot show
#[inline]
#[allow(clippy::too_many_lines)]
#[must_use = "Handle the Result or propagate the error"]
pub fn encode_edited_numeric(
    value: &str,
    pattern: &[PicToken],
    scale: u16,
    blank_when_zero: bool,
) -> Result<String> {
    let parsed = parse_numeric_value(value)?;
    let run = find_floating_run(pattern)?;
    let scale = usize::from(scale);

    let (int_digits, frac_digits) = parsed
        .digits
        .split_at(parsed.digits.len() - parsed.decimal_places);
    // Leading zeros are not significant
    let leading_zeros = int_digits.iter().take_while(|&&d| d == 0).count();
    let int_digits = &int_digits[leading_zeros..];

    let (frac_digits, excess) = frac_digits.split_at(scale.min(frac_digits.len()));
    if excess.iter().any(|&d| d != 0) {
        return Err(Error::new(
            ErrorCode::CBKE505_SCALE_MISMATCH,
            format!(
                "Value has {} decimal places but the edited PIC holds {scale}",
                parsed.decimal_places
            ),
        ));
    }

    // Count integer and fractional positions in pattern
    let mut int_positions = 0;
    let mut frac_positions = 0;
    let mut after_decimal = false;
    for (idx, token) in pattern.iter().enumerate() {
        if *token == PicToken::DecimalPoint {
            after_decimal = true;
        } else if is_digit_position(pattern, run, idx) {
            if after_decimal {
                frac_positions += 1;
            } else {
                int_positions += 1;
            }
        }
    }

    // Check if value fits in pattern
    if int_digits.len() > int_positions
        || scale > frac_positions
        || int_positions + frac_positions == 0
    {
        return Err(Error::new(
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT,
            format!(
                "Value too long for pattern (pattern has {int_positions} integer and {frac_positions} decimal positions, value has {} integer digits and scale {scale})",
                int_digits.len()
            ),
        ));
    }

    // Zero is always positive
    let is_zero = parsed.digits.iter().all(|&d| d == 0);
    let sign = if is_zero { Sign::Positive } else { parsed.sign };
    if sign == Sign::Negative
        && !pattern.iter().any(|token| {
            matches!(token, PicToken::Credit | PicToken::Debit)
                || matches!(floating_symbol(token), Some('+' | '-'))
        })
    {
        return Err(Error::new(
            ErrorCode::CBKE501_JSON_TYPE_MISMATCH,
            "Negative value cannot be encoded in an edited PIC without a sign symbol",
        ));
    }

    if is_zero
        && !blank_when_zero
        && let Some(image) = fully_suppressed_zero(pattern, run)
    {
        return Ok(image);
    }

    let symbol_char = |symbol: char| match (symbol, sign) {
        ('+' | '-', Sign::Negative) => '-',
        ('-', Sign::Positive) => ' ',
        _ => symbol,
    };

    // One digit per digit position, zero-padded on both sides
    let mut digits = std::iter::repeat_n(0, int_positions - int_digits.len())
        .chain(int_digits.iter().copied())
        .chain(frac_digits.iter().copied())
        .chain(std::iter::repeat(0));

    let mut result = String::with_capacity(pattern.len() + 1);
    // Fill character of the current suppression string
    let mut fill = None;
    let mut significant = false;

    for (idx, token) in pattern.iter().enumerate() {
        let is_digit = is_digit_position(pattern, run, idx);
        let digit = if is_digit {
            digits.next().unwrap_or(0)
        } else {
            0
        };

        // The first significant digit or the decimal point ends suppression
        // and puts the floating symbol in the position just before it.
        let suppressible_zero_insert = is_suppressible_zero_insert(pattern, idx);
        let always_shown = matches!(
            token,
            PicToken::Digit | PicToken::ZeroInsert | PicToken::DecimalPoint
        ) && !suppressible_zero_insert;
        if !significant && (digit != 0 || always_shown) {
            significant = true;
            if let Some(run) = run {
                result.pop();
                result.push(symbol_char(run.symbol));
            }
        }

        if is_digit {
            if significant {
                result.push(char::from(b'0' + digit));
            } else if suppressible_zero_insert {
                // Left of the suppression string a `0` is written as is
                result.push(fill.unwrap_or('0'));
            } else {
                let fill_char = if *token == PicToken::AsteriskFill {
                    '*'
                } else {
                    ' '
                };
                fill = Some(fill_char);
                result.push(fill_char);
            }
            continue;
        }

        let insertion_fill = fill.filter(|_| !significant);
        match token {
            // Handled above as digit positions
            PicToken::Digit
            | PicToken::ZeroSuppress
            | PicToken::ZeroInsert
            | PicToken::AsteriskFill => {}
            PicToken::DecimalPoint => result.push('.'),
            PicToken::Comma => result.push(insertion_fill.unwrap_or(',')),
            PicToken::Slash => result.push(insertion_fill.unwrap_or('/')),
            PicToken::Space => result.push(insertion_fill.unwrap_or(' ')),
            PicToken::Currency
            | PicToken::LeadingPlus
            | PicToken::TrailingPlus
            | PicToken::LeadingMinus
            | PicToken::TrailingMinus => {
                if run.is_some_and(|run| run.first == idx) {
                    fill = Some(' ');
                    result.push(' ');
                } else if let Some(symbol) = floating_symbol(token) {
                    result.push(symbol_char(symbol));
                }
            }
            // CR and DB show only for negative values
            PicToken::Credit | PicToken::Debit => match sign {
                Sign::Positive => result.push_str("  "),
                Sign::Negative => result.push_str(&token.to_string()),
            },
        }
    }

    if blank_when_zero && is_zero {
        return Ok(" ".repeat(result.len()));
    }

    Ok(result)
}

#[cfg(test)]
#[allow(clippy::expect_used, clippy::unwrap_used)]
mod tests {
    use super::*;

    #[test]
    fn test_tokenize_simple_z() {
        let tokens = tokenize_edited_pic("ZZZ9").unwrap();
        assert_eq!(
            tokens,
            vec![
                PicToken::ZeroSuppress,
                PicToken::ZeroSuppress,
                PicToken::ZeroSuppress,
                PicToken::Digit
            ]
        );
    }

    #[test]
    fn test_tokenize_with_decimal() {
        let tokens = tokenize_edited_pic("ZZZ9.99").unwrap();
        assert_eq!(
            tokens,
            vec![
                PicToken::ZeroSuppress,
                PicToken::ZeroSuppress,
                PicToken::ZeroSuppress,
                PicToken::Digit,
                PicToken::DecimalPoint,
                PicToken::Digit,
                PicToken::Digit
            ]
        );
    }

    #[test]
    fn test_tokenize_currency() {
        let tokens = tokenize_edited_pic("$ZZ,ZZZ.99").unwrap();
        assert_eq!(tokens[0], PicToken::Currency);
        assert!(tokens.contains(&PicToken::Comma));
        assert!(tokens.contains(&PicToken::DecimalPoint));
    }

    #[test]
    fn test_decode_simple() {
        let pattern = tokenize_edited_pic("ZZZ9").unwrap();
        let result = decode_edited_numeric("  12", &pattern, 0, false).unwrap();
        assert_eq!(result.sign, Sign::Positive);
        assert_eq!(result.digits, "12");
        assert_eq!(result.to_decimal_string(), "12");
    }

    #[test]
    fn test_decode_with_decimal() {
        let pattern = tokenize_edited_pic("ZZZ9.99").unwrap();
        let result = decode_edited_numeric("  12.34", &pattern, 2, false).unwrap();
        assert_eq!(result.sign, Sign::Positive);
        assert_eq!(result.digits, "1234");
        assert_eq!(result.scale, 2);
        assert_eq!(result.to_decimal_string(), "12.34");
    }

    #[test]
    fn test_decode_blank_when_zero() {
        let pattern = tokenize_edited_pic("ZZZ9").unwrap();
        let result = decode_edited_numeric("    ", &pattern, 0, true).unwrap();
        assert_eq!(result.to_decimal_string(), "0");
    }

    #[test]
    fn test_decode_with_currency() {
        let pattern = tokenize_edited_pic("$ZZZ.99").unwrap();
        let result = decode_edited_numeric("$ 12.34", &pattern, 2, false).unwrap();
        assert_eq!(result.to_decimal_string(), "12.34");
    }

    #[test]
    fn test_decode_trailing_cr() {
        let pattern = tokenize_edited_pic("ZZZ9CR").unwrap();
        let result = decode_edited_numeric("  12CR", &pattern, 0, false).unwrap();
        assert_eq!(result.sign, Sign::Negative);
        assert_eq!(result.to_decimal_string(), "-12");
    }

    #[test]
    fn test_decode_trailing_db() {
        let pattern = tokenize_edited_pic("ZZZ9DB").unwrap();
        let result = decode_edited_numeric("  12DB", &pattern, 0, false).unwrap();
        assert_eq!(result.sign, Sign::Negative);
        assert_eq!(result.to_decimal_string(), "-12");
    }

    // ===== E3.1 Encode Tests =====

    #[test]
    fn test_encode_basic_digits() {
        let pattern = tokenize_edited_pic("9999").unwrap();
        let result = encode_edited_numeric("1234", &pattern, 0, false).unwrap();
        assert_eq!(result, "1234");
    }

    #[test]
    fn test_encode_zero_with_zero_insert() {
        let pattern = tokenize_edited_pic("9999").unwrap();
        let result = encode_edited_numeric("0", &pattern, 0, false).unwrap();
        assert_eq!(result, "0000");
    }

    #[test]
    fn test_encode_zero_suppression() {
        let pattern = tokenize_edited_pic("ZZZ9").unwrap();
        let result = encode_edited_numeric("123", &pattern, 0, false).unwrap();
        assert_eq!(result, " 123");
    }

    #[test]
    fn test_encode_zero_suppression_zero() {
        let pattern = tokenize_edited_pic("ZZZ9").unwrap();
        let result = encode_edited_numeric("0", &pattern, 0, false).unwrap();
        assert_eq!(result, "   0");
    }

    #[test]
    fn test_encode_zero_suppression_single_digit() {
        let pattern = tokenize_edited_pic("ZZZ9").unwrap();
        let result = encode_edited_numeric("1", &pattern, 0, false).unwrap();
        assert_eq!(result, "   1");
    }

    #[test]
    fn test_encode_zero_insert() {
        let pattern = tokenize_edited_pic("0009").unwrap();
        let result = encode_edited_numeric("123", &pattern, 0, false).unwrap();
        assert_eq!(result, "0123");
    }

    #[test]
    fn test_encode_zero_insert_all_zeros() {
        let pattern = tokenize_edited_pic("0009").unwrap();
        let result = encode_edited_numeric("0", &pattern, 0, false).unwrap();
        assert_eq!(result, "0000");
    }

    #[test]
    fn test_encode_decimal_point() {
        let pattern = tokenize_edited_pic("99.99").unwrap();
        let result = encode_edited_numeric("12.34", &pattern, 2, false).unwrap();
        assert_eq!(result, "12.34");
    }

    #[test]
    fn test_encode_zero_decimal() {
        let pattern = tokenize_edited_pic("99.99").unwrap();
        let result = encode_edited_numeric("0.00", &pattern, 2, false).unwrap();
        assert_eq!(result, "00.00");
    }

    #[test]
    fn test_encode_leading_plus_positive() {
        let pattern = tokenize_edited_pic("+999").unwrap();
        let result = encode_edited_numeric("123", &pattern, 0, false).unwrap();
        assert_eq!(result, "+123");
    }

    #[test]
    fn test_encode_leading_plus_negative() {
        let pattern = tokenize_edited_pic("+999").unwrap();
        let result = encode_edited_numeric("-123", &pattern, 0, false).unwrap();
        assert_eq!(result, "-123");
    }

    #[test]
    fn test_encode_leading_minus_positive() {
        let pattern = tokenize_edited_pic("-999").unwrap();
        let result = encode_edited_numeric("123", &pattern, 0, false).unwrap();
        assert_eq!(result, " 123");
    }

    #[test]
    fn test_encode_leading_minus_negative() {
        let pattern = tokenize_edited_pic("-999").unwrap();
        let result = encode_edited_numeric("-123", &pattern, 0, false).unwrap();
        assert_eq!(result, "-123");
    }

    #[test]
    fn test_encode_leading_plus_with_decimal() {
        let pattern = tokenize_edited_pic("+99.99").unwrap();
        let result = encode_edited_numeric("12.34", &pattern, 2, false).unwrap();
        assert_eq!(result, "+12.34");
    }

    #[test]
    fn test_encode_leading_minus_with_decimal() {
        let pattern = tokenize_edited_pic("-99.99").unwrap();
        let result = encode_edited_numeric("-12.34", &pattern, 2, false).unwrap();
        assert_eq!(result, "-12.34");
    }

    #[test]
    fn test_encode_negative_zero_forces_positive() {
        let pattern = tokenize_edited_pic("-999").unwrap();
        let result = encode_edited_numeric("-0", &pattern, 0, false).unwrap();
        assert_eq!(result, " 000");
    }

    #[test]
    fn test_encode_value_too_long() {
        let pattern = tokenize_edited_pic("999").unwrap();
        let result = encode_edited_numeric("1234", &pattern, 0, false);
        assert!(result.is_err());
        assert!(matches!(
            result.unwrap_err().code,
            ErrorCode::CBKD421_EDITED_PIC_INVALID_FORMAT
        ));
    }

    // ===== E3.7 Space Insertion Tests =====

    #[test]
    fn test_encode_space_insertion_simple() {
        let pattern = tokenize_edited_pic("999B999").unwrap();
        let result = encode_edited_numeric("123456", &pattern, 0, false).unwrap();
        assert_eq!(result, "123 456");
    }

    #[test]
    fn test_encode_space_insertion_multiple() {
        let pattern = tokenize_edited_pic("9B9B9").unwrap();
        let result = encode_edited_numeric("123", &pattern, 0, false).unwrap();
        assert_eq!(result, "1 2 3");
    }

    #[test]
    fn test_encode_space_with_zero_suppress() {
        let pattern = tokenize_edited_pic("ZZZB999").unwrap();
        let result = encode_edited_numeric("123456", &pattern, 0, false).unwrap();
        assert_eq!(result, "123 456");
    }

    #[test]
    fn test_encode_space_with_decimal() {
        let pattern = tokenize_edited_pic("999B999.99").unwrap();
        let result = encode_edited_numeric("123456.78", &pattern, 2, false).unwrap();
        assert_eq!(result, "123 456.78");
    }

    #[test]
    fn test_encode_space_multiple_repetition() {
        let pattern = tokenize_edited_pic("99B(3)99").unwrap();
        let result = encode_edited_numeric("1234", &pattern, 0, false).unwrap();
        assert_eq!(result, "12   34");
    }

    #[test]
    fn test_encode_space_with_currency() {
        let pattern = tokenize_edited_pic("$999B999.99").unwrap();
        let result = encode_edited_numeric("123456.78", &pattern, 2, false).unwrap();
        assert_eq!(result, "$123 456.78");
    }

    #[test]
    fn test_encode_space_with_sign() {
        let pattern = tokenize_edited_pic("+999B999").unwrap();
        let result = encode_edited_numeric("123456", &pattern, 0, false).unwrap();
        assert_eq!(result, "+123 456");
    }

    #[test]
    fn test_encode_empty_value() {
        let pattern = tokenize_edited_pic("999").unwrap();
        let result = encode_edited_numeric("", &pattern, 0, false);
        assert!(result.is_err());
    }

    #[test]
    fn test_encode_invalid_character() {
        let pattern = tokenize_edited_pic("999").unwrap();
        let result = encode_edited_numeric("12a", &pattern, 0, false);
        assert!(result.is_err());
    }
}
