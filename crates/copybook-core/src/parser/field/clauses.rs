use crate::error::ErrorCode;
use crate::lexer::Token;
use crate::schema::{Field, FieldKind};
use crate::{Error, Result};

use super::super::{Parser, try_extract_data_name};

/// Clause words that end a list of key or index names.
///
/// These lex as plain identifiers. Without this list `INDEXED BY IX COMP-5`
/// would read the usage as a second index name and drop it from the layout.
const CLAUSE_WORDS: &[&str] = &[
    "ASCENDING",
    "COMP-4",
    "COMP-5",
    "COMP-6",
    "COMP-N",
    "COMP-X",
    "COMPUTATIONAL-4",
    "COMPUTATIONAL-5",
    "COMPUTATIONAL-6",
    "COMPUTATIONAL-N",
    "COMPUTATIONAL-X",
    "DESCENDING",
    "DISPLAY-1",
    "EXTERNAL",
    "FUNCTION-POINTER",
    "GLOBAL",
    "GROUP-USAGE",
    "INDEX",
    "INDEXED",
    "JUST",
    "JUSTIFIED",
    "NATIONAL",
    "OBJECT",
    "PACKED-DECIMAL",
    "POINTER",
    "POINTER-32",
    "POINTER-64",
    "PROCEDURE-POINTER",
    "UTF-8",
    "VOLATILE",
];

impl Parser {
    /// Words that cannot continue a picture or a list of key/index names.
    pub(in crate::parser) fn is_clause_word(name: &str) -> bool {
        CLAUSE_WORDS
            .iter()
            .any(|word| word.eq_ignore_ascii_case(name))
    }

    /// Parse a field clause (PIC, USAGE, REDEFINES, etc.).
    pub(in crate::parser) fn parse_field_clause(&mut self, field: &mut Field) -> Result<()> {
        let Some(token) = self
            .current_token()
            .map(|token_pos| token_pos.token.clone())
        else {
            return Ok(());
        };

        match token {
            Token::Newline | Token::InlineComment(_) | Token::Comma => {
                self.advance();
                Ok(())
            }
            Token::Level(_)
            | Token::Level66
            | Token::Level77
            | Token::Level88
            | Token::Number(_) => Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                format!(
                    "Unexpected number {token} in the entry for '{}'; is the period before it missing or past column 72?",
                    field.name
                ),
            )),
            // Level 66 and level 88 entries consist of a single clause. A later
            // one would be dropped or would give the entry storage.
            _ if matches!(
                field.kind,
                FieldKind::Renames { .. } | FieldKind::Condition { .. }
            ) =>
            {
                Err(self.error_here(
                    ErrorCode::CBKP001_SYNTAX,
                    format!(
                        "Unexpected '{token}' after the level-{} clause of '{}'",
                        field.level, field.name
                    ),
                ))
            }
            Token::Pic => self.parse_pic_field_clause(field),
            Token::Usage => self.parse_usage_field_clause(field),
            Token::Redefines => self.parse_redefines_field_clause(field),
            Token::Renames => self.parse_renames_field_clause(field),
            Token::Occurs => self.parse_occurs_field_clause(field),
            Token::Synchronized => self.parse_synchronized_field_clause(field),
            Token::Value => self.parse_value_field_clause(field),
            Token::Blank => self.parse_blank_field_clause(field),
            Token::Sign => self.parse_sign_field_clause(field),
            // `SIGN [IS]` is optional in front of the placement.
            Token::Leading | Token::Trailing | Token::Separate => self.parse_sign_clause(field),
            // `DISPLAY` without `USAGE`: the default, so nothing changes.
            Token::Display => {
                self.advance();
                Ok(())
            }
            Token::Comp => self.parse_comp_field_clause(field),
            Token::Comp3 => self.parse_comp3_field_clause(field),
            Token::Comp1 => self.parse_comp1_field_clause(field),
            Token::Comp2 => self.parse_comp2_field_clause(field),
            Token::Binary => self.parse_binary_field_clause(field),
            Token::Identifier(word) => self.parse_word_clause(field, &word),
            _ => Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                format!("Unexpected '{token}' in the entry for '{}'", field.name),
            )),
        }
    }

    /// Parse a clause whose keyword lexes as a plain identifier.
    ///
    /// Only words that cannot change the layout are accepted. Anything else is
    /// an error: skipping a word such as `COMP-5` or `POINTER` would silently
    /// move every later field.
    fn parse_word_clause(&mut self, field: &mut Field, word: &str) -> Result<()> {
        match word.to_ascii_uppercase().as_str() {
            "JUST" | "JUSTIFIED" => {
                self.advance();
                self.consume_word("RIGHT");
                Ok(())
            }
            "ASCENDING" | "DESCENDING" if field.occurs.is_some() => {
                self.advance();
                self.consume_word("KEY");
                self.skip_line_breaks();
                self.consume(&Token::Is);
                self.skip_name_list(word)
            }
            "INDEXED" if field.occurs.is_some() => {
                self.advance();
                self.consume_word("BY");
                self.skip_name_list(word)
            }
            "VALUES" if field.level == 88 => {
                self.advance();
                self.parse_level88_value_clause(field)
            }
            _ => Err(self.error_here(
                ErrorCode::CBKP011_UNSUPPORTED_CLAUSE,
                format!(
                    "Unsupported clause '{word}' in the entry for '{}'",
                    field.name
                ),
            )),
        }
    }

    /// Consume an optional word that lexes as a plain identifier. It may stand
    /// on the next line.
    pub(in crate::parser) fn consume_word(&mut self, expected: &str) -> bool {
        self.skip_line_breaks();
        let matches = matches!(
            self.current_token().map(|token_pos| &token_pos.token),
            Some(Token::Identifier(word)) if word.eq_ignore_ascii_case(expected)
        );
        if matches {
            self.advance();
        }
        matches
    }

    /// Skip the key or index names of an `OCCURS` phrase. They have no storage.
    fn skip_name_list(&mut self, phrase: &str) -> Result<()> {
        let mut found = false;
        loop {
            self.skip_line_breaks();
            if found && self.consume(&Token::Comma) {
                continue;
            }
            match self.current_token().and_then(try_extract_data_name) {
                Some(name) if !Self::is_clause_word(&name) => {
                    self.advance();
                    found = true;
                }
                _ if found => return Ok(()),
                _ => {
                    return Err(self.error_here(
                        ErrorCode::CBKP001_SYNTAX,
                        format!("Expected a data name after {phrase}"),
                    ));
                }
            }
        }
    }

    fn parse_pic_field_clause(&mut self, field: &mut Field) -> Result<()> {
        if !matches!(field.kind, FieldKind::Group) {
            return Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                format!(
                    "PIC clause for '{}' conflicts with an earlier PIC or USAGE clause",
                    field.name
                ),
            ));
        }
        self.advance();
        self.parse_pic_clause(field)
    }

    fn parse_usage_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        self.parse_usage_clause(field)
    }

    fn parse_redefines_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        self.parse_redefines_clause(field)
    }

    fn parse_renames_field_clause(&mut self, field: &mut Field) -> Result<()> {
        if field.level == 66 {
            return self.parse_renames(field);
        }

        Err(Error::new(
            ErrorCode::CBKP001_SYNTAX,
            format!(
                "RENAMES clause can only be used with level-66, not level {}",
                field.level
            ),
        ))
    }

    fn parse_occurs_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        self.parse_occurs_clause(field)
    }

    fn parse_synchronized_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        // LEFT and RIGHT do not move the field: alignment follows its usage.
        if !self.consume_word("LEFT") {
            self.consume_word("RIGHT");
        }
        field.synchronized = true;
        Ok(())
    }

    fn parse_value_field_clause(&mut self, field: &mut Field) -> Result<()> {
        if field.level == 88 {
            self.advance();
            return self.parse_level88_value_clause(field);
        }

        // Skip VALUE clauses for non-88 fields (metadata only).
        self.skip_value_clause()
    }

    fn parse_blank_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        self.parse_blank_when_zero_clause(field)
    }

    fn parse_sign_field_clause(&mut self, field: &mut Field) -> Result<()> {
        // #656 Phase C: SIGN SEPARATE is stable, documented COBOL behavior and
        // is parsed unconditionally (no runtime flag).
        self.advance();
        self.parse_sign_clause(field)
    }

    fn parse_comp_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        self.convert_to_binary_field(field)
    }

    fn parse_comp3_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        self.convert_to_packed_field(field)
    }

    fn parse_comp1_field_clause(&mut self, field: &mut Field) -> Result<()> {
        // #656 Phase C: COMP-1 is stable, documented COBOL behavior and is
        // parsed unconditionally (no runtime flag).
        self.advance();
        field.kind = FieldKind::FloatSingle;
        Ok(())
    }

    fn parse_comp2_field_clause(&mut self, field: &mut Field) -> Result<()> {
        // #656 Phase C: COMP-2 is stable, documented COBOL behavior and is
        // parsed unconditionally (no runtime flag).
        self.advance();
        field.kind = FieldKind::FloatDouble;
        Ok(())
    }

    fn parse_binary_field_clause(&mut self, field: &mut Field) -> Result<()> {
        self.advance();
        self.convert_to_binary_field(field)
    }
}
