use crate::error::{ErrorCode, ErrorContext};
use crate::internal::bounds;
use crate::lexer::{Token, TokenPos};
use crate::schema::Field;
use crate::{Error, Result};

use super::super::{Parser, try_extract_data_name};

impl Parser {
    /// Parse a single field definition.
    pub(in crate::parser) fn parse_field(&mut self) -> Result<Option<Field>> {
        let Some(level) = self.parse_field_level()? else {
            return Ok(None);
        };

        let name = self.parse_field_name(level)?;
        let mut field = Field::new(level, name);

        if matches!(level, 66 | 88) {
            // A separator comma after the name means the same as a space.
            self.skip_line_breaks();
            while self.consume(&Token::Comma) {
                self.skip_line_breaks();
            }
        }

        if level == 66 && !self.check(&Token::Renames) {
            return Err(self.error_here(
                ErrorCode::CBKP001_SYNTAX,
                format!("Level-66 field '{}' must have RENAMES clause", field.name),
            ));
        }

        if level == 88 {
            let has_values = match self.current_token().map(|token_pos| &token_pos.token) {
                Some(Token::Value) => true,
                Some(Token::Identifier(word)) => word.eq_ignore_ascii_case("VALUES"),
                _ => false,
            };
            if !has_values {
                return Err(self.error_here(
                    ErrorCode::CBKP001_SYNTAX,
                    format!(
                        "Level-88 condition '{}' must have a VALUE clause",
                        field.name
                    ),
                ));
            }
        }

        self.parse_field_clauses_until_period(&mut field)?;
        self.consume_field_period(&field)?;

        Ok(Some(field))
    }

    fn parse_field_level(&mut self) -> Result<Option<u8>> {
        let level = match self.current_token() {
            Some(TokenPos {
                token: Token::Level(n),
                ..
            }) => {
                let level = *n;
                self.advance();
                level
            }
            Some(TokenPos {
                token: Token::Level66,
                ..
            }) => {
                self.advance();
                66
            }
            Some(TokenPos {
                token: Token::Level77,
                ..
            }) => {
                self.advance();
                77
            }
            Some(TokenPos {
                token: Token::Level88,
                ..
            }) => {
                self.advance();
                88
            }
            Some(TokenPos {
                token: Token::Number(n),
                line,
                ..
            }) => return self.parse_numeric_level_token(*n, *line),
            _ => return self.parse_non_entry_statement(),
        };

        Ok(Some(level))
    }

    fn parse_numeric_level_token(&mut self, number: u32, line: usize) -> Result<Option<u8>> {
        if number == 0 || (50..=99).contains(&number) {
            return Err(invalid_level_error(number, line));
        }

        if (1..=49).contains(&number) {
            self.advance();
            return Ok(Some(number as u8));
        }

        self.parse_non_entry_statement()
    }

    /// Step over the few statements that may stand between data entries without
    /// affecting the layout, and reject every other one.
    ///
    /// Skipping an unknown statement would lose storage: `COPY ADDR.` stands
    /// for fields the parser never sees, and `O5 NAME PIC X.` is a field with a
    /// mistyped level number.
    fn parse_non_entry_statement(&mut self) -> Result<Option<u8>> {
        let Some(token) = self
            .current_token()
            .map(|token_pos| token_pos.token.clone())
        else {
            return Ok(None);
        };

        let is_neutral = match &token {
            // A stray period is an empty statement.
            Token::Period => true,
            Token::Identifier(word) => ["EJECT", "SKIP1", "SKIP2", "SKIP3"]
                .iter()
                .any(|control| word.eq_ignore_ascii_case(control)),
            Token::Number(_) => self.is_sequence_number(),
            Token::EditedPic(text) => {
                text.bytes().all(|b| b.is_ascii_digit()) && self.is_sequence_number()
            }
            _ => false,
        };
        if is_neutral {
            self.advance();
            return Ok(None);
        }

        // `TITLE 'text'` is a listing control like EJECT.
        if matches!(&token, Token::Identifier(word) if word.eq_ignore_ascii_case("TITLE"))
            && matches!(
                self.peek_next().map(|next| &next.token),
                Some(Token::StringLiteral(text)) if !text.contains('\n')
            )
        {
            self.advance();
            self.advance();
            return Ok(None);
        }

        let is_include = match &token {
            Token::Identifier(word) => ["COPY", "EXEC", "INCLUDE"]
                .iter()
                .any(|directive| word.eq_ignore_ascii_case(directive)),
            // `++INCLUDE` and `-INC`
            Token::EditedPic(text) => text == "++" || text == "-",
            _ => false,
        };
        if is_include {
            return Err(self.error_here(
                ErrorCode::CBKP011_UNSUPPORTED_CLAUSE,
                "Include directives are not expanded; insert the included copybook before parsing",
            ));
        }

        Err(self.error_here(
            ErrorCode::CBKP001_SYNTAX,
            format!("Expected a level number at the start of a statement, found '{token}'"),
        ))
    }

    /// Whether the current number is a sequence number in free-form text: it is
    /// followed by a level number or by the end of its line. `105 NAME ...` is
    /// followed by a name, so it is a mistyped level instead.
    fn is_sequence_number(&self) -> bool {
        self.peek_next().is_none_or(|next| {
            matches!(
                next.token,
                Token::Level(_)
                    | Token::Level66
                    | Token::Level77
                    | Token::Level88
                    | Token::Number(1..=9)
                    | Token::Newline
                    | Token::InlineComment(_)
                    | Token::Eof
            )
        })
    }

    /// Build an error that points at the line of the current token.
    pub(in crate::parser) fn error_here(
        &self,
        code: ErrorCode,
        message: impl Into<String>,
    ) -> Error {
        let line = self.current_token().map_or(0, |token_pos| token_pos.line);
        error_at_line(code, message, line)
    }

    fn parse_field_name(&mut self, level: u8) -> Result<String> {
        match self.current_token().and_then(try_extract_data_name) {
            Some(name) => {
                self.advance();
                Ok(normalize_filler_name(name, self.options.emit_filler))
            }
            None => Err(Error::new(
                ErrorCode::CBKP001_SYNTAX,
                format!("Expected field name after level {level}"),
            )),
        }
    }

    fn parse_field_clauses_until_period(&mut self, field: &mut Field) -> Result<()> {
        while !self.check(&Token::Period) && !self.is_at_end() {
            self.parse_field_clause(field)?;
        }

        Ok(())
    }

    fn consume_field_period(&mut self, field: &Field) -> Result<()> {
        if self.consume(&Token::Period) {
            return Ok(());
        }

        Err(Error::new(
            ErrorCode::CBKP001_SYNTAX,
            format!("Expected period after field definition for {}", field.name),
        ))
    }
}

fn normalize_filler_name(name: String, emit_filler: bool) -> String {
    if name.eq_ignore_ascii_case("FILLER") && !emit_filler {
        return "FILLER".to_string();
    }

    name
}

fn invalid_level_error(number: u32, line: usize) -> Error {
    error_at_line(
        ErrorCode::CBKP001_SYNTAX,
        format!("Invalid level number '{number}'"),
        line,
    )
}

fn error_at_line(code: ErrorCode, message: impl Into<String>, line: usize) -> Error {
    let safe_line_number = bounds::usize_to_u32(line, "error context line number").ok();

    Error::new(code, message).with_context(ErrorContext {
        record_index: None,
        field_path: None,
        byte_offset: None,
        line_number: safe_line_number,
        details: None,
    })
}
