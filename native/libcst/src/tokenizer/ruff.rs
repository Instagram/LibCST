// Copyright (c) Meta Platforms, Inc. and affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

//! Builds LibCST's token stream from Ruff's lexer.
//!
//! LibCST's grammar and whitespace parser expect the token stream of its old CPython-derived
//! tokenizer: comments and non-logical newlines are dropped, keywords are `Name`s, indents and
//! dedents are empty tokens after the indentation, and adjacent tokens share the whitespace state
//! between them.

use std::cell::RefCell;

use ruff_python_ast::token::TokenFlags;
use ruff_python_ast::token::TokenKind;
use ruff_python_parser::lexer::lex;
use ruff_python_parser::Mode;
use ruff_source_file::LineIndex;
use ruff_text_size::Ranged;
use ruff_text_size::TextRange;
use ruff_text_size::TextSize;

use super::whitespace_parser::Config;
use super::whitespace_parser::State as WhitespaceState;
use super::whitespace_parser::StateId;
use super::TokError;
use super::TokType;
use super::Token;

/// Tokenizes `text` with Ruff's lexer, ignoring a leading UTF-8 BOM. The `Config` holds the
/// whitespace states the tokens refer to.
///
/// This only lexes: Ruff's lexer defers some errors, such as bad number literals and dedents
/// that match no outer block, to its parser, so those surface here as ordinary or invalid
/// tokens rather than the specific `TokError` the old tokenizer reported.
pub fn tokenize(text: &str) -> Result<(Vec<Token<'_>>, Config<'_>), TokError<'_>> {
    let text = text.strip_prefix('\u{feff}').unwrap_or(text);
    let mut lexer = lex(text, Mode::Module);
    // A long string literal is one token, so do not size the vectors by the input alone.
    let mut builder = TokenStreamBuilder::new(text, (text.len() / 8).min(8192));
    loop {
        let kind = lexer.next_token();
        if builder.push(kind, lexer.current_range(), lexer.current_flags())? {
            return Ok(builder.finish());
        }
    }
}

/// Builds the token stream from the tokens of a Ruff parse without errors. Those tokens omit the
/// end of the file, and their flags only matter for errors.
pub(crate) fn tokenize_parsed<'a>(
    text: &'a str,
    tokens: &[ruff_python_ast::token::Token],
) -> Result<(Vec<Token<'a>>, Config<'a>), TokError<'a>> {
    // Comments and non-logical newlines become trivia, and the end of the file is added.
    let token_count = tokens
        .iter()
        .filter(|t| !matches!(t.kind(), TokenKind::Comment | TokenKind::NonLogicalNewline))
        .count()
        + 1;
    let mut builder = TokenStreamBuilder::new(text, token_count);
    for token in tokens {
        builder.push(token.kind(), token.range(), TokenFlags::empty())?;
    }
    let eof = TextRange::empty(TextSize::try_from(text.len()).expect("should fit: Ruff parsed it"));
    builder.push(TokenKind::EndOfFile, eof, TokenFlags::empty())?;
    Ok(builder.finish())
}

/// The most indentation levels LibCST's tokenizer allows, as in CPython. Nesting is limited
/// because building and inflating the CST recurse once per level.
const MAX_INDENT: usize = 100;

/// Finds the line of token boundaries in Ruff's line index, moving forward through the lines as
/// the tokens do.
struct Lines<'a> {
    text: &'a str,
    index: LineIndex,
    /// The zero-based line of the last offset looked up.
    line: usize,
    /// The last offset looked up.
    offset: usize,
}

impl<'a> Lines<'a> {
    fn new(text: &'a str) -> Self {
        Self {
            text,
            index: LineIndex::from_source_text(text),
            line: 0,
            offset: 0,
        }
    }

    fn line_start(&self, line: usize) -> usize {
        self.index.line_starts()[line].to_usize()
    }

    /// Moves to byte `offset`; offsets are usually looked up in order.
    fn advance_to(&mut self, offset: usize) {
        if offset < self.offset {
            self.line = 0;
        }
        let starts = self.index.line_starts();
        while starts
            .get(self.line + 1)
            .is_some_and(|start| start.to_usize() <= offset)
        {
            self.line += 1;
        }
        self.offset = offset;
    }

    /// The one-based line of the current offset.
    fn line_number(&self) -> usize {
        self.line + 1
    }

    /// The byte column of the current offset.
    fn byte_column(&self) -> usize {
        self.offset - self.line_start(self.line)
    }

    /// Whether the current line is joined to the line before it by a line continuation, that is,
    /// whether the line before is only whitespace and a backslash. No CST node can own such a
    /// line before a statement, so accepting it would drop it when generating code.
    fn joined_by_continuation(&self) -> bool {
        let Some(previous) = self.line.checked_sub(1) else {
            return false;
        };
        let line = &self.text[self.line_start(previous)..self.line_start(self.line)];
        let content = line.trim_end_matches(['\n', '\r']);
        content.ends_with('\\') && content.trim_start_matches([' ', '\t', '\x0c']) == "\\"
    }
}

struct TokenStreamBuilder<'a> {
    text: &'a str,
    lines: Lines<'a>,
    tokens: Vec<Token<'a>>,
    /// Whitespace states; the first is the start of the file.
    states: Vec<RefCell<WhitespaceState<'a>>>,
    absolute_indents: Vec<&'a str>,
    /// CPython's widths of each entry in `absolute_indents`.
    indent_widths: Vec<IndentWidth>,
    /// Whether the next token starts a logical line.
    at_line_start: bool,
    default_indent: Option<&'a str>,
    open_brackets: Vec<char>,
    /// Whether each interpolated string still open is triple-quoted, innermost last. Ruff's
    /// lexer reports an unclosed one only in its error list, and emits no end token for it.
    open_strings: Vec<bool>,
}

impl<'a> TokenStreamBuilder<'a> {
    fn new(text: &'a str, token_capacity: usize) -> Self {
        let mut builder = Self {
            text,
            lines: Lines::new(text),
            tokens: Vec::with_capacity(token_capacity),
            states: Vec::with_capacity(token_capacity + 1),
            absolute_indents: Vec::new(),
            indent_widths: Vec::new(),
            at_line_start: true,
            default_indent: None,
            open_brackets: Vec::new(),
            open_strings: Vec::new(),
        };
        builder.states.push(RefCell::default());
        builder
    }

    /// Adds one Ruff token. Returns true once the end of the file is reached.
    fn push(
        &mut self,
        kind: TokenKind,
        range: TextRange,
        flags: TokenFlags,
    ) -> Result<bool, TokError<'a>> {
        let Some(r#type) = self.token_type(kind, range, flags)? else {
            return Ok(false);
        };
        let end = range.end().to_usize();
        let start = match r#type {
            TokType::Indent | TokType::Dedent => end,
            _ => range.start().to_usize(),
        };
        self.end_trivia(start, r#type);
        self.lines.advance_to(start);
        if r#type == TokType::Indent {
            if self.lines.joined_by_continuation() {
                return Err(TokError::ContinuationBeforeStatement);
            }
        } else if r#type != TokType::Dedent {
            if self.at_line_start && r#type != TokType::EndMarker {
                if self.lines.joined_by_continuation() {
                    return Err(TokError::ContinuationBeforeStatement);
                }
                self.check_indentation(start)?;
            }
            self.at_line_start = r#type == TokType::Newline;
        }
        self.lines.advance_to(end);

        let relative_indent = match r#type {
            TokType::Indent => Some(self.indent(&self.text[range])?),
            TokType::Dedent => {
                self.absolute_indents.pop();
                self.indent_widths.pop();
                self.set_previous_indent();
                None
            }
            _ => None,
        };
        self.track_brackets(kind)?;
        match r#type {
            TokType::FStringStart | TokType::TStringStart => {
                let start = &self.text[start..end];
                self.open_strings
                    .push(start.contains("'''") || start.contains("\"\"\""));
            }
            TokType::FStringEnd | TokType::TStringEnd => {
                self.open_strings.pop();
            }
            TokType::EndMarker => {
                if let Some(triple_quoted) = self.open_strings.last() {
                    return Err(if *triple_quoted {
                        TokError::UnterminatedTripleQuotedString
                    } else {
                        TokError::UnterminatedString
                    });
                }
            }
            _ => {}
        }

        let whitespace_before = self.previous_whitespace();
        let whitespace_after = match r#type {
            TokType::Indent | TokType::Dedent | TokType::EndMarker => whitespace_before,
            _ => {
                self.states.push(RefCell::new(WhitespaceState {
                    line: self.lines.line_number(),
                    column_byte: self.lines.byte_column(),
                    byte_offset: end,
                    absolute_indent: self.absolute_indents.last().copied().unwrap_or(""),
                    is_parenthesized: !self.open_brackets.is_empty(),
                    trivia_end: end,
                    plain_trivia: false,
                }));
                self.previous_whitespace()
            }
        };
        self.tokens.push(Token {
            r#type,
            string: &self.text[start..end],
            range: TextRange::new(
                TextSize::try_from(start).expect("should fit: Ruff lexed it"),
                range.end(),
            ),
            whitespace_before,
            whitespace_after,
            relative_indent,
        });
        Ok(r#type == TokType::EndMarker)
    }

    /// Maps a Ruff token to LibCST's token type, or `None` for tokens LibCST does not emit.
    fn token_type(
        &self,
        kind: TokenKind,
        range: TextRange,
        flags: TokenFlags,
    ) -> Result<Option<TokType>, TokError<'a>> {
        if flags.contains(TokenFlags::UNCLOSED_STRING) {
            return Err(if flags.contains(TokenFlags::TRIPLE_QUOTED_STRING) {
                TokError::UnterminatedTripleQuotedString
            } else {
                TokError::UnterminatedString
            });
        }
        Ok(Some(match kind {
            TokenKind::Comment | TokenKind::NonLogicalNewline => return Ok(None),
            TokenKind::Unknown | TokenKind::IpyEscapeCommand => {
                return Err(TokError::InvalidToken(&self.text[range]));
            }
            TokenKind::Async => TokType::Async,
            TokenKind::Await => TokType::Await,
            TokenKind::Identifier => TokType::Name,
            kind if kind.is_keyword() => TokType::Name,
            TokenKind::Int | TokenKind::Float | TokenKind::Complex => TokType::Number,
            TokenKind::String => TokType::String,
            TokenKind::FStringStart => TokType::FStringStart,
            TokenKind::FStringMiddle => TokType::FStringString,
            TokenKind::FStringEnd => TokType::FStringEnd,
            TokenKind::TStringStart => TokType::TStringStart,
            TokenKind::TStringMiddle => TokType::TStringString,
            TokenKind::TStringEnd => TokType::TStringEnd,
            TokenKind::Newline => TokType::Newline,
            TokenKind::Indent => TokType::Indent,
            TokenKind::Dedent => TokType::Dedent,
            TokenKind::EndOfFile => TokType::EndMarker,
            _ => TokType::Op,
        }))
    }

    /// Pushes a new indentation level and returns the part added to the enclosing level.
    fn indent(&mut self, absolute_indent: &'a str) -> Result<&'a str, TokError<'a>> {
        let relative_indent = match self.absolute_indents.last() {
            Some(enclosing) => absolute_indent
                .strip_prefix(enclosing)
                .ok_or(TokError::Dedent)?,
            None => absolute_indent,
        };
        if self.absolute_indents.len() + 1 >= MAX_INDENT {
            return Err(TokError::TooDeep);
        }
        let width = IndentWidth::of(absolute_indent);
        let enclosing = self.indent_widths.last().copied().unwrap_or_default();
        if width.columns <= enclosing.columns || width.alt_columns <= enclosing.alt_columns {
            return Err(TokError::TabSpace);
        }
        self.absolute_indents.push(absolute_indent);
        self.indent_widths.push(width);
        self.set_previous_indent();
        self.default_indent.get_or_insert(relative_indent);
        Ok(relative_indent)
    }

    /// Checks the indentation of the logical line starting at byte `start` the way CPython does:
    /// Ruff counts a tab as fewer columns, so it accepts some mixes of tabs and spaces that CPython
    /// and LibCST reject, and the whitespace parser would rewrite their indentation.
    fn check_indentation(&self, start: usize) -> Result<(), TokError<'a>> {
        let indentation = &self.text[start - self.lines.byte_column()..start];
        let expected = self.indent_widths.last().copied().unwrap_or_default();
        if IndentWidth::of(indentation) == expected {
            Ok(())
        } else {
            Err(TokError::TabSpace)
        }
    }

    /// The whitespace before an indent or dedent (after the preceding newline) already belongs to
    /// the new indentation level.
    fn set_previous_indent(&mut self) {
        if self.tokens.is_empty() {
            return;
        }
        let indent = self.absolute_indents.last().copied().unwrap_or("");
        if let Some(state) = self.states.last_mut() {
            state.get_mut().absolute_indent = indent;
        }
    }

    /// Records that the trivia after the last token ends where the next token starts. The
    /// whitespace parser also consumes the text of `Newline` tokens, so trivia before one is never
    /// plain.
    fn end_trivia(&mut self, next_token_start: usize, next_token_type: TokType) {
        let state = self
            .states
            .last_mut()
            .expect("should have the start-of-file state")
            .get_mut();
        // Indents, dedents and the end of the file can share a state and a position.
        if state.trivia_end == next_token_start && state.trivia_end > state.byte_offset {
            state.plain_trivia &= next_token_type != TokType::Newline;
            return;
        }
        state.trivia_end = next_token_start;
        state.plain_trivia = next_token_type != TokType::Newline
            && self.text.as_bytes()[state.byte_offset..next_token_start]
                .iter()
                .all(|b| matches!(b, b' ' | b'\t' | b'\x0c'));
    }

    /// The state after the last token, or the start of the file.
    fn previous_whitespace(&self) -> StateId {
        StateId::new(self.states.len() - 1)
    }

    fn finish(self) -> (Vec<Token<'a>>, Config<'a>) {
        let config = Config::new(
            self.text,
            self.lines.index,
            self.default_indent.unwrap_or("    "),
            self.states,
        );
        (self.tokens, config)
    }

    fn track_brackets(&mut self, kind: TokenKind) -> Result<(), TokError<'a>> {
        let (opening, closing) = match kind {
            TokenKind::Lpar | TokenKind::Lsqb | TokenKind::Lbrace => {
                self.open_brackets.push(match kind {
                    TokenKind::Lpar => '(',
                    TokenKind::Lsqb => '[',
                    _ => '{',
                });
                return Ok(());
            }
            TokenKind::Rpar => ('(', ')'),
            TokenKind::Rsqb => ('[', ']'),
            TokenKind::Rbrace => ('{', '}'),
            _ => return Ok(()),
        };
        match self.open_brackets.pop() {
            Some(open) if open == opening => Ok(()),
            Some(open) => Err(TokError::MismatchedClosingParen(open, closing)),
            None => Err(TokError::UnmatchedClosingParen(closing)),
        }
    }
}

/// The width of an indentation as CPython's tokenizer measures it: once with tabs to the next
/// multiple of 8 columns and once with every character as one column. Two lines are at the same
/// level only if both widths match.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct IndentWidth {
    columns: usize,
    alt_columns: usize,
}

impl IndentWidth {
    fn of(indentation: &str) -> Self {
        indentation
            .bytes()
            .fold(Self::default(), |width, byte| match byte {
                b'\t' => Self {
                    columns: (width.columns / 8 + 1) * 8,
                    alt_columns: width.alt_columns + 1,
                },
                // A form feed resets the indentation, as in CPython.
                b'\x0c' => Self::default(),
                _ => Self {
                    columns: width.columns + 1,
                    alt_columns: width.alt_columns + 1,
                },
            })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn error(text: &str) -> TokError<'_> {
        match tokenize(text) {
            Ok(_) => panic!("{text:?} should not tokenize"),
            Err(e) => e,
        }
    }

    #[test]
    fn rejects_what_libcst_rejects() {
        // Ruff reports a decimal literal with leading zeros as an invalid token.
        assert_eq!(error("x = 007\n"), TokError::InvalidToken("007"));
        assert_eq!(error("x = 'abc\n"), TokError::UnterminatedString);
        assert_eq!(
            error("x = '''abc\n"),
            TokError::UnterminatedTripleQuotedString
        );
        assert_eq!(
            error("x = (]\n"),
            TokError::MismatchedClosingParen('(', ']')
        );
        assert_eq!(error("x = )\n"), TokError::UnmatchedClosingParen(')'));
        assert_eq!(error("x = $\n"), TokError::InvalidToken("$"));
        // Ruff's lexer emits no end token for an unclosed interpolated string.
        for unclosed in ["f\"abc", "f\"abc\n", "f\"{x", "t\"abc", "f\"{x}abc\n"] {
            assert_eq!(
                error(unclosed),
                TokError::UnterminatedString,
                "{unclosed:?}"
            );
        }
        assert_eq!(error("f'''abc\n"), TokError::UnterminatedTripleQuotedString);
        assert!(tokenize("\u{feff}x = 1\n").is_ok(), "a BOM should tokenize");
    }

    #[test]
    fn rejects_inconsistent_tabs_and_spaces() {
        // CPython counts a tab as 8 columns, so these lines are not at the same level, while Ruff
        // counts it as fewer and accepts them.
        assert_eq!(error("if a:\n  b\n \tc\n"), TokError::TabSpace);
        assert_eq!(error("if a:\n \tb\n  c\n"), TokError::TabSpace);
        assert_eq!(error("if a:\n  if b:\n    c\n \td\n"), TokError::TabSpace);
        for consistent in [
            "if a:\n\tb\n\tc\n",
            "if a:\n  \tb\n  \tc\n",
            "if a:\n\tb\nc\n",
        ] {
            assert!(
                tokenize(consistent).is_ok(),
                "{consistent:?} should tokenize"
            );
        }
    }

    #[test]
    fn rejects_too_many_indentation_levels() {
        let nested = |levels: usize| {
            let mut src: String = (0..levels)
                .map(|i| format!("{}if a:\n", " ".repeat(i)))
                .collect();
            src.push_str(&" ".repeat(levels));
            src.push_str("pass\n");
            src
        };
        // Like upstream, 99 levels are allowed and the 100th is too deep.
        assert!(tokenize(&nested(99)).is_ok(), "99 levels should tokenize");
        assert_eq!(error(&nested(100)), TokError::TooDeep);
    }

    #[test]
    fn rejects_continuation_joining_a_statement() {
        for joined in [
            "if x:\n    y\n\\\nz\n",
            "class C:\n\\\n    pass\n",
            // At the same level too, where the line would otherwise be dropped silently.
            "if a:\n  b\n  \\\n  c\n",
            "a\n\\\nb\n",
            "\\\na\n",
            "if a:\n  b\n \t\\\n c\n",
        ] {
            assert_eq!(
                error(joined),
                TokError::ContinuationBeforeStatement,
                "{joined:?}"
            );
        }
        // The continuation joins a blank or comment line, which an empty line can own.
        for unaffected in [
            "if x:\n    pass\n    \\\n\nz\n",
            "if x:\n    pass\n    \\\n    # c\nz\n",
            "if x:\n    pass\n    # c \\\nz\n",
            "if x:\n    y\n    \\\n# tail",
            "if x:\n    y\n\\\n# tail",
            "if x:\n    if y:\n        z\n    \\\n# tail",
        ] {
            assert!(
                tokenize(unaffected).is_ok(),
                "{unaffected:?} should tokenize"
            );
        }
    }

    #[test]
    fn tracks_lines_and_columns() {
        let Ok((tokens, config)) = tokenize("a\r\nb\rc\n\u{e9} = 1\n") else {
            panic!("should tokenize");
        };
        let starts: Vec<_> = tokens
            .iter()
            .filter(|t| t.r#type != TokType::Newline)
            .map(|t| {
                let position = config.line_column(t.range.start());
                (
                    t.string,
                    position.line.get(),
                    position.column.to_zero_indexed(),
                    t.range.start().to_usize(),
                )
            })
            .collect();
        // `\r\n` and a lone `\r` both end a line; columns count characters, not bytes.
        assert_eq!(
            starts,
            [
                ("a", 1, 0, 0),
                ("b", 2, 0, 3),
                ("c", 3, 0, 5),
                ("\u{e9}", 4, 0, 7),
                ("=", 4, 2, 10),
                ("1", 4, 4, 12),
                ("", 5, 0, 14),
            ]
        );
    }
}
