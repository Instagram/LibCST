// Copyright (c) Meta Platforms, Inc. and affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree

use std::cell::RefCell;
use std::cell::RefMut;

use memchr::memchr2;
use ruff_source_file::find_newline;
use ruff_source_file::LineColumn;
use ruff_source_file::LineIndex;
use ruff_text_size::TextSize;
use thiserror::Error;

use crate::nodes::Comment;
use crate::nodes::EmptyLine;
use crate::nodes::Fakeness;
use crate::nodes::Newline;
use crate::nodes::ParenthesizableWhitespace;
use crate::nodes::ParenthesizedWhitespace;
use crate::nodes::SimpleWhitespace;
use crate::nodes::TrailingWhitespace;

#[allow(clippy::upper_case_acronyms, clippy::enum_variant_names)]
#[derive(Error, Debug, PartialEq, Eq)]
pub enum WhitespaceError {
    #[error("WTF")]
    WTF,
    #[error("Internal error while parsing whitespace: {0}")]
    InternalError(String),
    #[error("Failed to parse mandatory trailing whitespace")]
    TrailingWhitespaceError,
}

type Result<T> = std::result::Result<T, WhitespaceError>;

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct State<'a> {
    pub line: usize, // one-indexed (to match parso's behavior)
    pub column_byte: usize,
    pub absolute_indent: &'a str,
    pub is_parenthesized: bool,
    pub byte_offset: usize,
    /// Where the trivia that starts at this state ends: the start of the next token.
    pub(crate) trivia_end: usize,
    /// Whether that trivia is only spaces, tabs and form feeds.
    pub(crate) plain_trivia: bool,
}

impl<'a> Default for State<'a> {
    fn default() -> Self {
        Self {
            line: 1,
            column_byte: 0,
            absolute_indent: "",
            is_parenthesized: false,
            byte_offset: 0,
            trivia_end: 0,
            plain_trivia: false,
        }
    }
}

/// Identifies one of the whitespace states that tokens share with their neighbors.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StateId(u32);

impl StateId {
    pub(crate) fn new(index: usize) -> Self {
        Self(u32::try_from(index).expect("should have fewer than 2^32 whitespace states"))
    }
}

/// The source text, its lines and the whitespace state between every pair of tokens, all
/// recorded while tokenizing.
pub struct Config<'a> {
    pub input: &'a str,
    lines: LineIndex,
    /// The number of lines, not counting the empty line after a trailing newline.
    num_lines: usize,
    pub default_newline: &'a str,
    pub default_indent: &'a str,
    states: Vec<RefCell<State<'a>>>,
}

impl<'a> Config<'a> {
    pub(crate) fn new(
        input: &'a str,
        lines: LineIndex,
        default_indent: &'a str,
        states: Vec<RefCell<State<'a>>>,
    ) -> Self {
        let num_lines = lines
            .line_starts()
            .partition_point(|start| start.to_usize() < input.len());
        Self {
            input,
            lines,
            num_lines,
            default_newline: find_newline(input).map_or("\n", |(_, ending)| ending.as_str()),
            default_indent,
            states,
        }
    }

    /// The line and character column of byte `offset`, such as a token's start.
    pub fn line_column(&self, offset: TextSize) -> LineColumn {
        self.lines.line_column(offset, self.input)
    }

    /// The whitespace state `id`, for parsing the whitespace it starts at.
    pub(crate) fn state(&self, id: StateId) -> RefMut<'_, State<'a>> {
        self.states[id.0 as usize].borrow_mut()
    }

    pub fn has_trailing_newline(&self) -> bool {
        self.input.ends_with('\n')
            && !self.input.ends_with("\\\n")
            && !self.input.ends_with("\\\r\n")
    }

    fn num_lines(&self) -> usize {
        self.num_lines
    }

    /// Where line `line_number` starts and ends, including its newline.
    fn line_bounds(&self, line_number: usize) -> Result<(usize, usize)> {
        let index = line_number
            .checked_sub(1)
            .filter(|&index| index < self.num_lines)
            .ok_or_else(|| {
                WhitespaceError::InternalError(format!(
                    "tried to get line {} which is out of range",
                    line_number
                ))
            })?;
        let starts = self.lines.line_starts();
        let end = starts
            .get(index + 1)
            .map_or(self.input.len(), |end| end.to_usize());
        Ok((starts[index].to_usize(), end))
    }

    #[cfg(test)]
    fn get_line(&self, line_number: usize) -> Result<&'a str> {
        let (start, end) = self.line_bounds(line_number)?;
        Ok(&self.input[start..end])
    }

    /// The rest of the trivia at `state` if it is only spaces, tabs and form feeds, and is not at
    /// the end of the input (where a fake newline can be parsed).
    fn plain_trivia(&self, state: &State) -> Option<&'a str> {
        (state.plain_trivia && state.trivia_end < self.input.len())
            .then(|| &self.input[state.byte_offset..state.trivia_end])
    }

    /// The rest of the line at `state`, including its newline.
    fn rest_of_line(&self, state: &State) -> Result<&'a str> {
        let (start, end) = self.line_bounds(state.line)?;
        self.input
            .get(start + state.column_byte..end)
            .ok_or_else(|| {
                WhitespaceError::InternalError(format!(
                    "Column index {} out of range for line {}",
                    state.column_byte, state.line
                ))
            })
    }
}

#[derive(Debug)]
enum ParsedEmptyLine<'a> {
    NoIndent,
    Line(EmptyLine<'a>),
}

fn parse_empty_line<'a>(
    config: &Config<'a>,
    state: &mut State,
    override_absolute_indent: Option<&'a str>,
) -> Result<ParsedEmptyLine<'a>> {
    let mut speculative_state = state.clone();
    if let Ok(indent) = parse_indent(config, &mut speculative_state, override_absolute_indent) {
        let whitespace = parse_simple_whitespace(config, &mut speculative_state)?;
        let comment = parse_comment(config, &mut speculative_state)?;
        if let Some(newline) = parse_newline(config, &mut speculative_state)? {
            *state = speculative_state;
            return Ok(ParsedEmptyLine::Line(EmptyLine {
                indent,
                whitespace,
                comment,
                newline,
            }));
        }
    }
    Ok(ParsedEmptyLine::NoIndent)
}

/// Parses empty lines. With `override_absolute_indent`, the trailing lines that are not indented at
/// that level are left for the next statement. `state` ends after the last line returned.
fn _parse_empty_lines<'a>(
    config: &Config<'a>,
    state: &mut State<'a>,
    override_absolute_indent: Option<&'a str>,
) -> Result<Vec<EmptyLine<'a>>> {
    // We don't know what the last line with indent=True is, and there could be indent=False lines
    // interspersed with indent=True lines, so we need to speculatively parse all possible empty
    // lines, and then unwind to the last empty line with indent=True.
    let mut lines = vec![];
    let mut kept = 0;
    let mut speculative_state = state.clone();
    loop {
        let last_state = speculative_state.clone();
        let parsed_line =
            parse_empty_line(config, &mut speculative_state, override_absolute_indent)?;
        if speculative_state == last_state {
            break;
        }
        match parsed_line {
            ParsedEmptyLine::NoIndent => break,
            ParsedEmptyLine::Line(line) => {
                let keep = override_absolute_indent.is_none() || line.indent;
                lines.push(line);
                if keep {
                    kept = lines.len();
                    *state = speculative_state.clone();
                }
            }
        }
    }
    lines.truncate(kept);
    Ok(lines)
}

pub fn parse_empty_lines<'a>(
    config: &Config<'a>,
    state: &mut State<'a>,
    override_absolute_indent: Option<&'a str>,
) -> Result<Vec<EmptyLine<'a>>> {
    if config.plain_trivia(state).is_some() {
        return Ok(vec![]);
    }
    _parse_empty_lines(config, state, override_absolute_indent)
}

pub fn parse_comment<'a>(config: &Config<'a>, state: &mut State) -> Result<Option<Comment<'a>>> {
    let newline_after = config.rest_of_line(state)?;
    if newline_after.as_bytes().first() != Some(&b'#') {
        return Ok(None);
    }
    let comment_str = if let Some(idx) = memchr2(b'\n', b'\r', newline_after.as_bytes()) {
        &newline_after[..idx]
    } else {
        newline_after
    };
    advance_this_line(state, comment_str.len());
    Ok(Some(Comment(comment_str)))
}

pub fn parse_newline<'a>(config: &Config<'a>, state: &mut State) -> Result<Option<Newline<'a>>> {
    let newline_after = config.rest_of_line(state)?;
    let len = match newline_after.as_bytes() {
        [b'\n', ..] => 1,
        [b'\r', b'\n', ..] => 2,
        [b'\r', ..] => 1,
        _ => 0,
    };
    if len > 0 {
        let newline_str = &newline_after[..len];
        if len != newline_after.len() {
            return Err(WhitespaceError::InternalError(format!(
                "Found newline at ({}, {}) but it's not EOL",
                state.line, state.column_byte
            )));
        }
        advance_this_line(state, len);
        if state.line < config.num_lines() {
            // The newline ends the line, so the next line starts here.
            state.line += 1;
            state.column_byte = 0;
        }
        return Ok(Some(Newline(
            if newline_str == config.default_newline {
                None
            } else {
                Some(newline_str)
            },
            Fakeness::Real,
        )));
    }

    // If we're at the end of the file but not on BOL, that means this is the fake
    // newline inserted by the tokenizer.
    if state.byte_offset == config.input.len() && state.column_byte != 0 {
        return Ok(Some(Newline(None, Fakeness::Fake)));
    }
    Ok(None)
}

pub fn parse_optional_trailing_whitespace<'a>(
    config: &Config<'a>,
    state: &mut State,
) -> Result<Option<TrailingWhitespace<'a>>> {
    if config.plain_trivia(state).is_some() {
        return Ok(None);
    }
    let mut speculative_state = state.clone();
    let whitespace = parse_simple_whitespace(config, &mut speculative_state)?;
    let comment = parse_comment(config, &mut speculative_state)?;
    if let Some(newline) = parse_newline(config, &mut speculative_state)? {
        *state = speculative_state;
        Ok(Some(TrailingWhitespace {
            whitespace,
            comment,
            newline,
        }))
    } else {
        Ok(None)
    }
}

pub fn parse_trailing_whitespace<'a>(
    config: &Config<'a>,
    state: &mut State,
) -> Result<TrailingWhitespace<'a>> {
    match parse_optional_trailing_whitespace(config, state)? {
        Some(ws) => Ok(ws),
        _ => Err(WhitespaceError::TrailingWhitespaceError),
    }
}

fn parse_indent<'a>(
    config: &Config<'a>,
    state: &mut State,
    override_absolute_indent: Option<&'a str>,
) -> Result<bool> {
    let absolute_indent = override_absolute_indent.unwrap_or(state.absolute_indent);
    if state.column_byte != 0 {
        let (start, end) = config.line_bounds(state.line)?;
        if state.column_byte == end - start && state.line == config.num_lines() {
            Ok(false)
        } else {
            Err(WhitespaceError::InternalError(
                "Column should not be 0 when parsing an index".to_string(),
            ))
        }
    } else {
        Ok(
            if config.rest_of_line(state)?.starts_with(absolute_indent) {
                state.column_byte += absolute_indent.len();
                state.byte_offset += absolute_indent.len();
                true
            } else {
                false
            },
        )
    }
}

/// Moves `offset` bytes along the current line; callers take `offset` from the rest of the line.
fn advance_this_line(state: &mut State, offset: usize) {
    state.column_byte += offset;
    state.byte_offset += offset;
}

pub fn parse_simple_whitespace<'a>(
    config: &Config<'a>,
    state: &mut State,
) -> Result<SimpleWhitespace<'a>> {
    if let Some(whitespace) = config.plain_trivia(state) {
        state.column_byte += whitespace.len();
        state.byte_offset += whitespace.len();
        return Ok(SimpleWhitespace(whitespace));
    }
    let start_offset = state.byte_offset;
    loop {
        let rest = config.rest_of_line(state)?;
        let bytes = rest.as_bytes();
        let mut idx = 0;
        let mut continued = false;
        while idx < bytes.len() {
            match bytes[idx..] {
                [b' ' | b'\t' | b'\x0c', ..] => idx += 1,
                [b'\\', b'\r', b'\n', ..] => (idx, continued) = (idx + 3, true),
                [b'\\', b'\r' | b'\n', ..] => (idx, continued) = (idx + 2, true),
                _ => break,
            }
        }
        if !continued {
            advance_this_line(state, idx);
            break;
        }
        // A line continuation ends the line: carry on at the start of the next one.
        state.byte_offset += rest.len();
        state.column_byte = 0;
        state.line += 1;
    }

    Ok(SimpleWhitespace(
        &config.input[start_offset..state.byte_offset],
    ))
}

pub fn parse_parenthesizable_whitespace<'a>(
    config: &Config<'a>,
    state: &mut State<'a>,
) -> Result<ParenthesizableWhitespace<'a>> {
    if state.is_parenthesized && config.plain_trivia(state).is_none() {
        if let Some(ws) = parse_parenthesized_whitespace(config, state)? {
            return Ok(ParenthesizableWhitespace::ParenthesizedWhitespace(ws));
        }
    }
    parse_simple_whitespace(config, state).map(ParenthesizableWhitespace::SimpleWhitespace)
}

pub fn parse_parenthesized_whitespace<'a>(
    config: &Config<'a>,
    state: &mut State<'a>,
) -> Result<Option<ParenthesizedWhitespace<'a>>> {
    if let Some(first_line) = parse_optional_trailing_whitespace(config, state)? {
        let empty_lines = _parse_empty_lines(config, state, None)?;
        let indent = parse_indent(config, state, None)?;
        let last_line = parse_simple_whitespace(config, state)?;
        Ok(Some(ParenthesizedWhitespace {
            first_line,
            empty_lines,
            indent,
            last_line,
        }))
    } else {
        Ok(None)
    }
}

#[cfg(test)]
mod tests {
    use super::parse_comment;
    use super::parse_simple_whitespace;
    use crate::tokenize;
    use crate::Comment;
    use crate::Result;
    use crate::SimpleWhitespace;

    #[test]
    fn config_mixed_newlines() -> Result<'static, ()> {
        let source = "'' % {\n'test1': '',\r  'test2': '',\r\n}";
        let (_, config) = tokenize(source)?;

        let lines: Vec<_> = (1..=config.num_lines())
            .map(|n| config.get_line(n).expect("line should exist"))
            .collect();
        assert_eq!(
            lines,
            ["'' % {\n", "'test1': '',\r", "  'test2': '',\r\n", "}"]
        );

        Ok(())
    }

    fn _parse_simple_whitespace(src: &str) -> Result<'_, SimpleWhitespace<'_>> {
        let (_, config) = tokenize(src)?;
        let mut state = Default::default();
        Ok(parse_simple_whitespace(&config, &mut state)?)
    }

    #[test]
    fn simple_whitespace_line_continuations() -> Result<'static, ()> {
        assert_eq!(
            _parse_simple_whitespace("  \\\n  # foo")?,
            SimpleWhitespace("  \\\n  ")
        );

        assert_eq!(
            _parse_simple_whitespace("  \\\r  # foo")?,
            SimpleWhitespace("  \\\r  ")
        );
        assert_eq!(
            _parse_simple_whitespace("  \\\r\n  # foo")?,
            SimpleWhitespace("  \\\r\n  ")
        );

        assert_eq!(
            _parse_simple_whitespace("  \\\r\n\\\n  # foo")?,
            SimpleWhitespace("  \\\r\n\\\n  ")
        );

        Ok(())
    }

    #[test]
    fn simple_whitespace_mixed() -> Result<'static, ()> {
        assert_eq!(
            _parse_simple_whitespace(" \t\x0clol")?,
            SimpleWhitespace(" \t\x0c"),
        );

        Ok(())
    }

    fn _parse_comment(src: &str) -> Result<'_, Option<Comment<'_>>> {
        let (_, config) = tokenize(src)?;
        let mut state = Default::default();
        Ok(parse_comment(&config, &mut state)?)
    }

    #[test]
    fn single_comment() -> Result<'static, ()> {
        assert_eq!(_parse_comment("# foo\n# bar")?, Some(Comment("# foo")));
        Ok(())
    }

    #[test]
    fn comment_until_eof() -> Result<'static, ()> {
        assert_eq!(_parse_comment("#")?, Some(Comment("#")));
        Ok(())
    }

    #[test]
    fn no_comment() -> Result<'static, ()> {
        assert_eq!(_parse_comment("foo")?, None);
        assert_eq!(_parse_comment("\n")?, None);
        Ok(())
    }
}
