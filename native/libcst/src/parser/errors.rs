// Copyright (c) Meta Platforms, Inc. and affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree

use thiserror::Error;

use crate::tokenizer::whitespace_parser::WhitespaceError;
use crate::tokenizer::TokError;
use crate::tokenizer::TokType;

#[expect(
    clippy::enum_variant_names,
    reason = "the variant names match upstream LibCST"
)]
#[derive(Debug, Error, PartialEq, Eq)]
pub enum ParserError<'a> {
    #[error("tokenizer error: {0}")]
    TokenizerError(TokError<'a>, &'a str),
    #[error("parser error: {0}")]
    ParserError(ruff_python_parser::ParseError, &'a str),
    #[error("unsupported syntax on line {line}: {kind}")]
    UnsupportedSyntax {
        kind: UnsupportedSyntax,
        line: usize,
        text: &'a str,
    },
    #[error(transparent)]
    WhitespaceError(#[from] WhitespaceError),
    #[error("invalid operator")]
    OperatorError,
}

/// Why Ruff's AST could not be turned into a CST: Ruff accepted the source, but its AST and tokens
/// do not line up with what LibCST's CST represents.
#[derive(Debug, Clone, Copy, Error, PartialEq, Eq)]
pub enum UnsupportedSyntax {
    #[error("expected `{0}`")]
    Token(&'static str),
    #[error("expected a {0:?} token")]
    TokenType(TokType),
    #[error("unexpected {0}")]
    Unexpected(&'static str),
    /// A CST constructor rejected its parts.
    #[error("{0}")]
    Rejected(&'static str),
}

#[cfg(feature = "py")]
mod py_error {

    use pyo3::types::IntoPyDict;
    use pyo3::types::PyAny;
    use pyo3::types::PyAnyMethods;
    use pyo3::types::PyModule;
    use pyo3::Bound;
    use pyo3::IntoPyObject;
    use pyo3::PyErr;
    use pyo3::PyResult;
    use pyo3::Python;
    use ruff_source_file::LineIndex;
    use ruff_text_size::TextSize;

    use super::ParserError;

    /// The one-indexed line and zero-indexed character column of byte `offset` in `text`.
    fn line_col(text: &str, offset: TextSize) -> (usize, usize) {
        let position = LineIndex::from_source_text(text).line_column(offset, text);
        (position.line.get(), position.column.to_zero_indexed())
    }

    impl<'a> From<ParserError<'a>> for PyErr {
        fn from(e: ParserError) -> Self {
            Python::attach(|py| {
                let lines = match &e {
                    ParserError::TokenizerError(_, text)
                    | ParserError::ParserError(_, text)
                    | ParserError::UnsupportedSyntax { text, .. } => {
                        text.lines().collect::<Vec<_>>()
                    }
                    _ => vec![""],
                };
                let (mut line, mut col) = match &e {
                    ParserError::ParserError(err, text) => line_col(text, err.location.start()),
                    ParserError::UnsupportedSyntax { line, .. } => (*line, 0),
                    _ => (0, 0),
                };
                if line + 1 > lines.len() {
                    line = lines.len() - 1;
                    col = 0;
                }
                match || -> PyResult<Bound<'_, PyAny>> {
                    let kwargs = [
                        ("message", e.to_string().into_pyobject(py)?.into_any()),
                        ("lines", lines.into_pyobject(py)?.into_any()),
                        ("raw_line", (line + 1).into_pyobject(py)?.into_any()),
                        ("raw_column", col.into_pyobject(py)?.into_any()),
                    ]
                    .into_py_dict(py)?;
                    let libcst = PyModule::import(py, "libcst")?;
                    libcst.getattr("ParserSyntaxError")?.call((), Some(&kwargs))
                }() {
                    Ok(py_err_value) => PyErr::from_value(py_err_value),
                    Err(e) => e,
                }
            })
        }
    }
}
