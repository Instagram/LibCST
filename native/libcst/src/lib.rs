// Copyright (c) Meta Platforms, Inc. and affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

use std::cmp::min;

use ruff_python_ast::ModModule;
use ruff_python_parser::Parsed;
use ruff_source_file::LineIndex;

pub mod tokenizer;

pub use tokenizer::whitespace_parser::Config;
use tokenizer::Token;

mod nodes;
use nodes::deflated::Module as DeflatedModule;
pub use nodes::*;

mod parser;
use parser::BuildError;
use parser::ParserError;
use parser::Result;
use parser::TokVec;

#[cfg(feature = "py")]
pub mod py;

/// Tokenizes `text` with Ruff's lexer. The tokens' whitespace states live in the returned
/// `Config`.
pub fn tokenize(text: &str) -> Result<'_, (Vec<Token<'_>>, Config<'_>)> {
    tokenizer::tokenize(text).map_err(|err| ParserError::TokenizerError(err, text))
}

pub fn parse_module<'a>(module_text: &'a str, encoding: Option<&str>) -> Result<'a, Module<'a>> {
    Ok(with_deflated_module(
        module_text,
        encoding,
        |m, config| m.inflate(config),
    )??)
}

/// Parses `module_text` with Ruff and builds its CST without whitespace, then calls `f` with it
/// and the `Config` that inflates it. `parse_module` is the usual entry point; this one lets
/// benchmarks time the two steps separately.
#[doc(hidden)]
pub fn with_deflated_module<'a, R>(
    module_text: &'a str,
    encoding: Option<&str>,
    f: impl for<'r> FnOnce(DeflatedModule<'r, 'a>, &Config<'a>) -> R,
) -> Result<'a, R> {
    let module_text = strip_bom(module_text);
    let parsed = parse_with_ruff(module_text)?;
    let (tokvec, config) = tokens_of(module_text, &parsed)?;
    let module = parser::build_module(&tokvec, parsed.syntax(), encoding)
        .map_err(|err| unsupported_syntax(err, &config))?;
    // The CST refers to tokens, not to Ruff's AST, so free the AST before inflating.
    drop(parsed);
    Ok(f(module, &config))
}

pub fn parse_statement(text: &str) -> Result<'_, Statement<'_>> {
    let text = strip_bom(text);
    let parsed = parse_with_ruff(text)?;
    let (tokvec, config) = tokens_of(text, &parsed)?;
    let statement = parser::build_statement(&tokvec, parsed.syntax())
        .map_err(|err| unsupported_syntax(err, &config))?;
    drop(parsed);
    Ok(statement.inflate(&config)?)
}

pub fn parse_expression(text: &str) -> Result<'_, Expression<'_>> {
    let text = strip_bom(text);
    let parsed = parse_with_ruff(text)?;
    let (tokvec, config) = tokens_of(text, &parsed)?;
    let expression = parser::build_expression(&tokvec, parsed.syntax())
        .map_err(|err| unsupported_syntax(err, &config))?;
    drop(parsed);
    Ok(expression.inflate(&config)?)
}

/// Ruff skips a UTF-8 BOM, so the tokens would start after it and the whitespace parser would
/// read it as indentation.
fn strip_bom(text: &str) -> &str {
    text.strip_prefix('\u{feff}').unwrap_or(text)
}

fn parse_with_ruff(text: &str) -> Result<'_, Parsed<ModModule>> {
    ruff_python_parser::parse_module(text).map_err(|err| ParserError::ParserError(err, text))
}

fn tokens_of<'a>(
    text: &'a str,
    parsed: &Parsed<ModModule>,
) -> Result<'a, (TokVec<'a>, Config<'a>)> {
    let (tokens, config) = tokenizer::tokenize_parsed(text, parsed.tokens())
        .map_err(|err| ParserError::TokenizerError(err, text))?;
    Ok((tokens.into(), config))
}

fn unsupported_syntax<'a>(err: BuildError, config: &Config<'a>) -> ParserError<'a> {
    ParserError::UnsupportedSyntax {
        kind: err.kind,
        line: config.line_column(err.offset).line.get(),
        text: config.input,
    }
}

pub fn prettify_error(err: ParserError, label: &str) -> std::string::String {
    match err {
        ParserError::ParserError(e, module_text) => {
            use annotate_snippets::AnnotationKind;
            use annotate_snippets::Level;
            use annotate_snippets::Renderer;
            use annotate_snippets::Snippet;
            let lines = LineIndex::from_source_text(module_text);
            let context = 1;
            let first_line = lines.line_index(e.location.start()).saturating_sub(context);
            let last_line = lines.line_index(e.location.end()).saturating_add(context);
            let snippet_start = lines.line_start(first_line, module_text).to_usize();
            let snippet_end = lines.line_end(last_line, module_text).to_usize();
            let source = &module_text[snippet_start..snippet_end];
            let (start_offset, end_offset) =
                (e.location.start().to_usize(), e.location.end().to_usize());
            let start = start_offset - snippet_start;
            let end = end_offset - snippet_start;
            // An empty range still needs a span to point at: the character it sits on, which
            // may be several bytes, or one past the end of the snippet at the end of the file.
            let end = if start == end {
                match source.get(start..).and_then(|rest| rest.chars().next()) {
                    Some(c) => end + c.len_utf8(),
                    None => min(end + 1, source.len() + 1),
                }
            } else {
                end
            };
            let label_text = e.error.to_string();
            let report = &[Level::ERROR.primary_title(label).element(
                Snippet::source(source)
                    .line_start(first_line.get())
                    .fold(false)
                    .annotation(AnnotationKind::Primary.span(start..end).label(&label_text)),
            )];
            Renderer::styled().render(report).to_string()
        }
        e => format!("Parse error for {}: {}", label, e),
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn test_simple() {
        assert!(
            parse_module("1_", None).is_err(),
            "a trailing underscore is not a valid decimal literal"
        );
    }

    #[test]
    fn test_bare_minimum_funcdef() {
        parse_module("def f(): ...", None).expect("parse error");
    }

    #[test]
    fn test_funcdef_params() {
        parse_module("def g(a, b): ...", None).expect("parse error");
    }

    #[test]
    fn test_single_statement_with_no_newline() {
        for src in &[
            "(\n \\\n)",
            "(\n  \\\n)",
            "(\n    '''\n''')",
            "del _",
            "if _:\n    '''\n)'''",
            "if _:\n    ('''\n''')",
            "if _:\n     '''\n  '''",
            "if _:\n        '''\n    ''' ",
        ] {
            parse_module(src, None).unwrap_or_else(|e| panic!("'{}' doesn't parse: {}", src, e));
        }
    }

    #[test]
    fn test_continuation_before_trailing_comment_roundtrip() {
        for src in [
            "if x:\n    y\n    \\\n# tail",
            "if x:\n    y\n\\\n# tail",
            "if x:\n    if y:\n        z\n    \\\n# tail",
        ] {
            let m = parse_module(src, None)
                .unwrap_or_else(|e| panic!("'{}' doesn't parse: {}", src, e));
            let mut state = CodegenState {
                default_indent: m.default_indent,
                default_newline: m.default_newline,
                ..Default::default()
            };
            m.codegen(&mut state);
            assert_eq!(state.to_string(), src);
        }
    }

    #[test]
    fn prettify_error_renders_ruff_errors() {
        // Errors on the first line, at the end of the file, after a multi-byte character, with
        // an empty range on one, and on a later line.
        for src in [
            "x = )\n",
            "x = (",
            "\u{e9} = 1 +\n",
            "x = \"\\N\u{e9}\"\n",
            "x = 1\ndef f(:\n    pass\n",
        ] {
            let err = parse_module(src, None).expect_err("should not parse");
            let rendered = prettify_error(err, "label");
            assert!(
                rendered.contains("label"),
                "{src:?} rendered as {rendered:?}"
            );
        }
    }

    #[test]
    fn test_bom_and_parenthesized_match_pieces() {
        assert!(parse_statement("\u{feff}x = 1\n").is_ok());
        assert!(parse_expression("\u{feff}x").is_ok());
        for src in [
            "match x:\n    case {(1): a}: pass\n",
            "match x:\n    case {(a.b): c}: pass\n",
            "match x:\n    case {(1+2j): a}: pass\n",
            "match x:\n    case (C)(x): pass\n",
            "match x:\n    case (a.C)(x): pass\n",
            "match x:\n    case (1)+2j: pass\n",
            "match x:\n    case 1+(2j): pass\n",
        ] {
            assert!(parse_module(src, None).is_err(), "{src:?} should not parse");
        }
        for src in [
            "match x:\n    case (1+2j): pass\n",
            "match x:\n    case ((1)): pass\n",
            "match x:\n    case (C()): pass\n",
            "match x:\n    case {1+2j: a}: pass\n",
        ] {
            assert!(parse_module(src, None).is_ok(), "{src:?} should parse");
        }
    }

    // `stacker` does nothing where `psm` has no implementation, as in Ruff's own tests.
    #[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
    #[test]
    fn test_builder_deep_nesting() {
        // Building only: inflating and dropping a deep CST still recurse, so leak it.
        let build = |src: &str| {
            with_deflated_module(src, None, |module, _| std::mem::forget(module))
                .expect("should build")
        };
        build(&format!("if a: pass\n{}", "elif a: pass\n".repeat(2000)));
        build(&format!("import a{}\n", ".a".repeat(5000)));
        build(&format!("f'{}{{a}}{}'", "{a:".repeat(200), "}".repeat(200)));
        build(&format!("x = {}a{}\n", "(".repeat(2000), ")".repeat(2000)));
    }

    // ----- Python 3.15 syntax (PEP 810, PEP 798, unary + in match) -----

    #[test]
    fn test_match_unary_plus() {
        for src in &[
            "match x:\n    case +1: pass\n",
            "match x:\n    case +42: pass\n",
            "match x:\n    case +3.14: pass\n",
            "match x:\n    case +1+2j: pass\n",
            "match x:\n    case +1-2j: pass\n",
        ] {
            parse_module(src, None).unwrap_or_else(|e| panic!("failed to parse '{}': {}", src, e));
        }
    }

    #[test]
    fn test_unpack_comprehensions() {
        for src in &[
            "[*L for L in lists]\n",
            "{*s for s in sets}\n",
            "(*L for L in lists)\n",
            "[*range(3) for _ in range(3)]\n",
        ] {
            parse_module(src, None).unwrap_or_else(|e| panic!("failed to parse '{}': {}", src, e));
        }
    }

    #[test]
    fn test_dict_unpack_comprehension() {
        for src in &[
            "{**d for d in dicts}\n",
            "{**d for d in dicts if d}\n",
            "{**d.items() for d in sources}\n",
        ] {
            parse_module(src, None).unwrap_or_else(|e| panic!("failed to parse '{}': {}", src, e));
        }
    }

    #[test]
    fn test_lazy_imports() {
        for src in &[
            "lazy import json\n",
            "lazy import os, sys\n",
            "lazy from pathlib import Path\n",
            "lazy from pathlib import Path, PurePath\n",
            "lazy from . import sibling\n",
            "lazy from .. import parent\n",
            "lazy from ..utils import helper\n",
        ] {
            parse_module(src, None).unwrap_or_else(|e| panic!("failed to parse '{}': {}", src, e));
        }
    }

    #[test]
    fn test_tstring_basic() {
        assert!(
            parse_module("t'hello'", None).is_ok(),
            "Failed to parse t'hello'"
        );
        assert!(
            parse_module("t'{hello}'", None).is_ok(),
            "Failed to parse t'{{hello}}'"
        );
        assert!(
            parse_module("t'{hello:r}'", None).is_ok(),
            "Failed to parse t'{{hello:r}}'"
        );
        assert!(
            parse_module("f'line1\\n{hello:r}\\nline2'", None).is_ok(),
            "Failed to parse t'line1\\n{{hello:r}}\\nline2'"
        );
    }
}
