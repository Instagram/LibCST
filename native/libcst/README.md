# libcst/native

A native extension to enable parsing of new Python grammar in LibCST.

The extension is written in Rust, and exposed to Python using [PyO3](https://pyo3.rs/).
This is packaged together with libcst, and can be imported from `libcst.native`. By default
the LibCST APIs use this module for all parsing.

Later on, the parser library might be packaged separately as 
[a Rust crate](https://crates.io). Pull requests towards this are much appreciated.

## Goals

1. Track CPython's grammar as closely as possible with Ruff's parser, to reduce
   maintenance burden.
2. Feature-parity with the pure-python LibCST parser: the API should be easy to use from
   Python, support parsing with a target version, bytes and strings as inputs, etc.
3. [future] Performance. The aspirational goal is to be within 2x CPython performance,
   which would enable LibCST to be used in interactive use cases (think IDEs).
4. [future] Error recovery. The parser should be able to handle partially complete
   documents, returning a CST for the syntactically correct parts, and a list of errors
   found.

## Structure

The extension is organized into two rust crates: `libcst_derive` contains some macros to
facilitate various features of CST nodes, and `libcst` contains the `parser` itself,
a `tokenizer` adapter over Ruff's lexer, and a very basic representation of CST `nodes`.
Parsing is done by
1. parsing the input utf-8 string (bytes are not supported at the Rust layer, they are
   converted to utf-8 strings by the python wrapper) with Ruff's parser
   (`ruff_python_parser::parse_module`), which produces an AST and tokens
2. turning Ruff's tokens into LibCST **tokens**, recording the whitespace between them
   in a `Config`
3. walking the AST and the tokens together to build a **deflated** CST: the CST without
   whitespace, where nodes refer to anchor tokens instead
4. using the anchor tokens to **inflate** the deflated CST into a proper CST

These steps are wrapped into a high-level `parse_module` API
[here](https://github.com/Instagram/LibCST/blob/main/native/libcst/src/lib.rs),
along with `parse_statement` and `parse_expression` functions. Only `parse_module` also
accepts an optional encoding.

These Rust functions are exposed to Python
[here](https://github.com/Instagram/LibCST/blob/main/native/libcst/src/py.rs) using the
excellent [PyO3](https://pyo3.rs/) library, plus an `IntoPy` trait which is mostly
implemented via a macro in `libcst_derive`.


## Hacking

### Nodes
All CST nodes are marked with the `#[cst_node]` proc macro, which duplicates the node types; for a node named `Foo`, there's:

- `DeflatedFoo`, which is the output of the parsing phase and isn't exposed through the
  API of the crate.
  - it has two lifetime parameters: `'r` (or `'input` in the grammar) is the lifetime of
    `Token` references, and `'a` is the lifetime of `str` slices from the original input
  - `TokenRef` fields are contained here, while whitespace fields aren't
  - if there aren't any fields that refer to other CST nodes or `TokenRef`s, there's an
    extra (private) `_phantom` field that "contains" the two lifetime parameters (this
    is to make the type parameters of all `DeflatedFoo` types uniform)
  - it implements the `Inflate` trait, which converts `DeflatedFoo` into `Foo`
- `Foo`, which is what's publicly exposed in the crate and is the output of `Inflate`ing `DeflatedFoo`.
   - it only retains the second (`'a`) lifetime parameter of `DeflatedFoo` to refer back to slices of the original input string
   - whitespace fields are contained here, but `TokenRef`s aren't
   - `IntoPy` is implemented for it (assuming the `py` crate feature is enabled), which contains code to translate `Foo` back into a Python object; hence, the fields on `Foo` match the Python CST node implementations (barring fields marked with `#[skip_py]`)

### Building the CST

Ruff's AST decides the structure of the CST. The builder in
`parser/grammar/from_ruff.rs` walks the AST together with the token stream, which
supplies every keyword, operator, bracket and comma the CST refers to, and assembles
nodes with the `make_*` constructors in `parser/grammar.rs`. Parentheses that Ruff's
AST drops are recovered from token positions. The builder and the tokenizer work only
with references into the input: the output nodes don't own any strings, but refer to
slices of the original input (hence the `'r, 'a` lifetime parameters on almost all
nodes).

For code both parsers accept, the CST is unchanged, apart from the continuation lines
below. What parses differs in a few places:

* Ruff rejects some invalid code the old parser accepted, for example bytes mixed with
  `str` literals, non-ASCII bytes literals, unknown `\N{...}` names, `except` mixed
  with `except*`, and a bare generator expression in an f-string field.
* A line that holds only a line continuation, directly before a statement, is an
  error. CPython accepts one and the old parser dropped it, because no CST node can
  own such a line; rejecting it keeps a successful parse round-tripping. A continuation
  that joins a blank or comment line is fine, as is one inside a statement.
* Mixed tabs and spaces are checked with CPython's column widths, and nesting is
  limited to 99 levels, as in the old parser. Indentation that is deeper than the
  enclosing level without extending it, or that differs after a form feed, is still
  rejected or rewritten as it was before.
* Ruff accepts newer syntax the old parser rejects, such as `tr"..."` t-strings, and
  the trailing comma in `except A,:` that CPython allows.
* Ruff's parser also accepts a few invalid forms that CPython and the old parser
  reject: `try` with `else` but no `except`, and `yield` as an operand without
  parentheses, as in `yield , 3`.

The Rust API changed with the parser, so this needs a breaking release of the crate:
`tokenize` returns the `Config` its tokens refer to, `Token` holds a Ruff `TextRange`
and opaque whitespace state ids instead of positions and shared states, `Config` cannot
be constructed by callers, `parse_tokens_without_whitespace` and the `trace` feature
are gone, and the error enums have new variants and payloads. `tokenize` also only
lexes, so errors Ruff defers to its parser are not reported as the specific `TokError`
the old tokenizer used.

### Whitespace parsing

The `Inflate` trait is responsible for taking a "deflated", skeleton CST node, and
parsing out the relevant whitespace from the anchor tokens to produce an "inflated"
(normal) CST node. In addition to the deflated node, inflation requires a whitespace
config object which contains global information required for certain aspects of
whitespace parsing, like the default indentation.

Inflation consumes the deflated node, while mutating the whitespace states its tokens
refer to. This is important to make sure whitespace is only ever assigned to at most one
CST node. The
`Inflate` trait implementation needs to ensure that all whitespace is assigned to a CST
node; this is generally verified using roundtrip tests (i.e. parsing code and then
generating it back to then assert the original and generated are byte-by-byte equal).

The general convention is that the top-most possible node owns a certain piece of
whitespace, which should be straightforward to achieve in a top-down parser like
`Inflate`. In cases where whitespace is shared between sibling nodes, usually the
leftmost node owns the whitespace except in the case of trailing commas and closing
parentheses, where the latter owns the whitespace (for backwards compatibility with the
pure python parser). See the implementation of `inflate_element` for how this is done.

### Tests

In addition to running the python test suite, you can run some tests written in rust
with

```
cd native
cargo test
```

These include unit tests, roundtrip tests, and a parity test that checks the CST
against the last PEG-based release.

Additionally, some benchmarks can be run on x86-based architectures using `cargo bench`.

### Code Formatting

Use `cargo fmt` to format your code.
