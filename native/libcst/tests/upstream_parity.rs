// Copyright (c) Meta Platforms, Inc. and affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree

//! Checks that this crate produces the same CST as the last PEG-based release.

use std::path::Path;

// The PEG release predates this field. Compare the old shape only when it is absent.
fn upstream_debug(module: &libcst_native::Module<'_>) -> String {
    format!("{module:?}").replace(", whitespace_after_conversion: None }", " }")
}

/// Parses `src` with both crates and checks that both succeed with the same CST.
fn assert_same_as_upstream(src: &str) {
    let ours = upstream_debug(&libcst_native::parse_module(src, None).expect("should parse"));
    let theirs = format!(
        "{:?}",
        libcst_upstream::parse_module(src, None).expect("upstream should parse")
    );
    assert_eq!(ours, theirs, "CSTs should match for {src:?}");
}

/// The roundtrip fixtures all parse, so both crates must give the same CST for each.
#[test]
fn fixtures() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures");
    let mut files: Vec<_> = dir
        .read_dir()
        .expect("should list the fixtures")
        .map(|entry| entry.expect("should list a fixture").path())
        .filter(|path| path.extension().is_some_and(|extension| extension == "py"))
        .collect();
    files.sort();
    assert_eq!(
        files.len(),
        35,
        "all 35 roundtrip fixtures should be checked"
    );
    for path in files {
        let src = std::fs::read_to_string(&path).expect("should read a fixture");
        let ours = libcst_native::parse_module(&src, None)
            .unwrap_or_else(|e| panic!("should parse {}: {e}", path.display()));
        let theirs = libcst_upstream::parse_module(&src, None)
            .unwrap_or_else(|e| panic!("upstream should parse {}: {e}", path.display()));
        assert_eq!(
            upstream_debug(&ours),
            format!("{theirs:?}"),
            "CSTs should match for {}",
            path.display()
        );
    }
}

/// Upstream's grammar has no rule for an annotated target in redundant parentheses, so neither
/// crate accepts one, although CPython does.
#[test]
fn parenthesized_annotated_targets() {
    for src in [
        "(a): int\n",
        "(a.b): int\n",
        "((a.b)): int = 1\n",
        "(a[0]): int\n",
    ] {
        assert!(
            libcst_upstream::parse_module(src, None).is_err(),
            "upstream should reject {src:?}"
        );
        assert!(
            libcst_native::parse_module(src, None).is_err(),
            "this crate should reject {src:?}"
        );
    }
    assert_same_as_upstream("(a).b: int\n");
}

#[test]
fn simple_statements() {
    for src in [
        "x = 1\n",
        "a = b = c\n",
        "x += 1; y -= 2;\n",
        "x: int = 5\n",
        "return\n",
        "del a, b,\n",
        "del (a), [b, c]\n",
        "global a, b\n",
        "assert x, y\n",
        "raise E from e\n",
        "pass; break; continue\n",
        "(a) = ((b))\n",
        "a, *b = c\n",
        "x = not a or b and c or d\n",
        "x = a < b <= c is not d not in e\n",
        "x = -a ** ~b // c @ d\n",
        "x = (y := 1)\n",
        "x = a if b else c\n",
        "x = [1, *a]\n",
        "x = {1: 2, **d}\n",
        "x = {1, 2,}\n",
        "x = (1,), ()\n",
        "x = yield a, b\n",
        "x = yield from y\n",
        "...\n",
        "x = None, True, False\n",
        "x = 0x1F + 1.5j - .5e3\n",
        "x = (  # c\n  1 +\n  2  # d\n)\n",
        "x = 1 \\\n  + 2",
        "\u{feff}x = 1\n",
    ] {
        assert_same_as_upstream(src);
    }
}

#[test]
fn calls_subscripts_and_comprehensions() {
    for src in [
        "f(a, *b, c=1, **d,)\n",
        "f(x for x in y)\n",
        "f((x for x in y), z)\n",
        "a[1:2, ::3, ...]\n",
        "a[:]; a[x:y:z]; a[*b]\n",
        "(a)(b)[c].d\n",
        "x = [y async for y in z if y if not w]\n",
        "x = {k: v for k, v in d.items()}\n",
        "x = {**d for d in ds}\n",
        "x = [*a for a in b]\n",
        "x = lambda a, /, b=1, *c, d, **e: a\n",
        "x = lambda *, a: a\n",
        "x = lambda: 0\n",
    ] {
        assert_same_as_upstream(src);
    }
}

#[test]
fn string_literals() {
    for src in [
        "x = 'a' \"b\" '''c''' u'f'\ny = b'd' rb'\\\\e'\n",
        "x = ('a'\n     'b')\n",
        "x = f\"{a!r:>{width}} {b=} {{c}} {d:%Y}\"\n",
        "x = f'{f\"{1}\"}' 'plain' rf'\\d{x}'\n",
        "x = f'{a, b}' f'{(yield)}'\n",
        "x = t'hi {name!s:{spec}}'\n",
    ] {
        assert_same_as_upstream(src);
    }
}

#[test]
fn compound_statements() {
    for src in [
        "if a:\n    pass\nelif b: pass\nelse:\n    pass\n",
        "while x:\n    break\nelse:\n    pass\n",
        "async def f():\n    async for a in b:\n        pass\n    async with c as d, e:\n        pass\n",
        "for a, b in c, d: pass\n",
        "try:\n    pass\nexcept (A, B) as e:\n    pass\nexcept C:\n    pass\nelse:\n    pass\nfinally:\n    pass\n",
        "try:\n    pass\nexcept* A:\n    pass\n",
        "with (open(a) as b, c,):\n    pass\n",
        "with (a, b) as c: pass\n",
        "with (a): pass\n",
        "with (a, *b): pass\n",
        "with (x := a, y := b): pass\n",
        "with ((x := 1)), ((y := 2,)): pass\n",
        "with ((a := 1), b), c: pass\n",
        "with (a as b, (c := 1)): pass\n",
        "with (x for x in y): pass\n",
        "with (  # comment\n): pass\n",
        "with (f\")\"): pass\n",
        "with (f\"(\"), (t\"]\"): pass\n",
        "with (f\"{x})\") as y: pass\n",
        "@a.b(c)\n@d\nclass E(F, *G, metaclass=H):\n    x = 1\n",
        "def f[T: int, *Ts, **P](a, /, b: int = 1, *args: *Ts, c, **kw) -> T:\n    return a\n",
        "class C[T = int]: pass\n",
        "if x:\n    # comment\n    y\n\n# trailing\n",
        "if x:\n    y\n    \\\n# tail",
        "if x:\n    y\n\\\n# tail",
        "if x:\n    if y:\n        z\n    \\\n# tail",
    ] {
        assert_same_as_upstream(src);
    }
}

#[test]
fn imports_type_aliases_and_match() {
    for src in [
        "import a.b.c as d, e\n",
        "from ... import a\nfrom .b import (c as d, e,)\nfrom f import *\n",
        "lazy import json\nlazy from a import b\n",
        "type X[T] = list[T]\n",
        "match x:\n    case [1, *rest] if rest:\n        pass\n    case {'a': b, **kw}:\n        pass\n    case Point(1, y=0) | None:\n        pass\n    case (a, b) as c:\n        pass\n    case -1 | 1 + 2j | a.b:\n        pass\n    case [*_] | (_) | ():\n        pass\n",
        "match a, b:\n    case c, d:\n        pass\n    case (e), f:\n        pass\n",
        "match x:\n    case ((a, b)): pass\n    case ([a]) | b: pass\n    case ((a,)): pass\n",
        "match x:\n    case (()): pass\n    case ((*a, b)) if c: pass\n    case (a), [b]: pass\n",
    ] {
        assert_same_as_upstream(src);
    }
}

#[test]
fn statements_and_expressions() {
    for src in [
        "x = 1; y = 2\n",
        "if x:\n    pass\nelse: pass\n",
        "x\ny\n",
        "\n",
        "(a",
    ] {
        let ours = libcst_native::parse_statement(src).map(|s| format!("{s:?}"));
        let theirs = libcst_upstream::parse_statement(src).map(|s| format!("{s:?}"));
        assert_eq!(
            ours.ok(),
            theirs.ok(),
            "statements should match for {src:?}"
        );
    }
    for src in [
        "a + b",
        "(a, *b)\n",
        "a,",
        "x = 1",
        "yield x",
        "lambda: (yield)",
        "a; b",
        "",
        "(yield)",
        "(yield x)",
    ] {
        let ours = libcst_native::parse_expression(src).map(|e| format!("{e:?}"));
        let theirs = libcst_upstream::parse_expression(src).map(|e| format!("{e:?}"));
        assert_eq!(
            ours.ok(),
            theirs.ok(),
            "expressions should match for {src:?}"
        );
    }
}
