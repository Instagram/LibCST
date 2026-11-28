# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.


import libcst as cst
from libcst.testing.utils import UnitTest


def _parens(depth: int) -> str:
    return "(" * depth + "1" + ")" * depth


class ParenDepthTest(UnitTest):
    def test_parens_at_limit_parse(self) -> None:
        # The deepest nesting the parser is allowed to handle must keep working.
        cst.parse_expression(_parens(1000))

    def test_parens_beyond_limit_raise(self) -> None:
        # Deeper nesting used to overflow the stack and crash the process with
        # SIGSEGV; it must fail the parse with a syntax error instead.
        with self.assertRaises(cst.ParserSyntaxError) as cm:
            cst.parse_expression(_parens(1500))
        self.assertIn("too many nested parentheses", str(cm.exception))

    def test_parens_far_beyond_limit_raise(self) -> None:
        with self.assertRaises(cst.ParserSyntaxError) as cm:
            cst.parse_expression(_parens(4000))
        self.assertIn("too many nested parentheses", str(cm.exception))

    def test_module_parens_beyond_limit_raise(self) -> None:
        with self.assertRaises(cst.ParserSyntaxError) as cm:
            cst.parse_module("x = " + _parens(1500) + "\n")
        self.assertIn("too many nested parentheses", str(cm.exception))

    def test_mixed_brackets_beyond_limit_raise(self) -> None:
        # Bracket nesting is tracked as one depth: mixed nesting beyond the
        # limit fails the same way.
        code = "([" * 750 + "1" + "])" * 750
        with self.assertRaises(cst.ParserSyntaxError) as cm:
            cst.parse_expression(code)
        self.assertIn("too many nested parentheses", str(cm.exception))

    def test_sequential_groups_do_not_accumulate(self) -> None:
        # Depth is nesting, not a count of all parentheses: many sequential
        # shallow groups must not trip the limit.
        code = "".join("x%d = (1)\n" % i for i in range(5000))
        cst.parse_module(code)

    def test_string_fold_guard_unchanged(self) -> None:
        # The pre-existing grammar recursion guard keeps its behavior: a
        # concatenated string fold at the limit parses, beyond it raises.
        cst.parse_expression(" ".join(['"a"'] * 2999))
        with self.assertRaises(cst.ParserSyntaxError):
            cst.parse_expression(" ".join(['"a"'] * 3001))
