# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# pyre-strict

from libcst.codemod import CodemodTest
from libcst.codemod.commands.convert_to_augmented_assignment import (
    ConvertToAugmentedAssignmentCommand,
)


class TestConvertToAugmentedAssignmentCommand(CodemodTest):
    TRANSFORM = ConvertToAugmentedAssignmentCommand

    def test_add(self) -> None:
        before = """
            x = x + 1
        """
        after = """
            x += 1
        """
        self.assertCodemod(before, after)

    def test_other_operators(self) -> None:
        before = """
            x = x - 1
            x = x * 2
            x = x / 2
            x = x // 2
            x = x % 2
            x = x ** 2
            x = x | y
            x = x & y
            x = x ^ y
            x = x << 1
            x = x >> 1
        """
        after = """
            x -= 1
            x *= 2
            x /= 2
            x //= 2
            x %= 2
            x **= 2
            x |= y
            x &= y
            x ^= y
            x <<= 1
            x >>= 1
        """
        self.assertCodemod(before, after)

    def test_inside_function(self) -> None:
        before = """
            def foo(x):
                x = x + 1
                return x
        """
        after = """
            def foo(x):
                x += 1
                return x
        """
        self.assertCodemod(before, after)

    def test_different_target_not_changed(self) -> None:
        before = """
            x = y + 1
        """
        self.assertCodemod(before, before)

    def test_target_on_right_side_not_changed(self) -> None:
        before = """
            x = 1 + x
        """
        self.assertCodemod(before, before)

    def test_attribute_target_not_changed(self) -> None:
        before = """
            self.x = self.x + 1
        """
        self.assertCodemod(before, before)

    def test_multiple_targets_not_changed(self) -> None:
        before = """
            x = y = x + 1
        """
        self.assertCodemod(before, before)

    def test_already_augmented_not_changed(self) -> None:
        before = """
            x += 1
        """
        self.assertCodemod(before, before)
