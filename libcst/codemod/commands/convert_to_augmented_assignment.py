# Copyright (c) Meta Platforms, Inc. and affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# pyre-strict

from typing import Callable, Dict, Type

import libcst as cst
from libcst.codemod import VisitorBasedCodemodCommand

AUGMENTED_OPERATORS: Dict[Type[cst.BaseBinaryOp], Callable[[], cst.BaseAugOp]] = {
    cst.Add: cst.AddAssign,
    cst.Subtract: cst.SubtractAssign,
    cst.Multiply: cst.MultiplyAssign,
    cst.Divide: cst.DivideAssign,
    cst.FloorDivide: cst.FloorDivideAssign,
    cst.Modulo: cst.ModuloAssign,
    cst.Power: cst.PowerAssign,
    cst.MatrixMultiply: cst.MatrixMultiplyAssign,
    cst.BitAnd: cst.BitAndAssign,
    cst.BitOr: cst.BitOrAssign,
    cst.BitXor: cst.BitXorAssign,
    cst.LeftShift: cst.LeftShiftAssign,
    cst.RightShift: cst.RightShiftAssign,
}


class ConvertToAugmentedAssignmentCommand(VisitorBasedCodemodCommand):
    DESCRIPTION: str = "Convert `x = x + y` to `x += y`"

    def leave_Assign(
        self, original_node: cst.Assign, updated_node: cst.Assign
    ) -> cst.BaseSmallStatement:
        if len(updated_node.targets) != 1:
            return updated_node
        target = updated_node.targets[0].target
        value = updated_node.value
        if not isinstance(target, cst.Name):
            return updated_node
        if not isinstance(value, cst.BinaryOperation):
            return updated_node
        aug_operator = AUGMENTED_OPERATORS.get(type(value.operator))
        if aug_operator is None:
            return updated_node
        if not value.left.deep_equals(target):
            return updated_node
        return cst.AugAssign(target=target, operator=aug_operator(), value=value.right)
