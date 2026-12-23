################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Regression tests of the onnxTools CLI helpers (no torch / onnx needed).

    cd src_py && python3 -m pytest tests/test_review_onnx_autogen.py -q
"""

import os
import sys

import pytest

ONNX_TOOLS_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "onnxTools"))
if ONNX_TOOLS_DIR not in sys.path:
    sys.path.insert(0, ONNX_TOOLS_DIR)

from export_torch_to_onnx import parse_shape  # noqa: E402


@pytest.mark.parametrize("text,expected", [("5", [5]), ("1x28x28", [1, 28, 28]), ("[20, 3]", [20, 3]),
                                           ("3,64,64", [3, 64, 64]), (" 4 x 4 ", [4, 4])])
def test_parse_shape_valid(text, expected):
    assert parse_shape(text) == expected


@pytest.mark.parametrize("text", ["2.5", "-5", "5x-3", "abc", "", "0", "1x0", "5e2"])
def test_parse_shape_rejects_non_integer_shapes(text):
    """'2.5' used to be read as [2, 5] and '-5' as [5] (digits were picked out of any text)."""
    with pytest.raises(ValueError):
        parse_shape(text)
