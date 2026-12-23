################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
NerlTensor codec edge cases against the C++ reference encoder.

The hex vectors below were produced by nerltensor::encode() of
src_cpp/nerltensor/NerlTensorCodec.cpp (dims 2x3x4) for values that exercise
rounding ties (round half to even), saturation of the integer types, float16
overflow / subnormals / underflow, bfloat16 rounding and +-inf.
"""

import math
import numpy as np
import pytest

import nerltensor_codec as codec

DIMS = (2, 3, 4)
EDGE_VALUES = [0.0, -0.0, 0.5, 1.5, 2.5, -2.5, 127.5, -128.5, 255.5, 300.0, -300.0, 1e-8, 6.1e-5, 65504.0, 65520.0, 1e10,
               math.inf, -math.inf, 3.14159265358979, -1.0000001, 1.00390625, 1.01171875, 5.96e-8, 2.98e-8]

CPP_GOLDEN = {
    "float": (
        "00000040000040400000804000000000000000800000003f0000c03f00002040000020c00000ff42008000c300807f43"
        "00009643000096c377cc2b3240da7f3800e07f4700f07f47f90215500000807f000080ffdb0f4940010080bf0080803f"
        "0080813fe5fa7f33e5faff32"),
    "double": (
        "00000000000000400000000000000840000000000000104000000000000000000000000000000080000000000000e03f"
        "000000000000f83f000000000000044000000000000004c00000000000e05f4000000000001060c00000000000f06f40"
        "0000000000c072400000000000c072c03a8c30e28e79453ed5cc5a0a48fb0f3f0000000000fcef400000000000feef40"
        "000000205fa00242000000000000f07f000000000000f0ff112d4454fb2109409bf2d71a0000f0bf000000000010f03f"
        "000000000030f03fdb2295935cff6f3edb2295935cff5f3e"),
    "int32": (
        "0200000003000000040000000000000000000000000000000200000002000000feffffff8000000080ffffff00010000"
        "2c010000d4feffff0000000000000000e0ff0000f0ff0000ffffff7fffffff7f0000008003000000ffffffff01000000"
        "010000000000000000000000"),
    "int16": (
        "02000300040000000000000002000200feff800080ff00012c01d4fe00000000ff7fff7fff7fff7f00800300ffff0100"
        "010000000000"),
    "float16": (
        "020000000300000004000000000000800038003e004100c1f85704d8fc5bb05cb0dc0000ff03ff7b007c007c007c00fc"
        "484200bc043c0c3c01000000"),
    "bfloat16": (
        "02000000030000000400000000000080003fc03f204020c0ff4200c38043964396c32c328038804780471550807f80ff"
        "494080bf803f823f80330033"),
    "uint8": (
        "0200000003000000040000000000000202008000ffff000000ffffffff00030001010000"),
    "int8": (
        "0200000003000000040000000000000202fe7f807f7f8000007f7f7f7f8003ff01010000"),
}

# NaN encoded by the C++ codec (dims 2x1x1, values [nan, -nan])
CPP_NAN_GOLDEN = {
    "float16": "020000000100000001000000007e00fe",
    "bfloat16": "020000000100000001000000c07fc0ff",
    "uint8": "0200000001000000010000000000",
}


@pytest.mark.filterwarnings("ignore::RuntimeWarning")
@pytest.mark.parametrize("type_name", list(CPP_GOLDEN))
def test_encode_edge_values_matches_cpp(type_name):
    assert codec.encode(np.array(EDGE_VALUES, dtype=np.float64), type_name, dims=DIMS).hex() == CPP_GOLDEN[type_name]


@pytest.mark.parametrize("type_name", list(CPP_GOLDEN))
def test_decode_cpp_edge_vectors_round_trip(type_name):
    binary = bytes.fromhex(CPP_GOLDEN[type_name])
    decoded = codec.decode(binary, type_name)
    assert decoded.shape == DIMS
    # decoding then re-encoding the C++ bytes is lossless for every type
    assert codec.encode(decoded.astype(np.float64), type_name, dims=DIMS).hex() == CPP_GOLDEN[type_name]


@pytest.mark.parametrize("type_name", list(CPP_NAN_GOLDEN))
def test_encode_nan_matches_cpp(type_name):
    assert codec.encode(np.array([np.nan, -np.nan]), type_name, dims=(2, 1, 1)).hex() == CPP_NAN_GOLDEN[type_name]
