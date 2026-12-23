################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests of nerltensor_codec.py and of the NerlTensor / statistics decoding in
decoderHttpMainServer.py.

The golden vectors were produced by the C++ codec (src_cpp/nerltensor/NerlTensorCodec.cpp,
nerltensor::encode with dims 2x3x1) for
    float types: [1.5, -2.25, 3.0, 0.1, 65504.0, -0.5]
    int types:   [1.5, -2.5, 300.0, -300.0, 0.49, 127.6]
so the Python codec is checked byte for byte against the wire format used by
sources, workers and the main server.
"""

import struct
import numpy as np
import pytest

import nerltensor_codec as codec
from nerltensor_codec import NerltensorCodecError
from decoderHttpMainServer import (decode_phase_result_data_json_from_main_server, decode_main_server_ets_str,
                                   decode_nerltensor)
from definitions import NERLTENSOR_TYPE_LIST

FLOAT_VALUES = [1.5, -2.25, 3.0, 0.1, 65504.0, -0.5]
INT_VALUES = [1.5, -2.5, 300.0, -300.0, 0.49, 127.6]
DIMS = (2, 3, 1)

GOLDEN = {
    "float": "00000040000040400000803f0000c03f000010c000004040cdcccc3d00e07f47000000bf",
    "double": "00000000000000400000000000000840000000000000f03f000000000000f83f"
              "00000000000002c000000000000008409a9999999999b93f0000000000fcef40000000000000e0bf",
    "int32": "02000000030000000100000002000000feffffff2c010000d4feffff0000000080000000",
    "int16": "0200030001000200feff2c01d4fe00008000",
    "float16": "020000000300000001000000003e80c00042662eff7b00b8",
    "bfloat16": "020000000300000001000000c03f10c04040cd3d804700bf",
    "uint8": "0200000003000000010000000200ff000080",
    "int8": "02000000030000000100000002fe7f80007f",
}

DECODED = {
    "float": np.float32(FLOAT_VALUES),
    "double": np.float64(FLOAT_VALUES),
    "int32": [2, -2, 300, -300, 0, 128],
    "int16": [2, -2, 300, -300, 0, 128],
    "float16": np.float16(FLOAT_VALUES),
    "bfloat16": [1.5, -2.25, 3.0, 0.100097656, 65536.0, -0.5],
    "uint8": [2, 0, 255, 0, 0, 128],
    "int8": [2, -2, 127, -128, 0, 127],
}

DTYPES = {"float": np.float32, "double": np.float64, "int32": np.int32, "int16": np.int16,
          "float16": np.float16, "bfloat16": np.float32, "uint8": np.uint8, "int8": np.int8}


def is_int_type(type_name):
    return type_name in ("int32", "int16", "uint8", "int8")


def test_all_types_known():
    assert codec.NERLTENSOR_TYPES == ("float", "double", "int32", "int16", "float16", "bfloat16", "uint8", "int8")
    assert NERLTENSOR_TYPE_LIST == list(codec.NERLTENSOR_TYPES)


@pytest.mark.parametrize("type_name", list(GOLDEN))
def test_encode_matches_cpp_golden_vector(type_name):
    values = np.array(INT_VALUES if is_int_type(type_name) else FLOAT_VALUES)
    assert codec.encode(values, type_name, dims=DIMS).hex() == GOLDEN[type_name]


@pytest.mark.parametrize("type_name", list(GOLDEN))
def test_decode_golden_vector(type_name):
    decoded = codec.decode(bytes.fromhex(GOLDEN[type_name]), type_name)
    assert decoded.shape == DIMS
    assert decoded.dtype == DTYPES[type_name]
    np.testing.assert_allclose(decoded.reshape(-1).astype(np.float64), np.asarray(DECODED[type_name], dtype=np.float64), rtol=1e-6)


@pytest.mark.parametrize("type_name", list(GOLDEN))
def test_header_layout(type_name):
    binary = bytes.fromhex(GOLDEN[type_name])
    if type_name in codec.COMPACT_TYPES:
        assert struct.unpack("<3I", binary[:12]) == DIMS
        assert codec.header_size(type_name) == 12
    else:
        element_size = codec.element_size(type_name)
        assert codec.header_size(type_name) == 3 * element_size
    assert codec.binary_size(type_name, 6) == len(binary)


def test_compact_types_hold_large_dims():
    # 224*224*3 = 150528 elements: not representable exactly as a float16 dim, fine as u32
    values = np.zeros((1, 224 * 224 * 3), dtype=np.float32)
    binary = codec.encode(values, "float16")
    assert struct.unpack("<3I", binary[:12]) == (1, 150528, 1)
    assert codec.decode(binary, "float16").shape == (1, 150528, 1)


def test_default_dims_and_aliases():
    assert codec.decode(codec.encode([1, 2, 3], "fp16"), "half").shape == (3, 1, 1)
    assert codec.decode(codec.encode(np.ones((2, 4)), "bf16"), "bfloat16").shape == (2, 4, 1)
    assert codec.decode(codec.encode(np.ones((2, 3, 4)), "float32"), "float").shape == (2, 3, 4)


def test_bfloat16_nan_and_rounding():
    bits = codec.float32_to_bfloat16_bits(np.array([np.nan, 1.0 + 2 ** -8, 1.0 + 3 * 2 ** -8], dtype=np.float32))
    assert bits[0] & 0x7F80 == 0x7F80 and bits[0] & 0x7F  # still a NaN
    assert bits[1] == 0x3F80  # tie -> even
    assert bits[2] == 0x3F82  # tie -> even (up)


def test_convert_quantizes_and_dequantizes():
    float_binary = codec.encode(np.array(FLOAT_VALUES), "float", dims=DIMS)
    assert codec.convert(float_binary, "float", "float16").hex() == GOLDEN["float16"]
    back = codec.decode(codec.convert(bytes.fromhex(GOLDEN["float16"]), "float16", "float"), "float")
    np.testing.assert_allclose(back.reshape(-1), np.float16(FLOAT_VALUES).astype(np.float32))


@pytest.mark.parametrize("binary,type_name,message", [
    (b"\x00\x00", "float", "shorter than its header"),
    (struct.pack("<3f", 2, 0, 1), "float", "not a positive integer"),
    (struct.pack("<3f", 2, 1.5, 1), "float", "not a positive integer"),
    (struct.pack("<3f2f", 2, 2, 1, 1, 2), "float", "does not match dims"),
    (struct.pack("<3I", 1, 0, 1), "uint8", "is zero"),
    (struct.pack("<3I3B", 1, 2, 1, 1, 2, 3), "uint8", "does not match dims"),
])
def test_malformed_binaries(binary, type_name, message):
    with pytest.raises(NerltensorCodecError, match=message):
        codec.decode(binary, type_name)


def test_unknown_type():
    with pytest.raises(NerltensorCodecError):
        codec.decode(b"", "complex64")
    with pytest.raises(ValueError):  # NerltensorCodecError is a ValueError
        codec.encode([1.0], "int64")


def test_encode_dims_mismatch():
    with pytest.raises(NerltensorCodecError):
        codec.encode([1.0, 2.0], "float", dims=(3, 1, 1))


# ---------------------------------------------------------------------------
# decoderHttpMainServer
# ---------------------------------------------------------------------------
def result_key(worker, nerltensor_type, batch_id="7"):
    # Worker#Source#BatchID#BatchTS#TimeNIF#Token#Type
    return f"{worker}#s1#{batch_id}#1700000000#1234.0#tok#{nerltensor_type}"


@pytest.mark.parametrize("type_name", list(GOLDEN))
def test_decode_phase_results_json_all_types(type_name):
    """The main server sends each NerlTensor as a json list of byte values."""
    as_json_list = list(bytes.fromhex(GOLDEN[type_name]))
    decoded = decode_phase_result_data_json_from_main_server({result_key("w1", type_name): as_json_list})
    assert len(decoded) == 1
    worker_name, source_name, duration, batch_id, batch_ts, token, np_tensor = decoded[0]
    assert (worker_name, source_name, duration, batch_id, batch_ts, token) == ("w1", "s1", 1234, "7", "1700000000", "tok")
    assert np_tensor.shape == DIMS
    np.testing.assert_allclose(np_tensor.reshape(-1).astype(np.float64), np.asarray(DECODED[type_name], dtype=np.float64), rtol=1e-6)


def test_uint8_results_use_compact_header():
    """uint8 results used to be decoded with dims as uint8 elements (wrong layout)."""
    labels = np.array([[0, 1], [1, 0], [1, 1]], dtype=np.uint8)
    binary = codec.encode(labels, "uint8")
    decoded = decode_nerltensor(list(binary), "uint8")
    assert decoded.shape == (3, 2, 1)
    np.testing.assert_array_equal(decoded[:, :, 0], labels)


def test_decode_unknown_type_raises_value_error():
    with pytest.raises(ValueError):
        decode_nerltensor(b"\x00" * 12, "float128")


def test_decode_stats_string_perf_section_does_not_leak():
    stats_str = ("c1&bytes_sent:10:int#messages_sent:3:int#;time_train_total:1.5:float#memory_peak_usage_train:10:int#;"
                 "|w1^bytes_sent$6.0$float@batches_received$4$int@"
                 "|mainServer&bytes_sent:0:int#info:a:b:string#|")
    comm, perf = decode_main_server_ets_str(stats_str)
    assert comm["c1"] == {"bytes_sent": 10, "messages_sent": 3}
    assert perf["c1"] == {"time_train_total": 1.5, "memory_peak_usage_train": 10}
    assert comm["w1"] == {"bytes_sent": 6.0, "batches_received": 4}
    assert comm["mainServer"] == {"bytes_sent": 0, "info": "a:b"}
    assert "mainServer" not in perf
