################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
NerlTensor binary codec (Python side).

Mirrors src_cpp/nerltensor/NerlTensorCodec.h - keep both in sync.

A NerlTensor travels between Nerlnet entities as {Binary, TypeAtom}.
Layouts (all little endian):
  Legacy  types float | double | int32 | int16
          [X, Y, Z, d0, d1, ...]  dims stored as 3 elements of the type itself
  Compact types float16 | bfloat16 | uint8 | int8   (quantized wire formats)
          [X:u32, Y:u32, Z:u32, d0, d1, ...]

decode(buf, type_name) -> np.ndarray of shape (X, Y, Z)
encode(arr, type_name, dims=None) -> bytes

bfloat16 has no numpy dtype: it is decoded to float32 (uint16 << 16) and
encoded with round to nearest even, exactly as float_to_bfloat16() in C++.
Integer targets round to nearest (ties to even) and saturate, as in C++.
"""

import struct

import numpy as np

NERLTENSOR_DIMS = 3
COMPACT_DIMS_DTYPE = np.dtype('<u4')
MAX_DIM = 4294967295

# type name -> little endian element dtype as stored on the wire
_WIRE_DTYPES = {
    'float':    np.dtype('<f4'),
    'double':   np.dtype('<f8'),
    'int32':    np.dtype('<i4'),
    'int16':    np.dtype('<i2'),
    'float16':  np.dtype('<f2'),
    'bfloat16': np.dtype('<u2'),
    'uint8':    np.dtype('u1'),
    'int8':     np.dtype('i1'),
}

# aliases accepted by tensor_type_from_string() in C++
_TYPE_ALIASES = {
    'float32': 'float', 'float64': 'double',
    'half': 'float16', 'fp16': 'float16',
    'bf16': 'bfloat16',
}

# little endian (X, Y, Z) header of each type: legacy types store the dims as 3 elements of the type
# itself, compact types as 3 x u32 (sizes equal header_size())
_DIMS_STRUCTS = {
    'float': struct.Struct('<3f'), 'double': struct.Struct('<3d'),
    'int32': struct.Struct('<3i'), 'int16': struct.Struct('<3h'),
    'float16': struct.Struct('<3I'), 'bfloat16': struct.Struct('<3I'),
    'uint8': struct.Struct('<3I'), 'int8': struct.Struct('<3I'),
}

LEGACY_TYPES = ('float', 'double', 'int32', 'int16')
COMPACT_TYPES = ('float16', 'bfloat16', 'uint8', 'int8')
NERLTENSOR_TYPES = LEGACY_TYPES + COMPACT_TYPES # same order as all_tensor_type_names() in C++


class NerltensorCodecError(ValueError):
    """Malformed NerlTensor binary or unsupported type (CodecError in C++)."""


_NORMALIZED_NAMES = {} # type name as received (str) -> normalized name: decode() runs once per result record


def normalize_type_name(type_name: str) -> str:
    if isinstance(type_name, str):
        cached = _NORMALIZED_NAMES.get(type_name)
        if cached is not None:
            return cached
    name = str(type_name).strip().lower()
    name = _TYPE_ALIASES.get(name, name)
    if name not in _WIRE_DTYPES:
        raise NerltensorCodecError(f"unsupported nerltensor type '{type_name}' ({'|'.join(NERLTENSOR_TYPES)})")
    if isinstance(type_name, str) and len(_NORMALIZED_NAMES) < 64:
        _NORMALIZED_NAMES[type_name] = name
    return name


def is_compact(type_name: str) -> bool:
    return normalize_type_name(type_name) in COMPACT_TYPES


def element_size(type_name: str) -> int:
    return _WIRE_DTYPES[normalize_type_name(type_name)].itemsize


def header_size(type_name: str) -> int:
    name = normalize_type_name(type_name)
    return NERLTENSOR_DIMS * (COMPACT_DIMS_DTYPE.itemsize if name in COMPACT_TYPES else _WIRE_DTYPES[name].itemsize)


def binary_size(type_name: str, num_elements: int) -> int:
    return header_size(type_name) + num_elements * element_size(type_name)


# ---------------------------------------------------------------------------
# bfloat16 helpers (IEEE float32 upper half, round to nearest even)
# ---------------------------------------------------------------------------
def float32_to_bfloat16_bits(values) -> np.ndarray:
    bits = np.ascontiguousarray(values, dtype=np.float32).view(np.uint32).astype(np.uint64)
    is_nan = ((bits & 0x7F800000) == 0x7F800000) & ((bits & 0x7FFFFF) != 0)
    rounded = ((bits + 0x7FFF + ((bits >> 16) & 1)) & 0xFFFFFFFF) >> 16
    nan_bits = (bits >> 16) | 0x40
    return np.where(is_nan, nan_bits, rounded).astype(np.uint16)


def bfloat16_bits_to_float32(bits) -> np.ndarray:
    return (np.asarray(bits, dtype=np.uint16).astype(np.uint32) << 16).view(np.float32)


# ---------------------------------------------------------------------------
# Decoding
# ---------------------------------------------------------------------------
def read_dims(buf, type_name: str) -> tuple:
    """Read and validate the (X, Y, Z) dims of a NerlTensor binary (read_dims() in C++)."""
    name = normalize_type_name(type_name)
    data = memoryview(buf).cast('B')
    dims_struct = _DIMS_STRUCTS[name]
    hdr = dims_struct.size
    if len(data) < hdr:
        raise NerltensorCodecError("nerltensor binary shorter than its header")
    # struct instead of numpy: the header is 3 values, read once per result record
    dims = list(dims_struct.unpack_from(data, 0))
    if name not in COMPACT_TYPES: # legacy: dims stored in the element type (float / double / int32 / int16)
        for i, d in enumerate(dims):
            if not (d >= 1.0) or d > MAX_DIM or d != int(d):
                raise NerltensorCodecError(f"nerltensor dimension {i} is not a positive integer")
            dims[i] = int(d)
    for i, d in enumerate(dims):
        if d == 0:
            raise NerltensorCodecError(f"nerltensor dimension {i} is zero")
    num_elements = dims[0] * dims[1] * dims[2]
    if hdr + num_elements * _WIRE_DTYPES[name].itemsize != len(data):
        raise NerltensorCodecError(f"nerltensor binary size {len(data)} does not match dims "
                                   f"{dims[0]}x{dims[1]}x{dims[2]} of type {name}")
    return tuple(dims)


def decode(buf, type_name: str) -> np.ndarray:
    """
    Decode a NerlTensor binary into an array of shape (X, Y, Z).
    dtype: float32 | float64 | int32 | int16 | float16 | float32 (bfloat16) | uint8 | int8.
    Raises NerltensorCodecError on malformed input.
    """
    name = normalize_type_name(type_name)
    dims = read_dims(buf, name)
    values = np.frombuffer(memoryview(buf).cast('B'), dtype=_WIRE_DTYPES[name], offset=_DIMS_STRUCTS[name].size)
    if name == 'bfloat16':
        values = bfloat16_bits_to_float32(values)
    else:
        values = values.astype(values.dtype.newbyteorder('='), copy=False)
    return values.reshape(dims)


# ---------------------------------------------------------------------------
# Encoding
# ---------------------------------------------------------------------------
def _to_wire_values(values: np.ndarray, name: str) -> np.ndarray:
    wire_dtype = _WIRE_DTYPES[name]
    if name == 'bfloat16':
        return float32_to_bfloat16_bits(values.astype(np.float32)).astype(wire_dtype)
    if wire_dtype.kind in 'iu':
        if values.dtype.kind in 'iu':
            info = np.iinfo(wire_dtype)
            return np.clip(values.astype(np.int64), info.min, info.max).astype(wire_dtype)
        info = np.iinfo(wire_dtype)
        rounded = np.rint(values.astype(np.float64)) # round half to even == std::nearbyint
        rounded = np.nan_to_num(rounded, nan=0.0)
        return np.clip(rounded, info.min, info.max).astype(wire_dtype)
    if name == 'float16':
        # float64 -> float16 directly would round twice differently than C++ (double -> float -> half)
        return values.astype(np.float32).astype(wire_dtype)
    return values.astype(wire_dtype)


def encode(arr, type_name: str, dims=None) -> bytes:
    """
    Encode values as a NerlTensor binary of type_name.
    dims: (X, Y, Z); default: 1-D -> (n, 1, 1), 2-D (X, Y) -> (X, Y, 1), 3-D -> its shape.
    """
    name = normalize_type_name(type_name)
    values = np.asarray(arr)
    if dims is None:
        if values.ndim == 0:
            dims = (1, 1, 1)
        elif values.ndim == 1:
            dims = (values.shape[0], 1, 1)
        elif values.ndim == 2:
            dims = (values.shape[0], values.shape[1], 1)
        elif values.ndim == 3:
            dims = values.shape
        else:
            raise NerltensorCodecError(f"cannot infer nerltensor dims of a {values.ndim}-D array, pass dims=(X, Y, Z)")
    dims = tuple(int(d) for d in dims)
    if len(dims) != NERLTENSOR_DIMS or any(d < 1 or d > MAX_DIM for d in dims):
        raise NerltensorCodecError(f"nerltensor dims must be 3 positive integers, got {dims}")
    if dims[0] * dims[1] * dims[2] != values.size:
        raise NerltensorCodecError("dims do not match number of values")
    flat = values.reshape(-1)
    if name in COMPACT_TYPES:
        header = np.asarray(dims, dtype=COMPACT_DIMS_DTYPE).tobytes()
    else:
        header = np.asarray(dims, dtype=np.float64).astype(_WIRE_DTYPES[name]).tobytes()
    return header + _to_wire_values(flat, name).tobytes()


def convert(buf, from_type: str, to_type: str) -> bytes:
    """Re-encode a tensor into another type (quantize / dequantize), convert() in C++."""
    decoded = decode(buf, from_type)
    return encode(decoded.astype(np.float64), to_type, dims=decoded.shape)
