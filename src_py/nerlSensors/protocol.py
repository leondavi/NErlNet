"""
NRLS wire format (mirror of src_cpp/source/sdk/nerlnet_sensor.h).

    offset size  field
    0      4     magic        b"NRLS"
    4      1     version      1
    5      1     dtype        0=float32 1=float64 2=int32 3=int16 4=uint8
    6      2     flags        bit0: end of stream
    8      4     num_samples
    12     4     sample_size  (elements per sample)
    16     ...   payload      row-major, little endian
"""
import struct
from enum import IntEnum

try:
    import numpy as np
except ImportError:  # numpy is optional: plain lists of floats also work
    np = None

MAGIC = b"NRLS"
VERSION = 1
FLAG_EOS = 0x0001
FRAME_HEADER_SIZE = 16
_HEADER = struct.Struct("<4sBBHII")
# Largest UDP datagram: 65507 bytes on Linux; macOS limits datagrams to 9216 bytes by
# default (sysctl net.inet.udp.maxdgram). Override per stream with max_datagram=.
import sys as _sys
MAX_UDP_PAYLOAD = 9216 if _sys.platform == "darwin" else 65507


class NrlsDType(IntEnum):
    FLOAT32 = 0
    FLOAT64 = 1
    INT32 = 2
    INT16 = 3
    UINT8 = 4


_STRUCT_CODES = {NrlsDType.FLOAT32: "f", NrlsDType.FLOAT64: "d", NrlsDType.INT32: "i",
                 NrlsDType.INT16: "h", NrlsDType.UINT8: "B"}
_NUMPY_TYPES = {NrlsDType.FLOAT32: "<f4", NrlsDType.FLOAT64: "<f8", NrlsDType.INT32: "<i4",
                NrlsDType.INT16: "<i2", NrlsDType.UINT8: "u1"}


def _as_rows(samples, sample_size):
    """Normalizes one sample or a batch of samples into (num_samples, flat values)."""
    if np is not None and isinstance(samples, np.ndarray):
        arr = samples.reshape(-1, sample_size) if samples.size % sample_size == 0 else None
        if arr is None:
            raise ValueError(f"array of {samples.size} elements is not a multiple of sample_size={sample_size}")
        return arr.shape[0], arr
    flat = list(samples)
    if flat and isinstance(flat[0], (list, tuple)):
        flat = [v for row in flat for v in row]
    if len(flat) % sample_size != 0:
        raise ValueError(f"{len(flat)} values is not a multiple of sample_size={sample_size}")
    return len(flat) // sample_size, flat


def encode_frame(samples, sample_size, dtype=NrlsDType.FLOAT32, end_of_stream=False):
    """Encodes one or more samples as a single NRLS frame (bytes)."""
    dtype = NrlsDType(dtype)
    num_samples, rows = _as_rows(samples, sample_size)
    header = _HEADER.pack(MAGIC, VERSION, int(dtype), FLAG_EOS if end_of_stream else 0, num_samples, sample_size)
    if np is not None and isinstance(rows, np.ndarray):
        payload = np.ascontiguousarray(rows, dtype=_NUMPY_TYPES[dtype]).tobytes()
    else:
        payload = struct.pack("<%d%s" % (len(rows), _STRUCT_CODES[dtype]), *rows)
    return header + payload


def encode_eos_frame(sample_size):
    """Frame telling Nerlnet that the stream ended (finite recordings / replays)."""
    return _HEADER.pack(MAGIC, VERSION, int(NrlsDType.FLOAT32), FLAG_EOS, 0, sample_size)


def decode_frame(frame):
    """Decodes a frame (for tests/tools). Returns (header dict, list of values)."""
    magic, version, dtype, flags, n, ss = _HEADER.unpack_from(frame, 0)
    if magic != MAGIC or version != VERSION:
        raise ValueError("not an NRLS v1 frame")
    count = n * ss
    values = list(struct.unpack_from("<%d%s" % (count, _STRUCT_CODES[NrlsDType(dtype)]), frame, FRAME_HEADER_SIZE))
    return {"dtype": NrlsDType(dtype), "flags": flags, "num_samples": n, "sample_size": ss}, values
