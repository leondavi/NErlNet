
################################################
# Nerlnet - 2024 GPL-3.0 license
# Authors: Ohad Adi, Noa Shapira, David Leon 
#          Guy Perets
################################################

import struct
from collections import namedtuple
import numpy as np
from decoderHttpMainServerDefs import *
from definitions import NERLTENSOR_TYPE_LIST
import nerltensor_codec


# | seperates entities
# & start entities stats
# # seperates (stat_name-stat_value-type) -> triplets for entity without workers
# : seperates stat_name , stat_value and type
# ^ seperates workers belong to client 
#  Only for workers:
# @ seperates (stat_name, stat_value and type) -> worker_triplets for worker
# $ seperates stat_name, stat_value and type

def split_results_to_entities_chunks(string_to_convert : str) -> list:
    return [x for x in string_to_convert.split(SEP_PHASE_ENTITY_DATA) if x]

def _parse_stats_value(value: str, value_type: str):
    if value_type == 'string':
        return value
    return float(value) if value_type == 'float' else int(value)

def _parse_stats_triplets(triplets_str: str, triplet_separator: str, within_separator: str) -> dict:
    """
    'key:value:type#key:value:type#' -> {key: value}
    The key never holds the separator; a string value may, so the type is split from the right.
    """
    stats_dict = {}
    for triplet in triplets_str.split(triplet_separator):
        if not triplet:
            continue
        key, value_and_type = triplet.split(within_separator, 1)
        value, value_type = value_and_type.rsplit(within_separator, 1)
        stats_dict[key] = _parse_stats_value(value, value_type)  # Key is always a string
    return stats_dict

def decode_main_server_ets_str(string_to_convert: str):
    """
    Decode the statistics string of the main server.
    Entities are separated by '|':
      c1&bytes_sent:0:int#messages_sent:8015:int#;time_train_total:1.5:float#memory_peak_usage_train:10:int#;
      w1^bytes_sent$0$int@empty_batches$0$int@
      mainServer&bytes_sent:0:int#...
    Communication stats follow '&', the performance stats of clients are enclosed in ';'
    and workers use '^' with '@' / '$' separators.
    Returns (communication stats {entity_name: dict}, performance stats {entity_name: dict}).
    """
    result_dict = {} # {entity_name: ets_dict,...}
    perf_dict = {} # {entity_name: perf_dict,...}
    entity_with_stats_list = string_to_convert.split(SEP_ENTITY_OR_STATS)[:-1]
    for entity_with_stats in entity_with_stats_list:
        if SEP_ENTITY_AND_STATS in entity_with_stats:
            # Example: entity_with_stats = c2&bytes_sent:0:int#messages_sent:8015:int#;time_train_total:1.5:float#;
            entity_name, entity_stats = entity_with_stats.split(SEP_ENTITY_AND_STATS, 1) # Example: c2 , bytes_sent:0:int#...
            # the performance section (between ';') is decoded separately below and must not leak into the communication stats
            communication_stats = entity_stats.split(SEP_PERF_STATS, 1)[0]
            result_dict[entity_name] = _parse_stats_triplets(communication_stats, SEP_ENTITY_HASH_STATS, SEP_ENTITY_COLON_STATS)

            if SEP_PERF_STATS in entity_stats:
                # Example: ;cpu_util:0.5:float#memory_usage:1024:int#;
                perf_stats = entity_stats.split(SEP_PERF_STATS)[1]
                perf_dict[entity_name] = _parse_stats_triplets(perf_stats, SEP_ENTITY_HASH_STATS, SEP_ENTITY_COLON_STATS)  # Store performance stats separately

        elif SEP_ENTITY_XOR_STATS in entity_with_stats: # Belongs only to workers
            # Example: entity_with_stats = w4^bytes_sent$0$int@empty_batches$0$int@...
            worker_name, worker_stats = entity_with_stats.split(SEP_ENTITY_XOR_STATS, 1)
            result_dict[worker_name] = _parse_stats_triplets(worker_stats, SEP_ENTITY_AT_STATS, SEP_ENTITY_DOLLAR_STATS)

    return result_dict, perf_dict

def parse_key_string(key_string: str) -> tuple:
    WORKER_NAME_IDX = 0
    SOURCE_NAME_IDX = 1
    BATCH_ID_IDX = 2
    BATCH_TS_IDX = 3
    DURATION_IDX = 4 # TimeNIF
    WORKER_DISTRIBUTED_TOKEN_IDX = 5
    NERLTENSOR_TYPE_IDX = 6

    definitions_list = key_string.split(SEP_ENTITY_HASH_STATS)
    worker_name = definitions_list[WORKER_NAME_IDX]
    source_name = definitions_list[SOURCE_NAME_IDX]
    batch_id = definitions_list[BATCH_ID_IDX]
    batch_ts = definitions_list[BATCH_TS_IDX]
    duration = definitions_list[DURATION_IDX]
    distributed_token = definitions_list[WORKER_DISTRIBUTED_TOKEN_IDX]
    nerltensor_type = definitions_list[NERLTENSOR_TYPE_IDX]

    return worker_name, source_name, batch_id, batch_ts, duration, distributed_token, nerltensor_type


def decode_nerltensor(nerltensor, nerltensor_type: str) -> np.ndarray:
    """
    NerlTensor binary (bytes or a list of byte values as sent in the json results)
    to a numpy array of shape (X, Y, Z) - see nerltensor_codec.py.
    """
    if nerltensor_type not in NERLTENSOR_TYPE_LIST:
        raise ValueError(f"nerltensor_type: {nerltensor_type} is not in {NERLTENSOR_TYPE_LIST}")
    nerltensor_as_bytes = nerltensor if isinstance(nerltensor, (bytes, bytearray, memoryview)) else bytes(nerltensor)
    return nerltensor_codec.decode(nerltensor_as_bytes, nerltensor_type)

def decode_phase_result_records(records) -> list:
    """
    (key_string, nerltensor) pairs -> [(worker_name, source_name, duration, batch_id, batch_ts, distributed_token, np_tensor)]
    nerltensor: bytes (NRES records) or a list of byte values (legacy json results).
    """
    decoded_data = []
    for key_string, nerltensor in records:
        worker_name, source_name, batch_id, batch_ts, duration, distributed_token, nerltensor_type = parse_key_string(key_string)
        duration = int(float(duration)) # from here duration is int in micro seconds

        # nerltensor to numpy tensor conversion (reshaped to its dims)
        np_tensor = decode_nerltensor(nerltensor, nerltensor_type)

        decoded_data.append((worker_name, source_name, duration, batch_id, batch_ts, distributed_token, np_tensor))
    return decoded_data

def decode_phase_result_data_json_from_main_server(input_json_dict : dict) -> list:
    """Legacy json results {key_string: [byte, ...]} (POST /trainRes, /predRes)."""
    return decode_phase_result_records(input_json_dict.items())


# ---------------------------------------------------------------------------
# NRES v1 - phase results chunks (POST /phaseResults, application/x-nerl-results)
# Mirrors src_erl/NerlnetApp/src/MainServer/nerlResultsCodec.erl - keep both in sync.
# Big endian:
#   "NRES" | ver u8 = 1 | phase u8 (0 training, 1 prediction) | flags u8 (bit0 LAST) | rsv u8
#   | phase_seq u32 | chunk_seq u32 | count u32 | tag u32
#   count x (key_len u16 | key utf-8 | len u32 | NerlTensor binary)
# tag: results tag of the phase run, sent by the apiServer in x-nerl-results-tag on
# /clientsPhaseUpdate (random, != 0); 0 = main server without results tags (reserved before).
# ---------------------------------------------------------------------------
NRES_CONTENT_TYPE = "application/x-nerl-results"
NRES_MAGIC = b"NRES"
NRES_VERSION = 1
NRES_HEADER = struct.Struct(">4sBBBBIIII")   # 24 bytes
NRES_KEY_LEN = struct.Struct(">H")
NRES_TENSOR_LEN = struct.Struct(">I")
NRES_FLAG_LAST = 0x01
NRES_PHASE_TRAINING = 0
NRES_PHASE_PREDICTION = 1
NRES_PHASE_NAMES = {NRES_PHASE_TRAINING: "training", NRES_PHASE_PREDICTION: "prediction"}
NRES_PHASE_CODES = {name: code for code, name in NRES_PHASE_NAMES.items()}

NresChunk = namedtuple("NresChunk", ["phase", "last", "phase_seq", "chunk_seq", "records", "tag"], defaults=(0,))


class NresDecodeError(ValueError):
    """Malformed NRES chunk."""


def is_nres_chunk(buf) -> bool:
    return len(buf) >= NRES_HEADER.size and bytes(buf[:4]) == NRES_MAGIC

def decode_nres_chunk(buf) -> NresChunk:
    """
    NRES v1 chunk -> NresChunk(phase 'training'|'prediction', last, phase_seq, chunk_seq,
    records [(key_string, nerltensor_bytes)], tag). Raises NresDecodeError.
    Works on bytes (one copy of other buffer types): slicing bytes copies each record once,
    a 4 MB chunk of small training records decodes about 3x faster than through a memoryview.
    """
    data = buf if isinstance(buf, bytes) else bytes(buf)
    size = len(data)
    if size < NRES_HEADER.size:
        raise NresDecodeError(f"NRES chunk too short: {size} bytes")
    magic, version, phase_code, flags, _rsv, phase_seq, chunk_seq, count, tag = NRES_HEADER.unpack_from(data, 0)
    if magic != NRES_MAGIC:
        raise NresDecodeError("not an NRES chunk (bad magic)")
    if version != NRES_VERSION:
        raise NresDecodeError(f"unsupported NRES version {version}")
    if phase_code not in NRES_PHASE_NAMES:
        raise NresDecodeError(f"unknown NRES phase {phase_code}")
    key_len_size, tensor_len_size = NRES_KEY_LEN.size, NRES_TENSOR_LEN.size
    unpack_key_len, unpack_tensor_len = NRES_KEY_LEN.unpack_from, NRES_TENSOR_LEN.unpack_from
    offset = NRES_HEADER.size
    records = []
    append = records.append
    for _ in range(count):
        key_start = offset + key_len_size
        if key_start > size:
            raise NresDecodeError("NRES chunk truncated (key length)")
        key_end = key_start + unpack_key_len(data, offset)[0]
        tensor_start = key_end + tensor_len_size
        if tensor_start > size:
            raise NresDecodeError("NRES chunk truncated (key)")
        offset = tensor_start + unpack_tensor_len(data, key_end)[0]
        if offset > size:
            raise NresDecodeError("NRES chunk truncated (tensor)")
        try:
            key = data[key_start:key_end].decode('utf-8')
        except UnicodeDecodeError as error: # malformed chunk: 400 (not retried), not a 500
            raise NresDecodeError(f"NRES record key is not utf-8: {error}") from None
        append((key, data[tensor_start:offset]))
    if offset != size:
        raise NresDecodeError(f"NRES chunk has {size - offset} trailing bytes")
    return NresChunk(NRES_PHASE_NAMES[phase_code], bool(flags & NRES_FLAG_LAST), phase_seq, chunk_seq, records, tag)

def encode_nres_chunk(phase: str, last: bool, phase_seq: int, chunk_seq: int, records, tag: int = 0) -> bytes:
    """Inverse of decode_nres_chunk (tests and tools); records: [(key_string, nerltensor_bytes)]."""
    parts = [NRES_HEADER.pack(NRES_MAGIC, NRES_VERSION, NRES_PHASE_CODES[phase], NRES_FLAG_LAST if last else 0, 0,
                              phase_seq & 0xFFFFFFFF, chunk_seq & 0xFFFFFFFF, len(records), tag & 0xFFFFFFFF)]
    for key, tensor in records:
        key_bytes = key.encode('utf-8')
        parts += [NRES_KEY_LEN.pack(len(key_bytes)), key_bytes, NRES_TENSOR_LEN.pack(len(tensor)), bytes(tensor)]
    return b"".join(parts)
