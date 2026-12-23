"""
Authors: David Leon

Dependency free reader of .onnx files (ModelProto protobuf wire format).

Mirrors src_cpp/onnxBridge/OnnxModelProto.cpp so NerlDesigner / NerlWorld can
describe a model without installing `onnx`: ir_version, opsets, producer,
graph inputs / outputs (name, element type, dims with symbolic names) and the
initializers (weights) layout.
"""
from __future__ import annotations

import os
from dataclasses import dataclass, field
from typing import List, Optional, Tuple, Union

# TensorProto.DataType
ONNX_DTYPES = {
    0: "undefined", 1: "float", 2: "uint8", 3: "int8", 4: "uint16", 5: "int16", 6: "int32", 7: "int64",
    8: "string", 9: "bool", 10: "float16", 11: "double", 12: "uint32", 13: "uint64", 14: "complex64",
    15: "complex128", 16: "bfloat16",
}
FLOATING_DTYPES = {1, 10, 11, 16}
DTYPE_SIZES = {1: 4, 2: 1, 3: 1, 4: 2, 5: 2, 6: 4, 7: 8, 9: 1, 10: 2, 11: 8, 12: 4, 13: 8, 16: 2}

# ONNX element type -> NerlTensor type a source should send (None: no NerlTensor equivalent)
NERLTENSOR_TYPE_OF = {"float": "float", "double": "double", "int32": "int32", "int16": "int16",
                      "float16": "float16", "bfloat16": "bfloat16", "uint8": "uint8", "int8": "int8"}

Dim = Union[int, str, None]  # fixed size, symbolic name, unknown


class OnnxFormatError(ValueError):
    """The file is not a valid serialized ONNX ModelProto."""


@dataclass
class ValueInfo:
    name: str
    elem_type: str = "undefined"
    dims: List[Dim] = field(default_factory=list)
    has_shape: bool = False

    def to_dict(self) -> dict:
        return {"name": self.name, "type": self.elem_type, "shape": list(self.dims) if self.has_shape else None,
                "nerltensor_type": NERLTENSOR_TYPE_OF.get(self.elem_type)}


@dataclass
class Initializer:
    name: str
    data_type: str
    dims: List[int]
    num_elements: int
    external: bool = False
    external_location: str = ""  # external_data "location": the data file, relative to the model file


@dataclass
class ModelInfo:
    ir_version: int = 0
    opsets: List[Tuple[str, int]] = field(default_factory=list)
    producer_name: str = ""
    producer_version: str = ""
    graph_name: str = ""
    inputs: List[ValueInfo] = field(default_factory=list)
    outputs: List[ValueInfo] = field(default_factory=list)
    initializers: List[Initializer] = field(default_factory=list)

    @property
    def default_opset(self) -> int:
        for domain, version in self.opsets:
            if domain in ("", "ai.onnx"):
                return version
        return 0

    @property
    def weights_count(self) -> int:
        return sum(i.num_elements for i in self.initializers if i.data_type in ("float", "float16", "double", "bfloat16"))


class _Reader:
    def __init__(self, data: memoryview):
        self.data = data
        self.pos = 0

    def done(self) -> bool:
        return self.pos >= len(self.data)

    def varint(self) -> int:
        value, shift = 0, 0
        while True:
            if self.pos >= len(self.data):
                raise OnnxFormatError("truncated varint")
            byte = self.data[self.pos]
            self.pos += 1
            value |= (byte & 0x7F) << shift
            if not byte & 0x80:
                return value
            shift += 7
            if shift >= 70:
                raise OnnxFormatError("varint longer than 10 bytes")

    def key(self) -> Optional[Tuple[int, int]]:
        if self.done():
            return None
        k = self.varint()
        if k >> 3 == 0:
            raise OnnxFormatError("field number 0")
        return k >> 3, k & 7

    def sub(self) -> "_Reader":
        n = self.varint()
        if n > len(self.data) - self.pos:
            raise OnnxFormatError("length delimited field exceeds the message")
        r = _Reader(self.data[self.pos:self.pos + n])
        self.pos += n
        return r

    def string(self) -> str:
        return bytes(self.sub().data).decode("utf-8", errors="replace")

    def skip(self, wire: int) -> None:
        if wire == 0:
            self.varint()
        elif wire == 1:
            self._advance(8)
        elif wire == 2:
            self.sub()
        elif wire == 5:
            self._advance(4)
        else:
            raise OnnxFormatError(f"unsupported wire type {wire}")

    def _advance(self, n: int) -> None:
        if len(self.data) - self.pos < n:
            raise OnnxFormatError("truncated fixed field")
        self.pos += n


def _signed(v: int) -> int:
    return v - (1 << 64) if v >= 1 << 63 else v


def _value_info(r: _Reader) -> ValueInfo:
    info = ValueInfo(name="")
    while (kw := r.key()) is not None:
        f, w = kw
        if f == 1 and w == 2:
            info.name = r.string()
        elif f == 2 and w == 2:
            t = r.sub()
            while (kw2 := t.key()) is not None:
                f2, w2 = kw2
                if f2 == 1 and w2 == 2:  # tensor_type
                    tt = t.sub()
                    while (kw3 := tt.key()) is not None:
                        f3, w3 = kw3
                        if f3 == 1 and w3 == 0:
                            info.elem_type = ONNX_DTYPES.get(tt.varint(), "undefined")
                        elif f3 == 2 and w3 == 2:
                            info.has_shape = True
                            shape = tt.sub()
                            while (kw4 := shape.key()) is not None:
                                f4, w4 = kw4
                                if f4 == 1 and w4 == 2:
                                    dim = shape.sub()
                                    value: Dim = None
                                    while (kw5 := dim.key()) is not None:
                                        f5, w5 = kw5
                                        if f5 == 1 and w5 == 0:
                                            v = _signed(dim.varint())
                                            value = v if v > 0 else None
                                        elif f5 == 2 and w5 == 2:
                                            value = dim.string() or None
                                        else:
                                            dim.skip(w5)
                                    info.dims.append(value)
                                else:
                                    shape.skip(w4)
                        else:
                            tt.skip(w3)
                else:
                    t.skip(w2)
        else:
            r.skip(w)
    return info


def _initializer(r: _Reader) -> Initializer:
    name, dtype, dims, external, location = "", 0, [], False, ""
    while (kw := r.key()) is not None:
        f, w = kw
        if f == 1:
            if w == 2:
                packed = r.sub()
                while not packed.done():
                    dims.append(_signed(packed.varint()))
            elif w == 0:
                dims.append(_signed(r.varint()))
            else:
                r.skip(w)
        elif f == 2 and w == 0:
            dtype = r.varint()
        elif f == 8 and w == 2:
            name = r.string()
        elif f == 13 and w == 2:  # external_data: StringStringEntryProto {key, value}
            entry = r.sub()
            key, value = "", ""
            while (kwe := entry.key()) is not None:
                fe, we = kwe
                if fe == 1 and we == 2:
                    key = entry.string()
                elif fe == 2 and we == 2:
                    value = entry.string()
                else:
                    entry.skip(we)
            if key == "location":
                location = value
        elif f == 14 and w == 0:
            external = r.varint() == 1
        else:
            r.skip(w)
    count = 1
    for d in dims:
        count *= d
    return Initializer(name=name, data_type=ONNX_DTYPES.get(dtype, "undefined"), dims=dims, num_elements=count,
                       external=external, external_location=location if external else "")


def parse_model(data: bytes) -> ModelInfo:
    """Parses a serialized ModelProto. Raises OnnxFormatError."""
    info = ModelInfo()
    r = _Reader(memoryview(data))
    has_graph = False
    all_inputs: List[ValueInfo] = []
    while (kw := r.key()) is not None:
        f, w = kw
        if f == 1 and w == 0:
            info.ir_version = r.varint()
        elif f == 2 and w == 2:
            info.producer_name = r.string()
        elif f == 3 and w == 2:
            info.producer_version = r.string()
        elif f == 7 and w == 2:
            has_graph = True
            g = r.sub()
            while (kwg := g.key()) is not None:
                fg, wg = kwg
                if wg != 2:
                    g.skip(wg)
                elif fg == 2:
                    info.graph_name = g.string()
                elif fg == 5:
                    info.initializers.append(_initializer(g.sub()))
                elif fg == 11:
                    all_inputs.append(_value_info(g.sub()))
                elif fg == 12:
                    info.outputs.append(_value_info(g.sub()))
                else:
                    g.skip(wg)
        elif f == 8 and w == 2:
            op = r.sub()
            domain, version = "", 0
            while (kwo := op.key()) is not None:
                fo, wo = kwo
                if fo == 1 and wo == 2:
                    domain = op.string()
                elif fo == 2 and wo == 0:
                    version = op.varint()
                else:
                    op.skip(wo)
            info.opsets.append((domain, version))
        else:
            r.skip(w)
    if not has_graph or info.ir_version <= 0:
        raise OnnxFormatError("no graph / ir_version (is this an .onnx file?)")
    init_names = {i.name for i in info.initializers}
    info.inputs = [i for i in all_inputs if i.name not in init_names]  # IR < 4 lists initializers as inputs
    return info


def read_model(path: str) -> ModelInfo:
    with open(path, "rb") as f:
        return parse_model(f.read())


def external_data_locations(path: str) -> List[str]:
    """
    The external data files of the initializers of an .onnx file (their "location", relative to
    the model file), sorted. The file is memory mapped, not read. Raises OnnxFormatError.
    """
    import mmap
    error = None
    with open(path, "rb") as f:
        if os.fstat(f.fileno()).st_size == 0:
            raise OnnxFormatError("empty file")
        with mmap.mmap(f.fileno(), 0, access=mmap.ACCESS_READ) as mapped:
            try:
                info = parse_model(mapped)
                locations = sorted({i.external_location for i in info.initializers if i.external and i.external_location})
            except OnnxFormatError as exc:
                error = str(exc)  # raised once the map is closed (the traceback keeps views of it alive)
    if error is not None:
        raise OnnxFormatError(error)
    return locations

