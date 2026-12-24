################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Image tiles of a fusion collaboration - mirrors
src_erl/NerlnetApp/src/Bridge/Federated/nerlTiles.erl (same geometry, same
validation rules and messages; golden vectors shared with the Erlang tests in
src_erl/NerlnetApp/test/data/tiles/geometry_golden.json).

    "collaborations": [{"name": "tiles", "paradigm": "fusion",
                        "roles": {"members": ["w1", "w2", "w3", "w4"], "fuser": ["f"]},
                        "strategy": {"name": "sum_prob"},
                        "tiles": {"image": "1x28x28", "grid": "2x2", "overlap": 0}}]

Every member learns from one tile of the image (the source crops each batch it
sends to a member); the fuser combines the members' predictions of the same
batch. A sample is a row [C*H*W image in CHW order | labels]; a tile row is
[C*TH*TW tile in CHW order | labels], so member models take
input_tensor_shape [batch, C, TH, TW].

    parse(tiles_json, members, name) -> TilesSpec       (raises TilesConfigError)
    geometry(image, grid, overlap) -> [(y0, x0, th, tw)]
    crop_rows(rows, spec, member) -> numpy array         (what the member receives)
    validate(dc_json) -> (errors, warnings)              (used by ApiServer.validate_jsons)
"""

import json
import math
import os
from dataclasses import dataclass, field

import numpy as np

KEY_TILES = "tiles"
TILES_KEYS = ("image", "grid", "overlap", "assignment")


class TilesConfigError(ValueError):
    pass


@dataclass
class TilesSpec:
    image: tuple            # (C, H, W)
    grid: tuple             # (rows, cols)
    overlap: int
    rects: list             # [(y0, x0, th, tw)] row-major
    assignment: dict = field(default_factory=dict)   # member -> tile index

    @property
    def tile(self) -> tuple:
        return self.rects[0][2], self.rects[0][3]

    @property
    def tile_size(self) -> int:
        th, tw = self.tile
        return self.image[0] * th * tw

    @property
    def image_size(self) -> int:
        c, h, w = self.image
        return c * h * w

    def member_input_shape(self, batch: int = None) -> list:
        """input_tensor_shape of a member model: [batch, C, TH, TW]"""
        th, tw = self.tile
        return ([batch] if batch is not None else []) + [self.image[0], th, tw]

    def rect_of(self, member: str) -> tuple:
        return self.rects[self.assignment[member]]


def _error(message: str):
    raise TilesConfigError(message)


def _ceil_div(a: int, b: int) -> int:
    return (a + b - 1) // b


def _start(i: int, n: int, size: int, tile: int) -> int:
    if n == 1:
        return 0
    return (2 * i * (size - tile) + (n - 1)) // (2 * (n - 1))   # round half up of i*(size-tile)/(n-1)


def geometry(image, grid, overlap: int = 0) -> list:
    """Tiles of an image (C, H, W) cut by a grid (rows, cols): [(y0, x0, th, tw)] row-major."""
    _c, h, w = image
    rows, cols = grid
    th = min(h, _ceil_div(h + (rows - 1) * overlap, rows))
    tw = min(w, _ceil_div(w + (cols - 1) * overlap, cols))
    return [(_start(r, rows, h, th), _start(c, cols, w, tw), th, tw) for r in range(rows) for c in range(cols)]


def _non_neg_int(value, name: str, field_name: str) -> int:
    if isinstance(value, bool):
        _error(f"collaboration {name}: {field_name} must be a non negative integer, got {value!r}")
    if isinstance(value, int) and value >= 0:
        return value
    if isinstance(value, str):
        text = value.strip()
        if text.isascii() and text.isdigit():   # like nerlTiles: no sign, no other digit characters
            return int(text)
    _error(f"collaboration {name}: {field_name} must be a non negative integer, got {value!r}")


def _pos_int(value, name: str, field_name: str) -> int:
    number = _non_neg_int(value, name, field_name)
    if number <= 0:
        _error(f"collaboration {name}: {field_name} must hold positive integers, got {value!r}")
    return number


def _dims(value, name: str, field_name: str) -> list:
    if value is None:
        _error(f"collaboration {name}: {field_name} is missing")
    if isinstance(value, str):
        parts = [p for p in value.lower().split("x") if p != ""]
        if not parts:
            _error(f"collaboration {name}: {field_name} must be like 1x28x28, got {value!r}")
        return [_pos_int(p, name, field_name) for p in parts]
    if isinstance(value, (list, tuple)) and value:
        return [_pos_int(p, name, field_name) for p in value]
    _error(f"collaboration {name}: {field_name} must be a string like 1x28x28 or a list, got {value!r}")


def _members_list(value) -> list:
    if isinstance(value, str):
        return [m.strip() for m in value.split(",") if m.strip()]
    if isinstance(value, (list, tuple)):
        return [str(m).strip() for m in value]
    return []


def parse(tiles_json, members, name: str = "") -> TilesSpec:
    """Parse and validate a "tiles" section for the given members (same rules as nerlTiles:parse/3)."""
    if not isinstance(tiles_json, dict):
        _error(f"collaboration {name}: tiles must be an object, got {tiles_json!r}")
    unknown = [k for k in tiles_json if k not in TILES_KEYS]
    if unknown:
        _error(f"collaboration {name}: unknown key(s) {unknown} in tiles (expected {list(TILES_KEYS)})")
    image = _dims(tiles_json.get("image"), name, "tiles.image")
    if len(image) == 2:
        image = [1] + image
    elif len(image) != 3:
        _error(f"collaboration {name}: tiles.image must be CxHxW or HxW, got {image}")
    grid = _dims(tiles_json.get("grid"), name, "tiles.grid")
    if len(grid) != 2:
        _error(f"collaboration {name}: tiles.grid must be RowsxCols, got {grid}")
    overlap = _non_neg_int(tiles_json.get("overlap", 0), name, "tiles.overlap")
    _c, h, w = image
    rows, cols = grid
    if rows > h or cols > w:
        _error(f"collaboration {name}: tiles.grid {rows}x{cols} has more tiles than image pixels {h}x{w}")
    if overlap and rows == 1 and cols == 1:
        _error(f"collaboration {name}: tiles.overlap needs more than one tile")
    rects = geometry(image, grid, overlap)
    num_tiles = rows * cols
    members = list(members)
    raw_assignment = tiles_json.get("assignment")
    if raw_assignment is None:
        if len(members) != num_tiles:
            _error(f"collaboration {name}: tiles.grid has {num_tiles} tiles but there are {len(members)} members; "
                   "list one member per tile (member i takes tile i) or give tiles.assignment")
        assignment = {m: i for i, m in enumerate(members)}
    elif isinstance(raw_assignment, dict):
        assignment = {}
        for member, index in raw_assignment.items():
            index = _non_neg_int(index, name, "tiles.assignment index")
            if index >= num_tiles:
                _error(f"collaboration {name}: tiles.assignment index {index} is out of range [0, {num_tiles - 1}]")
            assignment[str(member).strip()] = index
        not_members = sorted(m for m in assignment if m not in members)
        if not_members:
            _error(f"collaboration {name}: tiles.assignment names worker(s) {not_members} that are not members")
        missing = [m for m in members if m not in assignment]
        if missing:
            _error(f"collaboration {name}: tiles.assignment has no tile for member(s) {missing}")
    else:
        _error(f"collaboration {name}: tiles.assignment must be an object {{member: tile index}}, got {raw_assignment!r}")
    return TilesSpec(tuple(image), (rows, cols), overlap, rects, assignment)


def crop_rows(rows, spec: TilesSpec, member: str) -> np.ndarray:
    """The rows a member receives: every row [image | rest] cropped to [tile | rest] (CHW order kept)."""
    rows = np.asarray(rows)
    if rows.ndim == 1:
        rows = rows.reshape(1, -1)
    c, h, w = spec.image
    if rows.shape[1] < spec.image_size:
        raise ValueError(f"rows of {rows.shape[1]} values are shorter than the image ({spec.image_size} values)")
    y0, x0, th, tw = spec.rect_of(member)
    images = rows[:, :spec.image_size].reshape(-1, c, h, w)
    tiles = images[:, :, y0:y0 + th, x0:x0 + tw].reshape(rows.shape[0], -1)
    return np.concatenate([tiles, rows[:, spec.image_size:]], axis=1)


def coverage(spec: TilesSpec) -> np.ndarray:
    """(H, W) count of the tiles that hold every pixel (a tile assigned to several members counts once)."""
    _c, h, w = spec.image
    counts = np.zeros((h, w), dtype=int)
    for y0, x0, th, tw in spec.rects:
        counts[y0:y0 + th, x0:x0 + tw] += 1
    return counts


# --- distributed config validation ------------------------------------------------

def _load(json_or_path):
    if isinstance(json_or_path, dict):
        return json_or_path
    if isinstance(json_or_path, str) and os.path.isfile(json_or_path):
        with open(json_or_path, "r", encoding="utf-8") as handle:
            return json.load(handle)
    if isinstance(json_or_path, str):
        return json.loads(json_or_path)
    return {}


def _shape_list(value):
    if value is None:
        return None
    if isinstance(value, str):
        text = value.strip().strip("[]")
        parts = [p for p in text.replace("x", ",").split(",") if p.strip()]
        try:
            return [int(float(p)) for p in parts]
        except ValueError:
            return None
    if isinstance(value, (list, tuple)):
        try:
            return [int(v) for v in value]
        except (TypeError, ValueError):
            return None
    return None


def tiled_collaborations(dc_json) -> list:
    """[(collaboration name, TilesSpec, fuser)] of the tiled fusion collaborations (invalid ones skipped)."""
    result = []
    for collab in _load(dc_json).get("collaborations", []) or []:
        if not isinstance(collab, dict) or collab.get(KEY_TILES) is None:
            continue
        roles = collab.get("roles", {}) or {}
        try:
            spec = parse(collab[KEY_TILES], _members_list(roles.get("members", [])), str(collab.get("name", "")))
        except TilesConfigError:
            continue
        fuser = _members_list(roles.get("fuser", []))
        result.append((str(collab.get("name", "")), spec, fuser[0] if fuser else None))
    return result


def validate(dc_json) -> tuple:
    """
    (errors, warnings) of the "tiles" sections of a distributed config: the rules of nerlTiles:parse/3
    (errors) and the members' models against the tile (warnings: input_tensor_shape of torch / onnx
    members other than [batch, C, TH, TW] or C*TH*TW values per sample).
    """
    dc = _load(dc_json)
    errors, warnings = [], []
    worker_sha = {str(w.get("name")): str(w.get("model_sha", "")) for w in dc.get("workers", []) or [] if isinstance(w, dict)}
    models = dc.get("model_sha", {}) or {}
    for collab in dc.get("collaborations", []) or []:
        if not isinstance(collab, dict) or collab.get(KEY_TILES) is None:
            continue
        name = str(collab.get("name", ""))
        paradigm = str(collab.get("paradigm", "federated"))
        if paradigm != "fusion":
            errors.append(f"collaboration {name}: tiles are supported by the fusion paradigm only (paradigm is {paradigm})")
            continue
        members = _members_list((collab.get("roles", {}) or {}).get("members", []))
        try:
            spec = parse(collab[KEY_TILES], members, name)
        except TilesConfigError as error:
            errors.append(str(error))
            continue
        expected = spec.member_input_shape()
        for member in members:
            model = models.get(worker_sha.get(member, ""), {})
            params = model.get("train_params", {}) if isinstance(model, dict) else {}
            shape = _shape_list(params.get("input_tensor_shape")) if isinstance(params, dict) else None
            if not shape:
                continue
            per_sample = math.prod(shape[1:]) if len(shape) > 1 else 1
            if len(shape) == 4 and shape[1:] != expected:
                warnings.append(f"collaboration {name}: member {member} has input_tensor_shape {shape} but its tile is "
                                f"{'x'.join(map(str, expected))} (expected [batch, {', '.join(map(str, expected))}])")
            elif per_sample != spec.tile_size:
                warnings.append(f"collaboration {name}: member {member} takes {per_sample} values per sample "
                                f"(input_tensor_shape {shape}) but its tile has {spec.tile_size} "
                                f"({'x'.join(map(str, expected))})")
    return errors, warnings
