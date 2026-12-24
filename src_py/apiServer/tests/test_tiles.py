################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""Image tiles of fusion collaborations (tiles.py, mirror of nerlTiles.erl)."""

import json
import os

import numpy as np
import pytest

import tiles

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", ".."))
GOLDEN = os.path.join(REPO, "src_erl", "NerlnetApp", "test", "data", "tiles", "geometry_golden.json")


def test_geometry_matches_erlang_golden_vectors():
    with open(GOLDEN, encoding="utf-8") as handle:
        cases = json.load(handle)["cases"]
    assert len(cases) > 50
    for case in cases:
        rects = tiles.geometry(tuple(case["image"]), tuple(case["grid"]), case["overlap"])
        assert [list(r) for r in rects] == case["rects"], case


@pytest.mark.parametrize("h,w,rows,cols,overlap", [(h, w, r, c, o) for h in (1, 7, 28, 31) for w in (3, 28)
                                                    for r in (1, 2, 3) for c in (1, 2, 4) for o in (0, 2)
                                                    if r <= h and c <= w])
def test_tiles_have_equal_size_and_cover_the_image(h, w, rows, cols, overlap):
    rects = tiles.geometry((1, h, w), (rows, cols), overlap)
    assert len({(th, tw) for _y, _x, th, tw in rects}) == 1
    covered = np.zeros((h, w), dtype=int)
    for y0, x0, th, tw in rects:
        assert 0 <= y0 and y0 + th <= h and 0 <= x0 and x0 + tw <= w
        covered[y0:y0 + th, x0:x0 + tw] += 1
    assert covered.min() >= 1


def test_parse_defaults_and_member_shape():
    spec = tiles.parse({"image": "1x28x28", "grid": "2x2"}, ["m1", "m2", "m3", "m4"], "t")
    assert spec.image == (1, 28, 28) and spec.tile == (14, 14) and spec.tile_size == 196
    assert spec.assignment == {"m1": 0, "m2": 1, "m3": 2, "m4": 3}
    assert spec.member_input_shape(50) == [50, 1, 14, 14]
    spec = tiles.parse({"image": [28, 28], "grid": ["1", 2], "overlap": "2", "assignment": {"a": 1, "b": "0"}}, ["a", "b"], "t")
    assert spec.rect_of("a") == (0, 13, 28, 15) and spec.rect_of("b") == (0, 0, 28, 15)


@pytest.mark.parametrize("section,members,message", [
    ({"image": "1x8x8", "grid": "2x2"}, ["a", "b"], "tiles.grid has 4 tiles but there are 2 members"),
    ({"grid": "1x1"}, ["a"], "tiles.image is missing"),
    ({"image": "1x8x8", "grid": "9x1"}, ["a"], "tiles.grid 9x1 has more tiles than image pixels 8x8"),
    ({"image": "1x8x8", "grid": "1x1", "stride": 2}, ["a"], "unknown key(s) ['stride']"),
    ({"image": "1x8x8", "grid": "2x2", "assignment": {"a": 4}}, ["a"], "tiles.assignment index 4 is out of range [0, 3]"),
    ({"image": "1x8x8", "grid": "2x2", "assignment": {"a": 0}}, ["a", "b"], "tiles.assignment has no tile for member(s) ['b']"),
    ({"image": "0x8", "grid": "1x1"}, ["a"], "tiles.image must hold positive integers"),
    ({"image": "1x8x8", "grid": "1x1", "overlap": 1}, ["a"], "tiles.overlap needs more than one tile"),
])
def test_parse_errors(section, members, message):
    with pytest.raises(tiles.TilesConfigError) as error:
        tiles.parse(section, members, "tl")
    assert message in str(error.value)


@pytest.mark.parametrize("overlap", ["+1", "-0", "", "\u00b2", "\u0661"])
def test_text_numbers_are_ascii_digits(overlap):
    """numbers given as text are plain ASCII digits, like nerlTiles (no sign, no other digit characters)"""
    with pytest.raises(tiles.TilesConfigError) as error:
        tiles.parse({"image": "1x8x8", "grid": "2x2", "overlap": overlap}, ["a", "b", "c", "d"], "tl")
    assert "tiles.overlap must be a non negative integer" in str(error.value)
    assert tiles.parse({"image": "1x8x8", "grid": "2x2", "overlap": " 1 "}, ["a", "b", "c", "d"], "tl").overlap == 1


def test_crop_rows_chw_with_labels():
    # 2 samples of a 2x4x6 CHW image followed by 3 labels
    images = np.arange(2 * 2 * 4 * 6, dtype=np.float32).reshape(2, 2, 4, 6)
    labels = np.array([[1, 0, 0], [0, 1, 0]], dtype=np.float32)
    rows = np.concatenate([images.reshape(2, -1), labels], axis=1)
    spec = tiles.parse({"image": "2x4x6", "grid": "2x3", "overlap": 1}, [f"t{i}" for i in range(6)], "t")
    for member in spec.assignment:
        y0, x0, th, tw = spec.rect_of(member)
        out = tiles.crop_rows(rows, spec, member)
        assert out.shape == (2, 2 * th * tw + 3)
        np.testing.assert_array_equal(out[:, :-3], images[:, :, y0:y0 + th, x0:x0 + tw].reshape(2, -1))
        np.testing.assert_array_equal(out[:, -3:], labels)
    with pytest.raises(ValueError):
        tiles.crop_rows(np.zeros((1, 10)), spec, "t0")


def test_crop_rows_matches_erlang_tile_layout():
    # same case as nerlTiles_tests:crop_tile_layout_test
    spec = tiles.parse({"image": "4x4", "grid": "2x2"}, ["a", "b", "c", "d"], "t")
    row = list(range(16)) + [7]
    assert tiles.crop_rows(row, spec, "b").tolist() == [[2, 3, 6, 7, 7]]
    assert tiles.crop_rows(row, spec, "d").tolist() == [[10, 11, 14, 15, 7]]


def _dc(collab, shape=(50, 1, 14, 14)):
    return {"workers": [{"name": n, "model_sha": "cnn"} for n in ("m1", "m2", "m3", "m4", "f")],
            "model_sha": {"cnn": {"infraType": "torch", "train_params": {"input_tensor_shape": list(shape)}}},
            "collaborations": [collab]}


def _collab(**tiles_section):
    return {"name": "tl", "paradigm": "fusion", "roles": {"members": ["m1", "m2", "m3", "m4"], "fuser": ["f"]},
            "strategy": {"name": "sum_prob"}, "tiles": tiles_section or {"image": "1x28x28", "grid": "2x2"}}


def test_validate_dc():
    assert tiles.validate(_dc(_collab())) == ([], [])
    errors, warnings = tiles.validate(_dc(_collab(), shape=(50, 1, 28, 28)))
    assert errors == [] and len(warnings) == 4 and "expected [batch, 1, 14, 14]" in warnings[0]
    errors, warnings = tiles.validate(_dc(_collab(), shape=(50, 100)))
    assert errors == [] and "takes 100 values per sample" in warnings[0]
    assert tiles.validate(_dc(_collab(), shape=(50, 196))) == ([], [])          # flat tile input
    errors, _ = tiles.validate(_dc(_collab(image="1x28x28", grid="3x3")))
    assert errors == ["collaboration tl: tiles.grid has 9 tiles but there are 4 members; list one member per tile "
                      "(member i takes tile i) or give tiles.assignment"]
    federated = {"name": "fl", "roles": {"server": "s", "clients": ["c"]}, "tiles": {"image": "8x8", "grid": "1x1"}}
    errors, _ = tiles.validate(_dc(federated))
    assert errors == ["collaboration fl: tiles are supported by the fusion paradigm only (paradigm is federated)"]
    # configurations without tiles are untouched
    assert tiles.validate({"workers": [], "collaborations": [{"name": "v", "paradigm": "fusion"}]}) == ([], [])
    assert tiles.tiled_collaborations(_dc(_collab()))[0][0] == "tl"


def test_apiserver_validate_jsons_reports_tiles_errors():
    from apiServer import ApiServer
    dc = _dc(_collab(image="1x28x28", grid="3x3"))
    report = ApiServer.validate_jsons(dc, {"connectionsMap": {}}, log=False)
    assert any("tiles.grid has 9 tiles" in e for e in report["errors"])
