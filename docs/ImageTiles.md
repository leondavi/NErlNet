# Images and tiles in Nerlnet

This guide covers how images enter Nerlnet, how they reach convolutional models, and how one
image can be split into **tiles** that several edge workers learn from together.

* [Image input](#image-input)
* [Tiles: one image, several workers](#tiles-one-image-several-workers)
* [The `tiles` section](#the-tiles-section)
* [Results](#results)
* [Example](#example)
* [Legacy `distributedSystemType` 7 (tiles)](#legacy-distributedsystemtype-7-tiles)
* [Design notes and limitations](#design-notes-and-limitations)

---

## Image input

A Nerlnet batch is a matrix with one sample per row (a NerlTensor of dims
`{samples, values per sample, 1}`). An image sample is a row of **C·H·W pixels in CHW
(planar, row-major) order**, followed by its labels when training:

```
row = [ c0: y0 x0..xW-1, y1 ..., yH-1 | c1: ... | ... | label_0 ... label_L-1 ]
```

The worker reshapes every row to its model's input before the forward pass, with the train
param `input_tensor_shape` (batch first). A 1x28x28 CNN takes `"input_tensor_shape": [50, 1, 28, 28]`
and `"labels_shape": [50, 10]`; both libtorch and ONNX Runtime workers split each row into
`[inputs | labels]` and reshape the inputs to `[batch, C, H, W]` (NCHW).

Where images come from:

| Source | Layout | Notes |
|---|---|---|
| CSV (`type` `"0"`) | as stored in the CSV | flatten images in CHW order (`image.reshape(-1)` of a `(C, H, W)` array); `numOfFeatures` = C·H·W |
| camera driver (`driver=camera`) | CHW by default (`layout=chw`), `layout=hwc` for interleaved | `gray=1` for one channel, `normalize=1` scales to [0, 1] |
| Python adapter `python3 -m nerlSensors camera` | CHW | same order as the camera driver |
| synthetic driver `pattern=image` | **HWC** with `shape=HxWxC` | a moving-gradient camera stand-in; for a C > 1 CNN declare `shape=HxWxC` and expect interleaved channels |
| any program (`tcp`/`udp`/`push`, NRLS frames) | what the producer sends | send CHW to feed NCHW models directly |

## Tiles: one image, several workers

A tiled **fusion** collaboration cuts every image into a grid of tiles. Each member worker
learns from one tile, so a member is a small model on a small input (a weak edge device can
run it), and the source sends each member only its part of the image. At prediction time the
fuser combines the members' predictions of the same batch (soft voting or majority, see
[fusion](DistributedLearning.md#paradigms)) and reports the fused prediction as its own: the
fused prediction sees the whole image.

```
            ┌── tile 0 ──▶ member tile_0 ──┐
 image ──▶ source ── tile 1 ──▶ member tile_1 ──┤ predictions of batch b ──▶ fuser ──▶ fused prediction
            ├── tile 2 ──▶ member tile_2 ──┤
            └── tile 3 ──▶ member tile_3 ──┘
```

The source cuts the tiles (`sourceSendingPolicies`), for every policy and for CSV as well as
live (sensor / camera) sources, so every member receives `{samples, C·TH·TW + labels, 1}`
batches. Workers outside the collaboration receive the whole batch.

## The `tiles` section

`tiles` is an optional key of a `fusion` collaboration in the distributed config:

```json
"collaborations": [{
  "name": "quadrantTiles",
  "paradigm": "fusion",
  "roles": { "members": ["tile_0", "tile_1", "tile_2", "tile_3"], "fuser": ["fuser"] },
  "strategy": { "name": "sum_prob" },
  "tiles": { "image": "1x16x16", "grid": "2x2", "overlap": 0 }
}]
```

| Field | Values | Meaning |
|---|---|---|
| `image` | `"CxHxW"`, `"HxW"` (C = 1) or a list | Size of one sample's image; the first C·H·W values of every row. |
| `grid` | `"RowsxCols"` or a list | Number of tile rows and columns. |
| `overlap` | integer ≥ 0, default 0 | Pixels shared by neighbouring tiles (context across tile borders). |
| `assignment` | `{member: tile index}`, optional | Which tile each member takes. Default: member *i* of `roles.members` takes tile *i*. Several members may share a tile (redundancy). |

**Geometry.** All tiles have the same size, so all members can share one model:
`TH = ceil((H + (Rows − 1)·overlap) / Rows)` (TW likewise), and the tiles are spread evenly
over the image — tile row *r* starts at `round_half_up(r·(H − TH) / (Rows − 1))` — so together
they cover every pixel. Tiles are numbered row-major (`index = r·Cols + c`). Examples:
a 28x28 image in a 2x2 grid gives four 14x14 tiles; in 3 rows, three 10x28 strips starting at
rows 0, 9 and 18; a 16x16 image in a 2x2 grid with `overlap: 2` gives four 9x9 tiles starting
at 0 and 7. A tile keeps the CHW order: `[C x TH x TW tile | labels]`, so a member model takes
`"input_tensor_shape": [batch, C, TH, TW]`.

**Validation** (the main server on every device, and the apiServer before deploy —
`tiles.validate` in `src_py/apiServer/tiles.py`): unknown keys, non-positive sizes, a grid
larger than the image, an overlap without several tiles, a members count that differs from the
number of tiles (without `assignment`), assignment indices out of range or naming non-members,
and `tiles` in a paradigm other than `fusion` are errors. A member whose `input_tensor_shape`
does not match its tile is a warning.

## Results

The fuser is reported like any other worker: `Stats.get_confusion_matrices()`,
`get_accuracy_per_worker()`, `get_model_performence_stats()` and NerlWorld list the members
(each on its own tile) and the fuser (the fused prediction) side by side.

With `sum_prob` the fuser averages the members' outputs element-wise. Members that end with
`log_softmax` (trained with `nll`) output log probabilities: their mean is a product of
experts (the class every tile finds plausible wins). Members that output probabilities give
classic soft voting. `majority` votes the per-sample arg max of the members.

## Example

[`examples/tiles_fusion_synthetic`](../examples/tiles_fusion_synthetic/README.md): 1x16x16
images whose class is the quadrant of a bright blob, cut in a 2x2 grid. Each member classifies
about half of the samples (a tile only shows its own quadrant), the fuser all of them:

| worker | tile | accuracy |
|---|---|---|
| tile_0 | rows 0-7, cols 0-7 | 0.505 |
| tile_1 | rows 0-7, cols 8-15 | 0.481 |
| tile_2 | rows 8-15, cols 0-7 | 0.487 |
| tile_3 | rows 8-15, cols 8-15 | 0.481 |
| fuser | whole image (fused) | 1.000 |

(one run on one device, 5000 training and 1000 prediction samples).

## Legacy `distributedSystemType` 7 (tiles)

Older configurations set `distributedSystemType: "7"` and `distributedSystemToken` on the
models of the workers that share an image. They keep working unchanged: the dataset is tiled
offline (one source per tile, e.g. the 9x28 MNIST strips of `examples/tiles3_mnist_example`),
the workers are plain workers grouped by token, and the apiServer combines their predictions
offline with `experiment_flow.generate_stats_tiles()`:

* `StatsTiles.get_confusion_matrices_tiles()` — hard voting: per class (one vs rest) a sample
  is predicted as the class when a strict majority of the token's workers voted for it.
* `StatsTiles.get_confusion_matrices_tiles_new()` — soft voting: the arg max of the summed predictions.

A sample is identified by (token, stream, batch id, row): the tiles of an image come from
different sources with the same batch id. The stream of a source is the part after the first
`_` when every source follows the legacy naming `s<tile>_<stream>` (`s1_0`, `s2_0`, `s3_0` are
the three tiles of stream 0); otherwise all the sources of a token are one stream, and
`source_groups={source: stream}` sets it explicitly. To move a legacy configuration to the
runtime path, declare a tiled fusion collaboration (one source with whole images, a fuser
worker) instead of the offline tiled dataset.

## Design notes and limitations

* Tiles are cut by the source from rows that hold the whole image; a source whose rows are
  shorter than C·H·W does not send the batch to the member and logs the error (counted as a
  batch issue of the source).
* NerlTensors have three dims, so image batches stay matrices (`{samples, values, 1}`) on the
  wire; the image shape lives in the models' `input_tensor_shape` and in `tiles.image`.
* One image size per collaboration; tiles are rectangular and equal sized.
* The fuser holds a model (the same `model_sha` as the members is fine) but never trains.
* Multi-label (multi-hot) targets are scored as single label (arg max).
