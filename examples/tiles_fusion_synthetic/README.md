# Image tiles with prediction fusion

1 source, 2 clients, 4 tile members and 1 fuser (libtorch) on synthetic 1x16x16 images.
See [docs/ImageTiles.md](../../docs/ImageTiles.md) for the `tiles` section and the geometry.

* **Data** - `make_dataset.py` writes 6000 images whose class (0-3) is the quadrant that holds a
  bright 4x4 blob, on gaussian noise; rows are 256 pixels (CHW order) + 4 one-hot labels.
* **Tiles** - the `quadrantTiles` fusion collaboration cuts every image in a 2x2 grid of 8x8
  tiles; `tile_i` takes tile `i` (row-major). The source sends each member only its tile.
* **Model** - one small CNN shared by all workers: `input_tensor_shape [50, 1, 8, 8]`,
  `log_softmax` output trained with `nll`. The fuser holds the same model and never trains.
* **Fusion** - `sum_prob`: the fuser averages the members' log probabilities per batch.

A member only sees its own quadrant, so alone it is right for about half of the samples (its
own class, or a guess among the three others); the fused prediction sees the whole image:

| worker | accuracy |
|---|---|
| tile_0 .. tile_3 | 0.48 - 0.51 |
| fuser | 1.00 |

| File | Purpose |
|------|---------|
| `dc_tiles_fusion_s1_w5.json` | distributed config (device `127.0.0.1`, ports 28510-28515) |
| `conn_tiles_fusion_s1_w5.json` | connections map |
| `exp_tiles_fusion_s1_w5.json` | experiment flow: 100 training batches, 20 prediction batches |
| `make_dataset.py` | dataset generator (default output `$NERLNET_DATA_DIR/tiles_fusion_synthetic/`) |
| `run_tiles_fusion.py` | runs the experiment on a running node and checks it (`--check`) |

Run (libtorch build, `nerlnet build --infra torch` or `all`):

```bash
./NerlnetRun.sh daemon start --device-ip 127.0.0.1
python3 examples/tiles_fusion_synthetic/run_tiles_fusion.py --check
./NerlnetRun.sh daemon stop
```

`--check` fails unless every member and the fuser predicted every batch, the fuser's prediction
of every batch equals the mean of the members' predictions, and the fuser classifies at least
90% of the samples and beats the best member.
