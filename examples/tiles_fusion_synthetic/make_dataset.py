################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Synthetic image dataset of the tiles example: 1x16x16 grayscale images, 4 classes.

The image of class k holds a bright 4x4 blob somewhere inside quadrant k (0 = top left,
1 = top right, 2 = bottom left, 3 = bottom right) on gaussian noise. Cut in 2x2 tiles, the
member that holds tile k sees the blob of class k only: alone it cannot tell the other three
classes apart (about 50% accuracy), the fusion of the four tiles sees the whole image.

Rows: 256 pixels in CHW (row-major) order followed by 4 one-hot labels, with a header row.

    python3 make_dataset.py [--out <csv>] [--samples 6000] [--seed 7] [--noise 0.35]
"""

import argparse
import os

import numpy as np

SIZE, CLASSES, BLOB = 16, 4, 4
HALF = SIZE // 2


def make(samples: int, seed: int, noise: float):
    rng = np.random.default_rng(seed)
    labels = rng.integers(0, CLASSES, size=samples)
    images = rng.normal(0.0, noise, size=(samples, SIZE, SIZE))
    for i, k in enumerate(labels):
        qy, qx = divmod(int(k), 2)
        y = qy * HALF + rng.integers(0, HALF - BLOB + 1)
        x = qx * HALF + rng.integers(0, HALF - BLOB + 1)
        images[i, y:y + BLOB, x:x + BLOB] += rng.uniform(0.8, 1.2)
    return images.reshape(samples, -1).astype(np.float32), np.eye(CLASSES, dtype=np.int64)[labels]


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    data_dir = os.environ.get("NERLNET_DATA_DIR", os.path.join(os.path.expanduser("~"), ".cache", "nerlnet", "data"))
    parser.add_argument("--out", default=os.path.join(data_dir, "tiles_fusion_synthetic", "tiles_quadrants_1x16x16.csv"))
    parser.add_argument("--samples", type=int, default=6000)
    parser.add_argument("--seed", type=int, default=7)
    parser.add_argument("--noise", type=float, default=0.35)
    args = parser.parse_args()
    pixels, labels = make(args.samples, args.seed, args.noise)
    os.makedirs(os.path.dirname(os.path.abspath(args.out)), exist_ok=True)
    header = ",".join([f"p{i}" for i in range(SIZE * SIZE)] + [f"q{k}" for k in range(CLASSES)])
    with open(args.out, "w", encoding="utf-8") as handle:
        handle.write(header + "\n")
        for row, label in zip(pixels, labels):
            handle.write(",".join(f"{v:.4f}" for v in row) + "," + ",".join(str(int(v)) for v in label) + "\n")
    print(args.out)


if __name__ == "__main__":
    main()
