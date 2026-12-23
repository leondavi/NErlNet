#!/usr/bin/env python3
################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Synthetic dataset of the single-machine example: three Gaussian blobs in five
dimensions (a 3-class classification problem that a small MLP learns in a few
seconds).

Each CSV row is  f0,f1,f2,f3,f4,class_0,class_1,class_2  - five features and a
one-hot label (no header row; the label names are headersNames in the exp files).
The rows are shuffled, so every contiguous row range holds all three classes.
Deterministic: the same seed always writes the same file (standard library only).

    python3 examples/local_single_machine/generate_dataset.py              # writes data/local_blobs_5f_3c.csv
    python3 examples/local_single_machine/generate_dataset.py --pin-paths  # + absolute csvFilePath in the exp files

--pin-paths rewrites csvFilePath of the example's exp_*.json files (committed with
paths relative to their folder) to the absolute
path of the CSV - useful when you drive the ApiServer from your own script without
passing csv_path (the notebook and NerlWorld already resolve the path themselves).
"""

import argparse
import glob
import json
import os
import random

EXAMPLE_DIR = os.path.dirname(os.path.abspath(__file__))
DEFAULT_OUTPUT = os.path.join(EXAMPLE_DIR, "data", "local_blobs_5f_3c.csv")

NUM_OF_FEATURES = 5
# class centers (std 1 around each) - close enough to overlap a little, so the
# accuracy is high but not trivially 100%
CENTERS = [
    [0.0, 0.0, 0.0, 1.0, -0.5],
    [3.4, 0.0, 0.5, 0.0, 0.0],
    [1.7, 3.0, -0.5, 0.0, 0.5],
]
FEATURE_SCALES = [1.0, 1.0, 1.5, 0.8, 1.2]  # per-feature standard deviation


def generate_rows(num_of_rows: int, seed: int) -> list:
    rng = random.Random(seed)
    num_of_classes = len(CENTERS)
    rows = []
    for idx in range(num_of_rows):
        label = idx % num_of_classes  # balanced classes
        features = [rng.gauss(center, scale) for center, scale in zip(CENTERS[label], FEATURE_SCALES)]
        one_hot = [1 if c == label else 0 for c in range(num_of_classes)]
        rows.append((features, one_hot))
    rng.shuffle(rows)
    return rows


def write_csv(path: str, rows: list):
    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    with open(path, "w", newline="\n") as handle:
        for features, one_hot in rows:
            handle.write(",".join(f"{value:.4f}" for value in features) + "," + ",".join(str(v) for v in one_hot) + "\n")


def pin_exp_paths(csv_path: str) -> list:
    """Write the absolute csv_path into csvFilePath of the example's exp_*.json files (fedavg/ included)."""
    changed = []
    for exp_path in sorted(glob.glob(os.path.join(EXAMPLE_DIR, "**", "exp_*.json"), recursive=True)):
        with open(exp_path) as handle:
            exp = json.load(handle)
        if exp.get("csvFilePath") != csv_path:
            exp["csvFilePath"] = csv_path
            with open(exp_path, "w") as handle:
                json.dump(exp, handle, indent=4)
                handle.write("\n")
            changed.append(exp_path)
    return changed


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--rows", type=int, default=12000, help="number of samples (default 12000)")
    parser.add_argument("--seed", type=int, default=2026, help="random seed (default 2026)")
    parser.add_argument("--output", default=DEFAULT_OUTPUT, help=f"CSV file (default {DEFAULT_OUTPUT})")
    parser.add_argument("--pin-paths", action="store_true", help="write the absolute CSV path into the example's exp_*.json files")
    args = parser.parse_args()

    rows = generate_rows(args.rows, args.seed)
    write_csv(args.output, rows)
    print(f"wrote {len(rows)} samples ({NUM_OF_FEATURES} features + {len(CENTERS)} one-hot labels) to {args.output}")
    if args.pin_paths:
        for exp_path in pin_exp_paths(os.path.abspath(args.output)):
            print(f"csvFilePath -> {os.path.abspath(args.output)} in {exp_path}")


if __name__ == "__main__":
    main()
