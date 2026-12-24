################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Runs the tiles example on a running Nerlnet node and checks it end to end.

    ./NerlnetRun.sh daemon start --device-ip 127.0.0.1      # the node of this device
    python3 examples/tiles_fusion_synthetic/run_tiles_fusion.py --check
    ./NerlnetRun.sh daemon stop

Steps: generates the dataset (make_dataset.py) when it is missing, trains the four tile
members (the source sends each of them its 8x8 tile of every 16x16 image), predicts, and
reports the accuracy (share of correctly classified samples) of every member and of the fuser.

--check (exit status 1 on failure) verifies that
  * every member and the fuser predicted every batch of the prediction phase,
  * the fuser's prediction of every batch equals the mean of the members' predictions
    of that batch (sum_prob), recomputed here from what the members reported,
  * the fuser classifies at least --min-fused-accuracy of the samples and beats the best member.
"""

import argparse
import json
import os
import subprocess
import sys

import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, "..", ".."))
MEMBERS = ["tile_0", "tile_1", "tile_2", "tile_3"]
FUSER = "fuser"


def accuracy_of(matrices: dict, worker: str) -> float:
    """share of correctly classified samples: sum of TP over the classes / samples (single label)"""
    tp = sum(int(m[1][1]) for (w, _c), m in matrices.items() if w == worker)
    positives = sum(int(m[1][0]) + int(m[1][1]) for (w, _c), m in matrices.items() if w == worker)
    return tp / positives if positives else float("nan")


def batches_of(phase, worker: str) -> dict:
    for worker_db in phase.get_nerl_model_db().get_workers_model_db_list():
        if worker_db.get_worker_name() == worker:
            return {(s, int(b)): np.asarray(db.get_tensor_data(), dtype=float) for (s, b), db in worker_db.batches_dict.items()}
    return {}


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--csv", default=None, help="dataset csv (default: generated into $NERLNET_DATA_DIR)")
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--min-fused-accuracy", type=float, default=0.9)
    parser.add_argument("--out", default=None, help="write the results json here")
    args = parser.parse_args()

    sys.path.insert(0, os.path.join(REPO, "src_py", "apiServer"))
    os.chdir(os.path.join(REPO, "src_py", "apiServer"))
    import nerl_paths
    from apiServer import ApiServer

    csv_path = args.csv or os.path.join(nerl_paths.data_dir(), "tiles_fusion_synthetic", "tiles_quadrants_1x16x16.csv")
    if not os.path.isfile(csv_path):
        subprocess.run([sys.executable, os.path.join(HERE, "make_dataset.py"), "--out", csv_path], check=True)

    name = "tiles_fusion"
    api = ApiServer()
    api.initialization(name, os.path.join(HERE, "dc_tiles_fusion_s1_w5.json"), os.path.join(HERE, "conn_tiles_fusion_s1_w5.json"),
                       os.path.join(HERE, "exp_tiles_fusion_s1_w5.json"), csv_path)
    api.send_jsons_to_devices()
    api.run_current_experiment_phase()                       # training
    train_stats = api.get_experiment_flow(name).generate_stats()
    loss = train_stats.get_loss_ts()
    api.next_experiment_phase()
    api.run_current_experiment_phase()                       # prediction
    flow = api.get_experiment_flow(name)
    phase = flow.get_current_experiment_phase()
    stats = flow.generate_stats()
    _, matrices = stats.get_confusion_matrices()

    accuracy = {w: accuracy_of(matrices, w) for w in MEMBERS + [FUSER]}
    member_batches = {m: batches_of(phase, m) for m in MEMBERS}
    fused_batches = batches_of(phase, FUSER)
    max_error = 0.0
    for key, fused in fused_batches.items():
        preds = [member_batches[m][key] for m in MEMBERS if key in member_batches[m]]
        if len(preds) == len(MEMBERS):
            max_error = max(max_error, float(np.max(np.abs(np.mean(preds, axis=0) - fused))))
    result = {"accuracy": accuracy,
              "batches": {w: len(b) for w, b in list(member_batches.items()) + [(FUSER, fused_batches)]},
              "fused_vs_mean_of_members_max_abs_error": max_error,
              "last_train_loss": {w: float(loss[w].dropna().iloc[-1]) for w in loss.columns if loss[w].notna().any()}}
    print(json.dumps(result, indent=2))
    if args.out:
        with open(args.out, "w", encoding="utf-8") as handle:
            json.dump(result, handle, indent=2)

    if args.check:
        failures = []
        expected_batches = 20
        for worker, count in result["batches"].items():
            if count != expected_batches:
                failures.append(f"{worker} predicted {count} batches instead of {expected_batches}")
        if max_error > 1e-4:
            failures.append(f"the fused predictions differ from the mean of the members' predictions by {max_error}")
        if not accuracy[FUSER] >= args.min_fused_accuracy:
            failures.append(f"fused accuracy {accuracy[FUSER]:.3f} < {args.min_fused_accuracy}")
        if not accuracy[FUSER] > max(accuracy[m] for m in MEMBERS):
            failures.append("the fuser does not beat the best member")
        for failure in failures:
            print(f"CHECK FAILED: {failure}")
        print("CHECK PASSED" if not failures else "CHECK FAILED")
        sys.stdout.flush()
        os._exit(1 if failures else 0)
    sys.stdout.flush()
    os._exit(0)  # the apiServer receiver thread keeps the interpreter alive


if __name__ == "__main__":
    main()
