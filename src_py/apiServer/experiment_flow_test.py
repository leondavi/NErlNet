################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Full-flow test: runs the experiment (training + prediction) on a local Nerlnet node
and compares the results with a baseline (see experiment_baseline.py).
Run from the checkout: python3 src_py/apiServer/experiment_flow_test.py

Environment:
  NERLNET_TEST_MANAGED=1          the node is started / stopped by the caller (tests/*.sh):
                                  no NerlnetRun.sh start or stop, no boot wait
                                  (NERLNET_MANUAL_START=1 is the older name)
  NERLNET_TEST_DC / _CONN / _EXP  dc, connection map and experiment files to use
                                  (all three; default: the first files of the JSON directories)
  TEST_BASELINE_LOSS_MIN          baseline min loss per worker (json)
  TEST_BASELINE_MODEL_STATS       baseline model performance (csv); baseline_meta.json next to it
                                  holds the tolerances (defaults when absent)
  NERLNET_TEST_RECORD_BASELINE    output directory: record this run there and re-aggregate the
                                  baseline files + baseline_meta.json over all recorded runs
                                  (no comparison)
  NERLNET_TEST_DATASET_IDX        HuggingFace dataset index to download (default 2)
  NERLNET_RUNNING_TIMEOUT_SEC     timeout of NerlnetRun.sh start/stop when not managed (default 120)
"""

import os
import shlex
import socket
import sys
import time

from apiServer import *
from runCommand import RunCommand
from logger import *
import nerl_paths
import nerl_user_config
import experiment_baseline

TEST_DATASET_IDX_DEFAULT = 2
NERLNET_BOOT_TIMEOUT_SEC = 60 # unmanaged mode: wait for the main server port at most this long
NERLNET_RUNNING_TIMEOUT_SEC_DEFAULT = 120
EXPERIMENT_NAME = "test_exp"


def print_test(in_str : str , enable = True):
    PREFIX = "[NERLNET-TEST] "
    if enable:
        LOG_INFO(f"{PREFIX} {in_str}")


def env_flag(name: str) -> bool:
    return os.getenv(name, '0').strip().lower() in ('1', 'true', 'yes', 'on')


def wait_for_port(host: str, port: int, timeout_s: float) -> bool:
    deadline = time.monotonic() + timeout_s
    while time.monotonic() < deadline:
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as sock:
            sock.settimeout(1)
            if sock.connect_ex((host, port)) == 0:
                return True
        time.sleep(1)
    return False


def explicit_jsons():
    """(dc, conn, exp) of NERLNET_TEST_DC/_CONN/_EXP, or None when none is set."""
    paths = [os.getenv(name, '').strip() for name in ('NERLNET_TEST_DC', 'NERLNET_TEST_CONN', 'NERLNET_TEST_EXP')]
    if not any(paths):
        return None
    if not all(paths):
        raise SystemExit("NERLNET_TEST_DC, NERLNET_TEST_CONN and NERLNET_TEST_EXP must be set together")
    for path in paths:
        if not os.path.isfile(path):
            raise SystemExit(f"test input file not found: {path}")
    return tuple(os.path.abspath(path) for path in paths)


def start_nerlnet(nerlnet_path: str):
    run_log = os.getenv('NERLNET_TEST_RUN_LOG') or os.path.join(nerl_paths.ensure_runtime_subdir(nerl_paths.LOGS_SUBDIR), "nerlnet_run_log.txt")
    print_test(f"NerlnetApp start (log: {run_log})")
    command = RunCommand(f"./NerlnetRun.sh --run-mode release > {shlex.quote(run_log)} 2>&1", nerlnet_path)
    if not wait_for_port("127.0.0.1", JSON_INIT_HANDLER_ERL_PORT, NERLNET_BOOT_TIMEOUT_SEC):
        LOG_WARNING(f"port {JSON_INIT_HANDLER_ERL_PORT} is not listening after {NERLNET_BOOT_TIMEOUT_SEC} s - continuing")
    return command


def stop_nerlnet(nerlnet_path: str, nerlnet_run_cmd, timeout_sec: int):
    print_test("Stopping NerlnetApp")
    nerlnet_stop_cmd = RunCommand("./NerlnetRun.sh --run-mode stop", nerlnet_path)
    stdout, stderr, rc = nerlnet_run_cmd.sync(timeout_sec)
    print_test(f'rc: {rc}')
    if stderr:
        LOG_ERROR(stderr)
    else:
        print_test(stdout)
    stdout, stderr, rc = nerlnet_stop_cmd.sync(timeout_sec)
    print_test(f'rc stop: {rc}')
    if stderr:
        LOG_ERROR(stderr)
    else:
        print_test(stdout, False)


def log_phase_stats(title: str, stats):
    LOG_INFO(f"Communication stats {title}:")
    LOG_INFO(f"main server: {stats.get_communication_stats_main_server()} "
             f"workers: {stats.get_communication_stats_workers()} "
             f"sources: {stats.get_communication_stats_sources()} "
             f"clients: {stats.get_communication_stats_clients()} "
             f"routers: {stats.get_communication_stats_routers()}")
    LOG_INFO("Actual Frequencies:")
    LOG_INFO(f"{stats.get_actual_frequencies_of_sources()}")


def run_experiment(api_server_instance, jsons):
    api_server_instance.download_dataset(int(os.getenv('NERLNET_TEST_DATASET_IDX') or TEST_DATASET_IDX_DEFAULT))
    if jsons is None:
        api_server_instance.setJsons(0, 0, 0)
        jsons = api_server_instance.getUserJsons()
    dc_json, connmap_json, exp_flow_json = jsons
    print_test(f"dc: {dc_json} conn: {connmap_json} exp: {exp_flow_json}")
    api_server_instance.initialization(EXPERIMENT_NAME, dc_json, connmap_json, exp_flow_json)
    api_server_instance.send_jsons_to_devices()

    assert api_server_instance.experiment_phase_is_valid(), "No experiment phase found"
    api_server_instance.run_current_experiment_phase() # blocking until phase is completed
    stats_train = api_server_instance.get_experiment_flow(EXPERIMENT_NAME).generate_stats()
    perf_stats_train = stats_train.get_performance_stats_clients()
    api_server_instance.next_experiment_phase()
    assert api_server_instance.next_expertiment_phase_exist, "No next experiment phase found"
    api_server_instance.run_current_experiment_phase() # blocking until phase is completed
    stats_predict = api_server_instance.get_experiment_flow(EXPERIMENT_NAME).generate_stats()
    perf_stats_predict = stats_predict.get_performance_stats_clients()
    print_test("Experiment phases completed")
    return dc_json, stats_train, perf_stats_train, stats_predict, perf_stats_predict


def main() -> int:
    nerlnet_path = nerl_user_config.nerlnet_repo_dir()
    managed = env_flag('NERLNET_TEST_MANAGED') or env_flag('NERLNET_MANUAL_START')
    timeout_sec = int(os.getenv('NERLNET_RUNNING_TIMEOUT_SEC') or NERLNET_RUNNING_TIMEOUT_SEC_DEFAULT)
    record_dir = os.getenv('NERLNET_TEST_RECORD_BASELINE', '').strip()
    baseline_loss_path = os.getenv('TEST_BASELINE_LOSS_MIN', '').strip()
    baseline_perf_path = os.getenv('TEST_BASELINE_MODEL_STATS', '').strip()
    jsons = explicit_jsons()

    print_test(f"Nerlnet checkout: {nerlnet_path}")
    print_test(f"Runtime directory: {nerl_paths.runtime_dir()}")
    print_test(f"Managed mode: {managed}")

    nerlnet_run_cmd = None
    if managed:
        print_test("Managed mode - the node is started and stopped by the caller")
    else:
        nerlnet_run_cmd = start_nerlnet(nerlnet_path)

    api_server_instance = ApiServer()
    try:
        dc_json, stats_train, perf_stats_train, stats_predict, perf_stats_predict = run_experiment(api_server_instance, jsons)
    finally:
        if nerlnet_run_cmd is not None:
            stop_nerlnet(nerlnet_path, nerlnet_run_cmd, timeout_sec)

    log_phase_stats("training", stats_train)
    log_phase_stats("prediction", stats_predict)
    missed_batches = stats_predict.get_missed_batches()
    if missed_batches:
        LOG_INFO("Missed Batches prediction:")
        LOG_INFO(missed_batches)

    loss_min_dict = stats_train.get_min_loss(saveToFile=True)
    LOG_INFO(loss_min_dict)
    _ , confusion_matrix_worker_dict = stats_predict.get_confusion_matrices()
    performance_stats = stats_predict.get_model_performence_stats(confusion_matrix_worker_dict, saveToFile=True) # pandas DataFrame

    print("Performance stats training:")
    print(pretty_dict(perf_stats_train))
    print("Performance stats prediction:")
    print(pretty_dict(perf_stats_predict))

    if record_dir:
        run_dir = experiment_baseline.record_run(record_dir, loss_min_dict, performance_stats)
        loss_file = os.path.basename(baseline_loss_path) if baseline_loss_path else experiment_baseline.DEFAULT_LOSS_FILE_NAME
        perf_file = os.path.basename(baseline_perf_path) if baseline_perf_path else experiment_baseline.DEFAULT_PERF_FILE_NAME
        tolerances = None
        if baseline_perf_path and os.path.isfile(os.path.join(os.path.dirname(baseline_perf_path), experiment_baseline.BASELINE_META_FILE_NAME)):
            tolerances = experiment_baseline.load_baseline_meta(os.path.dirname(baseline_perf_path))["tolerances"] # keep tuned tolerances
        meta = experiment_baseline.write_baseline(record_dir, loss_file, perf_file,
                                                  experiment_baseline.collect_environment_metadata(nerlnet_path, dc_json), tolerances)
        print_test(f"Recorded run {run_dir}; baseline over {meta['runs']} run(s) written to {record_dir}")
        return 0

    if not baseline_loss_path or not baseline_perf_path:
        LOG_ERROR("TEST_BASELINE_LOSS_MIN and TEST_BASELINE_MODEL_STATS must name the baseline files")
        return 1
    failures = experiment_baseline.compare_with_baseline(loss_min_dict, performance_stats, baseline_loss_path, baseline_perf_path)
    for failure in failures:
        LOG_ERROR(f"Anomaly failure detected: {failure}")
    if failures:
        return 1
    print_test("Results are within the baseline tolerances")
    return 0


if __name__ == "__main__":
    sys.exit(main())
