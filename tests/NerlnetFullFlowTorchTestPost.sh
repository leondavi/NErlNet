#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# NerlnetFullFlowTorchTestPost.sh - print the NerlnetApp log written during the libtorch full-flow
# test (experiment_flow_test.py redirects NerlnetRun.sh output there).
# -----------------------------------------------------------------------------

LOG_FILE="${NERLNET_RUN_LOG:-/tmp/nerlnet_run_log.txt}"
TAG="[NERLNET-FULL-FLOW-TORCH-POST]"

case "${1:-}" in
    -h|--help)
        echo "Usage: $0   - print $LOG_FILE (override with NERLNET_RUN_LOG)"
        exit 0 ;;
esac

if [ ! -f "$LOG_FILE" ]; then
    echo "$TAG Log file not found: $LOG_FILE" >&2
    echo "$TAG   it is created by the full-flow test when it starts NerlnetApp (not in --manual-start mode)" >&2
    exit 1
fi

echo "$TAG ===== NerlnetApp log: $LOG_FILE ($(wc -l < "$LOG_FILE" | tr -d ' ') lines) ====="
cat "$LOG_FILE"
echo "$TAG ===== end of log ====="
