-define(ETS_KEYVAL_KEY_IDX, 2).
-define(ETS_KEYVAL_VAL_IDX, 2).
-define(TENSOR_DATA_IDX, 1).

%% Generic worker (workerGeneric) state record
%%   buffer / buffered  - events kept while the worker waits (NIF result or a
%%                        collaborative learning global model), replayed in order
%%   batchSize          - samples of the batch being trained (collaborative weighting)
%%   currentSource      - source of the batch handed to the backend
%%   degraded           - a batch timed out (no NIF result in workerBatchTimeoutMs): incoming
%%                        batches are dropped until the late result arrives
%%   timedOutBatch      - {SourceName, BatchID} of the batch that timed out | undefined
-record(workerGeneric_state, {myName , modelID , distributedBehaviorFunc , distributedWorkerData , currentBatchID , nextState , lastPhase, postBatchFunc, nifModule,
                              buffer = queue:new(), buffered = 0, batchSize = 1,
                              currentSource, degraded = false, timedOutBatch}).
-define(EMPTY_FUNC, fun() -> ok end).

%% What a worker does with batches that arrive while it waits
%% (GenWorkerEts keys, set by the distributed behaviour controller at init):
%%   block    - drop them (counted as dropped batches) - default, original behaviour
%%   buffer   - keep up to buffer_limit batches and train them afterwards
%%   continue - (collaborative learning) never stop training while a round is open
-define(WORKER_ETS_ON_WAIT_KEY, on_wait).
-define(WORKER_ETS_BUFFER_LIMIT_KEY, buffer_limit).
-define(WORKER_DEFAULT_ON_WAIT, block).
-define(WORKER_DEFAULT_BUFFER_LIMIT, 0).
-define(WORKER_TRAIN_PARAM_INIT_CHECKPOINT, "init_checkpoint"). % start the worker from saved weights (nerlCheckpoint)

%% Distributed behaviour controller hooks added for collaborative learning:
%%   fl         {GenWorkerEts, Msg}        -> ok | resume | fl_sync
%%   fl_timeout {GenWorkerEts, TimerMsg}   -> ok | resume | fl_sync
%% post_train / post_idle / end_stream may return fl_sync: the worker then waits
%% (state fl_sync) until the controller answers resume.
-define(WORKER_STATE_FL_SYNC, fl_sync).

%% Per batch NIF timeout (nerlnetSettings workerBatchTimeoutMs, 0 disables):
%% read once at init into the generic worker ETS. When no train / predict result
%% arrives in time the worker counts a timeout, enters degraded mode (incoming
%% batches are dropped - the backend is still busy with the old batch) and moves
%% on; the late result clears degraded mode.
-define(WORKER_ETS_BATCH_TIMEOUT_KEY, batch_timeout_ms).
-define(WORKER_SETTING_BATCH_TIMEOUT, workerBatchTimeoutMs).
-define(WORKER_DEFAULT_BATCH_TIMEOUT_MS, 120000).
-define(WORKER_BATCH_TIMEOUT_EVENT(Source, BatchID), {batch_timeout, Source, BatchID}).
%% worker statistics keys (created on first use, see workerGeneric:count/2)
-define(WORKER_STATS_NIF_TIMEOUTS, nif_timeouts).
-define(WORKER_STATS_LATE_NIF_RESULTS, late_nif_results).
-define(WORKER_STATS_BATCHES_DROPPED_DEGRADED, batches_dropped_degraded).
-define(WORKER_ROBUSTNESS_STATS, [?WORKER_STATS_NIF_TIMEOUTS, ?WORKER_STATS_LATE_NIF_RESULTS, ?WORKER_STATS_BATCHES_DROPPED_DEGRADED]).
