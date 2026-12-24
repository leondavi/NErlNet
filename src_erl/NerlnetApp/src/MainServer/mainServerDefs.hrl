-ifndef(MAIN_SERVER_DEFS_HRL).
-define(MAIN_SERVER_DEFS_HRL, true).

-define(API_SERVER_ACTION_ACK, "ackPy").

%% getStatistics: the report is sent when every entity answered, or at this
%% deadline with the entities that answered (the apiServer waits 120 s)
-define(STATS_COLLECT_TIMEOUT_MS, 15000).

-define(PHASE_RES_VALUES_IN_KEY_SEPARATOR, "#").
-define(PHASE_RES_WORKER_NAME_SEPERATOR, "#").
-define(PHASE_RES_VALUES_SEPERATOR, "|").
-define(PHASE_RES_DATA_SEPARATOR, "?").

%% ---------------------------------------------------------------------------
%% Main server -> apiServer protocol v2 (mainApiNotifier)
%% Acks and phase results are POSTed directly to the apiServer, in FIFO order.
%% ---------------------------------------------------------------------------
-define(API_SERVER_ACTION_PHASE_RESULTS, "phaseResults").  % NRES v1 chunks
-define(API_SERVER_ACTION_TRAIN_RES, "trainRes").          % legacy json results
-define(API_SERVER_ACTION_PRED_RES, "predRes").            % legacy json results
-define(API_SERVER_ERROR_EVENT, "main_server_error").      % ack body: main_server_error|<reason>
-define(API_SERVER_ERROR_SEPARATOR, "|").

-define(NERL_PROTO_HEADER, "x-nerl-proto").
-define(NERL_PROTO_VERSION, "2").
-define(NERL_ACK_SEQ_HEADER, "x-nerl-ack-seq").
-define(NERL_RESULTS_HEADER, "x-nerl-results").          % clientsPhaseUpdate request / reply
-define(NERL_RESULTS_HEADER_BIN, <<"x-nerl-results">>).
-define(NERL_RESULTS_NRES1_BIN, <<"nres1">>).
%% clientsPhaseUpdate request / reply (echo): results tag of the phase run, a
%% decimal u32 != 0 chosen by the apiServer, written into every NRES chunk of
%% the phase (tag u32 of the header) so the apiServer drops chunks of other
%% runs (redeploy, restarted main server). No header: tag 0 (older apiServer).
-define(NERL_RESULTS_TAG_HEADER_BIN, <<"x-nerl-results-tag">>).
-define(NERL_RESULTS_TAG_MAX, 4294967295).
-define(NERL_ACK_SEQ_MODULO, 4294967296).                % ack-seq is a u32
%% clientsPhaseUpdate bodies accepted from the apiServer
-define(PHASE_TRAINING_BIN, <<"training">>).
-define(PHASE_PREDICTION_BIN, <<"prediction">>).

-define(CONTENT_TYPE_TEXT, "text/plain").
-define(CONTENT_TYPE_NRES, "application/x-nerl-results").

%% delivery: attempts, backoff = min(base * factor^(attempt-1), max) ms between
%% attempts; no attempt starts once ?API_NOTIFIER_BUDGET_MS passed since the first
%% one (refused connections: ~15 s of retries, enough for an apiServer restart;
%% a hung apiServer: one attempt, its request timeout is longer than the budget)
-define(API_NOTIFIER_ATTEMPTS, 7).
-define(API_NOTIFIER_BACKOFF_BASE_MS, 250).
-define(API_NOTIFIER_BACKOFF_FACTOR, 2).
-define(API_NOTIFIER_BACKOFF_MAX_MS, 4000).
-define(API_NOTIFIER_BUDGET_MS, 15000).
-define(API_NOTIFIER_CONNECT_TIMEOUT_MS, 3000).
-define(API_NOTIFIER_TIMEOUT_MS, 30000).
-define(API_NOTIFIER_SYNC_TIMEOUT_MS, 120000).

%% ---------------------------------------------------------------------------
%% NRES v1 - phase results chunk (nerlResultsCodec), all integers big endian:
%%   "NRES" | ver u8 | phase u8 | flags u8 | rsv u8 | phase_seq u32 | chunk_seq u32 | count u32 | tag u32
%%   count x (key_len u16 | key | len u32 | NerlTensor binary)
%% key = Worker#Source#BatchID#BatchTS#TimeNIF#Token#Type (same as the json results)
%% ---------------------------------------------------------------------------
-define(NRES_MAGIC, <<"NRES">>).
-define(NRES_VERSION, 1).
-define(NRES_HEADER_BYTES, 24).
-define(NRES_RECORD_OVERHEAD_BYTES, 6).   % key_len u16 + len u32
-define(NRES_PHASE_TRAINING, 0).
-define(NRES_PHASE_PREDICTION, 1).
-define(NRES_FLAG_LAST, 16#01).
-define(NRES_MAX_KEY_BYTES, 65535).

%% ---------------------------------------------------------------------------
%% updateCSV v2: POST /updateCSV?v=2&index=&total=&source=&workers=&phase=&batches=&type=
%% body zlib(csv), forwarded to the source unchanged. v1 body: zlib("f1#..#f7#csv")
%% ---------------------------------------------------------------------------
-define(UPDATE_CSV_V2, <<"2">>).
-define(UPDATE_CSV_V1_HEADER_FIELDS, 7).
-define(UPDATE_CSV_SEPARATOR, <<"#">>).

%% /restart: every Nerlnet device is reset through its initiator port
-define(DEVICE_RESET_PATH, "/reset").
-define(DEVICE_RESET_TIMEOUT_MS, 60000).
-define(DEVICE_RESET_CONNECT_TIMEOUT_MS, 5000).

-define(CHECKPOINT_TIMEOUT_MS, 120000). % saveModels / loadModels: report after this time with the workers that answered

-endif.
