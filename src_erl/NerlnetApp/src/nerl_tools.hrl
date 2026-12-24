%% erl logger
-include_lib("kernel/include/logger.hrl").

-define(MAIN_SERVER_ATOM, mainServer).
-define(MAIN_SERVER_STR, "mainServer").
-define(API_SERVER_ATOM, apiServer).
-define(API_SERVER_STR, "apiServer").
-define(LIST_OF_SPECIAL_SERVERS,[?API_SERVER_ATOM, ?MAIN_SERVER_ATOM]).
%% HEADER format example: "nerlNetServer_app/start@52: MES"
-define(LOG_HEADER, atom_to_list(?MODULE) ++ "/" ++ atom_to_list(?FUNCTION_NAME) ++ "@" ++ integer_to_list(?LINE) ++ ": " ).

-define(VALIDATION_OF_TRANSMISSION_WITH_API_SERVER_NUMOF_TRIALS, 5).
-define(VALIDATION_OF_TRANSMISSION_WITH_API_SERVER_INTERVAL_MS, 100). % how much between each resend
%% ETS definitions 

%% HTTP Content type definitions
-define(HTTP_CONTENT_TYPE_MULTI_PART_FORM_DATA, "multipart/form-data").
-define(HTTP_CONTENT_TYPE_JSON, "application/json").
-define(HTTP_CONTENT_TYPE_FORM_URLENCODED, "application/x-www-form-urlencoded").

% 2 elements ETS:
-define(KEY_IDX, 1).
-define(DATA_IDX, 2).

%% init process defines
-define(NERLNET_INIT_PORT,8484).
-define(PYTHON_SERVER_WAITING_TIMEOUT_MS, 1000).
%% Device subnets (nerl_tools:getNerlSubnets/0): $NERLNET_SUBNETS_FILE, else
%% <home>/config/subnets.nerlconfig (nerl_paths:config_file/1)
-define(SUBNETS_FILE_ENV, "NERLNET_SUBNETS_FILE").
-define(SUBNETS_CONFIG_FILE_NAME, "subnets.nerlconfig").
%% Device IP override (nerl_tools:device_ip/0), set by NerlnetRun.sh --device-ip
-define(DEVICE_IP_ENV, "NERLNET_DEVICE_IP").

%% init JSON defines. Runtime files live in the private runtime root of the
%% device (nerl_paths:runtime_dir/0); the paths below are logical (relative
%% to that root), as sent on the wire (nerl_paths:logical_name/1).
-define(LOGICAL_JSON_DIR, "jsons/").
-define(LOCAL_DC_FILE_NAME, "dc.json").
-define(LOCAL_COMM_FILE_NAME, "conn.json").
-define(LOGICAL_DC_FILE, ?LOGICAL_JSON_DIR ++ ?LOCAL_DC_FILE_NAME).
-define(LOGICAL_COMM_FILE, ?LOGICAL_JSON_DIR ++ ?LOCAL_COMM_FILE_NAME).
-define(LOGICAL_TORCH_MODELS_DIR, "torch/models/pt/").  % nerl_paths:torch_dir/0
-define(LOGICAL_ONNX_MODELS_DIR, "onnx/models/").       % nerl_paths:onnx_dir/0 (shipped .onnx models / training artifacts)

%% source tmpData name (dump of a CSV that failed to parse, in nerl_paths:run_dir/0)
-define(TMP_DATA_ADDR, "tmpData.csv").
%% max data length that cowboy server will accept (when passing big files)
-define(DATA_LEN, 1000*1000*1000). % default is 8MB, here set to 1000MB
%% read_full_body/1: chunk size and the time cowboy waits for each chunk
-define(HTTP_BODY_CHUNK_BYTES, 64*1000*1000).
-define(HTTP_BODY_PERIOD_MS, 600000). % 10 minutes (large model weights on slow links)
%% one log message is cut at this many characters (nerl_tools:log_formatter/0)
-define(LOG_MAX_MESSAGE_CHARS, 65536).
%% httpc request timeout between entities
-define(HTTP_REQUEST_TIMEOUT_MS, 600000).
%% /sendJsons destinations (nerl_tools:safe_upload_path/1), logical: the dc/conn
%% JSONs, or <staging dir>/<sha>/<file> with a whitelisted extension (or a bare
%% ORT artifact name); every name is [A-Za-z0-9._-], not hidden, at most this long.
%% Uploads are written only inside the runtime root.
-define(UPLOAD_STAGING_DIRS, [?LOGICAL_TORCH_MODELS_DIR, ?LOGICAL_ONNX_MODELS_DIR]).
-define(UPLOAD_EXTENSIONS, [".json", ".pt", ".pth", ".onnx", ".ckpt", ".data"]). % .data: ONNX external data
-define(UPLOAD_BARE_NAMES, ["checkpoint"]). % ONNX Runtime training checkpoint (no extension)
-define(UPLOAD_MAX_NAME_LEN, 128).
%% /sendJsons size limits: a form field (not a file) is read into memory, the
%% dc/conn JSONs are parsed in memory, model files are streamed to disk
%% (NERLNET_UPLOAD_MAX_FILE_MB overrides the model file limit)
-define(UPLOAD_MAX_FIELD_BYTES, 64 * 1024).
-define(UPLOAD_MAX_JSON_BYTES, 16 * 1024 * 1024).
-define(UPLOAD_MAX_FILE_MB_DEFAULT, 8192).
-define(UPLOAD_MAX_FILE_MB_ENV, "NERLNET_UPLOAD_MAX_FILE_MB").
%% one /sendJsons request in all: parts (form fields and files) and bytes
-define(UPLOAD_MAX_PARTS_DEFAULT, 256).
-define(UPLOAD_MAX_PARTS_ENV, "NERLNET_UPLOAD_MAX_PARTS").
-define(UPLOAD_MAX_TOTAL_MB_DEFAULT, 16384).
-define(UPLOAD_MAX_TOTAL_MB_ENV, "NERLNET_UPLOAD_MAX_TOTAL_MB").
%% /sendJsons uploads are received below <runtime>/upload/<id>/ (jsonHandler)
-define(UPLOAD_STAGE_DIR, "upload").
-define(UPLOAD_READY_SUFFIX, ".ready"). % a complete upload, waiting for the initiator
%% max inflated size of a zlib CSV piece of a source (main server v1 body, source /csv)
-define(CSV_PIECE_MAX_INFLATED_BYTES, (1 bsl 30)).

%% workerFSM defines
-define(MODE_REGULAR, 0).
-define(MODE_FEDERATED, 1).

%% auto generated defintions:
%% TODO: implement this in python
-define(E_CUSTOMNN, 5).
-define(E_FEDERATED_CLIENT, 8).
-define(E_FEDERATED_SERVER, 9).

-define(CONN_MAP_FIELD_BIN , <<"connectionsMap">>).

%% modules whose atoms travel inside messages (see nerl_tools:preload_protocol_modules/0)
-define(PROTOCOL_MODULES, [nerlTensorNIF, nerlFedServer, nerlFedClient, nerlFedPayload, nerlFedConfig,
                           workerFederatedClient, workerFederatedServer, nerlFedPeer, nerlFedFusion, w2wCom]).