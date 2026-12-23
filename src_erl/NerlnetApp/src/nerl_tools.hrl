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
-define(SUBNETS_CONFIG_ADDR, "/usr/local/lib/nerlnet-lib/NErlNet/config/subnets.nerlconfig").

%% init JSON defines
-define(JSON_ADDR, "/tmp/nerlnet/jsons/").
-define(LOCAL_DC_FILE_NAME, "dc.json").
-define(LOCAL_COMM_FILE_NAME, "conn.json").
-define(TORCH_MODELS_BASE_DIR, "/tmp/nerlnet/torch/models/pt/").
-define(ONNX_MODELS_BASE_DIR, "/tmp/nerlnet/onnx/models/"). % shipped .onnx models / training artifacts

%% sorce tmpData name
-define(TMP_DIR_RUN,"/tmp/nerlnet/run").
-define(TMP_DATA_ADDR, "tmpData.csv").
%% max data length that cowboy server will accept (when passing big files)
-define(DATA_LEN, 1000*1000*1000). % default is 8MB, here set to 1000MB
%% read_full_body/1: chunk size and the time cowboy waits for each chunk
-define(HTTP_BODY_CHUNK_BYTES, 64*1000*1000).
-define(HTTP_BODY_PERIOD_MS, 600000). % 10 minutes (large model weights on slow links)
%% httpc request timeout between entities
-define(HTTP_REQUEST_TIMEOUT_MS, 600000).
%% uploads (json files, torch models) are only written inside this directory
-define(NERLNET_UPLOAD_ROOT, "/tmp/nerlnet/").
%% /sendJsons destinations (nerl_tools:safe_upload_path/1): the dc/conn JSONs, or
%% <staging dir>/<sha>/<file> with a whitelisted extension (or a bare ORT
%% artifact name); every name is [A-Za-z0-9._-], not hidden, at most this long
-define(UPLOAD_STAGING_DIRS, [?TORCH_MODELS_BASE_DIR, ?ONNX_MODELS_BASE_DIR]).
-define(UPLOAD_EXTENSIONS, [".json", ".pt", ".pth", ".onnx", ".ckpt", ".data"]). % .data: ONNX external data
-define(UPLOAD_BARE_NAMES, ["checkpoint"]). % ONNX Runtime training checkpoint (no extension)
-define(UPLOAD_MAX_NAME_LEN, 128).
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