%% Nerlnet OTP application definitions
-ifndef(NERLNET_APP_HRL).
-define(NERLNET_APP_HRL, true).

-define(NERLNET_APP_NAME, nerlnetApp).
-define(NERLNET_APP_VERSION, "1.7.2").
-define(NERLPLANNER_TESTED_VERSION, "1.7.2").

%% Worker infrastructure NIF modules (libtorch: nerlTorchNIF, ONNX Runtime:
%% nerlOnnxNIF). Every module whose library was built is loaded; a module or
%% library that is missing counts as "not available" and start fails only
%% when no worker infrastructure is available at all.
-define(WORKER_NIF_MODULES, [nerlTorchNIF, nerlOnnxNIF]).
%% Application env key controlling worker NIF loading: required (default) | skip.
%% 'skip' exists only for smoke tests of the lifecycle on machines without a
%% worker infrastructure build; production keeps the default.
-define(ENV_WORKER_NIFS, worker_nifs).
%% Optional application env key overriding the device IP detection (string);
%% the env variable NERLNET_DEVICE_IP takes precedence (nerl_tools:device_ip/0)
-define(ENV_DEVICE_IP, device_ip).

%% ---------------------------------------------------------------------------
%% Supervision tree
%% ---------------------------------------------------------------------------
-define(APP_SUP_INTENSITY, 3).
-define(APP_SUP_PERIOD_SEC, 10).
-define(ENTITIES_SUP_INTENSITY, 10).
-define(ENTITIES_SUP_PERIOD_SEC, 10).
-define(ENTITY_SHUTDOWN_MS, 5000).
-define(INITIATOR_SHUTDOWN_MS, 30000).

%% ---------------------------------------------------------------------------
%% Initiator (port 8484, see NERLNET_INIT_PORT in nerl_tools.hrl)
%% ---------------------------------------------------------------------------
-define(INITIATOR_LISTENER, nerlnetInitiator).
%% Read-mostly status table owned by the initiator, read by /status handlers
-define(INITIATOR_STATUS_TAB, nerlnet_initiator_status).
-define(INITIATOR_RESET_TIMEOUT_MS, 120000).
%% Application env keys read by the initiator
-define(ENV_DEPLOY_FUN, deploy_fun).            % fun((DeviceIP) -> {ok, [Listener]} | {error, Reason})
%% persistent_term key holding the listeners of the current deployment, so an
%% initiator restarted after a crash can stop them (not the app env: terminate/2
%% runs while application_controller is stopping the application).
-define(DEPLOYED_LISTENERS_KEY, {nerlnetInitiator, deployed_listeners}).
%% Lifecycle states reported by GET /status
-define(STATE_WAITING_INIT, waiting_init).
-define(STATE_DEPLOYING, deploying).
-define(STATE_RUNNING, running).
-define(STATE_RESETTING, resetting).

%% ---------------------------------------------------------------------------
%% Deployment (nerlnetDeploy)
%% ---------------------------------------------------------------------------
-define(NERLNET_DATA_ETS, nerlnet_data).
-define(DEPLOY_MULTIPART_BOUNDARY_PREFIX, <<"------NerlnetFormBoundary">>). % + random hex per deployment
-define(DEPLOY_SEND_JSONS_TIMEOUT_MS, 60000).
-define(DEPLOY_CONNECT_TIMEOUT_MS, 5000).
-define(DEPLOY_JSON_RECEIVED_ATTEMPTS, 3).
-define(DEPLOY_JSON_RECEIVED_BACKOFF_MS, 500).
-define(DEPLOY_JSON_RECEIVED_TIMEOUT_MS, 10000).
%% main server device: GET /status of every other device until its deployment of the session ended
-define(DEPLOY_WATCH_INTERVAL_MS, 500).
-define(DEPLOY_WATCH_REQUEST_MS, 3000).
-define(DEPLOY_WATCH_MAX_MS, 600000).
-define(DEPLOY_FAILURE_MAX_BYTES, 900).
-define(MAIN_SERVER_ATOM_GENSERVER, mainGenserver). % registered name of the main server process

-endif.
