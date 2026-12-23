%% Nerlnet settings (nerlnetSettings in dc_*.json) and link emulation
%% properties (linksProperties in conn_*.json): keys and defaults.
-ifndef(NERL_SETTINGS_HRL).
-define(NERL_SETTINGS_HRL, true).

%% nerlnet_data ETS key holding the parsed settings map (see nerlSettings)
-define(NERL_SETTINGS_ETS_KEY, nerlnet_settings).

%% ---------------------------------------------------------------------------
%% nerlnetSettings defaults
%% ---------------------------------------------------------------------------
-define(NS_DEFAULT_WORKER_BATCH_TIMEOUT_MS, 120000). % 0 disables the timeout

-define(NS_DEFAULT_TRANSPORT_WIRE, legacy).          % legacy | frame
-define(NS_TRANSPORT_WIRES, [legacy, frame]).
-define(NS_DEFAULT_TRANSPORT_LOCAL_FAST_PATH, false).
-define(NS_DEFAULT_TRANSPORT_MAX_CHUNK_BYTES, 1048576).
-define(NS_DEFAULT_QUEUE_LIMIT_CONTROL, 0).          % 0 = unbounded
-define(NS_DEFAULT_QUEUE_LIMIT_FL, 64).
-define(NS_DEFAULT_QUEUE_LIMIT_DATA, 256).
-define(NS_DEFAULT_QUEUE_LIMIT_BULK, 16).
-define(NS_DEFAULT_TRANSPORT_PIPELINING, 2).        % requests in flight per link (data/bulk only)
-define(NS_DEFAULT_TRANSPORT_SEED, 0).

-define(NS_DEFAULT_FLOW_CONTROL_ENABLED, false).
-define(NS_DEFAULT_FLOW_CONTROL_INITIAL_CREDITS, 8).
-define(NS_DEFAULT_FLOW_CONTROL_CREDIT_BATCH, 4).
-define(NS_DEFAULT_FLOW_CONTROL_CREDIT_WAIT_MS, 5000).

-define(NS_DEFAULT_RESULTS_FORMAT, auto).            % auto | json | nres1
-define(NS_RESULTS_FORMATS, [auto, json, nres1]).
-define(NS_DEFAULT_RESULTS_CHUNK_BYTES, 4194304).
-define(NS_DEFAULT_RESULTS_FLUSH_INTERVAL_MS, 2000).

%% ---------------------------------------------------------------------------
%% linksProperties (conn_*.json), see nerlLinksProperties
%% ---------------------------------------------------------------------------
-define(LINKS_PROPERTIES_FIELD_BIN, <<"linksProperties">>).
-define(LINKS_DEFAULT_KEY_BIN, <<"default">>).
-define(LINK_DIRECTED_SEP, <<"->">>).
-define(LINK_BIDIRECTIONAL_SEP, <<"<->">>).
-define(LINK_DEFAULT_LATENCY_MS, 0).
-define(LINK_DEFAULT_JITTER_MS, 0).
-define(LINK_DEFAULT_BANDWIDTH_KBPS, 0).   % 0 = unlimited
-define(LINK_DEFAULT_LOSS_PCT, 0).
-define(LINK_DEFAULT_QUEUE_PKTS, 0).       % 0 = unlimited
-define(LINK_DEFAULT_LOSS_CLASSES, [data]).
-define(LINK_MAX_LOSS_PCT, 100).
%% Traffic classes of the transport (control 0, fl 1, data 2, bulk 3)
-define(LINK_TRAFFIC_CLASSES, [control, fl, data, bulk]).

-endif.
