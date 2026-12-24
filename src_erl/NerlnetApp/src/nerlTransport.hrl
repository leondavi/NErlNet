%% Nerlnet transport (nerlTransport, nerlLinkSender, NerlFrame) definitions.
%% Contracts: K8 (nerlTransport API, traffic classes), K9 (NerlFrame v1),
%% K11 (per-link statistics), K6 (transport settings, see nerlSettings.hrl).
-ifndef(NERL_TRANSPORT_HRL).
-define(NERL_TRANSPORT_HRL, true).

%% ---------------------------------------------------------------------------
%% Traffic classes (K8): lower value = higher priority
%% ---------------------------------------------------------------------------
-define(CLASS_CONTROL, 0).
-define(CLASS_FL, 1).
-define(CLASS_DATA, 2).
-define(CLASS_BULK, 3).
-define(NUM_CLASSES, 4).
-define(CLASS_NAMES, {control, fl, data, bulk}). % element(Class + 1, ...)

%% weighted round robin weights of the link queues (control, fl, data, bulk)
-define(WRR_WEIGHTS, {8, 4, 2, 1}).
%% retries of a failed HTTP request per class (control, fl, data, bulk). A lost control
%% message (clientIdle, sourceDone, ...) leaves the experiment waiting forever: 10 retries
%% (backoff 100+200+..+1000 ms, about 5.5 s) outlive a short burst of connect failures
-define(CLASS_RETRIES, {10, 2, 0, 0}).
-define(RETRY_BACKOFF_MS, 100).          % retry n waits n * RETRY_BACKOFF_MS

%% actions of each class (anything else is bulk)
-define(CONTROL_ACTIONS, [<<"clientTraining">>, <<"clientIdle">>, <<"clientPredict">>,
                          <<"clientsTraining">>, <<"clientsPredict">>, <<"clientsPhaseUpdate">>,
                          <<"training">>, <<"idle">>, <<"predict">>,
                          <<"startCasting">>, <<"stopCasting">>, <<"clientReady">>, <<"dataReady">>,
                          <<"sourceDone">>, <<"ackPy">>, <<"apiserver_ack_validation">>, <<"jsonReceived">>,
                          <<"start_stream">>, <<"end_stream">>, <<"credit">>]).
-define(FL_ACTIONS, [<<"worker_to_worker_msg">>, <<"custom_worker_message">>, <<"pass">>, <<"flRound">>, <<"gossipMix">>]).
-define(DATA_ACTIONS, [<<"batch">>, <<"batchMulti">>]).

%% Actions that must not overtake anything queued before them on the same link
%% (whatever the destination): a source reports sourceDone only after its last
%% batch, and the main server reacts by moving the clients to idle.
-define(BARRIER_ACTIONS, [<<"sourceDone">>]).

%% ---------------------------------------------------------------------------
%% NerlFrame v1 (K9), big-endian
%%   0 "NRLF" | 4 ver | 5 flags | 6 class | 7 ttl | 8 msg_id u32 | 12 chunk_idx u32
%%   16 chunk_cnt u32 | 20 total_len u32 | 24 hdr_len u16 | 26 action_len u8
%%   27 src_len u8 | 28 dst_count u16 | 30 rsv u16 | 32 action | src |
%%   dst_count x (len u8, name) | payload at hdr_len
%% An HTTP body carries one or more consecutive frames. The payload length of a
%% frame follows from its header: total_len when chunk_cnt = 1, otherwise
%% chunks have size ceil(total_len / chunk_cnt) and the last one the remainder.
%% ---------------------------------------------------------------------------
-define(FRAME_MAGIC, "NRLF").
-define(FRAME_VERSION, 1).
-define(FRAME_FIXED_HEADER_BYTES, 32).
-define(FRAME_MAX_HEADER_BYTES, 65535).
-define(FRAME_MAX_NAME_BYTES, 255).
-define(FRAME_DEFAULT_TTL, 16).
-define(FRAME_FLAG_BCAST, 16#01).
-define(FRAME_FLAG_CHUNK, 16#02).
-define(FRAME_FLAG_LAST, 16#04).
-define(FRAME_FLAG_ZLIB, 16#08).
%% the frame left its primary next hop for a loop-free alternate (failover,
%% nerlDetour): it is never detoured again
-define(FRAME_FLAG_REROUTED, 16#10).
-define(FRAME_PATH, "nerlFrame").
-define(FRAME_CONTENT_TYPE, "application/x-nerl-frame").
-define(FRAME_CONTENT_TYPE_BIN, <<"application/x-nerl-frame">>).
-define(FRAME_READ_BYTES, 256 * 1024). % cowboy read_body length of /nerlFrame bodies
%% max inflated size of a ZLIB message: what one uncompressed message may be
%% (?DATA_LEN, the largest body an entity accepts), so compression does not let
%% a sender exceed it (zip bomb); a larger result is dropped and counted.
%% Senders refuse to compress or send a larger message (frames_too_large): it
%% is more than an entity accepts, and receivers would drop a ZLIB one only
%% after taking all of its chunks.
-define(FRAME_MAX_INFLATED_BYTES, 1000 * 1000 * 1000).
-define(FRAME_DELIVERY_QUEUE_MAX, 16). % deliverer backlog before handlers wait

-record(nerl_frame, {flags = 0 :: non_neg_integer(),
                     class = 0 :: 0..3,
                     ttl = ?FRAME_DEFAULT_TTL :: 0..255,
                     msg_id = 0 :: non_neg_integer(),
                     chunk_idx = 0 :: non_neg_integer(),
                     chunk_cnt = 1 :: pos_integer(),
                     total_len = 0 :: non_neg_integer(),
                     action = <<>> :: binary(),
                     src = <<>> :: binary(),
                     dsts = [] :: [binary()],
                     payload = <<>> :: binary()}).

%% Body of a message a router forwards without decoding it:
%% {?ENCODED_BODY, BodyExt}, BodyExt = term_to_binary(Body) without its version
%% byte (nerlTransport:decode_router_body/1, final_legacy_item/4, legacy_item/5)
-define(ENCODED_BODY, '$nerl_encoded_body').

%% ---------------------------------------------------------------------------
%% Link sender items (one queued message)
%%   kind frame:  frame (payload = whole message or one forwarded chunk),
%%                header = prebuilt header binary or undefined
%%   kind legacy: path/ctype/body of a plain Nerlnet HTTP request
%% ---------------------------------------------------------------------------
-record(link_item, {kind = frame :: frame | legacy,
                    class = ?CLASS_BULK :: 0..3,
                    dests = [] :: [binary()],     % final destinations (ordering keys)
                    bytes = 0 :: non_neg_integer(),
                    barrier = false :: boolean(),
                    frame :: #nerl_frame{} | undefined,
                    header :: binary() | undefined,
                    path :: string() | undefined,
                    ctype :: string() | undefined,
                    body :: iodata() | undefined,
                    retries = 0 :: non_neg_integer(),
                    %% link sender marks (undefined unless used): {Seq, TEnq}, Seq the order of
                    %% arrival on the link (failover hand-back), TEnq the queuing time in ms
                    %% (qos.maxQueueDelayMs); either may be undefined
                    mark :: {non_neg_integer() | undefined, integer() | undefined} | undefined}).

%% ---------------------------------------------------------------------------
%% Link senders
%% ---------------------------------------------------------------------------
%% Handle of a link sender as stored in ?TRANSPORT_ETS ({{link, Key}, #link_ref{}}).
%% counters: 1..4 queued items per class, 5..8 queued bytes per class (reserved
%% by the enqueuing process, released by the link sender).
-record(link_ref, {key :: term(),
                   pid :: pid(),
                   peer :: binary(),
                   counters :: counters:counters_ref(),
                   limits :: {non_neg_integer(), non_neg_integer(), non_neg_integer(), non_neg_integer()},
                   stats_ets :: ets:tid() | atom() | undefined,
                   dropped_key :: atom(),
                   %% classes whose full queue drops its oldest item (router qos.dropPolicy head):
                   %% the new item is always accepted, nobody waits for room
                   head_drop = {false, false, false, false} :: {boolean(), boolean(), boolean(), boolean()}}).
%% admission: how long a sender waits for room in a full queue
-define(LINK_LOCAL_ADMISSION_MS, 60000).   % entity sending (send/4, send_via/5)
-define(LINK_FORWARD_ADMISSION_MS, 5000).  % router forwarding from an HTTP handler
%% byte budget per class queue (data/bulk/fl), next to the item limits of K6
-define(LINK_QUEUE_MAX_BYTES, 64 * 1024 * 1024).
%% coalescing: frames of one POST
-define(LINK_MAX_FRAMES_PER_POST, 512).
-define(LINK_HTTP_CONNECT_TIMEOUT_MS, 5000).
-define(LINK_HTTP_REQUEST_TIMEOUT_MS, 600000). % large weights on slow links
%% A link sender closes its connection after LINK_KEEP_ALIVE_TIMEOUT_MS without
%% requests, before any receiving listener does: cowboy closes an idle
%% keep-alive connection after request_timeout (5 s by default, which older
%% Nerlnet entities use); Nerlnet listeners wait LISTENER_IDLE_TIMEOUT_MS
%% (idle_timeout and request_timeout, see nerlnetDeploy:start_listener/3).
%% A request that still meets a connection closed by the peer is sent again
%% (see nerlLinkSender, "Connection").
-define(LINK_KEEP_ALIVE_TIMEOUT_MS, 4000).
-define(LISTENER_IDLE_TIMEOUT_MS, 300000).
-define(LINK_SOCKET_BUFFER_BYTES, 4 * 1024 * 1024). % large chunks in few syscalls
-define(LINK_RECV_BUFFER_BYTES, 65536).            % driver buffer for responses (gen_tcp buffer option)
-define(LINK_IDLE_EXPIRE_CHECK_MS, 50).    % expiry tick of parked senders
-define(LINK_SHUTDOWN_MS, 2000).
-define(LINK_MIN_HEAP_WORDS, 32768).       % min heap of a link sender: 32768 words round up to the 46422-word heap size step (372 KB)
-define(LINK_HIBERNATE_AFTER_MS, 1000).    % an idle link sender hibernates (heap and binaries released)
%% link emulation (K10)
-define(LINK_EMU_MIN_BURST_BYTES, 65536).   % token bucket burst = max(message, 64 KB)
-define(LINK_EMU_SEED_SALT, 16#4E524C).    % third word of the exsss seed
-define(LINK_EMU_MAX_BACKLOG, 4096).        % messages in the delay line before the queues wait
-define(LINK_EMU_TIMER_SLACK_US, 500).      % release up to 0.5 ms early (timer resolution)

%% ---------------------------------------------------------------------------
%% Registry / reassembly
%% ---------------------------------------------------------------------------
-define(TRANSPORT_ETS, nerl_transport).          % config, routes, links, counters
-define(LOCAL_REGISTRY_ETS, nerl_local_registry). % local entities (fast path)
-define(REASSEMBLY_ETS, nerl_frame_reassembly).
-define(REASSEMBLY_TIMEOUT_MS, 30000).
-define(REASSEMBLY_SWEEP_MS, 1000).

%% origin of a message sent by a process that did not call set_origin/1
-define(TRANSPORT_ANON_ORIGIN, local).
%% persistent_term key of the transport atomics (created once per BEAM by
%% nerlLinkRegistry): per-message counters kept off the shared transport table
-define(TRANSPORT_ATOMICS_KEY, {nerlTransport, atomics}).
-define(ATOMIC_MSG_ID, 1).         % frame message ids
-define(ATOMIC_FAST_PATH, 2).      % fast_path_deliveries (reset by nerlTransport:reset/0)
-define(TRANSPORT_ATOMICS, 2).
-define(TRANSPORT_ORIGIN_PD_KEY, nerl_transport_origin).

%% ---------------------------------------------------------------------------
%% Per-link statistics in the stats ETS of the sending entity (K11):
%%   'link.<peer>.<stat>'
%% ---------------------------------------------------------------------------
%%   dropped_head   oldest data/bulk item dropped for a new one (router qos.dropPolicy head)
%%   dropped_stale  data/bulk item older than router qos.maxQueueDelayMs at the head of its queue
%%   down           1 while the link is down (failThreshold consecutive hard failures), else 0
%%   down_events    times the link went down
%%   detoured       messages handed to loop-free alternates while the link is down (failover)
-define(LINK_STATS, [msgs_sent, bytes_sent, dropped_loss, dropped_queue, failed, retries,
                     queue_max, send_us_total, emu_delay_us_total,
                     dropped_head, dropped_stale, down, down_events, detoured]).
%% transport-wide counters (nerlTransport:counters/0) and entity stats keys
-define(STAT_TTL_EXPIRED, ttl_expired).
-define(STAT_REASSEMBLY_TIMEOUTS, reassembly_timeouts).
-define(STAT_FRAMES_MALFORMED, frames_malformed).
-define(STAT_FRAMES_INFLATE_FAILED, frames_inflate_failed). % ZLIB payload corrupt or above ?FRAME_MAX_INFLATED_BYTES
-define(STAT_FRAMES_TOO_LARGE, frames_too_large).  % not sent: message above ?FRAME_MAX_INFLATED_BYTES
-define(STAT_LINK_DOWNGRADES, link_downgrades).
-define(STAT_FAST_PATH, fast_path_deliveries).

-endif.
