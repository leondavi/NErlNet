%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Nerlnet collaborative learning (federated / hierarchical / gossip / fusion)
%%% shared definitions: configuration keys and defaults, protocol message tags,
%%% payload kinds and the records used by the round coordinator and clients.
%%%
%%% Protocol (worker to worker event `fl`, never stored in the w2w inbox):
%%%   {fl_join, Token, Client, Meta}
%%%   {fl_join_ack, Token, Server, Sid, Version, GlobalPayload, ClientCfg}
%%%   {fl_round_start, Sid, Round, Version, RoundCfg}
%%%   {fl_update, Sid, Round, BaseVersion, Client, Payload, UpdateMeta}
%%%   {fl_global, Sid, Round, NewVersion, Payload}
%%%   {fl_leave, Sid, Client, Reason}
%%%   {fl_resync, Sid, Client, HeldVersion}   (a downlink delta of a base the client
%%%                                            does not hold: answered with the full model)
%%%   {fl_gossip, Token, Peer, Step, Payload}              (gossip paradigm)
%%%   {fl_fusion, Token, Member, SourceName, BatchID, NT}  (fusion paradigm)
%%% Payload = {full, NT} | {delta, NT} | {quant, WireType, {Kind, Q}} where
%%%   NT = {Binary, Type}, Kind = full | delta and Q is a NerlTensor
%%%   (float16 / bfloat16), an int8 block (int8) or a sparse update (sparse);
%%%   downlink delta_int8: {based, BaseVersion, Payload}; see nerlFedPayload.
%%% @end
%%%-------------------------------------------------------------------

-ifndef(NERL_FED_HRL).
-define(NERL_FED_HRL, true).

-include_lib("kernel/include/logger.hrl").
-include("../../collaboration_definitions_ag.hrl").

%% ---------------------------------------------------------------------------
%% w2w event and message tags
%% ---------------------------------------------------------------------------
-define(FL_EVENT, fl).
-define(FL_JOIN, fl_join).
-define(FL_JOIN_ACK, fl_join_ack).
-define(FL_ROUND_START, fl_round_start).
-define(FL_UPDATE, fl_update).
-define(FL_GLOBAL, fl_global).
-define(FL_LEAVE, fl_leave).
-define(FL_RESYNC, fl_resync).
-define(FL_GOSSIP, fl_gossip).
-define(FL_FUSION, fl_fusion).
%% gossip final consensus (topology.final_consensus average, nerlFedPeer):
%%   {fl_gossip_consensus, Token, Peer, Round, Payload}   synchronous Metropolis round
%%   {fl_gossip_agree, Token, Leader, Payload}             the leader's model, flooded
-define(FL_GOSSIP_CONSENSUS, fl_gossip_consensus).
-define(FL_GOSSIP_AGREE, fl_gossip_agree).
-define(FL_MESSAGE_TAGS, [?FL_JOIN, ?FL_JOIN_ACK, ?FL_ROUND_START, ?FL_UPDATE, ?FL_GLOBAL,
                          ?FL_LEAVE, ?FL_RESYNC, ?FL_GOSSIP, ?FL_FUSION, ?FL_GOSSIP_CONSENSUS, ?FL_GOSSIP_AGREE]).

%% Per round observability record sent to the apiServer (route /flRound)
-define(FL_ROUND_REPORT_ACTION, "flRound").
%% Info keys of a round (strategy / coordinator) copied into the round record
%% (downlink_full: receivers of the round's global model sent a full model instead
%% of the downlink delta - compression.downlink delta_int8 only)
-define(FL_REPORT_INFO_KEYS, [closed_by, skip_reason, pseudo_gradient_norm, fallback, selected, trimmed_per_side, downlink_full] ++ ?FL_BUFFER_REPORT_KEYS).

%% ---------------------------------------------------------------------------
%% DC json keys ("collaborations" section)
%% ---------------------------------------------------------------------------
-define(FL_KEY_COLLABORATIONS, ?COLLAB_KEY_COLLABORATIONS_BIN).
-define(FL_KEY_NAME, <<"name">>).
-define(FL_KEY_PARADIGM, <<"paradigm">>).
-define(FL_KEY_TOKEN, <<"token">>).
-define(FL_KEY_ROLES, <<"roles">>).
-define(FL_KEY_STRATEGY, <<"strategy">>).
-define(FL_KEY_PARAMS, <<"params">>).
-define(FL_KEY_ROUND, <<"round">>).
-define(FL_KEY_PARTICIPATION, <<"participation">>).
-define(FL_KEY_PRIVACY, <<"privacy">>).
-define(FL_KEY_COMPRESSION, <<"compression">>).
-define(FL_KEY_TOPOLOGY, <<"topology">>).
-define(FL_KEY_EVALUATION, <<"evaluation">>).

%% ---------------------------------------------------------------------------
%% Enumerations accepted in the configuration
%% ---------------------------------------------------------------------------
%% (generated from src_py/autogen/JsonCollaborationDefinitions.py)
-define(FL_PARADIGMS, ?COLLAB_PARADIGMS).
-define(FL_STRATEGIES, ?COLLAB_STRATEGIES).
-define(FL_WEIGHTINGS, ?COLLAB_WEIGHTINGS).
-define(FL_ON_WAIT_POLICIES, ?COLLAB_ON_WAIT_POLICIES).
-define(FL_UNSELECTED_POLICIES, ?COLLAB_UNSELECTED_POLICIES).
-define(FL_PRIVACY_MODES, ?COLLAB_PRIVACY_MODES).
-define(FL_UPLINK_CODECS, ?COLLAB_UPLINK_CODECS).
-define(FL_DOWNLINK_CODECS, ?COLLAB_DOWNLINK_CODECS).
-define(FL_TOPOLOGIES, ?COLLAB_TOPOLOGIES).
-define(FL_FINAL_CONSENSUS_MODES, ?COLLAB_FINAL_CONSENSUS_MODES).
-define(FL_EVAL_MODELS, ?COLLAB_EVAL_MODELS).
-define(FL_FUSION_METHODS, ?COLLAB_FUSION_METHODS).

%% ---------------------------------------------------------------------------
%% Defaults
%% ---------------------------------------------------------------------------
-define(FL_DEFAULT_STRATEGY, fedavg).
-define(FL_DEFAULT_LOCAL_STEPS, ?COLLAB_DEFAULT_LOCAL_STEPS).
-define(FL_DEFAULT_WEIGHTING, num_samples).
-define(FL_DEFAULT_FINAL_SYNC, ?COLLAB_DEFAULT_FINAL_SYNC).
-define(FL_DEFAULT_ON_WAIT, buffer).
%% participation.unselected: what a client not sampled for a round does with its batches
-define(FL_DEFAULT_UNSELECTED, train).
-define(FL_DEFAULT_BUFFER_BATCHES, ?COLLAB_DEFAULT_BUFFER_BATCHES).
-define(FL_DEFAULT_FRACTION, ?COLLAB_DEFAULT_FRACTION).
-define(FL_DEFAULT_MIN_CLIENTS, ?COLLAB_DEFAULT_MIN_CLIENTS).
-define(FL_DEFAULT_DEADLINE_MS, ?COLLAB_DEFAULT_DEADLINE_MS).
-define(FL_DEFAULT_SEED, ?COLLAB_DEFAULT_SEED).
-define(FL_DEFAULT_PRIVACY_MODE, none).
-define(FL_DEFAULT_CLIP_NORM, ?COLLAB_DEFAULT_CLIP_NORM).
-define(FL_DEFAULT_NOISE_MULTIPLIER, ?COLLAB_DEFAULT_NOISE_MULTIPLIER).
-define(FL_DEFAULT_UPLINK, none).
-define(FL_DEFAULT_DOWNLINK, none).
-define(FL_DEFAULT_DELTA, ?COLLAB_DEFAULT_DELTA).
-define(FL_DEFAULT_TOPOLOGY, ring).
-define(FL_DEFAULT_DEGREE, ?COLLAB_DEFAULT_DEGREE).
-define(FL_DEFAULT_MIX_EVERY_STEPS, ?COLLAB_DEFAULT_MIX_EVERY_STEPS).
%% gossip topology.final_consensus and its keys (consensus_tol: relative contraction of
%% the peers' disagreement, consensus_timeout_ms: wait for the neighbours of one round)
-define(FL_DEFAULT_FINAL_CONSENSUS, none).
-define(FL_DEFAULT_CONSENSUS_TOL, ?COLLAB_DEFAULT_CONSENSUS_TOL).
-define(FL_DEFAULT_CONSENSUS_MAX_ROUNDS, ?COLLAB_DEFAULT_CONSENSUS_MAX_ROUNDS).
-define(FL_DEFAULT_CONSENSUS_TIMEOUT_MS, ?COLLAB_DEFAULT_CONSENSUS_TIMEOUT_MS).
-define(FL_MIN_CONSENSUS_TIMEOUT_MS, 100).
%% Per mix observability record of a gossip peer sent to the apiServer (route /gossipMix)
-define(FL_GOSSIP_REPORT_ACTION, "gossipMix").
-define(FL_DEFAULT_EVAL_MODEL, global).
-define(FL_DEFAULT_FUSION_METHOD, sum_prob).
-define(FL_TOKEN_LENGTH, ?COLLAB_DEFAULT_TOKEN_LENGTH).
%% Legacy "distributedSystemArgs" (SyncMaxCount) default when absent
-define(FL_LEGACY_DEFAULT_SYNC_MAX_COUNT, 100).

%% int8 uplink compression: elements per scale chunk
-define(FL_INT8_CHUNK_SIZE, 256).

%% Uplink codecs (compression.uplink) by family
-define(FL_INT8_CODECS, [int8, int8_stochastic, delta_int8]).
-define(FL_SPARSE_CODECS, [topk, randk]).
%% codecs that always send a delta against the global model (need a base model)
-define(FL_DELTA_ONLY_CODECS, [delta_int8, topk, randk]).
%% Downlink codecs (compression.downlink) that send the change of the global model
%% against a reference every in-sync receiver holds (nerlFedPayload:downlink_delta/3)
-define(FL_DOWNLINK_DELTA_CODECS, [delta_int8]).
%% compression.ratio: fraction of the coordinates sent by topk / randk
-define(FL_DEFAULT_COMPRESSION_RATIO, 0.01).
%% compression.errorFeedback default: true for topk / randk (the residual of
%% what was not sent is added to the next update), unused by the other codecs
-define(FL_DEFAULT_ERROR_FEEDBACK(Uplink), lists:member(Uplink, ?FL_SPARSE_CODECS)).
%% json keys (camelCase; snake_case accepted too)
-define(FL_KEY_COMPRESSION_RATIO, <<"ratio">>).
-define(FL_KEY_COMPRESSION_ERROR_FEEDBACK, <<"errorFeedback">>).
-define(FL_KEY_COMPRESSION_ERROR_FEEDBACK_ALT, <<"error_feedback">>).
%% Streaming aggregation: smallest raw update weight (an update weighted 0 still
%% counts when every update of the round is weighted 0 - uniform average)
-define(FL_ACC_MIN_WEIGHT, 1.0e-9).
%% xor-ed into the deterministic per update seed of the codecs (stochastic rounding, rand-k);
%% differential privacy noise never uses it (nerlFedPrivacy:noise_seed/0 is secret)
-define(FL_CODEC_SEED_SALT, 16#5DEECE66D).
%% Tag of a protocol message for logs (messages from the network may be any term)
-define(FL_MSG_TAG(Msg), (case is_tuple(Msg) andalso tuple_size(Msg) > 0 of true -> element(1, Msg); false -> Msg end)).
%% Fusion: a configured member that sent nothing when every streaming member
%% ended is waited for this long before the batches are fused without it
-define(FL_FUSION_MEMBER_GRACE_MS, 30000).

%% Client side liveness: re-join / resume when the server is silent this long.
%% Effective timeout = max(?FL_CLIENT_SYNC_TIMEOUT_MIN_MS, 3 x deadline_ms).
-define(FL_CLIENT_SYNC_TIMEOUT_MIN_MS, 60000).
%% A cohort member missing this many consecutive rounds is removed (re-added on its next update)
-define(FL_MAX_MISSED_ROUNDS, 3).
%% Interval between fl_join retries while the server has not answered
-define(FL_JOIN_RETRY_MS, 2000).
%% Worker side timer message (erlang:send_after to the worker process)
-define(FL_TIMER_MSG(Kind, Ref), {fl_timer, Kind, Ref}).

%% Strategy server optimizer defaults (Reddi et al., Adaptive Federated Optimization)
-define(FL_DEFAULT_SERVER_LR, 1.0).
-define(FL_DEFAULT_ADAPTIVE_SERVER_LR, 0.01).
-define(FL_DEFAULT_SERVER_MOMENTUM, 0.9).
-define(FL_DEFAULT_BETA1, 0.9).
-define(FL_DEFAULT_BETA2, 0.99).
-define(FL_DEFAULT_TAU, 0.001).
-define(FL_DEFAULT_TRIM_BETA, 0.1).
-define(FL_DEFAULT_KRUM_F, 1).
-define(FL_DEFAULT_FEDPROX_MU, 0.01).

%% Train parameters forwarded to collaboration workers
-define(FL_TRAIN_PARAM_FEDPROX_MU, "fedprox_mu"). % FedProx proximal coefficient (clients)
-define(FL_TRAIN_PARAM_SEED, "seed").             % identical initial weights in every member

%% ---------------------------------------------------------------------------
%% Records
%% ---------------------------------------------------------------------------

%% One client update after decoding (full weights reconstructed)
-record(fl_update, {
  client,               % atom - worker name
  round,                % integer - server round this update belongs to
  base_version,         % integer - global version the client trained from
  n = 1,                % number of samples (weighting)
  steps = 0,            % local steps (batches) performed
  loss,                 % last local loss | undefined
  final = false,        % true - client finished its stream (final sync)
  weights,              % {Binary, Type} full local weights (reconstructed)
  label_counts,         % [integer] | undefined (label_counts weighting)
  bytes = 0,            % uplink payload bytes (statistics)
  norm,                 % L2 norm of the update (weights - global) | undefined;
                        % set when the server aggregates by streaming (weights = undefined)
  global_loss,          % loss of the base global model on the client's first fresh batch | undefined
  global_accuracy       % accuracy of the same forward pass (classification) | undefined
}).

%% Client protocol state (owned by the worker process of an FL client)
-record(fl_client, {
  name,                 % this worker name
  collab,               % collaboration name (string)
  token,                % collaboration token (string)
  server,               % server (or aggregator) worker name
  sid,                  % server session id | undefined before join
  round = 0,            % round the next update belongs to
  version = -1,         % last applied global version
  joined = false,       % fl_join_ack received
  selected = true,      % participates in the current round (client sampling)
  sampling = false,     % server samples clients (fraction < 1)
  local_steps = ?FL_DEFAULT_LOCAL_STEPS,
  steps = 0,            % local steps since last global
  samples = 0,          % samples since last global
  last_loss,            % last local loss
  awaiting = none,      % none | global (sent an update, waiting) | join
  final_sent = false,   % final update already sent this phase
  final_pending = false,% stream ended while an update was unanswered: send the final one next
  base,                 % {Binary, Type} global weights the client started from
  residual,             % error feedback residual (topk / randk uplink) | undefined
  fresh = false,        % a global model was applied and no batch was trained on it yet
  global_loss,          % loss of the first batch trained on the current global model | undefined
  global_accuracy,      % accuracy of that batch's forward pass (classification backends) | undefined
  sent,                 % on_wait = continue: the weights of the unanswered update | undefined
  cfg = #{}             % client configuration received in fl_join_ack
}).

%% largest sample / step / label count an update may carry (nerlFedServer:valid_meta/1)
-define(FL_META_MAX_COUNT, 1.0e12).
%% largest model a sparse payload may densify to when the receiver has no model
%% of reference (nerlFedPayload:unpack/4): 2^28 elements (1 GiB as float)
-define(FL_MAX_SPARSE_DENSE_ELEMENTS, 268435456).

%% ---------------------------------------------------------------------------
%% round.mode buffered: asynchronous buffered aggregation (FedBuff, nerlFedBuffer)
%% ---------------------------------------------------------------------------
-define(FL_ROUND_MODES, ?COLLAB_ROUND_MODES).
-define(FL_STALENESS_WEIGHTINGS, ?COLLAB_STALENESS_WEIGHTINGS).
-define(FL_DEFAULT_ROUND_MODE, sync).
-define(FL_DEFAULT_BUFFER_SIZE, ?COLLAB_DEFAULT_BUFFER_SIZE).
-define(FL_DEFAULT_MAX_STALENESS, ?COLLAB_DEFAULT_MAX_STALENESS).
-define(FL_DEFAULT_STALENESS_WEIGHTING, polynomial).
-define(FL_DEFAULT_STALENESS_ALPHA, ?COLLAB_DEFAULT_STALENESS_ALPHA).
-define(FL_DEFAULT_STALENESS_HINGE, ?COLLAB_DEFAULT_STALENESS_HINGE).
%% Info keys of a buffered aggregation copied into the round record
-define(FL_BUFFER_REPORT_KEYS, [mode, buffer_size, buffered_updates, staleness_mean, staleness_max, dropped_stale]).

-endif.
