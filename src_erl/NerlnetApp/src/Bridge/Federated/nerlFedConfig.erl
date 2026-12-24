%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Collaboration configuration: parses the optional DC json section
%%% "collaborations" and the legacy per model fields (distributedSystemType,
%%% distributedSystemToken, distributedSystemArgs) into ONE normalized list of
%%% collaboration maps, validates it and resolves the role of each worker.
%%%
%%% Normalized collaboration (all keys atoms, worker names atoms):
%%%   #{name, paradigm, token, legacy, roles, strategy => #{name, params},
%%%     round => #{local_steps, weighting, final_sync, on_wait, buffer_batches},
%%%     participation => #{fraction, min_clients, deadline_ms, seed, unselected},
%%%     privacy => #{mode, clip_norm, noise_multiplier},
%%%     compression => #{uplink, downlink, delta, ratio, error_feedback},
%%%     topology => #{graph, degree, mix_every_steps, connections, final_consensus,
%%%                   consensus_tol, consensus_max_rounds, consensus_timeout_ms},
%%%     evaluation => #{eval_model}, warnings => [string()],
%%%     tiles => nerlTiles:spec()}     (fusion only, when the entry has "tiles")
%%% roles per paradigm:
%%%   federated    #{server => W, clients => [W]}
%%%   hierarchical #{server => W, aggregators => #{Agg => [W]}}
%%%   gossip       #{peers => [W]}
%%%   fusion       #{members => [W], fuser => W}
%%%
%%% Errors are raised as throw({nerlfed_config_error, Message}).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedConfig).
-author("David Leon").

-include("nerlFed.hrl").

%% DC level
-export([from_dc/1, parse_collaborations/2, legacy_collaborations/2]).
%% single entries
-export([parse_collaboration/2, parse_legacy_args/1, derive_token/1, validate/2]).
%% role resolution
-export([role_of/2, neighbours/2, metropolis_weights/2, client_cfg/1]).
%% helpers shared with other modules
-export([to_atom/1, to_string/1, error_message/1]).

-define(LEGACY_CLIENT_TYPES, ["1", "3", "5"]).
-define(LEGACY_SERVER_TYPES, ["2", "4", "6"]).

%%%===================================================================
%%% DC level
%%%===================================================================

%% @doc Build all collaborations of a DC json map (binary keys, as decoded by jsx).
%% Legacy fields are lowered into collaborations named "legacy_<token>".
-spec from_dc(map()) -> [map()].
from_dc(DCMap) when is_map(DCMap) ->
  WorkerShaList = [{to_atom(maps:get(<<"name">>, W)), to_string(maps:get(<<"model_sha">>, W, <<>>))}
                   || W <- maps:get(<<"workers">>, DCMap, [])],
  ShaToModel = maps:from_list([{to_string(K), V} || {K, V} <- maps:to_list(maps:get(<<"model_sha">>, DCMap, #{}))]),
  WorkerInfo = maps:from_list([{W, worker_info(maps:get(Sha, ShaToModel, #{}))} || {W, Sha} <- WorkerShaList]),
  Explicit = parse_collaborations(maps:get(?FL_KEY_COLLABORATIONS, DCMap, []), WorkerInfo),
  ExplicitWorkers = lists:append([collab_workers(C) || C <- Explicit]),
  check_no_legacy_conflict(Explicit, WorkerInfo),
  LegacyInfo = maps:without(ExplicitWorkers, WorkerInfo),
  Legacy = legacy_collaborations(lists:sort(maps:to_list(LegacyInfo)), WorkerInfo),
  All = Explicit ++ Legacy,
  check_unique_names(All),
  check_disjoint_workers(All),
  All.

%% @doc Parse the "collaborations" json list. WorkerInfo maps known worker names to
%% #{infra, type, token, args} (used for validation); pass #{} to skip checks.
-spec parse_collaborations(term(), map()) -> [map()].
parse_collaborations(List, WorkerInfo) when is_list(List) ->
  [parse_collaboration(Entry, WorkerInfo) || Entry <- List];
parse_collaborations(null, _WorkerInfo) -> [];
parse_collaborations(Other, _WorkerInfo) ->
  config_error("\"collaborations\" must be a list, got ~p", [Other]).

%% @doc Lower legacy distributedSystemType groups (per token) into collaborations.
%% WorkerInfoList = [{Worker, #{type, token, args, infra}}].
-spec legacy_collaborations([{atom(), map()}], map()) -> [map()].
legacy_collaborations(WorkerInfoList, AllWorkerInfo) ->
  Distributed = [{W, I} || {W, I = #{type := T}} <- WorkerInfoList,
                           lists:member(T, ?LEGACY_CLIENT_TYPES ++ ?LEGACY_SERVER_TYPES)],
  Tokens = lists:usort([token_of_legacy(W, I) || {W, I} <- Distributed]),
  [legacy_collaboration(Token, [{W, I} || {W, I} <- Distributed, token_of_legacy(W, I) =:= Token], AllWorkerInfo)
   || Token <- Tokens].

%%%===================================================================
%%% Single collaboration
%%%===================================================================

%% @doc Parse and validate one "collaborations" entry (binary keyed json map).
-spec parse_collaboration(map(), map()) -> map().
parse_collaboration(Entry, WorkerInfo) when is_map(Entry) ->
  Name = case maps:get(?FL_KEY_NAME, Entry, undefined) of
           undefined -> config_error("a collaboration entry has no \"name\": ~p", [Entry]);
           N -> non_empty_string(N, "collaboration name")
         end,
  Paradigm = enum(maps:get(?FL_KEY_PARADIGM, Entry, <<"federated">>), ?FL_PARADIGMS, Name, "paradigm"),
  Token = case maps:get(?FL_KEY_TOKEN, Entry, undefined) of
            undefined -> derive_token(Name);
            null -> derive_token(Name);
            <<>> -> derive_token(Name);
            T -> non_empty_string(T, "token")
          end,
  Topology = parse_topology(sub(Entry, ?FL_KEY_TOPOLOGY), Name),
  Roles = parse_roles(Paradigm, sub(Entry, ?FL_KEY_ROLES), Name),
  Collab0 = #{name => Name,
             paradigm => Paradigm,
             token => Token,
             legacy => false,
             roles => Roles,
             strategy => parse_strategy(Paradigm, sub(Entry, ?FL_KEY_STRATEGY), Name),
             round => parse_round(sub(Entry, ?FL_KEY_ROUND), Name),
             participation => parse_participation(sub(Entry, ?FL_KEY_PARTICIPATION), Name),
             privacy => parse_privacy(sub(Entry, ?FL_KEY_PRIVACY), Name),
             compression => parse_compression(sub(Entry, ?FL_KEY_COMPRESSION), Name),
             topology => Topology,
             evaluation => parse_evaluation(sub(Entry, ?FL_KEY_EVALUATION), Name),
             warnings => []},
  Collab = case parse_tiles(Paradigm, maps:get(?COLLAB_FIELD_TILES_BIN, Entry, undefined), Roles, Name) of
             none -> Collab0;
             Tiles -> Collab0#{tiles => Tiles}
           end,
  validate(Collab, WorkerInfo);
parse_collaboration(Entry, _WorkerInfo) ->
  config_error("a collaboration entry must be a json object, got ~p", [Entry]).

%% image tiles of the members of a fusion collaboration (nerlTiles)
parse_tiles(_Paradigm, undefined, _Roles, _Name) -> none;
parse_tiles(_Paradigm, null, _Roles, _Name) -> none;
parse_tiles(fusion, Json, #{members := Members}, Name) -> nerlTiles:parse(Json, Members, Name);
parse_tiles(Paradigm, _Json, _Roles, Name) ->
  config_error("collaboration ~s: tiles are supported by the fusion paradigm only (paradigm is ~p)", [Name, Paradigm]).

%% @doc Parse legacy "distributedSystemArgs" (k=v,k=v). "none", "" and
%% undefined mean defaults. Returns a map with string keys and values.
-spec parse_legacy_args(term()) -> #{string() => string()}.
parse_legacy_args(undefined) -> #{};
parse_legacy_args(null) -> #{};
parse_legacy_args(Args) when is_binary(Args) -> parse_legacy_args(binary_to_list(Args));
parse_legacy_args(Args) when is_list(Args) ->
  Trimmed = string:trim(Args),
  case string:lowercase(Trimmed) of
    "" -> #{};
    "none" -> #{};
    _ ->
      Pairs = [string:trim(P) || P <- string:split(Trimmed, ",", all), string:trim(P) =/= ""],
      maps:from_list([parse_kv(P) || P <- Pairs])
  end;
parse_legacy_args(Other) -> config_error("distributedSystemArgs must be a string, got ~p", [Other]).

%% @doc Default token of a collaboration: first 5 hex chars of sha256(name).
-spec derive_token(string()) -> string().
derive_token(Name) ->
  Hex = lists:flatten([io_lib:format("~2.16.0b", [B]) || <<B>> <= crypto:hash(sha256, to_string(Name))]),
  lists:sublist(Hex, ?FL_TOKEN_LENGTH).

%% @doc Validate a normalized collaboration. Raises on errors, returns the
%% collaboration with an updated `warnings` list.
-spec validate(map(), map()) -> map().
validate(Collab0 = #{name := Name, paradigm := Paradigm, roles := Roles}, WorkerInfo) ->
  Collab = validate_round_mode(Collab0),
  Workers = collab_workers(Collab),
  Dups = Workers -- lists:usort(Workers),
  Dups =:= [] orelse config_error("collaboration ~s: worker(s) ~p appear in more than one role", [Name, lists:usort(Dups)]),
  case map_size(WorkerInfo) of
    0 -> ok;
    _ ->
      Unknown = [W || W <- Workers, not maps:is_key(W, WorkerInfo)],
      Unknown =:= [] orelse config_error("collaboration ~s references unknown worker(s) ~p (not in \"workers\")", [Name, Unknown])
  end,
  validate_roles(Paradigm, Roles, Collab),
  validate_compression(Paradigm, Collab),
  New = warn_fedprox(Collab, WorkerInfo) ++ warn_central_dp(Collab) ++ warn_participation(Collab) ++ warn_strategy_params(Collab) ++ warn_round_mode(Collab),
  [?LOG_WARNING("collaboration ~s: ~s", [Name, W]) || W <- New],
  Collab#{warnings => maps:get(warnings, Collab, []) ++ New}.

%% delta only uplink codecs need a global model to refer to: gossip peers send full models
validate_compression(gossip, #{name := Name, compression := #{uplink := Uplink}}) ->
  lists:member(Uplink, ?FL_DELTA_ONLY_CODECS) andalso
    config_error("collaboration ~s: compression.uplink ~p sends deltas against a global model; "
                 "gossip peers exchange full models (use none, float16, bfloat16, int8 or int8_stochastic)", [Name, Uplink]),
  ok;
validate_compression(_Paradigm, _Collab) -> ok.

%%%===================================================================
%%% Role resolution
%%%===================================================================

%% @doc Role of a worker: none | {Role, Info, Collab} where Role is
%% server | client | aggregator | peer | member | fuser and Info a map
%% (server name, clients, parent, neighbours, ...).
-spec role_of(atom(), [map()]) -> none | {atom(), map(), map()}.
role_of(_Worker, []) -> none;
role_of(Worker, [Collab | Rest]) ->
  case role_in(Worker, Collab) of
    none -> role_of(Worker, Rest);
    {Role, Info} -> {Role, Info, Collab}
  end.

role_in(W, #{paradigm := federated, roles := #{server := S, clients := Cs}}) ->
  if W =:= S -> {server, #{clients => Cs}};
     true -> case lists:member(W, Cs) of
               true -> {client, #{server => S}};
               false -> none
             end
  end;
role_in(W, #{paradigm := hierarchical, roles := #{server := S, aggregators := Aggs}}) ->
  if W =:= S -> {server, #{clients => lists:sort(maps:keys(Aggs))}};
     true ->
       case maps:find(W, Aggs) of
         {ok, Children} -> {aggregator, #{parent => S, clients => Children}};
         error ->
           case [A || {A, Cs} <- maps:to_list(Aggs), lists:member(W, Cs)] of
             [Agg | _] -> {client, #{server => Agg}};
             [] -> none
           end
       end
  end;
role_in(W, Collab = #{paradigm := gossip, roles := #{peers := Peers}}) ->
  case lists:member(W, Peers) of
    true -> {peer, #{neighbours => neighbours(W, Collab), weights => metropolis_weights(W, Collab)}};
    false -> none
  end;
role_in(W, #{paradigm := fusion, roles := #{members := Ms, fuser := F}}) ->
  if W =:= F -> {fuser, #{members => Ms}};
     true -> case lists:member(W, Ms) of
               true -> {member, #{fuser => F}};
               false -> none
             end
  end;
role_in(_W, _Collab) -> none.

%% @doc Neighbours of a gossip peer according to the collaboration topology.
-spec neighbours(atom(), map()) -> [atom()].
neighbours(W, #{roles := #{peers := Peers}, topology := Topo}) ->
  adjacency(maps:get(graph, Topo, ring), W, Peers, Topo).

%% @doc Metropolis-Hastings mixing weights of a peer: #{Peer => w} including
%% itself, w_ij = 1 / (1 + max(d_i, d_j)), w_ii = 1 - sum_j w_ij (doubly stochastic).
-spec metropolis_weights(atom(), map()) -> #{atom() => float()}.
metropolis_weights(W, Collab) ->
  MyNeighbours = neighbours(W, Collab),
  Di = length(MyNeighbours),
  Ws = [{J, 1.0 / (1 + max(Di, length(neighbours(J, Collab))))} || J <- MyNeighbours],
  Self = 1.0 - lists:sum([X || {_, X} <- Ws]),
  maps:from_list([{W, Self} | Ws]).

%% @doc Client side configuration sent in fl_join_ack (subset of the collaboration).
-spec client_cfg(map()) -> map().
client_cfg(Collab = #{round := Round, compression := Comp, privacy := Priv, strategy := Strat,
                      participation := Part}) ->
  #{collaboration => maps:get(name, Collab),
    local_steps => maps:get(local_steps, Round),
    on_wait => maps:get(on_wait, Round),
    buffer_batches => maps:get(buffer_batches, Round),
    final_sync => maps:get(final_sync, Round),
    weighting => maps:get(weighting, Round),
    uplink => maps:get(uplink, Comp),
    downlink => maps:get(downlink, Comp),
    delta => maps:get(delta, Comp),
    ratio => maps:get(ratio, Comp, ?FL_DEFAULT_COMPRESSION_RATIO),
    error_feedback => maps:get(error_feedback, Comp, ?FL_DEFAULT_ERROR_FEEDBACK(maps:get(uplink, Comp))),
    privacy => Priv,
    strategy => maps:get(name, Strat),
    %% buffered mode (FedBuff): no client sampling, every active client trains
    sampling => maps:get(fraction, Part) < 1.0 andalso maps:get(mode, Round, ?FL_DEFAULT_ROUND_MODE) =/= buffered,
    round_mode => maps:get(mode, Round, ?FL_DEFAULT_ROUND_MODE),
    unselected => maps:get(unselected, Part, ?FL_DEFAULT_UNSELECTED),
    sync_timeout_ms => max(?FL_CLIENT_SYNC_TIMEOUT_MIN_MS, 3 * maps:get(deadline_ms, Part))}.

%%%===================================================================
%%% Internal - roles
%%%===================================================================

parse_roles(federated, Roles, Name) ->
  #{server => single_worker(Roles, <<"server">>, Name),
    clients => worker_list(maps:get(<<"clients">>, Roles, []), Name, "roles.clients")};
parse_roles(hierarchical, Roles, Name) ->
  AggsJson = maps:get(<<"aggregators">>, Roles, #{}),
  is_map(AggsJson) orelse config_error("collaboration ~s: roles.aggregators must be an object {aggregator: [workers]}", [Name]),
  #{server => single_worker(Roles, <<"server">>, Name),
    aggregators => maps:from_list([{to_atom(A), worker_list(Cs, Name, "roles.aggregators")} || {A, Cs} <- maps:to_list(AggsJson)])};
parse_roles(gossip, Roles, Name) ->
  #{peers => worker_list(maps:get(<<"peers">>, Roles, []), Name, "roles.peers")};
parse_roles(fusion, Roles, Name) ->
  #{members => worker_list(maps:get(<<"members">>, Roles, []), Name, "roles.members"),
    fuser => single_worker(Roles, <<"fuser">>, Name)}.

single_worker(Roles, Key, Name) ->
  case maps:get(Key, Roles, undefined) of
    undefined -> config_error("collaboration ~s: roles.~s is missing", [Name, Key]);
    [W] -> to_atom(W);
    W when is_binary(W), W =/= <<>> -> to_atom(W);
    Other -> config_error("collaboration ~s: roles.~s must name exactly one worker, got ~p", [Name, Key, Other])
  end.

worker_list(Bin, _Name, _Field) when is_binary(Bin) -> % "w1,w2" comma separated form
  [to_atom(string:trim(W)) || W <- string:split(binary_to_list(Bin), ",", all), string:trim(W) =/= ""];
worker_list(List, Name, Field) when is_list(List) ->
  case lists:all(fun(W) -> is_binary(W) orelse is_atom(W) end, List) of
    true -> [to_atom(W) || W <- List];
    false -> config_error("collaboration ~s: ~s must be a list of worker names, got ~p", [Name, Field, List])
  end;
worker_list(Other, Name, Field) -> config_error("collaboration ~s: ~s must be a list, got ~p", [Name, Field, Other]).

validate_roles(federated, #{server := S, clients := Cs}, #{name := Name}) ->
  Cs =/= [] orelse config_error("collaboration ~s: a federated collaboration needs at least one client", [Name]),
  lists:member(S, Cs) andalso config_error("collaboration ~s: the server ~p is also listed as a client", [Name, S]),
  ok;
validate_roles(hierarchical, #{server := S, aggregators := Aggs}, #{name := Name}) ->
  map_size(Aggs) > 0 orelse config_error("collaboration ~s: hierarchical needs at least one aggregator", [Name]),
  [Cs =/= [] orelse config_error("collaboration ~s: aggregator ~p has no clients", [Name, A]) || {A, Cs} <- maps:to_list(Aggs)],
  maps:is_key(S, Aggs) andalso config_error("collaboration ~s: the server ~p is also an aggregator", [Name, S]),
  ok;
validate_roles(gossip, #{peers := Peers}, Collab = #{name := Name, topology := Topo}) ->
  length(Peers) >= 2 orelse config_error("collaboration ~s: gossip needs at least two peers", [Name]),
  case maps:get(graph, Topo) of
    k_regular ->
      D = maps:get(degree, Topo),
      (D >= 1 andalso D < length(Peers)) orelse
        config_error("collaboration ~s: topology.degree must be in [1, peers-1], got ~p", [Name, D]);
    connection_map ->
      Isolated = [P || P <- Peers, neighbours(P, Collab) =:= []],
      Isolated =:= [] orelse config_error("collaboration ~s: peer(s) ~p have no neighbours in topology.connections", [Name, Isolated]);
    _ -> ok
  end,
  %% the final average reaches every peer only on a connected graph
  case maps:get(final_consensus, Topo, ?FL_DEFAULT_FINAL_CONSENSUS) of
    average ->
      [First | _] = Peers,
      Unreached = Peers -- reachable([First], Collab, []),
      Unreached =:= [] orelse
        config_error("collaboration ~s: topology.final_consensus average needs a connected graph: peer(s) ~0p cannot be reached from ~0p",
                     [Name, Unreached, First]);
    none -> ok
  end,
  ok;
validate_roles(fusion, #{members := Ms, fuser := F}, #{name := Name}) ->
  Ms =/= [] orelse config_error("collaboration ~s: fusion needs at least one member", [Name]),
  lists:member(F, Ms) andalso config_error("collaboration ~s: the fuser ~p is also a member", [Name, F]),
  ok.

%% peers reachable from Frontier through the gossip graph (breadth first)
reachable([], _Collab, Seen) -> Seen;
reachable([P | Rest], Collab, Seen) ->
  case lists:member(P, Seen) of
    true -> reachable(Rest, Collab, Seen);
    false -> reachable(Rest ++ neighbours(P, Collab), Collab, [P | Seen])
  end.

collab_workers(#{roles := Roles}) ->
  lists:append([case V of
                  L when is_list(L) -> L;
                  M when is_map(M) -> maps:keys(M) ++ lists:append(maps:values(M));
                  A when is_atom(A) -> [A]
                end || V <- maps:values(Roles)]).

%%%===================================================================
%%% Internal - sections
%%%===================================================================

parse_strategy(fusion, S, Name) ->
  Params = params(S, Name),
  Method = case maps:get(<<"name">>, S, undefined) of
             undefined -> maps:get(method, Params, atom_to_list(?FL_DEFAULT_FUSION_METHOD));
             N -> N
           end,
  #{name => enum(Method, ?FL_FUSION_METHODS, Name, "strategy.name (fusion)"), params => Params};
parse_strategy(_Paradigm, S, Name) ->
  Strategy = enum(maps:get(<<"name">>, S, atom_to_binary(?FL_DEFAULT_STRATEGY)), ?FL_STRATEGIES, Name, "strategy.name"),
  #{name => Strategy, params => strategy_params(Strategy, params(S, Name), Name)}.

%% Parameters of the aggregation strategies (src_py/apiServer/collaboration_params.py
%% applies the same rules with the same messages). Integers may be given as an
%% integral float ("f": 1.0 -> 1); a parameter a strategy does not use is kept
%% (warning, warn_strategy_params/1).
%%   fedprox                        mu >= 0 (clients' proximal coefficient)
%%   fedavgm                        server_lr > 0, momentum in [0, 1)
%%   fedadam, fedyogi, fedadagrad   server_lr > 0, beta1, beta2 in [0, 1), tau > 0
%%   trimmed_mean                   beta in [0, 0.5)
%%   krum                           f integer >= 0
%%   multi_krum                     f integer >= 0, m integer >= 1
strategy_param_specs(fedprox) -> #{mu => {number, {ge, 0}}};
strategy_param_specs(fedavgm) -> #{server_lr => {number, {gt, 0}}, momentum => {number, {range, 0, 1}}};
strategy_param_specs(S) when S =:= fedadam; S =:= fedyogi; S =:= fedadagrad ->
  #{server_lr => {number, {gt, 0}}, beta1 => {number, {range, 0, 1}}, beta2 => {number, {range, 0, 1}}, tau => {number, {gt, 0}}};
strategy_param_specs(trimmed_mean) -> #{beta => {number, {range, 0, 0.5}}};
strategy_param_specs(krum) -> #{f => {integer, {ge, 0}}};
strategy_param_specs(multi_krum) -> #{f => {integer, {ge, 0}}, m => {integer, {ge, 1}}};
strategy_param_specs(_Strategy) -> #{}.

strategy_params(Strategy, Params, Name) ->
  Specs = strategy_param_specs(Strategy),
  maps:map(fun(Key, Value) ->
             case maps:find(Key, Specs) of
               {ok, {Kind, Bound}} -> checked_value(Value, Kind, Bound, Name, "strategy.params." ++ atom_to_list(Key));
               error -> Value
             end
           end, Params).

%% Value as a number of Kind (integer | number) within Bound, or a configuration error
checked_value(Value, Kind, Bound, Name, Field) ->
  N = case {Kind, to_number(Value)} of
        {integer, {ok, X}} when is_integer(X) -> X;
        {integer, {ok, X}} when is_float(X), X == trunc(X) -> trunc(X);
        {integer, _} -> config_error("collaboration ~s: ~s must be an integer, got ~s", [Name, Field, show(Value)]);
        {number, {ok, X}} -> X;
        {number, error} -> config_error("collaboration ~s: ~s must be a number, got ~s", [Name, Field, show(Value)])
      end,
  case Bound of
    {ge, Min} when N >= Min -> N;
    {ge, Min} -> config_error("collaboration ~s: ~s must be >= ~s, got ~s", [Name, Field, show(Min), show(N)]);
    {gt, Min} when N > Min -> N;
    {gt, Min} -> config_error("collaboration ~s: ~s must be > ~s, got ~s", [Name, Field, show(Min), show(N)]);
    {range, Lo, Hi} when N >= Lo, N < Hi -> N;
    {range, Lo, Hi} -> config_error("collaboration ~s: ~s must be in [~s, ~s), got ~s", [Name, Field, show(Lo), show(Hi), show(N)])
  end.

%% a json value in a configuration message, written like the Python validator
%% does: numbers as they are, strings in double quotes, true / false / null
show(V) when is_integer(V) -> integer_to_list(V);
show(V) when is_float(V) -> float_to_list(V, [short]);
show(V) when is_binary(V) -> "\"" ++ binary_to_list(V) ++ "\"";
show(V) when is_atom(V) -> atom_to_list(V);
show(V) when is_list(V) ->
  case io_lib:printable_unicode_list(V) of
    true -> "\"" ++ V ++ "\"";
    false -> lists:flatten(io_lib:format("~0p", [V]))
  end;
show(V) -> lists:flatten(io_lib:format("~0p", [V])).

%% strategy parameters: binary keys become atoms, numeric strings become numbers
params(S, Name) ->
  case maps:get(?FL_KEY_PARAMS, S, #{}) of
    P when is_map(P) -> maps:from_list([{to_atom(K), param_value(V)} || {K, V} <- maps:to_list(P)]);
    null -> #{};
    Other -> config_error("collaboration ~s: strategy.params must be an object, got ~p", [Name, Other])
  end.

param_value(V) when is_binary(V) ->
  case to_number(V) of
    {ok, N} -> N;
    error -> binary_to_list(V)
  end;
param_value(V) -> V.

parse_round(R, Name) ->
  maps:merge(parse_round_mode(R, Name),
  #{local_steps => int(maps:get(<<"local_steps">>, R, ?FL_DEFAULT_LOCAL_STEPS), 1, Name, "round.local_steps"),
    weighting => weighting(enum(maps:get(<<"weighting">>, R, atom_to_binary(?FL_DEFAULT_WEIGHTING)), ?FL_WEIGHTINGS, Name, "round.weighting"), Name),
    final_sync => bool(maps:get(<<"final_sync">>, R, ?FL_DEFAULT_FINAL_SYNC), Name, "round.final_sync"),
    on_wait => enum(maps:get(<<"on_wait">>, R, atom_to_binary(?FL_DEFAULT_ON_WAIT)), ?FL_ON_WAIT_POLICIES, Name, "round.on_wait"),
    buffer_batches => int(maps:get(<<"buffer_batches">>, R, ?FL_DEFAULT_BUFFER_BATCHES), 0, Name, "round.buffer_batches")}).

%% round.mode (sync | buffered) and the keys of buffered aggregation (FedBuff,
%% nerlFedBuffer): buffer_size K >= 1, max_staleness >= 0, staleness_weighting
%% (polynomial | constant | hinge), staleness_alpha >= 0, staleness_hinge >= 0.
%% Present with their defaults in sync mode too (unused there).
parse_round_mode(R, Name) ->
  Mode = enum(maps:get(<<"mode">>, R, atom_to_binary(?FL_DEFAULT_ROUND_MODE)), ?FL_ROUND_MODES, Name, "round.mode"),
  K = checked_value(maps:get(<<"buffer_size">>, R, ?FL_DEFAULT_BUFFER_SIZE), integer, {ge, 1}, Name, "round.buffer_size"),
  MaxStaleness = checked_value(maps:get(<<"max_staleness">>, R, ?FL_DEFAULT_MAX_STALENESS), integer, {ge, 0}, Name, "round.max_staleness"),
  Weighting = enum(maps:get(<<"staleness_weighting">>, R, atom_to_binary(?FL_DEFAULT_STALENESS_WEIGHTING)),
                   ?FL_STALENESS_WEIGHTINGS, Name, "round.staleness_weighting"),
  Alpha = checked_value(maps:get(<<"staleness_alpha">>, R, ?FL_DEFAULT_STALENESS_ALPHA), number, {ge, 0}, Name, "round.staleness_alpha"),
  Hinge = checked_value(maps:get(<<"staleness_hinge">>, R, ?FL_DEFAULT_STALENESS_HINGE), integer, {ge, 0}, Name, "round.staleness_hinge"),
  #{mode => Mode, buffer_size => K, max_staleness => MaxStaleness, staleness_weighting => Weighting,
    staleness_alpha => float(Alpha), staleness_hinge => Hinge}.

%% round.mode buffered: federated collaborations with a linear strategy (the
%% staleness weighted mean of the buffered deltas defines the server step;
%% robust strategies need every update of one base model). FedAvg / FedProx
%% take a server learning rate in buffered mode (strategy.params.server_lr,
%% default 1.0, checked here). Returns the collaboration with checked params.
validate_round_mode(Collab = #{name := Name, paradigm := Paradigm, round := Round,
                               strategy := Strategy = #{name := S, params := Params}}) ->
  case maps:get(mode, Round, ?FL_DEFAULT_ROUND_MODE) of
    buffered ->
      Paradigm =:= federated orelse
        config_error("collaboration ~s: round.mode buffered is supported by the federated paradigm only (paradigm is ~p)", [Name, Paradigm]),
      Linear = buffered_strategies(),
      lists:member(S, Linear) orelse
        config_error("collaboration ~s: round.mode buffered needs a linear strategy (~s), got ~p",
                     [Name, lists:join(", ", [atom_to_list(L) || L <- Linear]), S]),
      Specs = buffered_param_specs(Collab),
      Checked = maps:map(fun(Key, Value) ->
                           case maps:find(Key, Specs) of
                             {ok, {Kind, Bound}} -> checked_value(Value, Kind, Bound, Name, "strategy.params." ++ atom_to_list(Key));
                             error -> Value
                           end
                         end, Params),
      Collab#{strategy => Strategy#{params => Checked}};
    _Sync -> Collab
  end;
validate_round_mode(Collab) -> Collab.

%% strategies whose new model only depends on the weighted mean of the updates
%% (nerlFedStrategy aggregate_mean/4): the ones buffered aggregation supports
buffered_strategies() ->
  [S || S <- ?FL_STRATEGIES,
        begin
          Mod = nerlFedStrategy:module_for(S),
          _ = code:ensure_loaded(Mod),
          erlang:function_exported(Mod, aggregate_mean, 4)
        end].

%% strategy parameters only buffered mode reads: the server learning rate of
%% FedAvg / FedProx (applied to the staleness weighted mean of the buffered deltas)
buffered_param_specs(#{round := #{mode := buffered}, strategy := #{name := S}}) when S =:= fedavg; S =:= fedprox ->
  #{server_lr => {number, {gt, 0}}};
buffered_param_specs(_Collab) -> #{}.

parse_participation(P, Name) ->
  Fraction = num(maps:get(<<"fraction">>, P, ?FL_DEFAULT_FRACTION), Name, "participation.fraction"),
  (Fraction > 0 andalso Fraction =< 1) orelse config_error("collaboration ~s: participation.fraction must be in (0, 1], got ~s", [Name, show(Fraction)]),
  #{fraction => float(Fraction),
    min_clients => int(maps:get(<<"min_clients">>, P, ?FL_DEFAULT_MIN_CLIENTS), 1, Name, "participation.min_clients"),
    deadline_ms => int(maps:get(<<"deadline_ms">>, P, ?FL_DEFAULT_DEADLINE_MS), 0, Name, "participation.deadline_ms"),
    seed => int(maps:get(<<"seed">>, P, ?FL_DEFAULT_SEED), 0, Name, "participation.seed"),
    unselected => enum(maps:get(<<"unselected">>, P, atom_to_binary(?FL_DEFAULT_UNSELECTED)), ?FL_UNSELECTED_POLICIES,
                       Name, "participation.unselected")}.

%% "label_counts" is accepted as an alias of "num_samples": the labelled samples
%% of a round are its samples (one-hot / class labels), so both give the same weights
weighting(label_counts, Name) ->
  ?LOG_INFO("collaboration ~s: round.weighting label_counts is an alias of num_samples (the labelled samples are the samples)", [Name]),
  num_samples;
weighting(Weighting, _Name) -> Weighting.

parse_privacy(P, Name) ->
  Clip = num(maps:get(<<"clip_norm">>, P, ?FL_DEFAULT_CLIP_NORM), Name, "privacy.clip_norm"),
  Clip > 0 orelse config_error("collaboration ~s: privacy.clip_norm must be > 0", [Name]),
  Noise = num(maps:get(<<"noise_multiplier">>, P, ?FL_DEFAULT_NOISE_MULTIPLIER), Name, "privacy.noise_multiplier"),
  Noise >= 0 orelse config_error("collaboration ~s: privacy.noise_multiplier must be >= 0", [Name]),
  #{mode => enum(maps:get(<<"mode">>, P, atom_to_binary(?FL_DEFAULT_PRIVACY_MODE)), ?FL_PRIVACY_MODES, Name, "privacy.mode"),
    clip_norm => float(Clip),
    noise_multiplier => float(Noise)}.

parse_compression(C, Name) ->
  Uplink = enum(maps:get(<<"uplink">>, C, atom_to_binary(?FL_DEFAULT_UPLINK)), ?FL_UPLINK_CODECS, Name, "compression.uplink"),
  Ratio = num(maps:get(?FL_KEY_COMPRESSION_RATIO, C, ?FL_DEFAULT_COMPRESSION_RATIO), Name, "compression.ratio"),
  (Ratio > 0 andalso Ratio =< 1) orelse config_error("collaboration ~s: compression.ratio must be in (0, 1], got ~p", [Name, Ratio]),
  ErrorFeedback = case maps:find(?FL_KEY_COMPRESSION_ERROR_FEEDBACK, C) of
                    {ok, EF} -> EF;
                    error -> maps:get(?FL_KEY_COMPRESSION_ERROR_FEEDBACK_ALT, C, ?FL_DEFAULT_ERROR_FEEDBACK(Uplink))
                  end,
  #{uplink => Uplink,
    downlink => enum(maps:get(<<"downlink">>, C, atom_to_binary(?FL_DEFAULT_DOWNLINK)), ?FL_DOWNLINK_CODECS, Name, "compression.downlink"),
    delta => bool(maps:get(<<"delta">>, C, ?FL_DEFAULT_DELTA), Name, "compression.delta"),
    ratio => float(Ratio),
    error_feedback => bool(ErrorFeedback, Name, "compression.errorFeedback")}.

parse_topology(T, Name) ->
  Connections = case maps:get(<<"connections">>, T, #{}) of
                  M when is_map(M) -> maps:from_list([{to_atom(K), worker_list(V, Name, "topology.connections")} || {K, V} <- maps:to_list(M)]);
                  _ -> config_error("collaboration ~s: topology.connections must be an object {peer: [peers]}", [Name])
                end,
  #{graph => enum(maps:get(<<"graph">>, T, atom_to_binary(?FL_DEFAULT_TOPOLOGY)), ?FL_TOPOLOGIES, Name, "topology.graph"),
    degree => int(maps:get(<<"degree">>, T, ?FL_DEFAULT_DEGREE), 1, Name, "topology.degree"),
    mix_every_steps => int(maps:get(<<"mix_every_steps">>, T, ?FL_DEFAULT_MIX_EVERY_STEPS), 1, Name, "topology.mix_every_steps"),
    connections => Connections,
    final_consensus => enum(maps:get(<<"final_consensus">>, T, atom_to_binary(?FL_DEFAULT_FINAL_CONSENSUS)),
                            ?FL_FINAL_CONSENSUS_MODES, Name, "topology.final_consensus"),
    consensus_tol => consensus_tol(maps:get(<<"consensus_tol">>, T, ?FL_DEFAULT_CONSENSUS_TOL), Name),
    consensus_max_rounds => int(maps:get(<<"consensus_max_rounds">>, T, ?FL_DEFAULT_CONSENSUS_MAX_ROUNDS), 1, Name,
                                "topology.consensus_max_rounds"),
    consensus_timeout_ms => int(maps:get(<<"consensus_timeout_ms">>, T, ?FL_DEFAULT_CONSENSUS_TIMEOUT_MS),
                                ?FL_MIN_CONSENSUS_TIMEOUT_MS, Name, "topology.consensus_timeout_ms")}.

%% topology.consensus_tol: the relative contraction of the peers' disagreement the final
%% consensus reaches, in (0, 1)
consensus_tol(V, Name) ->
  Tol = num(V, Name, "topology.consensus_tol"),
  (Tol > 0 andalso Tol < 1) orelse config_error("collaboration ~s: topology.consensus_tol must be in (0, 1), got ~p", [Name, Tol]),
  float(Tol).

parse_evaluation(E, Name) ->
  #{eval_model => enum(maps:get(<<"eval_model">>, E, atom_to_binary(?FL_DEFAULT_EVAL_MODEL)), ?FL_EVAL_MODELS, Name, "evaluation.eval_model")}.

%%%===================================================================
%%% Internal - topology
%%%===================================================================

adjacency(full, W, Peers, _Topo) -> Peers -- [W];
adjacency(ring, W, Peers, _Topo) -> ring_neighbours(W, Peers, 1);
adjacency(k_regular, W, Peers, Topo) ->
  %% ring lattice: connect to ceil(k/2) peers on each side (odd k rounds up)
  ring_neighbours(W, Peers, (maps:get(degree, Topo) + 1) div 2);
adjacency(connection_map, W, Peers, Topo) ->
  Conn = maps:get(connections, Topo, #{}),
  Out = maps:get(W, Conn, []),
  In = [P || {P, Ns} <- maps:to_list(Conn), lists:member(W, Ns)],
  [P || P <- lists:usort(Out ++ In), P =/= W, lists:member(P, Peers)].

ring_neighbours(W, Peers, Half) ->
  N = length(Peers),
  case index_of(W, Peers) of
    0 -> [];
    I ->
      Offsets = lists:append([[K, -K] || K <- lists:seq(1, Half)]),
      Idx = lists:usort([((I - 1 + Off + N * Half) rem N) + 1 || Off <- Offsets]),
      [lists:nth(J, Peers) || J <- Idx, J =/= I]
  end.

index_of(X, L) -> index_of(X, L, 1).
index_of(_X, [], _I) -> 0;
index_of(X, [X | _], I) -> I;
index_of(X, [_ | T], I) -> index_of(X, T, I + 1).

%%%===================================================================
%%% Internal - legacy lowering
%%%===================================================================

worker_info(Model) when is_map(Model) ->
  #{type => string:trim(to_string(maps:get(<<"distributedSystemType">>, Model, <<"0">>))),
    token => string:trim(to_string(maps:get(<<"distributedSystemToken">>, Model, <<>>))),
    args => maps:get(<<"distributedSystemArgs">>, Model, <<>>),
    infra => string:lowercase(string:trim(to_string(maps:get(<<"infraType">>, Model, <<"0">>))))}.

token_of_legacy(W, #{token := T}) ->
  case string:lowercase(T) of
    "" -> config_error("worker ~p has a federated distributedSystemType but no distributedSystemToken", [W]);
    "none" -> config_error("worker ~p has a federated distributedSystemType but distributedSystemToken is \"none\"", [W]);
    _ -> T
  end.

legacy_collaboration(Token, Members, AllWorkerInfo) ->
  Servers = lists:sort([W || {W, #{type := T}} <- Members, lists:member(T, ?LEGACY_SERVER_TYPES)]),
  Clients = lists:sort([W || {W, #{type := T}} <- Members, lists:member(T, ?LEGACY_CLIENT_TYPES)]),
  Server = case {Servers, Clients} of
             {[S], [_ | _]} -> S;
             {[], _} ->
               config_error("legacy federated token ~p: client(s) ~p have no server (distributedSystemType 2/4/6) with the same token - check distributedSystemToken of the server model", [Token, Clients]);
             {[_ | _], []} ->
               config_error("legacy federated token ~p: server(s) ~p have no client (distributedSystemType 1/3/5) with the same token - check distributedSystemToken of the client models", [Token, Servers]);
             {_, _} ->
               config_error("legacy federated token ~p: exactly one server is allowed per token, found ~p", [Token, Servers])
           end,
  ClientArgs = parse_legacy_args(maps:get(args, maps:get(hd(Clients), AllWorkerInfo))),
  Types = lists:usort([T || {_, #{type := T}} <- Members]),
  {Weighting, Warnings} =
    case {lists:member("3", Types) orelse lists:member("4", Types), lists:member("5", Types) orelse lists:member("6", Types)} of
      {true, _} -> {num_samples, []};   % weighted classification: label counts sum to the samples
      {false, true} -> {num_samples, ["legacy autoencoder federated types (5/6) run as sample weighted FedAvg"]};
      {false, false} -> {num_samples, []}
    end,
  Collab = #{name => "legacy_" ++ Token,
             paradigm => federated,
             token => Token,
             legacy => true,
             roles => #{server => Server, clients => Clients},
             strategy => #{name => fedavg, params => #{}},
             round => #{local_steps => legacy_local_steps(ClientArgs, Token), weighting => Weighting, final_sync => true,
                        on_wait => ?FL_DEFAULT_ON_WAIT, buffer_batches => ?FL_DEFAULT_BUFFER_BATCHES},
             participation => #{fraction => 1.0, min_clients => 1, deadline_ms => ?FL_DEFAULT_DEADLINE_MS, seed => ?FL_DEFAULT_SEED,
                                unselected => ?FL_DEFAULT_UNSELECTED},
             privacy => #{mode => none, clip_norm => ?FL_DEFAULT_CLIP_NORM, noise_multiplier => 0.0},
             compression => #{uplink => none, downlink => none, delta => false,
                              ratio => ?FL_DEFAULT_COMPRESSION_RATIO, error_feedback => false},
             topology => #{graph => ring, degree => ?FL_DEFAULT_DEGREE, mix_every_steps => ?FL_DEFAULT_MIX_EVERY_STEPS, connections => #{}},
             evaluation => #{eval_model => global},
             warnings => Warnings},
  validate(Collab, AllWorkerInfo).

legacy_local_steps(Args, Token) ->
  Raw = case maps:find("local_steps", Args) of
          {ok, V} -> V;
          error -> maps:get("SyncMaxCount", Args, integer_to_list(?FL_LEGACY_DEFAULT_SYNC_MAX_COUNT))
        end,
  case string:to_integer(Raw) of
    {N, ""} when N >= 1 -> N;
    _ -> config_error("legacy federated token ~p: SyncMaxCount/local_steps must be a positive integer, got ~p", [Token, Raw])
  end.

parse_kv(Pair) ->
  case string:split(Pair, "=") of
    [K, V] -> {string:trim(K), string:trim(V)};
    _ -> config_error("distributedSystemArgs entry ~p is not of the form key=value", [Pair])
  end.

check_no_legacy_conflict(Collabs, WorkerInfo) ->
  [case maps:get(W, WorkerInfo, #{type => "0"}) of
     #{type := T} when T =:= "0"; T =:= "" -> ok;
     #{type := T} ->
       config_error("worker ~p is in collaboration ~s but its model also sets distributedSystemType ~s - set it to 0 (the role comes from \"collaborations\")",
                    [W, maps:get(name, C), T])
   end || C <- Collabs, W <- collab_workers(C)],
  ok.

check_unique_names(Collabs) ->
  Names = [maps:get(name, C) || C <- Collabs],
  Dups = Names -- lists:usort(Names),
  Dups =:= [] orelse config_error("duplicate collaboration name(s) ~p", [lists:usort(Dups)]),
  ok.

check_disjoint_workers(Collabs) ->
  All = lists:append([lists:usort(collab_workers(C)) || C <- Collabs]),
  Dups = All -- lists:usort(All),
  Dups =:= [] orelse config_error("worker(s) ~p take part in more than one collaboration (one collaboration per worker is supported)", [lists:usort(Dups)]),
  ok.

%%%===================================================================
%%% Internal - warnings
%%%===================================================================

warn_fedprox(#{strategy := #{name := fedprox}, roles := Roles} = C, WorkerInfo) ->
  Onnx = [W || W <- trainers(C, Roles), is_onnx(maps:get(infra, maps:get(W, WorkerInfo, #{}), "0"))],
  case Onnx of
    [] -> [];
    _ -> [lists:flatten(io_lib:format("FedProx proximal term (mu) is applied by libtorch workers; ONNX Runtime worker(s) ~p train with plain FedAvg", [Onnx]))]
  end;
warn_fedprox(_C, _WorkerInfo) -> [].

%% strategy parameters the strategy does not use (kept, e.g. a typo or a left over)
warn_strategy_params(#{paradigm := fusion}) -> [];
warn_strategy_params(C = #{strategy := #{name := Strategy, params := Params}}) ->
  Known = maps:merge(strategy_param_specs(Strategy), buffered_param_specs(C)),
  [lists:flatten(io_lib:format("strategy.params ~s is not used by ~s", [K, Strategy]))
   || K <- lists:sort(maps:keys(Params)), not maps:is_key(K, Known)];
warn_strategy_params(_C) -> [].

warn_central_dp(#{privacy := #{mode := central}, round := #{weighting := Wt}}) when Wt =/= uniform ->
  ["central differential privacy averages clipped updates uniformly (fixed denominator); round.weighting is ignored"];
warn_central_dp(_C) -> [].

warn_participation(C) -> warn_min_clients(C) ++ warn_unselected(C).

%% round.mode buffered: client sampling does not apply, and a buffer larger than
%% the number of clients aggregates once every active client sent an update
warn_round_mode(C = #{round := #{mode := buffered, buffer_size := K}, participation := #{fraction := F}, roles := Roles}) ->
  N = length(trainers(C, Roles)),
  [W || W <- [F < 1.0 andalso "participation.fraction is ignored with round.mode buffered (every active client trains and sends updates)",
              K > N andalso lists:flatten(io_lib:format("round.buffer_size (~p) is larger than the number of clients (~p): "
                                                        "the buffer aggregates once every active client sent an update", [K, N]))],
        W =/= false];
warn_round_mode(_C) -> [].

warn_min_clients(#{participation := #{min_clients := Min}, paradigm := federated, roles := #{clients := Cs}}) when Min > length(Cs) ->
  [lists:flatten(io_lib:format("participation.min_clients (~p) is larger than the number of clients (~p): rounds that reach the deadline are skipped", [Min, length(Cs)]))];
warn_min_clients(_C) -> [].

%% every active client is selected with fraction 1.0
warn_unselected(#{participation := #{fraction := F, unselected := U}, paradigm := P})
  when F >= 1.0, U =/= ?FL_DEFAULT_UNSELECTED, (P =:= federated orelse P =:= hierarchical) ->
  [lists:flatten(io_lib:format("participation.unselected ~p has no effect with participation.fraction 1.0", [U]))];
warn_unselected(_C) -> [].

trainers(#{paradigm := federated}, #{clients := Cs}) -> Cs;
trainers(#{paradigm := hierarchical}, #{aggregators := Aggs}) -> lists:append(maps:values(Aggs));
trainers(_C, _Roles) -> [].

is_onnx(Infra) -> lists:member(Infra, ["onnx", "3"]).

%%%===================================================================
%%% Internal - value helpers
%%%===================================================================

sub(Entry, Key) ->
  case maps:get(Key, Entry, #{}) of
    M when is_map(M) -> M;
    null -> #{};
    Other -> config_error("collaboration field ~s must be an object, got ~p", [Key, Other])
  end.

enum(Value, Allowed, Name, Field) ->
  Str = string:lowercase(string:trim(to_string(Value))),
  case [A || A <- Allowed, atom_to_list(A) =:= Str] of
    [A] -> A;
    [] -> config_error("collaboration ~s: ~s ~0p is not one of ~0p", [Name, Field, Str, Allowed])
  end.

int(V, Min, Name, Field) ->
  N = case to_number(V) of
        {ok, X} when is_integer(X) -> X;
        {ok, X} when is_float(X), X == trunc(X) -> trunc(X);
        _ -> config_error("collaboration ~s: ~s must be an integer, got ~s", [Name, Field, show(V)])
      end,
  N >= Min orelse config_error("collaboration ~s: ~s must be >= ~p, got ~p", [Name, Field, Min, N]),
  N.

num(V, Name, Field) ->
  case to_number(V) of
    {ok, X} -> X;
    error -> config_error("collaboration ~s: ~s must be a number, got ~s", [Name, Field, show(V)])
  end.

bool(true, _N, _F) -> true;
bool(false, _N, _F) -> false;
bool(V, Name, Field) ->
  case string:lowercase(to_string(V)) of
    "true" -> true;
    "1" -> true;
    "false" -> false;
    "0" -> false;
    _ -> config_error("collaboration ~s: ~s must be true/false, got ~p", [Name, Field, V])
  end.

to_number(V) when is_number(V) -> {ok, V};
to_number(V) when is_binary(V) -> to_number(binary_to_list(V));
to_number(V) when is_list(V) ->
  S = string:trim(V),
  case string:to_integer(S) of
    {I, ""} -> {ok, I};
    _ ->
      case string:to_float(S) of
        {F, ""} -> {ok, F};
        _ ->
          %% exponent forms without a fraction ("1e-3") are not accepted by string:to_float
          case string:split(string:lowercase(S), "e") of
            [M, E] ->
              case {to_number(M), string:to_integer(E)} of
                {{ok, Mn}, {En, ""}} -> {ok, Mn * math:pow(10, En)};
                _ -> error
              end;
            _ -> error
          end
      end
  end;
to_number(_) -> error.

non_empty_string(V, What) ->
  S = string:trim(to_string(V)),
  S =/= "" orelse config_error("~s must not be empty", [What]),
  S.

%% @doc Convert a json value (binary / list / atom) to an atom.
to_atom(V) when is_atom(V) -> V;
to_atom(V) when is_binary(V) -> binary_to_atom(string:trim(V));
to_atom(V) when is_list(V) -> list_to_atom(string:trim(V)).

%% @doc Convert a json value to a string (list).
to_string(V) when is_binary(V) -> binary_to_list(V);
to_string(V) when is_atom(V) -> atom_to_list(V);
to_string(V) when is_integer(V) -> integer_to_list(V);
to_string(V) when is_float(V) -> float_to_list(V, [short]);
to_string(V) when is_list(V) -> V.

%% @doc Human readable message of a configuration error term.
error_message({nerlfed_config_error, Msg}) -> Msg;
error_message(Other) -> lists:flatten(io_lib:format("~p", [Other])).

config_error(Fmt, Args) ->
  throw({nerlfed_config_error, lists:flatten(io_lib:format(Fmt, Args))}).
