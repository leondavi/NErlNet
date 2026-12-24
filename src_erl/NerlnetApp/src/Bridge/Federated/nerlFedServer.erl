%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Round coordinator of a federated collaboration (gen_statem). One process
%%% per server (or hierarchical aggregator) worker; started by
%%% workerFederatedServer, linked to the worker.
%%%
%%% States:
%%%   registering      - no round open (no active client); fl_join opens a round
%%%   collecting       - round R open: waiting for the updates of its cohort
%%%   joining_parent   - aggregator only: its first child joined, waiting for
%%%                      the parent fl_join_ack (child joins are postponed)
%%%   awaiting_parent  - aggregator only: children aggregate sent up, waiting
%%%                      for the parent global model (at most the parent's
%%%                      client sync timeout: then the round is skipped and
%%%                      the children get the current model, so a lost
%%%                      fl_global never stalls the subtree)
%%% Aggregation and commit happen inside the event that completes a round.
%%%
%%% Round rules:
%%%   * cohort(R) = active clients sampled with participation.fraction/seed;
%%%     with fraction 1.0 clients joining during R are added to the cohort.
%%%   * the round aggregates when every cohort member reported or left, or when
%%%     the deadline fires with >= min_clients updates. Otherwise the round is
%%%     skipped and the same global version is re-sent so nobody blocks.
%%%   * malformed updates (other model dims, unknown payload, non numeric
%%%     meta) are rejected like stale ones: the sender gets the current model.
%%%   * idempotency key {Sid, Round, Client}: duplicates are ignored, stale
%%%     updates (older round / other session) are dropped and the sender gets
%%%     the current global model so it can continue.
%%%   * final sync: clients send their last update with final = true when their
%%%     stream ends; they leave the cohort after that round.
%%%   * phase_end closes the open round and resets all buffers.
%%%   * the coordinator is busy while it has active clients: env busy/done hooks
%%%     let the server worker's client wait for the collaboration to finish
%%%     before the phase ends (like a data stream).
%%%   * streaming aggregation (linear strategies: fedavg, fedprox, fedavgm,
%%%     fedadam, fedyogi, fedadagrad): every accepted update is added to a
%%%     native accumulator (nerlFedTensor acc_*) as it arrives - int8 and sparse
%%%     deltas without densifying them - and only its metadata is kept, so the
%%%     server memory is O(model) whatever the number of clients. Robust
%%%     strategies (median, trimmed_mean, krum, multi_krum) keep every update.
%%%
%%% Env (transport + model hooks, mocked by the unit tests):
%%%   #{send := fun(To, Msg), multicast => fun([To], Msg),
%%%     report => fun(RoundRecord :: map()), commit => fun(Global),
%%%     busy => fun(), done => fun()}
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedServer).
-author("David Leon").
-behaviour(gen_statem).

-include("nerlFed.hrl").

%% API
-export([start_link/1, deliver/2, phase_start/1, phase_end/1, get_global/1, status/1, stop/1]).
%% gen_statem callbacks
-export([init/1, callback_mode/0, handle_event/4, terminate/3, code_change/4]).

-record(srv, {
  name,                    % server worker name
  collab,                  % normalized collaboration map
  token,
  allowed = [],            % clients allowed by the configuration
  env,                     % transport / model hooks
  sid,                     % session id (per server process)
  round = 0,               % open (or next) round
  version = 0,             % global model version
  global,                  % {Binary, Type}
  strategy,                % nerlFedStrategy instance
  clients = #{},           % Client => #{active, final, samples, bytes_up, bytes_down}
  cohort = [],             % clients the open round waits for
  updates = #{},           % Client => #fl_update{} of the open round
  t_start = 0,             % open round start (us)
  parent,                  % aggregator: parent server name | undefined
  parent_sid,
  parent_round = 0,
  parent_version = -1,
  parent_cfg = #{},
  parent_joined = false,   % aggregator: member of the parent's collaboration
  parent_final = false,    % aggregator: the last update sent up was final
  busy = false,            % has active clients (env busy/done hooks)
  closing = false,         % phase_end received while awaiting the parent
  streaming = false,       % aggregate by streaming into acc (linear strategies)
  acc,                     % nerlFedTensor accumulator (double) | undefined
  acc_base_w = 0.0,        % total weight of the delta updates in acc (W * global added at the end)
  acc_total_w = 0.0,       % total weight of the updates in acc
  round_base,              % global model the open round started from (base of the streamed deltas)
  round_base_version,      % its version (an aggregator may adopt a parent model during the round)
  parent_residual,         % aggregator: error feedback residual of the uplink to the parent
  postponed_joins = [],    % clients whose fl_join is postponed (joining_parent / awaiting_parent)
  downlink_cache           % {Version, Payload}: the global model encoded for the downlink
}).

%%%===================================================================
%%% API
%%%===================================================================

%% @doc Args = #{name, collab, clients, initial_global, env, parent => undefined | atom(),
%%              streaming => boolean() (default: when the strategy supports it)}.
start_link(Args) -> gen_statem:start_link(?MODULE, Args, []).

%% @doc Deliver a protocol message (fl_join / fl_update / fl_leave / fl_global / fl_join_ack).
deliver(Pid, Msg) -> gen_statem:cast(Pid, {fl, Msg}).

%% @doc Training phase started on the server worker.
phase_start(Pid) -> gen_statem:cast(Pid, phase_start).

%% @doc Training phase ended on the server worker: close the round, reset buffers.
phase_end(Pid) -> gen_statem:cast(Pid, phase_end).

%% @doc {Version, Global}
get_global(Pid) -> gen_statem:call(Pid, get_global).

%% @doc Map with state name, round, version, cohort, active clients (tests / debugging).
status(Pid) -> gen_statem:call(Pid, status).

stop(Pid) -> gen_statem:stop(Pid).

%%%===================================================================
%%% gen_statem callbacks
%%%===================================================================

callback_mode() -> handle_event_function.

init(Args = #{name := Name, collab := Collab, initial_global := Global, env := Env}) ->
  Part = maps:get(participation, Collab),
  Ctx = #{fraction => maps:get(fraction, Part), seed => maps:get(seed, Part)},
  Data0 = #srv{name = Name,
              collab = Collab,
              token = maps:get(token, Collab),
              allowed = maps:get(clients, Args, []),
              env = Env,
              sid = erlang:unique_integer([positive]),
              global = Global,
              strategy = nerlFedStrategy:new(maps:get(strategy, Collab), Ctx),
              parent = maps:get(parent, Args, undefined)},
  Streaming = maps:get(streaming, Args, true) andalso nerlFedStrategy:streaming(Data0#srv.strategy),
  Data = Data0#srv{streaming = Streaming},
  ?LOG_INFO("[nerlFedServer] ~p coordinates collaboration ~s (~p clients, strategy ~p)",
            [Name, maps:get(name, Collab), length(Data#srv.allowed), maps:get(name, maps:get(strategy, Collab))]),
  {ok, registering, Data}.

%% ---- calls ------------------------------------------------------------------
handle_event({call, From}, get_global, _State, D) ->
  {keep_state_and_data, [{reply, From, {D#srv.version, D#srv.global}}]};
handle_event({call, From}, status, State, D) ->
  {keep_state_and_data, [{reply, From, #{state => State, round => D#srv.round, version => D#srv.version,
                                         cohort => D#srv.cohort, active => active_clients(D), sid => D#srv.sid,
                                         reported => lists:sort(maps:keys(D#srv.updates))}}]};

%% ---- phases -------------------------------------------------------------------
handle_event(cast, phase_start, awaiting_parent, D = #srv{closing = true}) ->
  %% the previous phase ended while waiting for the parent model and a new one
  %% starts before it came: complete that phase end now (leave the parent,
  %% reset the children); a late parent model is adopted in registering
  {next_state, registering, reset_phase(maybe_leave_parent(D#srv{round = D#srv.round + 1}))};
handle_event(cast, phase_start, _State, D) ->
  {keep_state, D#srv{closing = false}};

handle_event(cast, phase_end, awaiting_parent, D) ->
  {keep_state, D#srv{closing = true}};
handle_event(cast, phase_end, collecting, D) ->
  case close_round(D#srv{closing = true}, phase_end) of
    {awaiting_parent, D1} -> await_parent(D1);
    D1 -> {next_state, registering, reset_phase(maybe_leave_parent(D1#srv{round = D1#srv.round + 1}))}
  end;
handle_event(cast, phase_end, _State, D) ->
  {next_state, registering, reset_phase(maybe_leave_parent(D))};

%% ---- aggregator <-> parent ------------------------------------------------------
handle_event(state_timeout, retry_join, joining_parent, D) ->
  send_parent_join(D),
  {keep_state_and_data, [{state_timeout, ?FL_JOIN_RETRY_MS, retry_join}]};
handle_event(cast, {fl, {?FL_JOIN_ACK, _Token, _Parent, PSid, PVersion, Payload, PCfg}}, joining_parent, D) ->
  ?LOG_INFO("[nerlFedServer] aggregator ~p joined parent ~p (version ~p)", [D#srv.name, D#srv.parent, PVersion]),
  D1 = D#srv{parent_sid = PSid, parent_joined = true,
             parent_round = maps:get(round, PCfg, 0), parent_version = PVersion, parent_cfg = PCfg},
  case parent_model(Payload, D) of
    {ok, Global} ->
      commit_model(D, Global),
      {next_state, registering, D1#srv{global = Global, version = D#srv.version + 1}};
    error ->
      %% the session is kept: the children are served with the current model
      {next_state, registering, D1}
  end;
handle_event(cast, {fl, {?FL_GLOBAL, PSid, PRound, PVersion, Payload}}, awaiting_parent, D) ->
  case parent_model(Payload, D) of
    error -> keep_state_and_data;   % keep waiting (at most the parent timeout)
    {ok, Global} ->
      %% after a final update the parent retired this aggregator: join again when children come back
      D1 = D#srv{parent_sid = PSid, parent_round = PRound + 1, parent_version = PVersion,
                 parent_joined = not D#srv.parent_final},
      D2 = commit(D1, Global, #{strategy => parent}),
      case D2#srv.closing of
        true -> {next_state, registering, reset_phase(maybe_leave_parent(D2#srv{round = D2#srv.round + 1}))};
        false -> next_round(D2)
      end
  end;
handle_event(state_timeout, parent_timeout, awaiting_parent, D) ->
  %% the parent global model never came (lost message, parent gone): skip the
  %% round so the children do not wait forever; a later fl_global of the parent
  %% is adopted (clause below), a final update retired this aggregator
  ?LOG_WARNING("[nerlFedServer] aggregator ~p: no global model from parent ~p in ~p ms - round ~p skipped",
               [D#srv.name, D#srv.parent, parent_timeout_ms(D), D#srv.round]),
  D1 = skip_commit(D#srv{parent_joined = D#srv.parent_joined andalso not D#srv.parent_final}, parent_timeout),
  case D1#srv.closing of
    true -> {next_state, registering, reset_phase(maybe_leave_parent(D1#srv{round = D1#srv.round + 1}))};
    false -> next_round(D1)
  end;
handle_event(cast, {fl, {?FL_GLOBAL, PSid, PRound, PVersion, Payload}}, _State, D = #srv{parent = P})
  when P =/= undefined, PVersion > D#srv.parent_version ->
  %% the parent moved on without this aggregator (deadline): adopt its model
  case parent_model(Payload, D) of
    error -> keep_state_and_data;
    {ok, Global} ->
      commit_model(D, Global),
      {keep_state, D#srv{global = Global, version = D#srv.version + 1, parent_sid = PSid,
                         parent_round = PRound + 1, parent_version = PVersion}}
  end;
handle_event(cast, {fl, {?FL_ROUND_START, _PSid, PRound, _PVersion, _Cfg}}, _State, D = #srv{parent = P}) when P =/= undefined ->
  {keep_state, D#srv{parent_round = PRound}};
%% a child retries an unanswered fl_join every ?FL_JOIN_RETRY_MS: one postponed
%% copy per child is answered later, the retries are dropped (each answer
%% would carry the full model)
handle_event(cast, {fl, {?FL_JOIN, _Token, Client, _Meta}}, State, D) when State =:= joining_parent; State =:= awaiting_parent ->
  case lists:member(Client, D#srv.postponed_joins) of
    true -> keep_state_and_data;
    false -> {keep_state, D#srv{postponed_joins = [Client | D#srv.postponed_joins]}, [postpone]}
  end;
handle_event(cast, {fl, _Msg}, State, _D) when State =:= joining_parent; State =:= awaiting_parent ->
  {keep_state_and_data, [postpone]};

%% ---- clients ---------------------------------------------------------------------
handle_event(cast, {fl, {?FL_JOIN, Token, Client, _Meta}}, registering, D = #srv{parent = P, parent_joined = false})
  when P =/= undefined ->
  %% aggregator: the first child joins - join the parent first, then serve the child
  case join_allowed(Token, Client, D) of
    false -> keep_state_and_data;
    true -> send_parent_join(D),
            %% (the postponed join is retried in joining_parent, which records it)
            {next_state, joining_parent, D#srv{postponed_joins = []}, [postpone, {state_timeout, ?FL_JOIN_RETRY_MS, retry_join}]}
  end;
handle_event(cast, {fl, {?FL_JOIN, Token, Client, Meta}}, State, D) ->
  case join_allowed(Token, Client, D) of
    false -> keep_state_and_data;
    true ->
      D1 = send_join_ack(Client, register_client(Client, Meta, D)),
      case State of
        registering -> open_round(D1);
        collecting ->
          Fraction = maps:get(fraction, maps:get(participation, D#srv.collab)),
          Cohort = case Fraction >= 1.0 of
                     true -> lists:usort([Client | D1#srv.cohort]);
                     false -> D1#srv.cohort
                   end,
          {keep_state, D1#srv{cohort = Cohort}}
      end
  end;

handle_event(cast, {fl, {?FL_LEAVE, _Sid, Client, Reason}}, State, D) ->
  ?LOG_INFO("[nerlFedServer] ~p left (~p)", [Client, Reason]),
  D1 = set_client(Client, #{active => false, dropped => false}, D),
  D2 = D1#srv{cohort = D1#srv.cohort -- [Client]},
  case State of
    collecting -> check_complete(D2);
    _ -> {keep_state, D2}
  end;

handle_event(cast, {fl, {?FL_UPDATE, Sid, Round, BaseVersion, Client, Payload, Meta}}, State, D) when is_map(Meta) ->
  handle_update(State, Sid, Round, BaseVersion, Client, Payload, Meta, D);

handle_event(state_timeout, deadline, collecting, D) ->
  Min = maps:get(min_clients, maps:get(participation, D#srv.collab)),
  case map_size(D#srv.updates) >= Min of
    true -> after_close(close_round(D, deadline));
    false -> skip_round(D, deadline)
  end;

handle_event(cast, {fl, Msg}, _State, D) ->
  ?LOG_WARNING("[nerlFedServer] ~p ignored message ~p", [D#srv.name, ?FL_MSG_TAG(Msg)]),
  keep_state_and_data;
handle_event(EventType, Event, _State, D) ->
  ?LOG_WARNING("[nerlFedServer] ~p unexpected ~p event ~p", [D#srv.name, EventType, Event]),
  keep_state_and_data.

terminate(_Reason, _State, _D) -> ok.
code_change(_OldVsn, State, D, _Extra) -> {ok, State, D}.

%%%===================================================================
%%% Internal - updates and rounds
%%%===================================================================

handle_update(collecting, Sid, Round, BaseVersion, Client, Payload, Meta,
              D = #srv{sid = Sid, round = Round, version = Version}) ->
  Known = maps:is_key(Client, D#srv.clients),
  Duplicate = maps:is_key(Client, D#srv.updates),
  if
    not Known -> ?LOG_WARNING("[nerlFedServer] update from unregistered client ~p dropped", [Client]),
                 keep_state_and_data;
    Duplicate -> keep_state_and_data;
    BaseVersion =/= Version ->
      case catch nerlFedPayload:kind(Payload) of
        %% a delta of the model the round started from (an aggregator adopted a
        %% newer parent model since): rebuilt on that model like earlier deltas
        delta when BaseVersion =:= D#srv.round_base_version, D#srv.round_base =/= undefined ->
          accept_update(Round, BaseVersion, Client, Payload, Meta, D);
        delta -> stale(Client, D);   % a delta of another base cannot be rebuilt
        full -> accept_update(Round, BaseVersion, Client, Payload, Meta, D);
        _ -> reject_update(Client, bad_payload, D)
      end;
    true -> accept_update(Round, BaseVersion, Client, Payload, Meta, D)
  end;
handle_update(State, Sid, Round, _BaseVersion, Client, _Payload, Meta, D) ->
  %% wrong session, older round or no open round: the sender gets the current
  %% model; a final update of a client outside the round ends its participation.
  case Sid =:= D#srv.sid andalso Round > D#srv.round of
    true -> ?LOG_WARNING("[nerlFedServer] update of future round ~p from ~p dropped", [Round, Client]),
            keep_state_and_data;
    false ->
      D1 = case is_map(Meta) andalso maps:get(final, Meta, false) of
             true -> set_client(Client, #{active => false, final => true}, D);
             _ -> D % false, or meta from the network that is not valid
           end,
      Rejoin = State =:= registering andalso rejoins(Client, D1),
      case Rejoin andalso D1#srv.parent =/= undefined andalso not D1#srv.parent_joined of
        true ->
          %% aggregator outside the parent collaboration: join the parent first,
          %% the update is handled again (stale + new round) once it joined
          send_parent_join(D1),
          {next_state, joining_parent, D1#srv{postponed_joins = []}, [postpone, {state_timeout, ?FL_JOIN_RETRY_MS, retry_join}]};
        false ->
          {keep_state, D2} = stale(Client, D1),
          %% a removed straggler (every client was removed, no round is open)
          %% that is still alive comes back: open a round for it, otherwise its
          %% updates would be answered as stale forever (stale/2 told it to
          %% train for round D#srv.round, the round opened here)
          case Rejoin of
            true -> open_round(D2);
            false -> {keep_state, D2}
          end
      end
  end.

%% a registered client removed from the cohort for missing rounds (it never
%% left nor finished) - stale/2 re-activates it
rejoins(Client, D) ->
  case maps:find(Client, D#srv.clients) of
    {ok, #{active := false, final := false, dropped := true}} -> true;
    _ -> false
  end.

accept_update(Round, BaseVersion, Client, Payload, Meta, D0) ->
  case valid_meta(Meta) of
    false -> reject_update(Client, {bad_meta, Meta}, D0);
    true ->
      %% a payload that does not decode to the model dims must not take the
      %% coordinator down (and with it the server worker and its client)
      try decode_update(Round, BaseVersion, Client, Payload, Meta, D0) of
        {U, D} -> add_update(Client, U, D)
      catch
        Class:Reason -> reject_update(Client, {Class, Reason}, D0)
      end
  end.

decode_update(Round, BaseVersion, Client, Payload, Meta, D0 = #srv{global = Global = {_, Type}}) ->
  U0 = #fl_update{client = Client, round = Round, base_version = BaseVersion,
                  n = maps:get(n, Meta, 1), steps = maps:get(steps, Meta, 0), loss = maps:get(loss, Meta, undefined),
                  final = maps:get(final, Meta, false), global_loss = loss_meta(maps:get(global_loss, Meta, undefined)),
                  label_counts = maps:get(label_counts, Meta, undefined), bytes = nerlFedPayload:bytes(Payload)},
  case D0#srv.streaming of
    true ->
      {D1, Norm} = stream_update(U0, Payload, D0),
      {U0#fl_update{norm = Norm}, D1};
    false ->
      Base = case BaseVersion =:= D0#srv.round_base_version andalso D0#srv.round_base =/= undefined of
               true -> D0#srv.round_base;
               false -> Global
             end,
      Weights = nerlFedPayload:unpack(Payload, Base, Type),
      case nerlFedTensor:dims(Weights) =:= nerlFedTensor:dims(Global) of
        true ->
          %% the update norm here, inside the caller's try: non-finite weights
          %% (NaN / Inf) raise (native library) and the update is rejected,
          %% instead of raising in the aggregation of the round
          Norm = nerlFedTensor:distance(Weights, Global),
          is_float(Norm) orelse erlang:error({bad_norm, Norm}),
          {U0#fl_update{weights = Weights, norm = Norm}, D0};
        false -> erlang:error({dims_mismatch, nerlFedTensor:dims(Weights), nerlFedTensor:dims(Global)})
      end
  end.

%% update meta from the network: numbers where the aggregation computes with
%% them, non-negative and bounded (the coordinator sums them over rounds and
%% clients: a huge value would overflow float arithmetic outside the guards)
valid_meta(Meta) ->
  meta_count(maps:get(n, Meta, 1)) andalso meta_count(maps:get(steps, Meta, 0)) andalso
    is_boolean(maps:get(final, Meta, false)) andalso
    case maps:get(label_counts, Meta, undefined) of
      undefined -> true;
      Counts when is_list(Counts) -> lists:all(fun meta_count/1, Counts);
      _ -> false
    end.

meta_count(X) -> is_number(X) andalso X >= 0 andalso X =< ?FL_META_MAX_COUNT.

%% an optional loss reported by a client (observability only): a bounded number, else undefined
loss_meta(L) when is_float(L), abs(L) =< ?FL_META_MAX_COUNT -> L;
loss_meta(L) when is_integer(L), abs(L) =< ?FL_META_MAX_COUNT -> float(L);
loss_meta(_) -> undefined.

reject_update(Client, Reason, D) ->
  ?LOG_WARNING("[nerlFedServer] ~p: malformed update from ~p rejected: ~P", [D#srv.name, Client, Reason, 20]),
  stale(Client, D).

add_update(Client, U = #fl_update{bytes = Bytes}, D) ->
  Info = maps:get(Client, D#srv.clients),
  D2 = set_client(Client, #{bytes_up => maps:get(bytes_up, Info, 0) + Bytes,
                            samples => maps:get(samples, Info, 0) + U#fl_update.n,
                            final => U#fl_update.final}, D),
  check_complete(D2#srv{updates = maps:put(Client, U, D2#srv.updates),
                        cohort = lists:usort([Client | D2#srv.cohort])}).

%% Streaming aggregation: acc += W * update, W = raw weight of the update
%% (num_samples / label_counts / uniform; uniform with central privacy).
%% Delta payloads are added as they are (int8 / sparse blocks decoded inside
%% the accumulator) and W * global is added once when the round closes.
%% Returns {Data, UpdateNorm} (norm of weights - global, before clipping).
stream_update(U, Payload, D = #srv{global = Global = {_, Type}, collab = Collab}) ->
  Privacy = maps:get(privacy, Collab, #{mode => none}),
  Central = maps:get(mode, Privacy, none) =:= central,
  Weighting = case Central of
                true -> uniform;
                false -> maps:get(weighting, maps:get(round, Collab), ?FL_DEFAULT_WEIGHTING)
              end,
  [Raw] = nerlFedStrategy:update_weights([U], Weighting),
  W = max(Raw, ?FL_ACC_MIN_WEIGHT),
  Acc0 = case D#srv.acc of
           undefined -> nerlFedTensor:acc_new(nerlFedTensor:dims(Global), double);
           A -> A
         end,
  %% the model the round started from (W * RoundBase is added when the round
  %% closes) and the model the update refers to: the current global model for a
  %% delta of a newer version (an aggregator adopted a parent model during the
  %% round and the client joined or got it since), otherwise the round's model
  RoundBase = round_base(D),
  NewBase = U#fl_update.base_version =:= D#srv.version andalso D#srv.version =/= D#srv.round_base_version,
  UpdateBase = case NewBase of
                 true -> Global;
                 false -> RoundBase
               end,
  {Acc, BaseW, Norm} =
    case {Central, nerlFedPayload:kind(Payload)} of
      {true, _} ->
        %% DP-FedAvg: clip every delta (to the round's model) to clip_norm before adding it
        Delta = nerlFedTensor:sub(nerlFedPayload:unpack(Payload, UpdateBase, Type), RoundBase),
        {Clipped, N} = nerlFedPrivacy:clip(Delta, maps:get(clip_norm, Privacy)),
        {A1, _} = nerlFedTensor:acc_add(Acc0, Clipped, W),
        {A1, W, N};
      {false, delta} when NewBase ->
        %% rebuilt on its own base now: W * Global is not added at the round close
        {A1, delta, N} = nerlFedPayload:accumulate(Payload, Acc0, W),
        {A2, _} = nerlFedTensor:acc_add(A1, Global, W),
        {A2, 0.0, N};
      {false, delta} ->
        {A1, delta, N} = nerlFedPayload:accumulate(Payload, Acc0, W),
        {A1, W, N};
      {false, full} ->
        Weights = nerlFedPayload:unpack(Payload, Global, Type),
        {A1, _} = nerlFedTensor:acc_add(Acc0, Weights, W),
        {A1, 0.0, nerlFedTensor:distance(Weights, Global)}
    end,
  {D#srv{acc = Acc, acc_base_w = D#srv.acc_base_w + BaseW, acc_total_w = D#srv.acc_total_w + W}, Norm}.

%% weighted mean of the streamed client models (double). Central DP: every
%% update has the same weight W and is a clipped delta, the sum is divided by
%% the fixed denominator max(updates, cohort) (scale the totals by Den / K).
%% The deltas are rebuilt on the model the round started from: an aggregator may
%% adopt a newer parent model while its round is open (batch aggregation
%% rebuilds every delta on arrival, before that).
stream_mean(D = #srv{acc = Acc, acc_base_w = BaseW0, acc_total_w = TotalW0, collab = Collab}) ->
  Base = round_base(D),
  K = map_size(D#srv.updates),
  Factor = case maps:get(mode, maps:get(privacy, Collab, #{mode => none}), none) of
             central when K > 0 -> max(K, length(D#srv.cohort)) / K;
             _ -> 1.0
           end,
  BaseW = BaseW0 * Factor,
  Acc1 = case BaseW > 0 of
           true -> element(1, nerlFedTensor:acc_add(Acc, Base, BaseW));
           false -> Acc
         end,
  nerlFedTensor:acc_result(Acc1, 1.0 / (TotalW0 * Factor)).

%% the global model the open round started from
round_base(#srv{round_base = undefined, global = Global}) -> Global;
round_base(#srv{round_base = RoundBase}) -> RoundBase.

%% empty accumulator for a new round (the native one keeps its memory)
reset_stream(D = #srv{acc = undefined}) ->
  D#srv{acc_base_w = 0.0, acc_total_w = 0.0, round_base = D#srv.global, round_base_version = D#srv.version};
reset_stream(D = #srv{acc = Acc}) ->
  D#srv{acc = nerlFedTensor:acc_reset(Acc), acc_base_w = 0.0, acc_total_w = 0.0, round_base = D#srv.global,
        round_base_version = D#srv.version}.

%% aggregate when every cohort member reported or left
check_complete(D = #srv{cohort = Cohort, updates = Updates}) ->
  Pending = [C || C <- Cohort, not maps:is_key(C, Updates), is_active(C, D)],
  case {Pending, map_size(Updates)} of
    {[], 0} ->
      case active_clients(D) of
        [] -> {next_state, registering, set_busy(false, D#srv{cohort = []})};
        _ -> next_round(D)
      end;
    {[], _} -> after_close(close_round(D, complete));
    _ -> {keep_state, D}
  end.

%% Aggregates the open round. Returns the new data, or {awaiting_parent, D}
%% for an aggregator that forwarded its children aggregate to the parent.
close_round(D = #srv{updates = Updates}, _Why) when map_size(Updates) =:= 0 ->
  D;
close_round(D = #srv{parent = undefined}, Why) ->
  case aggregate(D) of
    {ok, NewGlobal, D1, Info} -> commit(D1, NewGlobal, Info#{closed_by => Why});
    {skip, Reason, D1} -> skip_commit(D1, Reason)
  end;
close_round(D, Why) ->
  case aggregate(D) of
    {ok, ChildrenGlobal, D1, _Info} ->
      Updates = maps:values(D#srv.updates),
      Final = D#srv.closing orelse
                [] =:= [C || C <- active_clients(D), not maps:get(final, maps:get(C, D#srv.clients), false)],
      Cfg = D#srv.parent_cfg,
      Seed = nerlFedPrivacy:seed(erlang:phash2(D#srv.token), D#srv.parent_round, D#srv.name) bxor ?FL_CODEC_SEED_SALT,
      {Payload, Residual} = nerlFedPayload:pack(ChildrenGlobal, D#srv.global, maps:get(uplink, Cfg, none), maps:get(delta, Cfg, false),
                                                nerlFedPayload:opts(Cfg, Seed, D#srv.parent_residual)),
      Meta0 = #{n => lists:sum([U#fl_update.n || U <- Updates]), steps => lists:sum([U#fl_update.steps || U <- Updates]),
                loss => mean_loss(Updates), final => Final, aggregated => length(Updates), closed_by => Why},
      Meta = case global_loss(Updates) of
               null -> Meta0;
               GlobalLoss -> Meta0#{global_loss => GlobalLoss}
             end,
      send(D#srv.parent, {?FL_UPDATE, D#srv.parent_sid, D#srv.parent_round, D#srv.parent_version, D#srv.name, Payload, Meta}, D1),
      {awaiting_parent, D1#srv{parent_final = Final, parent_residual = Residual}};
    {skip, Reason, D1} -> skip_commit(D1, Reason)
  end.

after_close({awaiting_parent, D}) -> await_parent(D);
after_close(D) -> next_round(D).

%% aggregator: a model of the parent (remote input) decoded in the type of the
%% current global model; one that does not decode or has other dims is
%% ignored ({ok, Global} | error): committing it would fail in the backend
%% and end the coordinator, its worker and the worker's client (linked)
parent_model(Payload, D = #srv{global = Current = {_, Type}}) ->
  try nerlFedPayload:unpack(Payload, Current, Type) of
    Global ->
      case nerlFedTensor:dims(Global) =:= nerlFedTensor:dims(Current) of
        true -> {ok, Global};
        false -> parent_model_ignored(D, {dims_mismatch, nerlFedTensor:dims(Global), nerlFedTensor:dims(Current)})
      end
  catch Class:Reason -> parent_model_ignored(D, {Class, Reason})
  end.

parent_model_ignored(D, Reason) ->
  ?LOG_WARNING("[nerlFedServer] aggregator ~p ignored a model of parent ~p: ~P", [D#srv.name, D#srv.parent, Reason, 12]),
  error.

%% aggregator: wait for the parent global model, at most the client sync
%% timeout of the parent collaboration (like any client of the parent)
await_parent(D) ->
  {next_state, awaiting_parent, D#srv{postponed_joins = []}, [{state_timeout, parent_timeout_ms(D), parent_timeout}]}.

parent_timeout_ms(#srv{parent_cfg = Cfg}) ->
  maps:get(sync_timeout_ms, Cfg, ?FL_CLIENT_SYNC_TIMEOUT_MIN_MS).

aggregate(D = #srv{updates = Updates, strategy = S, collab = Collab}) ->
  Part = maps:get(participation, Collab),
  Ctx = #{round => D#srv.round,
          weighting => maps:get(weighting, maps:get(round, Collab)),
          privacy => maps:get(privacy, Collab),
          seed => maps:get(seed, Part),
          fraction => maps:get(fraction, Part),
          expected_clients => length(D#srv.cohort)},
  Sorted = lists:keysort(#fl_update.client, maps:values(Updates)),
  Result = case D#srv.streaming of
             true -> nerlFedStrategy:aggregate_mean(Sorted, stream_mean(D), D#srv.global, S, Ctx);
             false -> nerlFedStrategy:aggregate(Sorted, D#srv.global, S, Ctx)
           end,
  case Result of
    {ok, G, S1, Info} -> {ok, G, D#srv{strategy = S1}, Info};
    {skip, Reason, S1} -> {skip, Reason, D#srv{strategy = S1}}
  end.

%% new global model: set it, broadcast it, report the round
commit(D = #srv{round = Round}, NewGlobal, Info) ->
  commit_model(D, NewGlobal),
  D1 = D#srv{global = NewGlobal, version = D#srv.version + 1,
             strategy = nerlFedStrategy:on_global(D#srv.strategy, NewGlobal, #{})},
  {BytesDown, D2} = broadcast_global(D1, Round),
  report(D2, Info, BytesDown, false),
  retire_finals(track_stragglers(D2)).

%% the round produced no new model: re-send the current one so nobody blocks
skip_commit(D = #srv{round = Round}, Reason) ->
  {BytesDown, D1} = broadcast_global(D, Round),
  report(D1, #{skip_reason => Reason}, BytesDown, true),
  retire_finals(track_stragglers(D1)).

skip_round(D, Why) ->
  ?LOG_WARNING("[nerlFedServer] ~p skips round ~p (~p, ~p/~p updates)",
               [D#srv.name, D#srv.round, Why, map_size(D#srv.updates), length(D#srv.cohort)]),
  next_round(skip_commit(D, Why)).

%% open the next round (or go back to registering without active clients)
next_round(D) ->
  D1 = D#srv{round = D#srv.round + 1, updates = #{}},
  case active_clients(D1) of
    [] -> {next_state, registering, set_busy(false, D1#srv{cohort = []})};
    _ -> open_round(D1)
  end.

open_round(D = #srv{collab = Collab, round = Round}) ->
  Part = maps:get(participation, Collab),
  {Cohort, S1} = nerlFedStrategy:configure_round(D#srv.strategy, Round, active_clients(D),
                                                  #{fraction => maps:get(fraction, Part), seed => maps:get(seed, Part)}),
  D1 = set_busy(true, reset_stream(D#srv{cohort = Cohort, strategy = S1, updates = #{}, t_start = now_us()})),
  case maps:get(fraction, Part) < 1.0 of
    true -> [send(C, {?FL_ROUND_START, D#srv.sid, Round, D#srv.version, #{selected => true}}, D1) || C <- Cohort];
    false -> ok
  end,
  {next_state, collecting, D1, deadline_action(Part)}.

deadline_action(#{deadline_ms := 0}) -> [];
deadline_action(#{deadline_ms := Ms}) -> [{state_timeout, Ms, deadline}].

%% a cohort member that misses ?FL_MAX_MISSED_ROUNDS consecutive rounds is
%% considered gone (inactive); any later update re-activates it
track_stragglers(D = #srv{cohort = Cohort, updates = Updates}) ->
  lists:foldl(fun(C, Acc) ->
                case maps:find(C, Acc#srv.clients) of
                  {ok, Info} ->
                    case maps:is_key(C, Updates) of
                      true -> set_client(C, #{missed => 0}, Acc);
                      false ->
                        Missed = maps:get(missed, Info, 0) + 1,
                        case Missed >= ?FL_MAX_MISSED_ROUNDS of
                          true -> ?LOG_WARNING("[nerlFedServer] ~p: ~p missed ~p rounds - removed from the cohort", [Acc#srv.name, C, Missed]),
                                  set_client(C, #{missed => 0, active => false, dropped => true}, Acc);
                          false -> set_client(C, #{missed => Missed}, Acc)
                        end
                    end;
                  error -> Acc
                end
              end, D, Cohort).

%% clients that sent their final update leave the collaboration (until they join again)
retire_finals(D = #srv{clients = Clients}) ->
  D#srv{clients = maps:map(fun(_C, I = #{final := true}) -> I#{active => false};
                              (_C, I) -> I
                           end, Clients)}.

reset_phase(D0) ->
  D = #srv{clients = Clients} = set_busy(false, reset_stream(D0)),
  D#srv{clients = maps:map(fun(_C, I) -> I#{active => false, final => false, dropped => false} end, Clients),
        cohort = [], updates = #{}, closing = false}.

%%%===================================================================
%%% Internal - clients
%%%===================================================================

join_allowed(Token, Client, D = #srv{token = MyToken, allowed = Allowed}) ->
  if
    Token =/= MyToken ->
      ?LOG_WARNING("[nerlFedServer] ~p: join of ~p with token ~p rejected (collaboration token is ~p)",
                   [D#srv.name, Client, Token, MyToken]),
      false;
    Allowed =/= [] ->
      case lists:member(Client, Allowed) of
        true -> true;
        false -> ?LOG_WARNING("[nerlFedServer] ~p: ~p is not a client of collaboration ~s",
                              [D#srv.name, Client, maps:get(name, D#srv.collab)]),
                 false
      end;
    true -> true
  end.

register_client(Client, Meta, D) ->
  Info = maps:get(Client, D#srv.clients, #{samples => 0, bytes_up => 0, bytes_down => 0}),
  D#srv{clients = maps:put(Client, maps:merge(Info, #{active => true, final => false, dropped => false, meta => Meta}), D#srv.clients)}.

set_client(Client, Fields, D) ->
  case maps:find(Client, D#srv.clients) of
    {ok, Info} -> D#srv{clients = maps:put(Client, maps:merge(Info, Fields), D#srv.clients)};
    error -> D
  end.

is_active(C, D) ->
  case maps:find(C, D#srv.clients) of
    {ok, #{active := A}} -> A;
    error -> false
  end.

active_clients(D) -> lists:sort([C || {C, #{active := true}} <- maps:to_list(D#srv.clients)]).

send_join_ack(Client, D0 = #srv{collab = Collab}) ->
  {Payload, D} = downlink_payload(D0),
  Cfg = maps:merge(nerlFedConfig:client_cfg(Collab), #{round => D#srv.round, version => D#srv.version}),
  send(Client, {?FL_JOIN_ACK, D#srv.token, D#srv.name, D#srv.sid, D#srv.version, Payload, Cfg}, D),
  add_bytes_down([Client], nerlFedPayload:bytes(Payload), D).

stale(Client, D0 = #srv{round = Round}) ->
  %% a removed straggler that is still alive comes back for the next round
  D = case maps:find(Client, D0#srv.clients) of
        {ok, #{active := false, final := false}} -> set_client(Client, #{active => true, missed => 0, dropped => false}, D0);
        _ -> D0
      end,
  {Payload, D1} = downlink_payload(D),
  send(Client, {?FL_GLOBAL, D1#srv.sid, Round - 1, D1#srv.version, Payload}, D1),
  {keep_state, add_bytes_down([Client], nerlFedPayload:bytes(Payload), D1)}.

%% fl_global to every active client and every reporter of the round; returns {Bytes, Data}
broadcast_global(D0, Round) ->
  Targets = lists:usort(active_clients(D0) ++ maps:keys(D0#srv.updates)),
  case Targets of
    [] -> {0, D0};
    _ ->
      {Payload, D} = downlink_payload(D0),
      multicast(Targets, {?FL_GLOBAL, D#srv.sid, Round, D#srv.version, Payload}, D),
      {nerlFedPayload:bytes(Payload) * length(Targets), D}
  end.

%% the global model encoded for the downlink, once per version (join acks and
%% stale answers re-send it to one client at a time); returns {Payload, Data}
downlink_payload(D = #srv{version = V, downlink_cache = {V, Payload}}) -> {Payload, D};
downlink_payload(D = #srv{collab = Collab, version = V}) ->
  Payload = nerlFedPayload:pack(D#srv.global, undefined, maps:get(downlink, maps:get(compression, Collab)), false),
  {Payload, D#srv{downlink_cache = {V, Payload}}}.

add_bytes_down(Clients, Bytes, D) ->
  lists:foldl(fun(C, Acc) ->
                case maps:find(C, Acc#srv.clients) of
                  {ok, I} -> set_client(C, #{bytes_down => maps:get(bytes_down, I, 0) + Bytes}, Acc);
                  error -> Acc
                end
              end, D, Clients).

send_parent_join(D = #srv{parent = Parent, name = Name, token = Token}) ->
  send(Parent, {?FL_JOIN, Token, Name, #{role => aggregator, children => D#srv.allowed}}, D).

%% aggregator leaving the parent collaboration (phase end); returns the new data
maybe_leave_parent(D = #srv{parent = Parent, parent_sid = PSid, parent_joined = true}) when Parent =/= undefined ->
  send(Parent, {?FL_LEAVE, PSid, D#srv.name, phase_end}, D),
  D#srv{parent_joined = false};
maybe_leave_parent(D) -> D#srv{parent_joined = false}.

%% env busy / done hooks on transitions only
set_busy(Busy, D = #srv{busy = Busy}) -> D;
set_busy(Busy, D = #srv{env = Env}) ->
  Hook = case Busy of true -> busy; false -> done end,
  case maps:find(Hook, Env) of
    {ok, F} -> F();
    error -> ok
  end,
  D#srv{busy = Busy}.

%%%===================================================================
%%% Internal - env hooks
%%%===================================================================

send(To, Msg, #srv{env = #{send := Send}}) -> Send(To, Msg).

multicast(To, Msg, #srv{env = Env = #{send := Send}}) ->
  case maps:find(multicast, Env) of
    {ok, Multicast} -> Multicast(To, Msg);
    error -> [Send(T, Msg) || T <- To]
  end.

commit_model(#srv{env = Env}, Global) ->
  case maps:find(commit, Env) of
    {ok, Commit} -> Commit(Global);
    error -> ok
  end.

report(D = #srv{env = Env, collab = Collab, updates = UpdatesMap}, Info, BytesDown, Skipped) ->
  Updates = maps:values(UpdatesMap),
  Participants = lists:sort([U#fl_update.client || U <- Updates]),
  Record0 = #{collaboration => list_to_binary(maps:get(name, Collab)),
             server => D#srv.name,
             %% a hierarchical aggregator numbers its own rounds: its records must not
             %% replace the collaboration's (the root server's) records of the same round
             role => case D#srv.parent of undefined -> server; _ -> aggregator end,
             round => D#srv.round,
             version => D#srv.version,
             t_start_us => D#srv.t_start,
             t_end_us => now_us(),
             participants => Participants,
             stragglers => lists:sort(D#srv.cohort -- Participants),
             samples => lists:sum([U#fl_update.n || U <- Updates]),
             bytes_up => lists:sum([U#fl_update.bytes || U <- Updates]),
             bytes_down => BytesDown,
             update_norms => maps:get(update_norms, Info, #{}),
             strategy => maps:get(strategy, Info, maps:get(name, maps:get(strategy, Collab))),
             mean_loss => mean_loss(Updates),
             %% federated evaluation: sample weighted loss of the model this round
             %% started from (version - 1 after a commit) on the clients' next fresh batch
             global_loss => global_loss(Updates),
             client_loss => maps:from_list([{C, L} || #fl_update{client = C, loss = L} <- Updates, is_number(L)]),
             skipped => Skipped},
  %% strategy details (closed_by, skip_reason, pseudo_gradient_norm, fallback,
  %% selected, trimmed_per_side) when the strategy / round produced them
  Record = maps:merge(Record0, maps:map(fun(_K, V) -> json_value(V) end, maps:with(?FL_REPORT_INFO_KEYS, Info))),
  case maps:find(report, Env) of
    {ok, Report} -> Report(Record);
    error -> ok
  end.

%% a strategy detail as a json value (the record is encoded with jsx)
json_value(V) when is_atom(V); is_number(V); is_binary(V) -> V;
json_value(V) when is_list(V) -> [json_value(E) || E <- V];
json_value(V) -> iolist_to_binary(io_lib:format("~0p", [V])).

%% sample weighted mean of the reported global model losses (uniform when no samples) | null
global_loss(Updates) ->
  case [{float(max(N, 0)), L} || #fl_update{n = N, global_loss = L} <- Updates, is_number(L)] of
    [] -> null;
    Pairs ->
      case lists:sum([N || {N, _} <- Pairs]) of
        Total when Total > 0 -> lists:sum([N * L || {N, L} <- Pairs]) / Total;
        _ -> lists:sum([L || {_, L} <- Pairs]) / length(Pairs)
      end
  end.

mean_loss(Updates) ->
  case [L || #fl_update{loss = L} <- Updates, is_number(L)] of
    [] -> null;
    Ls -> lists:sum(Ls) / length(Ls)
  end.

now_us() -> erlang:system_time(microsecond).
