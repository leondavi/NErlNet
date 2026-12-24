%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Distributed behaviour controller of a federated client worker (also the
%%% leaves of a hierarchical collaboration). Glue between workerGeneric hooks
%%% and the client protocol in nerlFedClient:
%%%   * first data stream of a training phase -> fl_join, wait (fl_sync) for
%%%     the global model of the server (initial broadcast)
%%%   * every local_steps batches             -> fl_update, wait for fl_global
%%%   * last stream of the phase ended        -> final update (final sync)
%%%   * fl messages / timers                  -> nerlFedClient
%%% Batches that arrive while waiting follow the collaboration on_wait policy
%%% (buffer by default). Client protocol state lives in the worker process.
%%% @end
%%%-------------------------------------------------------------------
-module(workerFederatedClient).
-author("David Leon").

-export([controller/2]).

-include("../../nerl_tools.hrl").
-include("../Common/workerDefinitions.hrl").
-include("../Federated/nerlFed.hrl").

-define(FL_CLIENT_KEY, nerl_fed_client).
-define(TIMER_KEY(Kind), {nerl_fed_client_timer, Kind}).
-define(FEDPROX_KEY, nerl_fed_client_fedprox). % true: FedProx collaboration (proximal anchor)

controller(FuncName, {GenWorkerEts, WorkerData}) ->
  case FuncName of
    init          -> init({GenWorkerEts, WorkerData});
    pre_idle      -> pre_idle({GenWorkerEts, WorkerData});
    post_idle     -> post_idle({GenWorkerEts, WorkerData});
    pre_train     -> ok;
    post_train    -> post_train({GenWorkerEts, WorkerData});
    pre_predict   -> ok;
    post_predict  -> ok;
    start_stream  -> start_stream({GenWorkerEts, WorkerData});
    end_stream    -> end_stream({GenWorkerEts, WorkerData});
    fl            -> fl({GenWorkerEts, WorkerData});
    fl_timeout    -> fl_timeout({GenWorkerEts, WorkerData});
    _Other        -> ok
  end.

%%%===================================================================
%%% Hooks
%%%===================================================================

%% WorkerData = {client, #{server := Server}, Collab, WorkerName}
init({GenWorkerEts, {client, Info, Collab, WorkerName}}) ->
  C = nerlFedClient:new(WorkerName, Collab, maps:get(server, Info), Info),
  put(?FL_CLIENT_KEY, C),
  put(?FEDPROX_KEY, is_fedprox(Collab)),
  set_wait_policy(GenWorkerEts, C),
  ?LOG_INFO("~p is a federated client of ~p (collaboration ~s, token ~p)",
            [WorkerName, maps:get(server, Info), maps:get(name, Collab), maps:get(token, Collab)]),
  ok.

%% a new phase: the client joins when its first data stream starts
post_idle({_GenWorkerEts, _Phase}) -> ok.

%% leaving a training phase without a final update (e.g. no final_sync)
pre_idle({GenWorkerEts, train}) ->
  C = client(),
  cancel_timers(),
  %% also a client whose fl_join is unanswered: the server may have registered it
  case (C#fl_client.joined orelse C#fl_client.awaiting =:= join) andalso not C#fl_client.final_sent of
    true -> put(?FL_CLIENT_KEY, nerlFedClient:leave(C, env(GenWorkerEts), phase_end));
    false -> ok
  end,
  %% a final update still pending (the stream ended while an update was
  %% unanswered) is dropped too: a late global model must not send it after the leave
  put(?FL_CLIENT_KEY, (client())#fl_client{joined = false, awaiting = none, final_pending = false}),
  ok;
pre_idle({_GenWorkerEts, _Data}) -> ok.

%% a local step finished: maybe send an update (every local_steps batches)
post_train({GenWorkerEts, Meta}) when is_map(Meta) ->
  C = client(),
  StepMeta0 = #{n => maps:get(n, Meta, 1), loss => loss_value(maps:get(loss, Meta, undefined))},
  %% the first batch on a new global model: the accuracy of the forward pass whose
  %% loss is reported (global_accuracy); the backend is only asked for that batch
  StepMeta = case nerlFedClient:measures_global(C) of
               true -> StepMeta0#{accuracy => train_accuracy(GenWorkerEts)};
               false -> StepMeta0
             end,
  {C1, Directive} = nerlFedClient:on_batch(C, StepMeta, env(GenWorkerEts)),
  apply_directive(GenWorkerEts, C1, Directive);
post_train({_GenWorkerEts, _Legacy}) -> train.

start_stream({GenWorkerEts, [_SourceName, train]}) ->
  C = client(),
  %% after its final update the server retires the client: a stream that
  %% starts later in the phase (another source) joins again
  case (C#fl_client.joined andalso not C#fl_client.final_sent) orelse C#fl_client.awaiting =:= join of
    true -> ok;
    false ->
      C1 = nerlFedClient:join(C, env(GenWorkerEts)),
      put(?FL_CLIENT_KEY, C1),
      set_wait_policy(GenWorkerEts, C1),
      arm_timer(join_retry, ?FL_JOIN_RETRY_MS),
      arm_timer(sync_timeout, nerlFedClient:sync_timeout_ms(C1)),
      ?WORKER_STATE_FL_SYNC
  end;
start_stream({_GenWorkerEts, _Data}) -> ok.

%% the last active stream of the training phase ended: final sync
end_stream({GenWorkerEts, [_SourceName, ModelPhase]}) when ModelPhase =/= predict ->
  ActiveStreams = ets:lookup_element(GenWorkerEts, active_streams, ?ETS_KEYVAL_VAL_IDX),
  case ActiveStreams of
    [] ->
      {C1, Directive} = nerlFedClient:on_stream_end(client(), env(GenWorkerEts)),
      apply_directive(GenWorkerEts, C1, Directive);
    _ -> ok
  end;
end_stream({_GenWorkerEts, _Data}) -> ok.

%% an fl message is remote input: one the client cannot use (malformed, a
%% model of another shape) is logged and ignored; raised here it would end
%% the worker and its client (linked)
fl({GenWorkerEts, Msg}) ->
  C0 = client(),
  try nerlFedClient:on_message(Msg, C0, env(GenWorkerEts)) of
    {C1, Directive} ->
      fedprox_anchor(GenWorkerEts, C0, C1),
      case catch ?FL_MSG_TAG(Msg) of
        ?FL_JOIN_ACK -> cancel_timer(join_retry);
        _ -> ok
      end,
      apply_directive(GenWorkerEts, C1, Directive)
  catch Class:Reason ->
    ?LOG_WARNING("[nerlFedClient] fl message ignored (~P): ~p:~P", [Msg, 6, Class, Reason, 12]),
    ok
  end.

fl_timeout({GenWorkerEts, {fl_timer, Kind, Ref}}) ->
  case get(?TIMER_KEY(Kind)) of
    Ref ->
      erase(?TIMER_KEY(Kind)),
      C = client(),
      case Kind of
        join_retry when C#fl_client.awaiting =:= join ->
          put(?FL_CLIENT_KEY, nerlFedClient:join(C, env(GenWorkerEts))),
          arm_timer(join_retry, ?FL_JOIN_RETRY_MS),
          ok;
        sync_timeout ->
          {C1, resume} = nerlFedClient:on_timeout(C, env(GenWorkerEts)),
          put(?FL_CLIENT_KEY, C1),
          case C1#fl_client.awaiting of
            join -> arm_timer(join_retry, ?FL_JOIN_RETRY_MS); % keep trying to join in the background
            _ -> cancel_timer(join_retry)
          end,
          resume;
        _ -> ok
      end;
    _ -> ok % stale timer
  end.

%%%===================================================================
%%% Internal
%%%===================================================================

%% FedProx: the proximal term pulls towards the global model the client
%% received. The backend anchors at its last set_weights, which is that global
%% model - except after a rebase (on_wait continue, participation.unselected
%% rebase: w = global + local progress, the kept batches still count in
%% steps), where the anchor is set to the received global model (the new base).
fedprox_anchor(GenWorkerEts, #fl_client{base = OldBase}, #fl_client{base = Base = {Bin, Type}, steps = Steps})
  when Base =/= OldBase, Steps > 0, is_binary(Bin) ->
  case get(?FEDPROX_KEY) of
    true ->
      Module = ets:lookup_element(GenWorkerEts, nif_module, ?ETS_KEYVAL_VAL_IDX),
      ModelId = ets:lookup_element(GenWorkerEts, model_id, ?ETS_KEYVAL_VAL_IDX),
      case erlang:function_exported(Module, set_fedprox_anchor_nif, 3) of
        true ->
          %% a native library built before the anchor NIF raises nif_library_not_loaded
          case catch Module:set_fedprox_anchor_nif(ModelId, Bin, Type) of
            ok -> ok;
            Error -> ?LOG_WARNING("[nerlFedClient] FedProx anchor not set (the proximal term keeps the set weights): ~P", [Error, 8])
          end;
        false -> ok % backend without FedProx
      end;
    _ -> ok
  end;
fedprox_anchor(_GenWorkerEts, _C0, _C1) -> ok.

is_fedprox(#{strategy := #{name := fedprox}}) -> true;
is_fedprox(_Collab) -> false.

client() -> get(?FL_CLIENT_KEY).

%% protocol directive -> workerGeneric answer (train | fl_sync | resume | ok).
%% The policy for batches that arrive while waiting follows the client state
%% (on_wait, or participation.unselected while not sampled): workerGeneric
%% reads it for every such batch.
apply_directive(GenWorkerEts, C, Directive) ->
  put(?FL_CLIENT_KEY, C),
  set_wait_policy(GenWorkerEts, C),
  case Directive of
    sync ->
      arm_timer(sync_timeout, nerlFedClient:sync_timeout_ms(C)),
      ?WORKER_STATE_FL_SYNC;
    resume ->
      cancel_timer(sync_timeout),
      resume;
    continue -> train
  end.

set_wait_policy(GenWorkerEts, C) ->
  {Policy, Limit} = nerlFedClient:wait_policy(C),
  ets:insert(GenWorkerEts, [{?WORKER_ETS_ON_WAIT_KEY, Policy}, {?WORKER_ETS_BUFFER_LIMIT_KEY, Limit}]).

%% transport and model access of this worker
env(GenWorkerEts) ->
  Module = ets:lookup_element(GenWorkerEts, nif_module, ?ETS_KEYVAL_VAL_IDX),
  ModelId = ets:lookup_element(GenWorkerEts, model_id, ?ETS_KEYVAL_VAL_IDX),
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  StatsEts = ets:lookup_element(GenWorkerEts, worker_stats_ets, ?ETS_KEYVAL_VAL_IDX),
  MyName = ets:lookup_element(GenWorkerEts, worker_name, ?ETS_KEYVAL_VAL_IDX),
  #{send => fun(To, Msg) -> w2wCom:send_fl(ClientPid, StatsEts, MyName, To, Msg) end,
    get => fun() -> nerlFedModel:get_weights(Module, ModelId) end,
    set => fun(W) -> nerlFedModel:set_weights(Module, ModelId, W) end,
    labels => fun() -> nerlFedModel:labels_count(Module, ModelId) end}.

arm_timer(Kind, Ms) ->
  cancel_timer(Kind),
  Ref = make_ref(),
  put(?TIMER_KEY(Kind), Ref),
  erlang:send_after(Ms, self(), ?FL_TIMER_MSG(Kind, Ref)),
  ok.

%% the timer message may still arrive: it is ignored (reference no longer current)
cancel_timer(Kind) -> erase(?TIMER_KEY(Kind)), ok.

cancel_timers() -> cancel_timer(join_retry), cancel_timer(sync_timeout).

%% accuracy of the last trained batch (classification backends) | undefined
train_accuracy(GenWorkerEts) ->
  Module = ets:lookup_element(GenWorkerEts, nif_module, ?ETS_KEYVAL_VAL_IDX),
  ModelId = ets:lookup_element(GenWorkerEts, model_id, ?ETS_KEYVAL_VAL_IDX),
  nerlFedModel:train_accuracy(Module, ModelId).

%% scalar loss of a loss NerlTensor (undefined when unknown / nan)
loss_value({Bin, Type}) when is_binary(Bin) ->
  try nerlFedTensor:to_list({Bin, Type}) of
    [L | _] -> L;
    [] -> undefined
  catch _:_ -> undefined
  end;
loss_value(_) -> undefined.
