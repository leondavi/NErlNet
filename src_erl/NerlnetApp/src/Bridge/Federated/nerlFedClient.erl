%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Federated client protocol (pure functions over #fl_client{}).
%%% Runs inside the worker process (workerFederatedClient) so every weight
%%% access happens between batches. Directives tell the worker what to do:
%%%   continue - keep training
%%%   sync     - an update was sent; wait for the global model (fl_sync state)
%%%   resume   - the awaited global model was applied; leave fl_sync
%%% round.mode buffered (FedBuff): updates are deltas from the last update
%%% sent (or the newest global model) and the client keeps training after
%%% sending; only the join and the final update wait.
%%%
%%% Env = #{send := fun(To, Msg), get := fun() -> Weights,
%%%         set := fun(Weights), labels => fun() -> [Count] | undefined}
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedClient).
-author("David Leon").

-include("nerlFed.hrl").

-export([new/4, join/2, leave/3, on_message/3, on_batch/3, on_stream_end/2, on_timeout/2]).
-export([on_wait_policy/1, buffer_limit/1, sync_timeout_ms/1, is_waiting/1, is_idle/1, wait_policy/1, measures_global/1]).

%% @doc New client state. Collab is the normalized collaboration, Server the
%% worker this client reports to (server or aggregator).
-spec new(atom(), map(), atom(), map()) -> #fl_client{}.
new(Name, Collab, Server, _Info) ->
  Round = maps:get(round, Collab),
  #fl_client{name = Name,
             collab = maps:get(name, Collab),
             token = maps:get(token, Collab),
             server = Server,
             local_steps = maps:get(local_steps, Round),
             cfg = maps:merge(nerlFedConfig:client_cfg(Collab), #{})}.

%% @doc Ask the server to join (start of a training phase). Waits for fl_join_ack.
-spec join(#fl_client{}, map()) -> #fl_client{}.
join(C = #fl_client{name = Name, token = Token, server = Server}, Env) ->
  send(Env, Server, {?FL_JOIN, Token, Name, #{}}),
  %% a new session starts without an error feedback residual, and without the
  %% final update of an earlier phase (stream ended while an update was
  %% unanswered and the server never answered): it would retire this client
  %% in the middle of the new phase
  C#fl_client{joined = false, awaiting = join, final_sent = false, final_pending = false,
              steps = 0, samples = 0, residual = undefined, fresh = false, global_loss = undefined,
              global_accuracy = undefined, sent = undefined}.

%% @doc Leave the collaboration (no final sync). A client whose fl_join is
%% unanswered (no session yet) leaves too: the server may have registered it
%% (the ack was lost or is late) and would wait for its updates; the late ack
%% is then ignored (awaiting = none).
-spec leave(#fl_client{}, map(), term()) -> #fl_client{}.
leave(C = #fl_client{name = Name, server = Server, sid = undefined, awaiting = join}, Env, Reason) ->
  send(Env, Server, {?FL_LEAVE, undefined, Name, Reason}),
  C#fl_client{joined = false, awaiting = none};
leave(C = #fl_client{sid = undefined}, _Env, _Reason) -> C;
leave(C = #fl_client{name = Name, server = Server, sid = Sid}, Env, Reason) ->
  send(Env, Server, {?FL_LEAVE, Sid, Name, Reason}),
  C#fl_client{joined = false, awaiting = none}.

%% @doc Handle a protocol message. Returns {Client, continue | resume}.
-spec on_message(tuple(), #fl_client{}, map()) -> {#fl_client{}, continue | resume | sync}.
%% only the answer to an unanswered fl_join is applied: fl_join is retried, so
%% further copies may arrive after the client joined (they would reset a pending
%% update and the local steps), or after the phase ended (pre_idle reset the client)
on_message({?FL_JOIN_ACK, Token, Server, Sid, Version, Payload, Cfg}, C = #fl_client{token = Token, awaiting = join}, Env) ->
  Global = apply_global(Payload, C, Env),
  C1 = C#fl_client{server = Server, sid = Sid, version = Version, round = maps:get(round, Cfg, 0),
                   joined = true, awaiting = none, steps = 0, samples = 0, base = Global,
                   fresh = true, global_loss = undefined, global_accuracy = undefined, sent = undefined,
                   selected = not maps:get(sampling, Cfg, false), sampling = maps:get(sampling, Cfg, false),
                   local_steps = maps:get(local_steps, Cfg, C#fl_client.local_steps),
                   cfg = maps:merge(C#fl_client.cfg, Cfg)},
  unselected_directive(C1, resume);
on_message({?FL_JOIN_ACK, Token, _Server, _Sid, _V, _P, _Cfg}, C = #fl_client{token = Token}, _Env) ->
  {C, continue};   % duplicate / late answer (see above)
on_message({?FL_JOIN_ACK, Token, _Server, _Sid, _V, _P, _Cfg}, C, _Env) ->
  ?LOG_WARNING("[nerlFedClient] ~p ignored fl_join_ack with token ~p", [C#fl_client.name, Token]),
  {C, continue};
on_message(Msg = {?FL_GLOBAL, _Sid, _Round, _Version, _Payload}, C = #fl_client{final_pending = true}, Env) ->
  %% the stream ended while waiting: apply the model, then send the final update
  case on_message(Msg, C#fl_client{final_pending = false}, Env) of
    {C1 = #fl_client{awaiting = none}, _} -> send_update(C1, Env, true);
    {C1, _} -> {C1#fl_client{final_pending = true}, sync}
  end;
%% a downlink delta (compression.downlink delta_int8) of a version this client
%% does not hold (a lost fl_global): not applied, the full model is requested
%% (fl_resync); a client waiting for its fl_join_ack waits for the ack (full)
on_message({?FL_GLOBAL, Sid, _Round, Version, {based, BaseVersion, _}},
           C = #fl_client{version = MyVersion, base = Base, awaiting = Awaiting}, Env)
  when Version > MyVersion, BaseVersion =/= MyVersion; Version > MyVersion, Base =:= undefined ->
  case Awaiting of
    join -> ok;
    _ -> send(Env, C#fl_client.server, {?FL_RESYNC, Sid, C#fl_client.name, MyVersion})
  end,
  {C, continue};
%% round.mode buffered (FedBuff): the client never waits for a round. A newer
%% global model replaces the part of the local model already sent (it is in
%% the server buffer, or was aggregated into this model): w = global +
%% (w_now - w_last_sent), the batches trained since the last update stay in
%% the model and count in the next update (a delta from the new global model).
%% Older or repeated models change nothing. (A final update waits: awaiting =
%% global, handled below like in sync mode.)
on_message({?FL_GLOBAL, Sid, Round, Version, Payload}, C = #fl_client{cfg = #{round_mode := buffered}, awaiting = none,
                                                                     version = MyVersion}, Env) ->
  case Version > MyVersion of
    false -> {C, continue};
    true ->
      Progress = C#fl_client.steps > 0,
      Base = case Progress of
               true -> rebase_global(Payload, C#fl_client{sent = update_ref(C)}, Env);
               false -> apply_global(Payload, C, Env)   % nothing learned since the last update
             end,
      %% the next trained batch measures the new global model unless local progress is kept
      {C#fl_client{sid = Sid, round = Round + 1, version = Version, base = Base, sent = undefined,
                   fresh = not Progress}, continue}
  end;
on_message({?FL_GLOBAL, Sid, Round, Version, Payload}, C = #fl_client{version = MyVersion, awaiting = Awaiting}, Env) ->
  Newer = Version > MyVersion,
  case Newer orelse Awaiting =:= global of
    false -> {C, continue};   % old model (e.g. re-sent after a stale update) - nothing to do
    true ->
      %% on_wait = continue: the batches trained while the update was unanswered
      %% are kept - the new global model plus the local progress since the update
      %% (w = global + (w_now - w_sent)), their samples count in the next update
      %% participation.unselected = rebase: likewise for the batches a client
      %% trained since its last global model without sending them (not sampled)
      RebaseContinue = Awaiting =:= global andalso C#fl_client.sent =/= undefined andalso
                         maps:get(continue_rebase, C#fl_client.cfg, true),
      RebaseUnselected = Awaiting =:= none andalso C#fl_client.sampling andalso C#fl_client.steps > 0 andalso
                           C#fl_client.base =/= undefined andalso unselected_policy(C) =:= rebase,
      Rebase = RebaseContinue orelse RebaseUnselected,
      Base = case {Newer orelse C#fl_client.base =:= undefined, Rebase} of
               {true, false} -> apply_global(Payload, C, Env);
               {true, true} when RebaseContinue -> rebase_global(Payload, C, Env);
               {true, true} -> rebase_global(Payload, C#fl_client{sent = C#fl_client.base}, Env);
               {false, _} -> C#fl_client.base   % skipped round: same version, keep weights
             end,
      {Steps, Samples} = case Rebase of
                           true -> {C#fl_client.steps, C#fl_client.samples};
                           false -> {0, 0}
                         end,
      %% with client sampling keep a selection fl_round_start already made for the next round
      Selected = not C#fl_client.sampling orelse (C#fl_client.selected andalso C#fl_client.round =:= Round + 1),
      %% a global model that overtakes the fl_join_ack: keep waiting for the ack
      NextAwaiting = case Awaiting of
                       join -> join;
                       _ -> none
                     end,
      %% the next trained batch measures the loss of the new global model (federated
      %% evaluation on data the model has not seen); not after a rebase
      Fresh = (Newer andalso not Rebase) orelse (C#fl_client.fresh andalso not Newer),
      %% an older model answering a pending update keeps the version of the model
      %% held (base): a downlink delta of that version must find it
      C1 = C#fl_client{sid = Sid, round = Round + 1, version = max(Version, MyVersion), steps = Steps, samples = Samples,
                       awaiting = NextAwaiting, base = Base, selected = Selected, sent = undefined,
                       fresh = Fresh, global_loss = case Newer of true -> undefined; false -> C#fl_client.global_loss end,
                       global_accuracy = case Newer of true -> undefined; false -> C#fl_client.global_accuracy end},
      Directive = case Awaiting of
                    global -> resume;
                    _ -> continue
                  end,
      unselected_directive(C1, Directive)
  end;
on_message({?FL_ROUND_START, Sid, Round, _Version, RoundCfg}, C, _Env) ->
  unselected_directive(C#fl_client{sid = Sid, round = Round, selected = maps:get(selected, RoundCfg, true)}, continue);
on_message(Msg, C, _Env) ->
  ?LOG_WARNING("[nerlFedClient] ~p ignored message ~p", [C#fl_client.name, ?FL_MSG_TAG(Msg)]),
  {C, continue}.

%% @doc A local training step finished. Meta = #{n => samples, loss => Loss}, plus
%% accuracy => Accuracy (classification backends) on the first batch of a new global model.
%% Sends an update every local_steps steps. Returns {Client, continue | sync}.
-spec on_batch(#fl_client{}, map(), map()) -> {#fl_client{}, continue | sync}.
on_batch(C = #fl_client{joined = false}, _Meta, _Env) -> {C, continue};
on_batch(C = #fl_client{awaiting = global}, Meta, _Env) ->
  %% on_wait = continue: train while the round is open (steps are not reported)
  {count(C, Meta), continue};
on_batch(C, Meta, Env) ->
  C1 = count(C, Meta),
  case C1#fl_client.selected andalso C1#fl_client.steps >= C1#fl_client.local_steps of
    false -> {C1, continue};
    true -> send_update(C1, Env, false)
  end.

%% @doc The last stream of the phase ended: final sync (or leave).
-spec on_stream_end(#fl_client{}, map()) -> {#fl_client{}, continue | sync}.
on_stream_end(C = #fl_client{joined = false}, Env) -> {leave(C, Env, stream_end), continue};
on_stream_end(C = #fl_client{final_sent = true}, _Env) -> {C, continue};
on_stream_end(C = #fl_client{awaiting = global}, _Env) ->
  %% an update of this round is unanswered: the final update follows the global model
  {C#fl_client{final_pending = true}, sync};
on_stream_end(C = #fl_client{cfg = Cfg}, Env) ->
  case maps:get(final_sync, Cfg, true) of
    true -> send_update(C, Env, true);
    false -> {leave(C, Env, stream_end), continue}
  end.

%% @doc No answer from the server for sync_timeout_ms: stop waiting.
%% Returns {Client, resume}; a client that never joined retries the join.
-spec on_timeout(#fl_client{}, map()) -> {#fl_client{}, resume}.
on_timeout(C = #fl_client{awaiting = join}, Env) ->
  ?LOG_WARNING("[nerlFedClient] ~p: no fl_join_ack from ~p, retrying", [C#fl_client.name, C#fl_client.server]),
  {join(C, Env), resume};
on_timeout(C = #fl_client{awaiting = global}, _Env) ->
  ?LOG_WARNING("[nerlFedClient] ~p: no global model from ~p in time, resuming local training",
               [C#fl_client.name, C#fl_client.server]),
  {C#fl_client{awaiting = none, steps = 0, samples = 0, sent = undefined}, resume};
on_timeout(C, _Env) -> {C, resume}.

%% @doc on_wait policy of the collaboration (buffer | block | continue).
on_wait_policy(#fl_client{cfg = Cfg}) -> maps:get(on_wait, Cfg, ?FL_DEFAULT_ON_WAIT).
%% @doc Max batches buffered while waiting.
buffer_limit(#fl_client{cfg = Cfg}) -> maps:get(buffer_batches, Cfg, ?FL_DEFAULT_BUFFER_BATCHES).
%% @doc Client liveness timeout.
sync_timeout_ms(#fl_client{cfg = Cfg}) -> maps:get(sync_timeout_ms, Cfg, ?FL_CLIENT_SYNC_TIMEOUT_MIN_MS).
%% @doc true while an update / join is unanswered.
is_waiting(#fl_client{awaiting = A}) -> A =/= none.

%% @doc participation.unselected (train | idle | rebase | discard).
unselected_policy(#fl_client{cfg = Cfg}) -> maps:get(unselected, Cfg, ?FL_DEFAULT_UNSELECTED).

%% @doc true when the client waits to be sampled without training (participation.unselected
%% idle or discard): joined, not selected for the open round, no unanswered update.
is_idle(C = #fl_client{joined = true, sampling = true, selected = false, awaiting = none,
                       final_sent = false, final_pending = false}) ->
  lists:member(unselected_policy(C), [idle, discard]);
is_idle(_C) -> false.

%% @doc {Policy, Limit} the worker applies to the batches that arrive while it
%% waits: idle buffers (trained once selected), discard drops, otherwise on_wait.
wait_policy(C) ->
  case is_idle(C) andalso unselected_policy(C) of
    idle -> {buffer, buffer_limit(C)};
    discard -> {block, 0};
    false ->
      case on_wait_policy(C) of
        block -> {block, 0};
        _ -> {buffer, buffer_limit(C)}   % buffer, continue (the final sync waits)
      end
  end.

%% idle / discard: a client that is not sampled waits (fl_sync) instead of training;
%% sampled again (or waiting for nothing), it resumes
unselected_directive(C, Directive) ->
  case lists:member(unselected_policy(C), [idle, discard]) of
    false -> {C, Directive};
    true ->
      case is_idle(C) of
        true -> {C, sync};
        false when Directive =:= continue -> {C, resume};   % resume outside fl_sync is a no-op
        false -> {C, Directive}
      end
  end.

%%%===================================================================
%%% Internal
%%%===================================================================

count(C = #fl_client{steps = S, samples = N}, Meta) ->
  Loss = maps:get(loss, Meta, undefined),
  C1 = C#fl_client{steps = S + 1, samples = N + maps:get(n, Meta, 1),
                   last_loss = maps:get(loss, Meta, C#fl_client.last_loss)},
  %% the first batch trained on a new global model: its loss (computed before the
  %% optimizer step) is the loss of the global model on a batch it never saw, its
  %% accuracy the accuracy of the same forward pass (a nan loss has neither)
  case C#fl_client.fresh of
    true ->
      Accuracy = maps:get(accuracy, Meta, undefined),
      Valid = is_number(Loss),
      C1#fl_client{fresh = false,
                   global_loss = case Valid of true -> Loss; false -> undefined end,
                   global_accuracy = case Valid andalso is_number(Accuracy) of true -> Accuracy; false -> undefined end};
    false -> C1
  end.

%% @doc true when the next trained batch measures the current global model (the
%% worker then asks the backend for the accuracy of that batch's forward pass).
-spec measures_global(#fl_client{}) -> boolean().
measures_global(#fl_client{joined = true, fresh = true}) -> true;
measures_global(_C) -> false.

send_update(C = #fl_client{name = Name, server = Server, cfg = Cfg}, Env, Final) ->
  Weights = (maps:get(get, Env))(),
  %% buffered mode: a delta from the last update sent (or the global model)
  Buffered = buffered(C),
  Base = update_ref(C),
  %% local DP noise from a secret seed: the server knows token, round and name
  Private = nerlFedPrivacy:local_update(Weights, Base, maps:get(privacy, Cfg, #{mode => none}), nerlFedPrivacy:noise_seed()),
  %% codec seed (stochastic rounding / rand-k): deterministic, distinct per client and round
  %% (buffered mode: one client may send several updates in a round - their
  %% reference models, the last update sent, tell them apart)
  CodecSeed = nerlFedPrivacy:seed(erlang:phash2(C#fl_client.token), C#fl_client.round, Name) bxor ?FL_CODEC_SEED_SALT
                bxor case Buffered of
                       true -> erlang:phash2(Base, 1 bsl 32);
                       false -> 0
                     end,
  {Payload, Residual} = nerlFedPayload:pack(Private, Base, maps:get(uplink, Cfg, none), maps:get(delta, Cfg, false) orelse Buffered,
                                            nerlFedPayload:opts(Cfg, CodecSeed, C#fl_client.residual)),
  Meta0 = #{n => C#fl_client.samples, steps => C#fl_client.steps, loss => C#fl_client.last_loss, final => Final},
  Meta1 = maps:merge(Meta0, maps:filter(fun(_K, V) -> V =/= undefined end,
                                        #{global_loss => C#fl_client.global_loss,
                                          global_accuracy => C#fl_client.global_accuracy})),
  Meta = case maps:get(weighting, Cfg, num_samples) of
           label_counts -> Meta1#{label_counts => labels(Env)};
           _ -> Meta1
         end,
  %% buffered mode: keep training, nothing to wait for (but the final model)
  Continue = not Final andalso (Buffered orelse maps:get(on_wait, Cfg, ?FL_DEFAULT_ON_WAIT) =:= continue),
  send(Env, Server, {?FL_UPDATE, C#fl_client.sid, C#fl_client.round, C#fl_client.version, Name, Payload, Meta}),
  C1 = C#fl_client{awaiting = case Buffered andalso not Final of true -> none; false -> global end,
                   final_sent = Final, steps = 0, samples = 0,
                   selected = not C#fl_client.sampling, residual = Residual, global_loss = undefined, global_accuracy = undefined,
                   sent = case Continue of true -> Weights; false -> undefined end},
  case Continue of
    false -> {C1, sync};
    true -> {C1, continue}
  end.

buffered(#fl_client{cfg = Cfg}) -> maps:get(round_mode, Cfg, ?FL_DEFAULT_ROUND_MODE) =:= buffered.

%% the model the next update is a delta from: in buffered mode the weights of
%% the last update sent since the last global model (they are in the server's
%% buffer already), otherwise the global model
update_ref(C = #fl_client{sent = Sent}) when Sent =/= undefined ->
  case buffered(C) of
    true -> Sent;
    false -> C#fl_client.base
  end;
update_ref(#fl_client{base = Base}) -> Base.

%% decode the global model in the model type and set it (Base is only needed
%% for downlink deltas: compression.downlink delta_int8)
apply_global(Payload, C, Env) ->
  Global = decode_global(Payload, C, Env),
  (maps:get(set, Env))(Global),
  Global.

%% on_wait = continue: set global + (current - sent) (the batches trained while
%% waiting stay in the model); returns the global model (the new base)
rebase_global(Payload, C = #fl_client{sent = Sent}, Env) ->
  Global = decode_global(Payload, C, Env),
  Now = (maps:get(get, Env))(),
  Progress = nerlFedTensor:sub(Now, nerlFedTensor:convert(Sent, nerlFedTensor:type(Now))),
  (maps:get(set, Env))(nerlFedTensor:add(nerlFedTensor:convert(Global, nerlFedTensor:type(Now)), Progress)),
  Global.

decode_global(Payload, #fl_client{base = Base, version = Held}, Env) ->
  %% a downlink delta applies only to the model of its base version (raises:
  %% the worker ignores the message, nothing is set)
  case nerlFedPayload:base_version(Payload) of
    none -> ok;
    Held when Base =/= undefined -> ok;
    Other -> erlang:error({nerlfed_payload, {base_mismatch, Other, Held}})
  end,
  %% the model of reference: its type, and the shape a sparse payload must have
  Reference = case Base of
                {_, _} -> Base;
                undefined -> (maps:get(get, Env))()
              end,
  nerlFedPayload:unpack(Payload, Base, element(2, Reference), Reference).

labels(Env) ->
  case maps:find(labels, Env) of
    {ok, F} -> F();
    error -> undefined
  end.

send(#{send := Send}, To, Msg) -> Send(To, Msg).
