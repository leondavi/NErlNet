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
%%%
%%% Env = #{send := fun(To, Msg), get := fun() -> Weights,
%%%         set := fun(Weights), labels => fun() -> [Count] | undefined}
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedClient).
-author("David Leon").

-include("nerlFed.hrl").

-export([new/4, join/2, leave/3, on_message/3, on_batch/3, on_stream_end/2, on_timeout/2]).
-export([on_wait_policy/1, buffer_limit/1, sync_timeout_ms/1, is_waiting/1]).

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
              steps = 0, samples = 0, residual = undefined}.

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
                   selected = not maps:get(sampling, Cfg, false), sampling = maps:get(sampling, Cfg, false),
                   local_steps = maps:get(local_steps, Cfg, C#fl_client.local_steps),
                   cfg = maps:merge(C#fl_client.cfg, Cfg)},
  {C1, resume};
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
on_message({?FL_GLOBAL, Sid, Round, Version, Payload}, C = #fl_client{version = MyVersion, awaiting = Awaiting}, Env) ->
  Newer = Version > MyVersion,
  case Newer orelse Awaiting =:= global of
    false -> {C, continue};   % old model (e.g. re-sent after a stale update) - nothing to do
    true ->
      Base = case Newer orelse C#fl_client.base =:= undefined of
               true -> apply_global(Payload, C, Env);
               false -> C#fl_client.base   % skipped round: same version, keep weights
             end,
      %% with client sampling keep a selection fl_round_start already made for the next round
      Selected = not C#fl_client.sampling orelse (C#fl_client.selected andalso C#fl_client.round =:= Round + 1),
      %% a global model that overtakes the fl_join_ack: keep waiting for the ack
      NextAwaiting = case Awaiting of
                       join -> join;
                       _ -> none
                     end,
      C1 = C#fl_client{sid = Sid, round = Round + 1, version = Version, steps = 0, samples = 0,
                       awaiting = NextAwaiting, base = Base, selected = Selected},
      Directive = case Awaiting of
                    global -> resume;
                    _ -> continue
                  end,
      {C1, Directive}
  end;
on_message({?FL_ROUND_START, Sid, Round, _Version, RoundCfg}, C, _Env) ->
  {C#fl_client{sid = Sid, round = Round, selected = maps:get(selected, RoundCfg, true)}, continue};
on_message(Msg, C, _Env) ->
  ?LOG_WARNING("[nerlFedClient] ~p ignored message ~p", [C#fl_client.name, ?FL_MSG_TAG(Msg)]),
  {C, continue}.

%% @doc A local training step finished. Meta = #{n => samples, loss => Loss}.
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
  {C#fl_client{awaiting = none, steps = 0, samples = 0}, resume};
on_timeout(C, _Env) -> {C, resume}.

%% @doc on_wait policy of the collaboration (buffer | block | continue).
on_wait_policy(#fl_client{cfg = Cfg}) -> maps:get(on_wait, Cfg, ?FL_DEFAULT_ON_WAIT).
%% @doc Max batches buffered while waiting.
buffer_limit(#fl_client{cfg = Cfg}) -> maps:get(buffer_batches, Cfg, ?FL_DEFAULT_BUFFER_BATCHES).
%% @doc Client liveness timeout.
sync_timeout_ms(#fl_client{cfg = Cfg}) -> maps:get(sync_timeout_ms, Cfg, ?FL_CLIENT_SYNC_TIMEOUT_MIN_MS).
%% @doc true while an update / join is unanswered.
is_waiting(#fl_client{awaiting = A}) -> A =/= none.

%%%===================================================================
%%% Internal
%%%===================================================================

count(C = #fl_client{steps = S, samples = N}, Meta) ->
  C#fl_client{steps = S + 1, samples = N + maps:get(n, Meta, 1), last_loss = maps:get(loss, Meta, C#fl_client.last_loss)}.

send_update(C = #fl_client{name = Name, server = Server, cfg = Cfg, base = Base}, Env, Final) ->
  Weights = (maps:get(get, Env))(),
  %% local DP noise from a secret seed: the server knows token, round and name
  Private = nerlFedPrivacy:local_update(Weights, Base, maps:get(privacy, Cfg, #{mode => none}), nerlFedPrivacy:noise_seed()),
  %% codec seed (stochastic rounding / rand-k): deterministic, distinct per client and round
  CodecSeed = nerlFedPrivacy:seed(erlang:phash2(C#fl_client.token), C#fl_client.round, Name) bxor ?FL_CODEC_SEED_SALT,
  {Payload, Residual} = nerlFedPayload:pack(Private, Base, maps:get(uplink, Cfg, none), maps:get(delta, Cfg, false),
                                            nerlFedPayload:opts(Cfg, CodecSeed, C#fl_client.residual)),
  Meta0 = #{n => C#fl_client.samples, steps => C#fl_client.steps, loss => C#fl_client.last_loss, final => Final},
  Meta = case maps:get(weighting, Cfg, num_samples) of
           label_counts -> Meta0#{label_counts => labels(Env)};
           _ -> Meta0
         end,
  send(Env, Server, {?FL_UPDATE, C#fl_client.sid, C#fl_client.round, C#fl_client.version, Name, Payload, Meta}),
  C1 = C#fl_client{awaiting = global, final_sent = Final, steps = 0, samples = 0,
                   selected = not C#fl_client.sampling, residual = Residual},
  case Final orelse maps:get(on_wait, Cfg, ?FL_DEFAULT_ON_WAIT) =/= continue of
    true -> {C1, sync};
    false -> {C1, continue}
  end.

%% decode the global model in the model type and set it (Base is only needed
%% for delta payloads, which the downlink never uses)
apply_global(Payload, #fl_client{base = Base}, Env) ->
  %% the model of reference: its type, and the shape a sparse payload must have
  Reference = case Base of
                {_, _} -> Base;
                undefined -> (maps:get(get, Env))()
              end,
  Global = nerlFedPayload:unpack(Payload, Base, element(2, Reference), Reference),
  (maps:get(set, Env))(Global),
  Global.

labels(Env) ->
  case maps:find(labels, Env) of
    {ok, F} -> F();
    error -> undefined
  end.

send(#{send := Send}, To, Msg) -> Send(To, Msg).
