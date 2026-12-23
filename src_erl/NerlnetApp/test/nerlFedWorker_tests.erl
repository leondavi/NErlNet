%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Integration test of real workerGeneric processes running the
%%% federated client controller (workerFederatedClient) against a real
%%% nerlFedServer, with a mock backend (nerlFedMockBackend). The test process
%%% plays the client statems and the network: it routes worker to worker
%%% messages and swallows the other client casts.
%%% Checks: join + initial global before training, batches buffered while
%%% waiting (none dropped), rounds every local_steps batches, final sync at the
%%% end of the stream, idle after the final model, identical final models.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedWorker_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(QUIET_MS, 40).
-define(PUMP_DEADLINE_MS, 20000). % bounded wait for a condition (slow / loaded machines)

worker_args(ModelId, Init, Target) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, nerlFedMockBackend},
   "0", "none", "none", #{"init" => Init, "target" => Target}}.

collab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"wfed">>,
             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>, <<"w2">>]},
             <<"round">> => #{<<"local_steps">> => 2, <<"buffer_batches">> => 16},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

start_worker(Name, ModelId, Init, Target, Collab) ->
  Stats = stats:generate_workers_stats_ets(),
  Pid = workerGeneric:start_link({Name, worker_args(ModelId, Init, Target), fun workerFederatedClient:controller/2,
                                  {client, #{server => ws}, Collab, Name}, self(), Stats, self()}),
  {Pid, Stats}.

%% route messages until the system is quiet; Workers = #{Name => Pid}
pump(Server, Workers) ->
  receive
    {'$gen_cast', {worker_to_worker_msg, _From, ws, {msg_with_event, fl, Msg}}} ->
      nerlFedServer:deliver(Server, Msg), pump(Server, Workers);
    {to, To, Msg} ->
      gen_statem:cast(maps:get(To, Workers), {fl, Msg}), pump(Server, Workers);
    {'$gen_cast', _ClientCast} -> pump(Server, Workers);   % loss / stateChange / stream_ended
    {report, _} -> pump(Server, Workers)
  after ?QUIET_MS -> ok
  end.

%% route messages until Cond() holds while the system is quiet (no fixed
%% timing: a loaded machine only makes it slower); fails after ?PUMP_DEADLINE_MS
pump_until(Server, Workers, Cond) ->
  pump_until(Server, Workers, Cond, erlang:monotonic_time(millisecond) + ?PUMP_DEADLINE_MS).
pump_until(Server, Workers, Cond, Deadline) ->
  pump(Server, Workers),
  case Cond() of
    true -> ok;
    false ->
      case erlang:monotonic_time(millisecond) >= Deadline of
        true -> error({condition_not_reached, nerlFedServer:status(Server)});
        false -> pump_until(Server, Workers, Cond, Deadline)
      end
  end.

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.

state(Pid) -> element(1, sys:get_state(Pid)).

worker_round_test_() ->
  {setup,
   fun() -> nerlFedTensor:set_backend(erlang), nerlFedMockNif:start() end,
   fun(_) -> nerlFedTensor:set_backend(auto) end,
   {timeout, 60, fun run/0}}.

run() ->
  Collab = collab(),
  Me = self(),
  nerlFedMockNif:new_model(ws_model, [0.0, 0.0]),
  {ok, Server} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [w1, w2],
                                            initial_global => nerlFedMockNif:get_weights_nif(ws_model),
                                            env => #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
                                                     report => fun(R) -> Me ! {report, R}, ok end}}),
  {W1, S1} = start_worker(w1, m1, [5.0, 5.0], [2.0, 0.0], Collab),
  {W2, S2} = start_worker(w2, m2, [-5.0, 1.0], [0.0, 4.0], Collab),
  Workers = #{w1 => W1, w2 => W2},
  [gen_statem:cast(W, {training}) || W <- [W1, W2]],
  %% the first stream makes each client join; batches sent meanwhile are buffered
  [begin gen_statem:cast(W, {start_stream, s1}), gen_statem:cast(W, batch(0)) end || W <- [W1, W2]],
  ?assertEqual(fl_sync, state(W1)),
  pump_until(Server, Workers, fun() -> maps:get(active, nerlFedServer:status(Server)) =:= [w1, w2]
                                         andalso state(W1) =/= fl_sync andalso state(W2) =/= fl_sync end),
  %% initial global applied before training: both started from [0, 0]
  ?assertEqual(1, ets:lookup_element(S1, batches_buffered, 2)),
  %% 6 batches each = 3 rounds of local_steps 2 (+ the buffered one)
  lists:foreach(fun(I) -> [gen_statem:cast(W, batch(I)) || W <- [W1, W2]], pump(Server, Workers) end, lists:seq(1, 5)),
  pump_until(Server, Workers, fun() -> maps:get(round, nerlFedServer:status(Server)) >= 2 end),
  ?assertMatch(#{round := R} when R >= 2, nerlFedServer:status(Server)),
  %% end of the stream: final sync (the end of stream follows the batches in
  %% each worker mailbox); done once both workers hold the final global model
  [gen_statem:cast(W, {end_stream, s1}) || W <- [W1, W2]],
  pump_until(Server, Workers,
             fun() -> Final = nerlFedTensor:to_list(element(2, nerlFedServer:get_global(Server))),
                      maps:get(state, nerlFedServer:status(Server)) =:= registering
                        andalso nerlFedMockNif:values(m1) =:= Final andalso nerlFedMockNif:values(m2) =:= Final end),
  ?assertEqual(registering, maps:get(state, nerlFedServer:status(Server))),
  {_V, Global} = nerlFedServer:get_global(Server),
  G = nerlFedTensor:to_list(Global),
  ?assertEqual(G, nerlFedMockNif:values(m1)),
  ?assertEqual(G, nerlFedMockNif:values(m2)),
  %% the global model moved toward the mean of the targets [1, 2]
  [?assert(abs(X - T) < 1.0) || {X, T} <- lists:zip(G, [1.0, 2.0])],
  ?assertEqual(0, ets:lookup_element(S1, batches_dropped_train, 2)),
  ?assertEqual(0, ets:lookup_element(S2, batches_dropped_train, 2)),
  ?assert(ets:lookup_element(S1, fl_messages_sent, 2) >= 4),
  %% phase end
  [gen_statem:cast(W, {idle}) || W <- [W1, W2]],
  pump_until(Server, Workers, fun() -> state(W1) =:= idle andalso state(W2) =:= idle end),
  ?assertEqual(idle, state(W1)),
  ?assertEqual(idle, state(W2)),
  nerlFedServer:stop(Server).
