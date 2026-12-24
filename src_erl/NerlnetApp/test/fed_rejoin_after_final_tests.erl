%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc A federated client worker whose last stream ended made its final
%%% synchronization, so the server retired it from the collaboration. When a
%%% new stream starts later in the same training phase (another source) the
%%% client must join again: otherwise its updates are answered as stale and
%%% never aggregated, and the end of that stream is not synchronized.
%%% Real workerGeneric + workerFederatedClient against a real nerlFedServer;
%%% the test process routes the messages (see nerlFedWorker_tests).
%%% @end
%%%-------------------------------------------------------------------
-module(fed_rejoin_after_final_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

collab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"wrej">>,
             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>]},
             <<"round">> => #{<<"local_steps">> => 2, <<"buffer_batches">> => 16},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

batch(S, I) -> {sample, S, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.
state(Pid) -> element(1, sys:get_state(Pid)).

pump(Server, W) ->
  receive
    {'$gen_cast', {worker_to_worker_msg, w1, ws, {msg_with_event, fl, Msg}}} ->
      nerlFedServer:deliver(Server, Msg), pump(Server, W);
    {to, w1, Msg} -> gen_statem:cast(W, {fl, Msg}), pump(Server, W);
    {'$gen_cast', _Other} -> pump(Server, W);
    {report, R} -> put(reports, [R | get(reports)]), pump(Server, W)
  after 150 -> ok
  end.

rejoin_test_() ->
  {setup,
   fun() -> nerlFedTensor:set_backend(erlang), nerlFedMockNif:start() end,
   fun(_) -> nerlFedTensor:set_backend(auto) end,
   [{timeout, 30, fun new_stream_after_final_sync/0},
    {timeout, 30, fun new_stream_during_final_sync/0}]}.

start(ModelId) ->
  put(reports, []),
  Collab = collab(),
  Me = self(),
  nerlFedMockNif:new_model(ModelId, [0.0, 0.0]),
  {ok, Server} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [w1],
                                            initial_global => nerlFedMockNif:get_weights_nif(ModelId),
                                            env => #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
                                                     report => fun(R) -> Me ! {report, R}, ok end}}),
  Args = {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, nerlFedMockBackend},
          "0", "none", "none", #{"init" => [0.0, 0.0], "target" => [4.0, 4.0]}},
  W = workerGeneric:start_link({w1, Args, fun workerFederatedClient:controller/2,
                                {client, #{server => ws}, Collab, w1}, self(), stats:generate_workers_stats_ets(), self()}),
  gen_statem:cast(W, {training}),
  {Server, W}.

new_stream_after_final_sync() ->
  {Server, W} = start(rej_m1),
  %% stream s1: join, one round, final sync
  gen_statem:cast(W, {start_stream, s1}),
  pump(Server, W),
  [begin gen_statem:cast(W, batch(s1, I)), pump(Server, W) end || I <- [1, 2]],
  gen_statem:cast(W, {end_stream, s1}),
  pump(Server, W),
  #{state := registering, version := V1} = nerlFedServer:status(Server),
  ?assertEqual(train, state(W)),
  %% stream s2 of another source starts later in the same phase
  gen_statem:cast(W, {start_stream, s2}),
  pump(Server, W),
  [begin gen_statem:cast(W, batch(s2, I)), pump(Server, W) end || I <- [1, 2, 3]],
  gen_statem:cast(W, {end_stream, s2}),
  pump(Server, W),
  #{version := V2} = nerlFedServer:status(Server),
  %% the updates of s2 were aggregated (one round + the final round)
  ?assert(V2 >= V1 + 2),
  ?assert(lists:any(fun(#{participants := P, round := R}) -> P =:= [w1] andalso R > 1 end, get(reports))),
  %% and the worker ends with the server model
  {_, Global} = nerlFedServer:get_global(Server),
  ?assertEqual(nerlFedTensor:to_list(Global), nerlFedMockNif:values(rej_m1)),
  nerlFedServer:stop(Server),
  unlink(W),
  gen_statem:stop(W).

%% the new stream starts while the final update of s1 is unanswered (fl_sync)
new_stream_during_final_sync() ->
  {Server, W} = start(rej_m2),
  gen_statem:cast(W, {start_stream, s1}),
  pump(Server, W),
  [begin gen_statem:cast(W, batch(s1, I)), pump(Server, W) end || I <- [1, 2]],
  #{version := V1} = nerlFedServer:status(Server),
  gen_statem:cast(W, {end_stream, s1}),
  gen_statem:cast(W, {start_stream, s2}),   % before the final model is routed
  ?assertEqual(fl_sync, state(W)),
  pump(Server, W),
  ?assertEqual(train, state(W)),
  [begin gen_statem:cast(W, batch(s2, I)), pump(Server, W) end || I <- [1, 2, 3]],
  gen_statem:cast(W, {end_stream, s2}),
  pump(Server, W),
  #{version := V2, state := registering} = nerlFedServer:status(Server),
  ?assert(V2 >= V1 + 3),   % final round of s1, one round and the final round of s2
  {_, Global} = nerlFedServer:get_global(Server),
  ?assertEqual(nerlFedTensor:to_list(Global), nerlFedMockNif:values(rej_m2)),
  nerlFedServer:stop(Server),
  unlink(W),
  gen_statem:stop(W).
