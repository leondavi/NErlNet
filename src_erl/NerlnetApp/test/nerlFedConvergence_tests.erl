%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc End to end protocol tests without a cluster: real nerlFedServer
%%% processes and nerlFedClient states exchange messages through the test
%%% process (an in-memory network); models live in nerlFedMockNif.
%%% Client i minimizes 1/2 ||w - t_i||^2 with batches of n_i samples, so FedAvg
%%% must converge to sum_i n_i t_i / sum_i n_i (flat and hierarchical).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedConvergence_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(LR, 0.3).
-define(QUIET_MS, 30).

%%% ------------------------------------------------------------------
%%% In-memory network
%%% ------------------------------------------------------------------

env_server() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    multicast => fun(Tos, Msg) -> [Me ! {to, T, Msg} || T <- Tos], ok end,
    report => fun(R) -> Me ! {report, R}, ok end}.

env_client(Name) ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    get => fun() -> nerlFedMockNif:get_weights_nif(Name) end,
    set => fun(W) -> {B, T} = W, ok = nerlFedMockNif:set_weights_nif(Name, B, T) end}.

%% deliver queued messages until the network is quiet; returns the client map
pump(Servers, Clients) ->
  receive
    {to, To, Msg} ->
      case maps:find(To, Servers) of
        {ok, Pid} -> nerlFedServer:deliver(Pid, Msg), pump(Servers, Clients);
        error ->
          C = maps:get(To, Clients),
          {C1, _Directive} = nerlFedClient:on_message(Msg, C, env_client(To)),
          pump(Servers, maps:put(To, C1, Clients))
      end;
    {report, _} -> pump(Servers, Clients)
  after ?QUIET_MS -> Clients
  end.

%% every client trains local_steps batches (one round of work)
train_round(Clients, Targets, BatchSizes) ->
  maps:map(fun(Name, C) ->
             train_until_sync(Name, C, maps:get(Name, Targets), maps:get(Name, BatchSizes))
           end, Clients).

train_until_sync(Name, C, Target, N) ->
  nerlFedMockNif:train_quadratic(Name, Target, ?LR),
  case nerlFedClient:on_batch(C, #{n => N, loss => 0.0}, env_client(Name)) of
    {C1, sync} -> C1;
    {C1, continue} -> train_until_sync(Name, C1, Target, N)
  end.

weighted_mean(Targets, BatchSizes) ->
  Total = lists:sum(maps:values(BatchSizes)),
  Dim = length(hd(maps:values(Targets))),
  [lists:sum([maps:get(K, BatchSizes) * lists:nth(I, T) || {K, T} <- maps:to_list(Targets)]) / Total
   || I <- lists:seq(1, Dim)].

close(A, B, Eps) -> lists:foreach(fun({X, Y}) -> ?assert(abs(X - Y) < Eps) end, lists:zip(A, B)).

setup() ->
  nerlFedTensor:set_backend(erlang),
  nerlFedMockNif:start().

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

convergence_test_() ->
  {setup, fun setup/0, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [{timeout, 60, fun fedavg_converges/0},
    {timeout, 60, fun fedadam_converges/0},
    {timeout, 60, fun hierarchical_converges/0},
    {timeout, 60, fun client_final_sync/0}]}.

flat_run(StrategyJson, Rounds) ->
  Targets = #{c1 => [1.0, -2.0, 0.5], c2 => [3.0, 0.0, -1.0], c3 => [-1.0, 4.0, 2.0]},
  Sizes = #{c1 => 10, c2 => 30, c3 => 60},
  [nerlFedMockNif:new_model(C, [float(I), 0.0, -float(I)]) || {C, I} <- [{c1, 5}, {c2, -3}, {c3, 1}]],
  nerlFedMockNif:new_model(ws, [0.0, 0.0, 0.0]),
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"conv">>,
                  <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"c1">>, <<"c2">>, <<"c3">>]},
                  <<"strategy">> => StrategyJson,
                  <<"round">> => #{<<"local_steps">> => 5},
                  <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  {ok, Srv} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [c1, c2, c3],
                                         initial_global => nerlFedMockNif:get_weights_nif(ws), env => env_server()}),
  Clients0 = maps:from_list([{C, nerlFedClient:new(C, Collab, ws, #{})} || C <- [c1, c2, c3]]),
  Joined = maps:map(fun(C, St) -> nerlFedClient:join(St, env_client(C)) end, Clients0),
  Clients1 = pump(#{ws => Srv}, Joined),
  %% the initial global model is broadcast: every client starts from the same weights
  [?assertEqual([0.0, 0.0, 0.0], nerlFedMockNif:values(C)) || C <- [c1, c2, c3]],
  Final = lists:foldl(fun(_, Cs) -> pump(#{ws => Srv}, train_round(Cs, Targets, Sizes)) end, Clients1, lists:seq(1, Rounds)),
  {Version, Global} = nerlFedServer:get_global(Srv),
  ?assertEqual(Rounds, Version),
  [?assertEqual(Version, C#fl_client.version) || C <- maps:values(Final)],
  nerlFedServer:stop(Srv),
  {nerlFedTensor:to_list(Global), weighted_mean(Targets, Sizes), [nerlFedMockNif:values(C) || C <- [c1, c2, c3]]}.

fedavg_converges() ->
  {Global, Expected, ClientModels} = flat_run(#{<<"name">> => <<"fedavg">>}, 30),
  close(Expected, Global, 1.0e-4),
  [close(Global, M, 1.0e-6) || M <- ClientModels].   % every client holds the global model

fedadam_converges() ->
  {Global, Expected, _} = flat_run(#{<<"name">> => <<"fedadam">>, <<"params">> => #{<<"server_lr">> => 0.3}}, 150),
  close(Expected, Global, 0.05).

hierarchical_converges() ->
  Targets = #{a1 => [2.0, 0.0], a2 => [4.0, 2.0], b1 => [-2.0, 6.0]},
  Sizes = #{a1 => 10, a2 => 10, b1 => 20},
  [nerlFedMockNif:new_model(W, [0.0, 0.0]) || W <- [a1, a2, b1, wg, aggA, aggB]],
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"hier">>, <<"paradigm">> => <<"hierarchical">>,
                  <<"roles">> => #{<<"server">> => [<<"wg">>],
                                   <<"aggregators">> => #{<<"aggA">> => [<<"a1">>, <<"a2">>], <<"aggB">> => [<<"b1">>]}},
                  <<"round">> => #{<<"local_steps">> => 3},
                  <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  Start = fun(Name, Children, Parent) ->
            {ok, P} = nerlFedServer:start_link(#{name => Name, collab => Collab, clients => Children, parent => Parent,
                                                 initial_global => nerlFedMockNif:get_weights_nif(Name), env => env_server()}),
            P
          end,
  Servers = #{wg => Start(wg, [aggA, aggB], undefined), aggA => Start(aggA, [a1, a2], wg), aggB => Start(aggB, [b1], wg)},
  nerlFedServer:phase_start(maps:get(aggA, Servers)),
  nerlFedServer:phase_start(maps:get(aggB, Servers)),
  Leaves = #{a1 => aggA, a2 => aggA, b1 => aggB},
  Clients0 = maps:map(fun(C, Agg) -> nerlFedClient:join(nerlFedClient:new(C, Collab, Agg, #{}), env_client(C)) end, Leaves),
  Clients1 = pump(Servers, Clients0),
  [?assert(C#fl_client.joined) || C <- maps:values(Clients1)],
  _ = lists:foldl(fun(_, Cs) -> pump(Servers, train_round(Cs, Targets, Sizes)) end, Clients1, lists:seq(1, 40)),
  {_V, Global} = nerlFedServer:get_global(maps:get(wg, Servers)),
  close(weighted_mean(Targets, Sizes), nerlFedTensor:to_list(Global), 1.0e-3),
  close(nerlFedTensor:to_list(Global), nerlFedMockNif:values(a1), 1.0e-6),
  [nerlFedServer:stop(P) || P <- maps:values(Servers)].

%% clients ending their stream send a final update and resume with the final model
client_final_sync() ->
  [nerlFedMockNif:new_model(W, [0.0]) || W <- [f1, f2, fs]],
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"fin">>, <<"roles">> => #{<<"server">> => <<"fs">>, <<"clients">> => [<<"f1">>, <<"f2">>]},
                  <<"round">> => #{<<"local_steps">> => 100}, <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  {ok, Srv} = nerlFedServer:start_link(#{name => fs, collab => Collab, clients => [f1, f2],
                                         initial_global => nerlFedMockNif:get_weights_nif(fs), env => env_server()}),
  Cs0 = maps:map(fun(C, _) -> nerlFedClient:join(nerlFedClient:new(C, Collab, fs, #{}), env_client(C)) end, #{f1 => x, f2 => x}),
  Cs1 = pump(#{fs => Srv}, Cs0),
  nerlFedMockNif:new_model(f1, [2.0]),
  nerlFedMockNif:new_model(f2, [4.0]),
  {F1, sync} = nerlFedClient:on_stream_end(maps:get(f1, Cs1), env_client(f1)),
  {F2, sync} = nerlFedClient:on_stream_end(maps:get(f2, Cs1), env_client(f2)),
  ?assert(nerlFedClient:is_waiting(F1)),
  Cs2 = pump(#{fs => Srv}, Cs1#{f1 => F1, f2 => F2}),
  ?assertNot(nerlFedClient:is_waiting(maps:get(f1, Cs2))),
  %% zero samples reported -> uniform fallback -> mean
  ?assertEqual([3.0], nerlFedMockNif:values(f1)),
  ?assertEqual([3.0], nerlFedMockNif:values(f2)),
  ?assertEqual(registering, maps:get(state, nerlFedServer:status(Srv))),
  nerlFedServer:stop(Srv).
