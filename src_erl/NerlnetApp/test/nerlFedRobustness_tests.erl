%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the federated processes with fl messages they cannot
%%% use (remote input). The coordinator (nerlFedServer, linked to the server
%%% worker) and a federated client worker (linked to its client) reject or
%%% ignore them and keep running: a crash would end every worker of the
%%% client for the rest of the experiment.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedRobustness_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

collab(Over) ->
  Entry = maps:merge(#{<<"name">> => <<"fedT">>, <<"token">> => <<"tok">>,
                       <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>, <<"b">>]},
                       <<"participation">> => #{<<"deadline_ms">> => 0}}, Over),
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  C.

env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    multicast => fun(Tos, Msg) -> [Me ! {to, T, Msg} || T <- Tos], ok end,
    report => fun(_) -> ok end, commit => fun(_) -> ok end}.

server(C) ->
  {ok, Pid} = nerlFedServer:start_link(#{name => ws, collab => C, clients => [a, b],
                                         initial_global => nerlFedTensor:from_list([0.0, 0.0], float), env => env()}),
  Pid.

alive(Pid) ->
  receive {'EXIT', Pid, Reason} -> {died, Reason}
  after 300 -> alive
  end.

flush() -> receive _ -> flush() after 0 -> ok end.

in_process(F) ->
  Self = self(),
  {Pid, Ref} = spawn_monitor(fun() ->
                                 process_flag(trap_exit, true),
                                 logger:set_process_metadata(#{}),
                                 nerlFedTensor:set_backend(erlang),
                                 Self ! {self(), F()}
                             end),
  receive
    {Pid, Result} -> erlang:demonitor(Ref, [flush]), Result;
    {'DOWN', Ref, process, Pid, Reason} -> {test_process_died, Reason}
  end.

server_test_() ->
  {setup, fun() -> logger:set_primary_config(level, none) end, fun(_) -> logger:set_primary_config(level, notice) end,
   [?_assertEqual(alive, in_process(fun stale_update_with_bad_final/0)),
    ?_assertEqual(alive, in_process(fun bad_payload_of_other_base/0)),
    ?_assertEqual(alive, in_process(fun huge_sample_counts/0)),
    ?_assertEqual(alive, in_process(fun fl_round_start_bad_config/0)),
    ?_assertEqual(alive, in_process(fun fl_global_of_other_shape/0))]}.

%% no round open: the meta of the update is not validated on this path
stale_update_with_bad_final() ->
  P = server(collab(#{})),
  nerlFedServer:deliver(P, {?FL_UPDATE, 0, 0, 0, a, {full, nerlFedTensor:from_list([1.0, 1.0], float)}, #{final => 1}}),
  alive(P).

bad_payload_of_other_base() ->
  C = collab(#{}),
  P = server(C),
  nerlFedServer:deliver(P, {?FL_JOIN, maps:get(token, C), a, #{}}),
  nerlFedServer:deliver(P, {?FL_JOIN, maps:get(token, C), b, #{}}),
  timer:sleep(50),
  #{sid := Sid, round := Round, state := collecting} = nerlFedServer:status(P),
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, Round, 99, a, garbage, #{}}),
  alive(P).

%% numbers the coordinator sums over rounds (median: batch aggregation)
huge_sample_counts() ->
  C = collab(#{<<"strategy">> => #{<<"name">> => <<"median">>}}),
  P = server(C),
  nerlFedServer:deliver(P, {?FL_JOIN, maps:get(token, C), a, #{}}),
  timer:sleep(50),
  W = {full, nerlFedTensor:from_list([1.0, 1.0], float)},
  lists:foreach(fun(_) ->
                    #{sid := Sid, round := R, version := V} = nerlFedServer:status(P),
                    nerlFedServer:deliver(P, {?FL_UPDATE, Sid, R, V, a, W, #{n => 1.0e308}}),
                    timer:sleep(50)
                end, lists:seq(1, 3)),
  alive(P).

worker_args(Backend, Id) ->
  {Id, "", "", "", "", "", "", "", "", "", "", "", {backend_module, Backend}, "0", "none", "none", #{"init" => [0.0, 0.0]}}.

fed_worker(Backend, Name, Id) ->
  [C] = nerlFedConfig:parse_collaborations([#{<<"name">> => <<"wfed">>,
                                              <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>]},
                                              <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  workerGeneric:start_link({Name, worker_args(Backend, Id), fun workerFederatedClient:controller/2,
                            {client, #{server => ws}, C, Name}, self(), stats:generate_workers_stats_ets(), self()}).

fl_round_start_bad_config() ->
  W = fed_worker(nerlFedMockBackend, w1, robust_m1),
  gen_statem:cast(W, {fl, {?FL_ROUND_START, 1, 1, 0, not_a_map}}),
  R = alive(W), flush(), R.

%% a global model of another shape: the backend refuses it ({error, _} like the NIFs)
fl_global_of_other_shape() ->
  W = fed_worker(nerlFedStrictBackend, w2, robust_m2),
  gen_statem:cast(W, {fl, {?FL_GLOBAL, 12345, 0, 5, {full, nerlFedTensor:from_list([1.0, 2.0, 3.0], float)}}}),
  R = alive(W), flush(), R.
