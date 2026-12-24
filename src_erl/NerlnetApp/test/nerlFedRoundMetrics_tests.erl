%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the per round metrics and of on_wait = continue:
%%%   * a client reports the loss of the first batch it trains on a new global
%%%     model (global_loss: federated evaluation, no extra computation)
%%%   * the round record carries global_loss (sample weighted), client_loss,
%%%     closed_by and the strategy details, and encodes as json
%%%   * on_wait = continue keeps the batches trained while an update was
%%%     unanswered: w = global + (w_now - w_sent), their samples count
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedRoundMetrics_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(SID, 7).
-define(TIMEOUT, 2000).

collab(OnWait) ->
  Entry = #{<<"name">> => <<"fedM">>, <<"token">> => <<"tok">>,
            <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>]},
            <<"round">> => #{<<"local_steps">> => 2, <<"on_wait">> => OnWait}},
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  C.

env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    get => fun() -> get(model) end,
    set => fun(W) -> put(model, W), ok end}.

t(L) -> nerlFedTensor:from_list(L, float).
model() -> nerlFedTensor:to_list(get(model)).

sent() ->
  receive {to, _To, Msg} -> [Msg | sent()]
  after 0 -> []
  end.

joined(OnWait) ->
  put(model, t([5.0, 5.0])),
  C0 = nerlFedClient:new(a, collab(OnWait), ws, #{}),
  C1 = nerlFedClient:join(C0, env()),
  [{?FL_JOIN, _, a, _}] = sent(),
  {C2, resume} = nerlFedClient:on_message({?FL_JOIN_ACK, "tok", ws, ?SID, 0, {full, t([0.0, 0.0])},
                                           #{round => 0, version => 0}}, C1, env()),
  C2.

global(Round, Version, Values) -> {?FL_GLOBAL, ?SID, Round, Version, {full, t(Values)}}.

metrics_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang) end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun client_reports_global_loss/0, fun global_loss_once_per_global/0,
    fun continue_keeps_progress/0, fun continue_without_progress/0, fun buffer_applies_global/0,
    fun round_record_metrics/0, fun krum_fallback_reported/0, fun hierarchical_round_records/0]}.

%% the loss of the first batch after the global model is the global model's loss
client_reports_global_loss() ->
  C = joined(<<"buffer">>),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 4, loss => 2.5}, env()),
  {_C2, sync} = nerlFedClient:on_batch(C1, #{n => 4, loss => 1.0}, env()),
  [{?FL_UPDATE, ?SID, 0, 0, a, _, Meta}] = sent(),
  ?assertMatch(#{global_loss := 2.5, loss := 1.0, n := 8}, Meta).

%% the next update without a new global model carries no global_loss; the next
%% global model is measured again
global_loss_once_per_global() ->
  C = joined(<<"buffer">>),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1, loss => 3.0}, env()),
  {C2, sync} = nerlFedClient:on_batch(C1, #{n => 1, loss => 2.0}, env()),
  _ = sent(),
  %% skipped round: same version re-sent, no new model to evaluate
  {C3, resume} = nerlFedClient:on_message(global(0, 0, [0.0, 0.0]), C2, env()),
  {C4, continue} = nerlFedClient:on_batch(C3, #{n => 1, loss => 1.5}, env()),
  {C5, sync} = nerlFedClient:on_batch(C4, #{n => 1, loss => 1.4}, env()),
  [{?FL_UPDATE, _, _, _, a, _, Meta1}] = sent(),
  ?assertNot(maps:is_key(global_loss, Meta1)),
  {C6, resume} = nerlFedClient:on_message(global(1, 1, [1.0, 1.0]), C5, env()),
  {C7, continue} = nerlFedClient:on_batch(C6, #{n => 1, loss => 0.9}, env()),
  {_, sync} = nerlFedClient:on_batch(C7, #{n => 1, loss => 0.8}, env()),
  [{?FL_UPDATE, _, _, 1, a, _, Meta2}] = sent(),
  ?assertEqual(0.9, maps:get(global_loss, Meta2)).

%% continue: the update is sent with w = [1, 1]; two batches move it to [3, 2]
%% before the global model [10, 10] arrives: the client continues from
%% [12, 11] and the two batches count in its next update
continue_keeps_progress() ->
  C = joined(<<"continue">>),
  put(model, t([1.0, 1.0])),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1}, env()),
  {C2, continue} = nerlFedClient:on_batch(C1, #{n => 1}, env()),   % update sent, keeps training
  [{?FL_UPDATE, _, _, _, a, _, _}] = sent(),
  put(model, t([3.0, 2.0])),
  {C3, continue} = nerlFedClient:on_batch(C2, #{n => 5}, env()),
  {C4, continue} = nerlFedClient:on_batch(C3, #{n => 5}, env()),
  {C5, resume} = nerlFedClient:on_message(global(0, 1, [10.0, 10.0]), C4, env()),
  ?assertEqual([12.0, 11.0], model()),
  ?assertEqual(t([10.0, 10.0]), C5#fl_client.base),
  ?assertEqual({2, 10}, {C5#fl_client.steps, C5#fl_client.samples}),
  %% local_steps = 2 reached: the next batch sends the update (12 samples)
  {_C6, continue} = nerlFedClient:on_batch(C5, #{n => 2}, env()),
  [{?FL_UPDATE, _, 1, 1, a, _, #{n := 12, steps := 3}}] = sent().

continue_without_progress() ->
  C = joined(<<"continue">>),
  put(model, t([1.0, 1.0])),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1}, env()),
  {C2, continue} = nerlFedClient:on_batch(C1, #{n => 1}, env()),
  _ = sent(),
  {_C3, resume} = nerlFedClient:on_message(global(0, 1, [10.0, 10.0]), C2, env()),
  ?assertEqual([10.0, 10.0], model()).

%% buffer (and block): the client waited, the global model replaces the weights
buffer_applies_global() ->
  C = joined(<<"buffer">>),
  put(model, t([1.0, 1.0])),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1}, env()),
  {C2, sync} = nerlFedClient:on_batch(C1, #{n => 1}, env()),
  _ = sent(),
  {C3, resume} = nerlFedClient:on_message(global(0, 1, [10.0, 10.0]), C2, env()),
  ?assertEqual([10.0, 10.0], model()),
  ?assertEqual({0, 0}, {C3#fl_client.steps, C3#fl_client.samples}).

%%% ---- server side -------------------------------------------------------------

server(StrategyJson, Clients) ->
  Entry = #{<<"name">> => <<"fedR">>, <<"token">> => <<"tok">>,
            <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [atom_to_binary(C) || C <- Clients]},
            <<"strategy">> => StrategyJson,
            <<"participation">> => #{<<"deadline_ms">> => 0}},
  [Collab] = nerlFedConfig:parse_collaborations([Entry], #{}),
  Me = self(),
  Env = #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
          report => fun(R) -> Me ! {report, R}, ok end},
  {ok, Pid} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => Clients,
                                         initial_global => t([0.0, 0.0]), env => Env}),
  [nerlFedServer:deliver(Pid, {?FL_JOIN, "tok", C, #{}}) || C <- Clients],
  _ = nerlFedServer:status(Pid),
  _ = sent(),
  {Pid, maps:get(sid, nerlFedServer:status(Pid))}.

recv_report() ->
  receive {report, R} -> R
  after ?TIMEOUT -> error(no_report)
  end.

round_record_metrics() ->
  {Pid, Sid} = server(#{<<"name">> => <<"fedavg">>}, [a, b]),
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, a, {full, t([1.0, 1.0])}, #{n => 30, loss => 0.5, global_loss => 2.0}}),
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, b, {full, t([2.0, 2.0])}, #{n => 10, loss => 0.7, global_loss => 4.0}}),
  R = recv_report(),
  ?assertEqual(2.5, maps:get(global_loss, R)),                 % (30 * 2 + 10 * 4) / 40
  ?assertEqual(#{a => 0.5, b => 0.7}, maps:get(client_loss, R)),
  ?assertEqual(complete, maps:get(closed_by, R)),
  _ = jsx:encode(R),                                           % the client posts it as json
  nerlFedServer:stop(Pid).

krum_fallback_reported() ->
  {Pid, Sid} = server(#{<<"name">> => <<"krum">>}, [a, b]),
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, a, {full, t([1.0, 1.0])}, #{n => 1}}),
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, b, {full, t([2.0, 2.0])}, #{n => 1, global_loss => bad}}),
  R = recv_report(),
  ?assertEqual(median, maps:get(fallback, R)),
  ?assertEqual(null, maps:get(global_loss, R)),
  _ = jsx:encode(R),
  nerlFedServer:stop(Pid).

%% Hierarchical: the root server and every aggregator report rounds under the
%% collaboration's name with their own round numbers, the aggregators after the
%% root (they adopt its model). The records say who reported them (role server |
%% aggregator) so the apiServer keeps the root's record of a round instead of
%% replacing it by an aggregator's.
hierarchical_round_records() ->
  _ = sent(),   % messages of the earlier tests
  nerlFedMockNif:start(),
  [nerlFedMockNif:new_model(W, [0.0, 0.0]) || W <- [a1, b1, wg, aggA, aggB]],
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"hier">>, <<"paradigm">> => <<"hierarchical">>,
                  <<"roles">> => #{<<"server">> => [<<"wg">>],
                                   <<"aggregators">> => #{<<"aggA">> => [<<"a1">>], <<"aggB">> => [<<"b1">>]}},
                  <<"round">> => #{<<"local_steps">> => 1},
                  <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  Me = self(),
  Env = #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
          multicast => fun(Tos, Msg) -> [Me ! {to, T, Msg} || T <- Tos], ok end,
          report => fun(R) -> Me ! {report, R}, ok end},
  Start = fun(Name, Children, Parent) ->
            {ok, P} = nerlFedServer:start_link(#{name => Name, collab => Collab, clients => Children, parent => Parent,
                                                 initial_global => nerlFedMockNif:get_weights_nif(Name), env => Env}),
            P
          end,
  Servers = #{wg => Start(wg, [aggA, aggB], undefined), aggA => Start(aggA, [a1], wg), aggB => Start(aggB, [b1], wg)},
  CEnv = fun(Name) -> #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
                        get => fun() -> nerlFedMockNif:get_weights_nif(Name) end,
                        set => fun({B, T}) -> ok = nerlFedMockNif:set_weights_nif(Name, B, T) end} end,
  Pump = fun Pump(Cs, Rs) ->
           receive
             {to, To, Msg} ->
               case maps:find(To, Servers) of
                 {ok, Pid} -> nerlFedServer:deliver(Pid, Msg), Pump(Cs, Rs);
                 error -> {C1, _} = nerlFedClient:on_message(Msg, maps:get(To, Cs), CEnv(To)), Pump(Cs#{To => C1}, Rs)
               end;
             {report, R} -> Pump(Cs, Rs ++ [R])
           after 50 -> {Cs, Rs}
           end
         end,
  Train = fun(Cs) -> maps:map(fun(N, C) -> {C1, _} = nerlFedClient:on_batch(C, #{n => 1, loss => 0.5}, CEnv(N)), C1 end, Cs) end,
  Leaves = #{a1 => aggA, b1 => aggB},
  {C1, []} = Pump(maps:map(fun(C, Agg) -> nerlFedClient:join(nerlFedClient:new(C, Collab, Agg, #{}), CEnv(C)) end, Leaves), []),
  {C2, R1} = Pump(Train(C1), []),
  {_C3, R2} = Pump(Train(C2), []),
  Records = [{maps:get(round, R), maps:get(server, R), maps:get(role, R)} || R <- R1 ++ R2],
  ?assertEqual([{0, aggA, aggregator}, {0, aggB, aggregator}, {0, wg, server},
                {1, aggA, aggregator}, {1, aggB, aggregator}, {1, wg, server}], lists:sort(Records)),
  [nerlFedServer:stop(P) || P <- maps:values(Servers)].
