%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of global_accuracy, the accuracy of the forward pass
%%% whose loss gives global_loss:
%%%   * a client reports the accuracy of the first batch it trains on a new
%%%     global model next to its loss (nothing for regression / nan losses)
%%%   * the server reports the sample weighted global_accuracy in the round
%%%     record (no key when no client reported one), hierarchical aggregators
%%%     forward their children's accuracy
%%%   * nerlFedModel:train_accuracy/2 tolerates backends without the NIF
%%%   * workers ask the backend only for the first batch of each global model
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedAccuracy_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(SID, 7).
-define(TIMEOUT, 2000).
-define(QUIET_MS, 40).
-define(PUMP_DEADLINE_MS, 20000).

accuracy_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang), nerlFedMockNif:start() end,
   fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun client_reports_global_accuracy/0, fun accuracy_once_per_global/0, fun no_accuracy_without_backend_value/0,
    fun nan_loss_has_no_accuracy/0, fun server_weights_accuracy/0, fun server_omits_missing_accuracy/0,
    fun hierarchical_forwards_accuracy/0, fun fed_model_train_accuracy/0,
    {timeout, 60, fun worker_reports_accuracy/0}]}.

%%% ---- client ------------------------------------------------------------------

collab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"fedAcc">>, <<"token">> => <<"tok">>,
             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>]},
             <<"round">> => #{<<"local_steps">> => 2}}], #{}),
  C.

env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    get => fun() -> get(model) end,
    set => fun(W) -> put(model, W), ok end}.

t(L) -> nerlFedTensor:from_list(L, float).

sent() ->
  receive {to, _To, Msg} -> [Msg | sent()]
  after 0 -> []
  end.

joined() ->
  put(model, t([5.0, 5.0])),
  C1 = nerlFedClient:join(nerlFedClient:new(a, collab(), ws, #{}), env()),
  [{?FL_JOIN, _, a, _}] = sent(),
  ?assertNot(nerlFedClient:measures_global(C1)),
  {C2, resume} = nerlFedClient:on_message({?FL_JOIN_ACK, "tok", ws, ?SID, 0, {full, t([0.0, 0.0])},
                                           #{round => 0, version => 0}}, C1, env()),
  C2.

global(Round, Version, Values) -> {?FL_GLOBAL, ?SID, Round, Version, {full, t(Values)}}.

client_reports_global_accuracy() ->
  C = joined(),
  ?assert(nerlFedClient:measures_global(C)),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 4, loss => 2.5, accuracy => 0.75}, env()),
  ?assertNot(nerlFedClient:measures_global(C1)),
  %% accuracies of later batches are ignored (only the global model's batch counts)
  {_C2, sync} = nerlFedClient:on_batch(C1, #{n => 4, loss => 1.0, accuracy => 0.1}, env()),
  [{?FL_UPDATE, ?SID, 0, 0, a, _, Meta}] = sent(),
  ?assertMatch(#{global_loss := 2.5, global_accuracy := 0.75, n := 8}, Meta).

%% skipped round (same version): no new model, no accuracy; a newer model is measured again
accuracy_once_per_global() ->
  C = joined(),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1, loss => 3.0, accuracy => 0.5}, env()),
  {C2, sync} = nerlFedClient:on_batch(C1, #{n => 1, loss => 2.0}, env()),
  _ = sent(),
  {C3, resume} = nerlFedClient:on_message(global(0, 0, [0.0, 0.0]), C2, env()),
  ?assertNot(nerlFedClient:measures_global(C3)),
  {C4, continue} = nerlFedClient:on_batch(C3, #{n => 1, loss => 1.5}, env()),
  {C5, sync} = nerlFedClient:on_batch(C4, #{n => 1, loss => 1.4}, env()),
  [{?FL_UPDATE, _, _, _, a, _, Meta1}] = sent(),
  ?assertNot(maps:is_key(global_accuracy, Meta1)),
  {C6, resume} = nerlFedClient:on_message(global(1, 1, [1.0, 1.0]), C5, env()),
  ?assert(nerlFedClient:measures_global(C6)),
  {C7, continue} = nerlFedClient:on_batch(C6, #{n => 1, loss => 0.9, accuracy => 0.875}, env()),
  {_, sync} = nerlFedClient:on_batch(C7, #{n => 1, loss => 0.8}, env()),
  [{?FL_UPDATE, _, _, 1, a, _, Meta2}] = sent(),
  ?assertEqual(0.875, maps:get(global_accuracy, Meta2)).

%% regression backends report no accuracy: the update carries global_loss only
no_accuracy_without_backend_value() ->
  C = joined(),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1, loss => 3.0, accuracy => undefined}, env()),
  {_, sync} = nerlFedClient:on_batch(C1, #{n => 1, loss => 2.0}, env()),
  [{?FL_UPDATE, _, _, _, a, _, Meta}] = sent(),
  ?assertEqual(3.0, maps:get(global_loss, Meta)),
  ?assertNot(maps:is_key(global_accuracy, Meta)).

nan_loss_has_no_accuracy() ->
  C = joined(),
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1, loss => undefined, accuracy => 0.5}, env()),
  {_, sync} = nerlFedClient:on_batch(C1, #{n => 1, loss => 2.0}, env()),
  [{?FL_UPDATE, _, _, _, a, _, Meta}] = sent(),
  ?assertNot(maps:is_key(global_loss, Meta)),
  ?assertNot(maps:is_key(global_accuracy, Meta)).

%%% ---- server ------------------------------------------------------------------

server(Clients) ->
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"fedR">>, <<"token">> => <<"tok">>,
                  <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [atom_to_binary(C) || C <- Clients]},
                  <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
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

update(Pid, Sid, Client, Meta) ->
  nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, Client, {full, t([1.0, 1.0])}, Meta}).

server_weights_accuracy() ->
  {Pid, Sid} = server([a, b, c]),
  update(Pid, Sid, a, #{n => 30, global_loss => 2.0, global_accuracy => 0.5}),
  update(Pid, Sid, b, #{n => 10, global_loss => 4.0, global_accuracy => 1.0}),
  update(Pid, Sid, c, #{n => 20, global_loss => 1.0, global_accuracy => 7.0}),   % out of range: ignored
  R = recv_report(),
  ?assertEqual(0.625, maps:get(global_accuracy, R)),       % (30 * 0.5 + 10 * 1.0) / 40
  ?assert(is_float(maps:get(global_loss, R))),
  _ = jsx:encode(R),
  nerlFedServer:stop(Pid).

%% a regression round: no client reported an accuracy, the record has no key
server_omits_missing_accuracy() ->
  {Pid, Sid} = server([a, b]),
  update(Pid, Sid, a, #{n => 1, global_loss => 2.0}),
  update(Pid, Sid, b, #{n => 1, global_accuracy => <<"high">>}),
  R = recv_report(),
  ?assertNot(maps:is_key(global_accuracy, R)),
  ?assertEqual(2.0, maps:get(global_loss, R)),
  nerlFedServer:stop(Pid).

%% hierarchical: each aggregator sends its children's Σn-weighted accuracy with its
%% update; the root weights the aggregators by their samples
hierarchical_forwards_accuracy() ->
  _ = sent(),
  [nerlFedMockNif:new_model(W, [0.0, 0.0]) || W <- [ha1, ha2, hb1, hwg, haggA, haggB]],
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"hierAcc">>, <<"paradigm">> => <<"hierarchical">>,
                  <<"roles">> => #{<<"server">> => [<<"hwg">>],
                                   <<"aggregators">> => #{<<"haggA">> => [<<"ha1">>, <<"ha2">>], <<"haggB">> => [<<"hb1">>]}},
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
  Servers = #{hwg => Start(hwg, [haggA, haggB], undefined), haggA => Start(haggA, [ha1, ha2], hwg),
              haggB => Start(haggB, [hb1], hwg)},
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
  %% samples / accuracy per leaf: aggA = (1 * 1.0 + 3 * 0.0) / 4 = 0.25, aggB = 1.0 (4 samples)
  Steps = #{ha1 => {1, 1.0}, ha2 => {3, 0.0}, hb1 => {4, 1.0}},
  Train = fun(Cs) -> maps:map(fun(N, C) ->
                                {Samples, Acc} = maps:get(N, Steps),
                                {C1, _} = nerlFedClient:on_batch(C, #{n => Samples, loss => 0.5, accuracy => Acc}, CEnv(N)),
                                C1
                              end, Cs) end,
  Leaves = #{ha1 => haggA, ha2 => haggA, hb1 => haggB},
  {C1, []} = Pump(maps:map(fun(C, Agg) -> nerlFedClient:join(nerlFedClient:new(C, Collab, Agg, #{}), CEnv(C)) end, Leaves), []),
  {_C2, Reports} = Pump(Train(C1), []),
  Acc = maps:from_list([{maps:get(server, R), maps:get(global_accuracy, R)} || R <- Reports, maps:get(round, R) =:= 0]),
  ?assertEqual(0.25, maps:get(haggA, Acc)),
  ?assertEqual(1.0, maps:get(haggB, Acc)),
  ?assertEqual(0.625, maps:get(hwg, Acc)),          % (4 * 0.25 + 4 * 1.0) / 8
  [nerlFedServer:stop(P) || P <- maps:values(Servers)].

%%% ---- backend access ----------------------------------------------------------

fed_model_train_accuracy() ->
  %% a backend module without the NIF (nerlFedMockNif) and the libtorch module
  %% without its native library loaded (or with an unknown model) report nothing
  ?assertEqual(undefined, nerlFedModel:train_accuracy(nerlFedMockNif, m_none)),
  {module, nerlTorchNIF} = code:ensure_loaded(nerlTorchNIF),
  ?assertEqual(undefined, nerlFedModel:train_accuracy(nerlTorchNIF, erlang:unique_integer([positive]))),
  {module, nerlFedMockBackend} = code:ensure_loaded(nerlFedMockBackend),
  put({mock_accuracy, m_acc}, 0.5),
  ?assertEqual(0.5, nerlFedModel:train_accuracy(nerlFedMockBackend, m_acc)),
  put({mock_accuracy, m_acc}, 1),
  ?assertEqual(1.0, nerlFedModel:train_accuracy(nerlFedMockBackend, m_acc)),
  put({mock_accuracy, m_acc}, 1.5),
  ?assertEqual(undefined, nerlFedModel:train_accuracy(nerlFedMockBackend, m_acc)),
  put({mock_accuracy, m_acc}, {error, <<"no model">>}),
  ?assertEqual(undefined, nerlFedModel:train_accuracy(nerlFedMockBackend, m_acc)).

%%% ---- workers -----------------------------------------------------------------

worker_args(ModelId, Init, Target, Accuracy) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, nerlFedMockBackend},
   "0", "none", "none", #{"init" => Init, "target" => Target, "accuracy" => Accuracy}}.

wcollab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"waccfed">>,
             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>, <<"w2">>]},
             <<"round">> => #{<<"local_steps">> => 2, <<"buffer_batches">> => 16},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

pump(Server, Workers, Reports) ->
  receive
    {'$gen_cast', {worker_to_worker_msg, _From, ws, {msg_with_event, fl, Msg}}} ->
      nerlFedServer:deliver(Server, Msg), pump(Server, Workers, Reports);
    {to, To, Msg} ->
      gen_statem:cast(maps:get(To, Workers), {fl, Msg}), pump(Server, Workers, Reports);
    {'$gen_cast', _ClientCast} -> pump(Server, Workers, Reports);
    {report, R} -> pump(Server, Workers, [R | Reports])
  after ?QUIET_MS -> Reports
  end.

pump_until(Server, Workers, Reports, Cond) ->
  pump_until(Server, Workers, Reports, Cond, erlang:monotonic_time(millisecond) + ?PUMP_DEADLINE_MS).
pump_until(Server, Workers, Reports0, Cond, Deadline) ->
  Reports = pump(Server, Workers, Reports0),
  case Cond(Reports) of
    true -> Reports;
    false ->
      case erlang:monotonic_time(millisecond) >= Deadline of
        true -> error({condition_not_reached, nerlFedServer:status(Server)});
        false -> pump_until(Server, Workers, Reports, Cond, Deadline)
      end
  end.

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.

state(Pid) -> element(1, sys:get_state(Pid)).

%% real workers: the round records carry the weighted accuracy, and the backend
%% is asked once per global model (not for every batch)
worker_reports_accuracy() ->
  _ = sent(),
  Collab = wcollab(),
  Me = self(),
  nerlFedMockNif:new_model(wacc_ws, [0.0, 0.0]),
  {ok, Server} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [w1, w2],
                                            initial_global => nerlFedMockNif:get_weights_nif(wacc_ws),
                                            env => #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
                                                     report => fun(R) -> Me ! {report, R}, ok end}}),
  Start = fun(Name, ModelId, Accuracy) ->
            Stats = stats:generate_workers_stats_ets(),
            workerGeneric:start_link({Name, worker_args(ModelId, [1.0, 1.0], [0.0, 0.0], Accuracy),
                                      fun workerFederatedClient:controller/2, {client, #{server => ws}, Collab, Name},
                                      self(), Stats, self()})
          end,
  W1 = Start(w1, wacc_m1, 1.0),
  W2 = Start(w2, wacc_m2, 0.5),
  Workers = #{w1 => W1, w2 => W2},
  [gen_statem:cast(W, {training}) || W <- [W1, W2]],
  [begin gen_statem:cast(W, {start_stream, s1}), gen_statem:cast(W, batch(0)) end || W <- [W1, W2]],
  R0 = pump_until(Server, Workers, [], fun(_) -> state(W1) =/= fl_sync andalso state(W2) =/= fl_sync end),
  R1 = lists:foldl(fun(I, Acc) -> [gen_statem:cast(W, batch(I)) || W <- [W1, W2]], pump(Server, Workers, Acc) end,
                   R0, lists:seq(1, 5)),
  Reports = pump_until(Server, Workers, R1, fun(Rs) -> length([R || R <- Rs, not maps:get(skipped, R)]) >= 2 end),
  Rounds = [R || R <- Reports, not maps:get(skipped, R), length(maps:get(participants, R)) =:= 2],
  ?assertNotEqual([], Rounds),
  %% equal samples per client: (1.0 + 0.5) / 2
  [?assertEqual(0.75, maps:get(global_accuracy, R)) || R <- Rounds],
  %% one backend call per global model a worker trained on (6 batches, local_steps 2: 3 models)
  Calls = nerlFedMockNif:counted(accuracy_calls, wacc_m1),
  ?assert(Calls >= 2 andalso Calls =< 4),
  [gen_statem:cast(W, {idle}) || W <- [W1, W2]],
  pump(Server, Workers, []),
  nerlFedServer:stop(Server).
