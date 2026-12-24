%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of model checkpoints (saveModels / loadModels, train param
%%% init_checkpoint):
%%% - nerlCheckpoint: directories (default, relative, allowed absolute roots,
%%%   NERLNET_CHECKPOINT_DIRS) and refused paths (traversal, hidden or odd
%%%   components, absolute paths elsewhere), request bodies;
%%% - workerGeneric: save / load in idle, train and predict, postponed while a
%%%   batch is in the backend, errors reported, init_checkpoint at creation;
%%% - clientStatem: a request reaches the workers of the client with the
%%%   directory resolved on the device;
%%% - actionHandler: bodies of the new actions.
%%%
%%% This module is the worker backend (nerlFedMockBackend + save / load of the
%%% mock weights as files); the test process plays the client statem.
%%% @end
%%%-------------------------------------------------------------------
-module(modelCheckpoint_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3, save_model_nif/2, load_model_nif/2]).

-define(CTRL, model_checkpoint_tests_ctrl).
-define(SETTINGS_ETS, nerlnet_data).
-define(WAIT_MS, 1000).

%%% ------------------------------------------------------------------
%%% Backend
%%% ------------------------------------------------------------------

new_nerlworker_nif(ModelId, Type, Args, TrainParams) ->
  ets:insert(?CTRL, {train_params, TrainParams}),
  nerlFedMockBackend:new_nerlworker_nif(ModelId, Type, Args, TrainParams).
start_train_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_train_negotiator(ModelId, WorkerPid).
start_predict_negotiator(ModelId, WorkerPid) -> nerlFedMockBackend:start_predict_negotiator(ModelId, WorkerPid).
stop_train_negotiator() -> nerlFedMockBackend:stop_train_negotiator().
stop_predict_negotiator() -> nerlFedMockBackend:stop_predict_negotiator().
get_weights_nif(ModelId) -> nerlFedMockBackend:get_weights_nif(ModelId).
set_weights_nif(ModelId, Bin, Type) -> nerlFedMockBackend:set_weights_nif(ModelId, Bin, Type).
call_to_predict(ModelId, Tensor, BatchID, SourceName) -> nerlFedMockBackend:call_to_predict(ModelId, Tensor, BatchID, SourceName).

%% a held backend answers nothing (the test sends the loss)
call_to_train(ModelId, Tensor, BatchID, SourceName) ->
  case ets:lookup_element(?CTRL, hold, 2) of
    true -> ok;
    false -> nerlFedMockBackend:call_to_train(ModelId, Tensor, BatchID, SourceName)
  end.

save_model_nif(ModelId, Path) ->
  file:write_file(Path, term_to_binary(nerlFedMockNif:get_weights_nif(ModelId))).

load_model_nif(ModelId, Path) ->
  case file:read_file(Path) of
    {ok, Bin} ->
      {W, Type} = binary_to_term(Bin),
      nerlFedMockNif:set_weights_nif(ModelId, W, Type);
    {error, Reason} -> {error, Reason}
  end.

%%% ------------------------------------------------------------------
%%% Fixture
%%% ------------------------------------------------------------------

setup() ->
  Runtime = nerl_test_runtime:setup(),
  undefined = ets:whereis(?SETTINGS_ETS),
  Parent = self(),
  Owner = spawn(fun() ->
                  ets:new(?CTRL, [named_table, public, set]),
                  ets:insert(?CTRL, [{hold, false}]),
                  ets:new(?SETTINGS_ETS, [named_table, public, set]),
                  nerlSettings:store(#{workerBatchTimeoutMs => 0}),
                  Parent ! ready,
                  receive stop -> ok end
                end),
  receive ready -> ok end,
  nerlFedTensor:set_backend(erlang),
  nerlFedMockNif:start(),
  {Owner, Runtime}.

cleanup({Owner, Runtime}) ->
  Ref = monitor(process, Owner),
  Owner ! stop,
  receive {'DOWN', Ref, process, Owner, _} -> ok end,
  nerlFedTensor:set_backend(auto),
  os:unsetenv("NERLNET_CHECKPOINT_DIRS"),
  nerl_test_runtime:cleanup(Runtime).

checkpoint_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   fun({_Owner, Runtime}) ->
     [{"directories", fun() -> directories(Runtime) end},
      {"requests", fun requests/0},
      {timeout, 30, {"worker save / load", fun() -> worker_save_load(Runtime) end}},
      {timeout, 30, {"worker init_checkpoint", fun() -> worker_init_checkpoint(Runtime) end}},
      {"client request", fun() -> client_request(Runtime) end},
      {"action bodies", fun action_bodies/0}]
   end}.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

worker_args(ModelId, Extra) ->
  {ModelId, "", "", "", "", "", "", "", "", "", "", "", {backend_module, ?MODULE},
   "0", "none", "none", maps:merge(#{"init" => [0.0, 0.0], "target" => [1.0, 1.0]}, Extra)}.

start_worker(Name, ModelId, Extra) ->
  Stats = stats:generate_workers_stats_ets(),
  Pid = workerGeneric:start_link({Name, worker_args(ModelId, Extra), fun workerNN:controller/2, none, self(), Stats, self()}),
  unlink(Pid),
  Pid.

batch(I) -> {sample, s1, I, nerlFedTensor:from_list([1.0, 2.0, 3.0, 4.0], {4, 1, 1}, float)}.

done() ->
  receive
    {'$gen_cast', {checkpoint_done, _, _, _, _} = Msg} -> Msg;
    {'$gen_cast', _Other} -> done()
  after ?WAIT_MS -> error(no_checkpoint_done)
  end.

no_done() ->
  receive
    {'$gen_cast', {checkpoint_done, _, _, _, _} = Msg} -> error({unexpected, Msg});
    {'$gen_cast', _Other} -> no_done()
  after 100 -> ok
  end.

weights(ModelId) -> nerlFedTensor:to_list(nerlFedMockNif:get_weights_nif(ModelId)).

state(Pid) -> element(1, sys:get_state(Pid)).

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

directories(Runtime) ->
  Root = filename:join(nerl_test_runtime:root(Runtime), "checkpoints"),
  ?assertEqual(Root, nerlCheckpoint:root()),
  ?assertEqual({ok, filename:join(Root, "default")}, nerlCheckpoint:resolve_dir(undefined)),
  ?assertEqual({ok, filename:join(Root, "default")}, nerlCheckpoint:resolve_dir(<<>>)),
  ?assertEqual({ok, filename:join([Root, "exp1", "round-3"])}, nerlCheckpoint:resolve_dir(<<"exp1/round-3">>)),
  Inside = filename:join(nerl_test_runtime:root(Runtime), "mine"),
  ?assertEqual({ok, Inside}, nerlCheckpoint:resolve_dir(list_to_binary(Inside))),
  %% refused: traversal, hidden / odd components, other absolute directories, junk
  [?assertMatch({error, _}, nerlCheckpoint:resolve_dir(D))
   || D <- [<<"../x">>, <<"a/../../x">>, <<".hidden">>, <<"a/.b">>, <<"a b">>, <<"a;b">>, <<"x/..">>,
            list_to_binary(Inside ++ "/../../x"), <<"/etc">>, <<"/tmp/elsewhere">>, <<0, 1>>, 42]],
  ?assertEqual({error, checkpoint_dir_not_allowed}, nerlCheckpoint:resolve_dir(<<"/tmp/elsewhere">>)),
  %% the owner of a device may allow more directories
  Extra = nerl_test_runtime:base(Runtime) ++ "/models",
  os:putenv("NERLNET_CHECKPOINT_DIRS", "relative/ignored:" ++ Extra),
  ?assertEqual({ok, Extra ++ "/exp"}, nerlCheckpoint:resolve_dir(list_to_binary(Extra ++ "/exp"))),
  ?assertMatch({error, _}, nerlCheckpoint:resolve_dir(list_to_binary(Extra ++ "/../x"))),
  os:unsetenv("NERLNET_CHECKPOINT_DIRS"),
  ?assertEqual({error, checkpoint_dir_not_allowed}, nerlCheckpoint:resolve_dir(list_to_binary(Extra ++ "/exp"))),
  ?assertEqual("w1.pt", nerlCheckpoint:file_name(w1, nerlTorchNIF)),
  ?assertEqual("w1.onnx", nerlCheckpoint:file_name(w1, nerlOnnxNIF)).

requests() ->
  _ = [ck_w1, ck_w2],
  ?assertEqual({ok, #{request => 3, workers => all, dir => undefined}}, nerlCheckpoint:parse_request(<<"{\"request\": 3}">>)),
  ?assertEqual({ok, #{request => 4, workers => [ck_w1, ck_w2], dir => <<"exp">>}},
               nerlCheckpoint:parse_request(<<"{\"request\": 4, \"workers\": [\"ck_w2\", \"ck_w1\"], \"dir\": \"exp\"}">>)),
  ?assertEqual({ok, #{request => 0, workers => all, dir => undefined}},
               nerlCheckpoint:parse_request(<<"{\"workers\": \"all\", \"dir\": null}">>)),
  ?assertEqual({error, unknown_worker}, nerlCheckpoint:parse_request(<<"{\"workers\": [\"no_such_worker_name_xyz\"]}">>)),
  ?assertEqual({error, bad_request_id}, nerlCheckpoint:parse_request(<<"{\"request\": -1}">>)),
  ?assertEqual({error, bad_workers}, nerlCheckpoint:parse_request(<<"{\"workers\": 5}">>)),
  ?assertEqual({error, bad_checkpoint_dir}, nerlCheckpoint:parse_request(<<"{\"dir\": 5}">>)),
  ?assertEqual({error, bad_json}, nerlCheckpoint:parse_request(<<"{">>)),
  ?assertEqual({error, not_an_object}, nerlCheckpoint:parse_request(<<"[1]">>)).

worker_save_load(Runtime) ->
  Dir = filename:join([nerl_test_runtime:root(Runtime), "checkpoints", "t1"]),
  W = start_worker(ck_w1, ck_model1, #{}),
  File = filename:join(Dir, "ck_w1.pt"),
  %% idle: saved at once (the directory is created)
  gen_statem:cast(W, {checkpoint, save, Dir, 1}),
  ?assertEqual({checkpoint_done, 1, ck_w1, save, {ok, File}}, done()),
  ?assert(filelib:is_regular(File)),
  Saved = weights(ck_model1),
  %% train a batch (the weights move), then load the checkpoint back
  gen_statem:cast(W, {training}),
  gen_statem:cast(W, batch(0)),
  receive {'$gen_cast', {loss, ck_w1, s1, _, _, _, 0, _}} -> ok after ?WAIT_MS -> error(no_loss) end,
  ?assertNotEqual(Saved, weights(ck_model1)),
  gen_statem:cast(W, {checkpoint, load, Dir, 2}),
  ?assertEqual({checkpoint_done, 2, ck_w1, load, {ok, File}}, done()),
  ?assertEqual(Saved, weights(ck_model1)),
  %% a batch in the backend: the checkpoint waits for its result
  ets:insert(?CTRL, {hold, true}),
  gen_statem:cast(W, batch(1)),
  gen_statem:cast(W, {checkpoint, save, Dir, 3}),
  ?assertEqual(wait, state(W)),
  no_done(),
  ets:insert(?CTRL, {hold, false}),
  gen_statem:cast(W, {loss, nerlFedTensor:from_list([0.5], float), 1.0, 1, s1}),
  ?assertMatch({checkpoint_done, 3, ck_w1, save, {ok, File}}, done()),
  %% errors are answered, the worker keeps running (predict state)
  gen_statem:cast(W, {idle}),
  gen_statem:cast(W, {predict}),
  gen_statem:cast(W, {checkpoint, load, filename:join(Dir, "missing"), 4}),
  ?assertEqual({checkpoint_done, 4, ck_w1, load, {error, no_such_checkpoint}}, done()),
  gen_statem:cast(W, {checkpoint, rename, Dir, 5}),
  ?assertMatch({checkpoint_done, 5, ck_w1, rename, {error, {unknown_checkpoint_op, rename}}}, done()),
  ?assertEqual(predict, state(W)),
  gen_statem:stop(W).

worker_init_checkpoint(Runtime) ->
  Dir = filename:join([nerl_test_runtime:root(Runtime), "checkpoints", "t2"]),
  W1 = start_worker(ck_w2, ck_model2, #{"init" => [3.0, 4.0]}),
  gen_statem:cast(W1, {checkpoint, save, Dir, 1}),
  {checkpoint_done, 1, ck_w2, save, {ok, _}} = done(),
  gen_statem:stop(W1),
  %% a new worker starts from the saved weights; the backend never sees the param
  W2 = start_worker(ck_w3, ck_model3, #{"init" => [0.0, 0.0], "init_checkpoint" => "t2/ck_w2.pt"}),
  ?assertEqual([3.0, 4.0], weights(ck_model3)),
  ?assertNot(maps:is_key("init_checkpoint", ets:lookup_element(?CTRL, train_params, 2))),
  gen_statem:stop(W2),
  %% a checkpoint that does not exist or is outside the allowed directories fails the worker
  process_flag(trap_exit, true),
  [?assertMatch({error, {init_checkpoint_failed, _}},
                gen_statem:start(workerGeneric, {ck_w4, worker_args(ck_model4, #{"init_checkpoint" => P}),
                                                 fun workerNN:controller/2, none, self(),
                                                 stats:generate_workers_stats_ets(), self()}, []))
   || P <- ["t2/missing.pt", "../../etc/passwd", "/etc/passwd"]],
  process_flag(trap_exit, false).

client_request(Runtime) ->
  put(client_stats_ets, stats:generate_stats_ets()),
  Workers = ets:new(workers_ets, [set]),
  ets:insert(Workers, {ck_w1, {self(), args}}),
  Ets = ets:new(client_data, [set, public]),
  ets:insert(Ets, [{workers_ets, Workers}, {active_workers_streams, []}, {myName, c1}]),
  State = {client_statem_state, c1, Ets, undefined, []},
  Body = term_to_binary({save, 9, [ck_w1, ck_w2], <<"exp">>}), % ck_w2 belongs to another client
  ?assertMatch({keep_state, _}, clientStatem:training(cast, {models_checkpoint, Body}, State)),
  Dir = filename:join([nerl_test_runtime:root(Runtime), "checkpoints", "exp"]),
  ?assertEqual({'$gen_cast', {checkpoint, save, Dir, 9}}, receive M -> M after ?WAIT_MS -> none end),
  ?assertEqual(none, receive M2 -> M2 after 50 -> none end),
  %% malformed bodies are counted
  ?assertMatch({keep_state, _}, clientStatem:predict(cast, {models_checkpoint, <<"junk">>}, State)),
  ?assertMatch({keep_state, _}, clientStatem:predict(cast, {models_checkpoint, term_to_binary({delete, 1, [], <<>>})}, State)),
  ?assertEqual(2, stats:get_bad_messages(get(client_stats_ets))).

action_bodies() ->
  Self = self(),
  _ = [ck_w1],
  ok = actionHandler:dispatch(saveModels, <<"{\"request\": 1, \"workers\": [\"ck_w1\"]}">>, [saveModels, Self]),
  ?assertMatch({'$gen_cast', {saveModels, _}}, receive M1 -> M1 after 100 -> none end),
  ok = actionHandler:dispatch(loadModels, <<"{\"request\": 2}">>, [loadModels, Self]),
  ?assertMatch({'$gen_cast', {loadModels, _}}, receive M2 -> M2 after 100 -> none end),
  ?assertMatch({error, _}, actionHandler:dispatch(saveModels, <<"{\"workers\": [\"no_such_worker_xyz\"]}">>, [saveModels, Self])),
  ?assertMatch({error, _}, actionHandler:dispatch(loadModels, <<"junk">>, [loadModels, Self])),
  Done = term_to_binary({1, ck_w1, save, {ok, <<"/x/ck_w1.pt">>}}),
  ok = actionHandler:dispatch(modelsCheckpointDone, Done, [modelsCheckpointDone, Self]),
  ?assertMatch({'$gen_cast', {modelsCheckpointDone, Done}}, receive M3 -> M3 after 100 -> none end),
  [?assertMatch({error, _}, actionHandler:dispatch(modelsCheckpointDone, B, [modelsCheckpointDone, Self]))
   || B <- [<<"junk">>, term_to_binary({1, ck_w1, delete, {ok, <<>>}}), term_to_binary({1, "w", save, {ok, <<>>}})]].
