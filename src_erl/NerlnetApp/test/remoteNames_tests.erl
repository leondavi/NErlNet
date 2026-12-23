%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Names forwarded by the apiServer (phase of a CSV piece, worker names
%%% of a source) are remote input: they are mapped to existing atoms only (no
%%% atom table growth) and an unknown name is rejected instead of crashing the
%%% handler or the source. Also: stopping torch negotiators that never
%%% started (worker terminate) is a no-op.
%%% @end
%%%-------------------------------------------------------------------
-module(remoteNames_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% POST /updateCSV with a phase that is not an existing atom, or a body that is
%% not a term: 400, no cast to the source, no atom created
http_csv_unknown_phase_test() ->
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, emergency),
  Routes = [{"/updateCSV", castingHandler, [csv, self()]}],
  {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
  try
    Port = ranch:get_port(?MODULE),
    Body = term_to_binary({["w1"], "noSuchPhaseXYZ5521", "1", "float", zlib:compress(<<"1,2\n">>)}),
    ?assertMatch({400, _}, post(Port, Body)),
    ?assertMatch({400, _}, post(Port, <<"not a term">>)),
    ?assertMatch({400, _}, post(Port, term_to_binary({["w1"], "training", "not_a_number", "float", <<>>}))),
    receive {'$gen_cast', Unexpected} -> erlang:error({unexpected_cast, Unexpected}) after 100 -> ok end,
    ?assertError(badarg, list_to_existing_atom("noSuchPhaseXYZ5521"))
  after
    cowboy:stop_listener(?MODULE),
    logger:set_primary_config(level, notice)
  end.

post(Port, Body) ->
  URL = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/updateCSV",
  %% one connection per request: a reused keep-alive connection may be closed by the peer meanwhile
  {ok, {{_, Code, _}, _, Reply}} = httpc:request(post, {URL, [{"connection", "close"}], "application/x-www-form-urlencoded", Body},
                                                 [{timeout, 10000}], [{body_format, binary}]),
  {Code, Reply}.

%% workers of a source: unknown names (not an atom, or not in the workers map)
%% are skipped, known ones keep their order
client_worker_pairs_test() ->
  logger:set_primary_config(level, emergency),
  WorkersMap = #{remoteNamesW1 => remoteNamesC1, remoteNamesW2 => remoteNamesC2},
  Pairs = nerl_tools:get_client_worker_pairs(["remoteNamesW1", "noSuchWorkerXYZ7734", "remoteNamesW2", "remoteNamesC1"], WorkersMap, []),
  logger:set_primary_config(level, notice),
  ?assertEqual([{remoteNamesC1, "remoteNamesW1"}, {remoteNamesC2, "remoteNamesW2"}], Pairs),
  ?assertError(badarg, list_to_existing_atom("noSuchWorkerXYZ7734")).

%% worker terminate stops both negotiators, also when a phase never started them
%% (skipped when the libtorch bridge is not built: nerlTorchNIF fails its on_load)
torch_stop_negotiators_test_() ->
  case code:ensure_loaded(nerlTorchNIF) of
    {module, _} ->
      fun() ->
        Self = self(),
        Pid = spawn(fun() -> Self ! {self(), catch {nerlTorchNIF:stop_train_negotiator(), nerlTorchNIF:stop_predict_negotiator(),
                                                     nerlTorchNIF:stop_train_negotiator()}} end),
        receive {Pid, Result} -> ?assertEqual({ok, ok, ok}, Result)
        after 5000 -> error(no_answer)
        end
      end;
    _ -> []
  end.
