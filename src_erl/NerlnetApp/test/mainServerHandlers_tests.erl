%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Input validation of the main server handlers (ackHandler,
%%% actionHandler, initHandler): a malformed body is rejected by dispatch/3
%%% ({error, _} -> HTTP 400) and never reaches mainGenserver, where it would
%%% crash the server (binary_to_term) or create atoms from remote input.
%%% @end
%%%-------------------------------------------------------------------
-module(mainServerHandlers_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% entity names used below must exist as atoms (they do on a deployed device)
-define(TAG_SINK, mainServerHandlersTagSink).
-define(KNOWN_NAMES, [mainHandlersTestSource, mainHandlersTestClient, mainHandlersTestDevice]).

%% casts left over by a failed test must not leak into the next one
flush() ->
  receive {'$gen_cast', _} -> flush() after 0 -> ok end.

no_cast() ->
  receive {'$gen_cast', Msg} -> erlang:error({unexpected_cast, Msg})
  after 50 -> ok
  end.

got_cast() ->
  receive {'$gen_cast', Msg} -> Msg
  after 1000 -> erlang:error(no_cast)
  end.

%%% ackHandler ----------------------------------------------------------
ack_valid_bodies_test() ->
  flush(),
  _ = ?KNOWN_NAMES,
  State = [ack, self()],
  ok = ackHandler:dispatch(jsonReceived, term_to_binary({mainHandlersTestDevice, 2}), State),
  ?assertMatch({jsonReceived, _}, got_cast()),
  lists:foreach(fun({Action, Tag}) ->
                    ok = ackHandler:dispatch(Action, term_to_binary(mainHandlersTestSource), State),
                    ?assertMatch({Tag, _}, got_cast())
                end, [{dataReady, sourceAckDataReady}, {sourceDone, sourceDone}, {clientAck, clientAck}]).

ack_malformed_bodies_are_rejected_test() ->
  flush(),
  State = [ack, self()],
  Bad = [<<>>, <<"not a term">>, term_to_binary({only_one}), term_to_binary({dev, -1}), term_to_binary({dev, x}),
         <<131, 100, 0, 31, "atom_that_does_not_exist_xyz_42">>], % unsafe: unknown atom
  [?assertMatch({error, _}, ackHandler:dispatch(jsonReceived, B, State)) || B <- Bad],
  [?assertMatch({error, _}, ackHandler:dispatch(A, B, State))
   || A <- [dataReady, sourceDone, clientAck], B <- [<<>>, <<"junk">>, term_to_binary("a string"), term_to_binary({a, b})]],
  no_cast().

%%% actionHandler -------------------------------------------------------
phase_update_test() ->
  flush(),
  State = [clientsPhaseUpdate, self()],
  ok = actionHandler:dispatch(clientsPhaseUpdate, <<"training">>, State),
  ?assertMatch({clientsPhaseUpdate, <<"training">>, #{results_format := json, results_tag := 0}}, got_cast()),
  ok = actionHandler:dispatch(clientsPhaseUpdate, <<"prediction">>, State),
  ?assertMatch({clientsPhaseUpdate, <<"prediction">>, _}, got_cast()),
  [?assertMatch({error, _}, actionHandler:dispatch(clientsPhaseUpdate, B, State))
   || B <- [<<>>, <<"bogus_phase_name_xyz">>, <<"Training">>]],
  no_cast().

%% x-nerl-results-tag: absent = 0, else a decimal u32 != 0
results_tag_test_() ->
  Valid = [{undefined, 0}, {<<"1">>, 1}, {<<"4242">>, 4242}, {<<" 17 ">>, 17}, {<<"4294967295">>, 4294967295},
           {<<"0007">>, 7}],
  Invalid = [<<>>, <<"0">>, <<"4294967296">>, <<"99999999999">>, <<"-1">>, <<"+5">>, <<"12a">>, <<"0x10">>,
             <<"1.5">>, <<"1 2">>],
  [?_assertEqual({ok, Tag}, actionHandler:results_tag(V)) || {V, Tag} <- Valid] ++
  [?_assertEqual({error, {bad_results_tag, V}}, actionHandler:results_tag(V)) || V <- Invalid].

%% clientsPhaseUpdate through cowboy: the tag reaches mainGenserver in the
%% phase options and is echoed in the reply; a bad tag is refused (400)
phase_update_tag_http_test_() ->
  {setup,
   fun() ->
       {ok, _} = application:ensure_all_started(cowboy),
       {ok, _} = application:ensure_all_started(inets),
       %% the handler casts to a registered name: each test registers itself
       Routes = [{"/clientsPhaseUpdate", actionHandler, [clientsPhaseUpdate, ?TAG_SINK]}],
       {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
       ranch:get_port(?MODULE)
   end,
   fun(_Port) -> cowboy:stop_listener(?MODULE) end,
   fun(Port) ->
       {inorder,
        [{"tag passed and echoed", sink(fun() ->
            {200, Headers} = phase_update_post(Port, [{"x-nerl-results", "nres1"}, {"x-nerl-results-tag", "3735928559"}]),
            ?assertEqual("3735928559", proplists:get_value("x-nerl-results-tag", Headers)),
            ?assertEqual("nres1", proplists:get_value("x-nerl-results", Headers)),
            ?assertMatch({clientsPhaseUpdate, <<"training">>, #{results_format := nres1, results_tag := 3735928559}},
                         got_cast())
          end)},
         {"no tag: 0, nothing echoed", sink(fun() ->
            {200, Headers} = phase_update_post(Port, [{"x-nerl-results", "nres1"}]),
            ?assertEqual(undefined, proplists:get_value("x-nerl-results-tag", Headers)),
            ?assertMatch({clientsPhaseUpdate, <<"training">>, #{results_tag := 0}}, got_cast())
          end)},
         {"bad tag refused", sink(fun() ->
            [?assertMatch({400, _}, phase_update_post(Port, [{"x-nerl-results-tag", Bad}]))
             || Bad <- ["0", "abc", "4294967296", "-3"]],
            no_cast()
          end)}]}
   end}.

%% runs Test registered as the cast destination of the handler
sink(Test) ->
  fun() ->
      flush(),
      true = register(?TAG_SINK, self()),
      try Test()
      after unregister(?TAG_SINK)
      end
  end.

phase_update_post(Port, Headers) ->
  URL = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/clientsPhaseUpdate",
  {ok, {{_, Code, _}, RespHeaders, _Body}} =
    httpc:request(post, {URL, Headers, "text/plain", <<"training">>}, [{timeout, 5000}], [{body_format, binary}]),
  {Code, RespHeaders}.

casting_source_names_test() ->
  flush(),
  _ = ?KNOWN_NAMES,
  State = [startCasting, self()],
  ok = actionHandler:dispatch(startCasting, <<"mainHandlersTestSource,mainHandlersTestClient">>, State),
  ?assertMatch({startCasting, _}, got_cast()),
  ?assertMatch({error, _}, actionHandler:dispatch(startCasting, <<"mainHandlersTestSource,no_such_source_xyz_1">>, State)),
  ?assertMatch({error, _}, actionHandler:dispatch(startCasting, <<>>, State)),
  ?assertMatch({error, _}, actionHandler:dispatch(stopCasting, <<"no_such_source_xyz_2">>, [stopCasting, self()])),
  no_cast(),
  ok = actionHandler:dispatch(stopCasting, <<"mainHandlersTestSource">>, [stopCasting, self()]),
  ?assertMatch({stopCasting, _}, got_cast()).

statistics_test() ->
  flush(),
  State = [statistics, self()],
  ok = actionHandler:dispatch(statistics, <<"getStatistics">>, State),
  ?assertMatch({statistics, <<"getStatistics">>}, got_cast()),
  ok = actionHandler:dispatch(statistics, term_to_binary({mainHandlersTestClient, "stats"}), State),
  ?assertMatch({statistics, _}, got_cast()),
  [?assertMatch({error, _}, actionHandler:dispatch(statistics, B, State))
   || B <- [<<"junk">>, term_to_binary(not_a_tuple), term_to_binary({"x", "y"})]],
  no_cast().

%%% initHandler ---------------------------------------------------------
update_csv_fields_test() ->
  flush(),
  _ = ?KNOWN_NAMES,
  Csv = zlib:compress(<<"1,2\n">>),
  Qs = fun(Overrides) ->
           Base = [{<<"v">>, <<"2">>}, {<<"index">>, <<"1">>}, {<<"total">>, <<"2">>},
                   {<<"source">>, <<"mainHandlersTestSource">>}, {<<"workers">>, <<"w1">>},
                   {<<"phase">>, <<"training">>}, {<<"batches">>, <<"3">>}, {<<"type">>, <<"float">>}],
           lists:foldl(fun({K, V}, Acc) -> lists:keystore(K, 1, Acc, {K, V}) end, Base, Overrides)
       end,
  ok = initHandler:dispatch_v2(Qs([]), Csv, [self()]),
  ?assertMatch({initCSV, "1", "2", "mainHandlersTestSource", "w1", "training", "3", "float", Csv}, got_cast()),
  Bad = [[{<<"total">>, <<"two">>}], [{<<"index">>, <<"1x">>}], [{<<"total">>, <<"0">>}],
         [{<<"batches">>, <<"-1">>}], [{<<"source">>, <<"no_such_source_xyz_3">>}]],
  [?assertMatch({error, _}, initHandler:dispatch_v2(Qs(O), Csv, [self()])) || O <- Bad],
  %% v1 body with the same validation
  V1 = fun(Header) -> zlib:compress(<<Header/binary, "1,2\n">>) end,
  ok = initHandler:dispatch(updateCSV, V1(<<"1#1#mainHandlersTestSource#w1#training#3#float#">>), [self()]),
  ?assertMatch({initCSV, "1", "1", "mainHandlersTestSource", _, _, "3", _, _}, got_cast()),
  ?assertMatch({error, _}, initHandler:dispatch(updateCSV, V1(<<"1#x#mainHandlersTestSource#w1#training#3#float#">>), [self()])),
  no_cast().
