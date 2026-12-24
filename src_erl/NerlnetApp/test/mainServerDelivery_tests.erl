%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the main server -> apiServer delivery through a real
%%% mainGenserver and its mainApiNotifier, against an HTTP apiServer stand-in
%%% (cowboy listener of this module):
%%%   * legacy json results (results format json, apiServers without NRES):
%%%     the body is the json object of every result (byte values of the
%%%     tensors, all 256 of them), the same bytes jsx writes, and it reaches
%%%     the apiServer before the ack that ends the phase;
%%%   * NRES v1 results: every record arrives in the chunks of the phase, the
%%%     LAST chunk is the last one and precedes the ack;
%%%   * busy refusals: while the sources cast, clientsPhaseUpdate, startCasting
%%%     and updateCSV are answered 409 by the main server handlers, and a phase
%%%     update that reaches the server anyway leaves the running phase intact
%%%     (its results, its tag, its start_casting_done).
%%% @end
%%%-------------------------------------------------------------------
-module(mainServerDelivery_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([init/2]).

-define(COLLECTOR, mainServerDelivery_tests_collector).

delivery_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   fun(Port) ->
       {inorder, [{"legacy json results", ?_test(json_results(Port))},
                  {"NRES results", ?_test(nres_results(Port))},
                  {"busy refusals while casting", ?_test(busy_while_casting(Port))}]}
   end}.

setup() ->
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, none),
  Routes = [{"/[...]", ?MODULE, []}],
  {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
  ranch:get_port(?MODULE).

cleanup(_Port) ->
  cowboy:stop_listener(?MODULE),
  logger:set_primary_config(level, notice).

%% apiServer stand-in: every request goes to the collector of the running test
init(Req0, State) ->
  {ok, Body, Req1} = read_body(Req0, <<>>),
  catch ?COLLECTOR ! {api_request, cowboy_req:path(Req1), cowboy_req:headers(Req1), Body},
  {ok, cowboy_req:reply(200, #{<<"content-type">> => <<"text/plain">>}, <<"OK">>, Req1), State}.

read_body(Req0, Acc) ->
  case cowboy_req:read_body(Req0) of
    {ok, Data, Req} -> {ok, <<Acc/binary, Data/binary>>, Req};
    {more, Data, Req} -> read_body(Req, <<Acc/binary, Data/binary>>)
  end.

%%% ------------------------------------------------------------------
%%% A phase through a real mainGenserver
%%% ------------------------------------------------------------------
start_main(Port) ->
  register(?COLLECTOR, self()),
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {r1, 2}, {c1, 3}, {s1, 4}, {apiServer, Port}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- [{mainServer, r1}, {r1, c1}, {r1, s1}, {r1, apiServer}]],
  _ = [w1, w2],
  Pid = mainGenserver:start_link({mainServer, [c1], 1, #{w1 => c1, w2 => c1}, G, dev}),
  unlink(Pid),
  Pid.

stop_main(Pid) ->
  exit(Pid, kill),
  unregister(?COLLECTOR),
  flush().

cast(Pid, Msg) -> gen_server:cast(Pid, Msg), _ = sys:get_state(Pid), ok.

notifier(Pid) ->
  {dictionary, D} = erlang:process_info(Pid, dictionary),
  proplists:get_value(api_notifier, D).

%% prediction phase: phase update, casting, N results, end of casting; returns the
%% requests the apiServer got, in order
prediction_phase(Pid, Format, Results) ->
  cast(Pid, {clientsPhaseUpdate, <<"prediction">>, #{results_format => Format, results_tag => 5}}),
  cast(Pid, {clientAck, term_to_binary(c1)}),
  cast(Pid, {startCasting, <<"s1">>}),
  [cast(Pid, {predictRes, term_to_binary(R)}) || R <- Results],
  cast(Pid, {sourceDone, term_to_binary(s1)}),
  cast(Pid, {clientAck, term_to_binary(c1)}),
  ok = mainApiNotifier:sync(notifier(Pid)),
  requests().

requests() ->
  receive {api_request, Path, Headers, Body} -> [{Path, Headers, Body} | requests()]
  after 200 -> []
  end.

flush() -> receive _ -> flush() after 0 -> ok end.

results(N) ->
  AllBytes = list_to_binary(lists:seq(0, 255)),
  [{lists:nth(1 + I rem 2, [w1, w2]), s1, {<<AllBytes/binary, (rand:bytes(I))/binary>>, float}, 1.5 + I, "tok", I, 1700000000 + I}
   || I <- lists:seq(1, N)].

expected_records(Results) ->
  [{nerlResultsCodec:result_key(W, S, Id, Ts, T, Tok, Type), Tensor} || {W, S, {Tensor, Type}, T, Tok, Id, Ts} <- Results].

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------
json_results(Port) ->
  Pid = start_main(Port),
  Results = results(300),
  Requests = prediction_phase(Pid, json, Results),
  ?assertEqual([<<"/ackPy">>, <<"/predRes">>, <<"/ackPy">>], [P || {P, _, _} <- Requests]),
  [{_, _, <<"update_phase_done">>}, {_, ResHeaders, Json}, {_, _, <<"start_casting_done">>}] = Requests,
  ?assertEqual(<<"application/json">>, maps:get(<<"content-type">>, ResHeaders)),
  Expected = maps:from_list([{K, binary_to_list(V)} || {K, V} <- expected_records(Results)]),
  Decoded = jsx:decode(Json, [return_maps]),
  ?assertEqual(Expected, Decoded),
  %% byte for byte what jsx writes for the same members (in the order of the body)
  Order = [K || {K, _} <- jsx:decode(Json, [{return_maps, false}])],
  ?assertEqual(jsx:encode([{K, maps:get(K, Decoded)} || K <- Order]), Json),
  stop_main(Pid).

nres_results(Port) ->
  Pid = start_main(Port),
  %% small chunks: the records of the phase span several chunks (the PD of the server holds the setting)
  _ = sys:replace_state(Pid, fun(State) -> put(results_chunk_bytes, 8192), State end),
  Results = results(200),
  Requests = prediction_phase(Pid, nres1, Results),
  Paths = [P || {P, _, _} <- Requests],
  ?assertEqual(<<"/ackPy">>, hd(Paths)),
  ?assertEqual(<<"/ackPy">>, lists:last(Paths)),
  Chunks = [begin {ok, H, Rs} = nerlResultsCodec:decode_chunk(B), {H, Rs} end
            || {<<"/phaseResults">>, _, B} <- Requests],
  ?assertEqual(length(Paths) - 2, length(Chunks)),
  ?assert(length(Chunks) > 3),
  ?assertEqual(lists:seq(0, length(Chunks) - 1), [maps:get(chunk_seq, H) || {H, _} <- Chunks]),
  {LastHeader, _} = lists:last(Chunks),
  ?assertMatch(#{last := true, phase := prediction, tag := 5}, LastHeader),
  ?assert(lists:all(fun({H, _}) -> not maps:get(last, H) end, lists:droplast(Chunks))),
  ?assertEqual(lists:sort(expected_records(Results)), lists:sort(lists:append([Rs || {_, Rs} <- Chunks]))),
  stop_main(Pid).

%%% ------------------------------------------------------------------
%%% Busy refusals
%%% ------------------------------------------------------------------
busy_rules_test_() ->
  Idle = #{state => idle, sources_waiting => false, clients_waiting => false, phase_ack => update_phase_done},
  Casting = Idle#{state => casting, phase_ack => start_casting_done},
  [?_assertEqual(false, mainGenserver:busy(phase_update, undefined)),
   ?_assertEqual(false, mainGenserver:busy(phase_update, Idle)),
   %% the end of a phase (clients not idle yet) does not block a new phase update:
   %% it is how a run whose client never answered is left
   ?_assertEqual(false, mainGenserver:busy(phase_update, Idle#{clients_waiting => true, phase_ack => start_casting_done})),
   ?_assertMatch({busy, _}, mainGenserver:busy(phase_update, Casting)),
   ?_assertEqual(false, mainGenserver:busy(start_casting, Idle)),
   ?_assertMatch({busy, _}, mainGenserver:busy(start_casting, Casting)),
   ?_assertMatch({busy, _}, mainGenserver:busy(start_casting, Idle#{sources_waiting => true})),
   ?_assertMatch({busy, _}, mainGenserver:busy(start_casting, Idle#{clients_waiting => true})),
   ?_assertEqual(false, mainGenserver:busy(update_csv, Idle#{clients_waiting => true})),
   ?_assertMatch({busy, _}, mainGenserver:busy(update_csv, Casting)),
   ?_assertEqual(undefined, mainGenserver:control_status(self())),
   ?_assertEqual(undefined, mainGenserver:control_status(not_a_pid))].

busy_while_casting(Port) ->
  Pid = start_main(Port),
  ?assertMatch(#{state := idle}, mainGenserver:control_status(Pid)),
  cast(Pid, {clientsPhaseUpdate, <<"prediction">>, #{results_format => nres1, results_tag => 21}}),
  ?assertMatch({error, {busy, _}}, actionHandler:dispatch(startCasting, <<"s1">>, [startCasting, Pid])), % clients not ready
  cast(Pid, {clientAck, term_to_binary(c1)}),
  cast(Pid, {startCasting, <<"s1">>}),
  ?assertMatch(#{state := casting}, mainGenserver:control_status(Pid)),
  [R1, R2] = results(2),
  cast(Pid, {predictRes, term_to_binary(R1)}),
  %% the handlers refuse
  State = [clientsPhaseUpdate, Pid],
  ?assertMatch({error, {busy, _}}, actionHandler:dispatch(clientsPhaseUpdate, <<"training">>, State)),
  ?assertMatch({error, {busy, _}}, actionHandler:dispatch(startCasting, <<"s1">>, [startCasting, Pid])),
  Qs = [{<<"v">>, <<"2">>}, {<<"index">>, <<"1">>}, {<<"total">>, <<"1">>}, {<<"source">>, <<"s1">>},
        {<<"workers">>, <<"w1">>}, {<<"phase">>, <<"training">>}, {<<"batches">>, <<"1">>}, {<<"type">>, <<"float">>}],
  ?assertMatch({error, {busy, _}}, initHandler:dispatch_v2(Qs, zlib:compress(<<"1,2">>), [Pid])),
  %% over HTTP: 409 with the reason
  {ok, _} = cowboy:start_clear(mainServerDelivery_tests_main, [{port, 0}],
                               #{env => #{dispatch => cowboy_router:compile(
                                   [{'_', [{"/clientsPhaseUpdate", actionHandler, State},
                                           {"/updateCSV", initHandler, [Pid]}]}])}}),
  MainPort = ranch:get_port(mainServerDelivery_tests_main),
  Url = fun(Path) -> "http://127.0.0.1:" ++ integer_to_list(MainPort) ++ Path end,
  {ok, {{_, 409, _}, _, Busy}} = httpc:request(post, {Url("/clientsPhaseUpdate"), [], "text/plain", <<"training">>}, [], [{body_format, binary}]),
  ?assertMatch(<<"Busy: ", _/binary>>, Busy),
  {ok, {{_, 409, _}, _, _}} = httpc:request(post, {Url("/updateCSV?v=2&index=1&total=1&source=s1&workers=w1&phase=training&batches=1&type=float"),
                                                   [], "application/octet-stream", zlib:compress(<<"1,2">>)}, [], [{body_format, binary}]),
  cowboy:stop_listener(mainServerDelivery_tests_main),
  %% a phase update that reaches the server anyway (raced with startCasting) changes nothing
  cast(Pid, {clientsPhaseUpdate, <<"training">>, #{results_format => json, results_tag => 99}}),
  cast(Pid, {predictRes, term_to_binary(R2)}),
  cast(Pid, {sourceDone, term_to_binary(s1)}),
  cast(Pid, {clientAck, term_to_binary(c1)}),
  ok = mainApiNotifier:sync(notifier(Pid)),
  Requests = requests(),
  ?assertEqual([<<"/ackPy">>, <<"/phaseResults">>, <<"/ackPy">>], [P || {P, _, _} <- Requests]),
  [{_, _, <<"update_phase_done">>}, {_, _, Chunk}, {_, _, <<"start_casting_done">>}] = Requests,
  {ok, Header, Records} = nerlResultsCodec:decode_chunk(Chunk),
  ?assertMatch(#{tag := 21, last := true, phase := prediction}, Header),
  ?assertEqual(lists:sort(expected_records([R1, R2])), lists:sort(Records)),
  stop_main(Pid).
