%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the CSV piece of a source (castingHandler csv,
%%% sourceStatem:inflate_csv/1,2): the zlib piece is remote input, inflated
%%% with a size bound (zip bomb); a bad piece is refused before it reaches the
%%% source state machine.
%%% @end
%%%-------------------------------------------------------------------
-module(castingHandler_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(CSV, <<"1,2,3\n4,5,6\n">>).

csv_body(Compressed) -> term_to_binary({["w1", "w2"], "training", "3", "float", Compressed}).

inflate_csv_test() ->
  ?assertEqual({ok, ?CSV}, sourceStatem:inflate_csv(zlib:compress(?CSV))),
  ?assertMatch({error, {bad_csv_piece, _}}, sourceStatem:inflate_csv(<<"not zlib">>)),
  ?assertEqual({error, {bad_csv_piece, not_a_binary}}, sourceStatem:inflate_csv("a list")).

%% 8 MB of zeros in a few KB: refused above the bound, accepted below it
inflate_csv_zip_bomb_test() ->
  Bomb = zlib:compress(binary:copy(<<"0,0,0\n">>, 8 * 1024 * 1024 div 6)),
  ?assert(byte_size(Bomb) < 64 * 1024),
  ?assertEqual({error, {csv_piece_too_large, 1024 * 1024}}, sourceStatem:inflate_csv(Bomb, 1024 * 1024)),
  ?assertMatch({ok, <<"0,0,0\n", _/binary>>}, sourceStatem:inflate_csv(Bomb, 16 * 1024 * 1024)).

%% the source state machine gets the inflated CSV; a corrupt piece is an
%% error of dispatch/3 (nerlFrameHandler logs and counts it) and no cast
dispatch_csv_test() ->
  _ = training, % phase names are existing atoms on a deployed source
  ok = castingHandler:dispatch(csv, csv_body(zlib:compress(?CSV)), [self()]),
  receive {'$gen_cast', Msg} ->
    ?assertEqual({batchList, ["w1", "w2"], training, 3, "float", ?CSV}, Msg)
  after 1000 -> erlang:error(no_cast)
  end,
  ?assertMatch({error, {bad_csv_piece, _}}, castingHandler:dispatch(csv, csv_body(<<"not zlib">>), [self()])),
  Truncated = binary:part(zlib:compress(?CSV), 0, 6),
  ?assertMatch({error, {bad_csv_piece, _}}, castingHandler:dispatch(csv, csv_body(Truncated), [self()])),
  receive {'$gen_cast', Unexpected} -> erlang:error({unexpected_cast, Unexpected})
  after 0 -> ok
  end.

%% POST /updateCSV of a source: a bad piece is answered 400 with the reason
http_csv_piece_test() ->
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, emergency),
  Routes = [{"/updateCSV", castingHandler, [csv, self()]}], % this process stands for the source
  {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
  try
    Port = ranch:get_port(?MODULE),
    _ = training,
    ?assertMatch({400, <<"bad CSV piece: {bad_csv_piece", _/binary>>}, post(Port, csv_body(<<"not zlib">>))),
    receive {'$gen_cast', Unexpected} -> erlang:error({unexpected_cast, Unexpected}) after 100 -> ok end,
    ?assertMatch({200, _}, post(Port, csv_body(zlib:compress(?CSV)))),
    receive {'$gen_cast', Msg} -> ?assertEqual({batchList, ["w1", "w2"], training, 3, "float", ?CSV}, Msg)
    after 1000 -> erlang:error(no_cast)
    end
  after
    cowboy:stop_listener(?MODULE),
    logger:set_primary_config(level, notice)
  end.

post(Port, Body) ->
  URL = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/updateCSV",
  {ok, {{_, Code, _}, _, Reply}} = httpc:request(post, {URL, [], "application/x-www-form-urlencoded", Body},
                                                 [{timeout, 10000}], [{body_format, binary}]),
  {Code, Reply}.
