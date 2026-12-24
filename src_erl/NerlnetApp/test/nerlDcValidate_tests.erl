%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc nerlDcValidate: configuration mistakes are reported with their JSON
%%% path, no atom is created from a rejected configuration, and deployment
%%% failures read as one line of text.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlDcValidate_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(IP, "10.0.0.5").

dc() ->
  #{<<"nerlnetSettings">> => #{<<"frequency">> => <<"60">>, <<"batchSize">> => <<"50">>},
    <<"mainServer">> => #{<<"port">> => <<"8081">>, <<"args">> => <<>>},
    <<"apiServer">> => #{<<"port">> => <<"8082">>, <<"args">> => <<>>},
    <<"devices">> => [#{<<"name">> => <<"pc-1">>, <<"ipv4">> => <<"10.0.0.5">>,
                        <<"entities">> => <<"c1,c2,r1,s1,apiServer,mainServer">>}],
    <<"routers">> => [#{<<"name">> => <<"r1">>, <<"port">> => <<"8086">>, <<"policy">> => <<"0">>}],
    <<"sources">> => [#{<<"name">> => <<"s1">>, <<"port">> => <<"8085">>, <<"frequency">> => <<"60">>,
                        <<"policy">> => <<"0">>, <<"epochs">> => <<"1">>, <<"type">> => <<"0">>}],
    <<"clients">> => [#{<<"name">> => <<"c1">>, <<"port">> => <<"8083">>, <<"workers">> => <<"w1,w2">>},
                      #{<<"name">> => <<"c2">>, <<"port">> => <<"8084">>, <<"workers">> => <<"w3">>}],
    <<"workers">> => [#{<<"name">> => W, <<"model_sha">> => <<"sha1">>} || W <- [<<"w1">>, <<"w2">>, <<"w3">>]],
    <<"model_sha">> => #{<<"sha1">> => #{}}}.

conn() -> #{<<"connectionsMap">> => #{<<"r1">> => [<<"mainServer">>, <<"c1">>, <<"c2">>, <<"s1">>]}}.

errors(DC) -> errors(DC, conn()).
errors(DC, Conn) ->
  case nerlDcValidate:validate(DC, Conn, ?IP) of
    {error, E} -> E;
    {ok, _} -> []
  end.

setc(I, K, V) ->
  DC = dc(), L = maps:get(<<"clients">>, DC),
  DC#{<<"clients">> => lists:sublist(L, I - 1) ++ [(lists:nth(I, L))#{K => V}] ++ lists:nthtail(I, L)}.

valid_test() ->
  ?assertEqual({ok, []}, nerlDcValidate:validate(dc(), conn(), ?IP)).

messages_test_() ->
  DC = dc(),
  [Dev] = maps:get(<<"devices">>, DC),
  [?_assertEqual([<<"dc.json: devices: this device (10.0.0.5) is not listed; the devices are 10.0.0.9 (pc-1). "
                    "Fix the ipv4 of this device in the DC file, or start Nerlnet with --device-ip">>],
                 errors(DC#{<<"devices">> => [Dev#{<<"ipv4">> => <<"10.0.0.9">>}]})),
   ?_assertEqual([<<"dc.json: missing \"nerlnetSettings\" (an object)">>], errors(maps:remove(<<"nerlnetSettings">>, DC))),
   ?_assertEqual([<<"dc.json: clients[0] (c1): missing \"workers\"">>],
                 errors(DC#{<<"clients">> => [maps:remove(<<"workers">>, hd(maps:get(<<"clients">>, DC))) | tl(maps:get(<<"clients">>, DC))]})),
   ?_assertEqual([<<"dc.json: clients[0] (c1): worker \"w9\" is not defined in \"workers\"">>], errors(setc(1, <<"workers">>, <<"w1,w9">>))),
   ?_assertEqual([<<"dc.json: clients[1] (c2): worker \"w1\" already belongs to clients[0]">>], errors(setc(2, <<"workers">>, <<"w3,w1">>))),
   ?_assertEqual([<<"dc.json: devices[0] (pc-1): entities c1 and c2 both use port 8083">>], errors(setc(2, <<"port">>, <<"8083">>))),
   ?_assertEqual([<<"dc.json: workers[0] (w1): model_sha \"nope\" is not a key of \"model_sha\"">>],
                 errors(DC#{<<"workers">> => [#{<<"name">> => <<"w1">>, <<"model_sha">> => <<"nope">>} | tl(maps:get(<<"workers">>, DC))]})),
   ?_assertMatch([<<"dc.json: clients[0]: name \"bad name\" must be", _/binary>>], errors(setc(1, <<"name">>, <<"bad name">>))),
   ?_assertEqual([<<"conn.json: missing \"connectionsMap\"">>], errors(DC, #{})),
   ?_assertEqual({error, [<<"dc.json: must be a JSON object">>]}, nerlDcValidate:validate([1], conn(), ?IP))].

%% names of the conn map that are not entities are reported, not fatal
unknown_conn_name_is_a_warning_test() ->
  {ok, [W]} = nerlDcValidate:validate(dc(), #{<<"connectionsMap">> => #{<<"r1">> => [<<"mainServer">>, <<"c1">>, <<"c2">>, <<"s1">>, <<"r9">>]}}, ?IP),
  ?assertEqual(<<"conn.json: connectionsMap.r1: \"r9\" is not an entity of the DC file (ignored)">>, W).

%% a configuration with too many names is refused before any of them becomes an atom
no_atoms_from_a_refused_configuration_test() ->
  Workers = iolist_to_binary(lists:join(",", [["nerlDcValidateTestW", integer_to_list(I)] || I <- lists:seq(1, 20000)])),
  Before = erlang:system_info(atom_count),
  {error, [Msg]} = nerlDcValidate:validate(setc(1, <<"workers">>, Workers), conn(), ?IP),
  ?assertMatch(<<"dc.json + conn.json: ", _/binary>>, Msg),
  ?assert(erlang:system_info(atom_count) - Before < 10),
  ?assertError(badarg, binary_to_existing_atom(<<"nerlDcValidateTestW19999">>)).

atomizable_strings_test() ->
  %% k, "a,b", a, b, " c" and its trimmed form c
  ?assertEqual(6, nerlDcValidate:atomizable_strings(#{<<"k">> => [<<"a,b">>, <<" c">>]})).

%% atoms are limited to 255 characters, not bytes: a 128 character UTF-8
%% string of 256 bytes becomes an atom (binary_to_atom/1) and must be counted
%% (a source "type" of that kind was not); a 300 character one cannot be an atom
atomizable_multibyte_test() ->
  E128 = unicode:characters_to_binary(lists:duplicate(128, 16#e9)),
  E300 = unicode:characters_to_binary(lists:duplicate(300, 16#e9)),
  ?assertEqual(256, byte_size(E128)),
  _ = binary_to_atom(E128), % an atom indeed
  ?assertEqual(2, nerlDcValidate:atomizable_strings(#{<<"type">> => E128})),
  ?assertEqual(1, nerlDcValidate:atomizable_strings(#{<<"type">> => E300})).

format_error_test_() ->
  [?_assertEqual(<<"port 8083 of entity c1 is in use on this device (another program, or a second Nerlnet node); "
                   "free it or change the port in the DC file">>, nerlDcValidate:format_error({port_in_use, c1, 8083})),
   ?_assertEqual(<<"conn.json: connectionsMap leaves c2, s1 unreachable from the rest of the network">>,
                 nerlDcValidate:format_error({graph_not_connected, [c2, s1]})),
   ?_assertEqual(<<"dc.json: c1: \"port\" must be an integer (a number or a numeric string), got 80a">>,
                 nerlDcValidate:format_error({invalid_dc_field, <<"port">>, <<"80a">>, <<"c1">>})),
   %% an internal error names the function, not the file system
   ?_assertMatch(<<"internal error error:{badkey,x} in jsonParser:json_to_ets/2 line 355", _/binary>>,
                 nerlDcValidate:format_error({error, {badkey, x}, [{jsonParser, json_to_ets, 2, [{file, "/home/u/src/jsonParser.erl"}, {line, 355}]}]}))].

%% the frequency of a source is the divisor of its send interval (1000 /
%% frequency in sourceStatem): 0 crashed the source when it started; it must
%% be a positive integer, reported with the JSON location
source_frequency_test_() ->
  SetS = fun(V) -> DC = dc(), [S] = maps:get(<<"sources">>, DC), DC#{<<"sources">> => [S#{<<"frequency">> => V}]} end,
  NoFreq = fun() -> DC = dc(), [S] = maps:get(<<"sources">>, DC), DC#{<<"sources">> => [maps:remove(<<"frequency">>, S)]} end,
  Msg = fun(Got) -> [<<"dc.json: sources[0] (s1): \"frequency\" must be a positive integer (batches per second), got ", Got/binary>>] end,
  [?_assertEqual(Msg(<<"0">>), errors(SetS(<<"0">>))),
   ?_assertEqual(Msg(<<"0">>), errors(SetS(0))),
   ?_assertEqual(Msg(<<"-5">>), errors(SetS(<<"-5">>))),
   ?_assertEqual(Msg(<<"fast">>), errors(SetS(<<"fast">>))),
   ?_assertEqual(Msg(<<"2.5">>), errors(SetS(2.5))),
   ?_assertEqual([<<"dc.json: sources[0] (s1): missing \"frequency\"">>], errors(NoFreq())),
   ?_assertEqual([], errors(SetS(<<" 100 ">>))),
   ?_assertEqual([], errors(SetS(100)))].
