%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlTransport with remote input that does not name
%%% an entity: destinations of a decoded legacy router body that are not
%%% names leave no route rows behind, and a forwarded frame whose payload is
%%% not an external term is refused (error) instead of crashing the link
%%% sender that converts it for a legacy peer. An action that is not a plain
%%% name never becomes the path of a request line (CRLF would inject a second
%%% request at the next hop; a character above 255 fails the send, a hard
%%% failure of the link).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTransportInput_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

input_test_() ->
  {setup, fun() -> ok = nerlTransport:ensure_started(), nerlTransport:reset() end,
   fun(_) -> nerlTransport:reset() end,
   [fun non_name_destinations_are_not_cached/0,
    fun frame_to_legacy_refuses_non_term_payload/0,
    fun frame_to_legacy_compressed_payload/0,
    fun request_path_actions/0]}.

%% /unicast {12345, {"batch", Data}} or {{x, N}, ...}: no route, nothing cached
non_name_destinations_are_not_cached() ->
  Rows = ets:info(?TRANSPORT_ETS, size),
  ?assertEqual(no_route, nerlTransport:route(r1, 12345)),
  [no_route = nerlTransport:route(r1, {remote, N}) || N <- lists:seq(1, 1000)],
  [no_route = nerlTransport:route(r1, [N]) || N <- lists:seq(1, 1000)],
  ?assertEqual(Rows, ets:info(?TRANSPORT_ETS, size)).

%% a frame forwarded to a legacy router whose payload is not term_to_binary/1 output
frame_to_legacy_refuses_non_term_payload() ->
  Item = #link_item{kind = frame, class = ?CLASS_DATA},
  [?assertMatch({error, _}, nerlTransport:frame_to_legacy(<<"r2">>, Item,
                              nerlFrame:new(?CLASS_DATA, 1, "batch", s1, Dsts, Payload)))
   || Dsts <- [[<<"c1">>], [<<"c1">>, <<"c2">>]], Payload <- [<<>>, <<1, 2, 3>>, <<131, 80, 0:32>>]].

frame_to_legacy_compressed_payload() ->
  Body = lists:duplicate(200, {s1, <<0:800>>}),
  Item = #link_item{kind = frame, class = ?CLASS_DATA},
  F = nerlFrame:new(?CLASS_DATA, 1, "batch", s1, [<<"c1">>], term_to_binary(Body, [compressed])),
  #link_item{kind = legacy, path = "unicast", body = LegacyBody} = nerlTransport:frame_to_legacy(<<"r2">>, Item, F),
  ?assertEqual({c1, {"batch", Body}}, binary_to_term(LegacyBody)).

request_path_actions() ->
  Inject = "clientIdle HTTP/1.1\r\nhost: x\r\ncontent-length: 0\r\n\r\nPOST /injected",
  Bad = [Inject, [$a, 16#100], "", "a b", "../x", <<"x\ny">>, {tuple}, 42, lists:duplicate(256, $a)],
  [?assertMatch({error, {bad_action, _}}, nerlTransport:final_legacy_item(?CLASS_DATA, c1, A, x)) || A <- Bad],
  [?assertMatch({error, {bad_action, _}}, nerlTransport:final_legacy_item(?CLASS_DATA, c1, A, {?ENCODED_BODY, <<100>>}))
   || A <- [Inject, [$a, 16#100]]],
  %% a refused item is not queued
  ?assertMatch({error, {bad_action, _}},
               nerlTransport:enqueue({r1, "127.0.0.1", 1}, nerlTransport:final_legacy_item(?CLASS_DATA, c1, Inject, x), force)),
  %% a frame for the legacy peer itself: its action is the request path
  Item = #link_item{kind = frame, class = ?CLASS_DATA},
  ?assertMatch({error, {bad_action, _}},
               nerlTransport:frame_to_legacy(<<"c1">>, Item, nerlFrame:new(?CLASS_DATA, 1, <<"batch\r\nPOST /x">>, s1, [<<"c1">>], term_to_binary(x)))),
  %% plain names still work
  [?assertMatch(#link_item{path = P}, nerlTransport:final_legacy_item(?CLASS_DATA, c1, A, x))
   || {A, P} <- [{"clientIdle", "clientIdle"}, {<<"batchMulti">>, "batchMulti"}, {worker_to_worker_msg, "worker_to_worker_msg"},
                 {"ackPy", "ackPy"}]],
  ?assertMatch(#link_item{path = "batch"},
               nerlTransport:frame_to_legacy(<<"c1">>, Item, nerlFrame:new(?CLASS_DATA, 1, <<"batch">>, s1, [<<"c1">>], term_to_binary(x)))).
