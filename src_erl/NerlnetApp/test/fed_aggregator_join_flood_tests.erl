%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc A hierarchical aggregator waits for its parent (joining_parent, or
%%% awaiting_parent) and postpones the joins of its children. A child retries
%%% its fl_join every ?FL_JOIN_RETRY_MS while unanswered, so a parent that is
%%% down for a minute means ~30 copies per child. Each copy must not be kept
%%% and answered later with its own fl_join_ack (a full model each): one
%%% answer per child is enough.
%%% @end
%%%-------------------------------------------------------------------
-module(fed_aggregator_join_flood_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(RETRIES, 30).

collab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"fedAgJ">>, <<"token">> => <<"tok">>,
             <<"roles">> => #{<<"server">> => <<"ag">>, <<"clients">> => [<<"a">>, <<"b">>]},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

t(L) -> nerlFedTensor:from_list(L, float).

aggregator() ->
  nerlFedTensor:set_backend(erlang),
  Me = self(),
  Env = #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end, report => fun(_) -> ok end},
  {ok, Pid} = nerlFedServer:start_link(#{name => ag, collab => collab(), clients => [a, b], parent => p,
                                         initial_global => t([0.0, 0.0]), env => Env}),
  Pid.

recv(To, Tag) ->
  receive {to, To, Msg} when element(1, Msg) =:= Tag -> Msg
  after 1000 -> error({no_message, To, Tag})
  end.

count(To, Tag) ->
  receive {to, To, Msg} when element(1, Msg) =:= Tag -> 1 + count(To, Tag)
  after 200 -> 0
  end.

flood_test_() ->
  {foreach, fun() -> ok end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun retries_while_joining_parent/0, fun retries_while_awaiting_parent/0]}.

%% the parent does not answer the aggregator's join for a while
retries_while_joining_parent() ->
  P = aggregator(),
  [nerlFedServer:deliver(P, {?FL_JOIN, "tok", a, #{}}) || _ <- lists:seq(1, ?RETRIES)],
  [nerlFedServer:deliver(P, {?FL_JOIN, "tok", b, #{}}) || _ <- lists:seq(1, ?RETRIES)],
  {?FL_JOIN, "tok", ag, _} = recv(p, ?FL_JOIN),
  ?assertEqual(joining_parent, maps:get(state, nerlFedServer:status(P))),
  nerlFedServer:deliver(P, {?FL_JOIN_ACK, "tok", p, 9, 0, {full, t([0.0, 0.0])}, #{round => 0}}),
  ?assertEqual(1, count(a, ?FL_JOIN_ACK)),
  ?assertEqual(1, count(b, ?FL_JOIN_ACK)),
  ?assertMatch(#{state := collecting, active := [a, b]}, nerlFedServer:status(P)),
  nerlFedServer:stop(P).

%% a child joins for the first time while the aggregator waits for the parent model
retries_while_awaiting_parent() ->
  P = aggregator(),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", a, #{}}),
  {?FL_JOIN, "tok", ag, _} = recv(p, ?FL_JOIN),
  nerlFedServer:deliver(P, {?FL_JOIN_ACK, "tok", p, 9, 0, {full, t([0.0, 0.0])}, #{round => 0}}),
  {?FL_JOIN_ACK, _, _, Sid, V, _, _} = recv(a, ?FL_JOIN_ACK),
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, 0, V, a, {full, t([2.0, 2.0])}, #{n => 1, steps => 1}}),
  {?FL_UPDATE, 9, 0, 0, ag, _, _} = recv(p, ?FL_UPDATE),
  ?assertEqual(awaiting_parent, maps:get(state, nerlFedServer:status(P))),
  [nerlFedServer:deliver(P, {?FL_JOIN, "tok", b, #{}}) || _ <- lists:seq(1, ?RETRIES)],
  nerlFedServer:deliver(P, {?FL_GLOBAL, 9, 0, 1, {full, t([1.0, 1.0])}}),
  ?assertEqual(1, count(b, ?FL_JOIN_ACK)),
  nerlFedServer:stop(P).
