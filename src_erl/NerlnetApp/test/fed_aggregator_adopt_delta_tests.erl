%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc A hierarchical aggregator adopts a newer parent model while its round
%%% is open (the parent closed a round without it). The children trained from
%%% the model the round started from: their delta updates (compression.delta,
%%% int8, top-k) are rebuilt on that model like the deltas that arrived before,
%%% not answered as stale (full weight updates of the same round are accepted).
%%% @end
%%%-------------------------------------------------------------------
-module(fed_aggregator_adopt_delta_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

collab(Strategy) ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"fedAd">>, <<"token">> => <<"tok">>,
             <<"roles">> => #{<<"server">> => <<"ag">>, <<"clients">> => [<<"a">>, <<"b">>]},
             <<"strategy">> => #{<<"name">> => Strategy},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

t(L) -> nerlFedTensor:from_list(L, float).

recv(To, Tag) ->
  receive {to, To, Msg} when element(1, Msg) =:= Tag -> Msg
  after 1000 -> error({no_message, To, Tag})
  end.

adopt_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang), logger:set_primary_config(level, none) end,
   fun(_) -> nerlFedTensor:set_backend(auto), logger:set_primary_config(level, notice) end,
   [fun() -> delta_after_adopting_parent_model(<<"fedavg">>) end,    % streaming aggregation
    fun() -> delta_after_adopting_parent_model(<<"median">>) end,     % every update kept
    fun() -> delta_of_the_adopted_model(<<"fedavg">>) end,
    fun() -> delta_of_the_adopted_model(<<"median">>) end]}.

delta_after_adopting_parent_model(Strategy) ->
  Me = self(),
  Env = #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end, report => fun(_) -> ok end},
  {ok, P} = nerlFedServer:start_link(#{name => ag, collab => collab(Strategy), clients => [a, b], parent => p,
                                       initial_global => t([0.0, 0.0]), env => Env}),
  nerlFedServer:phase_start(P),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", a, #{}}),
  {?FL_JOIN, _, ag, _} = recv(p, ?FL_JOIN),
  nerlFedServer:deliver(P, {?FL_JOIN_ACK, "tok", p, 1, 0, {full, t([0.0, 0.0])}, #{round => 0}}),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", b, #{}}),
  {?FL_JOIN_ACK, _, ag, Sid, V0, _, _} = recv(a, ?FL_JOIN_ACK),
  _ = recv(b, ?FL_JOIN_ACK),
  #{state := collecting, round := R} = nerlFedServer:status(P),
  %% b reports a delta, then the parent moves on without this aggregator
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, R, V0, b, {delta, t([2.0, 2.0])}, #{n => 1}}),
  nerlFedServer:deliver(P, {?FL_GLOBAL, 1, 3, 4, {full, t([5.0, 5.0])}}),
  #{version := V1} = nerlFedServer:status(P),
  ?assert(V1 > V0),
  %% a trained from the round's starting model too
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, R, V0, a, {delta, t([4.0, 4.0])}, #{n => 1}}),
  %% both deltas aggregated (mean delta 3 on the round's base 0) and sent up
  {?FL_UPDATE, 1, _, _, ag, Up, #{aggregated := 2}} = recv(p, ?FL_UPDATE),
  ?assertEqual([3.0, 3.0], nerlFedTensor:to_list(nerlFedPayload:unpack(Up, t([0.0, 0.0]), float))),
  nerlFedServer:stop(P).

%% A child that joins after the adoption trains from the adopted model: its
%% delta (base = the current version) is rebuilt on that model, the deltas of
%% the other children on the round's starting model. The streaming aggregation
%% rebuilt every delta on the round's model.
delta_of_the_adopted_model(Strategy) ->
  [Collab] = nerlFedConfig:parse_collaborations(
               [#{<<"name">> => <<"fedAd">>, <<"token">> => <<"tok">>,
                  <<"roles">> => #{<<"server">> => <<"ag">>, <<"clients">> => [<<"a">>, <<"b">>, <<"c">>]},
                  <<"strategy">> => #{<<"name">> => Strategy},
                  <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  Me = self(),
  Env = #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end, report => fun(_) -> ok end},
  {ok, P} = nerlFedServer:start_link(#{name => ag, collab => Collab, clients => [a, b, c], parent => p,
                                       initial_global => t([0.0, 0.0]), env => Env}),
  nerlFedServer:phase_start(P),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", a, #{}}),
  {?FL_JOIN, _, ag, _} = recv(p, ?FL_JOIN),
  nerlFedServer:deliver(P, {?FL_JOIN_ACK, "tok", p, 1, 0, {full, t([0.0, 0.0])}, #{round => 0}}),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", b, #{}}),
  {?FL_JOIN_ACK, _, ag, Sid, V0, _, _} = recv(a, ?FL_JOIN_ACK),
  _ = recv(b, ?FL_JOIN_ACK),
  #{state := collecting, round := R} = nerlFedServer:status(P),
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, R, V0, b, {delta, t([2.0, 2.0])}, #{n => 1}}),     % model 2
  nerlFedServer:deliver(P, {?FL_GLOBAL, 1, 3, 4, {full, t([5.0, 5.0])}}),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", c, #{}}),
  {?FL_JOIN_ACK, _, ag, Sid, V1, {full, G1}, _} = recv(c, ?FL_JOIN_ACK),
  ?assertEqual([5.0, 5.0], nerlFedTensor:to_list(G1)),
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, R, V1, c, {delta, t([1.0, 1.0])}, #{n => 1}}),     % model 6
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, R, V0, a, {delta, t([4.0, 4.0])}, #{n => 1}}),     % model 4
  {?FL_UPDATE, 1, _, _, ag, Up, #{aggregated := 3}} = recv(p, ?FL_UPDATE),
  ?assertEqual([4.0, 4.0], nerlFedTensor:to_list(nerlFedPayload:unpack(Up, t([0.0, 0.0]), float))),
  nerlFedServer:stop(P).
