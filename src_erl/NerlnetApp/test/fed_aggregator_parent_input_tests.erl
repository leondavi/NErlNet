%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc A hierarchical aggregator (nerlFedServer with a parent) receives a
%%% parent model it cannot use: a payload that does not decode, or a model of
%%% another shape that the backend refuses (set_weights_nif {error, _}, like
%%% the NIFs). The coordinator is linked to the aggregator worker, which is
%%% linked to its client: it must ignore the model and keep running (like the
%%% client side does for fl_global), not crash.
%%% @end
%%%-------------------------------------------------------------------
-module(fed_aggregator_parent_input_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

collab() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"fedAg">>, <<"token">> => <<"tok">>,
             <<"roles">> => #{<<"server">> => <<"ag">>, <<"clients">> => [<<"a">>, <<"b">>]},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

t(L) -> nerlFedTensor:from_list(L, float).

%% aggregator whose commit sets the model of a strict mock backend
aggregator(ModelId) ->
  nerlFedMockNif:start(),
  nerlFedMockNif:new_model(ModelId, [0.0, 0.0]),
  Me = self(),
  Env = #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
          report => fun(_) -> ok end,
          commit => fun(G) -> nerlFedModel:set_weights(nerlFedStrictBackend, ModelId, G) end},
  {ok, Pid} = nerlFedServer:start_link(#{name => ag, collab => collab(), clients => [a, b], parent => p,
                                         initial_global => t([0.0, 0.0]), env => Env}),
  Pid.

recv(To, Tag) ->
  receive {to, To, Msg} when element(1, Msg) =:= Tag -> Msg
  after 1000 -> error({no_message, To, Tag})
  end.

alive(Pid) ->
  receive {'EXIT', Pid, Reason} -> {died, Reason}
  after 300 -> case is_process_alive(Pid) of true -> alive; false -> dead end
  end.

in_process(F) ->
  Self = self(),
  {Pid, Ref} = spawn_monitor(fun() ->
                                 process_flag(trap_exit, true),
                                 nerlFedTensor:set_backend(erlang),
                                 Self ! {self(), F()}
                             end),
  receive
    {Pid, Result} -> erlang:demonitor(Ref, [flush]), Result;
    {'DOWN', Ref, process, Pid, Reason} -> {test_process_died, Reason}
  end.

parent_input_test_() ->
  {setup, fun() -> logger:set_primary_config(level, none) end, fun(_) -> logger:set_primary_config(level, notice) end,
   [?_assertEqual(alive, in_process(fun garbage_parent_global/0)),
    ?_assertEqual(alive, in_process(fun parent_global_of_other_shape/0)),
    ?_assertEqual(alive, in_process(fun join_ack_of_other_shape/0)),
    ?_assertEqual(alive, in_process(fun garbage_global_while_awaiting_parent/0))]}.

%% registering: a newer parent model is adopted - one that does not decode
garbage_parent_global() ->
  P = aggregator(agg_m1),
  nerlFedServer:deliver(P, {?FL_GLOBAL, 1, 0, 5, garbage}),
  R = alive(P),
  R =:= alive andalso ?assertEqual({0, t([0.0, 0.0])}, nerlFedServer:get_global(P)),
  R.

%% registering: a parent model with 3 weights for a 2 weight model
parent_global_of_other_shape() ->
  P = aggregator(agg_m2),
  nerlFedServer:deliver(P, {?FL_GLOBAL, 1, 0, 5, {full, t([1.0, 2.0, 3.0])}}),
  R = alive(P),
  R =:= alive andalso ?assertEqual({0, t([0.0, 0.0])}, nerlFedServer:get_global(P)),
  R.

%% joining_parent: the parent's fl_join_ack carries a model of another shape
join_ack_of_other_shape() ->
  P = aggregator(agg_m3),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", a, #{}}),
  {?FL_JOIN, "tok", ag, _} = recv(p, ?FL_JOIN),
  nerlFedServer:deliver(P, {?FL_JOIN_ACK, "tok", p, 9, 1, {full, t([1.0, 2.0, 3.0])}, #{round => 0}}),
  alive(P).

%% awaiting_parent: the answer to the children aggregate does not decode
garbage_global_while_awaiting_parent() ->
  P = aggregator(agg_m4),
  nerlFedServer:deliver(P, {?FL_JOIN, "tok", a, #{}}),
  {?FL_JOIN, "tok", ag, _} = recv(p, ?FL_JOIN),
  nerlFedServer:deliver(P, {?FL_JOIN_ACK, "tok", p, 9, 0, {full, t([0.0, 0.0])}, #{round => 0}}),
  {?FL_JOIN_ACK, _, _, Sid, V, _, _} = recv(a, ?FL_JOIN_ACK),
  nerlFedServer:deliver(P, {?FL_UPDATE, Sid, 0, V, a, {full, t([2.0, 2.0])}, #{n => 1, steps => 1}}),
  {?FL_UPDATE, 9, 0, 0, ag, _, _} = recv(p, ?FL_UPDATE),
  awaiting_parent = maps:get(state, nerlFedServer:status(P)),
  nerlFedServer:deliver(P, {?FL_GLOBAL, 9, 0, 1, {quant, int8, {full, not_a_block}}}),
  alive(P).
