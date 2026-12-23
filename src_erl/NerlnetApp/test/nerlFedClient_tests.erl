%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the federated client protocol (nerlFedClient, pure
%%% functions): the messages it sends arrive in the test process mailbox as
%%% {to, Server, Msg}; the model is kept in the process dictionary.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedClient_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(SID, 7).

collab() ->
  Entry = #{<<"name">> => <<"fedC">>, <<"token">> => <<"tok">>,
            <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>]},
            <<"round">> => #{<<"local_steps">> => 2}},
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  C.

env() ->
  Me = self(),
  #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end,
    get => fun() -> get(model) end,
    set => fun(W) -> put(model, W), ok end}.

t(L) -> nerlFedTensor:from_list(L, float).

sent() ->
  receive {to, _To, Msg} -> [Msg | sent()]
  after 0 -> []
  end.

joined(C0, Version) ->
  C1 = nerlFedClient:join(C0, env()),
  [{?FL_JOIN, _, a, _}] = sent(),
  {C2, resume} = nerlFedClient:on_message({?FL_JOIN_ACK, "tok", ws, ?SID, Version, {full, t([0.0, 0.0])},
                                           #{round => Version, version => Version}}, C1, env()),
  C2.

%% local_steps batches: the update is sent and the client waits for the global model
one_update(C) ->
  {C1, continue} = nerlFedClient:on_batch(C, #{n => 1}, env()),
  {C2, sync} = nerlFedClient:on_batch(C1, #{n => 1}, env()),
  [{?FL_UPDATE, ?SID, _, _, a, _, #{final := false}}] = sent(),
  C2.

client_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang) end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun final_pending_does_not_leak_into_next_phase/0, fun join_ack_after_phase_end_is_ignored/0,
    fun duplicate_join_ack_keeps_pending_update/0, fun global_before_join_ack/0,
    fun leave_with_unanswered_join/0, fun local_dp_noise_is_secret/0]}.

%% The stream ends while an update is unanswered (final update pending) and
%% the server does not answer in time (sync timeout). The phase ends. In the
%% next phase the client joins again: its first global model must not trigger
%% the final update of the previous phase (it would retire the client from the
%% collaboration in the middle of the new phase).
final_pending_does_not_leak_into_next_phase() ->
  put(model, t([0.0, 0.0])),
  C0 = nerlFedClient:new(a, collab(), ws, #{}),
  C1 = one_update(joined(C0, 0)),
  {C2, sync} = nerlFedClient:on_stream_end(C1, env()),
  {C3, resume} = nerlFedClient:on_timeout(C2, env()),
  %% phase end (workerFederatedClient:pre_idle): leave the collaboration
  C4 = (nerlFedClient:leave(C3, env(), phase_end))#fl_client{joined = false, awaiting = none},
  [{?FL_LEAVE, ?SID, a, phase_end}] = sent(),
  %% next phase
  C5 = one_update(joined(C4, 1)),
  {C6, resume} = nerlFedClient:on_message({?FL_GLOBAL, ?SID, 1, 2, {full, t([1.0, 1.0])}}, C5, env()),
  ?assertEqual([], sent()),                       % no (final) update is sent
  ?assertNot(C6#fl_client.final_sent),
  ?assertEqual(none, C6#fl_client.awaiting).

ack(Version) ->
  {?FL_JOIN_ACK, "tok", ws, ?SID, Version, {full, t([5.0, 5.0])}, #{round => Version, version => Version}}.

%% The phase ends while the join is unanswered (workerFederatedClient:pre_idle
%% resets joined / awaiting). The fl_join_ack that arrives afterwards must not
%% mark the client joined: the server reset it at phase end, and in the next
%% phase the client would skip fl_join (start_stream) and train for a server
%% that does not count it.
join_ack_after_phase_end_is_ignored() ->
  put(model, t([0.0, 0.0])),
  C1 = nerlFedClient:join(nerlFedClient:new(a, collab(), ws, #{}), env()),
  _ = sent(),
  C2 = C1#fl_client{joined = false, awaiting = none},             % pre_idle
  {C3, continue} = nerlFedClient:on_message(ack(0), C2, env()),
  ?assertNot(C3#fl_client.joined),
  ?assertEqual(t([0.0, 0.0]), get(model)).                         % the model is untouched

%% fl_join is retried every ?FL_JOIN_RETRY_MS: the server answers every copy.
%% A second fl_join_ack must not reset a client that already sent its update
%% (it would stop waiting for the global model and drop its local steps).
duplicate_join_ack_keeps_pending_update() ->
  put(model, t([0.0, 0.0])),
  C1 = one_update(joined(nerlFedClient:new(a, collab(), ws, #{}), 0)),
  {C2, continue} = nerlFedClient:on_message(ack(0), C1, env()),
  ?assertEqual(global, C2#fl_client.awaiting),
  ?assertEqual(C1, C2).

%% A global model that overtakes the fl_join_ack keeps the client waiting for it
%% (the ack carries the session and the client configuration).
global_before_join_ack() ->
  put(model, t([0.0, 0.0])),
  C1 = nerlFedClient:join(nerlFedClient:new(a, collab(), ws, #{}), env()),
  _ = sent(),
  {C2, _} = nerlFedClient:on_message({?FL_GLOBAL, ?SID, 0, 1, {full, t([1.0, 1.0])}}, C1, env()),
  ?assertEqual(join, C2#fl_client.awaiting),
  {C3, resume} = nerlFedClient:on_message(ack(1), C2, env()),
  ?assert(C3#fl_client.joined).

%% The stream ends (or the phase ends) while the fl_join is unanswered: the
%% server may have registered the client (ack lost / late) and would wait for
%% its updates, so the client must still send fl_leave; the late ack is ignored.
leave_with_unanswered_join() ->
  put(model, t([0.0, 0.0])),
  C1 = nerlFedClient:join(nerlFedClient:new(a, collab(), ws, #{}), env()),
  _ = sent(),
  {C2, continue} = nerlFedClient:on_stream_end(C1, env()),
  ?assertMatch([{?FL_LEAVE, undefined, a, stream_end}], sent()),
  ?assertEqual(none, C2#fl_client.awaiting),
  {C3, continue} = nerlFedClient:on_message(ack(0), C2, env()),
  ?assertNot(C3#fl_client.joined),
  %% a client that never asked to join has nothing to leave
  C4 = nerlFedClient:leave(nerlFedClient:new(a, collab(), ws, #{}), env(), phase_end),
  ?assertEqual([], sent()),
  ?assertEqual(none, C4#fl_client.awaiting).

%% Local DP: the noise added by the client must not be reproducible by the
%% server, which knows the token, the round and the client name. Two sends of
%% the same weights get different noise, and the noise derived from those
%% public values does not recover the true weights.
local_dp_noise_is_secret() ->
  Entry = #{<<"name">> => <<"fedC">>, <<"token">> => <<"tok">>,
            <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>]},
            <<"round">> => #{<<"local_steps">> => 2},
            <<"privacy">> => #{<<"mode">> => <<"local">>, <<"clip_norm">> => 1.0, <<"noise_multiplier">> => 5.0}},
  [Collab] = nerlFedConfig:parse_collaborations([Entry], #{}),
  Send = fun() ->
           put(model, t([0.0, 0.0])),
           C = joined(nerlFedClient:new(a, Collab, ws, #{}), 0),
           put(model, t([0.1, -0.2])),
           {_C1, continue} = nerlFedClient:on_batch(C, #{n => 1}, env()),
           {_C2, sync} = nerlFedClient:on_batch(_C1, #{n => 1}, env()),
           [{?FL_UPDATE, ?SID, Round, _, a, Payload, _}] = sent(),
           {Round, nerlFedPayload:unpack(Payload, t([0.0, 0.0]), float)}
         end,
  {Round, Sent1} = Send(),
  {Round, Sent2} = Send(),
  ?assertNotEqual(nerlFedTensor:to_list(Sent1), nerlFedTensor:to_list(Sent2)),
  PublicSeed = nerlFedPrivacy:seed(erlang:phash2("tok"), Round, a),
  Noise = nerlFedTensor:gaussian_noise(t([0.0, 0.0]), 5.0, PublicSeed),
  Recovered = nerlFedTensor:to_list(nerlFedTensor:sub(Sent1, Noise)),
  ?assert(lists:any(fun({X, Y}) -> abs(X - Y) > 1.0e-3 end, lists:zip(Recovered, [0.1, -0.2]))).
