%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of gossip mixing (Metropolis weights, silent neighbours,
%%% consensus on a ring) and prediction fusion (soft voting, majority).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedGossipFusion_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

t(L) -> nerlFedTensor:from_list(L, double).
v(T) -> nerlFedTensor:to_list(T).

ring(Peers) ->
  [C] = nerlFedConfig:parse_collaborations([#{<<"name">> => <<"g">>, <<"paradigm">> => <<"gossip">>,
                                               <<"roles">> => #{<<"peers">> => Peers}}], #{}),
  C.

gossip_fusion_test_() ->
  {setup, fun() -> nerlFedTensor:set_backend(erlang) end, fun(_) -> nerlFedTensor:set_backend(auto) end,
   [fun mix_weights/0, fun mix_silent_neighbour/0, fun ring_consensus/0, fun fusion_sum_prob/0, fun fusion_majority/0,
    fun fuser_emits_each_batch_once/0, fun fuser_waits_for_members_not_started/0,
    fun fuser_grace_for_member_without_stream/0, fun fuser_late_prediction_does_not_leak_into_next_phase/0,
    fun fuser_ignores_unfusable_predictions/0, fun peer_ignores_model_of_other_dims/0]}.

mix_weights() ->
  W = nerlFedConfig:metropolis_weights(p1, ring([<<"p1">>, <<"p2">>, <<"p3">>, <<"p4">>])),
  Mixed = nerlFedPeer:mix(t([3.0]), #{p2 => t([0.0]), p4 => t([6.0])}, W),
  ?assert(abs(hd(v(Mixed)) - 3.0) < 1.0e-12).       % (3 + 0 + 6) / 3

mix_silent_neighbour() ->
  W = nerlFedConfig:metropolis_weights(p1, ring([<<"p1">>, <<"p2">>, <<"p3">>, <<"p4">>])),
  %% p4 sent nothing: its weight stays with p1
  Mixed = nerlFedPeer:mix(t([3.0]), #{p2 => t([0.0])}, W),
  ?assert(abs(hd(v(Mixed)) - 2.0) < 1.0e-12).       % 2/3 * 3 + 1/3 * 0

%% synchronous gossip rounds on a ring converge to the average (doubly stochastic mixing)
ring_consensus() ->
  Peers = [p1, p2, p3, p4, p5],
  C = ring([atom_to_binary(P) || P <- Peers]),
  Init = maps:from_list(lists:zip(Peers, [t([float(I)]) || I <- [1, 5, 9, 2, 8]])),
  Final = lists:foldl(fun(_, Models) ->
                        maps:map(fun(P, X) ->
                                   Ns = nerlFedConfig:neighbours(P, C),
                                   nerlFedPeer:mix(X, maps:with(Ns, Models), nerlFedConfig:metropolis_weights(P, C))
                                 end, Models)
                      end, Init, lists:seq(1, 60)),
  [?assert(abs(hd(v(X)) - 5.0) < 1.0e-3) || X <- maps:values(Final)].

fusion_sum_prob() ->
  A = nerlFedTensor:from_list([0.9, 0.1, 0.2, 0.8], {2, 2, 1}, float),
  B = nerlFedTensor:from_list([0.5, 0.5, 0.6, 0.4], {2, 2, 1}, float),
  F = nerlFedFusion:fuse(sum_prob, [A, B]),
  [?assert(abs(X - Y) < 1.0e-6) || {X, Y} <- lists:zip(v(F), [0.7, 0.3, 0.4, 0.6])],
  ?assertEqual({2, 2, 1}, nerlFedTensor:dims(F)).

fusion_majority() ->
  M1 = nerlFedTensor:from_list([0.9, 0.1, 0.0,   0.2, 0.7, 0.1], {2, 3, 1}, float),
  M2 = nerlFedTensor:from_list([0.6, 0.3, 0.1,   0.1, 0.1, 0.8], {2, 3, 1}, float),
  M3 = nerlFedTensor:from_list([0.2, 0.7, 0.1,   0.3, 0.6, 0.1], {2, 3, 1}, float),
  ?assertEqual([1.0, 0.0, 0.0, 0.0, 1.0, 0.0], v(nerlFedFusion:fuse(majority, [M1, M2, M3]))),
  %% a single member is passed through
  ?assertEqual(M1, nerlFedFusion:fuse(majority, [M1])).

%% Fuser: member m1 predicts every batch and ends its stream before the first
%% prediction of the slower member m2 arrives. m1's eos flushes the pending
%% batches (fused with m1 only); m2's predictions of the same batches must not
%% produce a second predictRes per batch.
fuser_emits_each_batch_once() ->
  Ets = ets:new(fuser_test, [set]),
  ets:insert(Ets, [{client_pid, self()}, {worker_name, fz}]),
  Collab = #{token => "tok", name => "fz", strategy => #{name => sum_prob}},
  Fl = fun(Msg) -> nerlFedFusion:controller(fl, {Ets, Msg}) end,
  ok = nerlFedFusion:controller(init, {Ets, {fuser, #{members => [m1, m2]}, Collab, fz}}),
  P = t([0.25, 0.75]),
  [Fl({fl_fusion, "tok", m1, s1, B, P}) || B <- [0, 1]],
  Fl({fl_fusion, "tok", m1, eos}),
  [Fl({fl_fusion, "tok", m2, s1, B, P}) || B <- [0, 1]],
  Fl({fl_fusion, "tok", m2, eos}),
  nerlFedFusion:controller(pre_idle, {Ets, train}),
  Results = fused_batches(),
  ?assertEqual([0, 1], lists:sort(Results)),
  ets:delete(Ets),
  erase(nerl_fed_fusion).

fused_batches() ->
  receive
    {'$gen_cast', {predictRes, fz, s1, _Fused, _T, "tok", BatchID, _Ts}} -> [BatchID | fused_batches()];
    {'$gen_cast', _VirtualStream} -> fused_batches()
  after 0 -> []
  end.

%% Fuser: m1 ends its stream before m2 sent anything. m1's eos must not flush
%% the pending batches with m1 alone: every batch is fused from both members.
fuser_waits_for_members_not_started() ->
  Ets = ets:new(fuser_test, [set]),
  ets:insert(Ets, [{client_pid, self()}, {worker_name, fz}]),
  Collab = #{token => "tok", name => "fz", strategy => #{name => sum_prob}},
  Fl = fun(Msg) -> nerlFedFusion:controller(fl, {Ets, Msg}) end,
  ok = nerlFedFusion:controller(init, {Ets, {fuser, #{members => [m1, m2]}, Collab, fz}}),
  [Fl({fl_fusion, "tok", m1, s1, B, t([1.0, 0.0])}) || B <- [0, 1]],
  Fl({fl_fusion, "tok", m1, eos}),
  ?assertEqual([], fused()),                       % m2 has not started: nothing fused yet
  [Fl({fl_fusion, "tok", m2, s1, B, t([0.0, 1.0])}) || B <- [0, 1]],
  Fl({fl_fusion, "tok", m2, eos}),
  Fused = fused(),
  ?assertEqual([0, 1], lists:sort([B || {B, _} <- Fused])),
  [?assertEqual([0.5, 0.5], V) || {_, V} <- Fused],
  ets:delete(Ets),
  erase(nerl_fed_fusion).

%% A configured member that never sends anything in the phase (no stream) does
%% not block the fuser: after the grace period the batches are fused with the
%% predictions available and the virtual stream ends.
fuser_grace_for_member_without_stream() ->
  Ets = ets:new(fuser_test, [set]),
  ets:insert(Ets, [{client_pid, self()}, {worker_name, fz}]),
  Collab = #{token => "tok", name => "fz", strategy => #{name => sum_prob}},
  Fl = fun(Msg) -> nerlFedFusion:controller(fl, {Ets, Msg}) end,
  ok = nerlFedFusion:controller(init, {Ets, {fuser, #{members => [m1, m2], member_grace_ms => 50}, Collab, fz}}),
  Fl({fl_fusion, "tok", m1, s1, 0, t([1.0, 0.0])}),
  Fl({fl_fusion, "tok", m1, eos}),
  ?assertEqual([], fused()),
  %% the grace timer arrives as an {fl, Msg} cast to the worker (this process)
  Timer = receive {'$gen_cast', {fl, Msg}} -> Msg after 1000 -> error(no_grace_timer) end,
  Fl(Timer),
  ?assertMatch([{0, [1.0, +0.0]}], fused()),
  ?assert(stream_ended()),
  ets:delete(Ets),
  erase(nerl_fed_fusion).

fused() ->
  receive
    {'$gen_cast', {predictRes, fz, s1, F, _T, "tok", BatchID, _Ts}} -> [{BatchID, v(F)} | fused()]
  after 0 -> []
  end.

stream_ended() ->
  receive
    {'$gen_cast', {stream_ended, _}} -> true;
    {'$gen_cast', {start_stream, _}} -> stream_ended()
  after 0 -> false
  end.

%% A member prediction that arrives after the fuser left the predict phase
%% (pre_idle flushed it) belongs to the finished phase: it must neither open a
%% virtual stream while idle nor be fused with the next phase's prediction of
%% the same {source, batch} (batch ids restart every phase).
fuser_late_prediction_does_not_leak_into_next_phase() ->
  Ets = ets:new(fuser_test, [set]),
  ets:insert(Ets, [{client_pid, self()}, {worker_name, fz}]),
  Collab = #{token => "tok", name => "fz", strategy => #{name => sum_prob}},
  Fl = fun(Msg) -> nerlFedFusion:controller(fl, {Ets, Msg}) end,
  ok = nerlFedFusion:controller(init, {Ets, {fuser, #{members => [m1, m2]}, Collab, fz}}),
  nerlFedFusion:controller(post_idle, {Ets, predict}),
  %% phase 1: m1 predicts batch 0 and ends; m2 is slow
  Fl({fl_fusion, "tok", m1, s1, 0, t([1.0, 0.0])}),
  Fl({fl_fusion, "tok", m1, eos}),
  nerlFedFusion:controller(pre_idle, {Ets, predict}),   % phase over: batch 0 fused with m1 only
  ?assertMatch([{0, [1.0, +0.0]}], fused()),
  flush_casts(),
  %% m2's phase 1 prediction arrives late, while the fuser is idle
  Fl({fl_fusion, "tok", m2, s1, 0, t([1.0, 0.0])}),
  ?assertEqual([], casts()),                          % no virtual stream opened while idle
  %% phase 2: both members predict batch 0 again (new data)
  nerlFedFusion:controller(post_idle, {Ets, predict}),
  Fl({fl_fusion, "tok", m1, s1, 0, t([0.0, 1.0])}),
  Fl({fl_fusion, "tok", m2, s1, 0, t([0.0, 1.0])}),
  ?assertEqual([{0, [0.0, 1.0]}], fused()),           % phase 2 predictions only
  ets:delete(Ets),
  erase(nerl_fed_fusion).

casts() ->
  receive {'$gen_cast', Msg} -> [Msg | casts()]
  after 0 -> []
  end.

flush_casts() -> _ = casts(), ok.

%% A member prediction is remote input: one that is not a NerlTensor, or has
%% other dims than the other members' predictions of the batch (a member model
%% with another number of outputs), is ignored. Fused, it raised and ended the
%% fuser worker and its client.
fuser_ignores_unfusable_predictions() ->
  Ets = ets:new(fuser_test, [set]),
  ets:insert(Ets, [{client_pid, self()}, {worker_name, fz}]),
  Collab = #{token => "tok", name => "fz", strategy => #{name => sum_prob}},
  Fl = fun(Msg) -> nerlFedFusion:controller(fl, {Ets, Msg}) end,
  ok = nerlFedFusion:controller(init, {Ets, {fuser, #{members => [m1, m2, m3]}, Collab, fz}}),
  ok = Fl({fl_fusion, "tok", m1, s1, 0, t([0.2, 0.8])}),
  ok = Fl({fl_fusion, "tok", m2, s1, 0, t([0.2, 0.8, 0.0])}),     % three outputs
  ok = Fl({fl_fusion, "tok", m2, s1, 0, not_a_tensor}),
  ok = Fl({fl_fusion, "tok", m2, s1, 0, {<<1, 2, 3>>, float}}),    % truncated
  ok = Fl({fl_fusion, "tok", m3, s1, 0, t([0.6, 0.4])}),
  ok = Fl({fl_fusion, "tok", m2, s1, 0, t([0.4, 0.6])}),           % m2's valid prediction completes the batch
  [{0, Fused}] = fused(),
  [?assert(abs(X - Y) < 1.0e-6) || {X, Y} <- lists:zip([0.4, 0.6], Fused)],
  ets:delete(Ets),
  erase(nerl_fed_fusion).

%% A gossip peer ignores a neighbour model of other dims (e.g. another model):
%% mixed in, the weighted sum raised and ended the worker.
peer_ignores_model_of_other_dims() ->
  nerlFedMockNif:start(),
  nerlFedMockNif:new_model(pm, [1.0, 3.0]),
  Ets = ets:new(peer_test, [set]),
  ets:insert(Ets, [{client_pid, self()}, {worker_name, p1}, {nif_module, nerlFedMockNif}, {model_id, pm},
                   {worker_stats_ets, ets:new(peer_stats, [set, public])}]),
  Collab = #{token => "tok", name => "g", topology => #{mix_every_steps => 1}, compression => #{uplink => none}},
  Neighbours = #{neighbours => [p2], weights => #{p1 => 0.5, p2 => 0.5}},
  erase(nerl_fed_peer_shape),
  ok = nerlFedPeer:controller(init, {Ets, {peer, Neighbours, Collab, p1}}),
  ok = nerlFedPeer:controller(fl, {Ets, {fl_gossip, "tok", p2, 1, {full, t([1.0, 2.0, 3.0])}}}),
  ok = nerlFedPeer:controller(fl, {Ets, {fl_gossip, "tok", p2, 1, {quant, sparse, {full, {<<0:32/little>>, <<1.0:32/float-little>>, {1, 4, 1}}}}}}),
  train = nerlFedPeer:controller(post_train, {Ets, undefined}),
  ?assertEqual([1.0, 3.0], nerlFedMockNif:values(pm)),             % nothing mixed in
  ok = nerlFedPeer:controller(fl, {Ets, {fl_gossip, "tok", p2, 2, {full, t([3.0, 5.0])}}}),
  train = nerlFedPeer:controller(post_train, {Ets, undefined}),
  ?assertEqual([2.0, 4.0], nerlFedMockNif:values(pm)),
  flush_casts(),
  erase(nerl_fed_peer), erase(nerl_fed_peer_shape),
  ets:delete(Ets).
