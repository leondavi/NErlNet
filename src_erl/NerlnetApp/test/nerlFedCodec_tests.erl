%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the update compression codecs (nerlFedTensor,
%%% nerlFedPayload) and of the streaming aggregation of nerlFedServer.
%%% Every case runs with the pure Erlang backend and, when libnerltensor_nif
%%% is loadable (NERLNET_BUILD_DIR), with the NIF too; with the NIF the seeded
%%% codecs must also give bit identical results on both backends.
%%% Covers: stochastic / delta int8, top-k, rand-k, sparse to dense, error
%%% feedback (residual conservation), payload round trips of every uplink
%%% codec, the accumulator, configuration keys (ratio, errorFeedback) and
%%% server aggregation by streaming vs keeping every update.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedCodec_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

-define(EPS, 1.0e-6).
-define(TIMEOUT, 1000).

backends() ->
  nerlFedTensor:set_backend(auto),
  case nerlFedTensor:backend() of
    nif -> [erlang, nif];
    erlang -> [erlang]
  end.

codec_test_() ->
  Cases = [fun int8_stochastic_case/0, fun delta_int8_case/0, fun topk_case/0, fun randk_case/0,
           fun sparse_to_dense_case/0, fun error_feedback_case/0, fun accumulator_case/0,
           fun payload_roundtrip_case/0, fun payload_error_feedback_case/0, fun payload_accumulate_case/0,
           fun server_streaming_case/0],
  [{atom_to_list(B), {setup, fun() -> nerlFedTensor:set_backend(B) end, fun(_) -> nerlFedTensor:set_backend(auto) end,
                      [{timeout, 60, Case} || Case <- Cases]}} || B <- backends()].

%% the NIF and the Erlang fallback agree bit for bit (seeded codecs included)
backend_equivalence_test_() ->
  case backends() of
    [erlang] -> [];
    _ -> {setup, fun() -> ok end, fun(_) -> nerlFedTensor:set_backend(auto) end, fun equivalence/0}
  end.

close(A, B) -> close(A, B, ?EPS).
close(A, B, Eps) ->
  ?assertEqual(length(A), length(B)),
  lists:foreach(fun({X, Y}) -> ?assert(abs(X - Y) =< Eps) end, lists:zip(A, B)).

%% deterministic pseudo random values in [-Amp, Amp]
values(N, Seed, Amp) ->
  {L, _} = lists:mapfoldl(fun(_, S) -> {U, S1} = rand:uniform_s(S), {Amp * (2 * U - 1), S1} end,
                          rand:seed_s(exsss, {Seed, 17, 29}), lists:seq(1, N)),
  L.

t(L) -> nerlFedTensor:from_list(L, float).
f32(V) -> <<F:32/float-little>> = <<V:32/float-little>>, F.
indices({IdxBin, _ValBin, _Dims}) -> [I || <<I:32/unsigned-little>> <= IdxBin].
dense(Sparse) -> nerlFedTensor:to_list(nerlFedTensor:sparse_to_dense(Sparse, double)).
dequant({Scales, Data, Dims}, Chunk) -> nerlFedTensor:to_list(nerlFedTensor:dequantize_int8(Scales, Data, Chunk, Dims, double)).
scales({Scales, _Data, _Dims}) -> [S || <<S:32/float-little>> <= Scales].

%%% ------------------------------------------------------------------
%%% Codecs
%%% ------------------------------------------------------------------

int8_stochastic_case() ->
  X = t([0.3, -0.71, 0.05, 1.0, -0.2, 0.0, 0.42]),
  Src = nerlFedTensor:to_list(X),
  Q = nerlFedTensor:quantize_int8_stochastic(X, 4, 11),
  ?assertEqual(Q, nerlFedTensor:quantize_int8_stochastic(X, 4, 11)),   % deterministic per seed
  ?assertEqual(scales(nerlFedTensor:quantize_int8(X, 4)), scales(Q)),  % same scales as round to nearest
  [S1, S2] = scales(Q),
  Steps = lists:duplicate(4, S1) ++ lists:duplicate(3, S2),
  [?assert(abs(R - V) =< S + 1.0e-9) || {R, V, S} <- lists:zip3(dequant(Q, 4), Src, Steps)],
  %% unbiased: mean over 2000 seeds close to the input (tolerance ~ 5 sigma)
  Seeds = 2000,
  Sum = lists:foldl(fun(Seed, Acc) -> lists:zipwith(fun(A, B) -> A + B end, Acc, dequant(nerlFedTensor:quantize_int8_stochastic(X, 4, Seed), 4)) end,
                    lists:duplicate(7, 0.0), lists:seq(1, Seeds)),
  close([V / Seeds || V <- Sum], Src, 5.0e-4).

delta_int8_case() ->
  W = t(values(300, 1, 1.0)), Base = t(values(300, 2, 1.0)),
  D = lists:zipwith(fun(A, B) -> A - B end, nerlFedTensor:to_list(W), nerlFedTensor:to_list(Base)),
  Q = nerlFedTensor:delta_int8(W, Base, 128, nearest),
  Steps = lists:append([lists:duplicate(128, S) || S <- scales(Q)]),
  [?assert(abs(R - V) =< S / 2 + 1.0e-9) || {R, V, S} <- lists:zip3(dequant(Q, 128), D, lists:sublist(Steps, 300))],
  QS = nerlFedTensor:delta_int8(W, Base, 128, 5),
  [?assert(abs(R - V) =< S + 1.0e-9) || {R, V, S} <- lists:zip3(dequant(QS, 128), D, lists:sublist(Steps, 300))],
  ?assertError(_, nerlFedTensor:delta_int8(W, t([1.0, 2.0]), 128, nearest)).

topk_case() ->
  X = t([0.5, -3.0, 2.0, 3.0, -7.0, 3.0, 0.0, 1.0]),
  S = nerlFedTensor:topk(X, 3),
  ?assertEqual([1, 3, 4], indices(S)),                                 % ties at |3|: lowest indices
  ?assertEqual([0.0, -3.0, 0.0, 3.0, -7.0, 0.0, 0.0, 0.0], dense(S)),
  ?assertEqual({1, 8, 1}, element(3, S)),
  ?assertEqual(8, length(indices(nerlFedTensor:topk(X, 100)))),
  ?assertEqual([], indices(nerlFedTensor:topk(X, 0))),
  %% against a full sort
  V = values(500, 3, 2.0),
  T = t(V),
  Src = nerlFedTensor:to_list(T),
  Expected = lists:sort([I || {_, I} <- lists:sublist(lists:sort([{-abs(Y), I} || {I, Y} <- lists:zip(lists:seq(0, 499), Src)]), 37)]),
  ?assertEqual(Expected, indices(nerlFedTensor:topk(T, 37))),
  ?assertEqual(10, nerlFedTensor:sparse_k(1000, 0.01)),
  ?assertEqual(1, nerlFedTensor:sparse_k(10, 0.01)),
  ?assertEqual(4, nerlFedTensor:sparse_k(7, 0.5)).

randk_case() ->
  X = t(values(50, 4, 1.0)),
  Src = list_to_tuple(nerlFedTensor:to_list(X)),
  R = nerlFedTensor:randk(X, 5, 9),
  Idx = indices(R),
  ?assertEqual(5, length(lists:usort(Idx))),
  ?assertEqual(lists:sort(Idx), Idx),
  ?assertEqual(R, nerlFedTensor:randk(X, 5, 9)),
  ?assertNotEqual(Idx, indices(nerlFedTensor:randk(X, 5, 10))),
  [?assertEqual(f32(element(I + 1, Src)), V) || {I, V} <- lists:zip(Idx, [F || <<F:32/float-little>> <= element(2, R)])],
  ?assertEqual(50, length(indices(nerlFedTensor:randk(X, 80, 1)))).

sparse_to_dense_case() ->
  Sparse = {<<4:32/little, 1:32/little, 4:32/little>>, <<1.5:32/float-little, -2.0:32/float-little, 0.5:32/float-little>>, {1, 5, 1}},
  ?assertEqual([0.0, -2.0, 0.0, 0.0, 2.0], nerlFedTensor:to_list(nerlFedTensor:sparse_to_dense(Sparse, float))), % duplicates summed
  ?assertError(_, nerlFedTensor:sparse_to_dense({<<9:32/little>>, <<1.0:32/float-little>>, {1, 5, 1}}, float)).

error_feedback_case() ->
  Delta = t(values(200, 5, 1.0)), Residual = t(values(200, 6, 0.1)),
  D = nerlFedTensor:to_list(Delta), E = nerlFedTensor:to_list(Residual),
  lists:foreach(
    fun(Method) ->
      {S, NewRes} = nerlFedTensor:ef_compress(Delta, Residual, Method, 10, 3),
      ?assertEqual(10, length(indices(S))),
      ?assertEqual(float, nerlFedTensor:type(NewRes)),
      Sent = dense(S),
      %% conservation: new residual + sent == delta + old residual
      close(lists:zipwith3(fun(R1, X, _) -> R1 + X end, nerlFedTensor:to_list(NewRes), Sent, D),
            lists:zipwith(fun(A, B) -> A + B end, D, E), 1.0e-6),
      [?assert(abs(R1) < 1.0e-6) || {R1, X} <- lists:zip(nerlFedTensor:to_list(NewRes), Sent), abs(X) > 0]
    end, [topk, randk]),
  %% no residual: plain top-k of the delta
  {S0, _} = nerlFedTensor:ef_compress(Delta, undefined, topk, 10, 0),
  ?assertEqual(indices(nerlFedTensor:topk(Delta, 10)), indices(S0)).

accumulator_case() ->
  Ts = [nerlFedTensor:from_list(values(64, I, 2.0), {4, 16, 1}, float) || I <- lists:seq(1, 4)],
  Ws = [0.5, 1.25, 3.0, 0.0],
  Acc0 = nerlFedTensor:acc_new({4, 16, 1}, double),
  {Acc, Norms} = lists:foldl(fun({T, W}, {A, Ns}) -> {A1, N} = nerlFedTensor:acc_add(A, T, W), {A1, [N | Ns]} end,
                             {Acc0, []}, lists:zip(Ts, Ws)),
  close(lists:reverse(Norms), [nerlFedTensor:l2_norm(T) || T <- Ts]),
  ?assertEqual(4, nerlFedTensor:acc_count(Acc)),
  Expected = nerlFedTensor:weighted_sum(Ts, Ws, double),
  close(nerlFedTensor:to_list(nerlFedTensor:acc_result(Acc, 1.0)), nerlFedTensor:to_list(Expected)),
  close(nerlFedTensor:to_list(nerlFedTensor:acc_result(Acc, 0.5)), [0.5 * V || V <- nerlFedTensor:to_list(Expected)]),
  ?assertEqual({4, 16, 1}, nerlFedTensor:dims(nerlFedTensor:acc_result(Acc, 1.0))),
  %% int8 / sparse adds equal adding their dense forms
  [T1, T2 | _] = Ts,
  {Sc, Da, Dims} = nerlFedTensor:quantize_int8(T1, 16),
  Sp = nerlFedTensor:topk(T2, 9),
  A8 = nerlFedTensor:acc_reset(Acc),
  ?assertEqual(0, nerlFedTensor:acc_count(A8)),
  {A9, N8} = nerlFedTensor:acc_add_int8(A8, {Sc, Da, Dims, 16}, 2.0),
  {A10, NS} = nerlFedTensor:acc_add_sparse(A9, Sp, -1.5),
  Deq = nerlFedTensor:dequantize_int8(Sc, Da, 16, Dims, double),
  close([N8, NS], [nerlFedTensor:l2_norm(Deq), nerlFedTensor:l2_norm(nerlFedTensor:sparse_to_dense(Sp, double))]),
  close(nerlFedTensor:to_list(nerlFedTensor:acc_result(A10, 1.0)),
        nerlFedTensor:to_list(nerlFedTensor:weighted_sum([Deq, nerlFedTensor:sparse_to_dense(Sp, double)], [2.0, -1.5], double))),
  ?assertError(_, nerlFedTensor:acc_add(A10, t([1.0, 2.0]), 1.0)).

%%% ------------------------------------------------------------------
%%% Payloads
%%% ------------------------------------------------------------------

payload_roundtrip_case() ->
  N = 600,
  Base = t(values(N, 7, 1.0)),
  W = nerlFedTensor:add(Base, t(values(N, 8, 0.05))),
  Wl = nerlFedTensor:to_list(W), Bl = nerlFedTensor:to_list(Base),
  Roundtrip = fun(Codec, Delta, Opts) ->
                {P, _} = nerlFedPayload:pack(W, Base, Codec, Delta, Opts),
                {P, nerlFedTensor:to_list(nerlFedPayload:unpack(P, Base, float))}
              end,
  %% dense codecs, full and delta
  [begin
     {P, Back} = Roundtrip(Codec, Delta, #{seed => 3}),
     close(Back, Wl, Tol),
     ?assertEqual(Kind, nerlFedPayload:kind(P))
   end || {Codec, Tol} <- [{none, 1.0e-6}, {float16, 2.0e-3}, {bfloat16, 1.5e-2}, {int8, 2.0e-2}, {int8_stochastic, 3.0e-2}],
          {Delta, Kind} <- [{false, full}, {true, delta}]],
  %% delta_int8 always sends a (small) delta: much more precise than int8 of the full weights
  {PD, BackD} = Roundtrip(delta_int8, false, #{}),
  ?assertMatch({quant, int8, {delta, {_, _, {1, N, 1}, ?FL_INT8_CHUNK_SIZE}}}, PD),
  close(BackD, Wl, 4.0e-4),
  ?assertEqual(N + 4 * ((N + ?FL_INT8_CHUNK_SIZE - 1) div ?FL_INT8_CHUNK_SIZE), nerlFedPayload:bytes(PD)),
  %% top-k / rand-k: ratio 1.0 is lossless (float32 values)
  [begin
     {P, Back} = Roundtrip(Codec, false, #{ratio => 1.0, error_feedback => false}),
     ?assertMatch({quant, sparse, {delta, _}}, P),
     close(Back, Wl, 1.0e-6)
   end || Codec <- [topk, randk]],
  %% ratio 0.1: K coordinates of the delta are sent exactly, the others stay at the base
  {PK, BackK} = Roundtrip(topk, false, #{ratio => 0.1, error_feedback => false}),
  ?assertEqual(8 * 60, nerlFedPayload:bytes(PK)),
  Changed = [I || {I, B, X} <- lists:zip3(lists:seq(0, N - 1), Bl, BackK), abs(B - X) > 1.0e-9],
  ?assertEqual(60, length(Changed)),
  [?assert(abs(X - Y) < 1.0e-6) || {I, X, Y} <- lists:zip3(lists:seq(0, N - 1), BackK, Wl), lists:member(I, Changed)],
  %% no base model (gossip): delta only codecs fall back to full payloads
  ?assertMatch({full, _}, nerlFedPayload:pack(W, undefined, topk, false)),
  ?assertMatch({quant, int8, {full, _}}, nerlFedPayload:pack(W, undefined, delta_int8, false)),
  %% pack/4 stays stateless
  ?assertMatch({quant, sparse, {delta, _}}, nerlFedPayload:pack(W, Base, randk, false)).

payload_error_feedback_case() ->
  N = 400,
  Base = t(values(N, 9, 1.0)),
  W = nerlFedTensor:add(Base, t(values(N, 10, 0.2))),
  Delta = nerlFedTensor:to_list(nerlFedTensor:sub(W, Base)),
  Opts = nerlFedPayload:opts(#{uplink => topk, ratio => 0.05}, 1, undefined),
  ?assertMatch(#{error_feedback := true, ratio := 0.05, residual := undefined}, Opts),
  {P1, R1} = nerlFedPayload:pack(W, Base, topk, false, Opts),
  Sent1 = lists:zipwith(fun(A, B) -> A - B end, nerlFedTensor:to_list(nerlFedPayload:unpack(P1, Base, float)), nerlFedTensor:to_list(Base)),
  close(lists:zipwith(fun(A, B) -> A + B end, Sent1, nerlFedTensor:to_list(R1)), Delta, 1.0e-6),
  %% sending the same delta for 40 rounds: what was not sent stays in the residual,
  %% so sent total + final residual = 40 x delta, and the residual stays bounded
  {Total, RFinal} = lists:foldl(fun(Round, {Acc, R}) ->
                             {P, R2} = nerlFedPayload:pack(W, Base, topk, false, (nerlFedPayload:opts(#{uplink => topk, ratio => 0.05}, Round, R))),
                             S = lists:zipwith(fun(A, B) -> A - B end, nerlFedTensor:to_list(nerlFedPayload:unpack(P, Base, float)),
                                               nerlFedTensor:to_list(Base)),
                             {lists:zipwith(fun(A, B) -> A + B end, Acc, S), R2}
                           end, {lists:duplicate(N, 0.0), undefined}, lists:seq(1, 40)),
  close(lists:zipwith(fun(A, B) -> A + B end, Total, nerlFedTensor:to_list(RFinal)), [40 * D || D <- Delta], 1.0e-4),
  ?assert(nerlFedTensor:l2_norm(RFinal) < 0.5 * 40 * math:sqrt(lists:sum([D * D || D <- Delta]))),
  %% error feedback off: no residual is kept
  ?assertMatch({_, undefined}, nerlFedPayload:pack(W, Base, randk, false, #{error_feedback => false, ratio => 0.1})),
  %% a residual of another shape is dropped
  {_, R3} = nerlFedPayload:pack(W, Base, topk, false, Opts#{residual => t([1.0, 2.0])}),
  ?assertEqual({1, N, 1}, nerlFedTensor:dims(R3)).

payload_accumulate_case() ->
  N = 300,
  Base = t(values(N, 11, 1.0)),
  W = nerlFedTensor:add(Base, t(values(N, 12, 0.1))),
  lists:foreach(
    fun({Codec, Delta}) ->
      P = nerlFedPayload:pack(W, Base, Codec, Delta),
      {Acc, Kind, Norm} = nerlFedPayload:accumulate(P, nerlFedTensor:acc_new({1, N, 1}, double), 2.0),
      ?assertEqual(nerlFedPayload:kind(P), Kind),
      Content = case Kind of
                  full -> nerlFedPayload:unpack(P, Base, double);
                  delta -> nerlFedTensor:sub(nerlFedPayload:unpack(P, Base, double), nerlFedTensor:convert(Base, double))
                end,
      close(nerlFedTensor:to_list(nerlFedTensor:acc_result(Acc, 0.5)), nerlFedTensor:to_list(Content), 1.0e-5),
      ?assert(abs(Norm - nerlFedTensor:l2_norm(Content)) < 1.0e-4)
    end, [{none, false}, {none, true}, {float16, true}, {int8, false}, {int8_stochastic, true}, {delta_int8, false},
          {topk, false}, {randk, false}]).

%%% ------------------------------------------------------------------
%%% Server: streaming aggregation equals keeping every update
%%% ------------------------------------------------------------------

collab(Overrides) ->
  Entry = maps:merge(#{<<"name">> => <<"fedC">>, <<"token">> => <<"tok">>,
                       <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>, <<"b">>, <<"c">>]},
                       <<"participation">> => #{<<"deadline_ms">> => 0}}, Overrides),
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  C.

%% one round with three clients sending different payload kinds; returns the new global
run_round(Collab, Streaming, Payloads) ->
  Me = self(),
  Init = t(values(64, 20, 1.0)),
  {ok, Pid} = nerlFedServer:start_link(#{name => ws, collab => Collab, clients => [a, b, c], initial_global => Init,
                                         streaming => Streaming,
                                         env => #{send => fun(To, Msg) -> Me ! {to, To, Msg}, ok end}}),
  Sid = lists:last([element(4, begin nerlFedServer:deliver(Pid, {?FL_JOIN, "tok", C, #{}}), recv(C, ?FL_JOIN_ACK) end) || C <- [a, b, c]]),
  Deliver = fun({C, Nc, P}) -> nerlFedServer:deliver(Pid, {?FL_UPDATE, Sid, 0, 0, C, P(Init), #{n => Nc, steps => 1}}) end,
  [First, Second, Last] = Payloads,
  Deliver(First), Deliver(Second),
  %% two updates of the open round are held: with their weights or as metadata only
  KeptWeights = [U || U <- server_updates(Pid), U#fl_update.weights =/= undefined],
  ?assertEqual(2, length(server_updates(Pid))),
  Deliver(Last),
  {?FL_GLOBAL, Sid, 0, 1, GP} = recv(a, ?FL_GLOBAL),
  recv(b, ?FL_GLOBAL), recv(c, ?FL_GLOBAL),
  nerlFedServer:stop(Pid),
  {nerlFedTensor:to_list(nerlFedPayload:unpack(GP, undefined, float)), KeptWeights}.

%% #fl_update{} records held by a server (searched in its state)
server_updates(Pid) ->
  {_State, Data} = sys:get_state(Pid),
  lists:append([[U || U <- maps:values(M), is_record(U, fl_update)] || M <- tuple_to_list(Data), is_map(M)]).

recv(To, Tag) ->
  receive
    {to, To, Msg} when element(1, Msg) =:= Tag -> Msg
  after ?TIMEOUT -> error({no_message, To, Tag})
  end.

flush() ->
  receive _ -> flush()
  after 0 -> ok
  end.

server_streaming_case() ->
  Upd = fun(Seed) -> fun(G) -> nerlFedTensor:add(G, t(values(64, Seed, 0.3))) end end,
  Payloads = [{a, 10, fun(G) -> nerlFedPayload:pack((Upd(31))(G), G, topk, false) end},
              {b, 30, fun(G) -> nerlFedPayload:pack((Upd(32))(G), G, int8, false) end},
              {c, 20, fun(G) -> nerlFedPayload:pack((Upd(33))(G), G, delta_int8, false) end}],
  lists:foreach(
    fun(Overrides) ->
      flush(),
      Collab = collab(Overrides),
      {Streamed, Kept} = run_round(Collab, true, Payloads),
      {Batch, KeptBatch} = run_round(Collab, false, Payloads),
      ?assertEqual([], Kept),                       % streaming keeps no weights
      ?assertEqual(2, length(KeptBatch)),
      close(Streamed, Batch, 1.0e-5)
    end,
    [#{},
     #{<<"round">> => #{<<"weighting">> => <<"uniform">>}},
     #{<<"strategy">> => #{<<"name">> => <<"fedadam">>, <<"params">> => #{<<"server_lr">> => 0.1}}},
     #{<<"strategy">> => #{<<"name">> => <<"fedavgm">>}},
     #{<<"privacy">> => #{<<"mode">> => <<"central">>, <<"clip_norm">> => 0.5, <<"noise_multiplier">> => 0.0}}]),
  %% robust strategies keep every update
  flush(),
  {_, KeptRobust} = run_round(collab(#{<<"strategy">> => #{<<"name">> => <<"median">>}}), true, Payloads),
  ?assertEqual(2, length(KeptRobust)).

%%% ------------------------------------------------------------------
%%% Configuration keys
%%% ------------------------------------------------------------------

compression_config_test() ->
  Comp = fun(C) -> maps:get(compression, collab(#{<<"compression">> => C})) end,
  ?assertMatch(#{uplink := topk, ratio := 0.01, error_feedback := true}, Comp(#{<<"uplink">> => <<"topk">>})),
  ?assertMatch(#{uplink := randk, ratio := 0.05, error_feedback := false},
               Comp(#{<<"uplink">> => <<"randk">>, <<"ratio">> => 0.05, <<"errorFeedback">> => false})),
  ?assertMatch(#{uplink := int8_stochastic, error_feedback := false}, Comp(#{<<"uplink">> => <<"int8_stochastic">>})),
  ?assertMatch(#{uplink := delta_int8}, Comp(#{<<"uplink">> => <<"delta_int8">>})),
  ?assertMatch(#{error_feedback := true}, Comp(#{<<"uplink">> => <<"int8">>, <<"error_feedback">> => true})),
  ?assertThrow({nerlfed_config_error, _}, Comp(#{<<"uplink">> => <<"topk">>, <<"ratio">> => 0})),
  ?assertThrow({nerlfed_config_error, _}, Comp(#{<<"uplink">> => <<"topk">>, <<"ratio">> => 1.5})),
  ?assertThrow({nerlfed_config_error, _}, Comp(#{<<"uplink">> => <<"lz4">>})),
  %% the client configuration carries the codec options
  Cfg = nerlFedConfig:client_cfg(collab(#{<<"compression">> => #{<<"uplink">> => <<"topk">>, <<"ratio">> => 0.2}})),
  ?assertMatch(#{uplink := topk, ratio := 0.2, error_feedback := true}, Cfg),
  %% gossip peers exchange full models: delta only codecs are rejected
  Gossip = #{<<"name">> => <<"g">>, <<"paradigm">> => <<"gossip">>,
             <<"roles">> => #{<<"peers">> => [<<"p1">>, <<"p2">>, <<"p3">>]}},
  ?assertThrow({nerlfed_config_error, _},
               nerlFedConfig:parse_collaborations([Gossip#{<<"compression">> => #{<<"uplink">> => <<"topk">>}}], #{})),
  ?assertMatch([_], nerlFedConfig:parse_collaborations([Gossip#{<<"compression">> => #{<<"uplink">> => <<"int8_stochastic">>}}], #{})).

%%% ------------------------------------------------------------------
%%% NIF == Erlang
%%% ------------------------------------------------------------------

equivalence() ->
  X = t(values(1000, 13, 1.0)),
  R = t(values(1000, 14, 0.1)),
  Base = t(values(1000, 15, 1.0)),
  Both = fun(F) ->
           nerlFedTensor:set_backend(nif), A = F(),
           nerlFedTensor:set_backend(erlang), B = F(),
           ?assertEqual(A, B)
         end,
  Both(fun() -> nerlFedTensor:xoshiro_next(nerlFedTensor:xoshiro_seed(-5)) end),
  Both(fun() -> nerlFedTensor:quantize_int8_stochastic(X, 256, 123) end),
  Both(fun() -> nerlFedTensor:quantize_int8_stochastic(X, 100, -7) end),
  Both(fun() -> nerlFedTensor:delta_int8(X, Base, 256, 77) end),
  Both(fun() -> nerlFedTensor:topk(X, 31) end),
  Both(fun() -> nerlFedTensor:randk(X, 31, 4242) end),
  Both(fun() -> nerlFedTensor:ef_compress(X, R, topk, 20, 0) end),
  Both(fun() -> nerlFedTensor:ef_compress(X, R, randk, 20, 99) end),
  Both(fun() -> nerlFedTensor:sparse_to_dense(nerlFedTensor:topk(X, 31), float) end),
  Both(fun() -> nerlFedPayload:pack(X, Base, randk, false, #{seed => 8, ratio => 0.02}) end).
