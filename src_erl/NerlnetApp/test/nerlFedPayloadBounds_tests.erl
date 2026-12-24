%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlFedPayload:unpack with sparse payloads whose
%%% declared dims (remote input) do not fit the model: a few bytes must not
%%% make the receiver allocate a dense tensor of any size it names.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedPayloadBounds_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

model() -> nerlFedTensor:from_list([0.0, 0.0, 0.0, 0.0, 0.0], {1, 5, 1}, float).

sparse(Dims) -> {quant, sparse, {full, {<<1:32/little>>, <<2.0:32/float-little>>, Dims}}}.

%% the base (the model of the update's version) fixes the shape
sparse_dims_must_match_base_test() ->
  ?assertEqual([0.0, 2.0, 0.0, 0.0, 0.0], nerlFedTensor:to_list(nerlFedPayload:unpack(sparse({1, 5, 1}), model(), float))),
  ?assertError({nerlfed_payload, {sparse_dims_mismatch, {1, 6, 1}}}, nerlFedPayload:unpack(sparse({1, 6, 1}), model(), float)).

%% no base (downlink): the model of reference given by the receiver, else a bound
sparse_dims_without_base_test() ->
  ?assertError({nerlfed_payload, {sparse_dims_mismatch, _}},
               nerlFedPayload:unpack(sparse({1024, 1024, 1024}), undefined, float, model())),
  ?assertError({nerlfed_payload, {sparse_dims_too_large, _}},
               nerlFedPayload:unpack(sparse({1 bsl 20, 1 bsl 20, 1}), undefined, float, undefined)),
  ?assertError({nerlfed_payload, {bad_sparse_dims, _}},
               nerlFedPayload:unpack(sparse({0, -1, 1}), undefined, float, undefined)),
  ?assertEqual(5, nerlFedTensor:num_elements(nerlFedPayload:unpack(sparse({1, 5, 1}), undefined, float, undefined))).
