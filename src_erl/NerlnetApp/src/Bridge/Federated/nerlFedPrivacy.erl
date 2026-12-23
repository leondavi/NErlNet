%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Differential privacy stages of collaborative learning.
%%%
%%% local   - each client clips its update (delta from the global model) to
%%%           L2 norm clip_norm and adds N(0, (z * C)^2) before sending.
%%% central - the server clips every client delta to C, averages the clipped
%%%           deltas uniformly with a fixed denominator (the round cohort size)
%%%           and adds N(0, (z * C / denominator)^2) to the average
%%%           (DP-FedAvg, McMahan et al. 2018).
%%% z = noise_multiplier, C = clip_norm.
%%% The noise is drawn from a secret random seed (noise_seed/0), never from
%%% values another party knows (token, round, worker names, the collaboration
%%% seed): otherwise the server (local DP) or any reader of the experiment
%%% configuration (central DP) could regenerate the noise and remove it.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedPrivacy).
-author("David Leon").

-include("nerlFed.hrl").

-export([clip/2, clip_update/3, local_update/4, central_noise/4, seed/3, noise_seed/0, fixed_denominator_mean/3]).

%% @doc Scale Delta so that its L2 norm is at most C. Returns {Clipped, NormBefore}.
-spec clip(nerlFedTensor:nerltensor(), float()) -> {nerlFedTensor:nerltensor(), float()}.
clip(Delta, C) ->
  Norm = nerlFedTensor:l2_norm(Delta),
  case Norm > C andalso Norm > 0 of
    true -> {nerlFedTensor:scale(Delta, C / Norm), Norm};
    false -> {Delta, Norm}
  end.

%% @doc Clip the update Weights relative to Global; returns {ClippedWeights, NormBefore}.
-spec clip_update(nerlFedTensor:nerltensor(), nerlFedTensor:nerltensor(), float()) -> {nerlFedTensor:nerltensor(), float()}.
clip_update(Weights, Global, C) ->
  {Clipped, Norm} = clip(nerlFedTensor:sub(Weights, Global), C),
  {nerlFedTensor:add(Global, Clipped), Norm}.

%% @doc Client side (local DP) privatization of the local weights.
%% Privacy = #{mode, clip_norm, noise_multiplier}. Returns the weights to send.
-spec local_update(nerlFedTensor:nerltensor(), nerlFedTensor:nerltensor() | undefined, map(), integer()) -> nerlFedTensor:nerltensor().
local_update(Weights, undefined, _Privacy, _Seed) -> Weights;
local_update(Weights, Base, #{mode := local, clip_norm := C, noise_multiplier := Z}, Seed) ->
  {Clipped, _Norm} = clip(nerlFedTensor:sub(Weights, Base), C),
  Noisy = nerlFedTensor:gaussian_noise(Clipped, Z * C, Seed),
  nerlFedTensor:add(Base, Noisy);
local_update(Weights, _Base, _Privacy, _Seed) -> Weights.

%% @doc Server side noise of central DP added to the new global model.
-spec central_noise(nerlFedTensor:nerltensor(), map(), pos_integer(), integer()) -> nerlFedTensor:nerltensor().
central_noise(Global, #{mode := central, clip_norm := C, noise_multiplier := Z}, Denominator, Seed) when Z > 0 ->
  nerlFedTensor:gaussian_noise(Global, Z * C / max(1, Denominator), Seed);
central_noise(Global, _Privacy, _Denominator, _Seed) -> Global.

%% @doc Central DP mean with a fixed denominator: Global + sum_i (W_i - Global) / Denominator
%% for the clipped client models Ws (Denominator = max(length(Ws), cohort size)).
-spec fixed_denominator_mean([nerlFedTensor:nerltensor()], nerlFedTensor:nerltensor(), pos_integer()) -> nerlFedTensor:nerltensor().
fixed_denominator_mean(Ws, Global = {_, Type}, Denominator) ->
  Den = max(Denominator, length(Ws)),
  nerlFedTensor:weighted_sum([Global | Ws], [1.0 - length(Ws) / Den | [1.0 / Den || _ <- Ws]], Type).

%% @doc Deterministic per (base seed, round, worker) seed. Public inputs: only
%% for codec randomness (stochastic rounding, rand-k), never for privacy noise.
-spec seed(integer(), integer(), atom()) -> integer().
seed(BaseSeed, Round, Worker) -> erlang:phash2({BaseSeed, Round, Worker}, 1 bsl 32).

%% @doc Secret 64 bit seed of differential privacy noise (cryptographically
%% strong, never sent nor derived from shared values).
-spec noise_seed() -> non_neg_integer().
noise_seed() ->
  try crypto:strong_rand_bytes(8) of
    <<Seed:64/unsigned>> -> Seed
  catch
    _:_ -> rand:uniform(1 bsl 64) - 1   % crypto unavailable: process local, not shared
  end.
