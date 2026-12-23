%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Server optimizers (Reddi et al. 2021, "Adaptive Federated Optimization";
%%% Hsu et al. 2019 for server momentum). The weighted client average defines
%%% a pseudo gradient  D = avg_i(w_i) - w_g  that a server optimizer applies:
%%%
%%%   fedavgm    m = beta * m + D                        w = w + eta * m
%%%   fedadam    m = b1*m + (1-b1)*D, v = b2*v + (1-b2)*D^2
%%%   fedyogi    m = b1*m + (1-b1)*D, v = v - (1-b2)*D^2*sign(v - D^2)
%%%   fedadagrad m = b1*m + (1-b1)*D, v = v + D^2
%%%              (adaptive)                             w = w + eta * m / (sqrt(v) + tau)
%%%
%%% Params (strategy.params): server_lr (eta), momentum (beta), beta1, beta2, tau.
%%% Optimizer state (m, v) is kept in double precision.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedStratOpt).
-author("David Leon").
-behaviour(nerlFedStrategy).

-include("nerlFed.hrl").

-export([init/2, aggregate/4, aggregate_mean/4]).

-record(opt, {kind, eta, momentum, beta1, beta2, tau, m, v, steps = 0}).

init(Params, _Ctx) ->
  Kind = maps:get(strategy, Params),
  DefaultLr = case Kind of
                fedavgm -> ?FL_DEFAULT_SERVER_LR;
                _ -> ?FL_DEFAULT_ADAPTIVE_SERVER_LR
              end,
  #opt{kind = Kind,
       eta = float(maps:get(server_lr, Params, DefaultLr)),
       momentum = float(maps:get(momentum, Params, ?FL_DEFAULT_SERVER_MOMENTUM)),
       beta1 = float(maps:get(beta1, Params, ?FL_DEFAULT_BETA1)),
       beta2 = float(maps:get(beta2, Params, ?FL_DEFAULT_BETA2)),
       tau = float(maps:get(tau, Params, ?FL_DEFAULT_TAU))}.

aggregate(Updates, Global, S = #opt{}, Ctx) ->
  Weighting = maps:get(weighting, Ctx, ?FL_DEFAULT_WEIGHTING),
  aggregate_mean(nerlFedStrategy:weighted_average(Updates, Weighting, double), Global, S, Ctx).

%% the server optimizer step from the weighted mean of the client models
%% (also used directly by the streaming aggregation)
aggregate_mean(Mean, Global = {_, Type}, S = #opt{}, _Ctx) ->
  G = nerlFedTensor:convert(Global, double),
  D = nerlFedTensor:sub(nerlFedTensor:convert(Mean, double), G),
  S0 = ensure_state(S, D),
  {Step, S1} = step(D, S0),
  NewGlobal = nerlFedTensor:axpby(G, Step, 1.0, S1#opt.eta),
  {ok, nerlFedTensor:convert(NewGlobal, Type), S1#opt{steps = S1#opt.steps + 1},
   #{pseudo_gradient_norm => nerlFedTensor:l2_norm(D)}}.

%%%===================================================================
%%% Internal
%%%===================================================================

%% lazily create m = 0 and v = tau^2 with the dims of the model
ensure_state(S = #opt{m = undefined}, D) ->
  S#opt{m = nerlFedTensor:zeros_like(D), v = nerlFedTensor:fill_like(D, S#opt.tau * S#opt.tau)};
ensure_state(S, _D) -> S.

%% returns {Direction, NewState}; the caller applies w + eta * Direction
step(D, S = #opt{kind = fedavgm, momentum = Beta, m = M}) ->
  M1 = nerlFedTensor:axpby(M, D, Beta, 1.0),
  {M1, S#opt{m = M1}};
step(D, S = #opt{kind = Kind, beta1 = B1, beta2 = B2, tau = Tau, m = M, v = V}) ->
  M1 = nerlFedTensor:axpby(M, D, B1, 1.0 - B1),
  D2 = nerlFedTensor:map1(square, D, 0.0),
  V1 = case Kind of
         fedadam -> nerlFedTensor:axpby(V, D2, B2, 1.0 - B2);
         fedadagrad -> nerlFedTensor:add(V, D2);
         fedyogi ->
           Sign = nerlFedTensor:map1(sign, nerlFedTensor:sub(V, D2), 0.0),
           nerlFedTensor:axpby(V, nerlFedTensor:mul(D2, Sign), 1.0, -(1.0 - B2))
       end,
  Denom = nerlFedTensor:map1(add_scalar, nerlFedTensor:map1(sqrt, V1, 0.0), Tau),
  {nerlFedTensor:divide(M1, Denom), S#opt{m = M1, v = V1}}.
