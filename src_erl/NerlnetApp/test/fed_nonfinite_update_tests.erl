%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc A client update with non-finite weights (NaN / Inf: a diverged
%%% model) sent to a coordinator with a robust strategy (median,
%%% trimmed_mean, krum: batch aggregation, the update is kept as it is). The
%%% update must be rejected like any malformed update; accepted, the round
%%% close computes its norm with the native tensor library (l2_norm_nif
%%% raises badarg on non-finite values) and the coordinator - linked to the
%%% server worker and its client - crashes.
%%% Needs the native library (NERLNET_BUILD_DIR with libnerltensor_nif): the
%%% production backend. Without it the test runs on the Erlang fallback.
%%% @end
%%%-------------------------------------------------------------------
-module(fed_nonfinite_update_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/Bridge/Federated/nerlFed.hrl").

collab(Strategy) ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"fedNaN">>, <<"token">> => <<"tok">>,
             <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"a">>]},
             <<"strategy">> => #{<<"name">> => Strategy},
             <<"participation">> => #{<<"deadline_ms">> => 0}}], #{}),
  C.

%% [1.0, X] with X = NaN | +Inf (float32 little endian)
non_finite(Kind) ->
  {Bin, Type} = nerlFedTensor:from_list([1.0, 2.0], float),
  Size = byte_size(Bin) - 4,
  <<Head:Size/binary, _:4/binary>> = Bin,
  Last = case Kind of nan -> <<0, 0, 192, 127>>; inf -> <<0, 0, 128, 127>> end,
  {<<Head/binary, Last/binary>>, Type}.

backend() ->
  nerlFedTensor:set_backend(auto),
  nerlFedTensor:backend().

run(Strategy, Kind) ->
  Self = self(),
  Backend = backend(),
  {Pid, Ref} = spawn_monitor(fun() ->
    process_flag(trap_exit, true),
    nerlFedTensor:set_backend(Backend),
    {ok, S} = nerlFedServer:start_link(#{name => ws, collab => collab(Strategy), clients => [a],
                                         initial_global => nerlFedTensor:from_list([0.0, 0.0], float),
                                         env => #{send => fun(_, _) -> ok end, report => fun(_) -> ok end,
                                                  commit => fun(_) -> ok end}}),
    nerlFedServer:deliver(S, {?FL_JOIN, "tok", a, #{}}),
    #{sid := Sid, round := R, version := V} = nerlFedServer:status(S),
    nerlFedServer:deliver(S, {?FL_UPDATE, Sid, R, V, a, {full, non_finite(Kind)}, #{n => 1, steps => 1}}),
    Result = receive {'EXIT', S, Why} -> {died, Why}
             after 300 -> maps:with([version, reported], nerlFedServer:status(S))
             end,
    Self ! {self(), Result}
  end),
  receive
    {Pid, Res} -> erlang:demonitor(Ref, [flush]), Res;
    {'DOWN', Ref, process, Pid, Reason} -> {test_process_died, Reason}
  end.

nonfinite_test_() ->
  {setup, fun() -> logger:set_primary_config(level, none) end,
   fun(_) -> logger:set_primary_config(level, notice), nerlFedTensor:set_backend(auto) end,
   [{lists:flatten(io_lib:format("~s ~p", [S, K])),
     ?_assertEqual(#{version => 0, reported => []}, run(S, K))}   % rejected, still running
    || S <- [<<"median">>, <<"trimmed_mean">>, <<"krum">>], K <- [nan, inf]]}.
