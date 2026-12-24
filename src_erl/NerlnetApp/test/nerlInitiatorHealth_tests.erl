%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc GET /status of a running deployment: "health" is "ok" until an
%%% entity stops, then "degraded" with the entity in "entityFailures"; a reset
%%% clears it. "clock" carries the clocks of the device.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlInitiatorHealth_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([start_link/1]).

start_link(_Args) -> spawn_link(fun() -> receive stop -> ok end end).

health_test_() ->
  {setup, fun nerl_test_runtime:setup/0, fun nerl_test_runtime:cleanup/1,
   fun(_) -> {timeout, 60, fun health/0} end}.

health() ->
  logger:set_primary_config(level, emergency),
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  application:set_env(nerlnetApp, deploy_fun, fun(_) ->
      {ok, _} = nerlnetEntitiesSup:start_entity(healthC1, ?MODULE, args),
      {ok, []}
    end),
  {ok, Sup} = nerlnetApp_sup:start_link(#{device_ip => "127.0.0.1", port => 0, discovery => #{enabled => false}}),
  unlink(Sup),
  try
    Port = wait_port(50),
    nerlnetInitiator ! {jsonAddress, {"dc", "conn"}},
    ok = wait_state(Port, <<"running">>, 100),
    S0 = status(Port),
    ?assertMatch(#{<<"health">> := <<"ok">>, <<"entityFailures">> := [],
                   <<"clock">> := #{<<"system_time_us">> := _, <<"os_time_us">> := _}}, S0),
    [{_, Pid}] = nerlnetEntitiesSup:which_entities(),
    exit(Pid, kill),
    timer:sleep(200),
    ?assertMatch(#{<<"state">> := <<"running">>, <<"health">> := <<"degraded">>,
                   <<"entityFailures">> := [#{<<"entity">> := <<"healthC1">>, <<"reason">> := <<"killed">>}]}, status(Port)),
    ok = nerlnetInitiator:reset(),
    ?assertMatch(#{<<"health">> := null, <<"entityFailures">> := []}, status(Port))
  after
    exit(Sup, shutdown), timer:sleep(200),
    application:unset_env(nerlnetApp, deploy_fun),
    logger:set_primary_config(level, notice)
  end.

status(Port) ->
  {ok, {{_, 200, _}, _, Body}} = httpc:request(get, {"http://127.0.0.1:" ++ integer_to_list(Port) ++ "/status", [{"connection", "close"}]},
                                               [], [{body_format, binary}]),
  jsx:decode(Body, [return_maps]).

wait_state(_Port, _Want, 0) -> timeout;
wait_state(Port, Want, N) ->
  case maps:get(<<"state">>, status(Port)) of
    Want -> ok;
    _ -> timer:sleep(50), wait_state(Port, Want, N - 1)
  end.

wait_port(0) -> erlang:error(initiator_not_listening);
wait_port(N) ->
  case nerlnetInitiator:http_port() of
    0 -> timer:sleep(50), wait_port(N - 1);
    P -> P
  end.
