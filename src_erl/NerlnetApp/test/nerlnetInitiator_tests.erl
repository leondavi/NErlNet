%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Lifecycle test of the initiator and the supervision tree without
%%% NIFs or a cluster: the deploy function is replaced through the app env
%%% {deploy_fun, F} by a mock that starts a fake entity and listener.
%%% Covers /status, /isNerlnetDevice, 404 catch-all, deploy -> running,
%%% /reset, redeploy, failed deploy, initiator crash recovery and shutdown.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlnetInitiator_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([start_link/1]).

-define(APP, nerlnetApp).
-define(ENTITY_LISTENER, test_entity_listener).
-define(TRANSPORT_MARKER, #{default => initiator_test_deployment}).

%% Fake entity: start_link returns a bare Pid like the real entity modules
start_link(_Args) ->
  spawn_link(fun() -> receive stop -> ok end end).

%% Mock deploy fun, behaviour selected by the app env key test_deploy_mode
mock_deploy(TestPid) ->
  fun(DeviceIP) ->
      TestPid ! {deployed, DeviceIP},
      %% an entity started before the failure must be cleaned by the initiator
      {ok, _} = nerlnetEntitiesSup:start_entity(fake_entity, ?MODULE, args),
      case application:get_env(?APP, test_deploy_mode, ok) of
        ok ->
          ok = nerlTransport:configure(#{links_properties => ?TRANSPORT_MARKER}), % like nerlnetDeploy: transport of this deployment
          Dispatch = nerlnetDeploy:compile_dispatch(?ENTITY_LISTENER, []),
          {ok, _} = cowboy:start_clear(?ENTITY_LISTENER, [{port, 0}], #{env => #{dispatch => Dispatch}}),
          {ok, [?ENTITY_LISTENER]};
        killed ->
          %% the initiator dies in the middle of the deployment (no terminate):
          %% this listener is not in any initiator state nor in nerlnet_data
          Dispatch = nerlnetDeploy:compile_dispatch(?ENTITY_LISTENER, []),
          ?ENTITY_LISTENER = nerlnetDeploy:start_listener(?ENTITY_LISTENER, 0, Dispatch),
          exit(self(), kill);
        fail -> {error, boom};
        crash -> erlang:error(deploy_crashed)
      end
  end.

%% the initiator writes the start log: into a fresh runtime root
lifecycle_test_() ->
  {setup, fun nerl_test_runtime:setup/0, fun nerl_test_runtime:cleanup/1,
   fun(Env) ->
       {timeout, 60, fun() ->
           lifecycle(),
           Log = nerl_test_runtime:root(Env) ++ "/logs/start/nerlnet_start.log",
           ?assertMatch({ok, <<_, _/binary>>}, file:read_file(Log))
       end}
   end}.

lifecycle() ->
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  application:set_env(?APP, deploy_fun, mock_deploy(self())),
  application:set_env(?APP, test_deploy_mode, ok),
  {ok, Sup} = nerlnetApp_sup:start_link(#{device_ip => "127.0.0.1", port => 0}),
  unlink(Sup),
  try
    Port = wait_initiator_port(),
    %% waiting for init
    ?assertMatch({200, #{<<"state">> := <<"waiting_init">>, <<"version">> := <<"1.7.2">>}}, get_json(Port, "/status")),
    %% the host fields of a discovery reply (nerlDiscovery:host_info/0) and the session
    {200, Status0} = get_json(Port, "/status"),
    ?assertMatch(#{<<"hostname">> := _, <<"ips">> := _, <<"device_ip">> := <<"127.0.0.1">>, <<"http_port">> := Port,
                   <<"release">> := _, <<"backends">> := _, <<"os">> := _, <<"arch">> := _, <<"uptime_s">> := _,
                   <<"session">> := #{<<"state">> := <<"no_session">>, <<"id">> := null}}, Status0),
    %% unknown path -> 404 JSON
    ?assertEqual({404, #{<<"error">> => <<"no_route">>, <<"path">> => <<"/no/such/path">>,
                         <<"entity">> => <<"nerlnetInitiator">>}},
                 get_json(Port, "/no/such/path")),
    %% discovery keeps the legacy reply format
    ?assertEqual({200, <<"nerlnet_available#host_name#\"127.0.0.1\"">>}, post(Port, "/isNerlnetDevice")),
    %% /sendJsons without the multipart JSONs is rejected (no deployment)
    ?assertMatch({400, _}, post(Port, "/sendJsons")),
    ?assertEqual(waiting_init, maps:get(state, nerlnetInitiator:status())),

    %% deploy (what jsonHandler sends after storing the multipart JSONs)
    nerlnetInitiator ! {jsonAddress, {<<"jsons/dc.json">>, <<"jsons/conn.json">>}},
    receive {deployed, "127.0.0.1"} -> ok after 5000 -> erlang:error(no_deploy) end,
    wait_state(running),
    ?assertEqual(1, length(nerlnetEntitiesSup:which_entities())),
    EntityPort = ranch:get_port(?ENTITY_LISTENER),
    ?assertMatch({404, _}, get_json(EntityPort, "/anything")), % catch-all on entity dispatchers
    ?assertEqual([?ENTITY_LISTENER], persistent_term:get({nerlnetInitiator, deployed_listeners})),

    %% /reset tears everything down
    {200, ResetBody} = post(Port, "/reset"),
    ?assertMatch(#{<<"state">> := <<"waiting_init">>}, jsx:decode(ResetBody)),
    ?assertEqual([], nerlnetEntitiesSup:which_entities()),
    ?assertNot(listener_alive(?ENTITY_LISTENER)),
    ?assertEqual(none, persistent_term:get({nerlnetInitiator, deployed_listeners}, none)),
    %% the transport of the old deployment (links, routes, config) is gone too
    %% (a send of another process may rebuild a default config meanwhile)
    ?assertNotMatch([{config, #{links_properties := #{default := initiator_test_deployment}}}], ets:lookup(nerl_transport, config)),
    ?assertEqual(ok, nerlnetInitiator:reset()), % idempotent

    %% new JSONs while running -> redeploy
    nerlnetInitiator ! {jsonAddress, {a, b}},
    receive {deployed, _} -> ok after 5000 -> erlang:error(no_deploy) end,
    wait_state(running),
    nerlnetInitiator ! {jsonAddress, {a, b}},
    receive {deployed, _} -> ok after 5000 -> erlang:error(no_redeploy) end,
    wait_state(running),
    ?assertEqual(1, length(nerlnetEntitiesSup:which_entities())),
    ?assert(listener_alive(?ENTITY_LISTENER)),
    ok = nerlnetInitiator:reset(),

    %% failed and crashing deploys clean up and report the error
    lists:foreach(
      fun(Mode) ->
          application:set_env(?APP, test_deploy_mode, Mode),
          nerlnetInitiator ! {jsonAddress, {a, b}},
          receive {deployed, _} -> ok after 5000 -> erlang:error(no_deploy) end,
          wait_state(waiting_init),
          ?assertEqual([], nerlnetEntitiesSup:which_entities()),
          ?assertNot(listener_alive(?ENTITY_LISTENER)),
          {200, Status} = get_json(Port, "/status"),
          ?assertMatch(#{<<"state">> := <<"waiting_init">>, <<"lastError">> := _,
                         <<"session">> := #{<<"state">> := <<"no_session">>,
                                            <<"last">> := #{<<"end_reason">> := <<"deploy_failed">>}}}, Status)
      end, [fail, crash]),
    application:set_env(?APP, test_deploy_mode, ok),

    %% initiator killed while running: the restarted one cleans the stale deployment
    nerlnetInitiator ! {jsonAddress, {a, b}},
    receive {deployed, _} -> ok after 5000 -> erlang:error(no_deploy) end,
    wait_state(running),
    OldInitiator = whereis(nerlnetInitiator),
    exit(OldInitiator, kill),
    NewPort = wait_initiator_port(OldInitiator),
    ?assertMatch({200, #{<<"state">> := <<"waiting_init">>}}, get_json(NewPort, "/status")),
    ?assertEqual([], nerlnetEntitiesSup:which_entities()),
    ?assertNot(listener_alive(?ENTITY_LISTENER)),
    ?assert(is_process_alive(Sup)),

    %% initiator killed in the middle of a deployment: the listeners it already
    %% started are stopped by the restarted initiator (else: port_in_use)
    application:set_env(?APP, test_deploy_mode, killed),
    KilledInitiator = whereis(nerlnetInitiator),
    nerlnetInitiator ! {jsonAddress, {a, b}},
    receive {deployed, _} -> ok after 5000 -> erlang:error(no_deploy) end,
    _ = wait_initiator_port(KilledInitiator),
    ?assertNot(listener_alive(?ENTITY_LISTENER)),
    ?assertEqual([], nerlnetEntitiesSup:which_entities()),
    application:set_env(?APP, test_deploy_mode, ok),
    ?assert(is_process_alive(Sup))
  after
    Ref = monitor(process, Sup),
    exit(Sup, shutdown),
    receive {'DOWN', Ref, process, Sup, _} -> ok after 10000 -> erlang:error(sup_shutdown_timeout) end,
    application:unset_env(?APP, deploy_fun),
    application:unset_env(?APP, test_deploy_mode)
  end,
  %% shutdown stopped the initiator listener
  ?assertNot(listener_alive(nerlnetInitiator)),
  ?assertEqual(down, maps:get(state, nerlnetInitiator:status())).

%%% ------------------------------------------------------------------
%%% Sessions: /sendJsons (headers, DC "nerlnetSession") -> deployed ->
%%% /session/end (id guard, idempotent) -> a next session on the same VM
%%% ------------------------------------------------------------------
-define(MODELS_KEY, {nerlnetInitiatorModels_tests, models}). % fake worker NIF backend

sessions_test_() ->
  {setup, fun nerl_test_runtime:setup/0, fun nerl_test_runtime:cleanup/1,
   fun(_Env) -> {timeout, 60, fun sessions/0} end}.

sessions() ->
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  application:set_env(?APP, deploy_fun, mock_deploy(self())),
  application:set_env(?APP, test_deploy_mode, ok),
  application:set_env(?APP, release_models_modules, [nerlnetInitiatorModels_tests]),
  {ok, Sup} = nerlnetApp_sup:start_link(#{device_ip => "127.0.0.1", port => 0}),
  unlink(Sup),
  try
    Port = wait_initiator_port(),
    ?assertMatch({200, #{<<"state">> := <<"no_session">>, <<"last">> := null}}, get_json(Port, "/session")),
    %% nothing to end: idempotent
    ?assertMatch({200, #{<<"result">> := <<"no_session">>}}, post_json(Port, "/session/end")),
    ?assertMatch({200, #{<<"result">> := <<"no_session">>}}, post_json(Port, "/session/end?id=whatever")),
    ?assertMatch({405, _}, get_json(Port, "/session/end")),

    %% session 1: id and name from the headers of /sendJsons
    {module, _} = code:ensure_loaded(nerlnetInitiatorModels_tests), % only loaded backends are released
    persistent_term:put(?MODELS_KEY, [7, 8]),
    ?assertMatch({200, _}, send_jsons(Port, [{"x-nerl-session-id", "exp-1"}, {"x-nerl-session-name", "First run"}],
                                      <<"{\"nerlnetSession\": {\"id\": \"dc-id\", \"name\": \"from dc\"}}">>)),
    receive {deployed, "127.0.0.1"} -> ok after 5000 -> erlang:error(no_deploy) end,
    wait_state(running),
    {200, Status1} = get_json(Port, "/status"),
    ?assertMatch(#{<<"state">> := <<"running">>,
                   <<"session">> := #{<<"state">> := <<"deployed">>, <<"id">> := <<"exp-1">>,
                                      <<"name">> := <<"First run">>, <<"started_at">> := <<_, _/binary>>,
                                      <<"ended_at">> := null}}, Status1),
    ?assertMatch(#{<<"id">> := <<"exp-1">>, <<"state">> := <<"deployed">>}, nerlnetInitiator:session_summary()),

    %% another session id: refused, nothing is torn down
    ?assertMatch({409, #{<<"error">> := <<"session_mismatch">>, <<"current_id">> := <<"exp-1">>,
                         <<"requested_id">> := <<"exp-0">>}},
                 post_json(Port, "/session/end?id=exp-0")),
    ?assertEqual(running, maps:get(state, nerlnetInitiator:status())),
    ?assert(listener_alive(?ENTITY_LISTENER)),

    %% end it: entities, listeners and native models are gone, the VM and port 8484 stay
    {200, Ended} = post_json(Port, "/session/end?id=exp-1"),
    ?assertMatch(#{<<"result">> := <<"ended">>,
                   <<"session">> := #{<<"state">> := <<"no_session">>,
                                      <<"last">> := #{<<"id">> := <<"exp-1">>, <<"name">> := <<"First run">>,
                                                      <<"end_reason">> := <<"session_end">>,
                                                      <<"ended_at">> := <<_, _/binary>>}}}, Ended),
    ?assertEqual(waiting_init, maps:get(state, nerlnetInitiator:status())),
    ?assertEqual([], nerlnetEntitiesSup:which_entities()),
    ?assertNot(listener_alive(?ENTITY_LISTENER)),
    ?assertEqual([], persistent_term:get(?MODELS_KEY)),
    ?assertEqual(Port, ranch:get_port(nerlnetInitiator)),
    ?assertMatch({200, #{<<"result">> := <<"no_session">>}}, post_json(Port, "/session/end?id=exp-1")),

    %% session 2 on the same VM: no headers -> id/name from the DC file ("nerlnetSession")
    ?assertMatch({200, _}, send_jsons(Port, [], <<"{\"nerlnetSession\": {\"id\": \"dc-id\", \"name\": \"from dc\"}}">>)),
    receive {deployed, _} -> ok after 5000 -> erlang:error(no_second_deploy) end,
    wait_state(running),
    ?assertMatch({200, #{<<"state">> := <<"deployed">>, <<"id">> := <<"dc-id">>, <<"name">> := <<"from dc">>,
                         <<"last">> := #{<<"id">> := <<"exp-1">>}}}, get_json(Port, "/session")),
    ?assertEqual(1, length(nerlnetEntitiesSup:which_entities())),

    %% session 3 replaces it (redeploy); no metadata at all -> generated id; bad header values are ignored
    ?assertMatch({200, _}, send_jsons(Port, [{"x-nerl-session-id", "bad id!"}], <<"{}">>)),
    receive {deployed, _} -> ok after 5000 -> erlang:error(no_third_deploy) end,
    wait_state(running),
    {200, S3} = get_json(Port, "/session"),
    ?assertMatch(#{<<"state">> := <<"deployed">>, <<"id">> := <<"s-", _/binary>>, <<"name">> := null,
                   <<"last">> := #{<<"id">> := <<"dc-id">>, <<"end_reason">> := <<"redeploy">>}}, S3),

    %% /reset ends the session as well
    ?assertMatch({200, _}, post(Port, "/reset")),
    ?assertMatch({200, #{<<"state">> := <<"no_session">>, <<"last">> := #{<<"end_reason">> := <<"reset">>}}},
                 get_json(Port, "/session"))
  after
    Ref = monitor(process, Sup),
    exit(Sup, shutdown),
    receive {'DOWN', Ref, process, Sup, _} -> ok after 10000 -> erlang:error(sup_shutdown_timeout) end,
    persistent_term:erase(?MODELS_KEY),
    application:unset_env(?APP, deploy_fun),
    application:unset_env(?APP, test_deploy_mode),
    application:unset_env(?APP, release_models_modules)
  end.

session_meta_test_() ->
  [?_assertEqual(#{id => <<"a.b_c:1-2">>, name => <<"Run 7">>}, nerlnetInitiator:session_meta(<<"a.b_c:1-2">>, <<"Run 7">>)),
   ?_assertEqual(#{}, nerlnetInitiator:session_meta(<<"has space">>, undefined)),
   ?_assertEqual(#{}, nerlnetInitiator:session_meta(binary:copy(<<"a">>, 65), <<"  ">>)),
   ?_assertEqual(#{name => <<"tab and bell">>}, nerlnetInitiator:session_meta(undefined, <<"tab", 9, " and bell", 7>>)),
   ?_assertEqual(#{}, nerlnetInitiator:session_meta(undefined, <<255, 254>>)), % not UTF-8
   ?_assertEqual(96, string:length(maps:get(name, nerlnetInitiator:session_meta(undefined, binary:copy(<<"é"/utf8>>, 200)))))].

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
wait_initiator_port() -> wait_initiator_port(undefined).

wait_initiator_port(OldPid) -> wait_initiator_port(OldPid, 100).
wait_initiator_port(_OldPid, 0) -> erlang:error(initiator_not_listening);
wait_initiator_port(OldPid, N) ->
  Pid = whereis(nerlnetInitiator),
  case Pid =/= undefined andalso Pid =/= OldPid andalso catch ranch:get_port(nerlnetInitiator) of
    Port when is_integer(Port) -> Port;
    _ -> timer:sleep(50), wait_initiator_port(OldPid, N - 1)
  end.

wait_state(State) -> wait_state(State, 100).
wait_state(State, 0) -> erlang:error({state_not_reached, State, nerlnetInitiator:status()});
wait_state(State, N) ->
  case maps:get(state, nerlnetInitiator:status()) of
    State -> ok;
    _ -> timer:sleep(50), wait_state(State, N - 1)
  end.

listener_alive(Name) ->
  is_integer(catch ranch:get_port(Name)).

url(Port, Path) -> "http://127.0.0.1:" ++ integer_to_list(Port) ++ Path.

get_json(Port, Path) ->
  {ok, {{_, Code, _}, _Headers, Body}} = httpc:request(get, {url(Port, Path), []}, [{timeout, 5000}], [{body_format, binary}]),
  {Code, jsx:decode(Body)}.

post(Port, Path) ->
  {ok, {{_, Code, _}, _Headers, Body}} =
    httpc:request(post, {url(Port, Path), [], "text/plain", <<>>}, [{timeout, 10000}], [{body_format, binary}]),
  {Code, Body}.

post_json(Port, Path) ->
  {Code, Body} = post(Port, Path),
  {Code, jsx:decode(Body)}.

%% POST /sendJsons like the apiServer: multipart dc/conn files (+ session headers)
send_jsons(Port, Headers, DC) ->
  Boundary = "----NerlnetTestBoundary",
  Part = fun(Field, Content) ->
             ["--", Boundary, "\r\n",
              "Content-Disposition: form-data; name=\"", Field, "\"; filename=\"", filename:basename(Field), "\"\r\n",
              "Content-Type: application/json\r\n\r\n", Content, "\r\n"]
         end,
  Body = iolist_to_binary([Part("jsons/dc.json", DC), Part("jsons/conn.json", <<"{}">>), "--", Boundary, "--\r\n"]),
  {ok, {{_, Code, _}, _, Reply}} =
    httpc:request(post, {url(Port, "/sendJsons"), Headers, "multipart/form-data; boundary=" ++ Boundary, Body},
                  [{timeout, 10000}], [{body_format, binary}]),
  {Code, Reply}.
