%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc The main server device watches the deployment of the other devices:
%%% a device whose deployment of the session failed is reported to the main
%%% server at once (device_deploy_failed -> main_server_error to the
%%% apiServer); a device that runs the session, or one of an older session,
%%% is not reported.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlDeployWatch_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([init/2]).

%% cowboy stub of the GET /status of another device: the JSON in the app env
init(Req, State) ->
  {ok, cowboy_req:reply(200, #{<<"content-type">> => <<"application/json">>},
                        jsx:encode(application:get_env(nerlnetApp, watch_test_status, #{})), Req), State}.

watch_test_() ->
  {setup,
   fun() ->
       logger:set_primary_config(level, emergency),
       {ok, _} = application:ensure_all_started(cowboy),
       {ok, _} = application:ensure_all_started(inets),
       {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', [{"/status", ?MODULE, []}]}])}}),
       application:set_env(nerlnetApp, remote_init_port, ranch:get_port(?MODULE)),
       Tab = ets:new(nerlnet_initiator_status, [named_table, public, set]),
       ets:insert(Tab, {session, #{state => deployed, id => <<"s-1">>}}),
       Tab
   end,
   fun(Tab) ->
       ets:delete(Tab),
       cowboy:stop_listener(?MODULE),
       application:unset_env(nerlnetApp, remote_init_port),
       application:unset_env(nerlnetApp, watch_test_status),
       logger:set_primary_config(level, notice)
   end,
   fun(_) ->
       {timeout, 30, fun() ->
           register(mainGenserver, self()), % the reports are casts to the main server
           %% failed deployment of this session: reported with the device and its lastError
           application:set_env(nerlnetApp, watch_test_status,
                               #{<<"state">> => <<"waiting_init">>, <<"lastError">> => <<"port 8083 of entity c2 is in use">>,
                                 <<"session">> => #{<<"state">> => <<"no_session">>,
                                                    <<"last">> => #{<<"id">> => <<"s-1">>, <<"end_reason">> => <<"deploy_failed">>}}}),
           ok = nerlnetDeploy:watch_device(pc2, "127.0.0.1", <<"s-1">>),
           receive {'$gen_cast', {device_deploy_failed, Msg}} ->
             ?assertEqual(<<"device pc2 (127.0.0.1): deployment failed: port 8083 of entity c2 is in use">>, Msg)
           after 5000 -> erlang:error(no_report)
           end,
           %% the device runs the session: nothing reported
           application:set_env(nerlnetApp, watch_test_status, #{<<"session">> => #{<<"state">> => <<"deployed">>, <<"id">> => <<"s-1">>}}),
           nerlnetDeploy:watch_device(pc2, "127.0.0.1", <<"s-1">>),
           %% a failure of an older session: not this one, the watch ends with the local session
           application:set_env(nerlnetApp, watch_test_status,
                               #{<<"session">> => #{<<"state">> => <<"no_session">>,
                                                    <<"last">> => #{<<"id">> => <<"s-0">>, <<"end_reason">> => <<"deploy_failed">>}}}),
           spawn(fun() -> timer:sleep(1200), ets:insert(nerlnet_initiator_status, {session, #{state => no_session}}) end),
           nerlnetDeploy:watch_device(pc2, "127.0.0.1", <<"s-1">>),
           %% no session id in the DC file (older apiServer): not watched
           ok = nerlnetDeploy:watch_device(pc2, "127.0.0.1", undefined),
           receive {'$gen_cast', Unexpected} -> erlang:error({unexpected, Unexpected}) after 200 -> ok end,
           unregister(mainGenserver)
       end}
   end}.

%% Background messages of a deployment that outlive its session: the failure
%% of a /sendJsons that ends after the session ended is not reported (it
%% failed the apiServer wait of the next session), and /jsonReceived is not
%% retried into the next session of the main server.
stale_session_test_() ->
  {setup,
   fun() ->
       logger:set_primary_config(level, emergency),
       {ok, _} = application:ensure_all_started(inets),
       {ok, L} = gen_tcp:listen(0, []), {ok, Closed} = inet:port(L), gen_tcp:close(L), % nobody listens there
       application:set_env(nerlnetApp, remote_init_port, Closed),
       Tab = ets:new(nerlnet_initiator_status, [named_table, public, set]),
       {Tab, Closed}
   end,
   fun({Tab, _}) ->
       ets:delete(Tab),
       application:unset_env(nerlnetApp, remote_init_port),
       logger:set_primary_config(level, notice)
   end,
   fun({_Tab, Closed}) ->
       {timeout, 30, fun() ->
           register(mainGenserver, self()),
           Device = {pc2, {"127.0.0.1", []}},
           %% the session ended (s-2 runs now): nothing reported
           ets:insert(nerlnet_initiator_status, {session, #{state => deployed, id => <<"s-2">>}}),
           ok = nerlnetDeploy:send_jsons_to_device(Device, "text/plain", <<>>, <<"s-1">>),
           receive {'$gen_cast', Unexpected} -> erlang:error({unexpected, Unexpected}) after 300 -> ok end,
           %% the session runs: reported
           ets:insert(nerlnet_initiator_status, {session, #{state => deployed, id => <<"s-1">>}}),
           ok = nerlnetDeploy:send_jsons_to_device(Device, "text/plain", <<>>, <<"s-1">>),
           receive {'$gen_cast', {device_deploy_failed, _}} -> ok after 5000 -> erlang:error(no_report) end,
           unregister(mainGenserver),
           %% jsonReceived: one attempt, no retries into session s-2 (retries wait 0.5 s + 1 s)
           ets:insert(nerlnet_initiator_status, {session, #{state => deployed, id => <<"s-2">>}}),
           URL = "http://127.0.0.1:" ++ integer_to_list(Closed) ++ "/jsonReceived",
           T0 = erlang:monotonic_time(millisecond),
           ok = nerlnetDeploy:post_json_received(URL, term_to_binary({pc2, 1}), 1, <<"s-1">>),
           ?assert(erlang:monotonic_time(millisecond) - T0 < 1200)
       end}
   end}.
