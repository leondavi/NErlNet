%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Nerlnet device initiator.
%%%
%%% Owns the initiator HTTP listener (port 8484) and the deployment lifecycle
%%% of this device:
%%%
%%%   waiting_init --/sendJsons--> deploying --ok--> running
%%%        ^                           |error            |  /reset or new /sendJsons
%%%        +---------------------------+<----resetting---+
%%%
%%% Routes on 8484:
%%%   POST /sendJsons       multipart dc/conn JSONs (+ model files) -> deploy
%%%                         (a new session; headers x-nerl-session-id / -name).
%%%                         One upload at a time (409 otherwise), received into
%%%                         <runtime>/upload/ and installed by this process
%%%                         ({jsonUpload, Dir, Meta}) only once complete
%%%   POST /isNerlnetDevice discovery reply "nerlnet_available#host_name#IP"
%%%   POST /reset           tear the deployment down, back to waiting_init
%%%   POST /session/end     end the session (?id=<session> guards a newer one)
%%%   GET  /session         the session object
%%%   GET  /status          {"state", "version", "session", host fields of
%%%                         nerlDiscovery:host_info/0}
%%%
%%% Sessions (docs/Discovery.md, "Sessions"): every deployment is a session
%%% with an id (header x-nerl-session-id, else "nerlnetSession" of the DC
%%% file, else generated) and an optional name. Session states:
%%%   no_session --/sendJsons--> deploying --ok--> deployed
%%%        ^                         |error            | /session/end, /reset,
%%%        +-------------------------+<----------------+ new /sendJsons
%%% The VM and the initiator listener stay up between sessions; the ended
%%% session is kept as "last" (id, name, started_at, ended_at, end_reason).
%%% /session/end and /reset share the teardown of a redeploy; /session/end
%%% also purges the staged model files, checks the session id and is
%%% idempotent (no session -> "no_session").
%%%
%%% The deployment runs inside this process, so the nerlnet_data ETS table and
%%% the communication digraph created by jsonParser are owned here; /status
%%% is served from a protected status table and stays responsive while a
%%% deployment is in progress. Entities run under nerlnetEntitiesSup.
%%%
%%% The deploy function is nerlnetDeploy:deploy/1 unless overridden by the
%%% deploy_fun option or the nerlnetApp env {deploy_fun, F} (tests).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlnetInitiator).
-author("David Leon").

-behaviour(gen_server).

-include("nerl_tools.hrl").
-include("nerlnetApp.hrl").

-export([start_link/1, reset/0, status/0, status_json/0, device_ip/0]).
-export([end_session/1, session_info/0, session_json/0, session_summary/0, deployment_info/0, http_port/0]).
-export([session_meta/2, dc_session_meta/1]). % nerlSessionHandler, tests
-export([init/1, handle_continue/2, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).
-export([release_native_models/1]). %% unit tests: test/nerlnetInitiatorModels_tests.erl

-record(state, {device_ip, port, deploy_fun, listeners = [] :: [atom()],
                pending_meta = #{} :: map(), % session id/name of the next /sendJsons
                monitors = #{} :: #{reference() => term()}}). % entities of the deployment -> child id

-define(SESSION_ID_MAX, 64).
-define(SESSION_NAME_MAX_CHARS, 96).
-define(DC_SESSION_KEY, <<"nerlnetSession">>).
-define(DC_MAX_BYTES, 16 * 1024 * 1024).
-define(NO_SESSION, #{state => no_session}).
-define(MAX_ENTITY_FAILURES, 32).

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------

%% Opts: device_ip (default nerl_tools:device_ip/0), port (default 8484),
%% deploy_fun (default app env deploy_fun, else nerlnetDeploy:deploy/1).
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) when is_map(Opts) ->
  gen_server:start_link({local, ?MODULE}, ?MODULE, Opts, []).

%% @doc Stops the cowboy listeners and entities of the current deployment,
%% drops nerlnet_data and returns to waiting_init.
-spec reset() -> ok | {error, term()}.
reset() ->
  try gen_server:call(?MODULE, reset, ?INITIATOR_RESET_TIMEOUT_MS)
  catch exit:{timeout, _} -> {error, timeout};
        exit:{noproc, _} -> {error, not_running}
  end.

%% @doc Lifecycle state, served without blocking on a running deployment.
-spec status() -> #{state := atom(), version := string(), last_error => term()}.
status() ->
  Base = #{state => status_value(phase, down), version => ?NERLNET_APP_VERSION},
  case status_value(last_error, undefined) of
    undefined -> Base;
    Error -> Base#{last_error => Error}
  end.

%% @doc status/0 as the JSON body of GET /status.
-spec status_json() -> binary().
status_json() ->
  Status = status(),
  Json0 = #{<<"state">> => atom_to_binary(maps:get(state, Status)),
            <<"version">> => list_to_binary(maps:get(version, Status))},
  Json1 = case maps:find(last_error, Status) of
            {ok, Error} -> Json0#{<<"lastError">> => nerlDcValidate:format_error(Error)}; % one line, no stack
            error -> Json0
          end,
  %% health of the running deployment: entities that stopped (crashed) since it started
  Failures = status_value(entity_failures, []),
  Json2 = Json1#{<<"health">> => case {maps:get(state, Status), Failures} of
                                   {running, []} -> <<"ok">>;
                                   {running, _} -> <<"degraded">>;
                                   _ -> null
                                 end,
                 <<"entityFailures">> => lists:reverse(Failures),
                 %% clocks of this device when the reply was made: with the time of the request and
                 %% of the reply a client estimates the offset of this device (timestamps of results)
                 <<"clock">> => #{<<"system_time_us">> => erlang:system_time(microsecond),
                                  <<"os_time_us">> => os:system_time(microsecond),
                                  <<"time_warp">> => atom_to_binary(erlang:system_info(time_warp_mode))}},
  %% the fields of a discovery reply (nerlDiscovery), the legacy keys win
  Host = try nerlDiscovery:host_info() catch _:_ -> #{} end,
  jsx:encode(maps:merge(Host, Json2#{<<"session">> => session_json()})).

-spec device_ip() -> string() | atom().
device_ip() -> status_value(device_ip, undefined).

%% @doc Port of the initiator listener (the configured one until it listens).
-spec http_port() -> inet:port_number().
http_port() -> status_value(http_port, ?NERLNET_INIT_PORT).

%% @doc Ends the current session: the teardown of a redeploy (entities,
%% listeners, transport, nerlnet_data, native models) plus the staged model
%% files; the VM and the initiator stay up (waiting_init). ExpectedId =
%% undefined ends any session; a binary id ends only that session.
-spec end_session(binary() | undefined) ->
        {ok, ended | no_session, map()} | {error, {session_mismatch, binary()} | timeout | not_running}.
end_session(ExpectedId) ->
  try gen_server:call(?MODULE, {session_end, ExpectedId}, ?INITIATOR_RESET_TIMEOUT_MS)
  catch exit:{timeout, _} -> {error, timeout};
        exit:{noproc, _} -> {error, not_running}
  end.

%% @doc The session map (atom keys): state no_session | deploying | deployed,
%% id, name, started_at, ended_at and last (the previous session).
-spec session_info() -> map().
session_info() -> status_value(session, ?NO_SESSION).

%% @doc session_info/0 with binary keys (GET /session, /status "session").
-spec session_json() -> map().
session_json() -> session_to_json(session_info()).

%% @doc id, state and name of the session (discovery replies).
-spec session_summary() -> map().
session_summary() ->
  maps:with([<<"id">>, <<"state">>, <<"name">>, <<"started_at">>], session_json()).

%% @doc device name and entities of this device in the running deployment
%% (#{} when nothing is deployed), binary keys.
-spec deployment_info() -> map().
deployment_info() -> status_value(deployment, #{}).

%% @doc Session metadata of a /sendJsons request from its headers
%% x-nerl-session-id ([A-Za-z0-9._:-], up to 64) and x-nerl-session-name
%% (printable text, cut to 96 characters); invalid values are left out.
-spec session_meta(binary() | undefined, binary() | undefined) -> map().
session_meta(Id, Name) ->
  M0 = case valid_session_id(Id) of
         true -> #{id => Id};
         false -> #{}
       end,
  case clean_session_name(Name) of
    undefined -> M0;
    Clean -> M0#{name => Clean}
  end.

%% @doc Session metadata of the "nerlnetSession" object of a DC file
%% ({"id": .., "name": ..}, written by the apiServer; the main server
%% forwards the DC file as is, so every device of a cluster gets the same id).
-spec dc_session_meta(file:filename_all()) -> map().
dc_session_meta(DCFile) ->
  try
    Size = filelib:file_size(DCFile),
    true = Size > 0 andalso Size =< ?DC_MAX_BYTES,
    {ok, Bin} = file:read_file(DCFile),
    #{?DC_SESSION_KEY := Session} = jsx:decode(Bin, [return_maps]),
    true = is_map(Session),
    session_meta(maps:get(<<"id">>, Session, undefined), maps:get(<<"name">>, Session, undefined))
  catch _:_ -> #{}
  end.

%%% ------------------------------------------------------------------
%%% gen_server callbacks
%%% ------------------------------------------------------------------
init(Opts) ->
  process_flag(trap_exit, true), % terminate/2 tears the deployment down on shutdown
  ?INITIATOR_STATUS_TAB = ets:new(?INITIATOR_STATUS_TAB, [named_table, protected, set, {read_concurrency, true}]),
  DeviceIP = case maps:find(device_ip, Opts) of
               {ok, IP} -> IP;
               error ->
                 case nerl_tools:device_ip() of
                   {ok, IP, _Source} -> IP;
                   {error, Reason} -> exit({device_ip_unknown, Reason}) % logged by device_ip/0
                 end
             end,
  DeployFun = case maps:find(deploy_fun, Opts) of
                {ok, F} -> F;
                error -> application:get_env(?NERLNET_APP_NAME, ?ENV_DEPLOY_FUN, fun nerlnetDeploy:deploy/1)
              end,
  State = #state{device_ip = DeviceIP,
                 port = maps:get(port, Opts, ?NERLNET_INIT_PORT),
                 deploy_fun = DeployFun},
  ets:insert(?INITIATOR_STATUS_TAB, [{device_ip, DeviceIP}, {http_port, State#state.port}, {session, ?NO_SESSION}]),
  %% A previous initiator instance that was killed could not clean up
  cleanup_stale_deployment(),
  catch jsonHandler:cleanup_upload_stage(), % uploads of a node that stopped while receiving them
  set_phase(?STATE_WAITING_INIT),
  {ok, State, {continue, open_listener}}.

handle_continue(open_listener, State = #state{device_ip = DeviceIP, port = Port}) ->
  Self = self(),
  Dispatch = cowboy_router:compile([
    {'_', [
      {"/sendJsons", nerlSessionHandler, [send_jsons, Self]}, % session headers, then jsonHandler stores the JSONs
      {"/isNerlnetDevice", iotHandler, [isNerlnetDevice, Self]},
      {"/reset", iotHandler, [reset, Self]},
      {"/status", iotHandler, [status, Self]},
      {"/session/end", nerlSessionHandler, [session_end, Self]},
      {"/session", nerlSessionHandler, [session, Self]},
      {"/[...]", noMatchingRouteHandler, [?INITIATOR_LISTENER]}
    ]}
  ]),
  case cowboy:start_clear(?INITIATOR_LISTENER, [{port, Port}], #{env => #{dispatch => Dispatch}}) of
    {ok, _ListenerPid} ->
      ets:insert(?INITIATOR_STATUS_TAB, {http_port, ranch:get_port(?INITIATOR_LISTENER)}),
      nerlnetApp_app:start_log(initiator_listener_ready, {DeviceIP, Port}),
      nerlnetApp_app:start_log(initiator_ready, ok),
      ?LOG_INFO("Initiator listening on port ~p, waiting for init JSONs", [Port]),
      {noreply, State};
    {error, Reason} ->
      nerlnetApp_app:start_log(initiator_listener_failed, {Port, Reason}),
      ?LOG_ERROR("Initiator failed to listen on port ~p: ~p", [Port, Reason]),
      {stop, {initiator_listener_failed, Port, Reason}, State}
  end.

handle_call(reset, _From, State) ->
  {reply, ok, do_reset(State, reset)};
handle_call({session_end, ExpectedId}, _From, State) ->
  Session = session_info(),
  Active = active_session(Session),
  CurrentId = maps:get(id, Session, undefined),
  if
    not Active ->
      {reply, {ok, no_session, session_json()}, State};
    ExpectedId =/= undefined, ExpectedId =/= CurrentId ->
      {reply, {error, {session_mismatch, CurrentId}}, State};
    true ->
      NewState = do_reset(State, session_end),
      jsonHandler:cleanup_model_staging(), % the next session uploads its own models
      erlang:garbage_collect(),
      {reply, {ok, ended, session_json()}, NewState}
  end;
handle_call(status, _From, State) ->
  {reply, status(), State};
handle_call(Request, _From, State) ->
  ?LOG_WARNING("Initiator got unknown call: ~p", [Request]),
  {reply, {error, unknown_request}, State}.

handle_cast(Msg, State) ->
  ?LOG_WARNING("Initiator got unknown cast: ~p", [Msg]),
  {noreply, State}.

%% Sent by nerlSessionHandler before jsonHandler reads a /sendJsons request
%% (same process, so it arrives before the jsonAddress of that request)
handle_info({session_meta, Meta}, State) when is_map(Meta) ->
  {noreply, State#state{pending_meta = Meta}};
%% Sent by jsonHandler once an upload is complete: it is installed (it
%% replaces the files of the previous session) and deployed with the session
%% headers of its request (Meta)
handle_info({jsonUpload, StageDir, Meta}, State) when is_map(Meta) ->
  nerlnetApp_app:start_log(init_received, upload),
  ReadyState = case current_phase() of
                 ?STATE_RUNNING ->
                   ?LOG_NOTICE("New init JSONs while running - redeploying", []),
                   do_reset(State, redeploy);
                 _ -> State
               end,
  case jsonHandler:install_upload(StageDir) of
    ok ->
      begin_session(Meta),
      {noreply, deploy(ReadyState#state{pending_meta = #{}})};
    {error, Why} ->
      begin_session(Meta),
      {noreply, deploy_failed(ReadyState#state{pending_meta = #{}}, Why)}
  end;
%% Older form (tests): the JSONs are already in the jsons dir
handle_info({jsonAddress, {ArchPath, ConnPath}}, State) ->
  nerlnetApp_app:start_log(init_received, {ArchPath, ConnPath}),
  ?LOG_INFO("Init payload received (DC: ~p, communication map: ~p)", [ArchPath, ConnPath]),
  ReadyState = case current_phase() of
                 ?STATE_RUNNING ->
                   ?LOG_NOTICE("New init JSONs while running - redeploying", []),
                   do_reset(State, redeploy);
                 _ -> State
               end,
  Meta = ReadyState#state.pending_meta,
  begin_session(Meta),
  {noreply, deploy(ReadyState#state{pending_meta = #{}})};
%% an entity of the running deployment stopped: GET /status health "degraded"
handle_info({'DOWN', Ref, process, _Pid, Reason}, State = #state{monitors = Monitors}) when is_map_key(Ref, Monitors) ->
  Entity = maps:get(Ref, Monitors),
  case Reason of
    normal -> ok;
    shutdown -> ok;
    {shutdown, _} -> ok;
    _ ->
      ?LOG_ERROR("Entity ~ts stopped: ~0P (the deployment keeps running without it)", [entity_name(Entity), Reason, 20]),
      nerlnetApp_app:start_log({entity_down, Entity}, Reason),
      record_failure(entity_name(Entity), iolist_to_binary(io_lib:format("~0P", [nerlDcValidate:without_paths(Reason), 8])))
  end,
  {noreply, State#state{monitors = maps:remove(Ref, Monitors)}};
handle_info({'EXIT', _Pid, _Reason}, State) ->
  {noreply, State}; % trap_exit side effect: unlinked helpers and cowboy are not our concern
handle_info(Msg, State) ->
  ?LOG_WARNING(?LOG_HEADER ++ "Got bad message: ~p", [Msg]),
  {noreply, State}.

terminate(_Reason, State) ->
  _ = teardown(State),
  _ = cowboy:stop_listener(?INITIATOR_LISTENER),
  _ = persistent_term:erase(?DEPLOYED_LISTENERS_KEY),
  ok.

%%% ------------------------------------------------------------------
%%% Internal
%%% ------------------------------------------------------------------
deploy(State = #state{device_ip = DeviceIP, deploy_fun = DeployFun}) ->
  set_phase(?STATE_DEPLOYING),
  nerlnetApp_app:start_log(deploy_start, DeviceIP),
  Result = try DeployFun(DeviceIP)
           catch Class:Exception:Stack -> {error, {Class, Exception, Stack}}
           end,
  case Result of
    {ok, Listeners} when is_list(Listeners) ->
      persistent_term:put(?DEPLOYED_LISTENERS_KEY, Listeners),
      ets:delete(?INITIATOR_STATUS_TAB, last_error),
      ets:insert(?INITIATOR_STATUS_TAB, {deployment, read_deployment(DeviceIP)}),
      set_session_state(deployed),
      set_phase(?STATE_RUNNING),
      Monitors = monitor_entities(),
      stopped_while_deploying(Listeners),
      nerlnetApp_app:start_log(parsing_done, ok),
      nerlnetApp_app:start_log(deploy_done, Listeners),
      ?LOG_INFO("Deployment is running (listeners: ~p)", [Listeners]),
      %% the deployment ran here: the JSONs, their decoded maps and (main server device) the
      %% multipart body with every torch model are garbage, but this process idles for the whole
      %% experiment, so without a full sweep they would stay referenced until the next session
      erlang:garbage_collect(),
      State#state{listeners = Listeners, monitors = Monitors};
    Failure ->
      Reason = case Failure of
                 {error, R} -> R;
                 Other -> {bad_deploy_return, Other}
               end,
      deploy_failed(State, Reason)
  end.

deploy_failed(State, Reason) ->
  nerlnetApp_app:start_log(deploy_failed, Reason),
  ?LOG_ERROR("Deployment failed: ~ts~nDetail: ~P", [nerlDcValidate:format_error(Reason), Reason, 60]),
  CleanState = teardown(State#state{listeners = []}),
  close_session(deploy_failed),
  ets:insert(?INITIATOR_STATUS_TAB, {last_error, Reason}),
  set_phase(?STATE_WAITING_INIT),
  CleanState.

%% an entity of the deployment (one listener each, named after it) that
%% stopped before monitor_entities/0 watched it: temporary children leave
%% the supervisor when they stop, so it is found by its absence
stopped_while_deploying(Listeners) ->
  Alive = [Name || {{_Module, Name}, Pid} <- nerlnetEntitiesSup:which_entities(), is_pid(Pid)],
  [begin
     ?LOG_ERROR("Entity ~ts stopped during the deployment", [entity_name(L)]),
     record_failure(entity_name(L), <<"stopped during the deployment">>)
   end || L <- Listeners, is_atom(L), not lists:member(L, Alive)],
  ok.

record_failure(Entity, ReasonText) ->
  Failure = #{<<"entity">> => Entity, <<"reason">> => ReasonText, <<"at">> => now_rfc3339()},
  Failures = status_value(entity_failures, []),
  ets:insert(?INITIATOR_STATUS_TAB, {entity_failures, lists:sublist([Failure | Failures], ?MAX_ENTITY_FAILURES)}).

%% EndReason (reset | session_end | redeploy) is recorded in the last session
do_reset(State, EndReason) ->
  set_phase(?STATE_RESETTING),
  nerlnetApp_app:start_log(reset, {start, EndReason}),
  CleanState = teardown(State),
  close_session(EndReason),
  ets:delete(?INITIATOR_STATUS_TAB, last_error),
  set_phase(?STATE_WAITING_INIT),
  nerlnetApp_app:start_log(reset, done),
  ?LOG_NOTICE("Deployment reset - waiting for init JSONs", []),
  erlang:garbage_collect(), % what the torn down deployment left on this (now idle) heap
  CleanState.

%% Order matters: entities, then their link senders, then the HTTP entry points, then the shared data.
%% Stopping the entities first ends the traffic (a source keeps casting until it stops). The link
%% senders hold keep-alive connections to the entity listeners of this device: once they are gone
%% the peers have closed those connections, so a listener stops at once. A listener stopped while
%% its peers are connected waits for each connection to linger (cowboy linger_timeout, 1 s) and
%% ranch stops listeners one at a time: one second per listener, with the entities still sending
%% to the listeners already closed. Requests that arrive in between fail like requests to a stopped
%% device. The listener names are read before nerlnet_data is cleaned up.
teardown(State = #state{listeners = Listeners, monitors = Monitors}) ->
  [erlang:demonitor(Ref, [flush]) || Ref <- maps:keys(Monitors)],
  catch ets:delete(?INITIATOR_STATUS_TAB, entity_failures),
  Recorded = persistent_term:get(?DEPLOYED_LISTENERS_KEY, []),
  AllListeners = lists:usort(Listeners ++ Recorded ++ safe_device_listeners()) -- [?INITIATOR_LISTENER],
  nerlnetEntitiesSup:stop_all(),
  release_native_models(application:get_env(?NERLNET_APP_NAME, release_models_modules, ?WORKER_NIF_MODULES)), % env: tests
  reset_transport(),
  lists:foreach(fun stop_listener/1, AllListeners),
  nerlnetDeploy:cleanup_data(),
  _ = persistent_term:erase(?DEPLOYED_LISTENERS_KEY),
  catch ets:delete(?INITIATOR_STATUS_TAB, deployment),
  State#state{listeners = [], monitors = #{}}.

monitor_entities() ->
  maps:from_list([{erlang:monitor(process, Pid), Id} || {Id, Pid} <- nerlnetEntitiesSup:which_entities(), is_pid(Pid)]).

entity_name({_Module, Name}) -> to_bin(Name);
entity_name(Name) -> to_bin(Name).

cleanup_stale_deployment() ->
  Recorded = persistent_term:get(?DEPLOYED_LISTENERS_KEY, []),
  lists:foreach(fun stop_listener/1, [?INITIATOR_LISTENER | Recorded]),
  nerlnetEntitiesSup:stop_all(),
  reset_transport(),
  _ = persistent_term:erase(?DEPLOYED_LISTENERS_KEY).

%% The workers of the torn down deployment are killed with their clients and never
%% remove their native models: free every model of the loaded worker NIFs, so the
%% next experiment on this device does not run next to the old models (memory,
%% accelerator memory). Modules that are not loaded are skipped (no NIF load here).
-spec release_native_models([module()]) -> ok.
release_native_models(Modules) ->
  lists:foreach(fun(Mod) ->
                    case code:is_loaded(Mod) of
                      false -> ok;
                      _ ->
                        case catch Mod:get_active_models_ids_list() of
                          Ids when is_list(Ids) ->
                            [catch Mod:remove_nerlworker_nif(Id) || Id <- Ids],
                            Ids =/= [] andalso ?LOG_INFO("Released ~p native model(s) of ~p", [length(Ids), Mod]);
                          _ -> ok
                        end
                    end
                end, Modules).

%% The link senders of the torn down deployment would keep delivering their
%% queued messages to the peers of the old experiment (possibly entities of a
%% new deployment on another device) and the local registry would keep the
%% pids of the stopped entities: stop them with the deployment.
reset_transport() ->
  case catch nerlTransport:reset() of
    ok -> ok;
    Other -> ?LOG_WARNING("Transport reset failed: ~p", [Other])
  end.

%% Listener names derived from nerlnet_data cover a deployment that failed half way
safe_device_listeners() ->
  try nerlnetDeploy:device_listeners()
  catch _:_ -> []
  end.

stop_listener(Name) ->
  case catch cowboy:stop_listener(Name) of
    ok -> nerlnetApp_app:start_log({listener_stopped, Name}, ok);
    _ -> ok % not started
  end.

%%% Sessions ----------------------------------------------------------

%% header metadata first, then the DC file, else a generated id
begin_session(Meta) ->
  DCMeta = safe_dc_session_meta(),
  Id = case Meta of
         #{id := HeaderId} -> HeaderId;
         _ -> maps:get(id, DCMeta, new_session_id())
       end,
  Name = maps:get(name, Meta, maps:get(name, DCMeta, null)),
  Last = maps:get(last, session_info(), null),
  Session = #{state => deploying, id => Id, name => Name, started_at => now_rfc3339(),
              ended_at => null, last => Last},
  ets:insert(?INITIATOR_STATUS_TAB, {session, Session}),
  nerlnetApp_app:start_log(session_begin, {Id, Name}),
  ?LOG_INFO("Session ~s started~s", [Id, case Name of null -> ""; _ -> [" (", Name, ")"] end]).

set_session_state(SessionState) ->
  ets:insert(?INITIATOR_STATUS_TAB, {session, (session_info())#{state => SessionState}}).

%% the active session (if any) becomes "last"; no_session from here on
close_session(EndReason) ->
  Session = session_info(),
  case active_session(Session) of
    false -> ok;
    true ->
      Last = (maps:with([id, name, started_at], Session))#{ended_at => now_rfc3339(), end_reason => EndReason},
      ets:insert(?INITIATOR_STATUS_TAB, {session, #{state => no_session, last => Last}}),
      nerlnetApp_app:start_log(session_end, {maps:get(id, Session), EndReason}),
      ?LOG_INFO("Session ~s ended (~p)", [maps:get(id, Session), EndReason])
  end.

active_session(#{state := SessionState}) -> SessionState =/= no_session;
active_session(_) -> false.

session_to_json(Session) ->
  Fields = [state, id, name, started_at, ended_at],
  Base = maps:from_list([{atom_to_binary(K), json_value(maps:get(K, Session, null))} || K <- Fields]),
  case maps:get(last, Session, null) of
    Last when is_map(Last) ->
      Base#{<<"last">> => maps:from_list([{atom_to_binary(K), json_value(V)} || {K, V} <- maps:to_list(Last)])};
    _ -> Base#{<<"last">> => null}
  end.

json_value(null) -> null;
json_value(V) when is_atom(V) -> atom_to_binary(V);
json_value(V) -> V.

safe_dc_session_meta() ->
  try
    {DCFile, _} = nerlnetDeploy:local_json_files(),
    dc_session_meta(DCFile)
  catch _:_ -> #{}
  end.

valid_session_id(Id) when is_binary(Id), byte_size(Id) >= 1, byte_size(Id) =< ?SESSION_ID_MAX ->
  lists:all(fun(C) -> (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
                      (C >= $0 andalso C =< $9) orelse lists:member(C, "._:-") end, binary_to_list(Id));
valid_session_id(_) -> false.

clean_session_name(Name) when is_binary(Name) ->
  case unicode:characters_to_list(Name) of
    Chars when is_list(Chars) ->
      Printable = [C || C <- Chars, C >= 32, C =/= 127, not (C >= 16#80 andalso C < 16#a0)],
      case string:trim(lists:sublist(Printable, ?SESSION_NAME_MAX_CHARS)) of
        [] -> undefined;
        Clean -> unicode:characters_to_binary(Clean)
      end;
    _ -> undefined % not UTF-8
  end;
clean_session_name(_) -> undefined.

new_session_id() ->
  Hex = binary:encode_hex(rand:bytes(8), lowercase),
  <<"s-", Hex/binary>>.

now_rfc3339() ->
  list_to_binary(calendar:system_time_to_rfc3339(erlang:system_time(second), [{offset, "Z"}])).

%% this device in nerlnet_data (protected ETS of this process), for discovery
read_deployment(DeviceIP) ->
  try
    Devices = ets:lookup_element(?NERLNET_DATA_ETS, ipv4_to_devices, ?DATA_IDX),
    DevicesMap = ets:lookup_element(?NERLNET_DATA_ETS, devices_map, ?DATA_IDX),
    DeviceName = maps:get(DeviceIP, Devices),
    {_IP, Entities} = maps:get(DeviceName, DevicesMap),
    #{<<"device">> => to_bin(DeviceName), <<"entities">> => [to_bin(E) || E <- Entities]}
  catch _:_ -> #{}
  end.

to_bin(A) when is_atom(A) -> atom_to_binary(A);
to_bin(L) when is_list(L) -> unicode:characters_to_binary(L);
to_bin(B) when is_binary(B) -> B.

set_phase(Phase) ->
  ets:insert(?INITIATOR_STATUS_TAB, {phase, Phase}).

current_phase() -> status_value(phase, down).

status_value(Key, Default) ->
  try ets:lookup(?INITIATOR_STATUS_TAB, Key) of
    [{Key, Value}] -> Value;
    [] -> Default
  catch error:badarg -> Default % initiator not running
  end.
