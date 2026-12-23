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
%%%   POST /sendJsons       multipart dc/conn JSONs (+ Torch artifacts) -> deploy
%%%   POST /isNerlnetDevice discovery reply "nerlnet_available#host_name#IP"
%%%   POST /reset           tear the deployment down, back to waiting_init
%%%   GET  /status          {"state": "...", "version": "..."}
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
-export([init/1, handle_continue/2, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).
-export([release_native_models/1]). %% unit tests: test/nerlnetInitiatorModels_tests.erl

-record(state, {device_ip, port, deploy_fun, listeners = [] :: [atom()]}).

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
  Json = case maps:find(last_error, Status) of
           {ok, Error} -> Json0#{<<"lastError">> => iolist_to_binary(io_lib:format("~0P", [Error, 30]))};
           error -> Json0
         end,
  jsx:encode(Json).

-spec device_ip() -> string() | atom().
device_ip() -> status_value(device_ip, undefined).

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
  ets:insert(?INITIATOR_STATUS_TAB, {device_ip, DeviceIP}),
  %% A previous initiator instance that was killed could not clean up
  cleanup_stale_deployment(),
  set_phase(?STATE_WAITING_INIT),
  {ok, State, {continue, open_listener}}.

handle_continue(open_listener, State = #state{device_ip = DeviceIP, port = Port}) ->
  Self = self(),
  Dispatch = cowboy_router:compile([
    {'_', [
      {"/sendJsons", jsonHandler, [Self]},                 % ApiServer / main server device sends the JSONs
      {"/isNerlnetDevice", iotHandler, [isNerlnetDevice, Self]},
      {"/reset", iotHandler, [reset, Self]},
      {"/status", iotHandler, [status, Self]},
      {"/[...]", noMatchingRouteHandler, [?INITIATOR_LISTENER]}
    ]}
  ]),
  case cowboy:start_clear(?INITIATOR_LISTENER, [{port, Port}], #{env => #{dispatch => Dispatch}}) of
    {ok, _ListenerPid} ->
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
  {reply, ok, do_reset(State)};
handle_call(status, _From, State) ->
  {reply, status(), State};
handle_call(Request, _From, State) ->
  ?LOG_WARNING("Initiator got unknown call: ~p", [Request]),
  {reply, {error, unknown_request}, State}.

handle_cast(Msg, State) ->
  ?LOG_WARNING("Initiator got unknown cast: ~p", [Msg]),
  {noreply, State}.

%% Sent by jsonHandler once the multipart JSONs were stored locally
handle_info({jsonAddress, {ArchPath, ConnPath}}, State) ->
  nerlnetApp_app:start_log(init_received, {ArchPath, ConnPath}),
  ?LOG_INFO("Init payload received (DC: ~p, communication map: ~p)", [ArchPath, ConnPath]),
  ReadyState = case current_phase() of
                 ?STATE_RUNNING ->
                   ?LOG_NOTICE("New init JSONs while running - redeploying", []),
                   do_reset(State);
                 _ -> State
               end,
  {noreply, deploy(ReadyState)};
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
      set_phase(?STATE_RUNNING),
      nerlnetApp_app:start_log(parsing_done, ok),
      nerlnetApp_app:start_log(deploy_done, Listeners),
      ?LOG_INFO("Deployment is running (listeners: ~p)", [Listeners]),
      State#state{listeners = Listeners};
    Failure ->
      Reason = case Failure of
                 {error, R} -> R;
                 Other -> {bad_deploy_return, Other}
               end,
      nerlnetApp_app:start_log(deploy_failed, Reason),
      ?LOG_ERROR("Deployment failed: ~p", [Reason]),
      CleanState = teardown(State#state{listeners = []}),
      ets:insert(?INITIATOR_STATUS_TAB, {last_error, Reason}),
      set_phase(?STATE_WAITING_INIT),
      CleanState
  end.

do_reset(State) ->
  set_phase(?STATE_RESETTING),
  nerlnetApp_app:start_log(reset, start),
  CleanState = teardown(State),
  ets:delete(?INITIATOR_STATUS_TAB, last_error),
  set_phase(?STATE_WAITING_INIT),
  nerlnetApp_app:start_log(reset, done),
  ?LOG_NOTICE("Deployment reset - waiting for init JSONs", []),
  CleanState.

%% Order matters: stop HTTP entry points, then entities, then their shared data.
teardown(State = #state{listeners = Listeners}) ->
  Recorded = persistent_term:get(?DEPLOYED_LISTENERS_KEY, []),
  AllListeners = lists:usort(Listeners ++ Recorded ++ safe_device_listeners()) -- [?INITIATOR_LISTENER],
  lists:foreach(fun stop_listener/1, AllListeners),
  nerlnetEntitiesSup:stop_all(),
  release_native_models(?WORKER_NIF_MODULES),
  reset_transport(),
  nerlnetDeploy:cleanup_data(),
  _ = persistent_term:erase(?DEPLOYED_LISTENERS_KEY),
  State#state{listeners = []}.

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

set_phase(Phase) ->
  ets:insert(?INITIATOR_STATUS_TAB, {phase, Phase}).

current_phase() -> status_value(phase, down).

status_value(Key, Default) ->
  try ets:lookup(?INITIATOR_STATUS_TAB, Key) of
    [{Key, Value}] -> Value;
    [] -> Default
  catch error:badarg -> Default % initiator not running
  end.
