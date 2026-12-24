%%%-------------------------------------------------------------------
%% @doc nerlnetApp public API
%% @author Tal Kapelnik
%% @end
%%%-----------------------------------------------------------------------------------------------------------------------------------------------------------
%%%-----------------------------------------------------------------------------------------------------------------------------------------------------------
%%    nerlnetApp - Nerlnet device application.
%%                 start/2 sets up logging, verifies the NIF libraries, checks that the
%%                 initiator port is free and starts the supervision tree:
%%                   nerlnetApp_sup (rest_for_one)
%%                     nerlnetEntitiesSup - entities of this device (clients, routers, sources,
%%                                          main server), started by nerlnetDeploy
%%                     nerlnetInitiator   - port 8484 (/sendJsons, /isNerlnetDevice, /reset, /status),
%%                                          receives the JSONs and deploys/resets this device
%%                 Each entity is a gen_server/gen_statem wrapped by a cowboy listener.
%%%-----------------------------------------------------------------------------------------------------------------------------------------------------------
%%%-----------------------------------------------------------------------------------------------------------------------------------------------------------

-module(nerlnetApp_app).

-behaviour(application).
-include("nerl_tools.hrl").

-include("nerlnetApp.hrl").

-export([start/2, stop/1]).
-export([start_log/2]).

%% Start log: logs/start/nerlnet_start.log in the private runtime root
%% (nerl_paths:start_log/0). Logging never fails: a log that cannot be written
%% is reported on stdout.
start_log(Tag, Data) ->
    try
        Log = nerl_paths:start_log(),
        case nerl_paths:ensure_private_dir(filename:dirname(Log)) of
            ok -> file:write_file(Log, io_lib:format("~p: ~p~n", [Tag, Data]), [append]);
            {error, Reason} ->
                io:format("Start log ~ts not written: ~p~n", [Log, Reason]),
                ok
        end
    catch Class:Exception ->
        io:format("Start log not written: ~p:~p~n", [Class, Exception]),
        ok
    end.

%% a new start log for every start of the application
reset_start_log() ->
    try file:delete(nerl_paths:start_log())
    catch _:_ -> ok
    end.


%% *    Initiate rebar3 shell : rebar3 shell
%% **   send any request
%% ***  exit rebar3 shell: ctrl+g ->q

%%to make a request, send a url request to-    'http://localhost:PORT/*request* '
%%example for a request from a terminal:
%%curl -i http://localhost:8080/rasp/get/1

%% or - from erlang, init a basic httpc connection by typing in erlang shell-
%%inets:start(). -> ok.
%% set options for the http_Nerlserver -
%%httpc:set_options([{proxy, {{"localhost", PORT},["localhost"]}}]). -> ok.
%%now we can make requests from the server. for example -
%%httpc:request("http://localhost:8080/rasp/get/1"). -> {ok,{{"HTTP/1.1",200,"OK"},Headers, Body}.
%%httpc:request("http://localhost:8080/weight/set/1").

%%erlang request:   (using post method, because we want to receive a reply for our request)
%%httpc:request(post,{URL,Headers,content type,Body),HTTPOptions, Profile)
%%httpc:request(post,{"http://localhost:8080/weights_vector/update", [],"application/x-www-form-urlencoded","[33.20.2,120,2.<<23.2>>]"}, [], []).

welcome_print() -> 
    io:format(
"
╔═══════════════════════════════════════════════════════════════════════════════╗
║                                                                               ║
║    \033[38;5;88m███╗   ██╗███████╗██████╗ ██╗     ███╗   ██╗███████╗████████╗\033[0m              ║
║    \033[38;5;88m████╗  ██║██╔════╝██╔══██╗██║     ████╗  ██║██╔════╝╚══██╔══╝\033[0m              ║
║    \033[38;5;88m██╔██╗ ██║█████╗  ██████╔╝██║     ██╔██╗ ██║█████╗     ██║\033[0m                 ║
║    \033[38;5;88m██║╚██╗██║██╔══╝  ██╔══██╗██║     ██║╚██╗██║██╔══╝     ██║\033[0m                 ║
║    \033[38;5;88m██║ ╚████║███████╗██║  ██║███████╗██║ ╚████║███████╗   ██║\033[0m                 ║
║    \033[38;5;88m╚═╝  ╚═══╝╚══════╝╚═╝  ╚═╝╚══════╝╚═╝  ╚═══╝╚══════╝   ╚═╝\033[0m                 ║
║                                                                               ║
║                   \033[1mDistributed Neural Network Framework\033[0m                        ║
║                               \033[38;5;88mVersion ~s\033[0m                                   ║
║                              \033[32mDevice is Ready\033[0m                                  ║
║                                                                               ║
╚═══════════════════════════════════════════════════════════════════════════════╝

~n", [?NERLNET_APP_VERSION]).

legal_print() ->
    io:format("Nerlnet OTP Application is given without any warranty.~n"),
    io:format("There is no commitiment or responsibility for results, damage, loss that can be caused by using this tool.~n"),
    io:format("Please review the license of Nerlnet on Github repository: "),
    io:format("www.github.com/leondavi/NErlNet~n"),
    io:format("You must cite Nerlnet if you use any of its tools for academic/commercial/any purpose.~n~n").

start(_StartType, _StartArgs) ->
    _ = reset_start_log(),
    start_log(starting, ok),
    safe_call(fun legal_print/0, after_legal_print),
    safe_call(fun welcome_print/0, after_welcome_print),
    %% setup the erlang logger for this module 
    setup_logger_with_trap(),
    ?LOG_INFO("Logger initialized for release start", []),
    %% make sure nif can be loaded:
    start_log(loading_nifs, start),
    ensure_worker_nifs_loaded(),
    ensure_nif_loaded(nerlTensorNIF),
    ensure_nif_loaded(sourceNIF),
    start_log(nifs_ready, ok),
    case runtime_dir_check() of
        ok -> start_with_device_ip();
        {error, _} = RuntimeError -> RuntimeError
    end.

%% the private runtime root (uploads, staged models, logs) must be usable
runtime_dir_check() ->
    try nerl_paths:runtime_dir() of
        Root ->
            start_log(runtime_dir, Root),
            ?LOG_INFO("Runtime directory: ~ts", [Root]),
            ok
    catch error:{nerlnet_runtime_dir_unusable, Root, Reason} ->
        ?LOG_ERROR("Nerlnet cannot start: runtime directory ~ts is not private to this user (~p). "
                   "Fix its owner/mode or set NERLNET_RUNTIME_DIR", [Root, Reason]),
        {error, {runtime_dir_unusable, Root, Reason}}
    end.

start_with_device_ip() ->
    case nerl_tools:device_ip() of
        {ok, ThisDeviceIP, Source} ->
            start_log(device_ip, {ThisDeviceIP, Source}),
            start_device(ThisDeviceIP);
        {error, Reason} ->
            start_log(device_ip_failed, Reason),
            ?LOG_ERROR("Nerlnet cannot start: the IP of this device is unknown (~p). "
                       "Pass it with NerlnetRun.sh --device-ip IP (env NERLNET_DEVICE_IP) "
                       "or add its subnet to the subnets file", [Reason]),
            {error, {device_ip, Reason}}
    end.

start_device(ThisDeviceIP) ->
    ?LOG_INFO("Nerlnet version ~s",[?NERLNET_APP_VERSION]),
    ?LOG_INFO("Nerlplanner tested version ~s",[?NERLPLANNER_TESTED_VERSION]),
    ?LOG_INFO("Installed Erlang OTP: ~s (Supported from 25)",[erlang:system_info(otp_release)]),
    ?LOG_INFO("This device IP: ~p~n", [ThisDeviceIP]),
    ?LOG_INFO("About to create initiator on port ~p", [?NERLNET_INIT_PORT]),
    %% start/2 returns once the supervision tree is up: the initiator opens port
    %% 8484 and deploys the entities when the init JSONs arrive (nerlnetInitiator).
    case check_initiator_port(ThisDeviceIP, ?NERLNET_INIT_PORT) of
        ok ->
            case nerlnetApp_sup:start_link(#{device_ip => ThisDeviceIP, port => ?NERLNET_INIT_PORT}) of
                {ok, SupPid} ->
                    start_log(supervisor_ready, SupPid),
                    {ok, SupPid};
                {error, Reason} = Error ->
                    start_log(supervisor_failed, Reason),
                    ?LOG_ERROR("Nerlnet supervision tree failed to start: ~p", [Reason]),
                    Error
            end;
        {error, _} = PortError ->
            PortError
    end.

%% Probe with reuseaddr like ranch: a real listener is still detected, but
%% connections of a previous run in TIME_WAIT do not block a quick restart.
port_available(Port) ->
    case gen_tcp:listen(Port, [{reuseaddr, true}]) of
        {ok, Socket} ->
            ok = gen_tcp:close(Socket),
            true;
        {error, Reason} ->
            ?LOG_ERROR("Port ~p availability probe failed: ~p", [Port, Reason]),
            false
    end.

%% Fails fast with {error, {port_in_use, Port}} instead of hanging when
%% another Nerlnet (or any process) already listens on the initiator port.
check_initiator_port(HostName, Port) ->
    start_log(initiator_probe, {HostName, Port}),
    case port_available(Port) of
        true ->
            start_log(initiator_port_available, Port),
            ok;
        false ->
            start_log(initiator_port_conflict, Port),
            ?LOG_NOTICE("Nerlnet uses port ~p and it has to be unused before running Nerlnet server!", [Port]),
            ?LOG_NOTICE("Find the process that uses port ~p using the command: sudo fuser -k ~p/tcp",[Port, Port]),
            ?LOG_ERROR("Port ~p is being used - can not start (definition NERLNET_INIT_PORT in nerl_tools.hrl)", [Port]),
            {error, {port_in_use, Port}}
    end.

stop(_State) ->
    ok.

%% Worker infrastructures are optional at build time (libtorch only, ONNX Runtime only or both):
%% load every worker NIF that was built and fail only if none is available.
ensure_worker_nifs_loaded() ->
    case application:get_env(?NERLNET_APP_NAME, ?ENV_WORKER_NIFS, required) of
        skip ->
            %% Lifecycle smoke tests on machines without a worker build only
            start_log({nif_skipped, worker_infrastructure}, app_env),
            ?LOG_WARNING("Worker NIF loading skipped (~p = skip): workers cannot be created", [?ENV_WORKER_NIFS]),
            ok;
        required ->
            load_worker_nifs()
    end.

load_worker_nifs() ->
    Results = [{Module, catch Module:nif_preload()} || Module <- ?WORKER_NIF_MODULES],
    Loaded = [Module || {Module, done} <- Results],
    lists:foreach(fun({Module, done}) -> start_log({nif_loading, Module}, ok);
                     ({Module, {'EXIT', {undef, [{Module, nif_preload, _, _} | _]}}}) ->
                          start_log({nif_not_available, Module}, module_not_built);
                     ({Module, Reason}) -> start_log({nif_not_available, Module}, Reason)
                  end, Results),
    case Loaded of
        [] -> erlang:error({nif_load_failed, no_worker_infrastructure, Results});
        _ -> ?LOG_INFO("Worker infrastructures available: ~p", [Loaded]), ok
    end.

ensure_nif_loaded(Module) ->
    start_log({nif_loading, Module}, start),
    case catch Module:nif_preload() of
        done ->
            start_log({nif_loading, Module}, ok),
            ok;
        {'EXIT', Reason} ->
            start_log({nif_failed, Module}, Reason),
            erlang:error({nif_load_failed, Module, Reason})
    end.

setup_logger_with_trap() ->
    case catch begin nerl_tools:configure_logging(), nerl_tools:setup_logger(?MODULE) end of
        ok ->
            start_log(logger_ready, ok);
        {'EXIT', Reason} ->
            start_log(logger_failed, Reason),
            erlang:error({logger_setup_failed, Reason})
    end.

safe_call(Fun, Tag) ->
    Parent = self(),
    Worker = spawn(fun() -> Parent ! {self(), catch Fun()} end),
    receive
        {Worker, {'EXIT', Reason}} ->
            start_log({Tag, failed}, Reason);
        {Worker, _} ->
            start_log(Tag, ok)
    after 2000 ->
            start_log({Tag, timeout}, ok),
            exit(Worker, kill)
    end.
