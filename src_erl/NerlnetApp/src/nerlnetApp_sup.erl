%%%-------------------------------------------------------------------
%% @doc nerlnetApp top level supervisor.
%%
%% rest_for_one over:
%%   0. nerlTransportSup   - transport: link senders, frame reassembly
%%   1. nerlnetEntitiesSup - entities of this device (temporary children)
%%   2. nerlnetInitiator   - owns port 8484, the nerlnet_data ETS and the
%%                           deployment lifecycle (waiting_init/running/reset)
%%                           and the sessions (docs/Discovery.md)
%%   3. nerlDiscovery      - LAN discovery responder on UDP 8484 (optional:
%%                           not started when disabled or its port is busy)
%% If the entities supervisor dies the initiator is restarted too (its
%% deployment is gone); an initiator restart leaves the (empty or cleaned)
%% entities supervisor in place.
%% @end
%%%-------------------------------------------------------------------

-module(nerlnetApp_sup).
-author("David Leon").

-behaviour(supervisor).

-include("nerlnetApp.hrl").

-export([start_link/0, start_link/1]).

-export([init/1]).

-define(SERVER, ?MODULE).

start_link() ->
    start_link(#{}).

%% InitiatorOpts are passed to nerlnetInitiator:start_link/1
%% (device_ip, port, deploy_fun); its key discovery (a map) to
%% nerlDiscovery:start_link/1. An initiator on port 0 (tests) gets a
%% discovery responder on port 0 too unless discovery says otherwise.
start_link(InitiatorOpts) when is_map(InitiatorOpts) ->
    supervisor:start_link({local, ?SERVER}, ?MODULE, InitiatorOpts).

init(InitiatorOpts) ->
    SupFlags = #{strategy => rest_for_one,
                 intensity => ?APP_SUP_INTENSITY,
                 period => ?APP_SUP_PERIOD_SEC},
    ChildSpecs = [#{id => nerlTransportSup, % link senders used by every entity
                    start => {nerlTransportSup, start_link, []},
                    restart => permanent,
                    shutdown => infinity,
                    type => supervisor,
                    modules => [nerlTransportSup]},
                  #{id => nerlnetEntitiesSup,
                    start => {nerlnetEntitiesSup, start_link, []},
                    restart => permanent,
                    shutdown => infinity,
                    type => supervisor,
                    modules => [nerlnetEntitiesSup]},
                  #{id => nerlnetInitiator,
                    start => {nerlnetInitiator, start_link, [InitiatorOpts]},
                    restart => permanent,
                    shutdown => ?INITIATOR_SHUTDOWN_MS,
                    type => worker,
                    modules => [nerlnetInitiator]},
                  #{id => nerlDiscovery,
                    start => {nerlDiscovery, start_link, [discovery_opts(InitiatorOpts)]},
                    restart => permanent,
                    shutdown => 5000,
                    type => worker,
                    modules => [nerlDiscovery]}],
    {ok, {SupFlags, ChildSpecs}}.

discovery_opts(InitiatorOpts) ->
    Opts = maps:get(discovery, InitiatorOpts, #{}),
    case maps:get(port, InitiatorOpts, undefined) of
        0 -> maps:merge(#{port => 0}, Opts);
        _ -> Opts
    end.
