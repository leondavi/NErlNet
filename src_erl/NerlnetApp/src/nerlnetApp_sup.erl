%%%-------------------------------------------------------------------
%% @doc nerlnetApp top level supervisor.
%%
%% rest_for_one over:
%%   0. nerlTransportSup   - transport: link senders, frame reassembly
%%   1. nerlnetEntitiesSup - entities of this device (temporary children)
%%   2. nerlnetInitiator   - owns port 8484, the nerlnet_data ETS and the
%%                           deployment lifecycle (waiting_init/running/reset)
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
%% (device_ip, port, deploy_fun).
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
                    modules => [nerlnetInitiator]}],
    {ok, {SupFlags, ChildSpecs}}.
