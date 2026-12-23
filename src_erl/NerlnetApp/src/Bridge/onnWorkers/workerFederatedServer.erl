%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Distributed behaviour controller of a federated server worker (also a
%%% hierarchical aggregator). It starts the round coordinator
%%% (nerlFedServer, linked to the worker) with:
%%%   * the worker model weights as the initial global model,
%%%   * a transport over w2wCom (unicast + router multicast for fl_global),
%%%   * commit: every new global model is set into this worker's model, so the
%%%     server worker predicts with the global model,
%%%   * per round records sent to the apiServer through the client (/flRound),
%%%   * busy/done: while clients are active the server worker holds a virtual
%%%     stream on its client, so the phase ends only after the final sync.
%%% `fl` events of this worker are routed by its w2wCom to the coordinator.
%%% @end
%%%-------------------------------------------------------------------
-module(workerFederatedServer).
-author("David Leon").

-export([controller/2]).

-include("../../nerl_tools.hrl").
-include("../Common/workerDefinitions.hrl").
-include("../Federated/nerlFed.hrl").

-define(FL_SERVER_PID_KEY, fl_server_pid).

controller(FuncName, {GenWorkerEts, WorkerData}) ->
  case FuncName of
    init          -> init({GenWorkerEts, WorkerData});
    pre_idle      -> pre_idle({GenWorkerEts, WorkerData});
    post_idle     -> post_idle({GenWorkerEts, WorkerData});
    post_train    -> train;
    fl            -> fl({GenWorkerEts, WorkerData});
    _Other        -> ok
  end.

%% WorkerData = {server | aggregator, #{clients := [W], parent => P}, Collab, WorkerName}
init({GenWorkerEts, {Role, Info, Collab, WorkerName}}) ->
  Module = ets:lookup_element(GenWorkerEts, nif_module, ?ETS_KEYVAL_VAL_IDX),
  ModelId = ets:lookup_element(GenWorkerEts, model_id, ?ETS_KEYVAL_VAL_IDX),
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  StatsEts = ets:lookup_element(GenWorkerEts, worker_stats_ets, ?ETS_KEYVAL_VAL_IDX),
  W2WPid = ets:lookup_element(GenWorkerEts, w2wcom_pid, ?ETS_KEYVAL_VAL_IDX),
  CollabName = maps:get(name, Collab),
  StreamPair = {WorkerName, {collaboration, list_to_atom(CollabName)}},
  Env = #{send => fun(To, Msg) -> w2wCom:send_fl(ClientPid, StatsEts, WorkerName, To, Msg) end,
          multicast => fun(Tos, Msg) -> w2wCom:multicast_fl(ClientPid, StatsEts, WorkerName, Tos, Msg) end,
          commit => fun(Global) -> nerlFedModel:set_weights(Module, ModelId, Global) end,
          report => fun(Record) -> gen_statem:cast(ClientPid, {fl_round_report, Record}) end,
          busy => fun() -> gen_statem:cast(ClientPid, {start_stream, {worker, WorkerName, element(2, StreamPair)}}) end,
          done => fun() -> gen_statem:cast(ClientPid, {stream_ended, StreamPair}) end},
  {ok, Pid} = nerlFedServer:start_link(#{name => WorkerName,
                                         collab => Collab,
                                         clients => maps:get(clients, Info),
                                         parent => maps:get(parent, Info, undefined),
                                         initial_global => nerlFedModel:get_weights(Module, ModelId),
                                         env => Env}),
  ets:insert(GenWorkerEts, {?FL_SERVER_PID_KEY, Pid}),
  w2wCom:set_fl_handler(W2WPid, Pid),
  ?LOG_INFO("~p is the federated ~p of collaboration ~s (token ~p, clients ~p)",
            [WorkerName, Role, CollabName, maps:get(token, Collab), maps:get(clients, Info)]),
  ok.

post_idle({GenWorkerEts, train}) ->
  nerlFedServer:phase_start(server_pid(GenWorkerEts)),
  ok;
post_idle({_GenWorkerEts, _Phase}) -> ok.

%% end of a training phase: close the open round and reset the buffers
pre_idle({GenWorkerEts, train}) ->
  nerlFedServer:phase_end(server_pid(GenWorkerEts)),
  ok;
pre_idle({_GenWorkerEts, _Data}) -> ok.

%% fl events are routed to the coordinator by w2wCom; forward any that reach the worker
fl({GenWorkerEts, Msg}) ->
  nerlFedServer:deliver(server_pid(GenWorkerEts), Msg),
  ok.

server_pid(GenWorkerEts) -> ets:lookup_element(GenWorkerEts, ?FL_SERVER_PID_KEY, ?ETS_KEYVAL_VAL_IDX).
