%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Worker to Worker Communication module (one gen_server per worker).
%%%
%%% Inbound messages reach it through the worker's client statem:
%%%   * plain data messages are stored in the inbox queue (get_all_messages/1),
%%%     bounded to ?W2WCOM_INBOX_MAX_MESSAGES: when full the oldest message is
%%%     dropped and counted (w2w_inbox_dropped)
%%%   * event messages ({msg_with_event, Event, Data}) are delivered directly
%%%     to the worker - or, for the `fl` event, to the registered collaborative
%%%     learning handler (e.g. the federated server coordinator) - and are
%%%     never stored in the inbox.
%%% Outbound collaborative learning messages are cast by the sender to its
%%% client statem (send_fl/5, multicast_fl/5), which routes them.
%%% @end
%%%-------------------------------------------------------------------
-module(w2wCom). % Worker to Worker Communication Module
-behaviour(gen_server).

-include("w2wCom.hrl").

-export([start_link/1]).
-export([init/1, handle_cast/2, handle_call/3, handle_info/2]).
-export([send_message/4, send_message_with_event/5, get_all_messages/1 , sync_inbox/1, sync_inbox_no_limit/1]). % methods that are used by worker
-export([send_fl/5, multicast_fl/5, set_fl_handler/2, set_stats_ets/2]).

setup_logger(Module) ->
    logger:set_handler_config(default, formatter, {logger_formatter, #{}}),
    logger:set_module_level(Module, all).

%% @doc Spawns the server and registers the local name (unique)
-spec(start_link(args) ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}).
start_link(Args = {WorkerName, _ClientStatemPid}) ->
    setup_logger(?MODULE),
    {ok,Gen_Server_Pid} = gen_server:start_link({local, WorkerName}, ?MODULE, Args, []),
    Gen_Server_Pid.

init({WorkerName, MyClientPid}) ->
    InboxQueue = queue:new(),
    W2wEts = ets:new(w2w_ets, [set]),
    put(worker_name, WorkerName),
    put(client_statem_pid, MyClientPid),
    put(w2w_ets, W2wEts),
    ets:insert(W2wEts, {inbox_queue, InboxQueue}),
    {ok, {WorkerName}}. % state: {WorkerName}

handle_cast({update_gen_worker_pid, GenWorkerPid}, State) ->
    put(gen_worker_pid, GenWorkerPid),
    {noreply, State};

%% the process receiving `fl` events (default: the worker itself)
handle_cast({set_fl_handler, HandlerPid}, State) ->
    put(fl_handler_pid, HandlerPid),
    {noreply, State};

handle_cast({set_stats_ets, StatsEts}, State) ->
    put(worker_stats_ets, StatsEts),
    {noreply, State};

handle_cast(Msg, State) ->
    ?LOG_WARNING("@w2wCom: Wrong message received ~p", [Msg]),
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

handle_call({?W2WCOM_ATOM, _FromWorkerName, ThisWorkerName, _Data}, _From, State) when ThisWorkerName =/= element(1, State) ->
    % never crash the gen_server on a misrouted message
    ?LOG_ERROR("@w2wCom ~p: message for ~p dropped (wrong worker)", [element(1, State), ThisWorkerName]),
    {reply, {error, wrong_worker}, State};

handle_call({?W2WCOM_ATOM, FromWorkerName, _ThisWorkerName, {msg_with_event, Event, Data}}, _From, State) ->
    GenWorkerPid = get(gen_worker_pid),
    case Event of
        ?W2W_EVENT_FL       -> count_received(Data),
                               gen_statem:cast(fl_handler(), {fl, Data});
        post_train_update   -> gen_statem:cast(GenWorkerPid, {post_train_update, Data});
        start_stream        -> gen_statem:cast(GenWorkerPid, {start_stream, Data});
        end_stream          -> gen_statem:cast(GenWorkerPid, {end_stream, Data});
        Other               -> ?LOG_ERROR("@w2wCom: unsupported event ~p from ~p", [Other, FromWorkerName])
    end,
    {reply, {ok, Event}, State};

% Received messages are of the form: {worker_to_worker_msg, FromWorkerName, ThisWorkerName, Data}
handle_call({?W2WCOM_ATOM, FromWorkerName, _ThisWorkerName, Data}, _From, State) ->
    % Saved messages are of the form: {FromWorkerName, , Data}
    Message = {FromWorkerName, Data},
    add_msg_to_inbox_queue(Message),
    {reply, {ok, "Message received"}, State};

% Token messages are tupe of: {FromWorkerName, Token, Data}
handle_call({?W2WCOM_TOKEN_CAST_ATOM, _FromWorkerName, ThisWorkerName, _Token, _Data}, _From, State) when ThisWorkerName =/= element(1, State) ->
    ?LOG_ERROR("@w2wCom ~p: token message for ~p dropped (wrong worker)", [element(1, State), ThisWorkerName]),
    {reply, {error, wrong_worker}, State};
handle_call({?W2WCOM_TOKEN_CAST_ATOM, FromWorkerName, _ThisWorkerName, Token, Data}, _From, State) ->
    Message = {FromWorkerName, Token, Data},
    add_msg_to_inbox_queue(Message),
    {reply, {ok, "Message received"}, State};


handle_call({is_inbox_empty}, _From, State) ->
    W2WEts = get(w2w_ets),
    InboxQueue = ets:lookup_element(W2WEts, inbox_queue, ?ETS_KEYVAL_VAL_IDX),
    IsInboxEmpty = queue:len(InboxQueue) == 0,
    {reply, {ok, IsInboxEmpty}, State};

handle_call({get_inbox_queue}, _From, State) ->
    W2WEts = get(w2w_ets),
    NewEmptyQueue = queue:new(),
    InboxQueue = ets:lookup_element(W2WEts, inbox_queue, ?ETS_KEYVAL_VAL_IDX),
    ets:update_element(W2WEts, inbox_queue, {?ETS_KEYVAL_VAL_IDX, NewEmptyQueue}),
    {reply, {ok, InboxQueue}, State};

handle_call({get_client_pid}, _From, State) ->
    {reply, {ok, get(client_statem_pid)}, State};

handle_call(Call, _From, State) ->
    ?LOG_WARNING("@w2wCom: unknown call ~p", [Call]),
    {reply, {error, unknown_call}, State}.

get_all_messages(W2WPid) -> % Returns the InboxQueue and flush it
    {ok , InboxQueue} = gen_server:call(W2WPid, {get_inbox_queue}),
    InboxQueue.

add_msg_to_inbox_queue(Message) -> % Only w2wCom process executes this function
    W2WEts = get(w2w_ets),
    InboxQueue = ets:lookup_element(W2WEts, inbox_queue, ?ETS_KEYVAL_VAL_IDX),
    Bounded = case queue:len(InboxQueue) >= ?W2WCOM_INBOX_MAX_MESSAGES of
                  true -> inbox_drop_oldest(InboxQueue);
                  false -> InboxQueue
              end,
    InboxQueueUpdated = queue:in(Message, Bounded),
    ets:update_element(W2WEts, inbox_queue, {?ETS_KEYVAL_VAL_IDX, InboxQueueUpdated}).

%% full inbox: drop the oldest message, count it (log the first and every 1000th)
inbox_drop_oldest(InboxQueue) ->
    Dropped = case get(inbox_dropped) of undefined -> 1; N -> N + 1 end,
    put(inbox_dropped, Dropped),
    case get(worker_stats_ets) of
        undefined -> ok;
        StatsEts -> increment(StatsEts, ?W2W_STATS_INBOX_DROPPED, 1)
    end,
    case Dropped rem 1000 of
        1 -> ?LOG_WARNING("@w2wCom ~p: inbox full (~p messages) - oldest message dropped (~p so far)",
                          [get(worker_name), ?W2WCOM_INBOX_MAX_MESSAGES, Dropped]);
        _ -> ok
    end,
    queue:drop(InboxQueue).


send_message(W2WPid, FromWorker, TargetWorker, Data) ->
    Msg = {?W2WCOM_ATOM, FromWorker, TargetWorker, Data},
    {ok, MyClient} = gen_server:call(W2WPid, {get_client_pid}),
    gen_statem:cast(MyClient, Msg).

send_message_with_event(W2WPid, FromWorker, TargetWorker, Event, Data) ->
    % called by workers (not inside this gen_server): an unsupported event is a programming error
    lists:member(Event, ?SUPPORTED_EVENTS) orelse erlang:error({unsupported_w2w_event, Event}),
    Msg = {?W2WCOM_ATOM, FromWorker, TargetWorker, {msg_with_event, Event, Data}},
    {ok, MyClient} = gen_server:call(W2WPid, {get_client_pid}),
    gen_statem:cast(MyClient, Msg).


%% @doc Send a collaborative learning message (event `fl`) to TargetWorker through
%% the sender's client statem. StatsEts (worker statistics, or undefined) counts the traffic.
send_fl(ClientPid, StatsEts, FromWorker, TargetWorker, FlMsg) ->
    count_sent(StatsEts, FlMsg, 1),
    gen_statem:cast(ClientPid, {?W2WCOM_ATOM, FromWorker, TargetWorker, {msg_with_event, ?W2W_EVENT_FL, FlMsg}}).

%% @doc Same `fl` message to many workers: the client delivers local targets
%% directly and sends ONE message per remote client through the router
%% broadcast path (grouped per next hop).
multicast_fl(_ClientPid, _StatsEts, _FromWorker, [], _FlMsg) -> ok;
multicast_fl(ClientPid, StatsEts, FromWorker, TargetWorkers, FlMsg) when is_list(TargetWorkers) ->
    count_sent(StatsEts, FlMsg, length(TargetWorkers)),
    gen_statem:cast(ClientPid, {?W2WCOM_ATOM, FromWorker, TargetWorkers, {msg_with_event, ?W2W_EVENT_FL, FlMsg}}).

%% @doc Route `fl` events of this worker to HandlerPid (federated server coordinator).
set_fl_handler(W2WPid, HandlerPid) -> gen_server:cast(W2WPid, {set_fl_handler, HandlerPid}).

%% @doc Worker statistics ETS used to count received collaborative learning traffic.
set_stats_ets(W2WPid, StatsEts) -> gen_server:cast(W2WPid, {set_stats_ets, StatsEts}).

fl_handler() ->
    case get(fl_handler_pid) of
        undefined -> get(gen_worker_pid);
        Pid -> Pid
    end.

count_sent(undefined, _Msg, _Copies) -> ok;
count_sent(StatsEts, Msg, Copies) ->
    increment(StatsEts, ?W2W_STATS_FL_MESSAGES_SENT, Copies),
    increment(StatsEts, ?W2W_STATS_FL_BYTES_SENT, Copies * erlang:external_size(Msg)).

count_received(Msg) ->
    case get(worker_stats_ets) of
        undefined -> ok;
        StatsEts ->
            increment(StatsEts, ?W2W_STATS_FL_MESSAGES_RECEIVED, 1),
            increment(StatsEts, ?W2W_STATS_FL_BYTES_RECEIVED, erlang:external_size(Msg))
    end.

increment(Ets, Key, Value) ->
    try ets:update_counter(Ets, Key, Value, {Key, 0})
    catch error:badarg -> ok % table gone (worker stopped)
    end.

%% Busy wait until the inbox has a message (legacy API). The timeout is checked
%% by the caller itself, so it really stops waiting (returns timeout).
sync_inbox(W2WPid) ->
    sync_inbox_until(W2WPid, erlang:monotonic_time(millisecond) + ?SYNC_INBOX_TIMEOUT).

sync_inbox_no_limit(W2WPid) ->
    sync_inbox_until(W2WPid, erlang:monotonic_time(millisecond) + ?SYNC_INBOX_TIMEOUT_NO_LIMIT).

sync_inbox_until(W2WPid, Deadline) ->
    {ok , IsInboxEmpty} = gen_server:call(W2WPid, {is_inbox_empty}),
    case IsInboxEmpty of
        false -> ok;
        true ->
            case erlang:monotonic_time(millisecond) >= Deadline of
                true -> ?LOG_WARNING("@w2wCom: sync_inbox timeout"), timeout;
                false -> timer:sleep(?DEFAULT_SYNC_INBOX_BUSY_WAITING_SLEEP),
                         sync_inbox_until(W2WPid, Deadline)
            end
    end.
