%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Sender of one directed link (local entity -> next hop).
%%%
%%% One process per directed edge, created on demand by nerlLinkRegistry.
%%% It owns one keep-alive HTTP/1.1 connection to the peer and four bounded
%%% queues, one per traffic class (K8):
%%%
%%%   control 0 (unbounded, never dropped)   weight 8   retries 2
%%%   fl      1                              weight 4   retries 2
%%%   data    2 (drop-tail when full)        weight 2   retries 0
%%%   bulk    3 (drop-tail when full)        weight 1   retries 0
%%%
%%% Queues are served by smooth weighted round robin. Ordering guarantees:
%%%   * messages to the same destination keep their order: a message whose
%%%     destination still has queued messages joins that queue (it may be
%%%     promoted or demoted), or waits behind them with a barrier;
%%%   * barrier actions (?BARRIER_ACTIONS) wait for everything queued before
%%%     them on the link.
%%% Admission happens in the enqueuing process (see enqueue/3): it reserves a
%%% slot in the link counters, so a full queue is detected without a round
%%% trip; a sender that may wait parks in this process until room frees up.
%%%
%%% Frames (wire frame) are coalesced: one POST /nerlFrame carries up to
%%% ?LINK_MAX_FRAMES_PER_POST frames or maxChunkBytes; messages above
%%% maxChunkBytes are sent chunk by chunk, so control frames interleave with the
%%% chunks of a large message. Legacy items are sent one per request.
%%% A 404 on /nerlFrame downgrades the link to legacy for good: queued and
%%% failed frames are converted (nerlTransport:frame_to_legacy/3).
%%%
%%% Link emulation (linksProperties, K10), active when the link has non-zero
%%% properties. The priority queues feed an emulated bottleneck link:
%%%   * token bucket: rate = bandwidthKbps * 125 B/s, burst = max(message, 64 KB);
%%%     the next message leaves the queues only when the bucket holds its bytes;
%%%   * loss: Bernoulli(lossPct) per message, only for the lossClasses
%%%     (a chunked message is lost as a whole, decided on its first chunk);
%%%   * delay line: delivery = max(departure + max(0, latency + U(-jitter,
%%%     +jitter)), previous delivery), so the link stays FIFO; delivered
%%%     messages go to the HTTP connection in order;
%%%   * queuePkts: data/bulk messages beyond queuePkts queued are dropped.
%%% One message (or chunk) per request while emulating. The RNG is exsss seeded
%%% with {transport.seed, phash2({From, To})}: runs are reproducible.
%%% Counted: dropped_loss, dropped_queue, emu_delay_us_total (K11).
%%% Credits (flow control, K12) live at the entities; credit is a control
%%% action and queue_depth/2 exposes the queue depth to adaptive senders.
%%% Per-link statistics (K11) go to the stats ETS of the sending entity.
%%%
%%% Connection: Nerlnet entities (cowboy) are reached through a minimal
%%% HTTP/1.1 client running in a linked connection process (conn_loop/1):
%%% persistent socket, request bodies written as iolists (no copy), responses
%%% read in raw mode into a buffer and parsed in the process
%%% (erlang:decode_packet/3, no port call per header line), up to
%%% `pipelining` requests in flight. The results of one step of the connection
%%% process (a response, plus the requests a failure leaves unanswered) reach
%%% the link in one {http_batch, Epoch, [{Ref, Result}]} message, in request
%%% order. The apiServer (Python) is reached through a private httpc profile
%%% (one request at a time), which handles any HTTP server behaviour.
%%%   * Idle close: the connection is closed after ?LINK_KEEP_ALIVE_TIMEOUT_MS
%%%     (4 s) without requests, before a peer closes it (cowboy closes an idle
%%%     keep-alive connection after request_timeout, 5 s by default).
%%%   * Reused connection: a request written to a connection that had nothing
%%%     in flight and that fails before any byte of its response (closed,
%%%     econnreset, enotconn, epipe, also when writing it, or a 408 answer)
%%%     met a connection the peer had already closed. It is answered
%%%     not_processed, like every request after it, and the link sends them
%%%     again at once, on a fresh connection, whatever their class. The
%%%     re-sent requests are not on a reused connection, so this happens once
%%%     per request. Duplicate risk: a peer that processed such a request and
%%%     then lost the connection before writing a byte of its answer (a crash
%%%     in that window) receives it twice.
%%%   * Epoch: every failure of the socket increments the epoch of the
%%%     connection process; a request the link issued before it learned of the
%%%     failure carries an older epoch and is answered not_processed without
%%%     being written, so nothing overtakes the requests that are sent again.
%%% Ordering of requests on the link (every class, every peer):
%%%   * failed requests are re-queued in issue order (key {PostSeq, Index},
%%%     kept across re-sends) and go out before anything else;
%%%   * while a retry waits for its backoff, nothing else is issued;
%%%   * pipelining: up to `pipelining` (default 2) requests in flight. Cowboy
%%%     runs the handlers of pipelined requests concurrently, so a request
%%%     joins requests in flight only when the receiver cannot reorder it with
%%%     them: it holds only data/bulk items, and its destinations are not
%%%     those of a request in flight, or it only carries chunks of a message
%%%     that has a chunk in the last request in flight (pipelinable/2). A
%%%     request holding control or fl items (they may be retried) goes out
%%%     when nothing is in flight, and nothing else is issued until it
%%%     completes. A failed request never lets a later one overtake it.
%%%   * "connection: close" on a response: the requests pipelined after it
%%%     are answered not_processed and sent again. Cowboy discards requests
%%%     after its last one (max_keepalive) without processing them; Nerlnet
%%%     handlers never close the connection themselves.
%%% A frame message above ?FRAME_MAX_INFLATED_BYTES is refused by
%%% nerlTransport:frame_item/5 before it reaches the link (frames_too_large).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLinkSender).
-author("David Leon").

-behaviour(gen_server).

-include("nerl_tools.hrl").
-include("nerlTransport.hrl").
-include("nerlSettings.hrl").

%% socket errors of a connection the peer closed while it was idle
-define(IS_STALE_CONN(R), (R =:= closed orelse R =:= econnreset orelse R =:= enotconn orelse R =:= epipe)).

%% sender side API (runs in the enqueuing process)
-export([enqueue/3, enqueue_many/3, await_room/3, queue_depth/2]).
%% link process API
-export([start_link/1, info/1, stop/1]).
%% internal, exported for tests
-export([wrr_pick/3, stat_key/2]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-record(cursor, {queue :: 0..3, item :: #link_item{}, chunks :: [#nerl_frame{}]}).

-record(st, {key, peer :: binary(), host :: string(), port :: integer(), url_base :: string(),
             conn :: {raw, pid()} | {httpc, atom()}, wire = legacy :: legacy | frame, downgraded = false :: boolean(),
             queues = {queue:new(), queue:new(), queue:new(), queue:new()},
             lens = {0, 0, 0, 0}, deq = {0, 0, 0, 0}, wrr = {0, 0, 0, 0},
             pending = #{} :: #{binary() => {integer(), integer(), integer(), integer()}},
             cursor = undefined :: undefined | #cursor{},
             %% re-queued items in issue order: {Key, Item}, Key = {PostSeq, Index}
             retry = [] :: [{{pos_integer(), pos_integer()}, #link_item{}}],
             retry_at = 0 :: integer(), retry_timer = undefined,
             inflight = #{} :: map(), window = 1 :: pos_integer(),
             post_seq = 0 :: non_neg_integer(), conn_epoch = 0 :: non_neg_integer(),
             held = undefined :: undefined | map(), % built, waits until it may be pipelined
             downgrade_seen = [] :: [{binary(), non_neg_integer()}],
             waiters = {queue:new(), queue:new(), queue:new(), queue:new()}, expire_timer = undefined,
             counters, limits, stats_ets, stat_keys = #{} :: map(),
             max_chunk :: pos_integer(), queue_max = 0 :: non_neg_integer(),
             max_frames = ?LINK_MAX_FRAMES_PER_POST :: pos_integer(),
             emu = undefined :: undefined | map(),
             delayline = queue:new(), delay_timer = undefined, released = queue:new()}).

%%% ==================================================================
%%% Sender side
%%% ==================================================================

%% @doc Queues Item on the link. Mode nowait never blocks: a full data/bulk
%% queue drops the item (dropped_queue, {error, queue_full}); control and fl
%% are always accepted. Mode {wait, Ms} parks the caller until room frees up;
%% after Ms data/bulk items are dropped and fl items are accepted anyway.
%% Mode force queues over the limit (the caller already waited for room).
-spec enqueue(#link_ref{}, #link_item{}, nowait | force | {wait, non_neg_integer()}) -> ok | {error, term()}.
enqueue(L = #link_ref{pid = Pid}, Item = #link_item{class = C, bytes = B}, Mode) ->
  case reserve(L, C, B) of
    ok -> gen_server:cast(Pid, {enq, Item});
    full -> enqueue_full(L, Item, Mode)
  end.

%% @doc enqueue/3 for several items of one link: one message for the items
%% that fit, the remaining ones one by one.
-spec enqueue_many(#link_ref{}, [#link_item{}], nowait | {wait, non_neg_integer()}) -> ok | {error, term()}.
enqueue_many(_L, [], _Mode) -> ok;
enqueue_many(L = #link_ref{pid = Pid}, Items, Mode) ->
  {Fit, Rest} = reserve_prefix(L, Items, []),
  case Fit of
    [] -> ok;
    _ -> gen_server:cast(Pid, {enq_many, Fit})
  end,
  lists:foldl(fun(Item, Acc) ->
                  case enqueue(L, Item, Mode) of
                    ok -> Acc;
                    Err -> Err
                  end
              end, ok, Rest).

%% @doc Waits (up to Ms) until the queue of Class has room, without queuing
%% anything (used by the legacy router handler for back-pressure).
-spec await_room(#link_ref{}, 0..3, non_neg_integer()) -> ok | {error, term()}.
await_room(L = #link_ref{pid = Pid, counters = Ref}, Class, Ms) ->
  case has_room(L, Class, 0, counters:get(Ref, Class + 1), counters:get(Ref, Class + 5)) of
    true -> ok;
    false ->
      try gen_server:call(Pid, {await_room, Class, now_ms() + Ms}, Ms + ?LINK_SHUTDOWN_MS)
      catch exit:Reason -> {error, {link_down, Reason}}
      end
  end.

%% @doc Queued items of Class (reserved slots included).
-spec queue_depth(#link_ref{}, 0..3) -> non_neg_integer().
queue_depth(#link_ref{counters = Ref}, Class) -> counters:get(Ref, Class + 1).

enqueue_full(L = #link_ref{pid = Pid}, #link_item{class = C, bytes = B} = Item, force) ->
  force_reserve(L, C, B),
  gen_server:cast(Pid, {enq, Item});
enqueue_full(L = #link_ref{pid = Pid}, Item = #link_item{class = C, bytes = B}, nowait) ->
  case droppable(C) of
    true -> count_sender_drop(L), {error, queue_full};
    false -> force_reserve(L, C, B), gen_server:cast(Pid, {enq, Item})
  end;
enqueue_full(L = #link_ref{pid = Pid}, Item, {wait, Ms}) ->
  try gen_server:call(Pid, {admit, Item, now_ms() + Ms}, Ms + ?LINK_SHUTDOWN_MS)
  catch exit:Reason ->
    count_sender_drop(L),
    {error, {link_down, Reason}}
  end.

reserve(L = #link_ref{counters = Ref}, C, B) ->
  case has_room(L, C, B, counters:get(Ref, C + 1), counters:get(Ref, C + 5)) of
    true -> force_reserve(L, C, B), ok;
    false -> full
  end.

reserve_prefix(_L, [], Acc) -> {lists:reverse(Acc), []};
reserve_prefix(L, [Item = #link_item{class = C, bytes = B} | Rest], Acc) ->
  case reserve(L, C, B) of
    ok -> reserve_prefix(L, Rest, [Item | Acc]);
    full -> {lists:reverse(Acc), [Item | Rest]}
  end.

force_reserve(#link_ref{counters = Ref}, C, B) ->
  counters:add(Ref, C + 1, 1),
  counters:add(Ref, C + 5, B).

%% Limit 0 = unbounded. Bytes are bounded for every class but control; a queue
%% holding nothing always accepts one item (larger than the byte budget).
has_room(#link_ref{limits = Limits}, C, B, N, QB) -> has_room(Limits, C, B, N, QB);
has_room(Limits, C, B, N, QB) when is_tuple(Limits) ->
  case element(C + 1, Limits) of
    0 -> true;
    Limit -> N < Limit andalso (C =:= ?CLASS_CONTROL orelse QB =:= 0 orelse QB + B =< ?LINK_QUEUE_MAX_BYTES)
  end.

droppable(?CLASS_DATA) -> true;
droppable(?CLASS_BULK) -> true;
droppable(_) -> false.

count_sender_drop(#link_ref{stats_ets = undefined}) -> ok;
count_sender_drop(#link_ref{stats_ets = Ets, dropped_key = Key}) -> bump(Ets, Key, 1).

%%% ==================================================================
%%% Link process
%%% ==================================================================

%% Opts: key, host, port, peer (binary), counters, limits, stats_ets, wire,
%% max_chunk, pipelining, link_props (K10 properties of this link), seed
start_link(Opts) -> gen_server:start_link(?MODULE, Opts, []).

%% @doc Snapshot of the link state (tests, diagnostics).
info(Pid) -> gen_server:call(Pid, info).

stop(Pid) -> gen_server:stop(Pid, shutdown, ?LINK_SHUTDOWN_MS).

init(Opts = #{key := Key, host := Host, port := Port, peer := Peer, counters := Ref, limits := Limits}) ->
  process_flag(trap_exit, true),
  %% the apiServer gets one request at a time (its HTTP server may not pipeline)
  {Conn, Window} = case Peer of
                     <<?API_SERVER_STR>> -> {{httpc, start_profile(Key, 1)}, 1};
                     _ ->
                       Pipelining = max(1, maps:get(pipelining, Opts, ?NS_DEFAULT_TRANSPORT_PIPELINING)),
                       {{raw, start_conn(Host, Port, Pipelining)}, Pipelining}
                   end,
  StatsEts = maps:get(stats_ets, Opts, undefined),
  Emu = emu_init(maps:get(link_props, Opts, undefined), maps:get(seed, Opts, 0), Key, Peer),
  {ok, #st{key = Key, peer = Peer, host = Host, port = Port,
           url_base = "http://" ++ Host ++ ":" ++ integer_to_list(Port) ++ "/",
           conn = Conn, wire = maps:get(wire, Opts, legacy), window = Window,
           counters = Ref, limits = Limits, stats_ets = StatsEts,
           stat_keys = maps:from_list([{S, stat_key(Peer, S)} || S <- ?LINK_STATS]),
           max_chunk = maps:get(max_chunk, Opts, 1048576), emu = Emu,
           max_frames = case Emu of undefined -> ?LINK_MAX_FRAMES_PER_POST; _ -> 1 end}}.

handle_cast({enq, Item}, St) ->
  {noreply, maybe_send(accept_item(Item, St))};
handle_cast({enq_many, Items}, St) ->
  {noreply, maybe_send(lists:foldl(fun accept_item/2, St, Items))};
handle_cast(_Msg, St) ->
  {noreply, St}.

handle_call({admit, Item = #link_item{class = C, bytes = B}, Deadline}, From, St = #st{counters = Ref, limits = Limits}) ->
  case has_room(Limits, C, B, counters:get(Ref, C + 1), counters:get(Ref, C + 5)) of
    true ->
      force_reserve_ref(Ref, C, B),
      {reply, ok, maybe_send(accept_item(Item, St))};
    false ->
      {noreply, arm_expiry(park(C, {From, {item, Item}, Deadline}, St))}
  end;
handle_call({await_room, C, Deadline}, From, St = #st{counters = Ref, limits = Limits}) ->
  case has_room(Limits, C, 0, counters:get(Ref, C + 1), counters:get(Ref, C + 5)) of
    true -> {reply, ok, St};
    false -> {noreply, arm_expiry(park(C, {From, room, Deadline}, St))}
  end;
handle_call(info, _From, St) ->
  {reply, info_map(St), St};
handle_call(_Req, _From, St) ->
  {reply, {error, unknown_call}, St}.

handle_info({http_batch, Epoch, Results}, St) ->
  %% every result of the batch first: a failure re-queues the requests after it
  %% before anything new is issued
  St2 = lists:foldl(fun({ReqId, Result}, S) -> complete_req(ReqId, Result, S) end,
                    St#st{conn_epoch = Epoch}, Results),
  {noreply, maybe_send(St2)};
handle_info({http, {ReqId, Result}}, St) ->
  {noreply, maybe_send(complete_req(ReqId, Result, St))};
handle_info(emu_tokens, St = #st{emu = Emu = #{hold := Post}}) ->
  %% the token bucket holds the bytes of the held message now
  {noreply, maybe_send(emu_depart(Post, St#st{emu = Emu#{hold => undefined, hold_timer => undefined}}))};
handle_info(emu_release, St) ->
  {noreply, maybe_send(emu_release(St#st{delay_timer = undefined}))};
handle_info(retry_due, St) ->
  {noreply, maybe_send(St#st{retry_timer = undefined})};
handle_info(expire_waiters, St) ->
  {noreply, arm_expiry(expire_waiters(St#st{expire_timer = undefined}))};
handle_info({'EXIT', Pid, Reason}, St = #st{conn = {raw, Pid}, host = Host, port = Port, window = W}) ->
  %% connection process died: its requests failed, start a new one
  ?LOG_WARNING("link ~p: connection process exited: ~p", [St#st.key, Reason]),
  {Lost, Others} = lists:partition(fun({ReqId, _}) -> is_reference(ReqId) end, maps:to_list(St#st.inflight)),
  St2 = St#st{conn = {raw, start_conn(Host, Port, W)}, conn_epoch = 0, inflight = maps:from_list(Others)},
  %% in issue order, so that re-queued items keep their order
  Posts = lists:sort([{maps:get(seq, Post), Post} || {_, Post} <- Lost]),
  {noreply, maybe_send(lists:foldl(fun({_, Post}, S) -> complete(Post, {error, {connection_down, Reason}}, S) end,
                                   St2, Posts))};
handle_info({'EXIT', _Pid, _Reason}, St) ->
  {noreply, St};
handle_info(_Info, St) ->
  {noreply, St}.

terminate(_Reason, St = #st{conn = Conn}) ->
  _ = [gen_server:reply(From, {error, link_down}) || {From, _, _} <- all_waiters(St)],
  case Conn of
    {httpc, Profile} -> catch inets:stop(httpc, Profile);
    {raw, Pid} -> unlink(Pid), exit(Pid, shutdown)
  end,
  ok.

%%% ------------------------------------------------------------------
%%% httpc profile: one keep-alive connection to the peer
%%% ------------------------------------------------------------------
start_profile(Key, Pipelining) ->
  Profile = profile_name(Key),
  case inets:start(httpc, [{profile, Profile}]) of
    {ok, _} -> ok;
    {error, {already_started, _}} -> ok
  end,
  ok = httpc:set_options([{max_sessions, 1},
                          {max_keep_alive_length, max(?LINK_MAX_FRAMES_PER_POST, Pipelining)},
                          {keep_alive_timeout, ?LINK_KEEP_ALIVE_TIMEOUT_MS},
                          {max_pipeline_length, max(1, Pipelining)},
                          {pipeline_timeout, case Pipelining > 1 of true -> ?LINK_KEEP_ALIVE_TIMEOUT_MS; false -> 0 end},
                          {socket_opts, [{sndbuf, ?LINK_SOCKET_BUFFER_BYTES}, {recbuf, ?LINK_SOCKET_BUFFER_BYTES},
                                         {nodelay, true}]}],
                         Profile),
  Profile.

%% deterministic name, reused across deployments (bounded number of atoms)
profile_name({Origin, Host, Port}) ->
  list_to_atom(lists:flatten(io_lib:format("nerl_link_~ts_~ts_~p", [to_str(Origin), Host, Port])));
profile_name(Key) ->
  list_to_atom(lists:flatten(io_lib:format("nerl_link_~p", [erlang:phash2(Key)]))).

%%% ------------------------------------------------------------------
%%% Queues
%%% ------------------------------------------------------------------

%% Places an item: own class queue, or the queue of the pending messages of
%% its destinations (order per destination), with a barrier when those are in
%% several queues; barrier actions wait for every queued item.
insert_item(Item = #link_item{class = C, dests = Dests, barrier = Barrier}, St = #st{lens = Lens, deq = Deq, pending = Pending}) ->
  {Q, Targets} =
    case Barrier of
      true -> {C, targets(lists:seq(0, ?NUM_CLASSES - 1), Lens, Deq)};
      false ->
        case pending_queues(Dests, Pending) of
          [] -> {C, none};
          [Single] -> {Single, none};
          Qs ->
            Last = lists:max(Qs),
            {Last, targets(Qs -- [Last], Lens, Deq)}
        end
    end,
  Queues = setelement(Q + 1, St#st.queues, queue:in({Item, Targets}, element(Q + 1, St#st.queues))),
  Len = element(Q + 1, Lens) + 1,
  St2 = St#st{queues = Queues, lens = setelement(Q + 1, Lens, Len),
              pending = add_pending(Dests, Q, 1, Pending)},
  note_queue_len(Len, St2).

targets(Qs, Lens, Deq) ->
  T = lists:foldl(fun(Q, Acc) ->
                      case element(Q + 1, Lens) of
                        0 -> Acc;
                        N -> setelement(Q + 1, Acc, element(Q + 1, Deq) + N)
                      end
                  end, {0, 0, 0, 0}, Qs),
  case T of {0, 0, 0, 0} -> none; _ -> T end.

pending_queues(Dests, Pending) ->
  lists:usort(lists:append([[Q || Q <- lists:seq(0, ?NUM_CLASSES - 1), element(Q + 1, Counts) > 0]
                            || D <- Dests, {ok, Counts} <- [maps:find(D, Pending)]])).

add_pending([], _Q, _N, Pending) -> Pending;
add_pending([D | Ds], Q, N, Pending) ->
  Counts = maps:get(D, Pending, {0, 0, 0, 0}),
  New = setelement(Q + 1, Counts, element(Q + 1, Counts) + N),
  Pending2 = case New of
               {0, 0, 0, 0} -> maps:remove(D, Pending);
               _ -> Pending#{D => New}
             end,
  add_pending(Ds, Q, N, Pending2).

note_queue_len(Len, St = #st{queue_max = Max}) when Len =< Max -> St;
note_queue_len(Len, St) ->
  set_stat(St, queue_max, Len),
  St#st{queue_max = Len}.

eligible(_Q, {_Item, none}, _Deq) -> true;
eligible(_Q, {_Item, T}, Deq) ->
  element(1, Deq) >= element(1, T) andalso element(2, Deq) >= element(2, T) andalso
    element(3, Deq) >= element(3, T) andalso element(4, Deq) >= element(4, T).

%% Queues whose head may be sent now
eligible_queues(St = #st{queues = Queues, deq = Deq}) ->
  [Q || Q <- lists:seq(0, ?NUM_CLASSES - 1),
        case queue:peek(element(Q + 1, Queues)) of
          {value, Head} -> cursor_queue(St, Q) orelse eligible(Q, Head, Deq);
          empty -> false
        end].

cursor_queue(#st{cursor = #cursor{queue = Q}}, Q) -> true;
cursor_queue(_, _) -> false.

%% @doc Smooth weighted round robin: Current + Weight for every eligible
%% queue, pick the largest, subtract the total weight from it.
-spec wrr_pick([0..3], tuple(), tuple()) -> {0..3, tuple()}.
wrr_pick([Q], Current, _Weights) -> {Q, Current};
wrr_pick(Eligible, Current, Weights) ->
  Total = lists:sum([element(Q + 1, Weights) || Q <- Eligible]),
  Cur1 = lists:foldl(fun(Q, Acc) -> setelement(Q + 1, Acc, element(Q + 1, Acc) + element(Q + 1, Weights)) end,
                     Current, Eligible),
  {_, Best} = lists:max([{element(Q + 1, Cur1), -Q} || Q <- Eligible]),
  Pick = -Best,
  {Pick, setelement(Pick + 1, Cur1, element(Pick + 1, Cur1) - Total)}.

%% Removes the head of queue Q (fully sent), releases its reservation and
%% admits parked senders of its class.
pop(Q, St = #st{queues = Queues, lens = Lens, deq = Deq, pending = Pending, counters = Ref}) ->
  {{value, {Item = #link_item{class = C, bytes = B, dests = Dests}, _}}, QQ} = queue:out(element(Q + 1, Queues)),
  counters:sub(Ref, C + 1, 1),
  counters:sub(Ref, C + 5, B),
  St2 = St#st{queues = setelement(Q + 1, Queues, QQ),
              lens = setelement(Q + 1, Lens, element(Q + 1, Lens) - 1),
              deq = setelement(Q + 1, Deq, element(Q + 1, Deq) + 1),
              pending = add_pending(Dests, Q, -1, Pending)},
  {Item, admit_waiters(C, St2)}.

%%% ------------------------------------------------------------------
%%% Parked senders
%%% ------------------------------------------------------------------
park(C, Waiter, St = #st{waiters = W}) ->
  St#st{waiters = setelement(C + 1, W, queue:in(Waiter, element(C + 1, W)))}.

all_waiters(#st{waiters = W}) -> lists:append([queue:to_list(element(C + 1, W)) || C <- lists:seq(0, ?NUM_CLASSES - 1)]).

admit_waiters(C, St = #st{waiters = W, counters = Ref, limits = Limits}) ->
  case queue:peek(element(C + 1, W)) of
    empty -> St;
    {value, {From, What, Deadline}} ->
      B = case What of {item, #link_item{bytes = Bytes}} -> Bytes; room -> 0 end,
      case has_room(Limits, C, B, counters:get(Ref, C + 1), counters:get(Ref, C + 5)) of
        false -> St;
        true ->
          St1 = St#st{waiters = setelement(C + 1, W, queue:drop(element(C + 1, W)))},
          St2 = case Deadline < now_ms() andalso droppable(C) of
                  true -> expired(From, What, St1);
                  false -> admitted(From, What, St1)
                end,
          admit_waiters(C, St2)
      end
  end.

admitted(From, room, St) -> gen_server:reply(From, ok), St;
admitted(From, {item, Item = #link_item{class = C, bytes = B}}, St = #st{counters = Ref}) ->
  force_reserve_ref(Ref, C, B),
  gen_server:reply(From, ok),
  insert_item(Item, St).

%% deadline passed: data/bulk dropped, fl accepted over the limit, room waits end
expired(From, room, St) -> gen_server:reply(From, {error, timeout}), St;
expired(From, {item, Item = #link_item{class = C, bytes = B}}, St = #st{counters = Ref}) ->
  case droppable(C) of
    true ->
      bump_stat(St, dropped_queue, 1),
      gen_server:reply(From, {error, queue_full}),
      St;
    false ->
      force_reserve_ref(Ref, C, B),
      gen_server:reply(From, ok),
      maybe_send(insert_item(Item, St))
  end.

expire_waiters(St = #st{waiters = W}) ->
  Now = now_ms(),
  lists:foldl(fun(C, StAcc) ->
                  {Expired, Keep} = lists:partition(fun({_, _, Deadline}) -> Deadline < Now end,
                                                    queue:to_list(element(C + 1, W))),
                  St1 = StAcc#st{waiters = setelement(C + 1, StAcc#st.waiters, queue:from_list(Keep))},
                  lists:foldl(fun({From, What, _}, S) -> expired(From, What, S) end, St1, Expired)
              end, St, lists:seq(0, ?NUM_CLASSES - 1)).

arm_expiry(St = #st{expire_timer = undefined}) ->
  case all_waiters(St) of
    [] -> St;
    _ -> St#st{expire_timer = erlang:send_after(?LINK_IDLE_EXPIRE_CHECK_MS, self(), expire_waiters)}
  end;
arm_expiry(St) -> St.

force_reserve_ref(Ref, C, B) ->
  counters:add(Ref, C + 1, 1),
  counters:add(Ref, C + 5, B).

%%% ------------------------------------------------------------------
%%% Sending
%%% ------------------------------------------------------------------
maybe_send(St = #st{emu = undefined}) ->
  case can_issue(St) of
    false -> St;
    true ->
      case next_post(St) of
        {none, St2} -> St2;
        {Post, St2} ->
          case pipelinable(Post, St2) of
            true -> maybe_send(issue(Post, St2));
            false -> St2#st{held = Post}
          end
      end
  end;
maybe_send(St) -> emu_pump(St).

%% A request may join requests in flight only when the receiver cannot
%% reorder it with them (cowboy runs the handlers of pipelined requests
%% concurrently). It must hold only data/bulk items (control/fl requests go
%% out when nothing is in flight), and the requests in flight that reach its
%% destinations (overlapping) must allow it:
%%   * none overlaps; or
%%   * it carries only chunks of one message K and the last overlapping entry
%%     of every overlapping request is a chunk of K: K is complete only after
%%     that chunk, which the receiver delivers after everything before it in
%%     its request; or
%%   * it carries only chunks of K, not the last one, and the last overlapping
%%     entry of every overlapping request is a chunk of one other message M:
%%     the rest of K follows by the rule above, after M is complete.
pipelinable(_Post, #st{inflight = Inflight}) when map_size(Inflight) =:= 0 -> true;
pipelinable(#{meta := #{retryable := true}}, _St) -> false;
pipelinable(#{meta := #{dests := Dests, keys := Keys, has_last := HasLast}}, #st{inflight = Inflight}) ->
  case [L || P <- maps:values(Inflight), (L = last_overlap(P, Dests)) =/= none] of
    [] -> true;
    Lasts ->
      case {Keys, lists:usort(Lasts)} of
        {[{chunk, K}], [{chunk, K}]} -> true;
        {[{chunk, _}], [{chunk, _}]} -> not HasLast;
        _ -> false
      end
  end.

%% message key of the last entry of a request in flight reaching Dests
last_overlap(#{meta := #{last := Last}}, Dests) ->
  case lists:max([none | [Hit || D <- Dests, (Hit = maps:get(D, Last, none)) =/= none]]) of
    none -> none;
    {_Index, Key} -> Key
  end.

%% Summary of a request, built once with it (pipelinable/2 runs for a held
%% request on every message the link receives): retryable, its destinations,
%% the message keys of its entries, whether it holds a last chunk, and per
%% destination {Index, MessageKey} of its last entry reaching it.
post_meta([{#link_item{dests = D, class = C}, F, _}]) -> % one entry (most requests when the link keeps up)
  K = chunk_key(F),
  #{retryable => element(C + 1, ?CLASS_RETRIES) > 0, dests => lists:usort(D), keys => [K],
    has_last => F =/= undefined andalso nerlFrame:is_last(F), last => maps:from_keys(D, {1, K})};
post_meta(Entries) ->
  {_, Last, Dests, Keys, HasLast} =
    lists:foldl(fun({#link_item{dests = D}, F, _}, {I, LastAcc, DAcc, KAcc, HL}) ->
                    K = chunk_key(F),
                    Hit = {I, K},
                    {I + 1, lists:foldl(fun(X, M) -> M#{X => Hit} end, LastAcc, D), D ++ DAcc, [K | KAcc],
                     HL orelse (F =/= undefined andalso nerlFrame:is_last(F))}
                end, {1, #{}, [], [], false}, Entries),
  #{retryable => retryable(Entries), dests => lists:usort(Dests), keys => lists:usort(Keys),
    has_last => HasLast, last => Last}.

chunk_key(F = #nerl_frame{src = Src, msg_id = Id}) ->
  case nerlFrame:is_chunk(F) of
    true -> {chunk, {Src, Id}};
    false -> whole
  end;
chunk_key(undefined) -> whole.

%% Room in the window, no request in flight that holds items which may be
%% retried (control/fl), and none issued before the last failure of the
%% connection (it comes back not_processed): a later request must not
%% overtake a request that is sent again.
can_issue(#st{inflight = Inflight, window = Window, conn_epoch = Epoch}) ->
  map_size(Inflight) < Window andalso
    not lists:any(fun(#{retryable := R, epoch := E}) -> R orelse E < Epoch; (_) -> false end, maps:values(Inflight)).

%% Builds the next request: due retries first, then the queues (WRR). While a
%% retry waits for its backoff nothing is issued (order per destination).
%% Post = #{kind => frame | legacy, ...}
next_post(St = #st{retry = [_ | _], retry_at = At}) ->
  case now_ms() >= At of
    true -> retry_post(St);
    false -> {none, arm_retry(St)}
  end;
next_post(St = #st{held = Post}) when Post =/= undefined -> {Post, St#st{held = undefined}};
next_post(St) -> queue_post(St).

%% a re-queued item keeps its key: it stays ahead of everything issued after it
retry_post(St = #st{retry = [{Key, Item} | Rest]}) ->
  St1 = St#st{retry = Rest},
  case Item of
    #link_item{kind = legacy} -> {with_keys(legacy_post(Item), Key), St1};
    #link_item{kind = frame} when St#st.wire =:= legacy -> convert_and_post(Item, St1, Key);
    #link_item{kind = frame, frame = F} -> {with_keys(frame_post([{Item, F, true}]), Key), St1}
  end.

with_keys(Post, undefined) -> Post;
with_keys(Post, Key) -> Post#{keys => [Key]}.

arm_retry(St = #st{retry_timer = undefined, retry_at = At}) ->
  St#st{retry_timer = erlang:send_after(max(0, At - now_ms()), self(), retry_due)};
arm_retry(St) -> St.

queue_post(St) -> collect(St, [], 0, 0).

%% Collects frames for one POST. Acc = [{Item, Frame, LastPartOfMessage}],
%% N = length(Acc)
collect(St, Acc, N, Bytes) ->
  Budget = St#st.max_chunk + 65536,
  case N >= St#st.max_frames orelse Bytes >= Budget of
    true -> finish(Acc, St);
    false ->
      case eligible_queues(St) of
        [] -> finish(Acc, St);
        Eligible ->
          {Q, Wrr} = wrr_pick(Eligible, St#st.wrr, ?WRR_WEIGHTS),
          take(Q, St#st{wrr = Wrr}, Acc, N, Bytes, Budget)
      end
  end.

take(Q, St = #st{cursor = #cursor{queue = Q, item = Item, chunks = [Chunk | More]}}, Acc, N, Bytes, Budget) ->
  FB = chunk_bytes(Chunk),
  case Acc =/= [] andalso Bytes + FB > Budget of
    true -> finish(Acc, St);
    false ->
      case More of
        [] -> {_, St2} = pop(Q, St#st{cursor = undefined}),
              collect(St2, [{Item, Chunk, true} | Acc], N + 1, Bytes + FB);
        _ -> collect(St#st{cursor = #cursor{queue = Q, item = Item, chunks = More}},
                     [{Item, Chunk, false} | Acc], N + 1, Bytes + FB)
      end
  end;
take(Q, St = #st{queues = Queues, wire = Wire, max_chunk = Max}, Acc, N, Bytes, Budget) ->
  {value, {Item, _}} = queue:peek(element(Q + 1, Queues)),
  case Item of
    #link_item{kind = legacy} when Acc =:= [] ->
      {_, St2} = pop(Q, St),
      {legacy_post(Item), St2};
    #link_item{kind = legacy} -> finish(Acc, St);
    #link_item{kind = frame} when Wire =:= legacy, Acc =:= [] ->
      {_, St2} = pop(Q, St),
      convert_and_post(Item, St2, undefined);
    #link_item{kind = frame} when Wire =:= legacy -> finish(Acc, St);
    #link_item{kind = frame, frame = F, header = Header} ->
      PLen = iolist_size(F#nerl_frame.payload),
      case PLen > Max andalso not nerlFrame:is_chunk(F) of
        true -> % start chunking this message
          case Acc =/= [] andalso Bytes + Max + 64 > Budget of
            true -> finish(Acc, St);
            false ->
              Chunks = nerlFrame:chunk(F, Max),
              take(Q, St#st{cursor = #cursor{queue = Q, item = Item, chunks = Chunks}}, Acc, N, Bytes, Budget)
          end;
        false ->
          FB = case Header of undefined -> nerlFrame:frame_bytes(F); _ -> byte_size(Header) + PLen end,
          case Acc =/= [] andalso Bytes + FB > Budget of
            true -> finish(Acc, St);
            false ->
              {_, St2} = pop(Q, St),
              collect(St2, [{Item, F, true} | Acc], N + 1, Bytes + FB)
          end
      end
  end.

chunk_bytes(F = #nerl_frame{payload = P}) -> iolist_size(P) + 40 + byte_size(F#nerl_frame.action) + byte_size(F#nerl_frame.src)
                                             + lists:sum([1 + byte_size(D) || D <- F#nerl_frame.dsts]).

finish([], St) -> {none, St};
finish(Acc, St) -> {frame_post(lists:reverse(Acc)), St}.

frame_post(Entries) ->
  %% a whole message taken from the queue may carry its prebuilt header
  IoData = [case {F, Item} of
              {#nerl_frame{chunk_cnt = 1}, #link_item{header = H}} when is_binary(H) -> [H, F#nerl_frame.payload];
              _ -> nerlFrame:encode(F)
            end || {Item, F, _Last} <- Entries],
  #{kind => frame, entries => Entries, body => IoData, meta => post_meta(Entries)}.

legacy_post(Item) ->
  Entries = [{Item, undefined, true}],
  #{kind => legacy, entries => Entries, item => Item, meta => post_meta(Entries)}.

%% a request holding items that may be retried (control/fl)
retryable(Entries) -> lists:any(fun({#link_item{class = C}, _, _}) -> element(C + 1, ?CLASS_RETRIES) > 0 end, Entries).

%% frame item on a legacy link: whole frames are converted, forwarded chunks
%% are reassembled first (nothing to send until the message is complete)
convert_and_post(Item = #link_item{frame = F}, St = #st{peer = Peer, key = Key}, PostKey) ->
  case nerlFrame:is_chunk(F) of
    false -> legacy_or_next(nerlTransport:frame_to_legacy(Peer, Item, F), F, St, PostKey);
    true ->
      RKey = {link, Key, F#nerl_frame.src, F#nerl_frame.msg_id},
      case nerlFrameReassembler:add(RKey, F) of
        {complete, Payload} ->
          %% the reassembled payload is already inflated
          Whole = F#nerl_frame{flags = F#nerl_frame.flags band (bnot (?FRAME_FLAG_CHUNK bor ?FRAME_FLAG_ZLIB)),
                               chunk_idx = 0, chunk_cnt = 1, total_len = byte_size(Payload), payload = Payload},
          legacy_or_next(nerlTransport:frame_to_legacy(Peer, Item, Whole), F, St, PostKey);
        {error, {inflate_failed, Reason}} -> legacy_or_next({error, Reason}, F, St, PostKey);
        _ -> next_post(St)
      end
  end.

%% a message whose ZLIB payload cannot be inflated is dropped and counted
legacy_or_next({error, Reason}, F, St, _PostKey) ->
  ?LOG_ERROR("message ~p/~p not converted for a legacy peer, payload not inflated: ~p",
             [F#nerl_frame.src, F#nerl_frame.msg_id, Reason]),
  nerlTransport:count(?STAT_FRAMES_INFLATE_FAILED),
  next_post(St);
legacy_or_next(LegacyItem, _F, St, PostKey) -> {with_keys(legacy_post(LegacyItem), PostKey), St}.

%%% ------------------------------------------------------------------
%%% Link emulation (stage C)
%%% ------------------------------------------------------------------
emu_init(undefined, _Seed, _Key, _Peer) -> undefined;
emu_init(Props, Seed, Key, Peer) ->
  #{latencyMs := Lat, jitterMs := Jit, bandwidthKbps := Kbps, lossPct := Loss, queuePkts := QPkts,
    lossClasses := LossClasses} = Props,
  case Lat == 0 andalso Jit == 0 andalso Kbps == 0 andalso Loss == 0 andalso QPkts == 0 of
    true -> undefined;
    false ->
      Edge = case Key of
               {Origin, _H, _P} -> {Origin, Peer};
               _ -> Key
             end,
      #{lat_us => Lat * 1000, jit_us => Jit * 1000,
        rate => Kbps * 125 / 1000000, % bytes per microsecond (0 = unlimited)
        loss => Loss / 100, queue_pkts => QPkts,
        loss_classes => [C || C <- lists:seq(0, ?NUM_CLASSES - 1), lists:member(element(C + 1, ?CLASS_NAMES), LossClasses)],
        rng => rand:seed_s(exsss, {Seed, erlang:phash2(Edge), ?LINK_EMU_SEED_SALT}),
        tokens => 0.0, t_tokens => now_us(), last_delivery => now_us(), % monotonic time may be negative
        hold => undefined, hold_timer => undefined, lost => #{}}
  end.

%% queuePkts: the emulated link buffer drops data/bulk beyond its size
accept_item(Item = #link_item{class = C, bytes = B}, St = #st{emu = #{queue_pkts := QP}, lens = Lens, counters = Ref})
  when QP > 0 ->
  case droppable(C) andalso lists:sum(tuple_to_list(Lens)) >= QP of
    true ->
      counters:sub(Ref, C + 1, 1),
      counters:sub(Ref, C + 5, B),
      bump_stat(St, dropped_queue, 1),
      St;
    false -> insert_item(Item, St)
  end;
accept_item(Item, St) -> insert_item(Item, St).

%% delivered messages to the connection, then the next message to the bucket
emu_pump(St0) ->
  St = issue_released(St0),
  Backlog = queue:len(St#st.delayline) + queue:len(St#st.released),
  case St#st.emu of
    #{hold := undefined} when Backlog < ?LINK_EMU_MAX_BACKLOG ->
      case next_post(St) of
        {none, St2} -> St2;
        {Post, St2} -> emu_pump(emu_admit(Post#{t_pick => now_us()}, St2))
      end;
    _ -> St % waiting for tokens, or the connection is behind the emulated link
  end.

issue_released(St = #st{released = R}) ->
  case can_issue(St) andalso queue:peek(R) of
    {value, Post} ->
      case pipelinable(Post, St) of
        true -> issue_released(issue(Post, St#st{released = queue:drop(R)}));
        false -> St
      end;
    _ -> St
  end.

%% token bucket: depart now or hold until the bucket has the message's bytes
emu_admit(Post, St = #st{emu = Emu = #{rate := Rate}}) when Rate == 0 -> emu_depart(Post, St#st{emu = Emu});
emu_admit(Post, St = #st{emu = Emu = #{rate := Rate, tokens := Tokens0, t_tokens := T0}}) ->
  Now = now_us(),
  Bytes = post_bytes(Post),
  Burst = max(Bytes, ?LINK_EMU_MIN_BURST_BYTES),
  Tokens = min(Burst, Tokens0 + (Now - T0) * Rate),
  Emu1 = Emu#{tokens => Tokens, t_tokens => Now},
  case Tokens >= Bytes of
    true -> emu_depart(Post, St#st{emu = Emu1});
    false ->
      WaitMs = ceil((Bytes - Tokens) / Rate / 1000),
      Timer = erlang:send_after(max(1, WaitMs), self(), emu_tokens),
      St#st{emu = Emu1#{hold => Post, hold_timer => Timer}}
  end.

%% the message leaves the bucket: loss decision, then the delay line
emu_depart(Post = #{entries := [{Item, F, Last} | _]}, St = #st{emu = Emu0}) ->
  Emu = consume_tokens(Post, Emu0),
  #{loss := Loss, loss_classes := LossClasses, rng := Rng0, lost := Lost} = Emu,
  #link_item{class = C} = Item,
  MsgKey = case F of
             #nerl_frame{msg_id = Id, src = Src} -> {Src, Id};
             undefined -> undefined
           end,
  FirstPart = F =:= undefined orelse F#nerl_frame.chunk_idx =:= 0,
  {IsLost, Rng1} =
    case FirstPart of
      false -> {maps:is_key(MsgKey, Lost), Rng0}; % later chunks follow the first one
      true when Loss > 0 ->
        case lists:member(C, LossClasses) of
          true -> {R, Rng} = rand:uniform_s(Rng0), {R < Loss, Rng};
          false -> {false, Rng0}
        end;
      true -> {false, Rng0}
    end,
  Lost2 = case {IsLost, Last} of
            {true, false} -> Lost#{MsgKey => true};
            {_, true} -> maps:remove(MsgKey, Lost);
            _ -> Lost
          end,
  Emu2 = Emu#{rng => Rng1, lost => Lost2},
  case IsLost of
    true ->
      FirstPart andalso bump_stat(St, dropped_loss, 1),
      St#st{emu = Emu2};
    false -> emu_delay(Post, St#st{emu = Emu2})
  end.

consume_tokens(_Post, Emu = #{rate := Rate}) when Rate == 0 -> Emu;
consume_tokens(Post, Emu = #{tokens := Tokens, t_tokens := T0, rate := Rate}) ->
  Now = now_us(),
  Bytes = post_bytes(Post),
  Burst = max(Bytes, ?LINK_EMU_MIN_BURST_BYTES),
  Refilled = min(Burst, Tokens + (Now - T0) * Rate),
  Emu#{tokens => max(0.0, Refilled - Bytes), t_tokens => Now}.

emu_delay(Post, St = #st{emu = Emu = #{lat_us := Lat, jit_us := Jit, rng := Rng0, last_delivery := Prev},
                         delayline = DL}) ->
  Now = now_us(),
  {Jitter, Rng1} = case Jit > 0 of
                     true -> {U, R} = rand:uniform_s(Rng0), {(2 * U - 1) * Jit, R};
                     false -> {0, Rng0}
                   end,
  Delivery = max(Now + max(0, round(Lat + Jitter)), Prev),
  bump_stat(St, emu_delay_us_total, Delivery - maps:get(t_pick, Post, Now)),
  St1 = St#st{emu = Emu#{rng => Rng1, last_delivery => Delivery}, delayline = queue:in({Delivery, Post}, DL)},
  case Delivery =< Now of
    true -> emu_release(St1);
    false -> arm_delay(St1)
  end.

%% messages whose delivery time has come go to the connection, in order
emu_release(St = #st{delayline = DL, released = R}) ->
  Now = now_us(),
  case queue:peek(DL) of
    {value, {Delivery, Post}} when Delivery =< Now + ?LINK_EMU_TIMER_SLACK_US ->
      emu_release(St#st{delayline = queue:drop(DL), released = queue:in(Post, R)});
    _ -> arm_delay(St)
  end.

arm_delay(St = #st{delay_timer = undefined, delayline = DL}) ->
  case queue:peek(DL) of
    {value, {Delivery, _}} ->
      Ms = max(0, round((Delivery - now_us()) / 1000)), % timers have 1 ms resolution
      St#st{delay_timer = erlang:send_after(Ms, self(), emu_release)};
    empty -> St
  end;
arm_delay(St) -> St.

post_bytes(#{kind := frame, body := IoData}) -> iolist_size(IoData);
post_bytes(#{kind := legacy, item := #link_item{body = Body}}) -> iolist_size(to_iodata(Body)).

issue(Post0 = #{kind := Kind, entries := Entries}, St0 = #st{url_base = Base, conn = Conn, post_seq = Seq0}) ->
  Seq = Seq0 + 1,
  St = St0#st{post_seq = Seq},
  Post = Post0#{seq => Seq, retryable => map_get(retryable, map_get(meta, Post0)), epoch => St#st.conn_epoch,
                keys => maps:get(keys, Post0, [{Seq, I} || I <- lists:seq(1, length(Entries))])},
  {Path, CType, Body} =
    case Kind of
      frame -> {?FRAME_PATH, ?FRAME_CONTENT_TYPE, maps:get(body, Post)}; % iolist: httpc sends it without a copy
      legacy ->
        #link_item{path = P, ctype = CT, body = B} = maps:get(item, Post),
        {P, CT, case Conn of {raw, _} -> to_iodata(B); {httpc, _} -> to_body(B) end}
    end,
  Sent = case Conn of
           {raw, ConnPid} ->
             ReqRef = make_ref(),
             ConnPid ! {request, ReqRef, St#st.conn_epoch, Path, CType, Body},
             {ok, ReqRef};
           {httpc, Profile} ->
             Request = {Base ++ Path, [], CType, Body},
             HttpOpts = [{timeout, ?LINK_HTTP_REQUEST_TIMEOUT_MS}, {connect_timeout, ?LINK_HTTP_CONNECT_TIMEOUT_MS}],
             httpc:request(post, Request, HttpOpts, [{sync, false}, {receiver, self()}, {body_format, binary}], Profile)
         end,
  case Sent of
    {ok, ReqId} ->
      St#st{inflight = (St#st.inflight)#{ReqId => Post#{bytes => iolist_size(Body), t0 => erlang:monotonic_time(microsecond)}}};
    {error, Reason} ->
      complete(Post#{bytes => iolist_size(Body), t0 => erlang:monotonic_time(microsecond)}, {error, Reason}, St)
  end.

to_iodata(B) when is_binary(B) -> B;
to_iodata(L) when is_list(L) ->
  try iolist_size(L) of _ -> L
  catch error:badarg -> unicode:characters_to_binary(L)
  end;
to_iodata(A) when is_atom(A) -> atom_to_binary(A).

to_body(B) when is_binary(B) -> B;
to_body(L) when is_list(L) ->
  try iolist_to_binary(L)
  catch error:badarg -> unicode:characters_to_binary(L)
  end;
to_body(A) when is_atom(A) -> atom_to_binary(A).

%%% ------------------------------------------------------------------
%%% Completion
%%% ------------------------------------------------------------------
complete_req(ReqId, Result, St = #st{inflight = Inflight}) ->
  case maps:take(ReqId, Inflight) of
    {Post, Inflight2} -> complete(Post, Result, St#st{inflight = Inflight2});
    error -> St
  end.

complete(Post = #{entries := Entries, keys := Keys, bytes := Bytes, t0 := T0}, Result, St) ->
  Code = case Result of
           {{_, C, _}, _Headers, _Body} -> C;
           {error, _} -> error
         end,
  case Code of
    C2 when is_integer(C2), C2 >= 200, C2 < 300 ->
      Done = length([x || {_, _, true} <- Entries]),
      bump_stat(St, msgs_sent, Done),
      bump_stat(St, bytes_sent, Bytes),
      bump_stat(St, send_us_total, erlang:monotonic_time(microsecond) - T0),
      St;
    error when Result =:= {error, not_processed} ->
      %% never processed by the peer (closed before reading it): send again
      %% now, ahead of everything issued after it
      Items = [case F of
                 undefined -> Item;
                 _ -> Item#link_item{frame = F, header = undefined}
               end || {Item, F, _Last} <- Entries],
      bump_stat(St, retries, length(Items)),
      St#st{retry = requeue(lists:zip(Keys, Items), St#st.retry), retry_at = min(St#st.retry_at, now_ms())};
    404 when map_get(kind, Post) =:= frame ->
      downgrade(Post, St);
    C4 when is_integer(C4), C4 >= 400, C4 < 500 ->
      ?LOG_WARNING("link ~p -> ~s: HTTP ~p, ~p message(s) dropped", [St#st.key, St#st.peer, C4, length(Entries)]),
      bump_stat(St, failed, length(Entries)),
      St;
    _ -> % 5xx or transport error: retry what may be retried
      retry_or_fail(lists:zip(Keys, Entries), Result, St)
  end.

%% merges re-queued {Key, Item} (ascending keys) into the retry list: issue order
requeue(Keyed, Retry) -> lists:keymerge(1, Retry, Keyed).

retry_or_fail(KeyedEntries, Result, St) ->
  {Retry, Failed} =
    lists:foldr(fun({Key, {Item = #link_item{class = C, retries = R}, F, _Last}}, {RAcc, FAcc}) ->
                    case R < element(C + 1, ?CLASS_RETRIES) of
                      true ->
                        Retried = case F of
                                    undefined -> Item#link_item{retries = R + 1};
                                    _ -> Item#link_item{retries = R + 1, frame = F, header = undefined,
                                                        bytes = iolist_size(F#nerl_frame.payload)}
                                  end,
                        {[{Key, Retried} | RAcc], FAcc};
                      false -> {RAcc, FAcc + 1}
                    end
                end, {[], 0}, KeyedEntries),
  Failed > 0 andalso
    ?LOG_WARNING("link ~p -> ~s failed (~p): ~p message(s) dropped", [St#st.key, St#st.peer, Result, Failed]),
  bump_stat(St, failed, Failed),
  bump_stat(St, retries, length(Retry)),
  case Retry of
    [] -> St;
    _ ->
      Attempt = lists:max([R || {_, #link_item{retries = R}} <- Retry]),
      arm_retry(St#st{retry = requeue(Retry, St#st.retry), retry_at = now_ms() + Attempt * ?RETRY_BACKOFF_MS,
                      retry_timer = cancel_timer(St#st.retry_timer)})
  end.

cancel_timer(undefined) -> undefined;
cancel_timer(T) -> erlang:cancel_timer(T), undefined.

%% 404 on /nerlFrame: the peer has no frame route. Legacy for good; the
%% messages of the failed post (and a message being chunked) are re-sent as
%% legacy requests ahead of the queues. Frame posts pipelined behind the first
%% one fail the same way: a message chunked here is re-sent once (seen).
downgrade(#{entries := Entries, keys := Keys, seq := Seq}, St = #st{key = Key, peer = Peer}) ->
  St#st.downgraded orelse
    begin
      ?LOG_NOTICE("link ~p -> ~s: peer has no /~s route, using legacy requests", [Key, Peer, ?FRAME_PATH]),
      nerlTransport:count(?STAT_LINK_DOWNGRADES)
    end,
  {Items, Seen} =
    lists:foldl(fun({K, {Item = #link_item{frame = Whole}, F, _Last}}, {Acc, SeenAcc}) ->
                    MsgKey = {F#nerl_frame.src, F#nerl_frame.msg_id},
                    case nerlFrame:is_chunk(Whole) of
                      true -> {[{K, Item#link_item{frame = F}} | Acc], SeenAcc}; % forwarded chunk: reassembled later
                      false ->
                        case lists:member(MsgKey, SeenAcc) of
                          true -> {Acc, SeenAcc};
                          false -> {[{K, Item} | Acc], [MsgKey | SeenAcc]} % whole message (chunked here or not)
                        end
                    end
                end, {[], St#st.downgrade_seen}, lists:zip(Keys, Entries)),
  %% a message whose chunking started is re-sent whole: drop its cursor
  {Items2, Seen2, St2} =
    case St#st.cursor of
      #cursor{queue = Q, item = CItem = #link_item{frame = CF}} ->
        {_, S} = pop(Q, St#st{cursor = undefined}),
        CKey = {CF#nerl_frame.src, CF#nerl_frame.msg_id},
        case lists:member(CKey, Seen) of
          true -> {Items, Seen, S};
          false -> {[{{Seq, length(Entries) + 1}, CItem} | Items], [CKey | Seen], S}
        end;
      undefined -> {Items, Seen, St}
    end,
  St2#st{wire = legacy, downgraded = true, downgrade_seen = Seen2,
         retry = requeue(lists:reverse(Items2), St2#st.retry), retry_at = min(St2#st.retry_at, now_ms())}.

%%% ------------------------------------------------------------------
%%% Minimal HTTP/1.1 client (connection process of a link to an entity)
%%% {request, Ref, Epoch, Path, ContentType, Body}
%%%   -> owner ! {http_batch, Epoch, [{Ref, Result}]}
%%% Result = {{"HTTP/1.1", Code, Reason}, Headers, Body} | {error, Reason}
%%% sent: requests written and not answered yet, oldest first: {Ref, Reused}
%%% ------------------------------------------------------------------
start_conn(Host, Port, Window) ->
  Owner = self(),
  spawn_link(fun() -> conn_loop(#{owner => Owner, host => Host, port => Port, window => Window,
                                  sock => undefined, buf => <<>>, sent => queue:new(), epoch => 0, replies => []}) end).

conn_loop(C = #{sent := Sent, window := Window, sock := Sock}) ->
  Outstanding = queue:len(Sent),
  C2 = if
         Outstanding >= Window -> conn_read(C);
         Outstanding > 0 ->
           %% more requests may be pipelined while the oldest response is awaited
           receive
             {request, Ref, Epoch, Path, CType, Body} -> conn_send(C, Ref, Epoch, Path, CType, Body)
           after 0 -> conn_await(C)
           end;
         true ->
           %% idle: close the connection before the peer does
           Idle = case Sock of
                    undefined -> infinity;
                    _ -> ?LINK_KEEP_ALIVE_TIMEOUT_MS
                  end,
           receive
             {request, Ref, Epoch, Path, CType, Body} -> conn_send(C, Ref, Epoch, Path, CType, Body)
           after Idle -> conn_close(C)
           end
       end,
  conn_loop(conn_flush(C2)).

%% A request the link issued before it learned of the last failure of the
%% socket (older epoch) is not written: requests failed before it are sent
%% again first. Reused: the socket was open with nothing in flight, so the
%% peer may have closed it while it was idle. A write that fails while the
%% oldest request in flight went out on a reused socket (no byte of its
%% response read yet) means none of them reached the peer.
conn_send(C = #{epoch := Current}, Ref, Epoch, _Path, _CType, _Body) when Epoch < Current ->
  conn_reply(C, Ref, {error, not_processed});
conn_send(C = #{sock := Sock0, sent := Sent0}, Ref, _Epoch, Path, CType, Body) ->
  Reused = Sock0 =/= undefined andalso queue:is_empty(Sent0),
  case conn_connect(C) of
    {ok, C1 = #{sock := Sock, host := Host, port := Port}} ->
      Request = [<<"POST /">>, Path, <<" HTTP/1.1\r\nhost: ">>, Host, $:, integer_to_list(Port),
                 <<"\r\ncontent-type: ">>, CType, <<"\r\ncontent-length: ">>, integer_to_list(iolist_size(Body)),
                 <<"\r\n\r\n">>, Body],
      Sent = queue:in({Ref, Reused}, Sent0),
      case gen_tcp:send(Sock, Request) of
        ok -> C1#{sent => Sent};
        {error, Reason} ->
          {value, {_, HeadReused}} = queue:peek(Sent),
          case HeadReused andalso ?IS_STALE_CONN(Reason) of
            true -> conn_fail(C1#{sent => Sent}, not_processed);
            false -> conn_fail(C1#{sent => Sent}, {send_failed, Reason})
          end
      end;
    {error, Reason, C1} -> conn_reply(C1, Ref, {error, {connect_failed, Reason}})
  end.

conn_connect(C = #{sock := undefined, host := Host, port := Port}) ->
  Opts = [binary, {active, false}, {packet, raw}, {nodelay, true}, {keepalive, true},
          {sndbuf, ?LINK_SOCKET_BUFFER_BYTES}, {recbuf, ?LINK_SOCKET_BUFFER_BYTES},
          {send_timeout, ?LINK_HTTP_REQUEST_TIMEOUT_MS}, {send_timeout_close, true},
          %% user-level receive buffer of the driver: responses are small (recbuf
          %% would size it to 4 MB, allocated for every read)
          {buffer, ?LINK_RECV_BUFFER_BYTES}],
  case gen_tcp:connect(Host, Port, Opts, ?LINK_HTTP_CONNECT_TIMEOUT_MS) of
    {ok, Sock} -> {ok, C#{sock => Sock}};
    {error, Reason} -> {error, Reason, C}
  end;
conn_connect(C) -> {ok, C}.

%% Waits for the first bytes of the oldest response, or for a request to
%% pipeline meanwhile. The socket stays in raw passive mode: the first bytes
%% come as one message in active mode ({active, once}); if a request comes
%% first, they may still arrive and wait in the mailbox for conn_read/1 (the
%% socket is never re-armed meanwhile). Bytes of a response read with the one
%% before it (pipelining) are already in the buffer.
conn_await(C = #{buf := Buf}) when Buf =/= <<>> -> conn_read(C, none);
conn_await(C = #{sock := Sock}) ->
  receive
    {tcp, Sock, _} = Pending -> conn_read(C, Pending);
    {tcp_closed, Sock} = Pending -> conn_read(C, Pending);
    {tcp_error, Sock, _} = Pending -> conn_read(C, Pending)
  after 0 ->
    case inet:setopts(Sock, [{active, once}]) of
      ok ->
        receive
          {request, Ref, Epoch, Path, CType, Body} ->
            _ = inet:setopts(Sock, [{active, false}]),
            conn_send(C, Ref, Epoch, Path, CType, Body);
          {tcp, Sock, _} = First -> conn_read(C, First);
          {tcp_closed, Sock} = First -> conn_read(C, First);
          {tcp_error, Sock, _} = First -> conn_read(C, First)
        after ?LINK_HTTP_REQUEST_TIMEOUT_MS -> conn_read(C, {tcp_error, Sock, timeout})
        end;
      {error, Reason} -> conn_read(C, {tcp_error, Sock, Reason})
    end
  end.

%% reads the response of the oldest request in flight
conn_read(C = #{sock := Sock}) ->
  First = receive
            {tcp, Sock, _} = M -> M;
            {tcp_closed, Sock} = M -> M;
            {tcp_error, Sock, _} = M -> M
          after 0 -> none
          end,
  conn_read(C, First).

conn_read(C = #{sock := Sock, sent := Sent, buf := Buf}, First) ->
  {{value, {Ref, Reused}}, Rest} = queue:out(Sent),
  C1 = C#{sent => Rest, buf => <<>>},
  case conn_response(Sock, Buf, First) of
    {ok, {_, 408, _}, _Headers, _Body, _KeepAlive, _More} when Reused ->
      %% cowboy closing the idle connection as the request arrived
      conn_fail(conn_reply(C1, Ref, {error, not_processed}), not_processed);
    {ok, Status, Headers, Body, KeepAlive, More} ->
      C2 = conn_reply(C1#{buf => More}, Ref, {Status, Headers, Body}),
      case KeepAlive of
        true -> C2;
        false -> conn_fail(C2, not_processed) % pipelined requests after "connection: close"
      end;
    {error, {no_response, Reason}} when Reused, ?IS_STALE_CONN(Reason) ->
      %% the peer had closed the idle connection: neither this request nor
      %% any pipelined after it reached it
      conn_fail(conn_reply(C1, Ref, {error, not_processed}), not_processed);
    {error, {no_response, Reason}} -> conn_fail(conn_reply(C1, Ref, {error, Reason}), Reason);
    {error, Reason} -> conn_fail(conn_reply(C1, Ref, {error, Reason}), Reason)
  end.

%% Parses one response from the buffer (Buf, plus First: the bytes received in
%% active mode, or none), reading more with recv when it ends early; the
%% status line and the headers are parsed with erlang:decode_packet/3, not by
%% the socket (no port call per header line). Returns the bytes after the
%% response (the start of the next pipelined response).
conn_response(Sock, Buf, First) ->
  case First of
    none -> conn_status(Sock, Buf);
    {tcp, Sock, Data} -> conn_status(Sock, <<Buf/binary, Data/binary>>); % the socket is passive again
    {tcp_closed, Sock} when Buf =:= <<>> -> {error, {no_response, closed}}; % not a byte of the response
    {tcp_error, Sock, Reason} when Buf =:= <<>> -> {error, {no_response, Reason}};
    {tcp_closed, Sock} -> conn_status(Sock, Buf);
    {tcp_error, Sock, _} -> conn_status(Sock, Buf)
  end.

conn_status(Sock, Buf) ->
  case erlang:decode_packet(http_bin, Buf, []) of
    {ok, {http_response, {VMaj, VMin}, Code, Reason}, Rest} ->
      case conn_headers(Sock, Rest, []) of
        {ok, Headers, AfterHeaders} ->
          KeepAlive = conn_keep_alive({VMaj, VMin}, Headers),
          case conn_body(Sock, Headers, KeepAlive, AfterHeaders) of
            {ok, Body, KeepAlive2, More} ->
              {ok, {"HTTP/" ++ integer_to_list(VMaj) ++ "." ++ integer_to_list(VMin), Code, binary_to_list(Reason)},
               Headers, Body, KeepAlive2, More};
            {error, _} = Err -> Err
          end;
        {error, _} = Err -> Err
      end;
    {ok, Other, _} -> {error, {bad_response, Other}};
    {more, _} ->
      case conn_recv(Sock, 0) of
        {ok, Data} -> conn_status(Sock, <<Buf/binary, Data/binary>>);
        {error, Reason} when Buf =:= <<>> -> {error, {no_response, Reason}}; % not a byte of the response
        {error, _} = Err -> Err
      end;
    {error, Reason} -> {error, {bad_response, Reason}}
  end.

conn_headers(Sock, Buf, Acc) ->
  case erlang:decode_packet(httph_bin, Buf, []) of
    {ok, {http_header, _, Name, _, Value}, Rest} -> conn_headers(Sock, Rest, [{header_name(Name), Value} | Acc]);
    {ok, http_eoh, Rest} -> {ok, lists:reverse(Acc), Rest};
    {ok, Other, _} -> {error, {bad_header, Other}};
    {more, _} ->
      case conn_recv(Sock, 0) of
        {ok, Data} -> conn_headers(Sock, <<Buf/binary, Data/binary>>, Acc);
        {error, _} = Err -> Err
      end;
    {error, Reason} -> {error, {bad_header, Reason}}
  end.

conn_recv(Sock, Len) -> gen_tcp:recv(Sock, Len, ?LINK_HTTP_REQUEST_TIMEOUT_MS).

%% the headers Nerlnet looks at and the ones cowboy sends: no lowercase
%% conversion per response
header_name('Content-Length') -> <<"content-length">>;
header_name('Content-Type') -> <<"content-type">>;
header_name('Connection') -> <<"connection">>;
header_name('Transfer-Encoding') -> <<"transfer-encoding">>;
header_name('Date') -> <<"date">>;
header_name('Server') -> <<"server">>;
header_name(Name) when is_atom(Name) -> string:lowercase(atom_to_binary(Name));
header_name(Name) -> string:lowercase(Name).

conn_keep_alive({1, 1}, Headers) -> not header_has(<<"connection">>, <<"close">>, Headers);
conn_keep_alive(_, Headers) -> header_has(<<"connection">>, <<"keep-alive">>, Headers).

header_has(Name, Token, Headers) ->
  case lists:keyfind(Name, 1, Headers) of
    {_, V} -> binary:match(string:lowercase(V), Token) =/= nomatch;
    false -> false
  end.

conn_body(Sock, Headers, KeepAlive, Buf) ->
  case {lists:keyfind(<<"content-length">>, 1, Headers), header_has(<<"transfer-encoding">>, <<"chunked">>, Headers)} of
    {_, true} -> conn_chunked(Sock, Buf, [], KeepAlive);
    {{_, LenBin}, false} ->
      case content_length(LenBin) of
        {ok, Len} ->
          case conn_take(Sock, Len, Buf) of
            {ok, Body, More} -> {ok, Body, KeepAlive, More};
            {error, _} = Err -> Err
          end;
        error -> {error, {bad_content_length, LenBin}}
      end;
    {false, false} -> conn_until_close(Sock, [Buf]) % body delimited by the end of the connection
  end.

content_length(LenBin) ->
  try binary_to_integer(trim_ows(LenBin)) of
    Len when Len >= 0 -> {ok, Len};
    _ -> error
  catch error:badarg -> error
  end.

%% optional white space around a header value
trim_ows(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t -> trim_ows(Rest);
trim_ows(Bin) -> trim_ows_end(Bin, byte_size(Bin)).

trim_ows_end(Bin, 0) -> Bin;
trim_ows_end(Bin, N) ->
  case binary:at(Bin, N - 1) of
    C when C =:= $\s; C =:= $\t -> trim_ows_end(Bin, N - 1);
    _ -> binary:part(Bin, 0, N)
  end.

%% the first Len bytes of the buffer, read from the socket when it holds fewer
conn_take(_Sock, Len, Buf) when byte_size(Buf) >= Len ->
  <<Body:Len/binary, More/binary>> = Buf,
  {ok, Body, More};
conn_take(Sock, Len, Buf) ->
  case conn_recv(Sock, Len - byte_size(Buf)) of
    {ok, Data} -> {ok, <<Buf/binary, Data/binary>>, <<>>};
    {error, _} = Err -> Err
  end.

%% a line ending with CRLF from the buffer (chunk sizes, trailers)
conn_line(Sock, Buf) ->
  case binary:split(Buf, <<"\r\n">>) of
    [Line, Rest] -> {ok, Line, Rest};
    [_] ->
      case conn_recv(Sock, 0) of
        {ok, Data} -> conn_line(Sock, <<Buf/binary, Data/binary>>);
        {error, _} = Err -> Err
      end
  end.

conn_chunked(Sock, Buf, Acc, KeepAlive) ->
  case conn_line(Sock, Buf) of
    {ok, Line, Rest} ->
      [SizeHex | _] = binary:split(trim_ows(Line), <<";">>),
      case catch binary_to_integer(trim_ows(SizeHex), 16) of
        0 ->
          case conn_trailer(Sock, Rest) of
            {ok, More} -> {ok, iolist_to_binary(lists:reverse(Acc)), KeepAlive, More};
            {error, _} = Err -> Err
          end;
        Size when is_integer(Size), Size > 0 ->
          case conn_take(Sock, Size + 2, Rest) of
            {ok, <<Chunk:Size/binary, _CRLF/binary>>, More} -> conn_chunked(Sock, More, [Chunk | Acc], KeepAlive);
            {error, _} = Err -> Err
          end;
        _ -> {error, {bad_chunk_size, Line}}
      end;
    {error, _} = Err -> Err
  end.

conn_trailer(Sock, Buf) ->
  case conn_line(Sock, Buf) of
    {ok, <<>>, More} -> {ok, More};
    {ok, _TrailerField, More} -> conn_trailer(Sock, More);
    {error, _} = Err -> Err
  end.

conn_until_close(Sock, Acc) ->
  case conn_recv(Sock, 0) of
    {ok, Data} -> conn_until_close(Sock, [Data | Acc]);
    {error, closed} -> {ok, iolist_to_binary(lists:reverse(Acc)), false, <<>>};
    {error, _} = Err -> Err
  end.

%% results are collected during one step of conn_loop/1 and sent together
conn_reply(C = #{replies := Replies}, Ref, Result) ->
  C#{replies => [{Ref, Result} | Replies]}.

conn_flush(C = #{replies := []}) -> C;
conn_flush(C = #{owner := Owner, replies := Replies, epoch := Epoch}) ->
  Owner ! {http_batch, Epoch, lists:reverse(Replies)},
  C#{replies => []}.

%% socket unusable: requests still in flight fail, reconnect on the next
%% request; requests issued before the link learns of it are not written
conn_fail(C = #{sent := Sent, epoch := Epoch}, Reason) ->
  Result = case Reason of
             not_processed -> {error, not_processed};
             _ -> {error, {connection_lost, Reason}}
           end,
  C1 = lists:foldl(fun({Ref, _}, Acc) -> conn_reply(Acc, Ref, Result) end,
                   C#{sent => queue:new(), epoch => Epoch + 1}, queue:to_list(Sent)),
  conn_close(C1).

conn_close(C = #{sock := undefined}) -> C#{buf => <<>>};
conn_close(C = #{sock := Sock}) ->
  catch gen_tcp:close(Sock),
  conn_flush_socket(Sock),
  C#{sock => undefined, buf => <<>>}.

%% socket messages of active mode left for a closed socket
conn_flush_socket(Sock) ->
  receive
    {tcp, Sock, _} -> conn_flush_socket(Sock);
    {tcp_closed, Sock} -> conn_flush_socket(Sock);
    {tcp_error, Sock, _} -> conn_flush_socket(Sock)
  after 0 -> ok
  end.

%%% ------------------------------------------------------------------
%%% Statistics (K11): 'link.<peer>.<stat>' in the sending entity's stats ETS
%%% ------------------------------------------------------------------

%% @doc Statistics key of a link stat.
-spec stat_key(binary() | atom() | string(), atom()) -> atom().
stat_key(Peer, Stat) ->
  binary_to_atom(iolist_to_binary(["link.", to_str(Peer), ".", atom_to_list(Stat)])).

bump_stat(_St, _Stat, 0) -> ok;
bump_stat(#st{stats_ets = undefined}, _Stat, _N) -> ok;
bump_stat(#st{stats_ets = Ets, stat_keys = Keys}, Stat, N) -> bump(Ets, maps:get(Stat, Keys), N).

set_stat(#st{stats_ets = undefined}, _Stat, _V) -> ok;
set_stat(#st{stats_ets = Ets, stat_keys = Keys}, Stat, V) ->
  catch ets:insert(Ets, {maps:get(Stat, Keys), V}),
  ok.

bump(Ets, Key, N) ->
  catch ets:update_counter(Ets, Key, N, {Key, 0}),
  ok.

info_map(St = #st{lens = Lens, inflight = Inflight}) ->
  #{key => St#st.key, peer => St#st.peer, wire => St#st.wire, downgraded => St#st.downgraded,
    queue_lens => tuple_to_list(Lens), inflight => map_size(Inflight), retry => length(St#st.retry),
    held => St#st.held =/= undefined,
    waiters => length(all_waiters(St)), queue_max => St#st.queue_max,
    reserved => [counters:get(St#st.counters, I) || I <- lists:seq(1, ?NUM_CLASSES)],
    emulated => St#st.emu =/= undefined,
    delay_line => queue:len(St#st.delayline) + queue:len(St#st.released)}.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
now_ms() -> erlang:monotonic_time(millisecond).
now_us() -> erlang:monotonic_time(microsecond).

to_str(A) when is_atom(A) -> atom_to_list(A);
to_str(B) when is_binary(B) -> binary_to_list(B);
to_str(L) when is_list(L) -> L;
to_str(T) -> lists:flatten(io_lib:format("~p", [T])).
