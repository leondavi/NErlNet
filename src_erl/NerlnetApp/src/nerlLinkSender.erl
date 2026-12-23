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
%%% persistent socket, request bodies written as iolists (no copy), up to
%%% `pipelining` requests in flight, replies delivered as httpc-style
%%% {http, {Ref, Result}} messages. The apiServer (Python) is reached through a
%%% private httpc profile, which handles any HTTP server behaviour.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLinkSender).
-author("David Leon").

-behaviour(gen_server).

-include("nerl_tools.hrl").
-include("nerlTransport.hrl").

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
             retry = [] :: [#link_item{}], retry_at = 0 :: integer(), retry_timer = undefined,
             inflight = #{} :: map(), window = 1 :: pos_integer(),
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
  Pipelining = max(1, maps:get(pipelining, Opts, 1)),
  Conn = case Peer of
           <<?API_SERVER_STR>> -> {httpc, start_profile(Key, Pipelining)};
           _ -> {raw, start_conn(Host, Port, Pipelining)}
         end,
  StatsEts = maps:get(stats_ets, Opts, undefined),
  Emu = emu_init(maps:get(link_props, Opts, undefined), maps:get(seed, Opts, 0), Key, Peer),
  {ok, #st{key = Key, peer = Peer, host = Host, port = Port,
           url_base = "http://" ++ Host ++ ":" ++ integer_to_list(Port) ++ "/",
           conn = Conn, wire = maps:get(wire, Opts, legacy),
           window = max(1, maps:get(pipelining, Opts, 1)),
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

handle_info({http, {ReqId, Result}}, St = #st{inflight = Inflight}) ->
  case maps:take(ReqId, Inflight) of
    {Post, Inflight2} -> {noreply, maybe_send(complete(Post, Result, St#st{inflight = Inflight2}))};
    error -> {noreply, St}
  end;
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
  St2 = St#st{conn = {raw, start_conn(Host, Port, W)}},
  {noreply, maybe_send(maps:fold(fun(ReqId, Post, S) when is_reference(ReqId) ->
                                       complete(Post, {error, {connection_down, Reason}}, S#st{inflight = maps:remove(ReqId, S#st.inflight)});
                                      (_, _, S) -> S
                                   end, St2, St2#st.inflight))};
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
maybe_send(St = #st{emu = undefined, inflight = Inflight, window = Window}) when map_size(Inflight) >= Window -> St;
maybe_send(St = #st{emu = undefined}) ->
  case next_post(St) of
    {none, St2} -> St2;
    {Post, St2} -> maybe_send(issue(Post, St2))
  end;
maybe_send(St) -> emu_pump(St).

%% Builds the next request: due retries first, then the queues (WRR).
%% Post = #{kind => frame | legacy, ...}
next_post(St = #st{retry = [_ | _], retry_at = At}) ->
  case now_ms() >= At of
    true -> retry_post(St);
    false -> queue_post(arm_retry(St))
  end;
next_post(St) -> queue_post(St).

retry_post(St = #st{retry = [Item | Rest]}) ->
  St1 = St#st{retry = Rest},
  case Item of
    #link_item{kind = legacy} -> {legacy_post(Item), St1};
    #link_item{kind = frame} when St#st.wire =:= legacy -> convert_and_post(Item, St1);
    #link_item{kind = frame, frame = F} -> {frame_post([{Item, F, true}]), St1}
  end.

arm_retry(St = #st{retry_timer = undefined, retry_at = At}) ->
  St#st{retry_timer = erlang:send_after(max(0, At - now_ms()), self(), retry_due)};
arm_retry(St) -> St.

queue_post(St) -> collect(St, [], 0).

%% Collects frames for one POST. Acc = [{Item, Frame, LastPartOfMessage}]
collect(St, Acc, Bytes) ->
  Budget = St#st.max_chunk + 65536,
  case length(Acc) >= St#st.max_frames orelse Bytes >= Budget of
    true -> finish(Acc, St);
    false ->
      case eligible_queues(St) of
        [] -> finish(Acc, St);
        Eligible ->
          {Q, Wrr} = wrr_pick(Eligible, St#st.wrr, ?WRR_WEIGHTS),
          take(Q, St#st{wrr = Wrr}, Acc, Bytes, Budget)
      end
  end.

take(Q, St = #st{cursor = #cursor{queue = Q, item = Item, chunks = [Chunk | More]}}, Acc, Bytes, Budget) ->
  FB = chunk_bytes(Chunk),
  case Acc =/= [] andalso Bytes + FB > Budget of
    true -> finish(Acc, St);
    false ->
      case More of
        [] -> {_, St2} = pop(Q, St#st{cursor = undefined}),
              collect(St2, [{Item, Chunk, true} | Acc], Bytes + FB);
        _ -> collect(St#st{cursor = #cursor{queue = Q, item = Item, chunks = More}},
                     [{Item, Chunk, false} | Acc], Bytes + FB)
      end
  end;
take(Q, St = #st{queues = Queues, wire = Wire, max_chunk = Max}, Acc, Bytes, Budget) ->
  {value, {Item, _}} = queue:peek(element(Q + 1, Queues)),
  case Item of
    #link_item{kind = legacy} when Acc =:= [] ->
      {_, St2} = pop(Q, St),
      {legacy_post(Item), St2};
    #link_item{kind = legacy} -> finish(Acc, St);
    #link_item{kind = frame} when Wire =:= legacy, Acc =:= [] ->
      {_, St2} = pop(Q, St),
      convert_and_post(Item, St2);
    #link_item{kind = frame} when Wire =:= legacy -> finish(Acc, St);
    #link_item{kind = frame, frame = F, header = Header} ->
      PLen = iolist_size(F#nerl_frame.payload),
      case PLen > Max andalso not nerlFrame:is_chunk(F) of
        true -> % start chunking this message
          case Acc =/= [] andalso Bytes + Max + 64 > Budget of
            true -> finish(Acc, St);
            false ->
              Chunks = nerlFrame:chunk(F, Max),
              take(Q, St#st{cursor = #cursor{queue = Q, item = Item, chunks = Chunks}}, Acc, Bytes, Budget)
          end;
        false ->
          FB = case Header of undefined -> nerlFrame:frame_bytes(F); _ -> byte_size(Header) + PLen end,
          case Acc =/= [] andalso Bytes + FB > Budget of
            true -> finish(Acc, St);
            false ->
              {_, St2} = pop(Q, St),
              collect(St2, [{Item, F, true} | Acc], Bytes + FB)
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
  #{kind => frame, entries => Entries, body => IoData}.

legacy_post(Item) -> #{kind => legacy, entries => [{Item, undefined, true}], item => Item}.

%% frame item on a legacy link: whole frames are converted, forwarded chunks
%% are reassembled first (nothing to send until the message is complete)
convert_and_post(Item = #link_item{frame = F}, St = #st{peer = Peer, key = Key}) ->
  case nerlFrame:is_chunk(F) of
    false -> legacy_or_next(nerlTransport:frame_to_legacy(Peer, Item, F), F, St);
    true ->
      RKey = {link, Key, F#nerl_frame.src, F#nerl_frame.msg_id},
      case nerlFrameReassembler:add(RKey, F) of
        {complete, Payload} ->
          %% the reassembled payload is already inflated
          Whole = F#nerl_frame{flags = F#nerl_frame.flags band (bnot (?FRAME_FLAG_CHUNK bor ?FRAME_FLAG_ZLIB)),
                               chunk_idx = 0, chunk_cnt = 1, total_len = byte_size(Payload), payload = Payload},
          legacy_or_next(nerlTransport:frame_to_legacy(Peer, Item, Whole), F, St);
        {error, {inflate_failed, Reason}} -> legacy_or_next({error, Reason}, F, St);
        _ -> next_post(St)
      end
  end.

%% a message whose ZLIB payload cannot be inflated is dropped and counted
legacy_or_next({error, Reason}, F, St) ->
  ?LOG_ERROR("message ~p/~p not converted for a legacy peer, payload not inflated: ~p",
             [F#nerl_frame.src, F#nerl_frame.msg_id, Reason]),
  nerlTransport:count(?STAT_FRAMES_INFLATE_FAILED),
  next_post(St);
legacy_or_next(LegacyItem, _F, St) -> {legacy_post(LegacyItem), St}.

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

issue_released(St = #st{released = R, inflight = Inflight, window = Window}) ->
  case map_size(Inflight) < Window andalso queue:out(R) of
    {{value, Post}, R2} -> issue_released(issue(Post, St#st{released = R2}));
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

issue(Post = #{kind := Kind}, St = #st{url_base = Base, conn = Conn}) ->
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
             ConnPid ! {request, ReqRef, Path, CType, Body},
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
complete(Post = #{entries := Entries, bytes := Bytes, t0 := T0}, Result, St) ->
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
      %% the peer closed the connection before reading these requests: send again
      Items = [case F of
                 undefined -> Item;
                 _ -> Item#link_item{frame = F, header = undefined}
               end || {Item, F, _Last} <- Entries],
      St#st{retry = Items ++ St#st.retry, retry_at = now_ms()};
    404 when map_get(kind, Post) =:= frame ->
      downgrade(Entries, St);
    C4 when is_integer(C4), C4 >= 400, C4 < 500 ->
      ?LOG_WARNING("link ~p -> ~s: HTTP ~p, ~p message(s) dropped", [St#st.key, St#st.peer, C4, length(Entries)]),
      bump_stat(St, failed, length(Entries)),
      St;
    _ -> % 5xx or transport error: retry what may be retried
      retry_or_fail(Entries, Result, St)
  end.

retry_or_fail(Entries, Result, St) ->
  {Retry, Failed} =
    lists:foldr(fun({Item = #link_item{class = C, retries = R}, F, _Last}, {RAcc, FAcc}) ->
                    case R < element(C + 1, ?CLASS_RETRIES) of
                      true ->
                        Retried = case F of
                                    undefined -> Item#link_item{retries = R + 1};
                                    _ -> Item#link_item{retries = R + 1, frame = F, header = undefined,
                                                        bytes = iolist_size(F#nerl_frame.payload)}
                                  end,
                        {[Retried | RAcc], FAcc};
                      false -> {RAcc, FAcc + 1}
                    end
                end, {[], 0}, Entries),
  Failed > 0 andalso
    ?LOG_WARNING("link ~p -> ~s failed (~p): ~p message(s) dropped", [St#st.key, St#st.peer, Result, Failed]),
  bump_stat(St, failed, Failed),
  bump_stat(St, retries, length(Retry)),
  case Retry of
    [] -> St;
    _ ->
      Attempt = lists:max([R || #link_item{retries = R} <- Retry]),
      arm_retry(St#st{retry = Retry ++ St#st.retry, retry_at = now_ms() + Attempt * ?RETRY_BACKOFF_MS,
                      retry_timer = cancel_timer(St#st.retry_timer)})
  end.

cancel_timer(undefined) -> undefined;
cancel_timer(T) -> erlang:cancel_timer(T), undefined.

%% 404 on /nerlFrame: the peer has no frame route. Legacy for good; the
%% messages of the failed post (and a message being chunked) are re-sent as
%% legacy requests ahead of the queues.
downgrade(Entries, St = #st{key = Key, peer = Peer}) ->
  ?LOG_NOTICE("link ~p -> ~s: peer has no /~s route, using legacy requests", [Key, Peer, ?FRAME_PATH]),
  nerlTransport:count(?STAT_LINK_DOWNGRADES),
  {Items, _Seen} =
    lists:foldl(fun({Item = #link_item{frame = Whole}, F, _Last}, {Acc, Seen}) ->
                    MsgId = F#nerl_frame.msg_id,
                    case nerlFrame:is_chunk(Whole) of
                      true -> {[Item#link_item{frame = F} | Acc], Seen}; % forwarded chunk: reassembled later
                      false ->
                        case lists:member(MsgId, Seen) of
                          true -> {Acc, Seen};
                          false -> {[Item | Acc], [MsgId | Seen]} % whole message (chunked here or not)
                        end
                    end
                end, {[], []}, Entries),
  %% a message whose chunking started is re-sent whole: drop its cursor
  {Items2, St2} =
    case St#st.cursor of
      #cursor{queue = Q, item = CItem = #link_item{frame = CF}} ->
        {_, S} = pop(Q, St#st{cursor = undefined}),
        case lists:any(fun(#link_item{frame = IF}) -> IF#nerl_frame.msg_id =:= CF#nerl_frame.msg_id end, Items) of
          true -> {Items, S};
          false -> {[CItem | Items], S}
        end;
      undefined -> {Items, St}
    end,
  St2#st{wire = legacy, downgraded = true, retry = lists:reverse(Items2) ++ St2#st.retry, retry_at = now_ms()}.

%%% ------------------------------------------------------------------
%%% Minimal HTTP/1.1 client (connection process of a link to an entity)
%%% {request, Ref, Path, ContentType, Body} -> owner ! {http, {Ref, Result}}
%%% Result = {{"HTTP/1.1", Code, Reason}, Headers, Body} | {error, Reason}
%%% ------------------------------------------------------------------
start_conn(Host, Port, Window) ->
  Owner = self(),
  spawn_link(fun() -> conn_loop(#{owner => Owner, host => Host, port => Port, window => Window,
                                  sock => undefined, sent => queue:new()}) end).

conn_loop(C = #{sent := Sent, window := Window}) ->
  Outstanding = queue:len(Sent),
  if
    Outstanding >= Window -> conn_loop(conn_read(C));
    Outstanding > 0 ->
      %% more requests may be pipelined; otherwise read the oldest response
      receive
        {request, Ref, Path, CType, Body} -> conn_loop(conn_send(C, Ref, Path, CType, Body))
      after 0 -> conn_loop(conn_read(C))
      end;
    true ->
      receive
        {request, Ref, Path, CType, Body} -> conn_loop(conn_send(C, Ref, Path, CType, Body))
      after ?LINK_KEEP_ALIVE_TIMEOUT_MS -> conn_loop(conn_close(C))
      end
  end.

conn_send(C, Ref, Path, CType, Body) ->
  case conn_connect(C) of
    {ok, C1 = #{sock := Sock, host := Host, port := Port}} ->
      Request = [<<"POST /">>, Path, <<" HTTP/1.1\r\nhost: ">>, Host, $:, integer_to_list(Port),
                 <<"\r\ncontent-type: ">>, CType, <<"\r\ncontent-length: ">>, integer_to_list(iolist_size(Body)),
                 <<"\r\n\r\n">>, Body],
      case gen_tcp:send(Sock, Request) of
        ok -> C1#{sent => queue:in(Ref, maps:get(sent, C1))};
        {error, Reason} -> conn_fail(conn_reply(C1, Ref, {error, {send_failed, Reason}}), Reason)
      end;
    {error, Reason, C1} -> conn_reply(C1, Ref, {error, {connect_failed, Reason}})
  end.

conn_connect(C = #{sock := undefined, host := Host, port := Port}) ->
  Opts = [binary, {active, false}, {packet, raw}, {nodelay, true}, {keepalive, true},
          {sndbuf, ?LINK_SOCKET_BUFFER_BYTES}, {recbuf, ?LINK_SOCKET_BUFFER_BYTES},
          {send_timeout, ?LINK_HTTP_REQUEST_TIMEOUT_MS}, {send_timeout_close, true}],
  case gen_tcp:connect(Host, Port, Opts, ?LINK_HTTP_CONNECT_TIMEOUT_MS) of
    {ok, Sock} -> {ok, C#{sock => Sock}};
    {error, Reason} -> {error, Reason, C}
  end;
conn_connect(C) -> {ok, C}.

%% reads the response of the oldest request in flight
conn_read(C = #{sock := Sock, sent := Sent}) ->
  {{value, Ref}, Rest} = queue:out(Sent),
  C1 = C#{sent => Rest},
  case conn_response(Sock) of
    {ok, Status, Headers, Body, KeepAlive} ->
      C2 = conn_reply(C1, Ref, {Status, Headers, Body}),
      case KeepAlive of
        true -> C2;
        false -> conn_fail(C2, not_processed) % pipelined requests after "connection: close"
      end;
    {error, Reason} -> conn_fail(conn_reply(C1, Ref, {error, Reason}), Reason)
  end.

conn_response(Sock) ->
  ok = inet:setopts(Sock, [{packet, http_bin}]),
  case gen_tcp:recv(Sock, 0, ?LINK_HTTP_REQUEST_TIMEOUT_MS) of
    {ok, {http_response, {VMaj, VMin}, Code, Reason}} ->
      case conn_headers(Sock, []) of
        {ok, Headers} ->
          ok = inet:setopts(Sock, [{packet, raw}]),
          KeepAlive = conn_keep_alive({VMaj, VMin}, Headers),
          case conn_body(Sock, Headers, KeepAlive) of
            {ok, Body, KeepAlive2} ->
              {ok, {"HTTP/" ++ integer_to_list(VMaj) ++ "." ++ integer_to_list(VMin), Code, binary_to_list(Reason)},
               Headers, Body, KeepAlive2};
            {error, _} = Err -> Err
          end;
        {error, _} = Err -> Err
      end;
    {ok, Other} -> {error, {bad_response, Other}};
    {error, _} = Err -> Err
  end.

conn_headers(Sock, Acc) ->
  case gen_tcp:recv(Sock, 0, ?LINK_HTTP_REQUEST_TIMEOUT_MS) of
    {ok, {http_header, _, Name, _, Value}} -> conn_headers(Sock, [{header_name(Name), Value} | Acc]);
    {ok, http_eoh} -> {ok, lists:reverse(Acc)};
    {ok, Other} -> {error, {bad_header, Other}};
    {error, _} = Err -> Err
  end.

header_name(Name) when is_atom(Name) -> string:lowercase(atom_to_binary(Name));
header_name(Name) -> string:lowercase(Name).

conn_keep_alive({1, 1}, Headers) -> not header_has(<<"connection">>, <<"close">>, Headers);
conn_keep_alive(_, Headers) -> header_has(<<"connection">>, <<"keep-alive">>, Headers).

header_has(Name, Token, Headers) ->
  case lists:keyfind(Name, 1, Headers) of
    {_, V} -> binary:match(string:lowercase(V), Token) =/= nomatch;
    false -> false
  end.

conn_body(Sock, Headers, KeepAlive) ->
  case {lists:keyfind(<<"content-length">>, 1, Headers), header_has(<<"transfer-encoding">>, <<"chunked">>, Headers)} of
    {_, true} -> conn_chunked(Sock, [], KeepAlive);
    {{_, LenBin}, false} ->
      case binary_to_integer(string:trim(LenBin)) of
        0 -> {ok, <<>>, KeepAlive};
        Len ->
          case gen_tcp:recv(Sock, Len, ?LINK_HTTP_REQUEST_TIMEOUT_MS) of
            {ok, Body} -> {ok, Body, KeepAlive};
            {error, _} = Err -> Err
          end
      end;
    {false, false} -> conn_until_close(Sock, []) % body delimited by the end of the connection
  end.

conn_chunked(Sock, Acc, KeepAlive) ->
  ok = inet:setopts(Sock, [{packet, line}]),
  case gen_tcp:recv(Sock, 0, ?LINK_HTTP_REQUEST_TIMEOUT_MS) of
    {ok, Line} ->
      [SizeHex | _] = binary:split(string:trim(Line), <<";">>),
      ok = inet:setopts(Sock, [{packet, raw}]),
      case binary_to_integer(SizeHex, 16) of
        0 -> conn_trailer(Sock), {ok, iolist_to_binary(lists:reverse(Acc)), KeepAlive};
        Size ->
          case gen_tcp:recv(Sock, Size + 2, ?LINK_HTTP_REQUEST_TIMEOUT_MS) of
            {ok, <<Chunk:Size/binary, _CRLF/binary>>} -> conn_chunked(Sock, [Chunk | Acc], KeepAlive);
            {error, _} = Err -> Err
          end
      end;
    {error, _} = Err -> Err
  end.

conn_trailer(Sock) ->
  ok = inet:setopts(Sock, [{packet, line}]),
  case gen_tcp:recv(Sock, 0, ?LINK_HTTP_REQUEST_TIMEOUT_MS) of
    {ok, <<"\r\n">>} -> inet:setopts(Sock, [{packet, raw}]);
    {ok, _TrailerField} -> conn_trailer(Sock);
    _ -> inet:setopts(Sock, [{packet, raw}])
  end.

conn_until_close(Sock, Acc) ->
  case gen_tcp:recv(Sock, 0, ?LINK_HTTP_REQUEST_TIMEOUT_MS) of
    {ok, Data} -> conn_until_close(Sock, [Data | Acc]);
    {error, closed} -> {ok, iolist_to_binary(lists:reverse(Acc)), false};
    {error, _} = Err -> Err
  end.

conn_reply(C = #{owner := Owner}, Ref, Result) ->
  Owner ! {http, {Ref, Result}},
  C.

%% socket unusable: requests still in flight fail, reconnect on the next request
conn_fail(C = #{sent := Sent}, not_processed) ->
  C1 = lists:foldl(fun(Ref, Acc) -> conn_reply(Acc, Ref, {error, not_processed}) end,
                   C#{sent => queue:new()}, queue:to_list(Sent)),
  conn_close(C1);
conn_fail(C = #{sent := Sent}, Reason) ->
  C1 = lists:foldl(fun(Ref, Acc) -> conn_reply(Acc, Ref, {error, {connection_lost, Reason}}) end,
                   C#{sent => queue:new()}, queue:to_list(Sent)),
  conn_close(C1).

conn_close(C = #{sock := undefined}) -> C;
conn_close(C = #{sock := Sock}) ->
  catch gen_tcp:close(Sock),
  C#{sock => undefined}.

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
