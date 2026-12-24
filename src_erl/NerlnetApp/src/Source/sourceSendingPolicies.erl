-module(sourceSendingPolicies).
-author("David Leon").

%% Source sending policies: casting (every batch to every worker), round robin
%% and random (every batch to one worker). Used by CSV sources (batches known in
%% advance, repeated per epoch) and by sourceStream (live sensor batches).
%%
%% Image tiles: a worker that is a member of a tiled fusion collaboration
%% receives every batch cropped to its tile (nerlTiles), whatever the policy.

-define(PACE_MAX_LAG_US, 100000).      % behind schedule by more than this: restart the schedule (no burst)
-define(CREDIT_POLL_MS, 5).            % a CSV source without credit checks again after this time
-define(STAT_CREDIT_TIMEOUTS, credit_timeouts).
-define(STAT_DROPPED_NO_CREDIT, batches_dropped_no_credit).

-include("../nerl_tools.hrl").
% exports
-export([send_method_casting/5, send_method_round_robin/5, send_method_random/5]).
-export([prepare_and_send/5, stop_requested/0, take_credit/2, count_sent/3]).
-export([tile_batch/2, pace/1, reset_pace/0]).
-export([epoch_order/3]).

%% Sends batch of samples to a client
% A batch is always {NerlTensor, Type}
sendBatch(TransmitterEts, MyName,{NerlTensor, Type}, BatchID,ClientName,WorkerName,RouterHost,RouterPort)->
        ToSend = {MyName , ClientName, WorkerName, BatchID, {NerlTensor, Type}},
        count_sent(TransmitterEts, nerl_tools:http_router_request(RouterHost, RouterPort, [ClientName], atom_to_list(batch), ToSend), ToSend).

%% Communication stats of the source (messages_sent, bytes_sent) for a message the
%% transmitter sent (Result of nerl_tools:http_router_request/5)
count_sent(TransmitterEts, Result = {ok, _}, Body) ->
  case ets:lookup(TransmitterEts, stats_ets) of
    [{stats_ets, StatsEts}] -> stats:count_sent(StatsEts, Body);
    [] -> ok
  end,
  Result;
count_sent(_TransmitterEts, Result, _Body) -> Result.

%% true if the source asked the transmitter to stop (stopCasting). Non-blocking;
%% the stop message stays consumed and is remembered in the process dictionary.
stop_requested() ->
  case get(stop_casting_requested) of
    true -> true;
    _ ->
      receive
        {stopCasting} -> put(stop_casting_requested, true), true
      after 0 -> false
      end
  end.

%% Sends one batch to each {Client, Worker} pair, keeping the configured
%% frequency: TimeInterval_ms is the budget per send, the elapsed send time is
%% subtracted from the sleep. With batchMulti (casting over the frame wire)
%% the pairs get the batch in one message and the budget is the sum.
prepare_and_send(TransmitterEts, TimeInterval_ms, Batch = {NerlTensor, _Type}, BatchIdx, Pairs = [_, _ | _])
  when NerlTensor =/= <<>> ->
  case ets:lookup(TransmitterEts, batch_multi) of
    [{batch_multi, true}] -> prepare_and_send_multi(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, Pairs);
    _ -> prepare_and_send_each(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, Pairs)
  end;
prepare_and_send(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, Pairs) ->
  prepare_and_send_each(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, Pairs).

prepare_and_send_multi(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, Pairs) ->
  case stop_requested() of
    true -> throw(stop_casting);
    false -> ok
  end,
  {RouterHost,RouterPort} = ets:lookup_element(TransmitterEts, my_router, ?DATA_IDX),
  MyName = ets:lookup_element(TransmitterEts, my_name, ?DATA_IDX),
  %% workers that receive the same tensor share one message (tile members get
  %% their own crop); a tile that cannot be cut is not sent and takes no credit
  %% (no worker would ever return it)
  lists:foreach(fun({Tile, Group}) ->
                     case crop_for_tile(Batch, Tile) of
                       {ok, GroupBatch} ->
                         Granted = [Pair || Pair = {ClientName, _W} <- Group, take_credit(TransmitterEts, ClientName)],
                         Dropped = length(Group) - length(Granted),
                         Dropped > 0 andalso ets:update_counter(TransmitterEts, batches_skipped, Dropped),
                         case Granted of
                           [] -> ok;
                           _ ->
                             Clients = lists:usort([C || {C, _} <- Granted]),
                             ToSend = {MyName, Granted, BatchIdx, GroupBatch},
                             count_sent(TransmitterEts, nerl_tools:http_router_request(RouterHost, RouterPort, Clients, atom_to_list(batchMulti), ToSend), ToSend)
                         end;
                       {error, _} -> ets:update_counter(TransmitterEts, batches_issue, length(Group))
                     end
                end, group_by_tile(Pairs)),
  pace(TimeInterval_ms * length(Pairs)).

prepare_and_send_each(_TransmitterEts, _TimeInterval_ms, _Batch, _BatchIdx, []) -> ok;
prepare_and_send_each(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, [ClientWorkerPair | ClientWorkerPairsTail]) ->
  case stop_requested() of
    true -> throw(stop_casting);
    false -> ok
  end,
  {RouterHost,RouterPort} = ets:lookup_element(TransmitterEts, my_router, ?DATA_IDX),
  case Batch of
  {<<>>, _Type} ->
    ets:update_counter(TransmitterEts, batches_skipped, 1);
  {NerlTensor, Type} ->
    {ClientName,WorkerName} = ClientWorkerPair,
    MyName = ets:lookup_element(TransmitterEts, my_name, ?DATA_IDX),
    %% cut first: a tile that cannot be cut is not sent and takes no credit
    case tile_batch({NerlTensor, Type}, WorkerName) of
      {ok, WorkerBatch} ->
        case take_credit(TransmitterEts, ClientName) of
          true -> sendBatch(TransmitterEts, MyName, WorkerBatch, BatchIdx, ClientName,WorkerName,RouterHost,RouterPort);
          false -> ets:update_counter(TransmitterEts, batches_skipped, 1) % stream without credit
        end;
      {error, _} -> ets:update_counter(TransmitterEts, batches_issue, 1)
    end,
    pace(TimeInterval_ms); % frequency relates to each send
  _ISSUE ->
    ets:update_counter(TransmitterEts, batches_issue, 1)
  end,
  prepare_and_send_each(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, ClientWorkerPairsTail).

%% ---- pacing -------------------------------------------------------------------

%% Keeps the configured frequency on an absolute schedule (monotonic clock, us):
%% every send advances the next send time by IntervalMs (a float: 1000 /
%% frequency) and the transmitter sleeps until then. Sleeping is rounded down to
%% whole milliseconds and timer:sleep/1 oversleeps, so a schedule (instead of
%% a fixed sleep per send) is what keeps the average rate: a late send is
%% followed by shorter sleeps and intervals under 1 ms send several batches per
%% wake up. A transmitter more than ?PACE_MAX_LAG_US behind (slow sends,
%% waits for credits) restarts the schedule instead of sending a burst.
pace(IntervalMs) when IntervalMs =< 0 -> ok;
pace(IntervalMs) ->
  Now = erlang:monotonic_time(microsecond),
  Next0 = case get(nerl_pace_next_us) of
            undefined -> Now;
            N when Now - N > ?PACE_MAX_LAG_US -> Now;
            N -> N
          end,
  Next = Next0 + round(IntervalMs * 1000),
  put(nerl_pace_next_us, Next),
  case (Next - Now) div 1000 of
    SleepMs when SleepMs > 0 -> timer:sleep(SleepMs);
    _ -> ok
  end.

%% a new casting starts a new schedule
reset_pace() -> erase(nerl_pace_next_us), ok.

%% ---- shuffle each epoch -----------------------------------------------------

%% The batches of epoch EpochIdx in the order they are sent: as parsed, or -
%% when the transmitter holds {shuffle_each_epoch, {Seed, SourceName}}
%% (nerlnetSettings shuffleEachEpoch, training phases of CSV sources) - a
%% permutation that only depends on the seed, the source name and the epoch,
%% so a run is reproducible and every source and epoch gets its own order.
%% Batch IDs keep counting the sent positions (EpochIdx * N + position).
epoch_order(TransmitterEts, Batches, EpochIdx) ->
  case ets:lookup(TransmitterEts, shuffle_each_epoch) of
    [{shuffle_each_epoch, {Seed, SourceName}}] -> shuffle(Batches, {Seed, erlang:phash2(SourceName), EpochIdx});
    _ -> Batches
  end.

shuffle(List, {A, B, C}) ->
  Seed0 = rand:seed_s(exsss, {A + 1, B + 1, C + 1}), % exsss seeds must not be all zero
  {Keyed, _} = lists:mapfoldl(fun(X, S) -> {K, S1} = rand:uniform_s(S), {{K, X}, S1} end, Seed0, List),
  [X || {_, X} <- lists:keysort(1, Keyed)].

%% ---- image tiles --------------------------------------------------------------

%% The batch WorkerName receives: its tile when it is a member of a tiled fusion
%% collaboration, the batch itself otherwise. {error, Reason} (logged) when the
%% batch cannot be cropped (e.g. its rows are shorter than the configured image).
tile_batch(Batch, WorkerName) ->
  crop_for_tile(Batch, maps:get(to_atom(WorkerName), tile_crops(), none)).

crop_for_tile(Batch, none) -> {ok, Batch};
crop_for_tile(Batch, Crop) ->
  case nerlTiles:crop(Batch, Crop) of
    {ok, Tile} -> {ok, Tile};
    {error, Reason} ->
      ?LOG_ERROR("source cannot cut tile ~p of a batch (~p): batch not sent", [maps:get(index, Crop), Reason]),
      {error, Reason}
  end.

%% [{Crop | none, [{Client, Worker}]}]: pairs that receive the same tensor
group_by_tile(Pairs) ->
  Crops = tile_crops(),
  Keyed = [{maps:get(to_atom(W), Crops, none), Pair} || Pair = {_C, W} <- Pairs],
  Tiles = lists:usort([Crop || {Crop, _} <- Keyed]),
  [{Crop, [Pair || {K, Pair} <- Keyed, K =:= Crop]} || Crop <- Tiles].

%% #{Worker => Crop} of the tiled collaborations, read once per transmitter process
tile_crops() ->
  case get(nerl_tile_crops) of
    undefined ->
      Crops = case catch ets:lookup_element(nerlnet_data, collaborations, ?DATA_IDX) of
                {'EXIT', _} -> #{};
                Collabs -> nerlTiles:crops_of_workers(Collabs)
              end,
      put(nerl_tile_crops, Crops),
      Crops;
    Crops -> Crops
  end.

to_atom(W) when is_atom(W) -> W;
to_atom(W) when is_list(W) -> list_to_atom(W);
to_atom(W) when is_binary(W) -> binary_to_atom(W).

%% Flow control (K12): true when the batch may be sent to ClientName. CSV
%% sources wait up to creditWaitMs for a credit (then send, credit_timeouts);
%% streams drop the batch (batches_dropped_no_credit).
take_credit(TransmitterEts, ClientName) ->
  case ets:lookup(TransmitterEts, flow_control) of
    [{flow_control, off, _, _, _}] -> true;
    [{flow_control, Mode, FlowControl, CreditsEts, StatsEts}] ->
      Deadline = erlang:monotonic_time(millisecond) + maps:get(creditWaitMs, FlowControl),
      take_credit(Mode, ClientName, CreditsEts, StatsEts, Deadline);
    [] -> true
  end.

take_credit(Mode, ClientName, CreditsEts, StatsEts, Deadline) ->
  case ets:update_counter(CreditsEts, ClientName, {2, -1}, {ClientName, 0}) of
    N when N >= 0 -> true;
    _ ->
      ets:update_counter(CreditsEts, ClientName, {2, 1}),
      case Mode of
        drop ->
          ets:update_counter(StatsEts, ?STAT_DROPPED_NO_CREDIT, 1, {?STAT_DROPPED_NO_CREDIT, 0}),
          false;
        wait ->
          case erlang:monotonic_time(millisecond) >= Deadline orelse stop_requested() of
            true ->
              ets:update_counter(StatsEts, ?STAT_CREDIT_TIMEOUTS, 1, {?STAT_CREDIT_TIMEOUTS, 0}),
              true;
            false ->
              timer:sleep(?CREDIT_POLL_MS),
              take_credit(Mode, ClientName, CreditsEts, StatsEts, Deadline)
          end
      end
  end.


generate_batch_indexes(NumOfBatches, EpochIdx) ->
  [ EpochIdx * NumOfBatches + BatchIdx || BatchIdx <- lists:seq(0, NumOfBatches-1)].

%% Number of batches skipped while running Fun (empty batches are not sent).
count_skipped(TransmitterEts, Fun) ->
  Before = ets:lookup_element(TransmitterEts, batches_skipped, ?DATA_IDX),
  Fun(),
  ets:lookup_element(TransmitterEts, batches_skipped, ?DATA_IDX) - Before.


send_method_casting(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend) ->
    send_method_casting(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, 0).
send_method_casting(_TransmitterEts, Epochs, _TimeInterval_ms, _ClientWorkerPairs, _BatchesListToSend, EpochIdx) when EpochIdx >= Epochs -> ok;
send_method_casting(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, EpochIdx) ->
  % Sends the same batch to all
  BatchFunc = fun({BatchIdx, Batch}) ->
    prepare_and_send(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, ClientWorkerPairs)
  end, % end of BatchFunc
  TotalNumOfBatches = length(BatchesListToSend),
  BatchesIndexes = generate_batch_indexes(TotalNumOfBatches, EpochIdx),
  BatchesWithIndexes = lists:zip(BatchesIndexes, epoch_order(TransmitterEts, BatchesListToSend, EpochIdx)),
  Skipped = count_skipped(TransmitterEts, fun() -> lists:foreach(BatchFunc, BatchesWithIndexes) end),
  ets:update_counter(TransmitterEts, batches_sent, length(ClientWorkerPairs) * length(BatchesListToSend) - Skipped),
  send_method_casting(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend , EpochIdx + 1).


%% no known worker in the source's workers list (unknown names are skipped by
%% nerl_tools:get_client_worker_pairs/3): nothing to send to, nothing sent
send_method_round_robin(_TransmitterEts, _Epochs, _TimeInterval_ms, [], _BatchesListToSend) -> no_workers();
send_method_round_robin(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend) ->
  send_method_round_robin(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, 0).
send_method_round_robin(_TransmitterEts, Epochs, _TimeInterval_ms, _ClientWorkerPairs, _BatchesListToSend, EpochIdx) when EpochIdx >= Epochs -> ok;
send_method_round_robin(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, EpochIdx) ->
  % Sends a batch per each
  ClientWorkerPairsIndexes = lists:seq(0, length(ClientWorkerPairs)-1),
  ClientWorkerPairsWithIndexes = lists:zip(ClientWorkerPairsIndexes, ClientWorkerPairs), % Tuple {Idx, Triplet}
  ClientWorkerPairsMap = maps:from_list(ClientWorkerPairsWithIndexes),

  BatchFunc = fun({{BatchIdx, WorkerIdx}, Batch}) ->
    ClientWorkerPair = maps:get(WorkerIdx, ClientWorkerPairsMap),
    prepare_and_send(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, [ClientWorkerPair])
  end, % end of BatchFunc
  TotalNumOfBatches = length(BatchesListToSend),
  BatchesIndexes = generate_batch_indexes(TotalNumOfBatches, EpochIdx),
  ClientWorkerPairsLength = length(ClientWorkerPairs),
  WorkerIdxBatchIdxTuples = [ {X , X rem ClientWorkerPairsLength} || X <- BatchesIndexes],
  BatchesWithIndexes = lists:zip(WorkerIdxBatchIdxTuples, epoch_order(TransmitterEts, BatchesListToSend, EpochIdx)),
  Skipped = count_skipped(TransmitterEts, fun() -> lists:foreach(BatchFunc, BatchesWithIndexes) end),
  ets:update_counter(TransmitterEts, batches_sent, length(BatchesListToSend) - Skipped),
  send_method_round_robin(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, EpochIdx + 1).


send_method_random(_TransmitterEts, _Epochs, _TimeInterval_ms, [], _BatchesListToSend) -> no_workers();
send_method_random(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend) ->
  send_method_random(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, 0).
send_method_random(_TransmitterEts, Epochs, _TimeInterval_ms, _ClientWorkerPairs, _BatchesListToSend, EpochIdx) when EpochIdx >= Epochs -> ok;
send_method_random(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, EpochIdx) ->
  % Sends a batch per each
  ClientWorkerPairsIndexes = lists:seq(1, length(ClientWorkerPairs)),
  ClientWorkerPairsWithIndexes = lists:zip(ClientWorkerPairsIndexes, ClientWorkerPairs), % Tuple {Idx, Triplet}
  ClientWorkerPairsMap = maps:from_list(ClientWorkerPairsWithIndexes),
  BatchFunc = fun({{BatchIdx, WorkerIdx}, Batch}) ->
    ClientWorkerPair = maps:get(WorkerIdx, ClientWorkerPairsMap),
    prepare_and_send(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, [ClientWorkerPair])
  end, % end of BatchFunc
  TotalNumOfBatches = length(BatchesListToSend),
  BatchesIndexes = generate_batch_indexes(TotalNumOfBatches, EpochIdx),
  ClientWorkerPairsLength = length(ClientWorkerPairs),
  WorkerIdxBatchIdxTuples = [ {X , rand:uniform(ClientWorkerPairsLength)} || X <- BatchesIndexes],
  BatchesWithIndexes = lists:zip(WorkerIdxBatchIdxTuples, epoch_order(TransmitterEts, BatchesListToSend, EpochIdx)), % Tuple {{BatchIdx, WorkerIdx}, Batch}
  Skipped = count_skipped(TransmitterEts, fun() -> lists:foreach(BatchFunc, BatchesWithIndexes) end),
  ets:update_counter(TransmitterEts, batches_sent, length(BatchesListToSend) - Skipped),
  send_method_random(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, EpochIdx + 1).

no_workers() ->
  ?LOG_ERROR("source has no known worker to send to (check the workers of the source): no batch sent"),
  ok.
