-module(sourceSendingPolicies).
-author("David Leon").

%% Source sending policies: casting (every batch to every worker), round robin
%% and random (every batch to one worker). Used by CSV sources (batches known in
%% advance, repeated per epoch) and by sourceStream (live sensor batches).

-define(MICRO_TO_MILLI_FACTOR, 0.001).
-define(CREDIT_POLL_MS, 5).            % a CSV source without credit checks again after this time
-define(STAT_CREDIT_TIMEOUTS, credit_timeouts).
-define(STAT_DROPPED_NO_CREDIT, batches_dropped_no_credit).

-include("../nerl_tools.hrl").
% exports
-export([send_method_casting/5, send_method_round_robin/5, send_method_random/5]).
-export([prepare_and_send/5, stop_requested/0, take_credit/2, count_sent/3]).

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
  Tic = erlang:timestamp(),
  {RouterHost,RouterPort} = ets:lookup_element(TransmitterEts, my_router, ?DATA_IDX),
  MyName = ets:lookup_element(TransmitterEts, my_name, ?DATA_IDX),
  Granted = [Pair || Pair = {ClientName, _W} <- Pairs, take_credit(TransmitterEts, ClientName)],
  Dropped = length(Pairs) - length(Granted),
  Dropped > 0 andalso ets:update_counter(TransmitterEts, batches_skipped, Dropped),
  case Granted of
    [] -> ok;
    _ ->
      Clients = lists:usort([C || {C, _} <- Granted]),
      ToSend = {MyName, Granted, BatchIdx, Batch},
      count_sent(TransmitterEts, nerl_tools:http_router_request(RouterHost, RouterPort, Clients, atom_to_list(batchMulti), ToSend), ToSend)
  end,
  Toc_millisec = timer:now_diff(erlang:timestamp(), Tic) * ?MICRO_TO_MILLI_FACTOR,
  timer:sleep(erlang:max(0, round(TimeInterval_ms * length(Pairs) - Toc_millisec))).

prepare_and_send_each(_TransmitterEts, _TimeInterval_ms, _Batch, _BatchIdx, []) -> ok;
prepare_and_send_each(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, [ClientWorkerPair | ClientWorkerPairsTail]) ->
  case stop_requested() of
    true -> throw(stop_casting);
    false -> ok
  end,
  Tic = erlang:timestamp(), % frequency relates to each send
  {RouterHost,RouterPort} = ets:lookup_element(TransmitterEts, my_router, ?DATA_IDX),
  case Batch of
  {<<>>, _Type} ->
    ets:update_counter(TransmitterEts, batches_skipped, 1);
  {NerlTensor, Type} ->
    {ClientName,WorkerName} = ClientWorkerPair,
    MyName = ets:lookup_element(TransmitterEts, my_name, ?DATA_IDX),
    case take_credit(TransmitterEts, ClientName) of
      true -> sendBatch(TransmitterEts, MyName,{NerlTensor, Type}, BatchIdx, ClientName,WorkerName,RouterHost,RouterPort);
      false -> ets:update_counter(TransmitterEts, batches_skipped, 1) % stream without credit
    end,
    Toc_millisec = timer:now_diff(erlang:timestamp(), Tic) * ?MICRO_TO_MILLI_FACTOR,
    SleepDuration = erlang:max(0,  round(TimeInterval_ms - Toc_millisec)),
    timer:sleep(SleepDuration);
  _ISSUE ->
    ets:update_counter(TransmitterEts, batches_issue, 1)
  end,
  prepare_and_send_each(TransmitterEts, TimeInterval_ms, Batch, BatchIdx, ClientWorkerPairsTail).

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
  BatchesWithIndexes = lists:zip(BatchesIndexes, BatchesListToSend),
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
  BatchesWithIndexes = lists:zip(WorkerIdxBatchIdxTuples, BatchesListToSend),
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
  BatchesWithIndexes = lists:zip(WorkerIdxBatchIdxTuples, BatchesListToSend), % Tuple {{BatchIdx, WorkerIdx}, Batch}
  Skipped = count_skipped(TransmitterEts, fun() -> lists:foreach(BatchFunc, BatchesWithIndexes) end),
  ets:update_counter(TransmitterEts, batches_sent, length(BatchesListToSend) - Skipped),
  send_method_random(TransmitterEts, Epochs, TimeInterval_ms, ClientWorkerPairs, BatchesListToSend, EpochIdx + 1).

no_workers() ->
  ?LOG_ERROR("source has no known worker to send to (check the workers of the source): no batch sent"),
  ok.
