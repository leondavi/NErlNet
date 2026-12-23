%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% Nerlnet - streaming transmitter for live sources (sensor / camDummy)
%%%
%%% Pulls NerlTensor batches from the source NIF (camera, tcp/udp/http NRLS
%%% frames, plugins, synthetic signals) and distributes them to workers with
%%% the source sending policy (casting / round robin / random).
%%%
%%% Unlike CSV sources the data is not known in advance: the transmitter sends
%%% NumOfBatches batches (from the experiment flow source piece; 0 = until
%%% stopCasting or end of stream) as they arrive.
%%% License: https://github.com/leondavi/NErlNet/blob/master/LICENSE
%%%-------------------------------------------------------------------
-module(sourceStream).
-author("David Leon").

-include("../nerl_tools.hrl").
-include("../source_definitions_ag.hrl").
-include("sourceNIFdefs.hrl").

-export([is_stream_source_type/1, create_source/4, configure_phase/4, transmit/6]).

%% Source types whose data comes from the source NIF instead of the API server.
is_stream_source_type(Type) when is_atom(Type) -> is_stream_source_type(atom_to_list(Type));
is_stream_source_type(Type) when is_list(Type) ->
  lists:member(Type, [?SOURCE_TYPE_CAMDUMMY_IDX, ?SOURCE_TYPE_SENSOR_IDX,
                      atom_to_list(?SOURCE_TYPE_CAMDUMMY_ATOM), atom_to_list(?SOURCE_TYPE_SENSOR_ATOM)]);
is_stream_source_type(_) -> false.

%% Creates and starts the native source (sockets listen / capture starts now,
%% so producers can connect before the experiment begins).
%% Returns {ok, SourceRef} | {error, Reason}
create_source(MyName, Type, BatchSize, SourceArgs) ->
  TypeStr = case is_atom(Type) of true -> atom_to_list(Type); false -> Type end,
  case catch sourceNIF:set_source_nif(TypeStr, float, BatchSize, SourceArgs) of
    {ok, SourceRef} ->
      case sourceNIF:source_start_nif(SourceRef) of
        ok ->
          Info = sourceNIF:source_info_nif(SourceRef),
          ?LOG_NOTICE("Source ~p streaming via driver ~s, sample shape ~p",
                      [MyName, maps:get(driver, Info), maps:get(shape, Info)]),
          {ok, SourceRef};
        {error, Reason} -> {error, Reason}
      end;
    {error, Reason} -> {error, Reason};
    {'EXIT', Reason} -> {error, Reason}
  end.

%% Applies the phase settings: wire type (e.g. float16 for quantized runs) and batch size.
configure_phase(SourceRef, NerlTensorType, BatchSize, MyName) ->
  case sourceNIF:source_set_output_nif(SourceRef, NerlTensorType, BatchSize) of
    ok -> ok;
    {error, Reason} ->
      ?LOG_ERROR("Source ~p cannot set output type ~p: ~p", [MyName, NerlTensorType, Reason]),
      {error, Reason}
  end.

%% Runs inside the transmitter process (see sourceStatem:transmitter/8).
%% Returns the number of batches handed to the sending policy.
transmit(TransmitterEts, SourceRef, NumOfBatches, TimeInterval_ms, ClientWorkerPairs, Method) ->
  MethodStr = integer_to_list(Method),
  Loop = fun Loop(BatchIdx, EmptyFetches) ->
    Remaining = case NumOfBatches of 0 -> ?SOURCE_STREAM_FETCH_MAX_BATCHES; _ -> NumOfBatches - BatchIdx end,
    StopRequested = sourceSendingPolicies:stop_requested(),
    if
      StopRequested -> BatchIdx;
      Remaining =< 0 -> BatchIdx;
      true ->
        MaxBatches = min(Remaining, ?SOURCE_STREAM_FETCH_MAX_BATCHES),
        case sourceNIF:source_get_batches_nif(SourceRef, MaxBatches, ?SOURCE_STREAM_FETCH_TIMEOUT_MS) of
          {ok, [], eos} -> BatchIdx;
          {ok, [], more} ->
            log_idle(TransmitterEts, EmptyFetches + 1),
            Loop(BatchIdx, EmptyFetches + 1);
          {ok, Batches, Status} ->
            NextIdx = send_batches(TransmitterEts, Batches, BatchIdx, TimeInterval_ms, ClientWorkerPairs, MethodStr),
            case Status of
              eos -> NextIdx;
              more -> Loop(NextIdx, 0)
            end;
          {error, Reason} ->
            ?LOG_ERROR("Source stream fetch failed: ~p", [Reason]),
            BatchIdx
        end
    end
  end,
  Loop(0, 0).

%%% Internal ----------------------------------------------------------

send_batches(_Ets, [], BatchIdx, _Interval, _Pairs, _Method) -> BatchIdx;
send_batches(Ets, [Batch | Rest], BatchIdx, Interval, Pairs, Method) ->
  Targets = select_targets(Method, BatchIdx, Pairs),
  Skipped0 = ets:lookup_element(Ets, batches_skipped, ?DATA_IDX),
  sourceSendingPolicies:prepare_and_send(Ets, Interval, Batch, BatchIdx, Targets),
  %% batches dropped for lack of credit (flow control) are not sent
  Skipped = ets:lookup_element(Ets, batches_skipped, ?DATA_IDX) - Skipped0,
  ets:update_counter(Ets, batches_sent, length(Targets) - Skipped),
  send_batches(Ets, Rest, BatchIdx + 1, Interval, Pairs, Method).

%% casting: every worker gets every batch; round robin / random: one worker per batch
select_targets(_Method, _BatchIdx, []) -> []; % no known worker: nothing to send to
select_targets(?SOURCE_POLICY_ROUNDROBIN_IDX, BatchIdx, Pairs) ->
  [lists:nth((BatchIdx rem length(Pairs)) + 1, Pairs)];
select_targets(?SOURCE_POLICY_RANDOM_IDX, _BatchIdx, Pairs) ->
  [lists:nth(rand:uniform(length(Pairs)), Pairs)];
select_targets(_Casting, _BatchIdx, Pairs) -> Pairs.

log_idle(TransmitterEts, EmptyFetches) when EmptyFetches rem ?SOURCE_STREAM_IDLE_LOG_EVERY =:= 0 ->
  MyName = ets:lookup_element(TransmitterEts, my_name, ?DATA_IDX),
  ?LOG_WARNING("Source ~p: no sensor data for ~p ms - is the producer connected?",
               [MyName, EmptyFetches * ?SOURCE_STREAM_FETCH_TIMEOUT_MS]);
log_idle(_TransmitterEts, _EmptyFetches) -> ok.
