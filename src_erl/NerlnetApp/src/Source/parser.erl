%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc
%%%
%%% @end
%%% Created : 19. Apr 2021 4:27 AM
%%%-------------------------------------------------------------------
-module(parser).
-author("kapelnik").
-include("../nerl_tools.hrl").

-define(CORE_NUM, erlang:system_info(logical_processors_available)).
-define(PARALLELIZATION_FACTOR, 2).

%% API
-export([parseCSV/4, batchesProcFunc/4]).
-export([dataStrToNumeric_NumHandler/1,dataStrToNumeric_lineHandler/5]).


parseCSV(SourceName, BatchSize, NerlTensorType, CSVData)->
  ErlType = nerlTensor:erl_type_conversion(list_to_existing_atom(NerlTensorType)), % remote input: no new atom
  put(erl_tensor_type, ErlType),
  try
    Res = parse_file(SourceName, BatchSize, NerlTensorType, ErlType, CSVData), %% change so read data only when sending (currently loading all data)
    erlang:garbage_collect(), % free memory after parsing due to large data processing
    Res
  catch
    {error,Er} ->
      nerl_tools:setup_logger(?MODULE),
      %% the data that failed to parse is kept for debugging: run/<source>_tmpData.csv
      %% in the private runtime root (exclusive temp file + rename)
      FileName = filename:join(nerl_paths:run_dir(), atom_to_list(SourceName) ++ "_" ++ ?TMP_DATA_ADDR),
      case catch nerl_paths:write_private_file(FileName, CSVData) of
        ok -> logger:error("couldn't parse the CSV data of ~p (~p), data saved to ~ts", [SourceName, Er, FileName]);
        WriteError -> logger:error("couldn't parse the CSV data of ~p (~p), saving it to ~ts failed: ~p",
                                   [SourceName, Er, FileName, WriteError])
      end
  end.


%%this parser takes a CSV folder containing chunked data, parsing into a list of binary.
%%each record in the line is a batch of samples
parse_file(_SourceName, BatchSize, NerlTensorType, ErlType, Data) ->
  % {ok, Data} = file:read_file(File_Address),
  %% CRLF must be tried before CR/LF alone, otherwise CRLF files yield empty lines
  Lines = [L || L <- re:split(Data, "\r\n|\n|\r", [{return,binary}]), L =/= <<>>],
  %% TODO: create NIF that does dataStrToNumericData. In = ["1,2,3,4", "5,6,7,8", ....] => out = [[1,2,3,4],[5,6,7,8],....] (make sure to take type into account)
  ListOfLinesOfData = dataStrToNumericData(Lines , ErlType),
  SampleSize = length(hd(ListOfLinesOfData)),
  ListOfBatches = generateListOfBatches(ListOfLinesOfData, BatchSize),
  ListOfTensors = encodeListOfBatchesToNerlTensorsBinBatches(ListOfBatches, get(erl_tensor_type), NerlTensorType, SampleSize),
  {ListOfTensors, SampleSize}.

dataStrToNumeric_NumHandler({NumStr, ErlType}) -> 
  % NumStrFixed =
  %       case NumStr of
  %       [$-,$.|Rest]  -> "-0."++Rest;
  %       [$.|Rest]     -> "0."++Rest;
  %       Str -> Str
  %     end,
  Trimmed = string:trim(NumStr),
  case ErlType of
    erl_float -> to_float(Trimmed);
    erl_int -> round(to_float(Trimmed));
    _ -> io:format("Error: unknown erl_tensor_type: ~p~n", [ErlType]), none
  end.

%% Accepts "1", "1.5", "-2e-05", "3.0E+2", "+4" (pandas writes small floats as 1e-05)
to_float([$+ | Rest]) -> to_float(Rest);
to_float(Str) ->
  case string:to_float(Str) of
    {F, []} -> F;
    _ ->
      case string:to_integer(Str) of
        {I, []} -> float(I);
        {I, [E | Exp]} when E =:= $e; E =:= $E -> % integer mantissa with exponent: "1e-05"
          list_to_float(integer_to_list(I) ++ ".0e" ++ Exp);
        _ -> erlang:error({not_a_number, Str})
      end
  end.
      

dataStrToNumeric_lineHandler(PIPD, LineOfData, EtsTable, EtsKey, ErlType) -> 
  Splitted = string:split(binary_to_list(LineOfData), ",", all),
  SampleStrList = [{Sample, ErlType} || Sample <- Splitted],
  SampleNumericList = lists:map(fun dataStrToNumeric_NumHandler/1, SampleStrList),
  ets:insert(EtsTable, {EtsKey, SampleNumericList}),
  PIPD ! done.

dataStrToNumeric_sync(0) -> ok;
dataStrToNumeric_sync(PF) ->
  receive 
    done -> dataStrToNumeric_sync(PF-1);
    _Other -> throw("unexpected message in source parse")
  end.


dataStrToNumericParallelLoop(_PF, _EtsTable, [], _ErlType, _LastKey) -> done;
dataStrToNumericParallelLoop(PF, EtsTable, ListOfLinesOfData, ErlType, LastKey) when length(ListOfLinesOfData) >= PF -> % PF - Parallelization Factor
  {ListOfLinesOfDataToBeProcessed, ListOfLinesOfDataRest} = lists:split(PF, ListOfLinesOfData),
  IdxList = lists:seq(LastKey,LastKey+PF-1),
  PIPD = self(),
  lists:zipwith(fun(LineOfData, Idx) -> spawn_link(?MODULE,dataStrToNumeric_lineHandler,[PIPD, LineOfData, EtsTable, Idx, ErlType]) end, ListOfLinesOfDataToBeProcessed, IdxList),
  dataStrToNumeric_sync(PF),
  dataStrToNumericParallelLoop(PF, EtsTable, ListOfLinesOfDataRest, ErlType, LastKey+PF);

dataStrToNumericParallelLoop(PF, EtsTable, ListOfLinesOfData, ErlType, LastKey) ->
  PIPD = self(),
  CurrentKey = LastKey + 1,
  dataStrToNumeric_lineHandler(PIPD, hd(ListOfLinesOfData), EtsTable, CurrentKey, ErlType),
  receive 
    done -> dataStrToNumericParallelLoop(PF, EtsTable, tl(ListOfLinesOfData), ErlType, CurrentKey);
    _Other -> throw("unexpected message in source parse")
  end.
  

dataStrToNumericData(ListOfLinesOfData , ErlType)->
  EtsTable = ets:new(data_str_to_numeric_data, [ordered_set, public]),
  dataStrToNumericParallelLoop(?PARALLELIZATION_FACTOR, EtsTable, ListOfLinesOfData, ErlType, 0),
  NumericDataList = [ element(?DATA_IDX, Attribute) || Attribute <- ets:tab2list(EtsTable)],
  ets:delete(EtsTable), NumericDataList.

generateListOfBatches(ListOfList, BatchSize) -> generateListOfBatches(ListOfList, BatchSize, []).

generateListOfBatches([], _BatchSize, Ret) -> Ret;
generateListOfBatches(ListOfList, BatchSize, Ret) when (BatchSize >= length(ListOfList))-> Ret++[lists:flatten(ListOfList)];
generateListOfBatches(ListOfList, BatchSize, Ret) ->
  {NewBatch, Rest} = lists:split(BatchSize, ListOfList),
  generateListOfBatches(Rest, BatchSize, Ret ++ [lists:flatten(NewBatch)]).


batchesProcFunc(PPID, Table, BatchesKey, BatchFunc) ->
      Batches = ets:lookup_element(Table, BatchesKey, ?DATA_IDX),
      Result = lists:map(BatchFunc, Batches),
      ResultKeyName = list_to_atom(atom_to_list(BatchesKey)++"Res"),
      ets:insert(Table, {ResultKeyName, Result}),
      PPID ! done.

encodeListOfBatchesToNerlTensorsBinBatches(ListOfBatches, ErlType, TargetBinaryType, SampleSize) ->
  NerlTensorAtom = list_to_existing_atom(TargetBinaryType),
  BatchFunc =
    fun(Batch) ->
      NumOfSamples = round(length(Batch)/SampleSize),
      if NumOfSamples == 0 -> {<<>>, TargetBinaryType};
      true ->
        XDim = float(NumOfSamples),
        YDim = float(SampleSize),
        ZDim = 1.0,
        % io:format("sending conversion: ~p ~p ~n ",[{[XDim, YDim, ZDim | Batch], ErlType}, TargetBinaryType]),
        _NewTensor = nerlTensor:nerltensor_conversion({[XDim, YDim, ZDim | Batch], ErlType}, NerlTensorAtom)
      end
    end,
  {UpBatches, DownBatches} = lists:split(length(ListOfBatches) div 2, ListOfBatches),

  %% unnamed table: several sources on one node may parse concurrently
  Table = ets:new(encode_batches, [public]),
  ets:insert(Table, {upBatches, UpBatches}),
  ets:insert(Table, {downBatches, DownBatches}),
  spawn_link(?MODULE, batchesProcFunc, [self(), Table, upBatches, BatchFunc]),
  spawn_link(?MODULE, batchesProcFunc, [self(), Table, downBatches, BatchFunc]),
  receive 
    done -> cont;
    _Other -> throw("unexpected message in source parse")
  end,
  receive 
    done -> cont;
    _Other2 -> throw("unexpected message in source parse")
  end,
  UpRes = ets:lookup_element(Table, upBatchesRes, ?DATA_IDX),
  DownRes = ets:lookup_element(Table, downBatchesRes, ?DATA_IDX),

  ets:delete(Table),
  UpRes ++ DownRes.

