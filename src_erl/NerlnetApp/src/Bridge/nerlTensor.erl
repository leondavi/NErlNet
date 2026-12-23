-module(nerlTensor).
-author("David Leon").

-include_lib("kernel/include/logger.hrl").
-include("nerlTensor.hrl").

-export([nerltensor_sum_erl/2]).
-export([sum_nerltensors_lists/2, sum_nerltensors_lists_erl/2 , split_cols_erl_tensor/3, pairwise_reduce/2]).
% Erlang list <-> binary NerlTensor helpers (backend independent nerlTensorNIF)
-export([nerltensor_conversion/2, erl_type_conversion/1, validate_nerltensor_erl/1, get_all_binary_types/0]).

get_all_nerltensor_list_types() -> ?LIST_GROUP_NERLTENSOR_TYPE.

split_cols_erl_tensor(Tensor , _DataType , SplitColumnIdx) -> %% DataType should determine the variable type for the dimensions and data
      [DimX, DimY, DimZ | Data] = Tensor,
      % io:format("DimX: ~p~n", [DimX]),
      % io:format("DimY: ~p~n", [DimY]),
      % io:format("DimZ: ~p~n", [DimZ]),
      {FeaturesSamples , LabelsSamples} = split_data(Data , round(DimY) , SplitColumnIdx , [] , []),
   %   io:format("FeaturesSamples: ~p~n", [FeaturesSamples]),
      {[DimX , float(SplitColumnIdx) , DimZ] ++ FeaturesSamples , [DimX , DimY - SplitColumnIdx , DimZ] ++ LabelsSamples}.

split_data(Data , NumCols , ColumnIndex , Acc1 , Acc2) when is_list(Data) ->
      %% io:format("Acc1: ~p~n", [Acc1]),
      %% io:format("Acc2: ~p~n", [Acc2]),
      if
            length(Data) == 0 ->
                  {Acc1 , Acc2};
            true ->
                  {RowPart1 , RestDataTemp} = lists:split(ColumnIndex , Data),
                  {RowPart2 , RestData} = lists:split(NumCols - ColumnIndex , RestDataTemp), 
                  Split1 = Acc1 ++ RowPart1,
                  Split2 = Acc2 ++ RowPart2,
                  split_data(RestData , NumCols , ColumnIndex , Split1 , Split2)
      end.
      

nerltensor_sum_erl({NerlTensorErlA, Type}, {NerlTensorErlB, Type}) ->
      ListGroup = lists:member(Type, get_all_nerltensor_list_types()),
      if ListGroup ->
            Dims = lists:sublist(NerlTensorErlA, 1, ?NUMOF_DIMS),
            NerlTensorErlA_NODIMS = lists:sublist(NerlTensorErlA, ?NUMOF_DIMS + 1, length(NerlTensorErlA) - ?NUMOF_DIMS),
            %io:format("nerltensorA nodims: ~p~n", [NerlTensorErlA_NODIMS]),
            NerlTensorErlB_NODIMS = lists:sublist(NerlTensorErlB, ?NUMOF_DIMS + 1, length(NerlTensorErlB) - ?NUMOF_DIMS),
           % io:format("nerltensorB nodims: ~p~n", [NerlTensorErlB_NODIMS]),
            Dims ++ lists:zipwith(fun(X,Y) -> X + Y end, NerlTensorErlA_NODIMS, NerlTensorErlB_NODIMS);
         true -> throw("Bad Type")
      end.

%% sum_nerltensors_lists_erl:
%% sums a list of Erlang list NerlTensors [X, Y, Z | Data]; returns [Sum].
sum_nerltensors_lists_erl([], _ErlType) -> throw("Zero length given to sum_nerltensors_lists_erl");
sum_nerltensors_lists_erl(NerltensorList, ErlType) ->
      [pairwise_reduce(fun(A, B) -> nerltensor_sum_erl({A, ErlType}, {B, ErlType}) end, NerltensorList)].

% sum_nerltensors_lists:
% sums list of nerltensors: NT1 + NT2 + NT3 + ... + NTn; returns [Sum]
% NerltensorList - list of nerltensor binaries (NT1, NT2, NT3, ..., NTn)
% BinaryType should be the same for all NerlTesnors (backend independent nerlTensorNIF)
sum_nerltensors_lists([], _BinaryType) -> throw("Zero length given to sum_nerltensors_lists");
sum_nerltensors_lists(NerltensorList, BinaryType) ->
      [pairwise_reduce(fun(A, B) -> element(1, nerlTensorNIF:sum_nif(A, B, BinaryType)) end, NerltensorList)].

%% @doc Balanced pairwise reduction ((a+b)+(c+d))+e - every element is used for
%% any list length (the previous odd length handling dropped elements).
pairwise_reduce(_Fun, [Single]) -> Single;
pairwise_reduce(Fun, List) -> pairwise_reduce(Fun, pair_up(Fun, List)).

pair_up(Fun, [A, B | Rest]) -> [Fun(A, B) | pair_up(Fun, Rest)];
pair_up(_Fun, Rest) -> Rest.

%%% ------------------------------------------------------------------
%%% Erlang list <-> binary NerlTensor conversion (nerlTensorNIF)
%%% ------------------------------------------------------------------

%% true when X*Y*Z equals the data length of [X, Y, Z | Data]
validate_nerltensor_erl(NerlTensorErl) when is_list(NerlTensorErl) ->
      {[X,Y,Z], NerlTensorRest} = lists:split(?NUMOF_DIMS, NerlTensorErl),
      trunc(X*Y*Z) == length(NerlTensorRest).

%% every binary NerlTensor type
get_all_binary_types() -> ?LIST_BINARY_FLOAT_NERLTENSOR_TYPE ++ ?LIST_BINARY_INT_NERLTENSOR_TYPE.

%% binary type (float, double, ...) -> erl_float | erl_int
erl_type_conversion(BinType) ->
      case lists:keyfind(BinType, 1, ?NERL_TYPES) of
            {_, ErlType} -> ErlType;
            false -> erlang:error({unknown_nerltensor_type, BinType})
      end.

%% {ErlList, erl_float | erl_int} -> {Binary, ResType} (encode)
%% {Binary, BinaryType}           -> {ErlList, erl_float | erl_int} (decode, ResType is the list type)
nerltensor_conversion({NerlTensor, Type}, ResType) ->
      ListTypes = get_all_nerltensor_list_types(),
      {Operation, ErlType, BinType} =
            case {lists:member(Type, ListTypes), lists:member(ResType, ListTypes)} of
                  {true, false} -> {encode, Type, ResType};
                  {false, true} -> {decode, ResType, Type};
                  _ -> throw("invalid types combination")
            end,
      case erl_type_conversion(BinType) of
            ErlType -> ok;
            _ -> throw("invalid types combination")
      end,
      case Operation of
            encode ->
                  case validate_nerltensor_erl(NerlTensor) of
                        true -> nerlTensorNIF:encode_nif(NerlTensor, BinType);
                        false ->
                              ?LOG_ERROR("[nerlTensor] wrong NerlTensor size (X*Y*Z differs from the data length)"),
                              {<<>>, BinType}
                  end;
            decode when is_binary(NerlTensor) -> nerlTensorNIF:decode_nif(NerlTensor, BinType);
            decode -> throw("Given non-binary NerlTensor for decoding!")
      end.
