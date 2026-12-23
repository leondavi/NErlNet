%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Encoding of model weights exchanged by collaborative learning messages.
%%%
%%% Payload = {full, NT}                    - full weights
%%%         | {delta, NT}                   - weights minus the base (global) model
%%%         | {quant, WireType, {Kind, Q}}  - compressed full/delta weights:
%%%              WireType = float16 | bfloat16  ->  Q = NT in WireType
%%%              WireType = int8                ->  Q = {Scales, Data, Dims, ChunkSize}
%%%              WireType = sparse              ->  Q = {Indices, Values, Dims}
%%% NT = {Binary, Type}. Kind = full | delta.
%%%   int8:   Scales = float32 LE per chunk, Data = raw int8 values
%%%   sparse: Indices = uint32 LE (ascending), Values = float32 LE
%%%
%%% Uplink codecs (compression.uplink) and the payload they produce:
%%%   none                  {full | delta, NT}
%%%   float16 | bfloat16    {quant, WireType, {full | delta, NT}}
%%%   int8                  {quant, int8, {full | delta, Q}}  round to nearest
%%%   int8_stochastic       {quant, int8, {full | delta, Q}}  unbiased stochastic rounding
%%%   delta_int8            {quant, int8, {delta, Q}}         fused (w - base) quantization
%%%   topk | randk          {quant, sparse, {delta, Q}}       ratio of the coordinates,
%%%                         with error feedback (default) the residual of what was
%%%                         not sent is added to the next update
%%% delta_int8 / topk / randk always send a delta and fall back to int8 / none
%%% when there is no base model. Decoders only look at the payload, so every
%%% receiver decodes every codec (older payloads keep their format).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedPayload).
-author("David Leon").

-include("nerlFed.hrl").

-export([pack/4, pack/5, opts/3, unpack/3, accumulate/3, bytes/1, kind/1]).

-type pack_opts() :: #{ratio => float(), error_feedback => boolean(), seed => integer(),
                       residual => nerlFedTensor:nerltensor() | undefined}.
-export_type([pack_opts/0]).

%% @doc Encode Weights for transmission (stateless: no error feedback residual).
%% Codec = an uplink / downlink codec, Delta = boolean(),
%% Base = global weights the delta refers to (undefined disables delta).
-spec pack(nerlFedTensor:nerltensor(), nerlFedTensor:nerltensor() | undefined, atom(), boolean()) -> tuple().
pack(Weights, Base, Codec, Delta) ->
  {Payload, _Residual} = pack(Weights, Base, Codec, Delta, #{error_feedback => false}),
  Payload.

%% @doc Encode Weights with codec options. Returns {Payload, Residual}: the new
%% error feedback residual (topk / randk with error_feedback), otherwise the
%% residual of Opts unchanged.
%% Opts = #{ratio (default 0.01), error_feedback (default true for topk / randk),
%%          seed (stochastic rounding / randk, default 0), residual (default undefined)}.
-spec pack(nerlFedTensor:nerltensor(), nerlFedTensor:nerltensor() | undefined, atom(), boolean(), pack_opts()) ->
  {tuple(), nerlFedTensor:nerltensor() | undefined}.
pack(Weights, Base, Codec, Delta, Opts) ->
  Residual = maps:get(residual, Opts, undefined),
  case lists:member(Codec, ?FL_DELTA_ONLY_CODECS) of
    true when Base =/= undefined -> pack_delta(Weights, Base, Codec, Opts);
    true -> {compress(full, Weights, no_base_fallback(Codec), Opts), Residual};
    false ->
      {Kind, NT} = case Delta andalso Base =/= undefined of
                     true -> {delta, nerlFedTensor:sub(Weights, Base)};
                     false -> {full, Weights}
                   end,
      {compress(Kind, NT, Codec, Opts), Residual}
  end.

%% @doc Codec options from a client configuration map (ratio, error_feedback,
%% uplink as sent in fl_join_ack), a per update seed and the current residual.
-spec opts(map(), integer(), nerlFedTensor:nerltensor() | undefined) -> pack_opts().
opts(Cfg, Seed, Residual) ->
  Uplink = maps:get(uplink, Cfg, ?FL_DEFAULT_UPLINK),
  #{ratio => maps:get(ratio, Cfg, ?FL_DEFAULT_COMPRESSION_RATIO),
    error_feedback => maps:get(error_feedback, Cfg, ?FL_DEFAULT_ERROR_FEEDBACK(Uplink)),
    seed => Seed,
    residual => Residual}.

%% @doc Decode a payload into full weights of type Type.
%% Base is required for delta payloads (the global model of the update's base version).
-spec unpack(tuple(), nerlFedTensor:nerltensor() | undefined, atom()) -> nerlFedTensor:nerltensor().
unpack({full, NT}, _Base, Type) -> nerlFedTensor:convert(NT, Type);
unpack({delta, _NT}, undefined, _Type) -> erlang:error({nerlfed_payload, delta_without_base});
unpack({delta, NT}, Base, Type) -> nerlFedTensor:add(nerlFedTensor:convert(Base, Type), NT);
unpack({quant, int8, {Kind, {Scales, Data, Dims, Chunk}}}, Base, Type) ->
  unpack({Kind, nerlFedTensor:dequantize_int8(Scales, Data, Chunk, Dims, Type)}, Base, Type);
unpack({quant, sparse, {Kind, Sparse = {_Idx, _Vals, _Dims}}}, Base, Type) ->
  unpack({Kind, nerlFedTensor:sparse_to_dense(Sparse, Type)}, Base, Type);
unpack({quant, _WireType, {Kind, NT}}, Base, Type) ->
  unpack({Kind, nerlFedTensor:convert(NT, Type)}, Base, Type).

%% @doc Streaming aggregation: Acc += W * content of the payload, decoded inside
%% the accumulator (int8 blocks and sparse updates are never densified).
%% Returns {Acc, Kind, Norm}: Kind = full | delta (for a delta the caller adds
%% W * Base once per round), Norm = L2 norm of the content.
-spec accumulate(tuple(), nerlFedTensor:accumulator(), number()) -> {nerlFedTensor:accumulator(), full | delta, float()}.
accumulate({Kind, NT}, Acc, W) when Kind =:= full; Kind =:= delta ->
  {Acc1, Norm} = nerlFedTensor:acc_add(Acc, NT, W),
  {Acc1, Kind, Norm};
accumulate({quant, int8, {Kind, Block}}, Acc, W) ->
  {Acc1, Norm} = nerlFedTensor:acc_add_int8(Acc, Block, W),
  {Acc1, Kind, Norm};
accumulate({quant, sparse, {Kind, Sparse}}, Acc, W) ->
  {Acc1, Norm} = nerlFedTensor:acc_add_sparse(Acc, Sparse, W),
  {Acc1, Kind, Norm};
accumulate({quant, _WireType, {Kind, NT}}, Acc, W) ->
  {Acc1, Norm} = nerlFedTensor:acc_add(Acc, NT, W),
  {Acc1, Kind, Norm}.

%% @doc Payload bytes on the wire (tensor data only).
-spec bytes(tuple()) -> non_neg_integer().
bytes({full, NT}) -> nerlFedTensor:wire_bytes(NT);
bytes({delta, NT}) -> nerlFedTensor:wire_bytes(NT);
bytes({quant, int8, {_Kind, {Scales, Data, _Dims, _Chunk}}}) -> byte_size(Scales) + byte_size(Data);
bytes({quant, sparse, {_Kind, {Idx, Vals, _Dims}}}) -> byte_size(Idx) + byte_size(Vals);
bytes({quant, _WireType, {_Kind, NT}}) -> nerlFedTensor:wire_bytes(NT);
bytes(Other) -> erlang:external_size(Other).

%% @doc full | delta
kind({quant, _, {Kind, _}}) -> Kind;
kind({Kind, _}) -> Kind.

%%%===================================================================
%%% Internal
%%%===================================================================

compress(Kind, NT, none, _Opts) -> {Kind, NT};
compress(Kind, NT, int8, _Opts) ->
  {Scales, Data, Dims} = nerlFedTensor:quantize_int8(NT, ?FL_INT8_CHUNK_SIZE),
  {quant, int8, {Kind, {Scales, Data, Dims, ?FL_INT8_CHUNK_SIZE}}};
compress(Kind, NT, int8_stochastic, Opts) ->
  {Scales, Data, Dims} = nerlFedTensor:quantize_int8_stochastic(NT, ?FL_INT8_CHUNK_SIZE, maps:get(seed, Opts, 0)),
  {quant, int8, {Kind, {Scales, Data, Dims, ?FL_INT8_CHUNK_SIZE}}};
compress(Kind, NT, WireType, _Opts) when WireType =:= float16; WireType =:= bfloat16 ->
  {quant, WireType, {Kind, nerlFedTensor:convert(NT, WireType)}}.

%% delta only codecs without a base model (e.g. a gossip peer)
no_base_fallback(delta_int8) -> int8;
no_base_fallback(_Sparse) -> none.

pack_delta(Weights, Base, delta_int8, Opts) ->
  {Scales, Data, Dims} = nerlFedTensor:delta_int8(Weights, Base, ?FL_INT8_CHUNK_SIZE, nearest),
  {{quant, int8, {delta, {Scales, Data, Dims, ?FL_INT8_CHUNK_SIZE}}}, maps:get(residual, Opts, undefined)};
pack_delta(Weights, Base, Method, Opts) when Method =:= topk; Method =:= randk ->
  Delta = nerlFedTensor:sub(Weights, Base),
  K = nerlFedTensor:sparse_k(nerlFedTensor:num_elements(Delta), maps:get(ratio, Opts, ?FL_DEFAULT_COMPRESSION_RATIO)),
  Seed = maps:get(seed, Opts, 0),
  case maps:get(error_feedback, Opts, ?FL_DEFAULT_ERROR_FEEDBACK(Method)) of
    true ->
      {Sparse, Residual} = nerlFedTensor:ef_compress(Delta, compatible_residual(maps:get(residual, Opts, undefined), Delta),
                                                     Method, K, Seed),
      {{quant, sparse, {delta, Sparse}}, Residual};
    false ->
      Sparse = case Method of
                 topk -> nerlFedTensor:topk(Delta, K);
                 randk -> nerlFedTensor:randk(Delta, K, Seed)
               end,
      {{quant, sparse, {delta, Sparse}}, undefined}
  end.

%% a residual of another shape (e.g. another model) is dropped
compatible_residual(undefined, _Delta) -> undefined;
compatible_residual(Residual, Delta) ->
  case nerlFedTensor:dims(Residual) =:= nerlFedTensor:dims(Delta) of
    true -> nerlFedTensor:convert(Residual, nerlFedTensor:type(Delta));
    false -> undefined
  end.
