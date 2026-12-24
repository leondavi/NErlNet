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
%%%
%%% Downlink delta (compression.downlink = delta_int8):
%%%   {based, BaseVersion, {quant, int8, {delta, Q}}}
%%% the int8 change of the global model since version BaseVersion. The server
%%% keeps a downlink reference R (the model every in-sync receiver holds) and
%%% an error feedback residual E: downlink_delta/3 sends Q = int8(G + E - R),
%%% sets R := R + dequant(Q) with the decoder every receiver runs (unpack/3,
%%% so sender and receivers hold the same bits) and E := G + E - R. Only a
%%% receiver that holds version BaseVersion may apply it (base_version/1);
%%% the others get a full model. The full fallback of delta_int8 is none
%%% (float32): a lossy full model would leave a receiver off R for good.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedPayload).
-author("David Leon").

-include("nerlFed.hrl").

-export([pack/4, pack/5, opts/3, unpack/3, unpack/4, accumulate/3, bytes/1, kind/1]).
-export([downlink_delta/3, based/2, base_version/1, downlink_full_codec/1]).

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

%% @doc One downlink delta step of the server (compression.downlink delta_int8).
%% Global = the new global model, Ref = the downlink reference (the model the
%% in-sync receivers hold), Residual = the error feedback residual (undefined:
%% none). Returns {Payload, NewRef, NewResidual}: Payload = int8 of
%% (Global + Residual - Ref) (wrap it with based/2), NewRef = what every receiver
%% decodes from it (unpack/3 on Ref, bit for bit), NewResidual = what the int8
%% step did not deliver (sent with the next change, so NewRef never drifts from
%% the server's model by more than one quantization step).
-spec downlink_delta(nerlFedTensor:nerltensor(), nerlFedTensor:nerltensor(), nerlFedTensor:nerltensor() | undefined) ->
        {tuple(), nerlFedTensor:nerltensor(), nerlFedTensor:nerltensor()}.
downlink_delta(Global0, Ref = {_, Type}, Residual) ->
  Global = nerlFedTensor:convert(Global0, Type),
  Target = case compatible_residual(Residual, Global) of
             undefined -> Global;
             R -> nerlFedTensor:add(Global, R)
           end,
  Payload = pack(Target, Ref, delta_int8, true),
  NewRef = unpack(Payload, Ref, Type),
  {Payload, NewRef, nerlFedTensor:sub(Target, NewRef)}.

%% @doc A downlink delta tagged with the version of the model it applies to.
-spec based(integer(), tuple()) -> tuple().
based(BaseVersion, Payload) -> {based, BaseVersion, Payload}.

%% @doc The model version a payload must be applied to | none (self contained).
-spec base_version(term()) -> term().
base_version({based, BaseVersion, _Payload}) -> BaseVersion;
base_version(_Payload) -> none.

%% @doc Codec of a full model sent on the downlink (join acknowledgements and
%% receivers without the base of a delta): exact float32 for delta_int8.
-spec downlink_full_codec(atom()) -> atom().
downlink_full_codec(delta_int8) -> none;
downlink_full_codec(Codec) -> Codec.

%% @doc Decode a payload into full weights of type Type.
%% Base is required for delta payloads (the global model of the update's base version);
%% for a based payload the caller checks that Base is the model of its base version.
-spec unpack(tuple(), nerlFedTensor:nerltensor() | undefined, atom()) -> nerlFedTensor:nerltensor().
unpack(Payload, Base, Type) -> unpack(Payload, Base, Type, Base).

%% @doc unpack/3 with Expected, a tensor of the model's shape (or undefined):
%% the dims a sparse payload declares (remote input, densified to that many
%% elements) must be those of Expected; without Expected they are bounded by
%% ?FL_MAX_SPARSE_DENSE_ELEMENTS. A payload that fails raises
%% error {nerlfed_payload, Reason}.
-spec unpack(tuple(), nerlFedTensor:nerltensor() | undefined, atom(), nerlFedTensor:nerltensor() | undefined) ->
        nerlFedTensor:nerltensor().
unpack({based, _BaseVersion, Payload}, Base, Type, Expected) -> unpack(Payload, Base, Type, Expected);
unpack({quant, sparse, {_Kind, {_Idx, _Vals, Dims}}} = Payload, Base, Type, Expected) ->
  check_sparse_dims(Dims, Expected),
  unpack_checked(Payload, Base, Type);
unpack(Payload, Base, Type, _Expected) -> unpack_checked(Payload, Base, Type).

check_sparse_dims({X, Y, Z} = Dims, undefined) when is_integer(X), is_integer(Y), is_integer(Z), X > 0, Y > 0, Z > 0 ->
  X * Y * Z =< ?FL_MAX_SPARSE_DENSE_ELEMENTS orelse erlang:error({nerlfed_payload, {sparse_dims_too_large, Dims}});
check_sparse_dims(Dims, undefined) -> erlang:error({nerlfed_payload, {bad_sparse_dims, Dims}});
check_sparse_dims(Dims, Expected) ->
  Dims =:= nerlFedTensor:dims(Expected) orelse erlang:error({nerlfed_payload, {sparse_dims_mismatch, Dims}}).

unpack_checked({based, _BaseVersion, Payload}, Base, Type) -> unpack_checked(Payload, Base, Type);
unpack_checked({full, NT}, _Base, Type) -> nerlFedTensor:convert(NT, Type);
unpack_checked({delta, _NT}, undefined, _Type) -> erlang:error({nerlfed_payload, delta_without_base});
unpack_checked({delta, NT}, Base, Type) -> nerlFedTensor:add(nerlFedTensor:convert(Base, Type), NT);
unpack_checked({quant, int8, {Kind, {Scales, Data, Dims, Chunk}}}, Base, Type) ->
  unpack_checked({Kind, nerlFedTensor:dequantize_int8(Scales, Data, Chunk, Dims, Type)}, Base, Type);
unpack_checked({quant, sparse, {Kind, Sparse = {_Idx, _Vals, _Dims}}}, Base, Type) ->
  unpack_checked({Kind, nerlFedTensor:sparse_to_dense(Sparse, Type)}, Base, Type);
unpack_checked({quant, _WireType, {Kind, NT}}, Base, Type) ->
  unpack_checked({Kind, nerlFedTensor:convert(NT, Type)}, Base, Type).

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
bytes({based, _BaseVersion, Payload}) -> bytes(Payload);
bytes({full, NT}) -> nerlFedTensor:wire_bytes(NT);
bytes({delta, NT}) -> nerlFedTensor:wire_bytes(NT);
bytes({quant, int8, {_Kind, {Scales, Data, _Dims, _Chunk}}}) -> byte_size(Scales) + byte_size(Data);
bytes({quant, sparse, {_Kind, {Idx, Vals, _Dims}}}) -> byte_size(Idx) + byte_size(Vals);
bytes({quant, _WireType, {_Kind, NT}}) -> nerlFedTensor:wire_bytes(NT);
bytes(Other) -> erlang:external_size(Other).

%% @doc full | delta
kind({based, _BaseVersion, Payload}) -> kind(Payload);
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
