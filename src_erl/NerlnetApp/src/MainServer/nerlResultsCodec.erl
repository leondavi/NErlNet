%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Phase results encoding of the main server.
%%%
%%% Results (loss values of training, predictions of prediction) are kept by
%%% the main server as {KeyBin, NerlTensorBin} records, KeyBin being
%%% Worker#Source#BatchID#BatchTS#TimeNIF#Token#Type. They reach the apiServer
%%% either as
%%%   - NRES v1 chunks (POST /phaseResults, application/x-nerl-results), see
%%%     mainServerDefs.hrl for the layout; the apiServer decoder is
%%%     src_py/apiServer/decoderHttpMainServer.py (decode_nres_chunk)
%%%   - legacy json: {"Key": [byte, byte, ...], ...} (POST /trainRes, /predRes);
%%%     the byte-list expansion happens only here, at encoding time.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlResultsCodec).
-author("David Leon").

-include("mainServerDefs.hrl").

-export([result_key/7, record_size/2]).
-export([encode_chunk/2, decode_chunk/1]).
-export([legacy_json_term/1, encode_legacy_json/1]).
-export([resolve_format/2, requested_format/1]).

-type record() :: {Key :: binary(), NerlTensor :: binary()}.
-type phase() :: training | prediction.
%% tag: results tag of the phase run (x-nerl-results-tag of clientsPhaseUpdate),
%% 0 when the apiServer sent none; optional when encoding (0), always decoded
-type chunk_header() :: #{phase := phase(), last := boolean(), phase_seq := non_neg_integer(),
                          chunk_seq := non_neg_integer(), tag => non_neg_integer()}.
-export_type([record/0, chunk_header/0]).

%%% ------------------------------------------------------------------
%%% Records
%%% ------------------------------------------------------------------

%% @doc Result key: WorkerName#SourceName#BatchID#BatchTS#TimeNIF#WorkerToken#NerlTensorType
-spec result_key(atom(), atom(), integer(), integer(), number(), string() | binary() | atom(), atom()) -> binary().
result_key(WorkerName, SourceName, BatchID, BatchTS, TimeNIF, WorkerToken, NerlTensorType) ->
  Sep = ?PHASE_RES_VALUES_IN_KEY_SEPARATOR,
  iolist_to_binary([atom_to_binary(WorkerName), Sep, atom_to_binary(SourceName), Sep,
                    integer_to_binary(BatchID), Sep, integer_to_binary(BatchTS), Sep,
                    time_to_iodata(TimeNIF), Sep, to_iodata(WorkerToken), Sep,
                    atom_to_binary(NerlTensorType)]).

%% @doc Encoded size in bytes of a record inside an NRES chunk.
-spec record_size(binary(), binary()) -> non_neg_integer().
record_size(Key, NerlTensor) ->
  byte_size(Key) + byte_size(NerlTensor) + ?NRES_RECORD_OVERHEAD_BYTES.

time_to_iodata(Time) when is_float(Time) -> float_to_list(Time); % same text as the v1 keys
time_to_iodata(Time) when is_integer(Time) -> float_to_list(float(Time)).

to_iodata(Value) when is_binary(Value) -> Value;
to_iodata(Value) when is_atom(Value) -> atom_to_binary(Value);
to_iodata(Value) when is_integer(Value) -> integer_to_binary(Value);
to_iodata(Value) when is_list(Value) -> Value.

%%% ------------------------------------------------------------------
%%% NRES v1
%%% ------------------------------------------------------------------

%% @doc NRES v1 chunk of Records (iodata; the tensors are not copied).
-spec encode_chunk(chunk_header(), [record()]) -> iodata().
encode_chunk(#{phase := Phase, last := Last, phase_seq := PhaseSeq, chunk_seq := ChunkSeq} = ChunkHeader, Records) ->
  Flags = case Last of true -> ?NRES_FLAG_LAST; false -> 0 end,
  Tag = maps:get(tag, ChunkHeader, 0),
  Header = <<(?NRES_MAGIC)/binary, ?NRES_VERSION:8, (phase_code(Phase)):8, Flags:8, 0:8,
             (u32(PhaseSeq)):32, (u32(ChunkSeq)):32, (length(Records)):32, (u32(Tag)):32>>,
  [Header | [encode_record(Key, Tensor) || {Key, Tensor} <- Records]].

encode_record(Key, Tensor) when byte_size(Key) =< ?NRES_MAX_KEY_BYTES ->
  [<<(byte_size(Key)):16>>, Key, <<(byte_size(Tensor)):32>>, Tensor].

%% @doc Decodes an NRES v1 chunk (used by the tests and for debugging).
-spec decode_chunk(binary()) -> {ok, chunk_header(), [record()]} | {error, term()}.
decode_chunk(<<"NRES", ?NRES_VERSION:8, PhaseCode:8, Flags:8, _Rsv:8,
               PhaseSeq:32, ChunkSeq:32, Count:32, Tag:32, Rest/binary>>) ->
  case decode_records(Rest, Count, []) of
    {ok, Records} ->
      case code_phase(PhaseCode) of
        {ok, Phase} ->
          {ok, #{phase => Phase, last => (Flags band ?NRES_FLAG_LAST) =/= 0,
                 phase_seq => PhaseSeq, chunk_seq => ChunkSeq, tag => Tag}, Records};
        error -> {error, {bad_phase, PhaseCode}}
      end;
    Error -> Error
  end;
decode_chunk(<<"NRES", Version:8, _/binary>>) when Version =/= ?NRES_VERSION ->
  {error, {unsupported_version, Version}};
decode_chunk(_) ->
  {error, bad_header}.

decode_records(<<>>, 0, Acc) -> {ok, lists:reverse(Acc)};
decode_records(_Trailing, 0, _Acc) -> {error, trailing_bytes};
decode_records(<<KeyLen:16, Key:KeyLen/binary, Len:32, Tensor:Len/binary, Rest/binary>>, Count, Acc) ->
  decode_records(Rest, Count - 1, [{Key, Tensor} | Acc]);
decode_records(_Truncated, _Count, _Acc) -> {error, truncated}.

phase_code(training) -> ?NRES_PHASE_TRAINING;
phase_code(prediction) -> ?NRES_PHASE_PREDICTION;
phase_code(_Unknown) -> ?NRES_PHASE_TRAINING.

code_phase(?NRES_PHASE_TRAINING) -> {ok, training};
code_phase(?NRES_PHASE_PREDICTION) -> {ok, prediction};
code_phase(_) -> error.

u32(Value) -> Value rem ?NERL_ACK_SEQ_MODULO.

%%% ------------------------------------------------------------------
%%% Legacy json
%%% ------------------------------------------------------------------

%% @doc jsx term of the legacy results message: [{Key, [Byte, ...]}] (json object).
-spec legacy_json_term([record()]) -> [{binary(), [byte()]}].
legacy_json_term(Records) ->
  [{Key, binary_to_list(Tensor)} || {Key, Tensor} <- Records].

%% @doc The legacy results message as json text: the same bytes as
%% jsx:encode(legacy_json_term(Records)), written straight from the tensor
%% binaries (no list of bytes per tensor: ~30x faster on large results).
%% Keys go through jsx (string escaping, invalid utf8 replaced as jsx does).
-spec encode_legacy_json([record()]) -> binary().
encode_legacy_json([]) -> <<"{}">>;
encode_legacy_json(Records) ->
  Texts = byte_texts(),
  [_Comma | Members] = lists:append([[$,, jsx:encode(Key), $:, json_byte_array(Tensor, Texts)] || {Key, Tensor} <- Records]),
  iolist_to_binary([${, Members, $}]).

%% "[b1,b2,...]" of the bytes of Tensor
json_byte_array(<<>>, _Texts) -> <<"[]">>;
json_byte_array(Tensor, Texts) ->
  Body = << <<(element(Byte + 1, Texts))/binary>> || <<Byte>> <= Tensor >>, % "b1,b2,...,bn,"
  [$[, binary:part(Body, 0, byte_size(Body) - 1), $]].

%% {<<"0,">>, <<"1,">>, ..., <<"255,">>}
byte_texts() ->
  list_to_tuple([<<(integer_to_binary(Byte))/binary, ",">> || Byte <- lists:seq(0, 255)]).

%%% ------------------------------------------------------------------
%%% Format negotiation
%%% ------------------------------------------------------------------

%% @doc Format asked by the apiServer: x-nerl-results header value (undefined = old apiServer).
-spec requested_format(binary() | undefined) -> nres1 | json.
requested_format(?NERL_RESULTS_NRES1_BIN) -> nres1;
requested_format(_) -> json.

%% @doc Format of a phase: the nerlnetSettings results.format (auto | json | nres1)
%% overrides the request of the apiServer unless it is auto.
-spec resolve_format(nres1 | json, auto | json | nres1) -> nres1 | json.
resolve_format(Requested, auto) -> Requested;
resolve_format(_Requested, json) -> json;
resolve_format(_Requested, nres1) -> nres1;
resolve_format(Requested, _Unknown) -> Requested.
