%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc NerlFrame v1 (contract K9): binary envelope of inter-entity messages.
%%%
%%% A frame is a fixed 32 byte header, the variable header (action, source,
%%% destination names) and the payload at hdr_len. The payload is the legacy
%%% final-hop body (term_to_binary(Body)), so a destination dispatches it
%%% exactly like a legacy request and routers never decode it: they parse the
%%% header, rewrite the destination list / TTL and forward
%%% [NewHeader, PayloadSubBinary].
%%%
%%% Messages above maxChunkBytes travel as chunks (flag CHUNK, chunk_idx,
%%% chunk_cnt, total_len = message length); chunk size is
%%% ceil(total_len / chunk_cnt) and the last chunk carries the remainder, so
%%% every frame length follows from its header and an HTTP body can carry
%%% several consecutive frames (coalescing).
%%%
%%% Also builds the legacy router bodies (term_to_binary({Dest, {Action, Body}})
%%% and the broadcast variant) straight from a frame payload without decoding
%%% it, used when a link is downgraded to legacy.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFrame).
-author("David Leon").

-include("nerlTransport.hrl").

-export([new/6, encode/1, encode_header/1, frame_bytes/1]).
-export([decode/1, decode_all/1, decode_parts/1, payload_len/1, payload_bin/1]).
-export([chunk/2, chunk_count/2, is_chunk/1, is_last/1]).
-export([compress/1, compress/2, maybe_inflate/2, maybe_inflate/3]).
-export([legacy_unicast_body/3, legacy_broadcast_body/3]).
-export([legacy_unicast_ext/3, legacy_broadcast_ext/3, split_legacy_router_body/1]).

-type frame() :: #nerl_frame{}.
-export_type([frame/0]).

%%% ------------------------------------------------------------------
%%% Building
%%% ------------------------------------------------------------------

%% @doc A whole (unchunked) message frame. Names are atoms, strings or binaries.
-spec new(Class :: 0..3, MsgId :: non_neg_integer(), Action :: term(), Src :: term(),
          Dsts :: [term()], Payload :: binary()) -> frame().
new(Class, MsgId, Action, Src, Dsts, Payload) when is_binary(Payload) ->
  DstBins = [to_bin(D) || D <- Dsts],
  Flags = case length(DstBins) > 1 of true -> ?FRAME_FLAG_BCAST bor ?FRAME_FLAG_LAST; false -> ?FRAME_FLAG_LAST end,
  #nerl_frame{flags = Flags, class = Class, ttl = ?FRAME_DEFAULT_TTL, msg_id = MsgId band 16#FFFFFFFF,
              chunk_idx = 0, chunk_cnt = 1, total_len = byte_size(Payload),
              action = to_bin(Action), src = to_bin(Src), dsts = DstBins, payload = Payload}.

%% @doc Wire form of a frame: [Header, Payload].
-spec encode(frame()) -> iodata().
encode(F = #nerl_frame{payload = Payload}) -> [encode_header(F), Payload].

%% @doc Header of a frame (fixed + variable part). The BCAST flag follows the
%% destination count, so a rewritten destination list keeps it consistent.
-spec encode_header(frame()) -> binary().
encode_header(#nerl_frame{flags = Flags0, class = Class, ttl = Ttl, msg_id = MsgId, chunk_idx = Idx,
                          chunk_cnt = Cnt, total_len = Total, action = Action, src = Src, dsts = Dsts}) ->
  check_name(action, Action),
  check_name(src, Src),
  DstPart = [begin check_name(dst, D), [byte_size(D), D] end || D <- Dsts],
  DstCount = length(Dsts),
  Flags = case DstCount > 1 of
            true -> Flags0 bor ?FRAME_FLAG_BCAST;
            false -> Flags0 band (bnot ?FRAME_FLAG_BCAST)
          end,
  VarLen = byte_size(Action) + byte_size(Src) + iolist_size(DstPart),
  HdrLen = ?FRAME_FIXED_HEADER_BYTES + VarLen,
  HdrLen =< ?FRAME_MAX_HEADER_BYTES orelse erlang:error({frame_header_too_large, HdrLen}),
  iolist_to_binary([<<?FRAME_MAGIC, ?FRAME_VERSION:8, Flags:8, Class:8, Ttl:8, MsgId:32,
                      Idx:32, Cnt:32, Total:32, HdrLen:16, (byte_size(Action)):8, (byte_size(Src)):8,
                      DstCount:16, 0:16>>,
                    Action, Src, DstPart]).

%% @doc Bytes on the wire of a frame (header + payload).
-spec frame_bytes(frame()) -> non_neg_integer().
frame_bytes(F = #nerl_frame{payload = P}) -> byte_size(encode_header(F)) + iolist_size(P).

%% @doc Payload as one binary (a payload parsed from a body read in parts may
%% be a list of sub-binaries).
-spec payload_bin(frame()) -> binary().
payload_bin(#nerl_frame{payload = P}) when is_binary(P) -> P;
payload_bin(#nerl_frame{payload = P}) -> iolist_to_binary(P).

%%% ------------------------------------------------------------------
%%% Parsing
%%% ------------------------------------------------------------------

%% @doc Parses the first frame of Bin. The payload is a sub-binary (no copy).
-spec decode(binary()) -> {ok, frame(), Rest :: binary()} | {error, term()}.
decode(Bin) ->
  case parse_header(Bin) of
    {ok, F, PLen, AfterHeader} when byte_size(AfterHeader) >= PLen ->
      <<Payload:PLen/binary, Tail/binary>> = AfterHeader,
      {ok, F#nerl_frame{payload = Payload}, Tail};
    {ok, _F, _PLen, _} -> {error, truncated_payload};
    {error, _} = Err -> Err
  end.

%% Header of the frame at the start of Bin: {ok, Frame (no payload),
%% PayloadLength, BytesAfterHeader}.
parse_header(<<?FRAME_MAGIC, ?FRAME_VERSION:8, Flags:8, Class:8, Ttl:8, MsgId:32, Idx:32, Cnt:32, Total:32,
               HdrLen:16, ActionLen:8, SrcLen:8, DstCount:16, _Rsv:16, Rest/binary>>) ->
  VarLen = HdrLen - ?FRAME_FIXED_HEADER_BYTES,
  if
    Class >= ?NUM_CLASSES -> {error, {bad_class, Class}};
    Cnt =:= 0 -> {error, zero_chunk_count};
    Idx >= Cnt -> {error, {bad_chunk_index, Idx, Cnt}};
    VarLen < ActionLen + SrcLen + DstCount -> {error, {bad_header_length, HdrLen}};
    byte_size(Rest) < VarLen -> {error, truncated_header};
    true ->
      <<Var:VarLen/binary, AfterHeader/binary>> = Rest,
      case parse_var(Var, ActionLen, SrcLen, DstCount) of
        {ok, Action, Src, Dsts} ->
          case payload_len(Flags, Idx, Cnt, Total) of
            {ok, PLen} ->
              {ok, #nerl_frame{flags = Flags, class = Class, ttl = Ttl, msg_id = MsgId, chunk_idx = Idx,
                               chunk_cnt = Cnt, total_len = Total, action = Action, src = Src,
                               dsts = Dsts, payload = <<>>}, PLen, AfterHeader};
            {error, _} = Err -> Err
          end;
        {error, _} = Err -> Err
      end
  end;
parse_header(<<?FRAME_MAGIC, Version:8, _/binary>>) when Version =/= ?FRAME_VERSION ->
  {error, {unsupported_version, Version}};
parse_header(Bin) when byte_size(Bin) < ?FRAME_FIXED_HEADER_BYTES ->
  {error, truncated_header};
parse_header(_) ->
  {error, bad_magic}.

%% @doc Parses every frame of an HTTP body read as a list of binaries
%% (cowboy chunks) without joining them: headers are joined (small), a payload
%% spanning several parts becomes a list of sub-binaries.
-spec decode_parts([binary()]) -> {ok, [frame()]} | {error, term(), Parsed :: [frame()]}.
decode_parts(Parts) -> decode_parts([P || P <- Parts, P =/= <<>>], []).

decode_parts([], Acc) -> {ok, lists:reverse(Acc)};
decode_parts([Bin], Acc) -> % single part: plain binary parsing
  case decode_all(Bin) of
    {ok, Fs} -> {ok, lists:reverse(Acc, Fs)};
    {error, R, Fs} -> {error, R, lists:reverse(Acc, Fs)}
  end;
decode_parts(Parts, Acc) ->
  case take(?FRAME_FIXED_HEADER_BYTES, Parts) of
    error -> {error, truncated_header, lists:reverse(Acc)};
    {FixedParts, _} ->
      case iolist_to_binary(FixedParts) of
        <<?FRAME_MAGIC, ?FRAME_VERSION:8, _:19/binary, HdrLen:16, _/binary>> when HdrLen >= ?FRAME_FIXED_HEADER_BYTES ->
          case take(HdrLen, Parts) of
            error -> {error, truncated_header, lists:reverse(Acc)};
            {HdrParts, AfterHeader} ->
              case parse_header(iolist_to_binary(HdrParts)) of
                {ok, F, PLen, <<>>} ->
                  case take(PLen, AfterHeader) of
                    error -> {error, truncated_payload, lists:reverse(Acc)};
                    {PayloadParts, Rest} ->
                      Payload = case PayloadParts of
                                  [] -> <<>>;
                                  [One] -> One;
                                  Many -> Many
                                end,
                      decode_parts(Rest, [F#nerl_frame{payload = Payload} | Acc])
                  end;
                {ok, _, _, _} -> {error, bad_header_length, lists:reverse(Acc)};
                {error, R} -> {error, R, lists:reverse(Acc)}
              end
          end;
        Fixed -> case parse_header(Fixed) of
                   {error, R} -> {error, R, lists:reverse(Acc)};
                   _ -> {error, bad_header_length, lists:reverse(Acc)}
                 end
      end
  end.

%% first N bytes of a list of binaries as sub-binaries
take(N, Parts) -> take(N, Parts, []).

take(0, Parts, Acc) -> {lists:reverse(Acc), Parts};
take(_N, [], _Acc) -> error;
take(N, [B | Rest], Acc) when byte_size(B) =< N -> take(N - byte_size(B), Rest, [B | Acc]);
take(N, [B | Rest], Acc) ->
  <<H:N/binary, T/binary>> = B,
  {lists:reverse([H | Acc]), [T | Rest]}.

%% @doc Parses every frame of an HTTP body.
-spec decode_all(binary()) -> {ok, [frame()]} | {error, term(), Parsed :: [frame()]}.
decode_all(Bin) -> decode_all(Bin, []).

decode_all(<<>>, Acc) -> {ok, lists:reverse(Acc)};
decode_all(Bin, Acc) ->
  case decode(Bin) of
    {ok, F, Rest} -> decode_all(Rest, [F | Acc]);
    {error, Reason} -> {error, Reason, lists:reverse(Acc)}
  end.

%% @doc Payload length of a frame from its header fields.
-spec payload_len(frame()) -> non_neg_integer().
payload_len(#nerl_frame{flags = Flags, chunk_idx = Idx, chunk_cnt = Cnt, total_len = Total}) ->
  {ok, Len} = payload_len(Flags, Idx, Cnt, Total),
  Len.

payload_len(_Flags, 0, 1, Total) -> {ok, Total};
payload_len(_Flags, Idx, Cnt, Total) ->
  ChunkSize = ceil_div(Total, Cnt),
  Len = min(ChunkSize, Total - Idx * ChunkSize),
  case Len > 0 of
    true -> {ok, Len};
    false -> {error, {bad_chunk_layout, Idx, Cnt, Total}}
  end.

parse_var(Var, ActionLen, SrcLen, DstCount) ->
  case Var of
    <<Action:ActionLen/binary, Src:SrcLen/binary, DstPart/binary>> ->
      case parse_dsts(DstPart, DstCount, []) of
        {ok, Dsts} -> {ok, Action, Src, Dsts};
        error -> {error, bad_destinations}
      end;
    _ -> {error, truncated_header}
  end.

parse_dsts(_Rest, 0, Acc) -> {ok, lists:reverse(Acc)};
parse_dsts(<<Len:8, Name:Len/binary, Rest/binary>>, N, Acc) -> parse_dsts(Rest, N - 1, [Name | Acc]);
parse_dsts(_, _, _) -> error.

%%% ------------------------------------------------------------------
%%% Chunking
%%% ------------------------------------------------------------------

%% @doc Number of chunks of a payload of Total bytes with MaxChunkBytes.
-spec chunk_count(non_neg_integer(), pos_integer()) -> pos_integer().
chunk_count(Total, MaxChunkBytes) when Total =< MaxChunkBytes -> 1;
chunk_count(Total, MaxChunkBytes) -> ceil_div(Total, MaxChunkBytes).

%% @doc Splits a whole message frame into chunk frames of at most MaxChunkBytes
%% payload (one frame when it fits). Chunk payloads are sub-binaries.
-spec chunk(frame(), pos_integer()) -> [frame()].
chunk(F = #nerl_frame{payload = Payload}, MaxChunkBytes) when not is_binary(Payload) ->
  chunk(F#nerl_frame{payload = iolist_to_binary(Payload)}, MaxChunkBytes);
chunk(F = #nerl_frame{payload = Payload, flags = Flags}, MaxChunkBytes) ->
  Total = byte_size(Payload),
  case chunk_count(Total, MaxChunkBytes) of
    1 -> [F];
    Cnt ->
      ChunkSize = ceil_div(Total, Cnt),
      Base = Flags band (bnot ?FRAME_FLAG_LAST) bor ?FRAME_FLAG_CHUNK,
      [begin
         Off = Idx * ChunkSize,
         Len = min(ChunkSize, Total - Off),
         LastFlag = case Idx =:= Cnt - 1 of true -> ?FRAME_FLAG_LAST; false -> 0 end,
         F#nerl_frame{flags = Base bor LastFlag, chunk_idx = Idx, chunk_cnt = Cnt, total_len = Total,
                      payload = binary:part(Payload, Off, Len)}
       end || Idx <- lists:seq(0, Cnt - 1)]
  end.

is_chunk(#nerl_frame{flags = Flags}) -> Flags band ?FRAME_FLAG_CHUNK =/= 0.
is_last(#nerl_frame{flags = Flags}) -> Flags band ?FRAME_FLAG_LAST =/= 0.

%%% ------------------------------------------------------------------
%%% Compression (flag ZLIB: the whole message payload is zlib compressed)
%%% ------------------------------------------------------------------
%% @doc Compressed message (flag ZLIB). A payload above
%% ?FRAME_MAX_INFLATED_BYTES is refused: receivers drop a message that
%% inflates past it (see maybe_inflate/2).
-spec compress(frame()) -> frame() | {error, {payload_too_large, non_neg_integer(), pos_integer()}}.
compress(F) -> compress(F, ?FRAME_MAX_INFLATED_BYTES).

%% @doc compress/1 with the largest payload MaxBytes.
-spec compress(frame(), pos_integer()) -> frame() | {error, {payload_too_large, non_neg_integer(), pos_integer()}}.
compress(F = #nerl_frame{payload = P, flags = Flags}, MaxBytes) ->
  case iolist_size(P) of
    Size when Size > MaxBytes -> {error, {payload_too_large, Size, MaxBytes}};
    _ ->
      Z = zlib:compress(P),
      F#nerl_frame{payload = Z, total_len = byte_size(Z), flags = Flags bor ?FRAME_FLAG_ZLIB}
  end.

%% @doc Payload of a whole (reassembled) message, inflated when flagged ZLIB.
%% The payload is remote input: the inflated size is bounded by
%% ?FRAME_MAX_INFLATED_BYTES and a corrupt stream is an error, never a crash.
-spec maybe_inflate(non_neg_integer(), binary()) -> {ok, binary()} | {error, term()}.
maybe_inflate(Flags, Payload) -> maybe_inflate(Flags, Payload, ?FRAME_MAX_INFLATED_BYTES).

%% @doc maybe_inflate/2 with the max inflated size MaxBytes.
-spec maybe_inflate(non_neg_integer(), binary(), pos_integer()) -> {ok, binary()} | {error, term()}.
maybe_inflate(Flags, Payload, MaxBytes) when Flags band ?FRAME_FLAG_ZLIB =/= 0 ->
  case nerl_tools:bounded_inflate(Payload, MaxBytes) of
    {ok, Inflated} -> {ok, Inflated};
    {error, too_large} -> {error, {inflated_payload_too_large, MaxBytes}};
    {error, Reason} -> {error, Reason}
  end;
maybe_inflate(_Flags, Payload, _MaxBytes) -> {ok, Payload}.

%%% ------------------------------------------------------------------
%%% Legacy router bodies built from a frame payload (no decode)
%%% Payload = term_to_binary(Body) = <<131, BodyExt/binary>>
%%% ------------------------------------------------------------------

%% @doc term_to_binary({Dest, {Action, Body}}) from Payload = term_to_binary(Body).
%% The payload is remote input and is never decoded: a compressed term is
%% inflated (bounded by its declared size) and spliced, so no atom of the
%% payload is created and Dest need not be an existing atom. A payload that is
%% not an external term raises error {bad_frame_payload, Reason}.
-spec legacy_unicast_body(Dest :: binary() | atom(), Action :: binary() | string(), Payload :: binary()) -> iodata().
legacy_unicast_body(Dest, Action, Payload) ->
  legacy_unicast_ext(Dest, Action, payload_ext(Payload)).

%% @doc term_to_binary({Dests, {Action, Body}}) from Payload = term_to_binary(Body)
%% (see legacy_unicast_body/3).
-spec legacy_broadcast_body([binary() | atom()], binary() | string(), binary()) -> iodata().
legacy_broadcast_body(Dests, Action, Payload) ->
  legacy_broadcast_ext(Dests, Action, payload_ext(Payload)).

%% external format of the payload term without its version byte, uncompressed
payload_ext(<<131, 80, Size:32, Z/binary>>) -> % COMPRESSED: <<131, 80, UncompressedSize:32, Zlib>>
  case Size =< ?FRAME_MAX_INFLATED_BYTES andalso nerl_tools:bounded_inflate(Z, max(Size, 1)) of
    {ok, Ext} when byte_size(Ext) =:= Size, Size > 0 -> Ext;
    {ok, _} -> erlang:error({bad_frame_payload, compressed_size_mismatch});
    false -> erlang:error({bad_frame_payload, {inflated_payload_too_large, Size}});
    {error, Reason} -> erlang:error({bad_frame_payload, Reason})
  end;
payload_ext(<<131, BodyExt/binary>>) when BodyExt =/= <<>> -> BodyExt;
payload_ext(_) -> erlang:error({bad_frame_payload, not_an_external_term}).

%% @doc term_to_binary({Dest, {Action, Body}}) from BodyExt, the external
%% format of Body without its version byte (uncompressed).
-spec legacy_unicast_ext(binary() | atom(), binary() | string(), binary()) -> iodata().
legacy_unicast_ext(Dest, Action, BodyExt) ->
  [<<131, 104, 2>>, atom_ext(Dest), <<104, 2>>, string_ext(Action), BodyExt].

%% @doc term_to_binary({Dests, {Action, Body}}) from BodyExt (see legacy_unicast_ext/3).
-spec legacy_broadcast_ext([binary() | atom()], binary() | string(), binary()) -> iodata().
legacy_broadcast_ext(Dests, Action, BodyExt) ->
  DestsExt = case Dests of
               [] -> <<106>>;
               _ -> [<<108, (length(Dests)):32>>, [atom_ext(D) || D <- Dests], <<106>>]
             end,
  [<<131, 104, 2>>, DestsExt, <<104, 2>>, string_ext(Action), BodyExt].

%% @doc Splits a legacy router body, term_to_binary({Dest, {Action, Body}}) or
%% term_to_binary({Dests, {Action, Body}}), without decoding Body:
%% {ok, Dest | Dests, Action, BodyExt}. Destinations are existing atoms, Action
%% a string, BodyExt the external format of Body without the version byte (a
%% sub-binary, see legacy_unicast_ext/3). not_plain for any other layout
%% (compressed term, other types, an atom that does not exist): decode it.
-spec split_legacy_router_body(binary()) -> {ok, atom() | [atom()], string(), binary()} | not_plain.
split_legacy_router_body(<<131, 104, 2, Rest/binary>>) ->
  case ext_dests(Rest) of
    {ok, Dests, <<104, 2, AfterDests/binary>>} ->
      case ext_string(AfterDests) of
        {ok, Action, BodyExt} when BodyExt =/= <<>> -> {ok, Dests, Action, BodyExt};
        _ -> not_plain
      end;
    _ -> not_plain
  end;
split_legacy_router_body(_) -> not_plain.

ext_dests(<<106, Rest/binary>>) -> {ok, [], Rest};
ext_dests(<<108, N:32, Rest/binary>>) -> ext_atoms(N, Rest, []);
ext_dests(Bin) -> ext_atom(Bin).

ext_atoms(0, <<106, Rest/binary>>, Acc) -> {ok, lists:reverse(Acc), Rest};
ext_atoms(0, _Bin, _Acc) -> error; % improper list
ext_atoms(N, Bin, Acc) ->
  case ext_atom(Bin) of
    {ok, A, Rest} -> ext_atoms(N - 1, Rest, [A | Acc]);
    error -> error
  end.

ext_atom(<<119, L:8, Name:L/binary, Rest/binary>>) -> existing_atom(Name, utf8, Rest);
ext_atom(<<118, L:16, Name:L/binary, Rest/binary>>) -> existing_atom(Name, utf8, Rest);
ext_atom(<<115, L:8, Name:L/binary, Rest/binary>>) -> existing_atom(Name, latin1, Rest);
ext_atom(<<100, L:16, Name:L/binary, Rest/binary>>) -> existing_atom(Name, latin1, Rest);
ext_atom(_) -> error.

existing_atom(Name, Encoding, Rest) ->
  try {ok, binary_to_existing_atom(Name, Encoding), Rest}
  catch error:badarg -> error
  end.

ext_string(<<107, L:16, S:L/binary, Rest/binary>>) -> {ok, binary_to_list(S), Rest};
ext_string(<<106, Rest/binary>>) -> {ok, "", Rest};
ext_string(_) -> error.

%% SMALL_ATOM_UTF8_EXT / ATOM_UTF8_EXT
atom_ext(Name) ->
  Bin = to_bin(Name),
  case byte_size(Bin) of
    L when L < 256 -> [<<119, L:8>>, Bin];
    L -> [<<118, L:16>>, Bin]
  end.

%% STRING_EXT for a byte list (what term_to_binary produces for "action")
string_ext(Action) ->
  Bin = to_bin(Action),
  case byte_size(Bin) of
    0 -> <<106>>; % "" is NIL_EXT
    L when L < 65536 -> [<<107, L:16>>, Bin]
  end.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
check_name(_What, Name) when byte_size(Name) =< ?FRAME_MAX_NAME_BYTES -> ok;
check_name(What, Name) -> erlang:error({frame_name_too_long, What, Name}).

ceil_div(A, B) -> (A + B - 1) div B.

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A);
to_bin(L) when is_list(L) -> unicode:characters_to_binary(L).
