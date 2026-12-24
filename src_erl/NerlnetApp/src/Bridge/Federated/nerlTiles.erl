%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Image tiles of a fusion collaboration (its "tiles" section).
%%%
%%% Every member of a tiled fusion collaboration learns from one tile of the
%%% image; at prediction time the fuser combines the members' predictions of
%%% the same {source, batch} (soft voting or majority, nerlFedFusion), so the
%%% fused prediction sees the whole image.
%%%
%%%   "tiles": {"image": "1x28x28",   C x H x W of one sample (H x W means C = 1)
%%%             "grid": "2x2",        tile rows x tile columns
%%%             "overlap": 0,         pixels shared by neighbouring tiles (>= 0)
%%%             "assignment": {"w1": 0, ...}}   optional, default: member i -> tile i
%%%
%%% Samples are the rows of a batch (NerlTensor {Samples, RowWidth, 1}): the
%%% first C*H*W values of a row are the image in CHW (planar, row-major) order;
%%% the values after it (labels) are kept as they are. A tile keeps that
%%% layout, [C x TH x TW tile | labels], so a member model takes
%%% input_tensor_shape [batch, C, TH, TW].
%%%
%%% The source cuts the tiles: a batch sent to a member is cropped to the
%%% member's tile (sourceSendingPolicies), so every member receives only its
%%% part of the image and the source sends no more than one image per batch.
%%%
%%% Geometry (identical in src_py/apiServer/tiles.py): all tiles have the same
%%% size TH = ceil((H + (R - 1) * overlap) / R) (TW likewise) and are spread
%%% evenly over the image, tile row r starting at round_half_up(r * (H - TH) /
%%% (R - 1)); together they cover the image. Tiles are numbered row-major
%%% (index = r * Cols + c).
%%%
%%% Configuration errors are raised as throw({nerlfed_config_error, Message})
%%% like nerlFedConfig.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTiles).
-author("David Leon").

-export([parse/3, geometry/3, tile_of/2, crop/2, crop_values/2, tile_size/1]).
-export([crops_of_workers/1, crop_for/2]).

-define(LEGACY_TYPES, [float, double, int32, int16]).

-type rect() :: {non_neg_integer(), non_neg_integer(), pos_integer(), pos_integer()}.
-type spec() :: #{image := {pos_integer(), pos_integer(), pos_integer()},
                  grid := {pos_integer(), pos_integer()},
                  overlap := non_neg_integer(),
                  tile := {pos_integer(), pos_integer()},
                  rects := [rect()],
                  assignment := #{atom() => non_neg_integer()}}.
-type crop() :: #{image := {pos_integer(), pos_integer(), pos_integer()}, rect := rect(), index := non_neg_integer()}.
-export_type([spec/0, crop/0]).

%%%===================================================================
%%% Configuration
%%%===================================================================

%% @doc Parse and validate the "tiles" section (binary keyed json map) of a
%% fusion collaboration with the given members.
-spec parse(map(), [atom()], string()) -> spec().
parse(Json, Members, Name) when is_map(Json) ->
  Known = [<<"image">>, <<"grid">>, <<"overlap">>, <<"assignment">>],
  case [K || K <- maps:keys(Json), not lists:member(K, Known)] of
    [] -> ok;
    Unknown -> config_error("collaboration ~s: unknown key(s) ~p in tiles (expected ~p)", [Name, Unknown, Known])
  end,
  Image = case dims(maps:get(<<"image">>, Json, undefined), Name, "tiles.image") of
            [H, W] -> {1, H, W};
            [C, H, W] -> {C, H, W};
            Other -> config_error("collaboration ~s: tiles.image must be CxHxW or HxW, got ~p", [Name, Other])
          end,
  Grid = case dims(maps:get(<<"grid">>, Json, undefined), Name, "tiles.grid") of
           [R, Cols] -> {R, Cols};
           Other2 -> config_error("collaboration ~s: tiles.grid must be RowsxCols, got ~p", [Name, Other2])
         end,
  Overlap = non_neg_int(maps:get(<<"overlap">>, Json, 0), Name, "tiles.overlap"),
  {_, H0, W0} = Image,
  {R0, C0} = Grid,
  (R0 =< H0 andalso C0 =< W0) orelse
    config_error("collaboration ~s: tiles.grid ~bx~b has more tiles than image pixels ~bx~b", [Name, R0, C0, H0, W0]),
  (Overlap =:= 0 orelse R0 > 1 orelse C0 > 1) orelse
    config_error("collaboration ~s: tiles.overlap needs more than one tile", [Name]),
  Rects = geometry(Image, Grid, Overlap),
  {_, _, TH, TW} = hd(Rects),
  NumTiles = R0 * C0,
  Assignment = assignment(maps:get(<<"assignment">>, Json, undefined), Members, NumTiles, Name),
  #{image => Image, grid => Grid, overlap => Overlap, tile => {TH, TW}, rects => Rects, assignment => Assignment};
parse(Other, _Members, Name) ->
  config_error("collaboration ~s: tiles must be an object, got ~p", [Name, Other]).

%% @doc Tiles of an image {C, H, W} cut by a grid {Rows, Cols}: [{Y0, X0, TH, TW}]
%% row-major (equal sizes, spread evenly, covering the image). The overlap is
%% capped so that a tile is never larger than the image.
-spec geometry({pos_integer(), pos_integer(), pos_integer()}, {pos_integer(), pos_integer()}, non_neg_integer()) -> [rect()].
geometry({_C, H, W}, {R, Cols}, Overlap) ->
  TH = min(H, ceil_div(H + (R - 1) * Overlap, R)),
  TW = min(W, ceil_div(W + (Cols - 1) * Overlap, Cols)),
  [{start(Ri, R, H, TH), start(Ci, Cols, W, TW), TH, TW} || Ri <- lists:seq(0, R - 1), Ci <- lists:seq(0, Cols - 1)].

%% @doc The crop of a member: #{image, rect, index} | none (not in the assignment).
-spec tile_of(atom(), spec()) -> none | crop().
tile_of(Member, #{image := Image, rects := Rects, assignment := Assignment}) ->
  case maps:find(Member, Assignment) of
    {ok, Index} -> #{image => Image, rect => lists:nth(Index + 1, Rects), index => Index};
    error -> none
  end.

%% @doc C x TH x TW values of one tile.
-spec tile_size(crop()) -> pos_integer().
tile_size(#{image := {C, _H, _W}, rect := {_Y0, _X0, TH, TW}}) -> C * TH * TW.

%% @doc #{Worker => Crop} of every member of every tiled collaboration.
-spec crops_of_workers([map()]) -> #{atom() => crop()}.
crops_of_workers(Collabs) ->
  maps:from_list([{W, tile_of(W, Spec)} || #{tiles := Spec = #{assignment := A}} <- Collabs, W <- maps:keys(A)]).

%% @doc The batch a worker receives: cropped to its tile when the worker is a
%% tile member (Crops from crops_of_workers/1), unchanged otherwise.
-spec crop_for({binary(), atom()}, crop() | none) -> {ok, {binary(), atom()}} | {error, term()}.
crop_for(Batch, none) -> {ok, Batch};
crop_for(Batch, Crop) -> crop(Batch, Crop).

%%%===================================================================
%%% Cropping
%%%===================================================================

%% @doc Crop every sample (row) of a batch to the tile: {ok, Tile} or
%% {error, Reason} (e.g. rows shorter than the image). The values after the
%% image (labels) are kept; the NerlTensor type is unchanged.
-spec crop({binary(), atom()}, crop()) -> {ok, {binary(), atom()}} | {error, term()}.
crop({Bin, Type}, Crop = #{image := {C, H, W}, rect := {Y0, X0, TH, TW}}) ->
  try
    ES = elem_size(Type),
    {{X, Y, Z}, Data} = decode_dims(Bin, Type),
    RowWidth = Y * Z,
    ImageLen = C * H * W,
    if
      X =:= 0 orelse RowWidth < ImageLen ->
        {error, {row_shorter_than_image, RowWidth, ImageLen}};
      byte_size(Data) =/= X * RowWidth * ES ->
        {error, {bad_size, {X, Y, Z}, byte_size(Data)}};
      true ->
        RowBytes = RowWidth * ES,
        ImageBytes = ImageLen * ES,
        Spans = [{((Ch * H + Yy) * W + X0) * ES, TW * ES} || Ch <- lists:seq(0, C - 1), Yy <- lists:seq(Y0, Y0 + TH - 1)],
        Rows = [begin
                  Row = binary_part(Data, I * RowBytes, RowBytes),
                  [[binary_part(Row, Off, Len) || {Off, Len} <- Spans],
                   binary_part(Row, ImageBytes, RowBytes - ImageBytes)]
                end || I <- lists:seq(0, X - 1)],
        NewWidth = tile_size(Crop) + (RowWidth - ImageLen),
        {ok, {iolist_to_binary([encode_dims({X, NewWidth, 1}, Type), Rows]), Type}}
    end
  catch
    error:Reason -> {error, Reason}
  end.

%% @doc Crop one sample given as a list of values (reference implementation, tests).
-spec crop_values([number()], crop()) -> [number()].
crop_values(Row, #{image := {C, H, W}, rect := {Y0, X0, TH, TW}}) ->
  {Image, Rest} = lists:split(C * H * W, Row),
  Arr = list_to_tuple(Image),
  [element((Ch * H + Yy) * W + Xx + 1, Arr) || Ch <- lists:seq(0, C - 1), Yy <- lists:seq(Y0, Y0 + TH - 1),
                                               Xx <- lists:seq(X0, X0 + TW - 1)] ++ Rest.

%%%===================================================================
%%% Internal
%%%===================================================================

start(_I, 1, _Size, _Tile) -> 0;
start(I, N, Size, Tile) -> (2 * I * (Size - Tile) + (N - 1)) div (2 * (N - 1)). % round half up of I*(Size-Tile)/(N-1)

ceil_div(A, B) -> (A + B - 1) div B.

assignment(undefined, Members, NumTiles, Name) ->
  length(Members) =:= NumTiles orelse
    config_error("collaboration ~s: tiles.grid has ~b tiles but there are ~b members; list one member per tile "
                 "(member i takes tile i) or give tiles.assignment", [Name, NumTiles, length(Members)]),
  maps:from_list(lists:zip(Members, lists:seq(0, NumTiles - 1)));
assignment(Map, Members, NumTiles, Name) when is_map(Map) ->
  Assigned = maps:from_list([{to_atom(W), tile_index(I, NumTiles, Name)} || {W, I} <- maps:to_list(Map)]),
  case [W || W <- maps:keys(Assigned), not lists:member(W, Members)] of
    [] -> ok;
    NotMembers -> config_error("collaboration ~s: tiles.assignment names worker(s) ~p that are not members", [Name, lists:sort(NotMembers)])
  end,
  case [W || W <- Members, not maps:is_key(W, Assigned)] of
    [] -> ok;
    Missing -> config_error("collaboration ~s: tiles.assignment has no tile for member(s) ~p", [Name, Missing])
  end,
  Assigned;
assignment(Other, _Members, _NumTiles, Name) ->
  config_error("collaboration ~s: tiles.assignment must be an object {member: tile index}, got ~p", [Name, Other]).

tile_index(I, NumTiles, Name) ->
  N = non_neg_int(I, Name, "tiles.assignment index"),
  N < NumTiles orelse config_error("collaboration ~s: tiles.assignment index ~b is out of range [0, ~b]", [Name, N, NumTiles - 1]),
  N.

%% "1x28x28", <<"1x28x28">>, [1, 28, 28] or [<<"1">>, ...] -> [1, 28, 28] (positive integers)
dims(undefined, Name, Field) -> config_error("collaboration ~s: ~s is missing", [Name, Field]);
dims(V, Name, Field) when is_binary(V) ->
  Parts = string:lexemes(string:lowercase(binary_to_list(V)), "x"),
  Parts =/= [] orelse config_error("collaboration ~s: ~s must be like 1x28x28, got ~p", [Name, Field, V]),
  [pos_int(string:trim(D), Name, Field) || D <- Parts];
dims(V, Name, Field) when is_list(V), V =/= [] -> [pos_int(D, Name, Field) || D <- V];
dims(V, Name, Field) -> config_error("collaboration ~s: ~s must be a string like 1x28x28 or a list, got ~p", [Name, Field, V]).

pos_int(V, Name, Field) ->
  N = non_neg_int(V, Name, Field),
  N > 0 orelse config_error("collaboration ~s: ~s must hold positive integers, got ~p", [Name, Field, V]),
  N.

non_neg_int(V, _Name, _Field) when is_integer(V), V >= 0 -> V;
non_neg_int(V, Name, Field) when is_binary(V) -> non_neg_int(binary_to_list(V), Name, Field);
non_neg_int(V, Name, Field) when is_list(V) ->
  %% plain ASCII digits, like tiles.py (string:to_integer/1 also takes "+1" and "-0")
  Digits = string:trim(V),
  case Digits =/= [] andalso lists:all(fun(Ch) -> is_integer(Ch) andalso Ch >= $0 andalso Ch =< $9 end, Digits) of
    true -> list_to_integer(Digits);
    false -> config_error("collaboration ~s: ~s must be a non negative integer, got ~p", [Name, Field, V])
  end;
non_neg_int(V, Name, Field) -> config_error("collaboration ~s: ~s must be a non negative integer, got ~p", [Name, Field, V]).

to_atom(V) when is_atom(V) -> V;
to_atom(V) when is_binary(V) -> binary_to_atom(string:trim(V));
to_atom(V) when is_list(V) -> list_to_atom(string:trim(V)).

config_error(Fmt, Args) ->
  throw({nerlfed_config_error, lists:flatten(io_lib:format(Fmt, Args))}).

%% NerlTensor header (layouts of src_cpp/nerltensor/NerlTensorCodec.h)
decode_dims(Bin, Type) ->
  case lists:member(Type, ?LEGACY_TYPES) of
    true ->
      S = elem_size(Type),
      <<XB:S/binary, YB:S/binary, ZB:S/binary, Data/binary>> = Bin,
      {{dim(XB, Type), dim(YB, Type), dim(ZB, Type)}, Data};
    false ->
      <<X:32/unsigned-little, Y:32/unsigned-little, Z:32/unsigned-little, Data/binary>> = Bin,
      {{X, Y, Z}, Data}
  end.

encode_dims({X, Y, Z}, Type) ->
  case lists:member(Type, ?LEGACY_TYPES) of
    true -> [enc_dim(D, Type) || D <- [X, Y, Z]];
    false -> <<X:32/unsigned-little, Y:32/unsigned-little, Z:32/unsigned-little>>
  end.

dim(<<V:64/float-little>>, double) -> round(V);
dim(<<V:32/float-little>>, float) -> round(V);
dim(<<V:32/signed-little>>, int32) -> V;
dim(<<V:16/signed-little>>, int16) -> V.

enc_dim(D, double) -> <<(float(D)):64/float-little>>;
enc_dim(D, float) -> <<(float(D)):32/float-little>>;
enc_dim(D, int32) -> <<D:32/signed-little>>;
enc_dim(D, int16) -> <<D:16/signed-little>>.

elem_size(double) -> 8;
elem_size(float) -> 4;
elem_size(int32) -> 4;
elem_size(int16) -> 2;
elem_size(float16) -> 2;
elem_size(bfloat16) -> 2;
elem_size(uint8) -> 1;
elem_size(int8) -> 1;
elem_size(Other) -> erlang:error({unsupported_type, Other}).
