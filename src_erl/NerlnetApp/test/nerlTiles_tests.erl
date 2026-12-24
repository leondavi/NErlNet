%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of image tiles (nerlTiles): geometry, configuration
%%% validation, cropping of NerlTensor batches of every wire type and the
%%% per worker crop of the source transmitter.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTiles_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

fusion(Members, Tiles) ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"tl">>, <<"paradigm">> => <<"fusion">>,
             <<"roles">> => #{<<"members">> => Members, <<"fuser">> => <<"f">>},
             <<"tiles">> => Tiles}], #{}),
  C.

config_error(Fun) ->
  try Fun(), no_error
  catch throw:{nerlfed_config_error, Msg} -> Msg
  end.

%%% geometry -----------------------------------------------------------------

geometry_even_split_test() ->
  ?assertEqual([{0, 0, 14, 14}, {0, 14, 14, 14}, {14, 0, 14, 14}, {14, 14, 14, 14}],
               nerlTiles:geometry({1, 28, 28}, {2, 2}, 0)).

geometry_uneven_split_covers_the_image_test() ->
  %% 28 rows in 3 strips: equal strips of ceil(28/3) = 10 rows starting at 0, 9, 18
  ?assertEqual([{0, 0, 10, 28}, {9, 0, 10, 28}, {18, 0, 10, 28}], nerlTiles:geometry({1, 28, 28}, {3, 1}, 0)).

geometry_overlap_test() ->
  %% 16 = 2 tiles of ceil((16 + 2) / 2) = 9 sharing 2 rows/cols
  ?assertEqual([{0, 0, 9, 9}, {0, 7, 9, 9}, {7, 0, 9, 9}, {7, 7, 9, 9}], nerlTiles:geometry({3, 16, 16}, {2, 2}, 2)).

geometry_cover_property_test() ->
  [begin
     Rects = nerlTiles:geometry({1, H, W}, {R, C}, O),
     ?assertEqual(R * C, length(Rects)),
     [{_, _, TH, TW} | _] = Rects,
     [?assertMatch({_, _, TH, TW}, Rect) || Rect <- Rects],                 % equal sizes
     [?assert(Y0 >= 0 andalso X0 >= 0 andalso Y0 + TH =< H andalso X0 + TW =< W) || {Y0, X0, _, _} <- Rects],
     Covered = lists:usort([{Y, X} || {Y0, X0, _, _} <- Rects, Y <- lists:seq(Y0, Y0 + TH - 1), X <- lists:seq(X0, X0 + TW - 1)]),
     ?assertEqual(H * W, length(Covered))                                   % every pixel is in a tile
   end || H <- [1, 5, 16, 28, 31], W <- [3, 17, 28], R <- [1, 2, 3], C <- [1, 2, 4], O <- [0, 1, 3], R =< H, C =< W].

%%% configuration ---------------------------------------------------------------

parse_defaults_member_i_takes_tile_i_test() ->
  C = fusion([<<"m1">>, <<"m2">>, <<"m3">>, <<"m4">>], #{<<"image">> => <<"1x28x28">>, <<"grid">> => <<"2x2">>}),
  #{tiles := Spec} = C,
  ?assertMatch(#{image := {1, 28, 28}, grid := {2, 2}, overlap := 0, tile := {14, 14}}, Spec),
  ?assertMatch(#{index := 3, rect := {14, 14, 14, 14}}, nerlTiles:tile_of(m4, Spec)),
  ?assertEqual(none, nerlTiles:tile_of(f, Spec)),
  Crops = nerlTiles:crops_of_workers([C]),
  ?assertEqual([m1, m2, m3, m4], lists:sort(maps:keys(Crops))).

parse_list_forms_and_assignment_test() ->
  #{tiles := Spec} = fusion(<<"a,b">>, #{<<"image">> => [28, 28], <<"grid">> => [<<"1">>, 2], <<"overlap">> => <<"2">>,
                                         <<"assignment">> => #{<<"a">> => 1, <<"b">> => <<"0">>}}),
  ?assertMatch(#{image := {1, 28, 28}, tile := {28, 15}}, Spec),
  ?assertMatch(#{index := 1, rect := {0, 13, 28, 15}}, nerlTiles:tile_of(a, Spec)),
  ?assertMatch(#{index := 0, rect := {0, 0, 28, 15}}, nerlTiles:tile_of(b, Spec)).

parse_errors_test() ->
  Base = #{<<"image">> => <<"1x8x8">>, <<"grid">> => <<"2x2">>},
  ?assertMatch("collaboration tl: tiles.grid has 4 tiles but there are 2 members" ++ _,
               config_error(fun() -> fusion([<<"a">>, <<"b">>], Base) end)),
  ?assertMatch("collaboration tl: tiles.image is missing" ++ _,
               config_error(fun() -> fusion([<<"a">>], #{<<"grid">> => <<"1x1">>}) end)),
  ?assertMatch("collaboration tl: tiles.grid 9x1 has more tiles than image pixels" ++ _,
               config_error(fun() -> fusion([<<"a">>], Base#{<<"grid">> => <<"9x1">>}) end)),
  ?assertMatch("collaboration tl: unknown key(s)" ++ _,
               config_error(fun() -> fusion([<<"a">>], Base#{<<"grid">> => <<"1x1">>, <<"stride">> => 2}) end)),
  ?assertMatch("collaboration tl: tiles.assignment index 4 is out of range" ++ _,
               config_error(fun() -> fusion([<<"a">>], Base#{<<"assignment">> => #{<<"a">> => 4}}) end)),
  ?assertMatch("collaboration tl: tiles.assignment has no tile for member(s) [b]" ++ _,
               config_error(fun() -> fusion([<<"a">>, <<"b">>], Base#{<<"assignment">> => #{<<"a">> => 0}}) end)),
  ?assertMatch("collaboration tl: tiles.assignment names worker(s) [z]" ++ _,
               config_error(fun() -> fusion([<<"a">>], Base#{<<"assignment">> => #{<<"a">> => 0, <<"z">> => 1}}) end)),
  ?assertMatch("collaboration tl: tiles.image must hold positive integers" ++ _,
               config_error(fun() -> fusion([<<"a">>], Base#{<<"image">> => <<"0x8">>, <<"grid">> => <<"1x1">>}) end)),
  %% tiles belong to fusion
  ?assertMatch("collaboration fl: tiles are supported by the fusion paradigm only" ++ _,
               config_error(fun() ->
                              nerlFedConfig:parse_collaborations(
                                [#{<<"name">> => <<"fl">>, <<"roles">> => #{<<"server">> => <<"s">>, <<"clients">> => [<<"c">>]},
                                   <<"tiles">> => Base}], #{})
                            end)).

%% numbers given as text are plain ASCII digits, like the Python validator
%% (tiles.py): "+1", "-0" or "1x+8x8" are not accepted
text_numbers_are_ascii_digits_test() ->
  Base = #{<<"image">> => <<"1x8x8">>, <<"grid">> => <<"2x2">>},
  Members = [<<"a">>, <<"b">>, <<"c">>, <<"d">>],
  ?assertMatch(#{overlap := 1}, maps:get(tiles, fusion(Members, Base#{<<"overlap">> => <<" 1 ">>}))),
  [?assertMatch("collaboration tl: tiles.overlap must be a non negative integer" ++ _,
                config_error(fun() -> fusion(Members, Base#{<<"overlap">> => V}) end)) || V <- [<<"+1">>, <<"-0">>, <<>>]],
  ?assertMatch("collaboration tl: tiles.image must be a non negative integer" ++ _,
               config_error(fun() -> fusion(Members, Base#{<<"image">> => <<"1x+8x8">>}) end)),
  ?assertMatch("collaboration tl: tiles.assignment index must be a non negative integer" ++ _,
               config_error(fun() -> fusion([<<"a">>], Base#{<<"assignment">> => #{<<"a">> => <<"+0">>}}) end)).

no_tiles_section_keeps_fusion_unchanged_test() ->
  [C] = nerlFedConfig:parse_collaborations(
          [#{<<"name">> => <<"v">>, <<"paradigm">> => <<"fusion">>,
             <<"roles">> => #{<<"members">> => [<<"a">>, <<"b">>], <<"fuser">> => <<"f">>}}], #{}),
  ?assertNot(maps:is_key(tiles, C)),
  ?assertEqual(#{}, nerlTiles:crops_of_workers([C])).

%%% cropping -------------------------------------------------------------------

%% two samples of a 2x4x6 (CHW) image followed by 3 labels
rows() ->
  [[float(S * 1000 + I) || I <- lists:seq(0, 2 * 4 * 6 - 1)] ++ [float(S), 0.0, 1.0] || S <- [1, 2]].

crop_matches_reference_for_every_type_test() ->
  Spec = nerlTiles:parse(#{<<"image">> => <<"2x4x6">>, <<"grid">> => <<"2x3">>, <<"overlap">> => <<"1">>},
                         [t0, t1, t2, t3, t4, t5], "t"),
  [begin
     Crop = nerlTiles:tile_of(Member, Spec),
     Expected = [nerlTiles:crop_values(Row, Crop) || Row <- Rows],
     Batch = nerlFedTensor:from_list(lists:append(Rows), {2, length(hd(Rows)), 1}, Type),
     {ok, Tile} = nerlTiles:crop(Batch, Crop),
     Width = nerlTiles:tile_size(Crop) + 3,
     ?assertEqual({2, Width, 1}, nerlFedTensor:dims(Tile)),
     ?assertEqual(Type, element(2, Tile)),
     %% same values as cropping the decoded rows (the wire type's rounding included)
     DecodedRows = rows_of(nerlFedTensor:to_list(Batch), length(hd(Rows))),
     ?assertEqual(lists:append([nerlTiles:crop_values(R, Crop) || R <- DecodedRows]), nerlFedTensor:to_list(Tile)),
     case Type of
       double -> ?assertEqual(lists:append(Expected), nerlFedTensor:to_list(Tile));
       _ -> ok
     end
   end || Rows <- [rows()], Member <- [t0, t3, t5], Type <- [double, float, int32, int16, float16, bfloat16, uint8, int8]].

crop_tile_layout_test() ->
  %% 1x4x4 image 0..15, tile 1 of a 2x2 grid is rows 0-1, columns 2-3
  Spec = nerlTiles:parse(#{<<"image">> => <<"4x4">>, <<"grid">> => <<"2x2">>}, [a, b, c, d], "t"),
  Row = [float(I) || I <- lists:seq(0, 15)] ++ [7.0],
  {ok, Tile} = nerlTiles:crop(nerlFedTensor:from_list(Row, {1, 17, 1}, float), nerlTiles:tile_of(b, Spec)),
  ?assertEqual([2.0, 3.0, 6.0, 7.0, 7.0], nerlFedTensor:to_list(Tile)),
  {ok, Tile3} = nerlTiles:crop(nerlFedTensor:from_list(Row, {1, 17, 1}, float), nerlTiles:tile_of(d, Spec)),
  ?assertEqual([10.0, 11.0, 14.0, 15.0, 7.0], nerlFedTensor:to_list(Tile3)).

crop_without_labels_test() ->
  %% predict batches may carry the image only
  Spec = nerlTiles:parse(#{<<"image">> => <<"4x4">>, <<"grid">> => <<"1x2">>}, [a, b], "t"),
  Rows = [float(I) || I <- lists:seq(0, 31)],
  {ok, Tile} = nerlTiles:crop(nerlFedTensor:from_list(Rows, {2, 16, 1}, float), nerlTiles:tile_of(b, Spec)),
  ?assertEqual({2, 8, 1}, nerlFedTensor:dims(Tile)),
  ?assertEqual([2.0, 3.0, 6.0, 7.0, 10.0, 11.0, 14.0, 15.0, 18.0, 19.0, 22.0, 23.0, 26.0, 27.0, 30.0, 31.0],
               nerlFedTensor:to_list(Tile)).

crop_rejects_short_rows_test() ->
  Spec = nerlTiles:parse(#{<<"image">> => <<"4x4">>, <<"grid">> => <<"1x2">>}, [a, b], "t"),
  ?assertEqual({error, {row_shorter_than_image, 10, 16}},
               nerlTiles:crop(nerlFedTensor:from_list(lists:duplicate(10, 1.0), {1, 10, 1}, float), nerlTiles:tile_of(a, Spec))),
  ?assertMatch({error, _}, nerlTiles:crop({<<1, 2, 3>>, float}, nerlTiles:tile_of(a, Spec))).

%%% source transmitter ----------------------------------------------------------

source_tile_batch_test() ->
  C = fusion([<<"a">>, <<"b">>], #{<<"image">> => <<"4x4">>, <<"grid">> => <<"1x2">>}),
  put(nerl_tile_crops, nerlTiles:crops_of_workers([C])),
  try
    Batch = nerlFedTensor:from_list([float(I) || I <- lists:seq(0, 15)] ++ [1.0, 0.0], {1, 18, 1}, float),
    {ok, A} = sourceSendingPolicies:tile_batch(Batch, "a"),
    ?assertEqual([0.0, 1.0, 4.0, 5.0, 8.0, 9.0, 12.0, 13.0, 1.0, 0.0], nerlFedTensor:to_list(A)),
    {ok, B} = sourceSendingPolicies:tile_batch(Batch, b),
    ?assertEqual([2.0, 3.0, 6.0, 7.0, 10.0, 11.0, 14.0, 15.0, 1.0, 0.0], nerlFedTensor:to_list(B)),
    %% workers outside the tiled collaboration receive the whole batch
    ?assertEqual({ok, Batch}, sourceSendingPolicies:tile_batch(Batch, "w9")),
    ?assertMatch({error, _}, sourceSendingPolicies:tile_batch(nerlFedTensor:from_list([1.0], {1, 1, 1}, float), a))
  after
    erase(nerl_tile_crops)
  end.

rows_of([], _N) -> [];
rows_of(L, N) -> {R, Rest} = lists:split(N, L), [R | rows_of(Rest, N)].

%%% golden vectors shared with src_py/apiServer/tiles.py ------------------------

geometry_golden_test() ->
  Root = filename:dirname(filename:dirname(filename:dirname(filename:dirname(filename:absname(?FILE))))),
  {ok, Bin} = file:read_file(filename:join(Root, "src_erl/NerlnetApp/test/data/tiles/geometry_golden.json")),
  #{<<"cases">> := Cases} = jsx:decode(Bin, [return_maps]),
  ?assert(length(Cases) > 50),
  [?assertEqual([list_to_tuple(R) || R <- Rects], nerlTiles:geometry({C, H, W}, {Rows, Cols}, O))
   || #{<<"image">> := [C, H, W], <<"grid">> := [Rows, Cols], <<"overlap">> := O, <<"rects">> := Rects} <- Cases].

%%% backward compatibility ------------------------------------------------------

%% legacy distributedSystemType 7 (tiles) configurations keep loading: no
%% collaboration is made of them (plain workers grouped by distributedSystemToken,
%% combined offline by the apiServer's StatsTiles)
legacy_type7_dc_loads_without_collaborations_test() ->
  Root = filename:dirname(filename:dirname(filename:dirname(filename:dirname(filename:absname(?FILE))))),
  {ok, Bin} = file:read_file(filename:join(Root, "src_erl/NerlnetApp/test/data/legacy_models/examples/tiles3_mnist_example/dc_12w_12c_13d_4s_4r_tiles_rr.json")),
  DC = jsx:decode(Bin, [return_maps]),
  ?assertEqual([], nerlFedConfig:from_dc(DC)),
  ?assertEqual(#{}, nerlTiles:crops_of_workers(nerlFedConfig:from_dc(DC))).
