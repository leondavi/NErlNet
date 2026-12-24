%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Tests of nerlResultsCodec (NRES v1, legacy json, negotiation).
%%%
%%% The golden chunk is shared with the apiServer tests
%%% (src_py/apiServer/tests/test_results_decode.py): both sides must
%%% encode the records below to exactly these bytes.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlResultsCodec_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(GOLDEN_FILE, filename:join([filename:dirname(?FILE), "..", "..", "..",
                                    "src_py", "apiServer", "tests", "fixtures", "nres_v1_golden.bin"])).

%% float NerlTensor [1,2,1] = [0.5, -1.5]; int32 NerlTensor [2,1,1] = [7, -3] (legacy layout: dims as elements)
golden_float_tensor() ->
  << <<V:32/float-little>> || V <- [1.0, 2.0, 1.0, 0.5, -1.5] >>.
golden_int32_tensor() ->
  << <<V:32/signed-little>> || V <- [2, 1, 1, 7, -3] >>.

golden_header() ->
  #{phase => prediction, last => true, phase_seq => 7, chunk_seq => 3}.

golden_records() ->
  [{nerlResultsCodec:result_key(w1, s1, 0, 1700000000123, 125.0, "tok", float), golden_float_tensor()},
   {nerlResultsCodec:result_key(w2, s1, 1, 1700000000456, 250.0, <<"tok">>, int32), golden_int32_tensor()}].

result_key_test() ->
  ?assertEqual(<<"w1#s1#0#1700000000123#1.25000000000000000000e+02#tok#float">>,
               nerlResultsCodec:result_key(w1, s1, 0, 1700000000123, 125.0, "tok", float)),
  %% same text as the v1 list based key of the main server
  Legacy = "w9#s2#5#42#" ++ float_to_list(3.5) ++ "#t#double",
  ?assertEqual(list_to_binary(Legacy), nerlResultsCodec:result_key(w9, s2, 5, 42, 3.5, "t", double)).

golden_encode_test() ->
  {ok, Golden} = file:read_file(?GOLDEN_FILE),
  Encoded = iolist_to_binary(nerlResultsCodec:encode_chunk(golden_header(), golden_records())),
  ?assertEqual(Golden, Encoded).

%% the golden chunk has no tag (written by a main server without one): tag 0
golden_decode_test() ->
  {ok, Golden} = file:read_file(?GOLDEN_FILE),
  ?assertEqual({ok, (golden_header())#{tag => 0}, golden_records()}, nerlResultsCodec:decode_chunk(Golden)),
  %% an explicit tag 0 encodes to the same bytes
  ?assertEqual(Golden, iolist_to_binary(nerlResultsCodec:encode_chunk((golden_header())#{tag => 0}, golden_records()))).

header_layout_test() ->
  Bin = iolist_to_binary(nerlResultsCodec:encode_chunk(#{phase => training, last => false, phase_seq => 1, chunk_seq => 0}, [])),
  ?assertEqual(<<"NRES", 1, 0, 0, 0, 0,0,0,1, 0,0,0,0, 0,0,0,0, 0,0,0,0>>, Bin),
  ?assertEqual(24, byte_size(Bin)).

%% the results tag of the phase run is the last u32 of the header
tag_header_layout_test() ->
  Header = #{phase => prediction, last => true, phase_seq => 2, chunk_seq => 5, tag => 16#DEADBEEF},
  Bin = iolist_to_binary(nerlResultsCodec:encode_chunk(Header, [])),
  ?assertEqual(<<"NRES", 1, 1, 1, 0, 0,0,0,2, 0,0,0,5, 0,0,0,0, 16#DE,16#AD,16#BE,16#EF>>, Bin),
  ?assertEqual({ok, Header, []}, nerlResultsCodec:decode_chunk(Bin)).

tag_round_trip_test_() ->
  Records = [{<<"w1#s1#0#1#1.0#t#float">>, <<1, 2, 3>>}, {<<"w2#s1#1#2#2.0#t#float">>, <<>>}],
  [?_assertEqual({ok, #{phase => training, last => false, phase_seq => 3, chunk_seq => 0, tag => Tag}, Records},
                 nerlResultsCodec:decode_chunk(iolist_to_binary(nerlResultsCodec:encode_chunk(
                   #{phase => training, last => false, phase_seq => 3, chunk_seq => 0, tag => Tag}, Records))))
   || Tag <- [0, 1, 4242, 4294967295]].

round_trip_test() ->
  Records = [{<<"k", (integer_to_binary(N))/binary>>, rand:bytes(N * 7)} || N <- lists:seq(0, 50)],
  Header = #{phase => training, last => false, phase_seq => 4294967295, chunk_seq => 12, tag => 77},
  Bin = iolist_to_binary(nerlResultsCodec:encode_chunk(Header, Records)),
  ?assertEqual({ok, Header, Records}, nerlResultsCodec:decode_chunk(Bin)),
  ExpectedSize = 24 + lists:sum([nerlResultsCodec:record_size(K, V) || {K, V} <- Records]),
  ?assertEqual(ExpectedSize, byte_size(Bin)).

decode_errors_test() ->
  Bin = iolist_to_binary(nerlResultsCodec:encode_chunk(golden_header(), golden_records())),
  ?assertEqual({error, truncated}, nerlResultsCodec:decode_chunk(binary:part(Bin, 0, byte_size(Bin) - 1))),
  ?assertEqual({error, trailing_bytes}, nerlResultsCodec:decode_chunk(<<Bin/binary, 0>>)),
  <<"NRES", _V, Rest/binary>> = Bin,
  ?assertEqual({error, {unsupported_version, 2}}, nerlResultsCodec:decode_chunk(<<"NRES", 2, Rest/binary>>)),
  ?assertEqual({error, bad_header}, nerlResultsCodec:decode_chunk(<<"JUNK">>)).

legacy_json_test() ->
  Records = [{<<"w1#s1#0#1#1.0#t#float">>, <<1, 2, 255>>}],
  ?assertEqual(#{<<"w1#s1#0#1#1.0#t#float">> => [1, 2, 255]},
               jsx:decode(nerlResultsCodec:encode_legacy_json(Records), [])),
  ?assertEqual(<<"{}">>, nerlResultsCodec:encode_legacy_json([])).

%% the direct encoder writes exactly the bytes jsx writes for the byte-list term
%% (what 1.7.3 main servers sent): every byte value, empty tensors, keys that need
%% escaping, non-ascii and invalid utf8 keys
legacy_json_same_bytes_as_jsx_test_() ->
  AllBytes = list_to_binary(lists:seq(0, 255)),
  Cases = [[{<<"w1#s1#0#1#1.0#t#float">>, AllBytes}],
           [{<<"e">>, <<>>}],
           [{<<"a\"b\\c/d\n\t", 1, 127, "é日"/utf8>>, <<0, 255>>}, {<<"e">>, <<>>}, {<<255, 254, "x">>, <<7>>}],
           [{<<>>, <<9>>}],
           [{<<"k", (integer_to_binary(N))/binary>>, rand:bytes(N * 13)} || N <- lists:seq(0, 200)]],
  [?_assertEqual(jsx:encode(nerlResultsCodec:legacy_json_term(Records)), nerlResultsCodec:encode_legacy_json(Records))
   || Records <- Cases].

negotiation_test_() ->
  [?_assertEqual(nres1, nerlResultsCodec:requested_format(<<"nres1">>)),
   ?_assertEqual(json, nerlResultsCodec:requested_format(undefined)),  % old apiServer: no header
   ?_assertEqual(json, nerlResultsCodec:requested_format(<<"nres9">>)),
   ?_assertEqual(nres1, nerlResultsCodec:resolve_format(nres1, auto)),
   ?_assertEqual(json, nerlResultsCodec:resolve_format(json, auto)),
   ?_assertEqual(json, nerlResultsCodec:resolve_format(nres1, json)),
   ?_assertEqual(nres1, nerlResultsCodec:resolve_format(json, nres1))].
