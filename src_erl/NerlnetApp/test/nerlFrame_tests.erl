%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of NerlFrame v1 (K9): encode/decode, coalesced bodies,
%%% chunk layout, truncation/corruption fuzz and the legacy body splice.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFrame_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

-export([dispatch/3]).

frame(Payload) -> nerlFrame:new(?CLASS_DATA, 42, "batch", s1, [c1], Payload).

roundtrip_test() ->
  Body = {s1, c1, "w1", 7, <<1, 2, 3>>},
  F = frame(term_to_binary(Body)),
  Bin = iolist_to_binary(nerlFrame:encode(F)),
  {ok, D, <<>>} = nerlFrame:decode(Bin),
  ?assertEqual(<<"batch">>, D#nerl_frame.action),
  ?assertEqual(<<"s1">>, D#nerl_frame.src),
  ?assertEqual([<<"c1">>], D#nerl_frame.dsts),
  ?assertEqual(42, D#nerl_frame.msg_id),
  ?assertEqual(?CLASS_DATA, D#nerl_frame.class),
  ?assertEqual(?FRAME_DEFAULT_TTL, D#nerl_frame.ttl),
  ?assert(nerlFrame:is_last(D)),
  ?assertNot(nerlFrame:is_chunk(D)),
  ?assertEqual(Body, binary_to_term(D#nerl_frame.payload)).

header_layout_test() ->
  F = nerlFrame:new(?CLASS_CONTROL, 16#01020304, <<"idle">>, <<"m">>, [a, bb], <<"xyz">>),
  <<"NRLF", 1, Flags, 0, 16, 1, 2, 3, 4, 0:32, 1:32, 3:32, HdrLen:16, 4, 1, 2:16, 0:16, Rest/binary>> =
    iolist_to_binary(nerlFrame:encode(F)),
  ?assertEqual(?FRAME_FLAG_BCAST bor ?FRAME_FLAG_LAST, Flags),
  ?assertEqual(32 + 4 + 1 + 2 + 3, HdrLen),
  ?assertEqual(<<"idle", "m", 1, "a", 2, "bb", "xyz">>, Rest).

coalesced_body_test() ->
  Frames = [nerlFrame:new(C, I, "a" ++ integer_to_list(I), src, [d1, d2], crypto:strong_rand_bytes(I * 10))
            || {C, I} <- [{0, 1}, {1, 2}, {2, 3}, {3, 4}]],
  Body = iolist_to_binary([nerlFrame:encode(F) || F <- Frames]),
  {ok, Decoded} = nerlFrame:decode_all(Body),
  ?assertEqual([F#nerl_frame.payload || F <- Frames], [D#nerl_frame.payload || D <- Decoded]),
  ?assertEqual([0, 1, 2, 3], [D#nerl_frame.class || D <- Decoded]).

chunk_layout_test_() ->
  [?_test(check_chunks(Total, Max)) || {Total, Max} <- [{10, 3}, {9, 3}, {1048577, 1048576}, {4194304 + 77, 1048576},
                                                        {5, 5}, {0, 4}, {1000, 1}]].

check_chunks(Total, Max) ->
  Payload = crypto:strong_rand_bytes(Total),
  Chunks = nerlFrame:chunk(frame(Payload), Max),
  ?assertEqual(nerlFrame:chunk_count(Total, Max), length(Chunks)),
  [?assert(byte_size(C#nerl_frame.payload) =< Max) || C <- Chunks],
  Wire = iolist_to_binary([nerlFrame:encode(C) || C <- Chunks]),
  {ok, Decoded} = nerlFrame:decode_all(Wire),
  ?assertEqual(Payload, iolist_to_binary([D#nerl_frame.payload || D <- Decoded])),
  Last = lists:last(Decoded),
  ?assert(nerlFrame:is_last(Last)),
  case length(Chunks) of
    1 -> ok;
    N ->
      ?assert(lists:all(fun nerlFrame:is_chunk/1, Decoded)),
      ?assertEqual(lists:seq(0, N - 1), [D#nerl_frame.chunk_idx || D <- Decoded]),
      ?assertNot(lists:any(fun nerlFrame:is_last/1, lists:droplast(Decoded)))
  end.

%% every proper prefix of a frame is rejected, never crashes
truncation_fuzz_test() ->
  F = nerlFrame:new(?CLASS_FL, 9, "worker_to_worker_msg", c1, [c2, c3], crypto:strong_rand_bytes(300)),
  Bin = iolist_to_binary(nerlFrame:encode(F)),
  lists:foreach(fun(N) ->
                    <<Prefix:N/binary, _/binary>> = Bin,
                    ?assertMatch({error, _}, nerlFrame:decode(Prefix))
                end, lists:seq(0, byte_size(Bin) - 1)),
  ?assertMatch({ok, _, <<>>}, nerlFrame:decode(Bin)).

%% random corruption of a coalesced body: decode returns a result or an error
corruption_fuzz_test() ->
  rand:seed(exsss, {1, 2, 3}),
  Body = iolist_to_binary([nerlFrame:encode(nerlFrame:new(I rem 4, I, "batch", s, [c], crypto:strong_rand_bytes(50)))
                           || I <- lists:seq(1, 5)]),
  lists:foreach(fun(_) ->
                    Pos = rand:uniform(byte_size(Body)) - 1,
                    <<A:Pos/binary, _:8, B/binary>> = Body,
                    Corrupt = <<A/binary, (rand:uniform(256) - 1):8, B/binary>>,
                    case nerlFrame:decode_all(Corrupt) of
                      {ok, Fs} -> ?assert(is_list(Fs));
                      {error, _Reason, Fs} -> ?assert(is_list(Fs))
                    end
                end, lists:seq(1, 2000)).

bad_input_test() ->
  ?assertEqual({error, bad_magic}, nerlFrame:decode(binary:copy(<<"X">>, 40))),
  ?assertMatch({error, {unsupported_version, 2}}, nerlFrame:decode(<<"NRLF", 2, 0:(27*8)>>)),
  Long = (frame(<<>>))#nerl_frame{dsts = [binary:copy(<<"a">>, 256)]},
  ?assertError({frame_name_too_long, dst, _}, nerlFrame:encode_header(Long)).

rewrite_header_test() ->
  F = frame(<<"payload">>),
  {ok, D, <<>>} = nerlFrame:decode(iolist_to_binary(nerlFrame:encode(F))),
  New = D#nerl_frame{dsts = [<<"c7">>, <<"c8">>], ttl = 3},
  {ok, D2, <<>>} = nerlFrame:decode(iolist_to_binary([nerlFrame:encode_header(New), D#nerl_frame.payload])),
  ?assertEqual([<<"c7">>, <<"c8">>], D2#nerl_frame.dsts),
  ?assertEqual(3, D2#nerl_frame.ttl),
  ?assert(D2#nerl_frame.flags band ?FRAME_FLAG_BCAST =/= 0),
  ?assertEqual(<<"payload">>, D2#nerl_frame.payload).

zlib_test() ->
  Payload = binary:copy(<<"abc">>, 10000),
  Z = nerlFrame:compress(frame(Payload)),
  ?assert(byte_size(Z#nerl_frame.payload) < byte_size(Payload)),
  [C0 | _] = Chunks = nerlFrame:chunk(Z, 100),
  Whole = iolist_to_binary([C#nerl_frame.payload || C <- Chunks]),
  ?assertEqual({ok, Payload}, nerlFrame:maybe_inflate(C0#nerl_frame.flags, Whole)).

%% a sender refuses to compress a payload that every receiver would refuse to
%% inflate (above ?FRAME_MAX_INFLATED_BYTES, lowered here)
zlib_sender_guard_test() ->
  F = frame(binary:copy(<<"abc">>, 1000)),
  ?assertEqual({error, {payload_too_large, 3000, 2999}}, nerlFrame:compress(F, 2999)),
  ?assertMatch(#nerl_frame{}, nerlFrame:compress(F, 3000)).

%% a ZLIB payload is remote input: its inflated size is bounded (zip bomb) and
%% a corrupt or truncated stream is an error, not an exception
zlib_bounded_test() ->
  Bomb = zlib:compress(binary:copy(<<0>>, 8 * 1024 * 1024)),
  ?assert(byte_size(Bomb) < 64 * 1024),
  ?assertEqual({error, {inflated_payload_too_large, 1024 * 1024}},
               nerlFrame:maybe_inflate(?FRAME_FLAG_ZLIB, Bomb, 1024 * 1024)),
  ?assertMatch({ok, <<0:64, _/binary>>}, nerlFrame:maybe_inflate(?FRAME_FLAG_ZLIB, Bomb, 16 * 1024 * 1024)),
  ?assertMatch({error, {bad_zlib, _}}, nerlFrame:maybe_inflate(?FRAME_FLAG_ZLIB, <<"not zlib">>)),
  ?assertMatch({error, {bad_zlib, _}}, nerlFrame:maybe_inflate(?FRAME_FLAG_ZLIB, binary:part(Bomb, 0, byte_size(Bomb) div 2))),
  ?assertEqual({ok, <<"plain">>}, nerlFrame:maybe_inflate(0, <<"plain">>)).

%% /nerlFrame: a ZLIB message that cannot be inflated (whole or reassembled
%% from chunks) is dropped and counted; the entity keeps receiving
zlib_bad_frames_are_dropped_test_() ->
  {setup,
   fun() -> logger:set_primary_config(level, emergency), nerlTransport:ensure_started() end,
   fun(_) -> nerlTransport:reset(), logger:set_primary_config(level, notice) end,
   fun() ->
       State = #{entity => c1, actions => #{<<"batch">> => {?MODULE, batch, self()}}},
       Bad = (frame(<<"not zlib at all">>))#nerl_frame{flags = ?FRAME_FLAG_LAST bor ?FRAME_FLAG_ZLIB},
       Good = nerlFrame:compress(frame(<<"inflated payload">>)),
       BadChunks = nerlFrame:chunk((frame(binary:copy(<<"x">>, 300)))#nerl_frame{msg_id = 43, flags = ?FRAME_FLAG_LAST bor ?FRAME_FLAG_ZLIB}, 100),
       Before = maps:get(?STAT_FRAMES_INFLATE_FAILED, nerlTransport:counters(), 0),
       ?assertEqual(ok, nerlFrameHandler:handle_body(iolist_to_binary([nerlFrame:encode(F) || F <- [Bad | BadChunks] ++ [Good]]), State)),
       receive {dispatched, batch, Payload} -> ?assertEqual(<<"inflated payload">>, Payload)
       after 3000 -> erlang:error(good_frame_not_dispatched)
       end,
       ?assertEqual(Before + 2, maps:get(?STAT_FRAMES_INFLATE_FAILED, nerlTransport:counters(), 0)),
       receive {dispatched, _, _} = Unexpected -> erlang:error({unexpected, Unexpected}) after 0 -> ok end
   end}.

%% action handler of zlib_bad_frames_are_dropped_test_
dispatch(Action, Payload, Pid) ->
  Pid ! {dispatched, Action, Payload},
  ok.

%% the legacy router bodies built from a frame payload equal what the legacy
%% sender encodes
legacy_splice_test_() ->
  Bodies = [{s1, c1, "w1", 3, <<0:8000>>}, [], "text", {json, #{<<"a">> => 1}}, 1.5, <<>>],
  [?_assertEqual(term_to_binary({c1, {"batch", B}}),
                 iolist_to_binary(nerlFrame:legacy_unicast_body(<<"c1">>, <<"batch">>, term_to_binary(B))))
   || B <- Bodies] ++
  [?_assertEqual(term_to_binary([c1, c2]), term_to_binary([c1, c2])),
   ?_assertEqual(binary_to_term(term_to_binary({[c1, c2], {"pass", {x, 1}}})),
                 binary_to_term(iolist_to_binary(nerlFrame:legacy_broadcast_body([<<"c1">>, c2], "pass",
                                                                                term_to_binary({x, 1}))))),
   ?_assertEqual({c1, {"", ok}}, binary_to_term(iolist_to_binary(nerlFrame:legacy_unicast_body(c1, "", term_to_binary(ok))))),
   ?_assertEqual({c1, {"a", big}}, binary_to_term(iolist_to_binary(
                                     nerlFrame:legacy_unicast_body(c1, "a", term_to_binary(big, [compressed])))))].

%% a compressed payload (remote input) is spliced without decoding it: no atom
%% of the payload is created and the destination need not be a known atom
legacy_splice_compressed_test() ->
  Name = <<"nerl_frame_tests_atom_never_created">>,
  Ext = <<119, (byte_size(Name)):8, Name/binary>>, % SMALL_ATOM_UTF8_EXT
  Compressed = <<131, 80, (byte_size(Ext)):32, (zlib:compress(Ext))/binary>>,
  Body = iolist_to_binary(nerlFrame:legacy_unicast_body(<<"nerl_frame_tests_unknown_dest">>, "a", Compressed)),
  ?assertError(badarg, binary_to_existing_atom(Name)),
  ?assertEqual(iolist_to_binary(nerlFrame:legacy_unicast_ext(<<"nerl_frame_tests_unknown_dest">>, "a", Ext)), Body),
  Bcast = iolist_to_binary(nerlFrame:legacy_broadcast_body([<<"c1">>, c2], "a", Compressed)),
  ?assertEqual(iolist_to_binary(nerlFrame:legacy_broadcast_ext([<<"c1">>, c2], "a", Ext)), Bcast),
  ?assertError(badarg, binary_to_existing_atom(Name)).

%% a payload that is not an external term (or a corrupt compressed one) is
%% refused with error {bad_frame_payload, _}, never a function_clause
legacy_splice_bad_payload_test_() ->
  Term = lists:duplicate(500, {s1, <<0:800>>}),
  <<131, 80, Size:32, Z/binary>> = term_to_binary(Term, [compressed]),
  [?_assertError({bad_frame_payload, _}, nerlFrame:legacy_unicast_body(c1, "a", P)) ||
     P <- [<<>>, <<1, 2, 3>>, <<131, 80, Size:32>>, <<131, 80, Size:32, Z:4/binary>>,
           <<131, 80, (Size - 1):32, Z/binary>>, <<131, 80, Size:32, 0:64>>]] ++
  [?_assertError({bad_frame_payload, _}, nerlFrame:legacy_broadcast_body([c1, c2], "a", <<7>>)),
   ?_assertEqual({c1, {"a", Term}}, binary_to_term(iolist_to_binary(
                                       nerlFrame:legacy_unicast_body(c1, "a", term_to_binary(Term, [compressed])))))].

%%% ------------------------------------------------------------------
%%% Legacy router bodies split without decoding the message body
%%% ------------------------------------------------------------------
router_body_bodies() ->
  [ok, [], 3.25, -7, 1 bsl 70, <<>>, <<1, 2, 3>>, binary:copy(<<9>>, 70000), "str", [1.0, 2.5, -3.0],
   {s1, c1, "w1", 7, <<1, 2, 3>>}, #{a => [1, 2], <<"k">> => {x}}, {nerlTensor, <<0:8000>>, float}].

%% split_legacy_router_body/1 + legacy_*_ext/3 give back exactly the bytes of
%% term_to_binary/1, and the body decodes to the original term
router_body_split_test_() ->
  [[?_assertMatch({ok, c1, "batch", _}, nerlFrame:split_legacy_router_body(term_to_binary({c1, {"batch", B}}))),
    ?_assertEqual(B, begin
                       {ok, _, _, Ext} = nerlFrame:split_legacy_router_body(term_to_binary({c1, {"batch", B}})),
                       binary_to_term(<<131, Ext/binary>>)
                     end),
    ?_assertEqual(term_to_binary({c1, {"batch", B}}),
                  begin
                    {ok, D, A, Ext} = nerlFrame:split_legacy_router_body(term_to_binary({c1, {"batch", B}})),
                    iolist_to_binary(nerlFrame:legacy_unicast_ext(D, A, Ext))
                  end),
    ?_assertEqual(term_to_binary({[c1, c2, s1], {"pass", B}}),
                  begin
                    {ok, Ds, A, Ext} = nerlFrame:split_legacy_router_body(term_to_binary({[c1, c2, s1], {"pass", B}})),
                    iolist_to_binary(nerlFrame:legacy_broadcast_ext(Ds, A, Ext))
                  end)]
   || B <- router_body_bodies()].

router_body_split_shapes_test_() ->
  Split = fun nerlFrame:split_legacy_router_body/1,
  [?_assertMatch({ok, [], "", <<119, 2, "ok">>}, Split(term_to_binary({[], {"", ok}}))),
   ?_assertMatch({ok, [c1], "a", _}, Split(term_to_binary({[c1], {"a", 1}}))),
   %% anything but the plain layout is left to binary_to_term
   ?_assertEqual(not_plain, Split(term_to_binary({c1, {"batch", lists:duplicate(1000, 0)}}, [compressed]))),
   ?_assertEqual(not_plain, Split(term_to_binary({c1, {batch, 1}}))),        % atom action
   ?_assertEqual(not_plain, Split(term_to_binary({c1, {<<"batch">>, 1}}))),  % binary action
   ?_assertEqual(not_plain, Split(term_to_binary({"c1", {"batch", 1}}))),    % string destination
   ?_assertEqual(not_plain, Split(term_to_binary({c1, {"batch", 1}, x}))),
   ?_assertEqual(not_plain, Split(term_to_binary({c1, "batch", 1}))),
   ?_assertEqual(not_plain, Split(<<131, 104, 2, 119, 20, "nerl_no_such_atom_xy", 104, 2, 106, 97, 1>>)),
   ?_assertEqual(not_plain, Split(<<131, 104, 2, 119, 2, "c1", 104, 2, 106>>)), % no body
   ?_assertEqual(not_plain, Split(<<131, 104, 2, 108, 0, 0, 0, 1, 119, 2, "c1", 119, 2, "c2", 104, 2, 106, 97, 1>>)), % improper list
   ?_assertEqual(not_plain, Split(<<1, 2, 3>>)),
   ?_assertEqual(not_plain, Split(<<>>))] ++
  %% truncated bodies never crash
  [?_assertMatch(R when R =:= not_plain orelse element(1, R) =:= ok, Split(binary:part(Bin, 0, N)))
   || Bin <- [term_to_binary({[c1, c2], {"pass", {1, 2}}})], N <- lists:seq(0, byte_size(Bin))].
