%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlFrameReassembler with chunks that disagree on
%%% the layout of their message (remote input): the reassembler answers an
%%% error and never crashes the process that adds the chunk (the frame
%%% deliverer of an entity, or a link sender converting to legacy).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFrameReassembler_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

reassembler_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   [fun chunk_count_mismatch_is_an_error/0,
    fun chunk_count_mismatch_keeps_the_message/0,
    fun consistent_chunks_complete/0]}.

setup() ->
  case whereis(nerlFrameReassembler) of
    undefined ->
      {ok, Pid} = gen_server:start({local, nerlFrameReassembler}, nerlFrameReassembler, #{}, []),
      {started, Pid};
    Pid -> {running, Pid}
  end.

cleanup({started, Pid}) -> gen_server:stop(Pid);
cleanup({running, _}) -> ok.

chunk(Idx, Cnt, Payload) ->
  #nerl_frame{flags = ?FRAME_FLAG_CHUNK, class = ?CLASS_DATA, ttl = ?FRAME_DEFAULT_TTL, msg_id = 1,
              chunk_idx = Idx, chunk_cnt = Cnt, total_len = Cnt * byte_size(Payload),
              action = <<"batch">>, src = <<"s1">>, dsts = [<<"c1">>], payload = Payload}.

%% chunk 5 of 10, then a chunk claiming the message has 2 chunks: the second
%% chunk "completes" a message whose chunk 1 was never received
chunk_count_mismatch_is_an_error() ->
  Key = {c1, <<"s1">>, mismatch_a},
  ?assertEqual(incomplete, nerlFrameReassembler:add(Key, chunk(5, 10, <<"x">>))),
  Result = (catch nerlFrameReassembler:add(Key, chunk(0, 2, <<"y">>))),
  ?assertMatch({error, {chunk_count_mismatch, _, _}}, Result).

%% the chunks of the first layout still complete their message
chunk_count_mismatch_keeps_the_message() ->
  Key = {c1, <<"s1">>, mismatch_b},
  ?assertEqual(incomplete, nerlFrameReassembler:add(Key, chunk(1, 2, <<"b">>))),
  ?assertMatch({error, {chunk_count_mismatch, _, _}}, catch nerlFrameReassembler:add(Key, chunk(2, 3, <<"z">>))),
  ?assertEqual({complete, <<"ab">>}, nerlFrameReassembler:add(Key, chunk(0, 2, <<"a">>))),
  ?assertNot(lists:member(Key, nerlFrameReassembler:pending())).

consistent_chunks_complete() ->
  Key = {c1, <<"s1">>, ok_c},
  ?assertEqual(incomplete, nerlFrameReassembler:add(Key, chunk(2, 3, <<"3">>))),
  ?assertEqual(incomplete, nerlFrameReassembler:add(Key, chunk(0, 3, <<"1">>))),
  ?assertEqual(incomplete, nerlFrameReassembler:add(Key, chunk(0, 3, <<"1">>))), % duplicate
  ?assertEqual({complete, <<"123">>}, nerlFrameReassembler:add(Key, chunk(1, 3, <<"2">>))).
