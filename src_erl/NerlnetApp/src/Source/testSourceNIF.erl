%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% Nerlnet - source NIF and nerlTensorNIF tests (run inside the BEAM).
%%%
%%% Run: tests/NerlnetSourceNifTest.sh   (or with NERLNET_BUILD_DIR set:
%%%      erl -noshell -pa <ebin> -eval "testSourceNIF:run_tests(), halt().")
%%%-------------------------------------------------------------------
-module(testSourceNIF).
-author("David Leon").

-export([run_tests/0]).

-define(TCP_TEST_PORT, 47321).
-define(NRLS_HEADER(DType, Flags, N, SS), <<"NRLS", 1:8, DType:8, Flags:16/little, N:32/little, SS:32/little>>).
-define(NRLS_FLOAT32, 0).
-define(NRLS_EOS, 1).

%% Returns ok when all tests pass, {failed, N} otherwise (and halts with code 1
%% when called from the test script through run_tests/0 + halt/1).
run_tests() ->
    io:format("sourceNIF library: ~s~n", [sourceNIF:nif_lib_path()]),
    Tests = [
        {csv_parse_float, fun test_csv_parse_float/0},
        {csv_parse_crlf_header_exponent, fun test_csv_crlf/0},
        {csv_parse_quantized_types, fun test_csv_quantized/0},
        {csv_parse_errors, fun test_csv_errors/0},
        {stream_camdummy, fun test_camdummy/0},
        {stream_push_frames, fun test_push/0},
        {stream_set_output_float16, fun test_set_output/0},
        {stream_tcp_driver, fun test_tcp/0},
        {stream_plugin_driver, fun test_plugin/0},
        {stream_bad_args, fun test_bad_args/0},
        {nerltensor_roundtrip_all_types, fun test_nerltensor_roundtrip/0},
        {nerltensor_convert_average, fun test_nerltensor_ops/0},
        {nerltensor_rejects_malformed, fun test_nerltensor_errors/0}
    ],
    Results = [run_one(Name, Fun) || {Name, Fun} <- Tests],
    Failed = length([F || F <- Results, F =/= ok]),
    io:format("~n~p tests, ~p failed~n", [length(Tests), Failed]),
    case Failed of
        0 -> ok;
        _ -> {failed, Failed}
    end.

run_one(Name, Fun) ->
    try Fun() of
        _ -> io:format("[ OK ] ~p~n", [Name]), ok
    catch
        Class:Reason:Stack ->
            io:format("[FAIL] ~p: ~p:~p~n    ~p~n", [Name, Class, Reason, hd(Stack)]),
            failed
    end.

assert(true, _What) -> ok;
assert(false, What) -> erlang:error({assertion_failed, What}).

%%% ------------------------------------------------------------------
%%% CSV
%%% ------------------------------------------------------------------
test_csv_parse_float() ->
    Csv = <<"1,2,3\n4,5,6\n7,8,9\n">>,
    {ok, Batches, SampleSize, NumSamples} = sourceNIF:parse_csv(Csv, 2, float),
    assert(SampleSize =:= 3 andalso NumSamples =:= 3, sizes),
    assert(length(Batches) =:= 2, two_batches),                % 2 + 1 (partial last batch)
    [{B1, float}, {B2, float}] = Batches,
    <<X:32/float-little, Y:32/float-little, Z:32/float-little, First:32/float-little, _/binary>> = B1,
    assert({X, Y, Z, First} =:= {2.0, 3.0, 1.0, 1.0}, header_and_data),
    <<1.0:32/float-little, 3.0:32/float-little, 1.0:32/float-little, _/binary>> = B2,
    %% Same result as the legacy Erlang path (nerlTensorNIF decode)
    {[2.0, 3.0, 1.0 | Data], erl_float} = nerlTensorNIF:decode_nif(B1, float),
    assert(Data =:= [1.0, 2.0, 3.0, 4.0, 5.0, 6.0], data_values).

test_csv_crlf() ->
    Csv = <<"f1,f2,label\r\n1.5,-2e-05,1\r\n+3, 4 ,0\r\n\r\n">>,
    {ok, [{Bin, double}], 3, 2} = sourceNIF:parse_csv(Csv, 10, double),
    {[2.0, 3.0, 1.0, 1.5, Small, 1.0, 3.0, 4.0, +0.0], erl_float} = nerlTensorNIF:decode_nif(Bin, double),
    assert(abs(Small + 2.0e-5) < 1.0e-12, exponent).

test_csv_quantized() ->
    Csv = <<"0.5,-1,2\n0.25,3,-4\n">>,
    {ok, [{H, float16}], 3, 2} = sourceNIF:parse_csv(Csv, 2, float16),
    <<2:32/little, 3:32/little, 1:32/little, _/binary>> = H,  % compact header: uint32 dims
    assert(byte_size(H) =:= 12 + 6 * 2, float16_size),
    {[2.0, 3.0, 1.0, 0.5, -1.0, 2.0, 0.25, 3.0, -4.0], erl_float} = nerlTensorNIF:decode_nif(H, float16),
    {ok, [{U, uint8}], 3, 2} = sourceNIF:parse_csv(Csv, 2, uint8),
    %% integer types round half to even (0.5 -> 0) and saturate (-1 -> 0 for uint8)
    {[2, 3, 1, 0, 0, 2, 0, 3, 0], erl_int} = nerlTensorNIF:decode_nif(U, uint8),
    {ok, [{I, int16}], 3, 2} = sourceNIF:parse_csv(Csv, 2, int16),
    {[2, 3, 1, 0, -1, 2, 0, 3, -4], erl_int} = nerlTensorNIF:decode_nif(I, int16).

test_csv_errors() ->
    {error, _} = sourceNIF:parse_csv(<<"1,2\n3\n">>, 2, float),      % ragged
    {error, _} = sourceNIF:parse_csv(<<"1,2\n3,x\n">>, 2, float),    % not a number
    {error, _} = sourceNIF:parse_csv(<<"">>, 2, float),              % empty
    {error, _} = sourceNIF:parse_csv(<<"1,2\n">>, 2, float128),      % bad type
    badarg_or_error(fun() -> sourceNIF:parse_csv(<<"1,2\n">>, 0, float) end).

%%% ------------------------------------------------------------------
%%% Streams
%%% ------------------------------------------------------------------
test_camdummy() ->
    {ok, Src} = sourceNIF:set_source_nif(camDummy, float, 4, "shape=1x8x8;rate_hz=0;count=10"),
    ok = sourceNIF:source_start_nif(Src),
    Batches = collect(Src, 50),
    Sizes = [sample_count(B, float) || B <- Batches],
    assert(Sizes =:= [4, 4, 2], {batch_sizes, Sizes}),
    #{sample_size := 64, shape := [1, 8, 8], end_of_stream := true} = sourceNIF:source_info_nif(Src),
    false = sourceNIF:source_more_batches_nif(Src),
    ok = sourceNIF:source_stop_nif(Src).

test_push() ->
    {ok, Src} = sourceNIF:set_source_nif(sensor, float, 2, "sample_size=3"),
    ok = sourceNIF:source_start_nif(Src),
    {ok, 3} = sourceNIF:source_push_nif(Src, nrls_frame([1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0], 3)),
    {ok, 0} = sourceNIF:source_push_nif(Src, nrls_frame([1.0, 2.0, 3.0, 4.0], 4)),  % wrong sample size: rejected
    {ok, [{B, float}], more} = sourceNIF:source_get_batches_nif(Src, 4, 200),
    {[2.0, 3.0, 1.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0], erl_float} = nerlTensorNIF:decode_nif(B, float),
    {ok, 0} = sourceNIF:source_push_nif(Src, ?NRLS_HEADER(?NRLS_FLOAT32, ?NRLS_EOS, 0, 3)),
    {ok, [{Last, float}], eos} = sourceNIF:source_get_batches_nif(Src, 4, 200),
    1 = sample_count({Last, float}, float),
    #{frames_rejected := 1, samples_received := 3} = sourceNIF:source_info_nif(Src),
    {error, _} = sourceNIF:source_push_nif(Src, <<"garbage that is not a frame">>).

test_set_output() ->
    %% sensor produces FP32, the phase transmits FP16 (quantized run)
    {ok, Src} = sourceNIF:set_source_nif("2", float, 2, "driver=push;shape=2"),
    ok = sourceNIF:source_start_nif(Src),
    ok = sourceNIF:source_set_output_nif(Src, float16, 3),
    {ok, 3} = sourceNIF:source_push_nif(Src, nrls_frame([0.5, 1.5, 2.5, 3.5, -1.0, 1000.0], 2)),
    {ok, [{B, float16}], more} = sourceNIF:source_get_batches_nif(Src, 1, 200),
    assert(byte_size(B) =:= 12 + 6 * 2, half_payload),
    {[3.0, 2.0, 1.0, 0.5, 1.5, 2.5, 3.5, -1.0, 1000.0], erl_float} = nerlTensorNIF:decode_nif(B, float16).

test_tcp() ->
    Args = "driver=tcp;bind=127.0.0.1;port=" ++ integer_to_list(?TCP_TEST_PORT) ++ ";shape=2",
    {ok, Src} = sourceNIF:set_source_nif(sensor, float, 4, Args),
    ok = sourceNIF:source_start_nif(Src),
    {ok, Sock} = connect_retry(?TCP_TEST_PORT, 50),
    Samples = lists:append([[float(I), float(-I)] || I <- lists:seq(1, 8)]),
    ok = gen_tcp:send(Sock, nrls_frame(Samples, 2)),
    Batches = collect_n(Src, 2, 50),
    assert([sample_count(B, float) || B <- Batches] =:= [4, 4], tcp_batches),
    ok = gen_tcp:close(Sock),
    ok = sourceNIF:source_stop_nif(Src).

test_plugin() ->
    Plugin = filename:join(filename:dirname(sourceNIF:nif_lib_path()), "libnerl_sensor_example.so"),
    case filelib:is_file(Plugin) of
        false -> io:format("      (skipped: ~s not built)~n", [Plugin]);
        true ->
            {ok, Src} = sourceNIF:set_source_nif(sensor, double, 5,
                                                 "driver=plugin;path=" ++ Plugin ++ ";joints=3;count=12"),
            #{sample_size := 6} = sourceNIF:source_info_nif(Src),
            ok = sourceNIF:source_start_nif(Src),
            Sizes = [sample_count(B, double) || B <- collect(Src, 50)],
            assert(Sizes =:= [5, 5, 2], {plugin_batches, Sizes})
    end.

test_bad_args() ->
    {error, _} = sourceNIF:set_source_nif(sensor, float, 4, "driver=warp_drive"),
    {error, _} = sourceNIF:set_source_nif(sensor, float, 4, "driver=tcp"),           % missing shape
    {error, _} = sourceNIF:set_source_nif(sensor, float, 4, "driver=csv;file=/no/such.csv"),
    {error, _} = sourceNIF:set_source_nif(sensor, quarterfloat, 4, "shape=2"),
    badarg_or_error(fun() -> sourceNIF:source_get_batches_nif(not_a_ref, 1, 10) end),
    badarg_or_error(fun() -> sourceNIF:set_source_nif(sensor, float, -1, "shape=2") end).

%%% ------------------------------------------------------------------
%%% nerlTensorNIF
%%% ------------------------------------------------------------------
test_nerltensor_roundtrip() ->
    List = [2.0, 3.0, 1.0, 1.0, -2.0, 3.0, 4.0, 5.0, 100.0],
    lists:foreach(
      fun(Type) ->
          {Bin, Type} = nerlTensorNIF:encode_nif(List, Type),
          {2, 3, 1} = nerlTensorNIF:dims_nif(Bin, Type),
          {[_, _, _ | Values], _ListType} = nerlTensorNIF:decode_nif(Bin, Type),
          Expected = case Type of uint8 -> [1, 0, 3, 4, 5, 100]; _ -> [1, -2, 3, 4, 5, 100] end,
          assert([round(V) || V <- Values] =:= Expected, {roundtrip, Type})
      end, nerlTensorNIF:types_nif()).

test_nerltensor_ops() ->
    {A, float} = nerlTensorNIF:encode_nif([1.0, 4.0, 1.0, 0.1, 0.2, 0.3, 0.4], float),
    {B, float} = nerlTensorNIF:encode_nif([1.0, 4.0, 1.0, 0.3, 0.4, 0.5, 0.6], float),
    {H, float16} = nerlTensorNIF:quantize({A, float}, float16),
    assert(byte_size(H) < byte_size(A), smaller),
    {Back, float} = nerlTensorNIF:dequantize({H, float16}, float),
    {[_, _, _ | BackValues], erl_float} = nerlTensorNIF:decode_nif(Back, float),
    assert(lists:all(fun({X, Y}) -> abs(X - Y) < 1.0e-3 end, lists:zip(BackValues, [0.1, 0.2, 0.3, 0.4])), fp16),
    {Avg, float} = nerlTensorNIF:average([{A, float}, {B, float}, {A, float}, {B, float}, {A, float}]),
    {[_, _, _ | AvgValues], erl_float} = nerlTensorNIF:decode_nif(Avg, float),
    Expected = [(3 * 0.1 + 2 * 0.3) / 5, (3 * 0.2 + 2 * 0.4) / 5, (3 * 0.3 + 2 * 0.5) / 5, (3 * 0.4 + 2 * 0.6) / 5],
    assert(lists:all(fun({X, Y}) -> abs(X - Y) < 1.0e-6 end, lists:zip(AvgValues, Expected)), odd_length_average).

test_nerltensor_errors() ->
    {A, float} = nerlTensorNIF:encode_nif([1.0, 2.0, 1.0, 1.0, 2.0], float),
    {C, float} = nerlTensorNIF:encode_nif([2.0, 1.0, 1.0, 1.0, 2.0], float),
    raises(fun() -> nerlTensorNIF:decode_nif(binary:part(A, 0, byte_size(A) - 1), float) end), % truncated
    raises(fun() -> nerlTensorNIF:decode_nif(A, double) end),                                   % wrong type
    raises(fun() -> nerlTensorNIF:sum_nif(A, C, float) end),                                    % dims mismatch
    badarg_or_error(fun() -> nerlTensorNIF:encode_nif([0.0, 1.0, 1.0], float) end).             % zero dim

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
nrls_frame(Values, SampleSize) ->
    N = length(Values) div SampleSize,
    Payload = << <<V:32/float-little>> || V <- Values >>,
    <<(?NRLS_HEADER(?NRLS_FLOAT32, 0, N, SampleSize))/binary, Payload/binary>>.

sample_count({Bin, Type}, Type) ->
    {X, _Y, _Z} = nerlTensorNIF:dims_nif(Bin, Type),
    X.

%% All batches until end of stream (bounded number of fetches).
collect(_Src, 0) -> [];
collect(Src, Tries) ->
    case sourceNIF:source_get_batches_nif(Src, 8, 500) of
        {ok, Batches, eos} -> Batches;
        {ok, Batches, more} -> Batches ++ collect(Src, Tries - 1)
    end.

%% At least N batches (live streams never reach end of stream).
collect_n(_Src, N, _Tries) when N =< 0 -> [];
collect_n(_Src, _N, 0) -> [];
collect_n(Src, N, Tries) ->
    {ok, Batches, _} = sourceNIF:source_get_batches_nif(Src, N, 200),
    Batches ++ collect_n(Src, N - length(Batches), Tries - 1).

connect_retry(_Port, 0) -> {error, timeout};
connect_retry(Port, Tries) ->
    case gen_tcp:connect({127, 0, 0, 1}, Port, [binary, {active, false}]) of
        {ok, Sock} -> {ok, Sock};
        {error, _} -> timer:sleep(20), connect_retry(Port, Tries - 1)
    end.

badarg_or_error(Fun) ->
    case catch Fun() of
        {error, _} -> ok;
        {'EXIT', {badarg, _}} -> ok;
        Other -> erlang:error({expected_badarg_or_error, Other})
    end.

raises(Fun) ->
    case catch Fun() of
        {'EXIT', _} -> ok;
        Other -> erlang:error({expected_exception, Other})
    end.
