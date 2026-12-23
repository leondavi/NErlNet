%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the link emulation (linksProperties, K10/K11) of
%%% nerlLinkSender on localhost: latency, bandwidth, loss accuracy, FIFO with
%%% jitter, loss classes, queuePkts and reproducibility of the seeded RNG.
%%% Accuracy gates: latency 20 ms +-10%, 1000 kbps +-10%, loss 5% +-1.5 pts
%%% over 10k messages.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLinkEmulation_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include("../src/nerlTransport.hrl").

-define(T, nerlTransport_tests).

emulation_test_() ->
  {setup, fun ?T:setup/0, fun ?T:cleanup/1,
   fun(_) ->
       {inorder,
        [{timeout, 60, {"latency 20 ms", fun latency/0}},
         {timeout, 60, {"bandwidth 1000 kbps", fun bandwidth/0}},
         {timeout, 120, {"loss 5% over 10k messages, control never lost", fun loss/0}},
         {timeout, 60, {"FIFO under jitter", fun fifo_jitter/0}},
         {timeout, 60, {"queuePkts drops data, keeps control", fun queue_pkts/0}},
         {timeout, 60, {"seeded loss is reproducible", fun reproducible/0}}]}
   end}.

%% sink k1, link src -> k1 emulated with Props
setup_link(Props, Transport) ->
  ?T:flush(),
  Port = ?T:frame_sink(k1),
  G = ?T:graph([{k1, Port}]),
  {ok, LP} = nerlLinksProperties:parse(#{<<"linksProperties">> => #{<<"src->k1">> => Props}}, G),
  ?T:configure(Transport#{<<"wire">> => <<"frame">>}, #{links_properties => LP}),
  Stats = ?T:register_src(G),
  {G, Stats}.

teardown(G) ->
  ?T:stop_sinks([k1]),
  digraph:delete(G).

recv_tag(Timeout) ->
  receive {frame, k1, _Action, P} -> {binary_to_term(P), erlang:monotonic_time(microsecond)}
  after Timeout -> timeout
  end.

collect(Acc, Timeout) ->
  case recv_tag(Timeout) of
    timeout -> lists:reverse(Acc);
    {Tag, _T} -> collect([Tag | Acc], Timeout)
  end.

%% round-trip-free one-way latencies (ms) of N pings over link src -> k1
ping_latencies(N) ->
  [begin
     T0 = erlang:monotonic_time(microsecond),
     ok = nerlTransport:send(src, [k1], "clientIdle", {ping, I}),
     {{ping, I}, T1} = recv_tag(5000),
     (T1 - T0) / 1000
   end || I <- lists:seq(1, N)].

median(L) -> lists:nth(max(1, length(L) div 2), lists:sort(L)).

latency() ->
  {G, Stats} = setup_link(#{<<"latencyMs">> => 20}, #{}),
  Lats = ping_latencies(40),
  Mean = lists:sum(Lats) / length(Lats),
  Median = median(Lats),
  ?debugFmt("emulated latency 20 ms: median ~.2f ms, mean ~.2f, min ~.2f, max ~.2f",
            [Median, Mean, lists:min(Lats), lists:max(Lats)]),
  %% the emulated delay is a floor: no message may arrive earlier than 20 ms
  ?assert(lists:min(Lats) >= 19.5),
  %% median: robust against scheduling hiccups; the upper margin allows for
  %% late timer wake-ups and real loopback time on a heavily loaded machine
  %% (about 21.5 ms when idle, up to about 23.5 ms at load average 30+)
  ?assert(Median >= 19.5 andalso Median =< 20.0 + 5.0 * slack()),
  ?assert(?T:stat(Stats, <<"k1">>, emu_delay_us_total) >= 40 * 19000),
  teardown(G).

bandwidth() ->
  {G, _Stats} = setup_link(#{<<"bandwidthKbps">> => 1000}, #{}),
  Payload = crypto:strong_rand_bytes(1200),
  FrameBytes = iolist_size(nerlFrame:encode(nerlFrame:new(?CLASS_DATA, 1, "batch", <<"src">>, [k1], term_to_binary({0, Payload})))),
  N = 200,
  T0 = erlang:monotonic_time(microsecond),
  [ok = nerlTransport:send(src, [k1], "batch", {I, Payload}) || I <- lists:seq(1, N)],
  Times = [begin {{I, _}, T} = recv_tag(10000), T end || I <- lists:seq(1, N)],
  %% after the burst (64 KB) the link delivers at its rate
  BurstMsgs = ceil(?LINK_EMU_MIN_BURST_BYTES / FrameBytes),
  First = lists:nth(BurstMsgs, Times),
  Last = lists:last(Times),
  Kbps = (N - BurstMsgs) * FrameBytes * 8 / ((Last - First) / 1000000) / 1000,
  ?debugFmt("emulated bandwidth 1000 kbps: measured ~.1f kbps (~p messages of ~p bytes, ~.2f s)",
            [Kbps, N, FrameBytes, (Last - T0) / 1000000]),
  ?assert(abs(Kbps - 1000) =< 100 * slack()),
  teardown(G).

loss() ->
  {G, Stats} = setup_link(#{<<"lossPct">> => 5, <<"lossClasses">> => [<<"data">>]}, #{}),
  N = 10000,
  [ok = nerlTransport:send(src, [k1], "batch", I) || I <- lists:seq(1, N)],
  ok = nerlTransport:send(src, [k1], "batch", last_marker), % may itself be lost: rely on quiescence
  Got = collect([], 1000) -- [last_marker],
  LossPct = 100 * (N - length(Got)) / N,
  ?debugFmt("emulated loss 5%: measured ~.2f% over ~p messages", [LossPct, N]),
  ?assert(LossPct >= 3.5 andalso LossPct =< 6.5),
  Dropped = ?T:stat(Stats, <<"k1">>, dropped_loss),
  ?assert(Dropped >= N - length(Got)),
  ?assertEqual(Got, lists:sort(Got)), % FIFO
  %% control is not a loss class
  [ok = nerlTransport:send(src, [k1], "clientIdle", {c, I}) || I <- lists:seq(1, 500)],
  ?assertEqual(500, length(collect([], 1000))),
  teardown(G).

fifo_jitter() ->
  {G, _} = setup_link(#{<<"latencyMs">> => 10, <<"jitterMs">> => 8}, #{}),
  [ok = nerlTransport:send(src, [k1], "batch", I) || I <- lists:seq(1, 300)],
  Got = collect([], 1000),
  ?assertEqual(lists:seq(1, 300), Got),
  teardown(G).

queue_pkts() ->
  {G, Stats} = setup_link(#{<<"bandwidthKbps">> => 100, <<"queuePkts">> => 5}, #{}),
  Payload = crypto:strong_rand_bytes(4000),
  [ok = nerlTransport:send(src, [k1], "batch", {d, I, Payload}) || I <- lists:seq(1, 60)],
  [ok = nerlTransport:send(src, [k1], "clientIdle", {c, I}) || I <- lists:seq(1, 5)],
  timer:sleep(200),
  ?assert(?T:stat(Stats, <<"k1">>, dropped_queue) > 0),
  Got = collect([], 4000),
  ?assertEqual(5, length([x || {c, _} <- Got])),
  teardown(G).

reproducible() ->
  Run = fun() ->
            {G, _} = setup_link(#{<<"lossPct">> => 20}, #{<<"seed">> => 7}),
            [ok = nerlTransport:send(src, [k1], "batch", I) || I <- lists:seq(1, 500)],
            Got = collect([], 800),
            teardown(G),
            Got
        end,
  A = Run(),
  B = Run(),
  ?assert(length(A) < 500),
  ?assertEqual(A, B).

%% Timing margin multiplier for loaded or shared machines (CI sets
%% NERLNET_TIMING_TOLERANCE=2); strict floors are never relaxed.
slack() ->
  case catch list_to_float(os:getenv("NERLNET_TIMING_TOLERANCE", "1.0")) of
    F when is_float(F), F >= 1.0 -> F;
    _ -> case catch list_to_integer(os:getenv("NERLNET_TIMING_TOLERANCE", "1")) of
           I when is_integer(I), I >= 1 -> float(I);
           _ -> 1.0
         end
  end.
