#!/usr/bin/env escript
%% -*- erlang -*-
%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Nerlnet transport benchmark harness.
%%%
%%% Runs inside one BEAM on localhost:
%%%   bench sender(s) --http--> router r1 --http--> sinks s1..s8
%%%
%%% The router is the REAL Nerlnet router (routerGenserver + routingHandler
%%% cowboy listener) loaded from a compiled nerlnetApp (--rebar-base), and the
%%% sender uses the real nerl_tools:http_router_request/5. Sinks are cowboy
%%% listeners (the same listener defaults Nerlnet entities use) that decode the
%%% final-hop body like an entity handler and report to a collector process.
%%%
%%% Scenario code never talks HTTP directly: it calls the send function of the
%%% transport adapter chosen with --transport legacy|frame: "legacy" (router
%%% requests /unicast, /broadcast) and "frame" (the NerlFrame transport, see
%%% tests/bench/README.md, section "Frame transport adapter").
%%%
%%% S5 (router policies) runs last, on its own topology: a diamond of real
%%% routers x1 -> {x2, x3} -> s1..s4 with the routing tables of nerlRouting
%%% (--routing 0: shortest path, 1: ECMP on every router).
%%%
%%% Output: JSON report on stdout, human table on stderr.
%%% Run with --help for options.
%%% @end
%%%-------------------------------------------------------------------
-mode(compile).

%% cowboy handler callbacks of the bench sink (K7-style dispatch/3 too, so a
%% frame adapter can route NerlFrame payloads into the same sink logic)
-export([init/2, dispatch/3]).

-define(SCHEMA, <<"nerlnet-transport-bench/1">>).
-define(HOST, "127.0.0.1").
-define(DEVICE, "benchDevice").
-define(ROUTER, r1).
-define(ROUTER_LISTENER, nerlBenchRouter).
-define(NUM_SINKS, 8).
-define(KIB, 1024).
-define(MIB, 1048576).
-define(SAMPLE_INTERVAL_MS, 5).
-define(SCENARIO_TIMEOUT_MS, 120000).
-define(BENCH_TAG, nerlBench).

%% metrics compared against a baseline: {Key, Direction}
-define(COMPARE_METRICS, [{<<"msgs_per_s">>, higher},
                          {<<"mb_per_s">>, higher},
                          {<<"lat_p50_ms">>, lower},
                          {<<"lat_p99_ms">>, lower},
                          {<<"send_call_p99_ms">>, lower},
                          {<<"router_reductions_per_msg">>, lower},
                          {<<"vm_reductions_per_delivery">>, lower},
                          {<<"peak_mem_delta_mb">>, lower},
                          {<<"router_peak_queue_len">>, lower},
                          {<<"ctrl_p50_ms">>, lower},
                          {<<"ctrl_p99_ms">>, lower}]).

%%%===================================================================
%%% Entry point
%%%===================================================================

main(Args) ->
  StartUs = now_us(),
  Opts = parse_args(Args, default_opts()),
  case maps:get(help, Opts) of
    true -> usage(), halt(0);
    false -> ok
  end,
  check_compare_opts(Opts),   % fail before a 25 s run, not after it
  setup_logger(maps:get(verbose, Opts)),
  Schedulers = set_schedulers(maps:get(schedulers, Opts)),
  RebarBase = setup_code_paths(maps:get(rebar_base, Opts)),
  {ok, _} = application:ensure_all_started([inets, cowboy]),
  Adapter = adapter(maps:get(transport, Opts)),
  Collector = spawn_link(fun() -> collector_loop(#{}, []) end),
  Sinks = start_sinks(Adapter, Collector),
  Ctx0 = (maps:get(setup, Adapter))(#{host => ?HOST, sinks => Sinks}),
  Ctx = Ctx0#{collector => Collector, sinks => Sinks, adapter => Adapter, flood => maps:get(flood, Opts)},
  Mode = case maps:get(quick, Opts) of true -> quick; false -> normal end,
  info("nerl_transport_bench: transport=~s mode=~s schedulers=~p rebar_base=~s~n",
       [maps:get(name, Adapter), Mode, Schedulers, RebarBase]),
  LoadStart = load_avg(),
  warn_if_loaded(LoadStart),
  warmup(Ctx),
  Scenarios = select_scenarios(scenarios(Mode), maps:get(only, Opts)),
  %% default repeats: quick 1; normal 3, and 5 for the short, noisier bulk scenarios
  RepeatOf = fun(Sc) -> case {maps:get(repeat, Opts), Mode} of
                          {undefined, quick} -> 1;
                          {undefined, normal} -> maps:get(repeat, Sc, 3);
                          {R, _} -> R
                        end end,
  {Diamond, Single} = lists:partition(fun(#{kind := K}) -> K =:= diamond end, Scenarios),
  Results0 = [{maps:get(id, Sc), run_repeated(Sc, Ctx, RepeatOf(Sc))} || Sc <- Single],
  (maps:get(teardown, Adapter))(Ctx),
  %% S5 last: it reconfigures the transport with its own topology and routing tables
  Results = Results0 ++ [{maps:get(id, Sc), run_diamond(Sc, Ctx, maps:get(routing, Opts), RepeatOf(Sc))} || Sc <- Diamond],
  stop_sinks(Sinks),
  TotalS = (now_us() - StartUs) / 1.0e6,
  Report0 = #{<<"schema">> => ?SCHEMA,
              <<"transport">> => maps:get(name, Adapter),
              <<"transport_notes">> => maps:get(notes, Adapter),
              <<"mode">> => atom_to_binary(Mode),
              <<"flood">> => maps:get(flood, Opts),
              <<"routing_policy">> => maps:get(routing, Opts),
              <<"repeat">> => maps:from_list([{maps:get(id, Sc), RepeatOf(Sc)} || Sc <- Scenarios]),
              <<"created_utc">> => utc_now(),
              <<"note">> => maps:get(note, Opts),
              <<"machine">> => (machine_info())#{<<"load_avg_1m_start">> => LoadStart,
                                                 <<"load_avg_1m_end">> => load_avg()},
              <<"code">> => code_info(),
              <<"scenario_definitions">> => maps:from_list([{maps:get(id, Sc), scenario_definition(Sc)} || Sc <- Scenarios]),
              <<"scenarios">> => maps:from_list(Results),
              <<"total_runtime_s">> => round3(TotalS)},
  print_table(Report0),
  {Report1, CompareOk} = maybe_compare(Report0, Opts),
  Json = jsx:prettify(jsx:encode(Report1)),
  io:put_chars([Json, $\n]),
  case maps:get(out, Opts) of
    undefined -> ok;
    OutFile -> ok = file:write_file(OutFile, [Json, $\n]), info("report written to ~s~n", [OutFile])
  end,
  info("total runtime: ~.1f s~n", [TotalS]),
  Complete = all_delivered(Results),
  halt(case CompareOk andalso Complete of true -> 0; false -> 1 end).

check_compare_opts(#{gate := G, baseline := undefined}) when G =/= undefined ->
  fail("--gate needs --baseline FILE", []);
check_compare_opts(#{baseline := undefined}) -> ok;
check_compare_opts(#{baseline := File}) ->
  case filelib:is_regular(File) of
    true -> ok;
    false -> fail("baseline file ~s not found", [File])
  end.

%% a run with lost messages or timeouts is not a valid measurement
all_delivered(Results) ->
  Bad = [Id || {Id, M} <- Results, maps:get(<<"incomplete">>, M) =:= true],
  case Bad of
    [] -> true;
    _ -> info("ERROR: incomplete delivery in ~p (see deliveries / send_errors / timed_out)~n", [Bad]), false
  end.

%%%===================================================================
%%% Command line
%%%===================================================================

default_opts() ->
  #{transport => legacy, rebar_base => undefined, quick => false, baseline => undefined,
    gate => undefined, repeat => undefined, schedulers => 4, note => <<>>, flood => false, out => undefined, only => all, verbose => false, help => false,
    routing => 0}.

parse_args([], Opts) -> Opts;
parse_args(["--transport", T | Rest], Opts) -> parse_args(Rest, Opts#{transport => list_to_atom(T)});
parse_args(["--rebar-base", D | Rest], Opts) -> parse_args(Rest, Opts#{rebar_base => D});
parse_args(["--quick" | Rest], Opts) -> parse_args(Rest, Opts#{quick => true});
parse_args(["--baseline", F | Rest], Opts) -> parse_args(Rest, Opts#{baseline => F});
parse_args(["--gate", G | Rest], Opts) -> parse_args(Rest, Opts#{gate => list_to_atom(G)});
parse_args(["--repeat", N | Rest], Opts) -> parse_args(Rest, Opts#{repeat => max(1, list_to_integer(N))});
parse_args(["--schedulers", N | Rest], Opts) -> parse_args(Rest, Opts#{schedulers => list_to_integer(N)});
parse_args(["--note", T | Rest], Opts) -> parse_args(Rest, Opts#{note => unicode:characters_to_binary(T)});
parse_args(["--out", F | Rest], Opts) -> parse_args(Rest, Opts#{out => F});
parse_args(["--only", L | Rest], Opts) ->
  Ids = [list_to_binary(string:uppercase(string:trim(S))) || S <- string:split(L, ",", all)],
  parse_args(Rest, Opts#{only => Ids});
parse_args(["--flood" | Rest], Opts) -> parse_args(Rest, Opts#{flood => true});
parse_args(["--routing", P | Rest], Opts) ->
  case P of
    "0" -> parse_args(Rest, Opts#{routing => 0});
    "1" -> parse_args(Rest, Opts#{routing => 1});
    _ -> fail("--routing takes 0 (shortest path) or 1 (ECMP), got ~s", [P])
  end;
parse_args(["--verbose" | Rest], Opts) -> parse_args(Rest, Opts#{verbose => true});
parse_args(["--help" | Rest], Opts) -> parse_args(Rest, Opts#{help => true});
parse_args(["-h" | Rest], Opts) -> parse_args(Rest, Opts#{help => true});
parse_args([Unknown | _], _Opts) ->
  fail("unknown argument ~s (see --help)", [Unknown]).

usage() ->
  io:format(standard_error,
    "usage: nerl_transport_bench.escript [options]~n"
    "  --transport legacy|frame  transport adapter under test (default legacy)~n"
    "  --rebar-base DIR          rebar3 base dir holding default/lib/*/ebin~n"
    "                            (default $REBAR_BASE_DIR, else ~s)~n"
    "  --quick                   short CI run (about 10x fewer messages)~n"
    "  --only S1,S3              run a subset of scenarios~n"
    "  --repeat N                run each scenario N times, report medians~n"
    "                            (default 3, S2/S3 5; 1 with --quick)~n"
    "  --baseline FILE           compare with a previous JSON report, print ratios~n"
    "  --gate wp6                with --baseline: exit 1 unless the WP6 thresholds hold~n"
    "  --schedulers N            schedulers online (default 4, 0 = all); a fixed~n"
    "                            budget keeps results comparable between machines~n"
    "  --out FILE                also write the JSON report to FILE~n"
    "  --note TEXT               free text stored in the report (machine state etc.)~n"
    "  --flood                   no in-flight window: senders run ahead of the router~n"
    "                            (shows unbounded router queues; results are bistable)~n"
    "  --routing 0|1             router policy of the S5 diamond (0 shortest path, 1 ECMP)~n"
    "  --verbose                 show Nerlnet logs~n", [default_rebar_base()]).

setup_logger(Verbose) ->
  %% keep stdout clean for JSON: all logs go to stderr
  _ = logger:remove_handler(default),
  Level = case Verbose of true -> all; false -> warning end,
  ok = logger:add_handler(default, logger_std_h, #{config => #{type => standard_error}, level => Level}).

%% Fewer schedulers than cores makes the run far less sensitive to other load
%% and to heterogeneous cores (e.g. Apple performance/efficiency cores), and
%% models an edge device budget. Lowered at runtime, so no emulator flags needed.
set_schedulers(0) -> erlang:system_info(schedulers_online);
set_schedulers(N) ->
  Online = min(N, erlang:system_info(schedulers)),
  _ = erlang:system_flag(schedulers_online, Online),
  _ = erlang:system_flag(dirty_cpu_schedulers_online, min(Online, erlang:system_info(dirty_cpu_schedulers))),
  Online.

%% <repo>/build/rebar, the build dir of nerlnet build, from this script's
%% location (<repo>/tests/bench/)
default_rebar_base() ->
  Script = filename:absname(escript:script_name()),
  Repo = filename:dirname(filename:dirname(filename:dirname(Script))),
  filename:join([Repo, "build", "rebar"]).

setup_code_paths(Opt) ->
  Base = case Opt of
           undefined -> case os:getenv("REBAR_BASE_DIR") of
                          false -> default_rebar_base();
                          "" -> default_rebar_base();
                          Env -> Env
                        end;
           Dir -> Dir
         end,
  Ebins = filelib:wildcard(filename:join([Base, "default", "lib", "*", "ebin"])),
  ok = code:add_pathsa(Ebins),
  [case code:ensure_loaded(M) of
     {module, M} -> ok;
     _ -> fail("module ~p not found under ~s/default/lib; compile first:~n"
               "  cd src_erl/NerlnetApp && REBAR_BASE_DIR=~s rebar3 compile", [M, Base, Base])
   end || M <- [routerGenserver, routingHandler, nerl_tools, stats, cowboy, jsx]],
  Base.

%%%===================================================================
%%% Scenarios
%%%===================================================================

%% count/size per mode; S3 reuses the S2 bulk workload plus a control stream
scenarios(Mode) ->
  {N1, N2, N3, N4} = case Mode of normal -> {20000, 200, 600, 2500}; quick -> {2000, 20, 60, 250} end,
  N5 = N4,
  [#{id => <<"S1">>, kind => unicast, count => N1, window => 64, size => ?KIB, action => "batch", dests => [s1],
     desc => <<"unicast small messages (1 KiB payload), one sender, one sink">>},
   #{id => <<"S2">>, kind => unicast, count => N2, repeat => 5, window => 8, size => 4 * ?MIB, action => "batch", dests => [s1],
     desc => <<"unicast bulk messages (4 MiB payload), one sender, one sink">>},
   #{id => <<"S3">>, kind => mixed, count => N3, repeat => 5, window => 8, size => 4 * ?MIB, action => "batch", dests => [s1],
     ctrl_period_ms => 10, ctrl_size => 64, ctrl_action => "clientReady", ctrl_dest => s2,
     desc => <<"S2 bulk load (3x the S2 message count, for enough control samples) plus a 64 B control "
               "message (clientReady) every 10 ms to another sink; control latency measured from the "
               "scheduled send time">>},
   #{id => <<"S4">>, kind => broadcast, count => N4, window => 16, size => 16 * ?KIB, action => "pass",
     dests => sink_names(),
     desc => <<"broadcast 16 KiB payload to 8 sinks through the router (one router request per broadcast)">>},
   #{id => <<"S5">>, kind => diamond, count => N5, window => 16, size => 16 * ?KIB, action => "pass",
     dests => [s1, s2, s3, s4],
     desc => <<"diamond x1 -> {x2, x3} -> s1..s4 of real routers with nerlRouting tables (--routing policy): "
               "broadcast 16 KiB to 4 sinks; ECMP splits each broadcast over x2 and x3 (two copies from x1)">>}].

scenario_definition(Sc) ->
  Base = #{<<"kind">> => atom_to_binary(maps:get(kind, Sc)),
           <<"messages">> => maps:get(count, Sc),
           <<"payload_bytes">> => maps:get(size, Sc),
           <<"window">> => maps:get(window, Sc, 0),
           <<"action">> => list_to_binary(maps:get(action, Sc)),
           <<"destinations">> => [atom_to_binary(D) || D <- maps:get(dests, Sc)],
           <<"description">> => maps:get(desc, Sc)},
  case maps:get(kind, Sc) of
    mixed -> Base#{<<"ctrl_period_ms">> => maps:get(ctrl_period_ms, Sc),
                   <<"ctrl_payload_bytes">> => maps:get(ctrl_size, Sc),
                   <<"ctrl_action">> => list_to_binary(maps:get(ctrl_action, Sc)),
                   <<"ctrl_destination">> => atom_to_binary(maps:get(ctrl_dest, Sc))};
    _ -> Base
  end.

select_scenarios(All, all) -> All;
select_scenarios(All, Ids) ->
  case [Sc || Sc <- All, lists:member(maps:get(id, Sc), Ids)] of
    [] -> fail("--only matched no scenario (known: S1,S2,S3,S4,S5)", []);
    Sel -> Sel
  end.

sink_names() -> [list_to_atom("s" ++ integer_to_list(I)) || I <- lists:seq(1, ?NUM_SINKS)].

%% warm up code loading, httpc sessions and cowboy acceptors (not reported)
warmup(Ctx) ->
  Send = maps:get(send, maps:get(adapter, Ctx)),
  Small = payload(?KIB), Big = payload(4 * ?MIB),
  _ = send_loop(Send, Ctx, warmup, [s1], "batch", Small, 300),
  _ = send_loop(Send, Ctx, warmup, [s2], "batch", Big, 3),
  _ = send_loop(Send, Ctx, warmup, sink_names(), "pass", Small, 20),
  _ = await_tag(Ctx, warmup, 300 + 3 + 20 * ?NUM_SINKS, 30000),
  ok.

run_repeated(Sc, Ctx, 1) -> run_scenario(Sc, Ctx);
run_repeated(Sc, Ctx, N) ->
  Runs = [run_scenario(Sc, Ctx) || _ <- lists:seq(1, N)],
  Med = median_maps(Runs),
  %% keep the per-run throughput so run-to-run noise is visible in the report
  PerRun = [maps:get(<<"msgs_per_s">>, R) || R <- Runs],
  Med#{<<"runs_msgs_per_s">> => PerRun,
       <<"runs_spread_pct">> => round3(100 * (lists:max(PerRun) - lists:min(PerRun))
                                       / max(1.0e-9, maps:get(<<"msgs_per_s">>, Med)))}.

run_scenario(Sc = #{id := Id}, Ctx) ->
  info("running ~s ...~n", [Id]),
  gc_all(),
  timer:sleep(200),
  Adapter = maps:get(adapter, Ctx),
  RouterPids = (maps:get(router_pids, Adapter))(Ctx),
  Red0 = sum_reductions(RouterPids),
  {VmRed0, _} = erlang:statistics(reductions),
  Mem0 = erlang:memory(total),
  Sampler = start_sampler(RouterPids),
  Raw = run_kind(Sc, Ctx),
  Peaks = stop_sampler(Sampler),
  {VmRed1, _} = erlang:statistics(reductions),
  Red1 = sum_reductions(RouterPids),
  #{router_msgs := RouterMsgs, deliveries := Deliveries} = Raw,
  Raw2 = (maps:remove(router_msgs, Raw))#{incomplete => incomplete(Raw)},
  M = Raw2#{router_reductions_per_msg => safe_div(Red1 - Red0, RouterMsgs),
            vm_reductions_per_delivery => safe_div(VmRed1 - VmRed0, Deliveries),
            peak_mem_mb => maps:get(mem, Peaks) / ?MIB,
            peak_mem_delta_mb => max(0, maps:get(mem, Peaks) - Mem0) / ?MIB,
            peak_binary_mb => maps:get(bin, Peaks) / ?MIB,
            router_peak_queue_len => maps:get(qlen, Peaks),
            router_peak_proc_mem_mb => maps:get(pmem, Peaks) / ?MIB},
  to_json_map(M).

incomplete(R) ->
  maps:get(deliveries, R) < maps:get(deliveries_expected, R)
    orelse maps:get(timed_out, R)
    orelse maps:get(send_errors, R) > 0
    orelse maps:get(ctrl_received, R, 0) < maps:get(ctrl_sent, R, 0)
    orelse maps:get(ctrl_send_errors, R, 0) > 0.

run_kind(Sc = #{kind := unicast}, Ctx) -> run_stream(Sc, Ctx);
run_kind(Sc = #{kind := broadcast}, Ctx) -> run_stream(Sc, Ctx);
run_kind(Sc = #{kind := diamond}, Ctx) -> run_stream(Sc, Ctx);
run_kind(Sc = #{kind := mixed}, Ctx) ->
  #{id := Id, ctrl_period_ms := Period, ctrl_size := CSize, ctrl_action := CAction, ctrl_dest := CDest} = Sc,
  CtrlTag = {Id, ctrl},
  Send = maps:get(send, maps:get(adapter, Ctx)),
  Main = self(),
  CtrlPayload = payload(CSize),
  Ctrl = spawn_link(fun() -> ctrl_loop(Main, Send, Ctx, CtrlTag, [CDest], CAction, CtrlPayload,
                                        Period * 1000, now_us(), 1, []) end),
  Bulk = run_stream(Sc, Ctx),   % returns once every bulk message is delivered
  Ctrl ! {stop, self()},
  {CtrlSent, CtrlErrors} = receive {ctrl_done, Ctrl, S, E} -> {S, E} end,
  CtrlStats = await_tag(Ctx, CtrlTag, CtrlSent, 30000),
  CtrlLat = maps:get(lats, CtrlStats),
  Bulk#{ctrl_sent => CtrlSent,
        ctrl_received => maps:get(count, CtrlStats),
        ctrl_send_errors => CtrlErrors,
        ctrl_p50_ms => pct(CtrlLat, 0.50) / 1000,
        ctrl_p99_ms => pct(CtrlLat, 0.99) / 1000,
        ctrl_max_ms => pct(CtrlLat, 1.0) / 1000,
        router_msgs => maps:get(router_msgs, Bulk) + CtrlSent}.

%% one sender process (the caller) sends Count messages, then waits for every delivery
run_stream(Sc = #{id := Id, count := Count, size := Size, action := Action, dests := Dests}, Ctx) ->
  Send = maps:get(send, maps:get(adapter, Ctx)),
  Payload = payload(Size),
  Expected = Count * length(Dests),
  T0 = now_us(),
  Window = case maps:get(flood, Ctx, false) of true -> 0; false -> maps:get(window, Sc, 0) end,
  {SendDurations, Errors} = send_loop(Send, Ctx, Id, Dests, Action, Payload, Count, Window),
  SendEnd = now_us(),
  Stats = await_tag(Ctx, Id, Expected - Errors * length(Dests), ?SCENARIO_TIMEOUT_MS),
  #{count := Got, bytes := GotBytes, lats := Lats, last_rx := LastRx, routes := Routes} = Stats,
  check_route(Id, maps:get(adapter, Ctx), Routes),
  WallUs = max(1, (case LastRx of undefined -> now_us(); _ -> LastRx end) - T0),
  WallS = WallUs / 1.0e6,
  #{messages_sent => Count,
    deliveries_expected => Expected,
    deliveries => Got,
    send_errors => Errors,
    timed_out => maps:get(timed_out, Stats),
    payload_bytes => Size,
    wall_s => WallS,
    send_phase_s => (SendEnd - T0) / 1.0e6,
    window => Window,
    msgs_per_s => Got / WallS,
    mb_per_s => GotBytes / ?MIB / WallS,
    payload_bytes_received => GotBytes,
    deliveries_via_legacy => maps:get(legacy, Routes, 0),
    deliveries_via_frame => maps:get(frame, Routes, 0),
    lat_p50_ms => pct(Lats, 0.50) / 1000,
    lat_p99_ms => pct(Lats, 0.99) / 1000,
    lat_max_ms => pct(Lats, 1.0) / 1000,
    max_delivery_gap_ms => maps:get(max_gap, Stats) / 1000,
    send_call_p50_ms => pct(SendDurations, 0.50) / 1000,
    send_call_p99_ms => pct(SendDurations, 0.99) / 1000,
    send_call_max_ms => pct(SendDurations, 1.0) / 1000,
    send_call_total_s => lists:sum(SendDurations) / 1.0e6,
    router_msgs => Count}.

%% guard: an adapter that expects a route (frame) must not silently measure legacy
check_route(Id, Adapter, Routes) ->
  case maps:get(expect_route, Adapter, undefined) of
    undefined -> ok;
    Expected ->
      Other = lists:sum([N || {R, N} <- maps:to_list(Routes), R =/= Expected]),
      case Other of
        0 -> ok;
        _ -> info("WARNING ~s: ~p deliveries did not use the ~p route: ~p~n", [Id, Other, Expected, Routes])
      end
  end.

send_loop(Send, Ctx, Tag, Dests, Action, Payload, Count) ->
  send_loop(Send, Ctx, Tag, Dests, Action, Payload, Count, 0).
send_loop(Send, Ctx, Tag, Dests, Action, Payload, Count, Window) ->
  put(bench_window, Window),
  send_loop(Send, Ctx, Tag, Dests, Action, Payload, 1, Count, [], 0).
send_loop(_Send, _Ctx, _Tag, _Dests, _Action, _Payload, Seq, Count, Durs, Errs) when Seq > Count ->
  {Durs, Errs};
send_loop(Send, Ctx, Tag, Dests, Action, Payload, Seq, Count, Durs, Errs) ->
  window_wait(Ctx, Tag, Seq, length(Dests), Errs, get(bench_window)),
  T = now_us(),
  R = Send(Ctx, Dests, Action, {?BENCH_TAG, Tag, Seq, T, Payload}),
  D = now_us() - T,
  NewErrs = case R of ok -> Errs; {error, Why} -> log_send_error(Tag, Why, Errs), Errs + 1 end,
  send_loop(Send, Ctx, Tag, Dests, Action, Payload, Seq + 1, Count, [D | Durs], NewErrs).

%% Bounded in-flight window: before message Seq, wait until all but the last
%% Window messages were delivered (checked every Window/4 messages, so at most
%% 1.25 x Window are in flight). Window 0 = flood (no wait).
window_wait(_Ctx, _Tag, _Seq, _Fanout, _Errs, 0) -> ok;
window_wait(Ctx, Tag, Seq, Fanout, Errs, Window) ->
  Step = max(1, Window div 4),
  case Seq > Window andalso Seq rem Step =:= 0 of
    true -> await_count(Ctx, Tag, (Seq - Window - Errs) * Fanout, ?SCENARIO_TIMEOUT_MS);
    false -> ok
  end.

%% control stream on a fixed schedule; the body carries the scheduled time, so
%% lateness of the sender itself counts as latency (no coordinated omission)
ctrl_loop(Main, Send, Ctx, Tag, Dests, Action, Payload, PeriodUs, StartUs, Seq, Errs) ->
  receive
    {stop, Main} -> Main ! {ctrl_done, self(), Seq - 1, length(Errs)}
  after 0 ->
    Scheduled = StartUs + (Seq - 1) * PeriodUs,
    Wait = Scheduled - now_us(),
    case Wait > 0 of
      true -> receive {stop, Main} -> Main ! {ctrl_done, self(), Seq - 1, length(Errs)}
              after (Wait div 1000) -> self() ! tick end;
      false -> self() ! tick
    end,
    receive
      tick ->
        NewErrs = case Send(Ctx, Dests, Action, {?BENCH_TAG, Tag, Seq, Scheduled, Payload}) of
                    ok -> Errs;
                    {error, Why} -> [Why | Errs]
                  end,
        ctrl_loop(Main, Send, Ctx, Tag, Dests, Action, Payload, PeriodUs, StartUs, Seq + 1, NewErrs)
    after 0 -> ok   % stopped while waiting
    end
  end.

log_send_error(Tag, Why, 0) -> info("send error in ~p: ~p~n", [Tag, Why]);
log_send_error(_Tag, _Why, _N) -> ok.

%%%===================================================================
%%% Transport adapters
%%%
%%% An adapter is a map of funs:
%%%   setup(#{host, sinks => [{Name, Port}]}) -> Ctx :: map()
%%%       start the router(s) of this transport, wired to the sinks
%%%   send(Ctx, Dests :: [atom()], ActionStr :: string(), Body :: term()) -> ok | {error, R}
%%%       what an entity does to send Body to Dests through its router
%%%   sink_routes(SinkName, SinkState) -> [cowboy route]
%%%       routes a sink listener must expose to receive this transport's final hop
%%%   router_pids(Ctx) -> [pid()]
%%%       long-lived router-side processes whose reductions count as router work
%%%   teardown(Ctx) -> ok
%%%===================================================================

adapter(legacy) ->
  #{name => <<"legacy">>,
    notes => <<"real routerGenserver + routingHandler listener; sender uses nerl_tools:http_router_request/5 "
               "(synchronous httpc, default profile shared by sender and router as on one Nerlnet device)">>,
    setup => fun legacy_setup/1,
    send => fun legacy_send/4,
    sink_routes => fun legacy_sink_routes/2,
    router_pids => fun legacy_router_pids/1,
    teardown => fun legacy_teardown/1};
adapter(frame) ->
  %% NerlFrame transport (contracts K8/K9), see the frame_* functions
  case code:ensure_loaded(nerlTransport) of
    {module, nerlTransport} -> ok;
    _ -> fail("--transport frame needs nerlTransport (WP6), which is not in the compiled app", [])
  end,
  #{name => <<"frame">>,
    notes => <<"NerlFrame v1 (K9) via nerlTransport:send_via/5 (K8)">>,
    expect_route => frame,   % every delivery must arrive through the sink's /nerlFrame route
    setup => fun frame_setup/1,
    send => fun frame_send/4,
    sink_routes => fun frame_sink_routes/2,
    router_pids => fun frame_router_pids/1,
    teardown => fun frame_teardown/1};
adapter(Other) ->
  fail("unknown transport ~p (legacy|frame)", [Other]).

legacy_setup(#{host := Host, sinks := Sinks}) ->
  %% transport.wire = "legacy" stated explicitly: frame is the default wire
  %% since 1.7.2
  case ets:whereis(nerlnet_data) of
    undefined -> ets:new(nerlnet_data, [named_table, public, set]);
    _ -> ok
  end,
  {ok, Settings} = nerlSettings:parse(#{<<"batchSize">> => 1, <<"frequency">> => 1,
                                        <<"transport">> => #{<<"wire">> => <<"legacy">>}}),
  nerlSettings:store(Settings),
  ok = nerlTransport:configure(#{}),
  %% open the router listener first (port 0 = any free port), then build the
  %% communication graph with the real port, start routerGenserver and install
  %% the same dispatch nerlnetApp_app:createRouters/2 installs
  {ok, _} = cowboy:start_clear(?ROUTER_LISTENER, [{port, 0}],
                               #{env => #{dispatch => cowboy_router:compile([{'_', []}])}}),
  RouterPort = ranch:get_port(?ROUTER_LISTENER),
  Graph = digraph:new(),
  digraph:add_vertex(Graph, ?ROUTER, {Host, RouterPort, ?DEVICE}),
  lists:foreach(fun({Name, Port}) ->
                    digraph:add_vertex(Graph, Name, {Host, Port, ?DEVICE}),
                    digraph:add_edge(Graph, ?ROUTER, Name),
                    digraph:add_edge(Graph, Name, ?ROUTER)
                end, Sinks),
  RouterPid = routerGenserver:start_link({?ROUTER, undefined, Graph}),
  Dispatch = cowboy_router:compile([
      {'_', [
          {"/unicast", routingHandler, [unicast, RouterPid]},
          {"/broadcast", routingHandler, [broadcast, RouterPid]},
          {"/statistics", routingHandler, [statistics, RouterPid]}
      ]}
  ]),
  ok = cowboy:set_env(?ROUTER_LISTENER, dispatch, Dispatch),
  #{router_host => Host, router_port => RouterPort, router_pid => RouterPid, graph => Graph}.

legacy_send(#{router_host := Host, router_port := Port}, Dests, Action, Body) ->
  case nerl_tools:http_router_request(Host, Port, Dests, Action, Body) of
    {ok, {{_, 200, _}, _, _}} -> ok;
    {ok, {{_, Status, _}, _, _}} -> {error, {http_status, Status}};
    {error, Reason} -> {error, Reason}
  end.

legacy_sink_routes(_SinkName, SinkState) ->
  [{"/:action", ?MODULE, SinkState#{route => legacy}}].

%% with the WP6 transport the router forwards through link sender processes:
%% they count as router work (none on a build without nerlTransport)
legacy_router_pids(#{router_pid := Pid}) ->
  case code:ensure_loaded(nerlTransport) of
    {module, nerlTransport} -> [Pid | nerlTransport:link_pids(?ROUTER)];
    _ -> [Pid]
  end.

%% ---- frame adapter (WP6) -------------------------------------------------
%% frame_setup/1: transport settings (K6) with transport.wire = "frame" in
%% ets nerlnet_data, a fresh transport configuration, then the router exactly
%% as nerlnetDeploy installs it (nerlnetDeploy:router_routes/1 includes the
%% router's /nerlFrame route).
frame_setup(#{host := Host, sinks := Sinks}) ->
  case ets:whereis(nerlnet_data) of
    undefined -> ets:new(nerlnet_data, [named_table, public, set]);
    _ -> ok
  end,
  {ok, Settings} = nerlSettings:parse(#{<<"batchSize">> => 1, <<"frequency">> => 1,
                                        <<"transport">> => #{<<"wire">> => <<"frame">>}}),
  nerlSettings:store(Settings),
  ok = nerlTransport:configure(#{}),
  {ok, _} = cowboy:start_clear(?ROUTER_LISTENER, [{port, 0}],
                               #{env => #{dispatch => cowboy_router:compile([{'_', []}])}}),
  RouterPort = ranch:get_port(?ROUTER_LISTENER),
  Graph = digraph:new(),
  digraph:add_vertex(Graph, ?ROUTER, {Host, RouterPort, ?DEVICE}),
  lists:foreach(fun({Name, Port}) ->
                    digraph:add_vertex(Graph, Name, {Host, Port, ?DEVICE}),
                    digraph:add_edge(Graph, ?ROUTER, Name),
                    digraph:add_edge(Graph, Name, ?ROUTER)
                end, Sinks),
  RouterPid = routerGenserver:start_link({?ROUTER, undefined, Graph}),
  Dispatch = nerlnetDeploy:compile_dispatch(?ROUTER, nerlnetDeploy:router_routes(RouterPid)),
  ok = cowboy:set_env(?ROUTER_LISTENER, dispatch, Dispatch),
  #{router_host => Host, router_port => RouterPort, router_pid => RouterPid, graph => Graph}.

%% K8: entities send through nerlTransport; the router address is explicit here
frame_send(#{router_host := Host, router_port := Port}, Dests, Action, Body) ->
  nerlTransport:send_via(Host, Port, Dests, Action, Body).

%% K9: final hop is POST /nerlFrame handled by nerlFrameHandler, which calls
%% this module's dispatch/3 with the sink state plus route => frame; the legacy
%% route stays so that a link that downgrades to legacy is visible in
%% deliveries_via_legacy instead of failing.
frame_sink_routes(SinkName, SinkState) ->
  %% before the legacy "/:action" route, which would match /nerlFrame too
  [{"/nerlFrame", nerlFrameHandler, #{entity => SinkName, actions => #{},
                                       default => {?MODULE, SinkState#{route => frame}}}}
   | legacy_sink_routes(SinkName, SinkState)].

%% routerGenserver plus the router's link sender processes, so router work
%% moved out of the gen_server is still counted
frame_router_pids(#{router_pid := Pid}) ->
  [Pid | nerlTransport:link_pids(?ROUTER)] ++ [P || P <- [whereis(nerlFrameReassembler)], is_pid(P)].

frame_teardown(Ctx) ->
  legacy_teardown(Ctx),
  nerlTransport:reset().

legacy_teardown(#{router_pid := Pid, graph := Graph}) ->
  unlink(Pid),
  catch gen_server:stop(Pid),
  catch cowboy:stop_listener(?ROUTER_LISTENER),
  digraph:delete(Graph),
  ok.

%%%===================================================================
%%% S5: diamond of routers with routing tables (router policies)
%%%===================================================================

%% x1 -> {x2, x3} -> s1..s4 (the sinks of the run); the sender reaches x1
%% through the adapter's send function; Policy on every router
run_diamond(Sc, Ctx, Policy, Repeat) ->
  Sinks = [{N, P} || {N, P} <- maps:get(sinks, Ctx), lists:member(N, maps:get(dests, Sc))],
  Wire = case maps:get(name, maps:get(adapter, Ctx)) of <<"frame">> -> <<"frame">>; _ -> <<"legacy">> end,
  case ets:whereis(nerlnet_data) of
    undefined -> ets:new(nerlnet_data, [named_table, public, set]);
    _ -> ok
  end,
  {ok, Settings} = nerlSettings:parse(#{<<"batchSize">> => 1, <<"frequency">> => 1,
                                        <<"transport">> => #{<<"wire">> => Wire}}),
  nerlSettings:store(Settings),
  Routers = [x1, x2, x3],
  Ports = maps:from_list([begin
                            L = {nerlBenchDiamond, R},
                            {ok, _} = cowboy:start_clear(L, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', []}])}}),
                            {R, ranch:get_port(L)}
                          end || R <- Routers]),
  G = digraph:new(),
  [digraph:add_vertex(G, R, {?HOST, maps:get(R, Ports), ?DEVICE}) || R <- Routers],
  [digraph:add_vertex(G, N, {?HOST, P, ?DEVICE}) || {N, P} <- Sinks],
  Both = fun(A, B) -> digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end,
  Both(x1, x2), Both(x1, x3),
  [Both(R, N) || R <- [x2, x3], {N, _} <- Sinks],
  DC = #{<<"routers">> => [#{<<"name">> => atom_to_binary(R), <<"policy">> => integer_to_binary(Policy)} || R <- Routers]},
  {ok, Tables, _Warnings, _Infos} = nerlRouting:compute(#{graph => nerlRouting:graph(G), dc => DC}),
  ok = nerlTransport:configure(#{graph => G, routing => Tables}),
  Pids = [begin
            Pid = routerGenserver:start_link({R, Policy, G}),
            unlink(Pid),
            ok = cowboy:set_env({nerlBenchDiamond, R}, dispatch, nerlnetDeploy:compile_dispatch(R, nerlnetDeploy:router_routes(Pid))),
            Pid
          end || R <- Routers],
  info("S5 diamond: policy ~p, x1 next hops ~p~n", [Policy, [{D, nerlRouting:next_hop(Tables, x1, D)} || {D, _} <- Sinks]]),
  Adapter = maps:get(adapter, Ctx),
  DCtx = Ctx#{router_host => ?HOST, router_port => maps:get(x1, Ports), router_pid => hd(Pids),
              adapter => Adapter#{router_pids => fun(_) -> Pids ++ lists:append([nerlTransport:link_pids(R) || R <- Routers]) end}},
  %% warm up the three routers and their links (not reported)
  Send = maps:get(send, Adapter),
  _ = send_loop(Send, DCtx, warmup_s5, maps:get(dests, Sc), "pass", payload(?KIB), 20),
  _ = await_tag(DCtx, warmup_s5, 20 * length(Sinks), 30000),
  Result = run_repeated(Sc, DCtx, Repeat),
  X1 = nerlTransport:entity_stats(x1),
  LinkMsgs = maps:from_list([{atom_to_binary(H), case ets:lookup(X1, nerlLinkSender:stat_key(H, msgs_sent)) of
                                                   [{_, V}] -> V;
                                                   [] -> 0
                                                 end} || H <- [x2, x3]]),
  [begin catch gen_server:stop(P) end || P <- Pids],
  [catch cowboy:stop_listener({nerlBenchDiamond, R}) || R <- Routers],
  nerlTransport:reset(),
  digraph:delete(G),
  Result#{<<"routing_policy">> => Policy, <<"x1_link_msgs_sent">> => LinkMsgs}.

%%%===================================================================
%%% Sinks (cowboy listeners standing in for Nerlnet entities)
%%%===================================================================

start_sinks(Adapter, Collector) ->
  RoutesFun = maps:get(sink_routes, Adapter),
  [begin
     State = #{sink => Name, collector => Collector},
     Dispatch = cowboy_router:compile([{'_', RoutesFun(Name, State)}]),
     {ok, _} = cowboy:start_clear({nerlBenchSink, Name}, [{port, 0}], #{env => #{dispatch => Dispatch}}),
     {Name, ranch:get_port({nerlBenchSink, Name})}
   end || Name <- sink_names()].

stop_sinks(Sinks) ->
  [catch cowboy:stop_listener({nerlBenchSink, Name}) || {Name, _} <- Sinks],
  ok.

%% cowboy handler: read the full body, decode it like an entity handler does
init(Req0, State) ->
  Action = cowboy_req:binding(action, Req0),
  {Body, Req1} = read_full_body(Req0, []),
  _ = dispatch(Action, Body, State),
  Req = cowboy_req:reply(200, #{<<"content-type">> => <<"text/plain">>}, <<>>, Req1),
  {ok, Req, State}.

dispatch(_Action, Body, State = #{sink := Sink, collector := Collector}) ->
  Route = maps:get(route, State, legacy),
  case catch binary_to_term(Body) of
    {?BENCH_TAG, Tag, Seq, SendUs, Payload} when is_binary(Payload) ->
      Collector ! {rx, Tag, Sink, Seq, SendUs, now_us(), byte_size(Payload), Route},
      ok;
    Other ->
      Collector ! {rx_bad, Sink, Other},
      {error, bad_body}
  end.

read_full_body(Req0, Acc) ->
  case cowboy_req:read_body(Req0, #{length => 64 * ?MIB, period => 60000}) of
    {ok, Data, Req} -> {iolist_to_binary(lists:reverse([Data | Acc])), Req};
    {more, Data, Req} -> read_full_body(Req, [Data | Acc])
  end.

%%%===================================================================
%%% Collector: per-tag delivery counts and end-to-end latencies
%%%===================================================================

collector_loop(Tags, Waiters) ->
  receive
    {rx, Tag, _Sink, _Seq, SendUs, RecvUs, Bytes, Route} ->
      T = maps:get(Tag, Tags, new_tag()),
      #{count := C, bytes := B, lats := L, routes := R, last_rx := Prev, max_gap := G} = T,
      Gap = case Prev of undefined -> 0; _ -> RecvUs - Prev end,
      T2 = T#{count => C + 1, bytes => B + Bytes, lats => [RecvUs - SendUs | L], last_rx => RecvUs,
              max_gap => max(G, Gap),
              routes => R#{Route => maps:get(Route, R, 0) + 1}},
      Tags2 = Tags#{Tag => T2},
      collector_loop(Tags2, notify_waiters(Tags2, Waiters));
    {rx_bad, Sink, Other} ->
      io:format(standard_error, "sink ~p got an unexpected body: ~P~n", [Sink, Other, 10]),
      collector_loop(Tags, Waiters);
    {await, Tag, N, From, Ref} ->
      collector_loop(Tags, notify_waiters(Tags, [{Tag, N, From, Ref} | Waiters]));
    {take, Tag, From, Ref} ->
      From ! {Ref, maps:get(Tag, Tags, new_tag())},
      collector_loop(maps:remove(Tag, Tags), [W || W = {T, _, _, _} <- Waiters, T =/= Tag])
  end.

new_tag() -> #{count => 0, bytes => 0, lats => [], last_rx => undefined, routes => #{}, max_gap => 0}.

notify_waiters(Tags, Waiters) ->
  lists:filter(fun({Tag, N, From, Ref}) ->
                   case maps:get(count, maps:get(Tag, Tags, new_tag())) >= N of
                     true -> From ! {Ref, done}, false;
                     false -> true
                   end
               end, Waiters).

%% wait (without taking the stats) until N deliveries of Tag arrived
await_count(_Ctx, _Tag, N, _TimeoutMs) when N =< 0 -> ok;
await_count(#{collector := C}, Tag, N, TimeoutMs) ->
  Ref = make_ref(),
  C ! {await, Tag, N, self(), Ref},
  receive {Ref, done} -> ok
  after TimeoutMs -> info("window wait timed out (~p deliveries of ~p)~n", [N, Tag]), ok
  end.

%% wait until N deliveries of Tag arrived (or timeout), then take its stats
await_tag(#{collector := C}, Tag, N, TimeoutMs) ->
  Ref = make_ref(),
  C ! {await, Tag, N, self(), Ref},
  TimedOut = receive {Ref, done} -> false
             after TimeoutMs -> info("timeout waiting for ~p deliveries of ~p~n", [N, Tag]), true
             end,
  Ref2 = make_ref(),
  C ! {take, Tag, self(), Ref2},
  receive {Ref2, Stats} -> Stats#{timed_out => TimedOut} end.

%%%===================================================================
%%% Sampler: peak VM memory and router process queue/memory
%%%===================================================================

start_sampler(RouterPids) ->
  Main = self(),
  spawn_link(fun() -> sampler_loop(Main, RouterPids, #{mem => 0, bin => 0, qlen => 0, pmem => 0}) end).

stop_sampler(Pid) ->
  Pid ! {stop, self()},
  receive {sampler_peaks, Pid, Peaks} -> Peaks end.

sampler_loop(Main, RouterPids, Peaks) ->
  [{total, Mem}, {binary, Bin}] = erlang:memory([total, binary]),
  {Q, PM} = lists:foldl(fun(P, {QA, MA}) ->
                            case erlang:process_info(P, [message_queue_len, memory]) of
                              [{message_queue_len, QL}, {memory, M}] -> {QA + QL, MA + M};
                              undefined -> {QA, MA}
                            end
                        end, {0, 0}, RouterPids),
  #{mem := M0, bin := B0, qlen := Q0, pmem := P0} = Peaks,
  New = #{mem => max(M0, Mem), bin => max(B0, Bin), qlen => max(Q0, Q), pmem => max(P0, PM)},
  receive
    {stop, Main} -> Main ! {sampler_peaks, self(), New}
  after ?SAMPLE_INTERVAL_MS -> sampler_loop(Main, RouterPids, New)
  end.

%%%===================================================================
%%% Baseline comparison and WP6 gate
%%%===================================================================

maybe_compare(Report, #{baseline := undefined, gate := undefined}) -> {Report, true};
maybe_compare(_Report, #{baseline := undefined}) -> fail("--gate needs --baseline FILE", []);
maybe_compare(Report, #{baseline := File, gate := Gate}) ->
  Base = case file:read_file(File) of
           {ok, Bin} -> jsx:decode(Bin, [return_maps]);
           {error, Why} -> fail("cannot read baseline ~s: ~p", [File, Why])
         end,
  case {maps:get(<<"mode">>, Base, undefined), maps:get(<<"mode">>, Report)} of
    {Same, Same} -> ok;
    {BM, RM} -> info("WARNING: baseline mode ~s differs from this run (~s); ratios are not comparable~n", [f(BM), f(RM)])
  end,
  BaseSc = maps:get(<<"scenarios">>, Base, #{}),
  CurSc = maps:get(<<"scenarios">>, Report),
  Rows = lists:append(
           [[{Id, K, Dir, BV, CV, ratio(CV, BV)}
             || {K, Dir} <- ?COMPARE_METRICS,
                BV <- [maps:get(K, maps:get(Id, BaseSc), undefined)],
                CV <- [maps:get(K, CS, undefined)],
                is_number(BV), is_number(CV)]
            || Id <- lists:sort(maps:keys(CurSc)), CS <- [maps:get(Id, CurSc)], maps:is_key(Id, BaseSc)]),
  print_comparison(File, maps:get(<<"transport">>, Base, <<"?">>), Rows),
  Comparison = #{<<"baseline_file">> => list_to_binary(File),
                 <<"baseline_transport">> => maps:get(<<"transport">>, Base, null),
                 <<"baseline_created_utc">> => maps:get(<<"created_utc">>, Base, null),
                 <<"ratios">> => maps:from_list(
                                   [{Id, maps:from_list([{K, R} || {I, K, _, _, _, R} <- Rows, I =:= Id])}
                                    || Id <- lists:usort([I || {I, _, _, _, _, _} <- Rows])])},
  Report1 = Report#{<<"comparison">> => Comparison},
  case Gate of
    undefined -> {Report1, true};
    wp6 ->
      Checks = wp6_gate(BaseSc, CurSc, maps:get(<<"flood">>, Base, false) =:= true
                                          andalso maps:get(<<"flood">>, Report, false) =:= true),
      print_gate(Checks),
      Ok = lists:all(fun(#{<<"pass">> := P}) -> P end, Checks),
      {Report1#{<<"gate">> => #{<<"name">> => <<"wp6">>, <<"pass">> => Ok, <<"checks">> => Checks}}, Ok};
    Other -> fail("unknown gate ~p (known: wp6)", [Other])
  end.

%% WP6 acceptance thresholds (remaining_findings_plan WP6, lead decision): frame
%% vs legacy baseline. The S3 control latency check is relative (<= 0.5x the
%% legacy p99) and absolute (< 50 ms); both runs must use --flood (no in-flight
%% window), otherwise the senders pace the bulk stream and hide head-of-line
%% blocking.
wp6_gate(BaseSc, CurSc, BothFlood) ->
  Get = fun(Sc, Id, K) -> case maps:get(Id, Sc, undefined) of
                            undefined -> undefined;
                            M -> maps:get(K, M, undefined)
                          end end,
  RatioCheck = fun(Name, Id, K, Op, Limit) ->
                   R = ratio(Get(CurSc, Id, K), Get(BaseSc, Id, K)),
                   Pass = is_number(R) andalso case Op of ge -> R >= Limit; le -> R =< Limit end,
                   #{<<"check">> => Name, <<"value">> => null_if_undef(R),
                     <<"limit">> => Limit, <<"op">> => atom_to_binary(Op), <<"pass">> => Pass}
               end,
  P99 = Get(CurSc, <<"S3">>, <<"ctrl_p99_ms">>),
  BaseP99 = Get(BaseSc, <<"S3">>, <<"ctrl_p99_ms">>),
  P99Ratio = ratio(P99, BaseP99),
  [RatioCheck(<<"S1 msgs/s ratio >= 3.0">>, <<"S1">>, <<"msgs_per_s">>, ge, 3.0),
   RatioCheck(<<"S2 MB/s ratio >= 1.5">>, <<"S2">>, <<"mb_per_s">>, ge, 1.5),
   RatioCheck(<<"S1 router reductions/msg ratio <= 0.30">>, <<"S1">>, <<"router_reductions_per_msg">>, le, 0.30),
   #{<<"check">> => <<"S3 control p99 ratio <= 0.5 (both runs --flood)">>, <<"value">> => null_if_undef(P99Ratio),
     <<"limit">> => 0.5, <<"op">> => <<"le">>, <<"flood">> => BothFlood,
     <<"pass">> => BothFlood andalso is_number(P99Ratio) andalso P99Ratio =< 0.5},
   #{<<"check">> => <<"S3 control p99 < 50 ms">>, <<"value">> => null_if_undef(P99),
     <<"limit">> => 50, <<"op">> => <<"lt">>, <<"pass">> => is_number(P99) andalso P99 < 50}].

ratio(C, B) when is_number(C), is_number(B), B /= 0 -> round3(C / B);
ratio(_, _) -> undefined.

null_if_undef(undefined) -> null;
null_if_undef(V) -> V.

%%%===================================================================
%%% Human readable output (stderr)
%%%===================================================================

print_table(Report) ->
  Sc = maps:get(<<"scenarios">>, Report),
  M = maps:get(<<"machine">>, Report),
  info("~nNerlnet transport bench - transport ~s, mode ~s, OTP ~s, ~s~n",
       [maps:get(<<"transport">>, Report), maps:get(<<"mode">>, Report),
        maps:get(<<"otp_release">>, M), maps:get(<<"cpu">>, M)]),
  Hdr = ["scen", "deliveries", "wall s", "msgs/s", "MB/s", "p50 ms", "p99 ms",
         "rtr red/msg", "vm red/dlv", "peak MB", "rtr q max"],
  Fmt = "~-5s ~11s ~8s ~10s ~8s ~9s ~9s ~12s ~11s ~8s ~9s~n",
  info(Fmt, Hdr),
  info("~s~n", [lists:duplicate(110, $-)]),
  lists:foreach(
    fun(Id) ->
        S = maps:get(Id, Sc),
        G = fun(K) -> maps:get(K, S, null) end,
        info(Fmt, [Id, f(G(<<"deliveries">>)), f(G(<<"wall_s">>)), f(G(<<"msgs_per_s">>)), f(G(<<"mb_per_s">>)),
                   f(G(<<"lat_p50_ms">>)), f(G(<<"lat_p99_ms">>)), f(G(<<"router_reductions_per_msg">>)),
                   f(G(<<"vm_reductions_per_delivery">>)), f(G(<<"peak_mem_mb">>)), f(G(<<"router_peak_queue_len">>))]),
        case maps:is_key(<<"ctrl_p99_ms">>, S) of
          true -> info("      control: sent ~s received ~s  p50 ~s ms  p99 ~s ms  max ~s ms~n",
                       [f(G(<<"ctrl_sent">>)), f(G(<<"ctrl_received">>)), f(G(<<"ctrl_p50_ms">>)),
                        f(G(<<"ctrl_p99_ms">>)), f(G(<<"ctrl_max_ms">>))]);
          false -> ok
        end
    end, lists:sort(maps:keys(Sc))),
  info("~n", []).

print_comparison(File, BaseTransport, Rows) ->
  info("comparison with baseline ~s (transport ~s); ratio = current / baseline~n", [File, BaseTransport]),
  Fmt = "~-5s ~-28s ~12s ~12s ~8s  ~s~n",
  info(Fmt, ["scen", "metric", "baseline", "current", "ratio", "verdict"]),
  info("~s~n", [lists:duplicate(80, $-)]),
  lists:foreach(fun({Id, K, Dir, BV, CV, R}) ->
                    info(Fmt, [Id, K, f(BV), f(CV), f(R), verdict(Dir, R)])
                end, Rows),
  info("~n", []).

print_gate(Checks) ->
  info("WP6 gate:~n", []),
  lists:foreach(fun(#{<<"check">> := C, <<"value">> := V, <<"pass">> := P}) ->
                    info("  [~s] ~s (value ~s)~n", [case P of true -> "PASS"; false -> "FAIL" end, C, f(V)])
                end, Checks).

verdict(_, undefined) -> "n/a";
verdict(_, R) when R >= 0.95, R =< 1.05 -> "same (within 5%)";
verdict(higher, R) when R > 1 -> "better";
verdict(lower, R) when R < 1 -> "better";
verdict(_, _) -> "worse".

f(null) -> "-";
f(undefined) -> "-";
f(V) when is_integer(V) -> integer_to_list(V);
f(V) when is_float(V), V >= 100 -> integer_to_list(round(V));
f(V) when is_float(V) -> float_to_list(V, [{decimals, 3}, compact]);
f(V) when is_binary(V) -> binary_to_list(V);
f(V) -> io_lib:format("~p", [V]).

info(Fmt, Args) -> io:format(standard_error, Fmt, Args).

%%%===================================================================
%%% Environment description (reproducibility)
%%%===================================================================

machine_info() ->
  {OsFamily, OsName} = os:type(),
  OsVersion = case os:version() of {A, B, C} -> io_lib:format("~p.~p.~p", [A, B, C]); V -> io_lib:format("~p", [V]) end,
  #{<<"otp_release">> => list_to_binary(erlang:system_info(otp_release)),
    <<"erts_version">> => list_to_binary(erlang:system_info(version)),
    <<"os">> => iolist_to_binary(io_lib:format("~p/~p ~s", [OsFamily, OsName, OsVersion])),
    <<"os_product">> => os_product(OsName),
    <<"arch">> => list_to_binary(erlang:system_info(system_architecture)),
    <<"cpu">> => cpu_name(OsName),
    <<"logical_processors">> => erlang:system_info(logical_processors_available),
    <<"schedulers_online">> => erlang:system_info(schedulers_online),
    <<"memory_bytes">> => mem_bytes(OsName)}.

os_product(darwin) -> cmd_bin("echo \"$(sw_vers -productName) $(sw_vers -productVersion)\"");
os_product(linux) -> cmd_bin(". /etc/os-release 2>/dev/null && echo \"$PRETTY_NAME\"");
os_product(_) -> <<>>.

cpu_name(darwin) -> cmd_bin("sysctl -n machdep.cpu.brand_string");
cpu_name(linux) ->
  case cmd_bin("grep -m1 'model name' /proc/cpuinfo | cut -d: -f2") of
    <<>> -> list_to_binary(erlang:system_info(system_architecture));
    N -> N
  end;
cpu_name(_) -> <<"unknown">>.

mem_bytes(darwin) -> to_int(cmd_bin("sysctl -n hw.memsize"));
mem_bytes(linux) ->
  case to_int(cmd_bin("awk '/MemTotal/ {print $2}' /proc/meminfo")) of
    null -> null;
    Kb -> Kb * 1024
  end;
mem_bytes(_) -> null.

%% 1-minute load average (null when unknown): busy machines skew results
load_avg() ->
  Raw = case os:type() of
          {unix, darwin} -> cmd_bin("sysctl -n vm.loadavg");   % "{ 1.23 2.34 3.45 }"
          {unix, _} -> cmd_bin("cat /proc/loadavg");          % "1.23 2.34 3.45 ..."
          _ -> <<>>
        end,
  Fields = [F || F <- string:lexemes(binary_to_list(Raw), " {}"), F =/= ""],
  case Fields of
    [L1 | _] -> try list_to_float(L1) catch _:_ -> null end;
    [] -> null
  end.

warn_if_loaded(null) -> ok;
warn_if_loaded(L) ->
  Cores = erlang:system_info(logical_processors_available),
  case is_integer(Cores) andalso L > Cores / 2 of
    true -> info("WARNING: 1-minute load average is ~.2f on ~p logical CPUs; results will be noisy~n", [L, Cores]);
    false -> ok
  end.

to_int(Bin) -> try binary_to_integer(Bin) catch _:_ -> null end.

cmd_bin(Cmd) -> list_to_binary(string:trim(os:cmd(Cmd))).

code_info() ->
  Repo = repo_root(),
  Commit = cmd_bin("git -C '" ++ Repo ++ "' rev-parse --short HEAD 2>/dev/null"),
  Dirty = cmd_bin("git -C '" ++ Repo ++ "' status --porcelain -- src_erl 2>/dev/null | head -1") =/= <<>>,
  Md5 = fun(M) -> list_to_binary(lists:flatten([io_lib:format("~2.16.0b", [X]) || <<X>> <= M:module_info(md5)])) end,
  #{<<"git_commit">> => Commit,
    <<"src_erl_dirty">> => Dirty,
    <<"module_md5">> => maps:from_list([{atom_to_binary(M), Md5(M)}
                                        || M <- [routerGenserver, routingHandler, nerl_tools, cowboy]])}.

repo_root() ->
  filename:dirname(filename:dirname(filename:dirname(filename:absname(escript:script_name())))).

utc_now() ->
  list_to_binary(calendar:system_time_to_rfc3339(erlang:system_time(second), [{offset, "Z"}])).

%%%===================================================================
%%% Helpers
%%%===================================================================

now_us() -> erlang:monotonic_time(microsecond).

%% deterministic payload (content is irrelevant: nothing compresses it)
payload(Size) ->
  <<P:Size/binary, _/binary>> = binary:copy(<<"nerlnet!">>, Size div 8 + 1),
  P.

%% percentile (nearest rank) of a list of integers, in the list's unit
pct([], _P) -> 0;
pct(L, P) ->
  S = lists:sort(L),
  lists:nth(max(1, min(length(S), ceil(P * length(S)))), S).

safe_div(_, 0) -> 0;
safe_div(A, B) -> A / B.

round3(V) when is_float(V) -> round(V * 1000) / 1000;
round3(V) -> V.

gc_all() -> [erlang:garbage_collect(P) || P <- erlang:processes()], ok.

sum_reductions(Pids) ->
  lists:sum([case erlang:process_info(P, reductions) of
               {reductions, R} -> R;
               undefined -> 0
             end || P <- Pids]).

to_json_map(M) ->
  maps:fold(fun(K, V, Acc) -> Acc#{atom_to_binary(K) => json_val(V)} end, #{}, M).

json_val(V) when is_float(V) -> round3(V);
json_val(V) -> V.

%% per-key median of numeric fields across repeated runs; delivery counts take
%% the worst run (min received, max errors) and flags are true if any run set
%% them, so a lossy repeat can not hide behind a median
median_maps(Runs = [First | _]) ->
  All = fun(K) -> [maps:get(K, R) || R <- Runs] end,
  maps:map(fun(<<"deliveries">> = K, _V) -> lists:min(All(K));
              (K, _V) when K =:= <<"send_errors">>; K =:= <<"ctrl_send_errors">> -> lists:max(All(K));
              (K, V) when is_boolean(V) -> lists:any(fun(X) -> X =:= true end, All(K));
              (K, V) when is_number(V) ->
               Vals = lists:sort(All(K)),
               json_val(lists:nth((length(Vals) + 1) div 2, Vals));
              (_K, V) -> V
           end, First).

fail(Fmt, Args) ->
  io:format(standard_error, "nerl_transport_bench: " ++ Fmt ++ "~n", Args),
  halt(2).
