%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Tests of mainApiNotifier (main server -> apiServer protocol v2).
%%%
%%% The http, router and report functions are injected: every call is sent
%%% to the test process, the answers come from a scripted list.
%%% @end
%%%-------------------------------------------------------------------
-module(mainApiNotifier_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(API_URL, "http://10.0.0.9:8901/").

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------

%% Answers: list of {ok, Code} | {error, Reason} | {sleep, Ms, Answer} | crash, consumed per call
%% (the last answer repeats). Calls are reported as {http, Url, Headers, ContentType, Body, Opts, TimeMs}.
start_notifier(Answers) -> start_notifier(Answers, #{}).
start_notifier(Answers, ExtraOpts) ->
  Test = self(),
  Script = spawn_link(fun() -> script_loop(Answers) end),
  HttpFun = fun(Url, Headers, ContentType, Body, Opts) ->
      Test ! {http, Url, Headers, ContentType, iolist_to_binary(Body), Opts, erlang:monotonic_time(millisecond)},
      Script ! {next, self()},
      receive {answer, Answer} -> run_answer(Answer) end
    end,
  Opts = maps:merge(#{api_host => "10.0.0.9", api_port => 8901,
                      http_fun => HttpFun,
                      router_fun => fun(Action, Body) -> Test ! {router, Action, Body}, ok end,
                      report_fun => fun(Event) -> Test ! {report, Event} end,
                      backoff_base_ms => 10, first_seq => 100}, ExtraOpts),
  {ok, Pid} = mainApiNotifier:start_link(Opts),
  Pid.

script_loop([Last]) ->
  receive {next, From} -> From ! {answer, Last}, script_loop([Last]) end;
script_loop([Answer | Rest]) ->
  receive {next, From} -> From ! {answer, Answer}, script_loop(Rest) end.

run_answer({ok, Code}) -> {ok, Code, <<>>};
run_answer({error, Reason}) -> {error, Reason};
run_answer({sleep, Ms, Answer}) -> timer:sleep(Ms), run_answer(Answer);
run_answer(crash) -> erlang:error(http_crash).

http_calls() ->
  receive {http, Url, Headers, CT, Body, Opts, T} -> [{Url, Headers, CT, Body, Opts, T} | http_calls()]
  after 0 -> []
  end.

reports() ->
  receive {report, Event} -> [Event | reports()] after 0 -> [] end.

router_calls() ->
  receive {router, Action, Body} -> [{Action, Body} | router_calls()] after 0 -> [] end.

header(Name, Headers) -> proplists:get_value(Name, Headers).

stop(Pid) ->
  unlink(Pid),
  mainApiNotifier:stop(Pid).

%%% ------------------------------------------------------------------
%%% Tests
%%% ------------------------------------------------------------------

ack_is_posted_directly_with_v2_headers_test() ->
  Pid = start_notifier([{ok, 200}]),
  mainApiNotifier:ack(Pid, "update_csv_done"),
  mainApiNotifier:ack(Pid, start_casting_done),
  ok = mainApiNotifier:sync(Pid),
  [{Url1, H1, CT1, Body1, Opts1, _}, {_Url2, H2, _, Body2, _, _}] = http_calls(),
  ?assertEqual(?API_URL ++ "ackPy", Url1),
  ?assertEqual("text/plain", CT1),
  ?assertEqual(<<"update_csv_done">>, Body1),
  ?assertEqual(<<"start_casting_done">>, Body2),
  ?assertEqual("2", header("x-nerl-proto", H1)),
  ?assertEqual("100", header("x-nerl-ack-seq", H1)),
  ?assertEqual("101", header("x-nerl-ack-seq", H2)),
  ?assertEqual(3000, proplists:get_value(connect_timeout, Opts1)),
  ?assertEqual(30000, proplists:get_value(timeout, Opts1)),
  ?assertEqual([{sent, ack}, {sent, ack}], reports()),
  ?assertEqual([], router_calls()),
  stop(Pid).

retries_with_exponential_backoff_test() ->
  Pid = start_notifier([{error, econnrefused}, {ok, 503}, {ok, 200}]),
  mainApiNotifier:ack(Pid, "update_phase_done"),
  ok = mainApiNotifier:sync(Pid),
  Calls = http_calls(),
  ?assertEqual(3, length(Calls)),
  [T1, T2, T3] = [T || {_, _, _, _, _, T} <- Calls],
  ?assert(T2 - T1 >= 10),   % backoff 10 * 2^0
  ?assert(T3 - T2 >= 20),   % backoff 10 * 2^1
  %% a retry is the same ack: same seq, so the apiServer can drop a duplicate
  ?assertEqual(["100", "100", "100"], [header("x-nerl-ack-seq", H) || {_, H, _, _, _, _} <- Calls]),
  ?assertEqual([{sent, ack}], reports()),
  ?assertEqual([], router_calls()),
  stop(Pid).

backoff_values_test_() ->
  [?_assertEqual(250, mainApiNotifier:backoff_ms(1, 250, 4)),
   ?_assertEqual(1000, mainApiNotifier:backoff_ms(2, 250, 4)),
   ?_assertEqual(4000, mainApiNotifier:backoff_ms(3, 250, 4))].

exhausted_attempts_fall_back_to_router_once_test() ->
  Pid = start_notifier([{error, timeout}]),
  mainApiNotifier:ack(Pid, "update_csv_done"),
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual(7, length(http_calls())),
  ?assertEqual([{"ackPy", <<"update_csv_done">>}], router_calls()),
  ?assertMatch([{fallback, ack, {error, timeout}}], reports()),
  stop(Pid).

client_error_is_not_retried_test() ->
  Pid = start_notifier([{ok, 400}]),
  mainApiNotifier:ack(Pid, "no_such_event"),
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual(1, length(http_calls())),
  ?assertEqual([], router_calls()),
  ?assertEqual([{rejected, ack, 400}], reports()),
  stop(Pid).

http_crash_counts_as_failed_attempt_test() ->
  Pid = start_notifier([crash, {ok, 204}]),
  mainApiNotifier:ack(Pid, "update_csv_done"),
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual(2, length(http_calls())),
  ?assertEqual([{sent, ack}], reports()),
  ?assert(is_process_alive(Pid)),
  stop(Pid).

results_are_delivered_before_the_ack_test() ->
  %% the first (results) post is slow: the ack cast right after it must wait (FIFO)
  Pid = start_notifier([{sleep, 50, {ok, 200}}, {ok, 200}]),
  Records = [{<<"w1#s1#0#1#1.0#t#float">>, <<1, 2, 3>>}],
  Header = #{phase => training, last => true, phase_seq => 1, chunk_seq => 0},
  mainApiNotifier:results_chunk(Pid, Header, Records),
  mainApiNotifier:ack(Pid, "start_casting_done"),
  ok = mainApiNotifier:sync(Pid),
  [{ResultsUrl, ResultsHeaders, ResultsCT, ResultsBody, _, _}, {AckUrl, _, _, AckBody, _, _}] = http_calls(),
  ?assertEqual(?API_URL ++ "phaseResults", ResultsUrl),
  ?assertEqual("application/x-nerl-results", ResultsCT),
  ?assertEqual("2", header("x-nerl-proto", ResultsHeaders)),
  ?assertEqual(undefined, header("x-nerl-ack-seq", ResultsHeaders)),
  ?assertEqual({ok, Header#{tag => 0}, Records}, nerlResultsCodec:decode_chunk(ResultsBody)),
  ?assertEqual(?API_URL ++ "ackPy", AckUrl),
  ?assertEqual(<<"start_casting_done">>, AckBody),
  ?assertEqual([{sent, results_chunk}, {sent, ack}], reports()),
  stop(Pid).

legacy_json_results_test() ->
  Pid = start_notifier([{error, closed}]),
  Records = [{<<"w1#s1#0#1#1.0#t#float">>, <<9, 8>>}],
  mainApiNotifier:legacy_results(Pid, "predRes", Records),
  ok = mainApiNotifier:sync(Pid),
  [{Url, _, CT, Body, _, _} | _] = http_calls(),
  ?assertEqual(?API_URL ++ "predRes", Url),
  ?assertEqual("application/json", CT),
  ?assertEqual(#{<<"w1#s1#0#1#1.0#t#float">> => [9, 8]}, jsx:decode(Body, [])),
  %% router fallback: the router json-encodes {json, Term} itself
  ?assertEqual([{"predRes", {json, [{<<"w1#s1#0#1#1.0#t#float">>, [9, 8]}]}}], router_calls()),
  stop(Pid).

duplicate_acks_keep_their_own_seq_test() ->
  %% the first answer is lost (timeout): the retry carries the same seq;
  %% a second ack of the same event is a new message with the next seq
  Pid = start_notifier([{error, timeout}, {ok, 200}]),
  mainApiNotifier:ack(Pid, "update_phase_done"),
  mainApiNotifier:ack(Pid, "update_phase_done"),
  ok = mainApiNotifier:sync(Pid),
  Seqs = [header("x-nerl-ack-seq", H) || {_, H, _, _, _, _} <- http_calls()],
  ?assertEqual(["100", "100", "101"], Seqs),
  ?assertEqual(102, mainApiNotifier:next_seq(Pid)),
  stop(Pid).

seq_wraps_at_u32_test() ->
  Pid = start_notifier([{ok, 200}], #{first_seq => 4294967295}),
  mainApiNotifier:ack(Pid, "a"),
  mainApiNotifier:ack(Pid, "b"),
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual(["4294967295", "0"], [header("x-nerl-ack-seq", H) || {_, H, _, _, _, _} <- http_calls()]),
  stop(Pid).

main_server_error_body_test() ->
  Pid = start_notifier([{ok, 200}]),
  mainApiNotifier:main_server_error(Pid, "source s1 crashed"),
  mainApiNotifier:main_server_error(Pid, {badmatch, 3}),
  ok = mainApiNotifier:sync(Pid),
  [{_, _, _, B1, _, _}, {_, _, _, B2, _, _}] = http_calls(),
  ?assertEqual(<<"main_server_error|source s1 crashed">>, B1),
  ?assertEqual(<<"main_server_error|{badmatch,3}">>, B2),
  stop(Pid).

without_api_address_router_is_used_test() ->
  Pid = start_notifier([{ok, 200}], #{api_host => undefined}),
  mainApiNotifier:ack(Pid, "received_jsons_done"),
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual([], http_calls()),
  ?assertEqual([{"ackPy", <<"received_jsons_done">>}], router_calls()),
  stop(Pid).

caller_is_never_blocked_test() ->
  %% a hanging apiServer does not block the caster (mainGenserver)
  Pid = start_notifier([{sleep, 300, {ok, 200}}]),
  {Micros, ok} = timer:tc(fun() ->
      [mainApiNotifier:ack(Pid, "update_csv_done") || _ <- lists:seq(1, 5)], ok end),
  ?assert(Micros < 100000),
  unlink(Pid),
  exit(Pid, kill).

%% bytes_sent of the main server: the body of every delivered message (direct
%% POST), the term of a router fallback; nothing for a rejected message
delivered_bytes_are_counted_test() ->
  Test = self(),
  BytesFun = fun(Bytes) -> Test ! {bytes, Bytes} end,
  Pid = start_notifier([{ok, 200}, {ok, 400}], #{bytes_fun => BytesFun}),
  mainApiNotifier:ack(Pid, "update_csv_done"),
  mainApiNotifier:ack(Pid, "rejected"),
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual([byte_size(<<"update_csv_done">>)], bytes_counted()),
  stop(Pid),
  Fallback = start_notifier([{error, timeout}], #{bytes_fun => BytesFun}),
  mainApiNotifier:ack(Fallback, "update_csv_done"),
  ok = mainApiNotifier:sync(Fallback),
  ?assertEqual([erlang:external_size(<<"update_csv_done">>)], bytes_counted()),
  stop(Fallback).

bytes_counted() ->
  receive {bytes, N} -> [N | bytes_counted()] after 0 -> [] end.

%% direct path down: after a message went through the router, the next ones are
%% POSTed once (no retry, no backoff) before the router
after_a_fallback_next_messages_are_tried_once_test() ->
  flush_mailbox(),
  Pid = start_notifier([{error, econnrefused}], #{backoff_base_ms => 200, attempts => 3}),
  {Micros, ok} = timer:tc(fun() ->
      [mainApiNotifier:ack(Pid, E) || E <- ["update_csv_done", "update_phase_done", "start_casting_done"]],
      mainApiNotifier:sync(Pid) end),
  ?assertEqual(3 + 1 + 1, length(http_calls())),
  ?assertEqual([{"ackPy", <<"update_csv_done">>}, {"ackPy", <<"update_phase_done">>}, {"ackPy", <<"start_casting_done">>}],
               router_calls()),
  ?assertMatch([{fallback, ack, _}, {fallback, ack, _}, {fallback, ack, _}], reports()),
  %% only the first message waited for the backoffs (200 + 400 ms)
  ?assert(Micros < 1500000),
  stop(Pid).

%% an answer of the apiServer (2xx or 4xx) brings back every attempt
direct_path_recovers_after_an_answer_test_() ->
  [{"2xx", ?_test(recovers({ok, 200}, sent))}, {"4xx", ?_test(recovers({ok, 400}, rejected))}].

recovers(Answer, Outcome) ->
  E = {error, econnrefused},
  flush_mailbox(),
  Pid = start_notifier([E, E, E, Answer, E, {ok, 200}], #{attempts => 3}),
  [mainApiNotifier:ack(Pid, Ev) || Ev <- ["a", "b", "c"]],
  ok = mainApiNotifier:sync(Pid),
  Bodies = [B || {_, _, _, B, _, _} <- http_calls()],
  %% a: 3 attempts then the router; b: one attempt, answered; c: retried again (2 attempts)
  ?assertEqual([<<"a">>, <<"a">>, <<"a">>, <<"b">>, <<"c">>, <<"c">>], Bodies),
  ?assertEqual([{"ackPy", <<"a">>}], router_calls()),
  [{fallback, ack, _}, Second, {sent, ack}] = reports(),
  ?assertEqual(Outcome, element(1, Second)),
  stop(Pid).

%% the seq of an ack sent once in the down state is still its own
down_state_keeps_ack_seqs_test() ->
  flush_mailbox(),
  Pid = start_notifier([{error, timeout}], #{attempts => 3}),
  [mainApiNotifier:ack(Pid, Ev) || Ev <- ["a", "b"]],
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual(["100", "100", "100", "101"], [header("x-nerl-ack-seq", H) || {_, H, _, _, _, _} <- http_calls()]),
  stop(Pid).

%% an apiServer that restarts within the budget gets the message: refused
%% connections are retried with a capped backoff, nothing goes through the router
outage_shorter_than_the_budget_loses_nothing_test() ->
  flush_mailbox(),
  E = {error, econnrefused},
  Pid = start_notifier([E, E, E, E, E, {ok, 200}], #{backoff_max_ms => 40}),
  mainApiNotifier:ack(Pid, "start_casting_done"),
  ok = mainApiNotifier:sync(Pid),
  Times = [T || {_, _, _, _, _, T} <- http_calls()],
  ?assertEqual(6, length(Times)),
  Waits = [B - A || {A, B} <- lists:zip(lists:droplast(Times), tl(Times))],
  ?assert(lists:last(Waits) >= 40),          % 10, 20, 40, 40, 40: capped
  ?assert(lists:last(Waits) < 80 * 2),
  ?assertEqual([], router_calls()),
  ?assertEqual([{sent, ack}], reports()),
  stop(Pid).

%% no attempt starts after the budget: a slow failure (hung apiServer, its
%% request timeout) is not repeated past it
no_retry_after_the_budget_test() ->
  flush_mailbox(),
  Pid = start_notifier([{sleep, 120, {error, timeout}}], #{budget_ms => 200}),
  mainApiNotifier:ack(Pid, "update_phase_done"),
  ok = mainApiNotifier:sync(Pid),
  ?assertEqual(2, length(http_calls())),      % 0 ms and ~130 ms; a third would start after 200 ms
  ?assertEqual([{"ackPy", <<"update_phase_done">>}], router_calls()),
  stop(Pid).

%% calls left in the mailbox of the test process by earlier tests
flush_mailbox() ->
  receive _ -> flush_mailbox() after 0 -> ok end.
