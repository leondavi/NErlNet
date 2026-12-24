%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Remote input of the main server port that used to crash
%%% mainGenserver (a temporary child: the crash ends the experiment) or to
%%% write unbounded log lines:
%%%   - statistics of an entity whose text is not a flat character list
%%%   - a lossFunctionBatch holding a report the results codec cannot encode
%%%   - an updateCSV piece that arrives while the sources are casting, and
%%%     any unknown request (the payload was logged whole with ~p)
%%% @end
%%%-------------------------------------------------------------------
-module(mainGenserverInput_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-export([log/2]). % logger handler of the capture

-define(HANDLER, mainGenserverInputTestsCapture).

input_test_() ->
  {foreach, fun setup/0, fun cleanup/1,
   [fun(Ctx) -> {"statistics text that is not a character list", fun() -> bad_statistics_text(Ctx) end} end,
    fun(Ctx) -> {"loss batch with a report of wrong types", fun() -> bad_loss_batch(Ctx) end} end,
    fun(Ctx) -> {"updateCSV while casting: bounded log", fun() -> csv_while_casting(Ctx) end} end,
    fun(Ctx) -> {"unknown cast: bounded log", fun() -> unknown_cast(Ctx) end} end]}.

setup() ->
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, none),
  G = digraph:new(),
  [digraph:add_vertex(G, V, {"127.0.0.1", P, dev}) || {V, P} <- [{mainServer, 1}, {r1, 2}, {c1, 3}, {s1, 4}, {apiServer, 9}]],
  [begin digraph:add_edge(G, A, B), digraph:add_edge(G, B, A) end || {A, B} <- [{mainServer, r1}, {r1, c1}, {r1, s1}, {r1, apiServer}]],
  Pid = mainGenserver:start_link({mainServer, [c1], 1, #{w1 => c1}, G, dev}),
  unlink(Pid),
  {Pid, G}.

cleanup({Pid, G}) ->
  catch gen_server:stop(Pid),
  nerlTransport:reset(),
  digraph:delete(G),
  _ = logger:remove_handler(?HANDLER),
  logger:set_primary_config(level, notice).

cast(Pid, Msg) -> gen_server:cast(Pid, Msg), _ = sys:get_state(Pid), ok.

bad_statistics_text({Pid, _G}) ->
  cast(Pid, {statistics, <<"getStatistics">>}),
  %% c1 is pending: its text is not a flat list of characters
  ok = actionHandler_dispatch(statistics, term_to_binary({c1, [not_a_char, {1}]}), Pid),
  cast(Pid, {statistics, term_to_binary({c1, [not_a_char, {1}]})}),
  [cast(Pid, {statistics, term_to_binary({E, "x:1:int#"})}) || E <- [r1, s1]],
  ?assert(is_process_alive(Pid)).

%% what the HTTP handler does with the body (it is forwarded when accepted)
actionHandler_dispatch(Action, Body, Pid) ->
  case actionHandler:dispatch(Action, Body, [Action, Pid]) of
    ok -> ok;
    {error, _} -> ok
  end.

bad_loss_batch({Pid, _G}) ->
  Bad = {"w1", "s1", {<<1, 2>>, float}, 1.0, "t", 1, 2}, % worker and source names are strings, not atoms
  cast(Pid, {lossFunctionBatch, term_to_binary([Bad])}),
  ?assert(is_process_alive(Pid)).

csv_while_casting({Pid, _G}) ->
  capture(),
  cast(Pid, {startCasting, <<"s1">>}),
  Data = binary:copy(<<"0123456789">>, 400000), % 4 MB piece
  cast(Pid, {initCSV, "1", "1", "s1", "w1", "training", "1", "float", Data}),
  ?assert(is_process_alive(Pid)),
  ?assert(max_logged_chars() < 100000).

unknown_cast({Pid, _G}) ->
  capture(),
  cast(Pid, {noSuchRequest, binary:copy(<<"x">>, 4000000)}),
  ?assert(is_process_alive(Pid)),
  ?assert(max_logged_chars() < 100000).

%%% log capture: every event of the main server, formatted like the default handler
capture() ->
  Self = self(),
  {ok, #{level := DefaultLevel}} = logger:get_handler_config(default),
  put(default_handler_level, DefaultLevel),
  ok = logger:set_handler_config(default, level, none), % measured, not printed
  logger:set_primary_config(level, all),
  ok = logger:add_handler(?HANDLER, ?MODULE, #{level => all, config => #{pid => Self}}),
  ok.

log(#{msg := Msg} = Event, #{config := #{pid := Pid}}) ->
  Text = try logger_formatter:format(Event, formatter_config()) % what the default handler writes
         catch _:_ -> io_lib:format("~p", [Msg])
         end,
  Pid ! {logged, iolist_size(Text)}.

formatter_config() ->
  case logger:get_handler_config(default) of
    {ok, #{formatter := {logger_formatter, Config}}} -> Config;
    _ -> #{}
  end.

max_logged_chars() ->
  logger:set_primary_config(level, none),
  ok = logger:set_handler_config(default, level, get(default_handler_level)),
  max_logged_chars(0).

max_logged_chars(Max) ->
  receive {logged, N} -> max_logged_chars(max(N, Max))
  after 200 -> Max
  end.
