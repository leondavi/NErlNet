%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Logging of the node: NERLNET_LOG_LEVEL sets one level for every
%%% module (unset: the entities log at info), NERLNET_LOG_FILE sends the log
%%% to a file that the node rotates (NERLNET_LOG_MAX_MB, NERLNET_LOG_FILES).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLogging_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(VARS, ["NERLNET_LOG_LEVEL", "NERLNET_LOG_FILE", "NERLNET_LOG_MAX_MB", "NERLNET_LOG_FILES"]).

log_level_test_() ->
  {setup, fun save/0, fun restore/1,
   [fun() -> os:unsetenv("NERLNET_LOG_LEVEL"), ?assertEqual(undefined, nerl_tools:log_level()) end,
    fun() -> os:putenv("NERLNET_LOG_LEVEL", " Warning "), ?assertEqual(warning, nerl_tools:log_level()) end,
    fun() -> os:putenv("NERLNET_LOG_LEVEL", "loud"), ?assertEqual(undefined, nerl_tools:log_level()) end,
    %% entities at info unless one level is set
    fun() ->
        os:unsetenv("NERLNET_LOG_LEVEL"),
        ok = nerl_tools:setup_logger(nerlLoggingTestsModule),
        ?assertEqual([{nerlLoggingTestsModule, info}], logger:get_module_level(nerlLoggingTestsModule)),
        logger:unset_module_level(nerlLoggingTestsModule)
    end]}.

log_file_test() ->
  Saved = save(),
  {ok, Handler} = logger:get_handler_config(default),
  %% other test modules silence the logger (primary level none); this test
  %% needs notice to reach the file, whatever ran before it
  #{level := PrimaryLevel} = logger:get_primary_config(),
  ok = logger:set_primary_config(level, notice),
  Dir = nerl_test_runtime:scratch_dir("nerl-log-test"),
  File = filename:join(Dir, "nerlnet.log"),
  try
    os:unsetenv("NERLNET_LOG_LEVEL"),
    os:putenv("NERLNET_LOG_FILE", File),
    os:putenv("NERLNET_LOG_MAX_MB", "2"),
    os:putenv("NERLNET_LOG_FILES", "3"),
    ok = nerl_tools:configure_logging(),
    {ok, #{module := logger_std_h, config := Config}} = logger:get_handler_config(default),
    ?assertMatch(#{type := file, file := File, max_no_bytes := 2097152, max_no_files := 3}, Config),
    logger:notice("nerlLogging_tests line"),
    ok = logger_std_h:filesync(default),
    {ok, Text} = file:read_file(File),
    ?assertNotEqual(nomatch, binary:match(Text, <<"nerlLogging_tests line">>))
  after
    _ = logger:remove_handler(default),
    ok = logger:add_handler(default, maps:get(module, Handler), maps:without([id, module], Handler)),
    restore(Saved),
    ok = logger:set_primary_config(level, PrimaryLevel),
    file:del_dir_r(Dir)
  end.

save() -> [{V, os:getenv(V)} || V <- ?VARS].

restore(Saved) ->
  [case Value of false -> os:unsetenv(V); _ -> os:putenv(V, Value) end || {V, Value} <- Saved],
  ok.

%% one log message is cut at ?LOG_MAX_MESSAGE_CHARS (65536) characters: a ~p of a
%% remote payload (a csv piece) used to be formatted and written whole
message_size_test() ->
  {ok, Handler} = logger:get_handler_config(default),
  try
    ok = nerl_tools:setup_logger(nerlLoggingTestsModule),
    {ok, #{formatter := {logger_formatter, FConfig}}} = logger:get_handler_config(default),
    ?assertEqual(65536, maps:get(max_size, FConfig)),
    Event = #{level => error, msg => {"payload ~p", [binary:copy(<<"0123456789">>, 400000)]},
              meta => #{time => logger:timestamp()}},
    ?assert(iolist_size(logger_formatter:format(Event, FConfig)) < 70000)
  after
    logger:unset_module_level(nerlLoggingTestsModule),
    ok = logger:set_handler_config(default, formatter, maps:get(formatter, Handler))
  end.
