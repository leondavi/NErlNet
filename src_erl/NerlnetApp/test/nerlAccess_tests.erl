%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc nerlAccess: the control routes of the initiator (/sendJsons, /reset,
%%% /session/end) need the shared token and an allowed source when they are
%%% configured; read-only routes stay open; nothing changes when neither is set.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlAccess_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

parse_allow_test_() ->
  [?_assertEqual({ok, any}, nerlAccess:parse_allow("any")),
   ?_assertEqual({ok, private}, nerlAccess:parse_allow(" Private ")),
   ?_assertEqual({ok, [{{10, 0, 0, 0}, 24}, {{192, 168, 1, 7}, 32}]}, nerlAccess:parse_allow("10.0.0.0/24, 192.168.1.7")),
   ?_assertEqual({error, "10.0.0.0/33"}, nerlAccess:parse_allow("10.0.0.0/33")),
   ?_assertEqual({error, "host"}, nerlAccess:parse_allow("host"))].

source_allowed_test_() ->
  {ok, Nets} = nerlAccess:parse_allow("10.0.0.0/24,127.0.0.1"),
  [?_assert(nerlAccess:source_allowed({10, 0, 0, 77}, Nets)),
   ?_assertNot(nerlAccess:source_allowed({10, 0, 1, 1}, Nets)),
   ?_assert(nerlAccess:source_allowed({0, 0, 0, 0, 0, 0, 0, 1}, Nets)), % ::1 is loopback
   ?_assert(nerlAccess:source_allowed({0, 0, 0, 0, 0, 16#ffff, 16#0a00, 16#0005}, Nets)), % ::ffff:10.0.0.5
   ?_assert(nerlAccess:source_allowed({8, 8, 8, 8}, any)),
   ?_assertNot(nerlAccess:source_allowed({8, 8, 8, 8}, private)),
   ?_assert(nerlAccess:source_allowed({192, 168, 3, 4}, private))].

check_test_() ->
  {setup,
   fun() -> Old = {os:getenv("NERLNET_TOKEN"), os:getenv("NERLNET_CONTROL_ALLOW")},
            os:unsetenv("NERLNET_CONTROL_ALLOW"), os:putenv("NERLNET_TOKEN", "s3cret"),
            logger:set_primary_config(level, emergency), Old end,
   fun({T, A}) -> restore("NERLNET_TOKEN", T), restore("NERLNET_CONTROL_ALLOW", A),
                  logger:set_primary_config(level, notice) end,
   [?_assertEqual(ok, nerlAccess:check({10, 0, 0, 1}, <<"s3cret">>, <<"/reset">>)),
    ?_assertEqual({deny, 401, <<"token_required">>}, nerlAccess:check({10, 0, 0, 1}, undefined, <<"/reset">>)),
    ?_assertEqual({deny, 401, <<"token_required">>}, nerlAccess:check({10, 0, 0, 1}, <<"s3creT">>, <<"/reset">>)),
    ?_assertEqual([{"x-nerl-token", "s3cret"}], nerlAccess:token_headers())]}.

%% the initiator over HTTP: token required on /reset and /sendJsons, /status open
http_test_() ->
  {setup,
   fun() ->
       Env = nerl_test_runtime:setup(),
       Old = os:getenv("NERLNET_TOKEN"),
       os:putenv("NERLNET_TOKEN", "s3cret"),
       logger:set_primary_config(level, emergency),
       {ok, _} = application:ensure_all_started(cowboy),
       {ok, _} = application:ensure_all_started(inets),
       application:set_env(nerlnetApp, deploy_fun, fun(_) -> {error, not_in_this_test} end),
       {ok, Sup} = nerlnetApp_sup:start_link(#{device_ip => "127.0.0.1", port => 0, discovery => #{enabled => false}}),
       unlink(Sup),
       {Env, Old, Sup}
   end,
   fun({Env, Old, Sup}) ->
       exit(Sup, shutdown), timer:sleep(200),
       application:unset_env(nerlnetApp, deploy_fun),
       restore("NERLNET_TOKEN", Old),
       logger:set_primary_config(level, notice),
       nerl_test_runtime:cleanup(Env)
   end,
   fun(_) ->
       fun() ->
           Port = wait_port(50),
           ?assertMatch({401, _}, post(Port, "/reset", [])),
           ?assertMatch({200, _}, post(Port, "/reset", [{"x-nerl-token", "s3cret"}])),
           ?assertMatch({401, _}, post(Port, "/sendJsons", [])),
           ?assertMatch({401, _}, post(Port, "/session/end", [{"x-nerl-token", "wrong"}])),
           ?assertMatch({200, _}, post(Port, "/session/end", [{"x-nerl-token", "s3cret"}])),
           {ok, {{_, StatusCode, _}, _, _}} = httpc:request(get, {url(Port, "/status"), [{"connection", "close"}]}, [], []),
           ?assertEqual(200, StatusCode)
       end
   end}.

wait_port(0) -> erlang:error(initiator_not_listening);
wait_port(N) ->
  case nerlnetInitiator:http_port() of
    0 -> timer:sleep(50), wait_port(N - 1);
    P -> P
  end.

url(Port, Path) -> "http://127.0.0.1:" ++ integer_to_list(Port) ++ Path.

post(Port, Path, Headers) ->
  {ok, {{_, Code, _}, _, Body}} = httpc:request(post, {url(Port, Path), [{"connection", "close"} | Headers], "text/plain", <<>>},
                                                [{timeout, 10000}], [{body_format, binary}]),
  {Code, Body}.

restore(Var, false) -> os:unsetenv(Var);
restore(Var, Value) -> os:putenv(Var, Value).

%% NERLNET_TOKEN_FILE: a configured file must never turn the check off. An
%% empty file, or one whose first line is blank, refuses every control request
%% (it used to disable the token); a secret with bytes that are not UTF-8 is
%% compared as bytes (string:trim raised badarg on it: 500 on every request
%% and token_headers/0 crashed the main server's resets); a secret longer
%% than 256 bytes is compared whole (it was cut: the full secret got 401).
token_file_test_() ->
  {setup,
   fun() ->
       Old = {os:getenv("NERLNET_TOKEN"), os:getenv("NERLNET_TOKEN_FILE"), os:getenv("NERLNET_CONTROL_ALLOW")},
       os:unsetenv("NERLNET_TOKEN"), os:unsetenv("NERLNET_CONTROL_ALLOW"),
       logger:set_primary_config(level, emergency),
       Dir = nerl_test_runtime:scratch_dir("nerl-access-token"),
       {Old, Dir}
   end,
   fun({{T, F, A}, Dir}) ->
       restore("NERLNET_TOKEN", T), restore("NERLNET_TOKEN_FILE", F), restore("NERLNET_CONTROL_ALLOW", A),
       logger:set_primary_config(level, notice),
       file:del_dir_r(Dir)
   end,
   fun({_Old, Dir}) ->
       File = filename:join(Dir, "token"),
       Use = fun(Bytes) -> ok = file:write_file(File, Bytes), ok = file:change_mode(File, 8#600),
                           os:putenv("NERLNET_TOKEN_FILE", File) end,
       IP = {10, 0, 0, 1},
       Long = binary:copy(<<"k">>, 300),
       [fun() -> Use(<<>>),
                 ?assertMatch({deny, 401, _}, nerlAccess:check(IP, undefined, <<"/reset">>)),
                 ?assertMatch({deny, 401, _}, nerlAccess:check(IP, <<>>, <<"/reset">>)) end,
        fun() -> Use(<<"\n\nsecret\n">>),
                 ?assertMatch({deny, 401, _}, nerlAccess:check(IP, undefined, <<"/reset">>)) end,
        fun() -> Use(<<"   \n">>),
                 ?assertMatch({deny, 401, _}, nerlAccess:check(IP, undefined, <<"/reset">>)) end,
        fun() -> Use(<<255, 1, "abc", 200, "\n">>),
                 ?assertEqual(ok, nerlAccess:check(IP, <<255, 1, "abc", 200>>, <<"/reset">>)),
                 ?assertMatch({deny, 401, _}, nerlAccess:check(IP, <<"abc">>, <<"/reset">>)),
                 ?assertEqual([{"x-nerl-token", [255, 1, $a, $b, $c, 200]}], nerlAccess:token_headers()) end,
        fun() -> Use(<<"  s3cret \r\n">>),
                 ?assertEqual(ok, nerlAccess:check(IP, <<"s3cret">>, <<"/reset">>)) end,
        fun() -> Use(<<Long/binary, "\n">>),
                 ?assertEqual(ok, nerlAccess:check(IP, Long, <<"/reset">>)),
                 ?assertMatch({deny, 401, _}, nerlAccess:check(IP, binary:part(Long, 0, 256), <<"/reset">>)) end,
        fun() -> os:putenv("NERLNET_TOKEN_FILE", filename:join(Dir, "missing")),
                 ?assertMatch({deny, 401, _}, nerlAccess:check(IP, <<0>>, <<"/reset">>)) end,
        %% a token file that others can read is reported (it still works)
        fun() -> Use(<<"s3cret\n">>), ok = file:change_mode(File, 8#644),
                 ?assertNot(nerlAccess:private_file(File)),
                 ok = file:change_mode(File, 8#600),
                 ?assert(nerlAccess:private_file(File)) end]
   end}.

%% an environment token of blanks is not a token: the file is used
blank_env_token_test() ->
  Old = {os:getenv("NERLNET_TOKEN"), os:getenv("NERLNET_TOKEN_FILE")},
  Dir = nerl_test_runtime:scratch_dir("nerl-access-blank"),
  File = filename:join(Dir, "token"),
  try
    logger:set_primary_config(level, emergency),
    ok = file:write_file(File, <<"fromfile\n">>), ok = file:change_mode(File, 8#600),
    os:putenv("NERLNET_TOKEN", "   "), os:putenv("NERLNET_TOKEN_FILE", File),
    ?assertEqual(<<"fromfile">>, nerlAccess:token())
  after
    restore("NERLNET_TOKEN", element(1, Old)), restore("NERLNET_TOKEN_FILE", element(2, Old)),
    logger:set_primary_config(level, notice),
    file:del_dir_r(Dir)
  end.
