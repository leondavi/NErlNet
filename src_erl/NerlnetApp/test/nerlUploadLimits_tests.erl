%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc /sendJsons size limits: a form field above 64 KiB and a dc.json
%%% above 16 MiB are refused with 413 without being buffered whole, and no
%%% partial file is left behind.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlUploadLimits_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

limits_test_() ->
  {setup,
   fun() ->
       Env = nerl_test_runtime:setup(),
       logger:set_primary_config(level, emergency),
       {ok, _} = application:ensure_all_started(cowboy),
       {ok, _} = application:ensure_all_started(inets),
       application:set_env(nerlnetApp, deploy_fun, fun(_) -> {error, not_in_this_test} end),
       {ok, Sup} = nerlnetApp_sup:start_link(#{device_ip => "127.0.0.1", port => 0, discovery => #{enabled => false}}),
       unlink(Sup),
       {Env, Sup}
   end,
   fun({Env, Sup}) ->
       exit(Sup, shutdown), timer:sleep(200),
       application:unset_env(nerlnetApp, deploy_fun),
       logger:set_primary_config(level, notice),
       nerl_test_runtime:cleanup(Env)
   end,
   fun(_) ->
       {timeout, 60, fun() ->
           Port = wait_port(50),
           ?assertMatch({413, _}, post(Port, form(<<"x">>, binary:copy(<<"A">>, 70 * 1024)))),
           {413, TooLarge} = post(Port, file(<<"jsons/dc.json">>, binary:copy(<<" ">>, 16 * 1024 * 1024 + 1))),
           ?assertNot(filelib:is_regular(filename:join(nerl_paths:json_dir(), "dc.json"))), % nothing left behind
           ?assertEqual([], filelib:wildcard(filename:join([nerl_paths:runtime_dir(), "upload", "*"]))),
           %% the reply names the file and the limit, never a path of this device
           Root = list_to_binary(nerl_paths:runtime_dir()),
           ?assertEqual(nomatch, binary:match(TooLarge, Root)),
           ?assertNotEqual(nomatch, binary:match(TooLarge, <<"dc.json">>)),
           ?assertNotEqual(nomatch, binary:match(TooLarge, <<"16777216">>)),
           {400, Refused} = post(Port, file(<<"/etc/passwd">>, <<"x">>)),
           ?assertEqual(nomatch, binary:match(Refused, Root)),
           %% a link in the runtime root: refused, the link target and the root are not shown
           Target = nerl_test_runtime:scratch_dir("nerl-upload-link"),
           Staging = filename:join(nerl_paths:runtime_dir(), "onnx"),
           _ = file:del_dir_r(Staging),
           ok = file:make_symlink(Target, Staging),
           {400, Linked} = post(Port, file(<<"onnx/models/abc/model.onnx">>, <<"x">>)),
           ok = file:delete(Staging),
           _ = file:del_dir_r(Target),
           ?assertEqual(nomatch, binary:match(Linked, Root)),
           %% small fields are still read (and the missing files reported)
           ?assertMatch({400, <<"missing dc/conn json files">>}, post(Port, form(<<"x">>, <<"small">>)))
       end}
   end}.

form(Name, Value) ->
  ["--b0undary\r\nContent-Disposition: form-data; name=\"", Name, "\"\r\n\r\n", Value, "\r\n--b0undary--\r\n"].

file(Name, Value) ->
  ["--b0undary\r\nContent-Disposition: form-data; name=\"", Name, "\"; filename=\"dc.json\"\r\n"
   "Content-Type: application/json\r\n\r\n", Value, "\r\n--b0undary--\r\n"].

post(Port, Body) ->
  URL = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/sendJsons",
  {ok, {{_, Code, _}, _, Reply}} = httpc:request(post, {URL, [{"connection", "close"}], "multipart/form-data; boundary=b0undary",
                                                        iolist_to_binary(Body)}, [{timeout, 30000}], [{body_format, binary}]),
  {Code, Reply}.

wait_port(0) -> erlang:error(initiator_not_listening);
wait_port(N) ->
  case nerlnetInitiator:http_port() of
    0 -> timer:sleep(50), wait_port(N - 1);
    P -> P
  end.
