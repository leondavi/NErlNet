%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc /sendJsons uploads of the initiator:
%%%   - an upload goes to a private staging directory and replaces the
%%%     deployment files only once it is complete: a rejected upload leaves
%%%     the running session's JSONs and model files in place
%%%   - one upload at a time per node: a second concurrent one gets 409
%%%   - caps on the number of parts and on the total size (413)
%%% and GET /status of entities that stopped:
%%%   - entityFailures reasons hold no local paths
%%%   - an entity that stopped before the deployment was watched still marks
%%%     the health "degraded"
%%% @end
%%%-------------------------------------------------------------------
-module(sendJsonsUpload_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([start_link/1]).

-define(VARS, ["NERLNET_TOKEN", "NERLNET_TOKEN_FILE", "NERLNET_CONTROL_ALLOW",
               "NERLNET_UPLOAD_MAX_PARTS", "NERLNET_UPLOAD_MAX_TOTAL_MB"]).

%% entity of the mock deployments
start_link(_Args) -> spawn_link(fun() -> receive stop -> ok end end).

upload_test_() ->
  {setup, fun setup/0, fun cleanup/1,
   fun(_) ->
       {inorder,
        [{timeout, 60, {"rejected upload keeps the running session's files", fun rejected_keeps_files/0}},
         {timeout, 60, {"second concurrent upload: 409", fun concurrent_upload/0}},
         {timeout, 60, {"part and size caps: 413", fun caps/0}},
         {timeout, 60, {"a complete upload replaces the files and deploys", fun complete_upload/0}},
         {timeout, 60, {"entityFailures without local paths", fun failure_reason_without_paths/0}}]}
   end}.

setup() ->
  Env = nerl_test_runtime:setup(),
  Saved = [{V, os:getenv(V)} || V <- ?VARS],
  [os:unsetenv(V) || V <- ?VARS],
  logger:set_primary_config(level, emergency),
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  application:set_env(nerlnetApp, deploy_fun, fun(_) ->
      {ok, _} = nerlnetEntitiesSup:start_entity(uploadC1, ?MODULE, args),
      catch ?MODULE ! deployed, % the running test (register_me/0)
      {ok, []}
    end),
  {ok, Sup} = nerlnetApp_sup:start_link(#{device_ip => "127.0.0.1", port => 0, discovery => #{enabled => false}}),
  unlink(Sup),
  {Env, Saved, Sup}.

cleanup({Env, Saved, Sup}) ->
  exit(Sup, shutdown), timer:sleep(200),
  application:unset_env(nerlnetApp, deploy_fun),
  [case V of false -> os:unsetenv(K); _ -> os:putenv(K, V) end || {K, V} <- Saved],
  logger:set_primary_config(level, notice),
  nerl_test_runtime:cleanup(Env).

%% a running session with its JSONs and a staged model file
register_me() ->
  catch unregister(?MODULE),
  register(?MODULE, self()).

running_session() ->
  register_me(),
  JsonDir = nerl_paths:json_dir(),
  ok = filelib:ensure_dir(filename:join(JsonDir, "x")),
  ok = file:write_file(filename:join(JsonDir, "dc.json"), <<"{\"running\":1}">>),
  ok = file:write_file(filename:join(JsonDir, "conn.json"), <<"{}">>),
  Model = filename:join([nerl_paths:onnx_dir(), "abc", "model.onnx"]),
  ok = filelib:ensure_dir(Model),
  ok = file:write_file(Model, <<"weights">>),
  nerlnetInitiator ! {jsonAddress, {"dc", "conn"}},
  receive deployed -> ok after 5000 -> erlang:error(not_deployed) end,
  ok = wait_state(<<"running">>, 100),
  Model.

rejected_keeps_files() ->
  Model = running_session(),
  Port = port(),
  %% dc.json above its 16 MiB limit
  ?assertMatch({413, _}, post(Port, [file_part(<<"jsons/dc.json">>, binary:copy(<<" ">>, 16 * 1024 * 1024 + 1))])),
  %% no dc/conn at all
  ?assertMatch({400, _}, post(Port, [file_part(<<"onnx/models/def/m.onnx">>, <<"x">>)])),
  ?assertEqual({ok, <<"{\"running\":1}">>}, file:read_file(filename:join(nerl_paths:json_dir(), "dc.json"))),
  ?assertEqual({ok, <<"weights">>}, file:read_file(Model)),
  ?assertNot(filelib:is_regular(filename:join([nerl_paths:onnx_dir(), "def", "m.onnx"]))),
  ?assertEqual(<<"running">>, maps:get(<<"state">>, status())).

concurrent_upload() ->
  Port = port(),
  %% a slow upload: headers and the start of the body, the rest never comes
  {ok, S} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
  Head = iolist_to_binary(["--b0undary\r\nContent-Disposition: form-data; name=\"jsons/dc.json\"; filename=\"dc.json\"\r\n"
                           "Content-Type: application/json\r\n\r\n{"]),
  ok = gen_tcp:send(S, ["POST /sendJsons HTTP/1.1\r\nhost: x\r\ncontent-type: multipart/form-data; boundary=b0undary\r\n"
                        "content-length: 100000\r\n\r\n", Head]),
  timer:sleep(300),
  {Code, Body} = post(Port, [file_part(<<"jsons/dc.json">>, <<"{}">>), file_part(<<"jsons/conn.json">>, <<"{}">>)]),
  gen_tcp:close(S),
  ?assertEqual(409, Code),
  ?assertNotEqual(nomatch, binary:match(Body, <<"in progress">>)),
  %% the slot is free again once the first upload ended
  timer:sleep(300),
  ?assertMatch({400, _}, post(Port, [file_part(<<"onnx/models/def/m.onnx">>, <<"x">>)])).

caps() ->
  Port = port(),
  os:putenv("NERLNET_UPLOAD_MAX_PARTS", "3"),
  {413, Parts} = post(Port, [form_part(<<"f", (integer_to_binary(I))/binary>>, <<"v">>) || I <- lists:seq(1, 5)]),
  ?assertNotEqual(nomatch, binary:match(Parts, <<"parts">>)),
  os:unsetenv("NERLNET_UPLOAD_MAX_PARTS"),
  os:putenv("NERLNET_UPLOAD_MAX_TOTAL_MB", "1"),
  Big = binary:copy(<<"w">>, 600 * 1024),
  {413, Total} = post(Port, [file_part(<<"onnx/models/aaa/a.onnx">>, Big), file_part(<<"onnx/models/aaa/b.onnx">>, Big)]),
  ?assertNotEqual(nomatch, binary:match(Total, <<"1048576">>)),
  os:unsetenv("NERLNET_UPLOAD_MAX_TOTAL_MB"),
  ?assertEqual(<<"running">>, maps:get(<<"state">>, status())).

complete_upload() ->
  register_me(),
  Port = port(),
  ?assertMatch({200, _}, post(Port, [file_part(<<"jsons/dc.json">>, <<"{\"next\":2}">>),
                                    file_part(<<"jsons/conn.json">>, <<"{}">>),
                                    file_part(<<"onnx/models/xyz/n.onnx">>, <<"new">>)])),
  receive deployed -> ok after 5000 -> erlang:error(not_deployed) end,
  ok = wait_state(<<"running">>, 100),
  ?assertEqual({ok, <<"{\"next\":2}">>}, file:read_file(filename:join(nerl_paths:json_dir(), "dc.json"))),
  ?assertEqual({ok, <<"new">>}, file:read_file(filename:join([nerl_paths:onnx_dir(), "xyz", "n.onnx"]))),
  %% the models of the previous session are gone, so is the staging area of the upload
  ?assertNot(filelib:is_regular(filename:join([nerl_paths:onnx_dir(), "abc", "model.onnx"]))),
  ?assertEqual([], filelib:wildcard(filename:join([nerl_paths:runtime_dir(), "upload", "*"]))).

failure_reason_without_paths() ->
  [{_, Pid}] = nerlnetEntitiesSup:which_entities(),
  exit(Pid, {badmatch, {error, {enoent, "/Users/someone/private/model.onnx"}}}),
  timer:sleep(200),
  #{<<"health">> := <<"degraded">>, <<"entityFailures">> := [#{<<"reason">> := Reason}]} = status(),
  ?assertEqual(nomatch, binary:match(Reason, <<"/Users">>)),
  ?assertNotEqual(nomatch, binary:match(Reason, <<"enoent">>)),
  ok = nerlnetInitiator:reset().

%% an entity that stops before the initiator watches it (inside the deployment)
early_failure_test_() ->
  {setup,
   fun() ->
       Env = nerl_test_runtime:setup(),
       logger:set_primary_config(level, emergency),
       {ok, _} = application:ensure_all_started(cowboy),
       {ok, _} = application:ensure_all_started(inets),
       application:set_env(nerlnetApp, deploy_fun, fun(_) ->
           {ok, Pid} = nerlnetEntitiesSup:start_entity(earlyC1, ?MODULE, args),
           Ref = erlang:monitor(process, Pid),
           exit(Pid, kill),
           receive {'DOWN', Ref, process, Pid, _} -> ok end,
           {ok, [earlyC1]}
         end),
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
       {timeout, 30, fun() ->
           _ = port(),
           nerlnetInitiator ! {jsonAddress, {"dc", "conn"}},
           ok = wait_state(<<"running">>, 100),
           ?assertMatch(#{<<"health">> := <<"degraded">>, <<"entityFailures">> := [#{<<"entity">> := <<"earlyC1">>}]},
                        status())
       end}
   end}.

%%% helpers
form_part(Name, Value) ->
  ["--b0undary\r\nContent-Disposition: form-data; name=\"", Name, "\"\r\n\r\n", Value, "\r\n"].

file_part(Name, Value) ->
  ["--b0undary\r\nContent-Disposition: form-data; name=\"", Name, "\"; filename=\"", filename:basename(Name), "\"\r\n"
   "Content-Type: application/octet-stream\r\n\r\n", Value, "\r\n"].

post(Port, Parts) ->
  URL = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/sendJsons",
  {ok, {{_, Code, _}, _, Reply}} = httpc:request(post, {URL, [{"connection", "close"}], "multipart/form-data; boundary=b0undary",
                                                        iolist_to_binary([Parts, "--b0undary--\r\n"])},
                                                 [{timeout, 30000}], [{body_format, binary}]),
  {Code, Reply}.

status() ->
  {ok, {{_, 200, _}, _, Body}} = httpc:request(get, {"http://127.0.0.1:" ++ integer_to_list(port()) ++ "/status",
                                                     [{"connection", "close"}]}, [], [{body_format, binary}]),
  jsx:decode(Body, [return_maps]).

wait_state(_Want, 0) -> timeout;
wait_state(Want, N) ->
  case maps:get(<<"state">>, status()) of
    Want -> ok;
    _ -> timer:sleep(50), wait_state(Want, N - 1)
  end.

port() -> port(50).
port(0) -> erlang:error(initiator_not_listening);
port(N) ->
  case nerlnetInitiator:http_port() of
    0 -> timer:sleep(50), port(N - 1);
    P -> P
  end.
