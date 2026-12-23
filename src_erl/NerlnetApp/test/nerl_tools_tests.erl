%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerl_tools: /sendJsons upload destinations
%%% (safe_upload_path/1, multipart/2 through a cowboy listener) and the
%%% bounded zlib inflate of remote input (bounded_inflate/2).
%%% The upload tests run in a fresh runtime root (nerl_test_runtime,
%%% NERLNET_RUNTIME_DIR); the runtime root of the user is never touched.
%%% @end
%%%-------------------------------------------------------------------
-module(nerl_tools_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").

-export([init/2]). % cowboy handler of the multipart test

-include("../src/nerl_tools.hrl").

-define(ONNX_DIR, ?LOGICAL_ONNX_MODELS_DIR).   % logical "onnx/models/"
-define(TORCH_DIR, ?LOGICAL_TORCH_MODELS_DIR). % logical "torch/models/pt/"
-define(LEGACY, "/tmp/nerlnet/").              % prefix of earlier senders (namespace token)
-define(BOUNDARY, <<"------NerlnetFormBoundaryEunit">>).

uploads_test_() ->
  {setup, fun nerl_test_runtime:setup/0, fun nerl_test_runtime:cleanup/1,
   fun(Env) ->
       [{"known destinations", upload_known_destinations(Env)},
        {"refused destinations", upload_rejected_destinations()},
        {"symlinks are refused", fun() -> upload_symlink_is_refused(Env) end},
        {"multipart", multipart_upload(Env)}]
   end}.

%%% ------------------------------------------------------------------
%%% safe_upload_path/1
%%% ------------------------------------------------------------------

%% what the apiServer (definitions.py, networkComponents.py) and nerlnetDeploy
%% send: logical paths, or the legacy /tmp/nerlnet/ prefix, both mapped into
%% the runtime root
upload_known_destinations(Env) ->
  Root = nerl_test_runtime:root(Env),
  Logical = ["jsons/dc.json",
             "jsons/conn.json",
             ?TORCH_DIR ++ "torchsha1/synthetic_torch_example.pt",
             ?TORCH_DIR ++ "sha2/model.pth",
             ?ONNX_DIR ++ "onnxmlpfp32/synthetic_mlp.onnx",
             ?ONNX_DIR ++ "onnxmlpmatchfp16/synthetic_mlp_fp16.onnx",
             ?ONNX_DIR ++ "onnxmlptrainable/training_model.onnx",
             ?ONNX_DIR ++ "onnxmlptrainable/checkpoint",
             ?ONNX_DIR ++ "onnxmlptrainable/training_model.onnx.data",
             ?ONNX_DIR ++ "sha3/weights.CKPT",
             ?ONNX_DIR ++ "sha3/meta.json"],
  Cases = [{P, P} || P <- Logical] ++ [{?LEGACY ++ P, P} || P <- Logical] ++
          [{list_to_binary(?LEGACY ++ "jsons/conn.json"), "jsons/conn.json"},
           {<<"jsons/dc.json">>, "jsons/dc.json"}],
  [?_assertEqual({ok, Root ++ "/" ++ L}, nerl_tools:safe_upload_path(P)) || {P, L} <- Cases].

%% paths the former rule accepted (anything under /tmp/nerlnet/) or rewrote
%% into the jsons dir: refused now, with the reason
upload_rejected_destinations() ->
  Long = lists:duplicate(129, $a) ++ ".onnx",
  Ext = {extension_not_allowed, [".json", ".pt", ".pth", ".onnx", ".ckpt", ".data"]},
  Rejected0 = [{"logs/start/nerlnet_start.log", not_an_upload_destination},
               {"jsons/other.json", not_an_upload_destination},
               {"run/tmpData.csv", not_an_upload_destination},
               {"onnx/models/model.onnx", {not_an_upload_destination, expected_staging_dir_sha_file}},
               {"onnx/models/sha/sub/model.onnx", {not_an_upload_destination, expected_staging_dir_sha_file}},
               {"onnx/models/../model.onnx", hidden_or_relative_name},
               {"onnx/models/../../jsons/dc.json", {not_an_upload_destination, expected_staging_dir_sha_file}},
               {"onnx/models/sha/.model.onnx", hidden_or_relative_name},
               {"onnx/models/sha/run.sh", Ext},
               {"torch/models/pt/sha/model", Ext},
               {"onnx/models/sha/a b.onnx", {bad_characters, "[A-Za-z0-9._-]"}},
               {"onnx/models/sha/" ++ Long, {name_too_long, 128}},
               {"onnx/models//model.onnx", empty_name}],
  Rejected = Rejected0 ++ [{?LEGACY ++ P, Why} || {P, Why} <- Rejected0] ++
             [{"/etc/passwd", not_an_upload_destination},
              {"/var/tmp/nerlnet/jsons/dc.json", not_an_upload_destination}, % only the exact legacy prefix
              {"/tmp/nerlnet", not_an_upload_destination},
              {"/tmp/nerlnet/", not_an_upload_destination},
              {"../jsons/dc.json", not_an_upload_destination},
              {"jsons/../jsons/dc.json", not_an_upload_destination},
              {"./jsons/dc.json", not_an_upload_destination},
              {"dc.json", not_an_upload_destination},
              {"", not_an_upload_destination}],
  [?_assertEqual({error, {upload_path_rejected, P, Why}}, nerl_tools:safe_upload_path(P)) || {P, Why} <- Rejected].

%% a symlink planted in the runtime root is never followed: neither a
%% staging sub directory nor the destination file itself
upload_symlink_is_refused(Env) ->
  Root = nerl_test_runtime:root(Env),
  Target = nerl_test_runtime:scratch_dir("nerlnet-eunit-target"), % outside the runtime root
  LinkName = unique("eunitlink"),
  RealName = unique("eunitreal"),
  OnnxDir = nerl_paths:onnx_dir(),
  LinkDir = filename:join(OnnxDir, LinkName),
  RealDir = filename:join(OnnxDir, RealName),
  try
    ok = nerl_paths:ensure_private_dir(OnnxDir),
    ok = file:make_symlink(Target, LinkDir),
    ok = file:make_dir(RealDir),
    ok = file:make_symlink(filename:join(Target, "victim.onnx"), RealDir ++ "/model.onnx"),
    LinkField = ?ONNX_DIR ++ LinkName ++ "/model.onnx",
    ?assertEqual({error, {upload_path_rejected, LinkField, {symlink, LinkDir}}},
                 nerl_tools:safe_upload_path(LinkField)),
    RealField = ?LEGACY ++ ?ONNX_DIR ++ RealName ++ "/model.onnx",
    ?assertEqual({error, {upload_path_rejected, RealField, {symlink, RealDir ++ "/model.onnx"}}},
                 nerl_tools:safe_upload_path(RealField)),
    ?assertEqual({ok, RealDir ++ "/other.onnx"}, nerl_tools:safe_upload_path(?ONNX_DIR ++ RealName ++ "/other.onnx")),
    ?assertEqual({error, {symlink, LinkDir}}, nerl_tools:symlink_free(LinkDir ++ "/")),
    ?assertEqual({error, {not_under, Root}}, nerl_tools:symlink_free(Target)),
    ?assertEqual({ok, []}, file:list_dir(Target))
  after
    file:delete(LinkDir),
    file:delete(RealDir ++ "/model.onnx"),
    file:del_dir(RealDir),
    file:del_dir_r(Target)
  end.

%%% ------------------------------------------------------------------
%%% multipart/2 (cowboy handler of this module)
%%% ------------------------------------------------------------------

%% accepted parts are written (temp file + rename, nothing left behind); a
%% rejected destination stops the upload with the reason (jsonHandler -> 400)
multipart_upload(Env) ->
  {setup,
   fun() ->
       {ok, _} = application:ensure_all_started(cowboy),
       {ok, _} = application:ensure_all_started(inets),
       Routes = [{"/sendJsons", ?MODULE, []}],
       {ok, _} = cowboy:start_clear(?MODULE, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
       ranch:get_port(?MODULE)
   end,
   fun(_Port) -> cowboy:stop_listener(?MODULE) end,
   fun(Port) ->
       [{"staged model files are written", fun() -> multipart_writes(Port) end},
        {"the staging dirs are private", fun() -> multipart_private_dirs(Port, Env) end},
        {"a bad destination is refused", fun() -> multipart_refuses(Port, Env) end}]
   end}.

multipart_writes(Port) ->
  Name = unique("eunitup"),
  Field = ?ONNX_DIR ++ Name,
  Dir = filename:join(nerl_paths:onnx_dir(), Name),
  Model = binary:copy(<<"onnx\r\n--">>, 50000),
  try
    {200, Result} = post(Port, [{Field ++ "/model.onnx", "model.onnx", Model},
                                {?LEGACY ++ Field ++ "/checkpoint", "checkpoint", <<"ckpt">>}]),
    ?assertEqual({ok, [Dir ++ "/model.onnx", Dir ++ "/checkpoint"]}, Result),
    ?assertEqual({ok, Model}, file:read_file(Dir ++ "/model.onnx")),
    ?assertEqual({ok, lists:sort(["model.onnx", "checkpoint"])}, sorted(file:list_dir(Dir))),
    %% a second upload replaces the files
    {200, _} = post(Port, [{Field ++ "/checkpoint", "checkpoint", <<"new">>}]),
    ?assertEqual({ok, <<"new">>}, file:read_file(Dir ++ "/checkpoint")),
    ?assertEqual({ok, lists:sort(["model.onnx", "checkpoint"])}, sorted(file:list_dir(Dir)))
  after
    remove_dir(Dir)
  end.

%% every directory created for an upload is mode 0700; a staging dir that is
%% group writable refuses the upload
multipart_private_dirs(Port, Env) ->
  Root = nerl_test_runtime:root(Env),
  Name = unique("eunitpriv"),
  Dir = filename:join(nerl_paths:torch_dir(), Name),
  try
    {200, _} = post(Port, [{?TORCH_DIR ++ Name ++ "/model.pt", "model.pt", <<"pt">>}]),
    [?assertEqual(8#700, mode(D)) || D <- [Root, Root ++ "/torch", Root ++ "/torch/models", nerl_paths:torch_dir(), Dir]],
    ok = file:change_mode(Dir, 8#770),
    {400, Result} = post(Port, [{?TORCH_DIR ++ Name ++ "/other.pt", "other.pt", <<"pt">>}]),
    ?assertMatch({error, {upload_write_failed, _, {group_or_other_writable, Dir}}}, Result),
    ?assertNot(filelib:is_file(Dir ++ "/other.pt"))
  after
    _ = file:change_mode(Dir, 8#700),
    remove_dir(Dir)
  end.

multipart_refuses(Port, Env) ->
  Root = nerl_test_runtime:root(Env),
  Name = unique("eunitbad"),
  Dir = filename:join(nerl_paths:onnx_dir(), Name),
  try
    {400, Result} = post(Port, [{?ONNX_DIR ++ Name ++ "/model.onnx", "model.onnx", <<"ok">>},
                                {"/tmp/nerlnet/logs/evil.json", "evil.json", <<"x">>},
                                {?ONNX_DIR ++ Name ++ "/after.onnx", "after.onnx", <<"never">>}]),
    ?assertEqual({error, {upload_path_rejected, "/tmp/nerlnet/logs/evil.json", not_an_upload_destination}}, Result),
    ?assertNot(filelib:is_file(Root ++ "/logs/evil.json")),
    ?assertNot(filelib:is_file(Root ++ "/jsons/evil.json")), % no silent rewrite
    ?assertNot(filelib:is_file(Dir ++ "/after.onnx"))
  after
    remove_dir(Dir)
  end.

%% cowboy handler: nerl_tools:multipart/2 result as the reply (term_to_binary)
init(Req0, State) ->
  {Code, Result, Req1} = case nerl_tools:multipart(Req0, []) of
                           {error, Reason, Req} -> {400, {error, Reason}, Req};
                           {Req, Data} -> {200, {ok, Data}, Req}
                         end,
  {ok, cowboy_req:reply(Code, #{}, term_to_binary(Result), Req1), State}.

post(Port, Files) ->
  Body = nerlMultipart:build(?BOUNDARY, [], Files),
  URL = "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/sendJsons",
  {ok, {{_, Code, _}, _, Reply}} = httpc:request(post, {URL, [], nerlMultipart:content_type(?BOUNDARY), Body},
                                                 [{timeout, 10000}], [{body_format, binary}]),
  {Code, binary_to_term(Reply)}.

%%% ------------------------------------------------------------------
%%% bounded_inflate/2
%%% ------------------------------------------------------------------

bounded_inflate_test() ->
  Data = binary:copy(<<"1,2,3\n">>, 1000),
  ?assertEqual({ok, Data}, nerl_tools:bounded_inflate(zlib:compress(Data), byte_size(Data))),
  ?assertEqual({ok, <<>>}, nerl_tools:bounded_inflate(zlib:compress(<<>>), 1)),
  ?assertEqual({error, too_large}, nerl_tools:bounded_inflate(zlib:compress(Data), byte_size(Data) - 1)).

%% 8 MB of zeros in a few KB: the output stops at the bound
bounded_inflate_zip_bomb_test() ->
  Bomb = zlib:compress(binary:copy(<<0>>, 8 * 1024 * 1024)),
  ?assert(byte_size(Bomb) < 64 * 1024),
  ?assertEqual({error, too_large}, nerl_tools:bounded_inflate(Bomb, 1024 * 1024)),
  ?assertMatch({ok, <<0:64, _/binary>>}, nerl_tools:bounded_inflate(Bomb, 16 * 1024 * 1024)).

%% corrupt and truncated streams are errors, never exceptions
bounded_inflate_bad_input_test() ->
  Z = zlib:compress(binary:copy(<<"abc">>, 10000)),
  ?assertMatch({error, {bad_zlib, _}}, nerl_tools:bounded_inflate(<<"not zlib">>, 1000)),
  ?assertMatch({error, {bad_zlib, _}}, nerl_tools:bounded_inflate(binary:part(Z, 0, byte_size(Z) div 2), 100000)),
  ?assertMatch({error, {bad_zlib, _}}, nerl_tools:bounded_inflate(<<>>, 1000)).

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
unique(Prefix) -> Prefix ++ integer_to_list(erlang:unique_integer([positive])).

sorted({ok, L}) -> {ok, lists:sort(L)};
sorted(Other) -> Other.

mode(Path) ->
  {ok, #file_info{mode = Mode}} = file:read_link_info(Path),
  Mode band 8#777.

remove_dir(Dir) ->
  case file:list_dir(Dir) of
    {ok, Names} -> [file:delete(filename:join(Dir, N)) || N <- Names], file:del_dir(Dir);
    _ -> ok
  end.
