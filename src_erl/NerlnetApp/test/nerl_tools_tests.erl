%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerl_tools: /sendJsons upload destinations
%%% (safe_upload_path/1, multipart/2 through a cowboy listener) and the
%%% bounded zlib inflate of remote input (bounded_inflate/2).
%%% The upload tests use their own <staging dir>/eunit<N> directories and
%%% remove them; nothing else under /tmp/nerlnet is touched.
%%% @end
%%%-------------------------------------------------------------------
-module(nerl_tools_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([init/2]). % cowboy handler of the multipart test

-include("../src/nerl_tools.hrl").

-define(ONNX_DIR, ?ONNX_MODELS_BASE_DIR).
-define(TORCH_DIR, ?TORCH_MODELS_BASE_DIR).
-define(BOUNDARY, <<"------NerlnetFormBoundaryEunit">>).

%%% ------------------------------------------------------------------
%%% safe_upload_path/1
%%% ------------------------------------------------------------------

%% what the apiServer (definitions.py, networkComponents.py) and nerlnetDeploy send
upload_known_destinations_test_() ->
  Accepted = ["/tmp/nerlnet/jsons/dc.json",
              <<"/tmp/nerlnet/jsons/conn.json">>,
              ?TORCH_DIR ++ "torchsha1/synthetic_torch_example.pt",
              ?TORCH_DIR ++ "sha2/model.pth",
              ?ONNX_DIR ++ "onnxmlpfp32/synthetic_mlp.onnx",
              ?ONNX_DIR ++ "onnxmlpmatchfp16/synthetic_mlp_fp16.onnx",
              ?ONNX_DIR ++ "onnxmlptrainable/training_model.onnx",
              ?ONNX_DIR ++ "onnxmlptrainable/checkpoint",
              ?ONNX_DIR ++ "onnxmlptrainable/training_model.onnx.data",
              ?ONNX_DIR ++ "sha3/weights.CKPT",
              ?ONNX_DIR ++ "sha3/meta.json"],
  [?_assertEqual({ok, to_list(P)}, nerl_tools:safe_upload_path(P)) || P <- Accepted].

%% paths the former rule accepted (anything under /tmp/nerlnet/) or rewrote
%% into the jsons dir: refused now, with the reason
upload_rejected_destinations_test_() ->
  Long = lists:duplicate(129, $a) ++ ".onnx",
  Rejected = [{"/tmp/nerlnet/logs/start/nerlnet_start.log", not_an_upload_destination},
              {"/tmp/nerlnet/jsons/other.json", not_an_upload_destination},
              {"/tmp/nerlnet/run/tmpData.csv", not_an_upload_destination},
              {"/tmp/nerlnet/onnx/models/model.onnx", {not_an_upload_destination, expected_staging_dir_sha_file}},
              {"/tmp/nerlnet/onnx/models/sha/sub/model.onnx", {not_an_upload_destination, expected_staging_dir_sha_file}},
              {"/tmp/nerlnet/onnx/models/../model.onnx", hidden_or_relative_name},
              {"/tmp/nerlnet/onnx/models/../../jsons/dc.json", {not_an_upload_destination, expected_staging_dir_sha_file}},
              {"/tmp/nerlnet/onnx/models/sha/.model.onnx", hidden_or_relative_name},
              {"/tmp/nerlnet/onnx/models/sha/run.sh", {extension_not_allowed, [".json", ".pt", ".pth", ".onnx", ".ckpt", ".data"]}},
              {"/tmp/nerlnet/torch/models/pt/sha/model", {extension_not_allowed, [".json", ".pt", ".pth", ".onnx", ".ckpt", ".data"]}},
              {"/tmp/nerlnet/onnx/models/sha/a b.onnx", {bad_characters, "[A-Za-z0-9._-]"}},
              {"/tmp/nerlnet/onnx/models/sha/" ++ Long, {name_too_long, 128}},
              {"/tmp/nerlnet/onnx/models//model.onnx", empty_name},
              {"/etc/passwd", not_an_upload_destination},
              {"dc.json", not_an_upload_destination},
              {"", not_an_upload_destination}],
  [?_assertEqual({error, {upload_path_rejected, P, Why}}, nerl_tools:safe_upload_path(P)) || {P, Why} <- Rejected].

%% a symlink planted in world writable /tmp is never followed: neither a
%% staging sub directory nor the destination file itself
upload_symlink_is_refused_test() ->
  Target = make_private_dir(),
  LinkDir = ?ONNX_DIR ++ unique("eunitlink"),
  RealDir = ?ONNX_DIR ++ unique("eunitreal"),
  try
    ok = filelib:ensure_dir(LinkDir),
    ok = file:make_symlink(Target, LinkDir),
    ok = file:make_dir(RealDir),
    ok = file:make_symlink(filename:join(Target, "victim.onnx"), RealDir ++ "/model.onnx"),
    ?assertEqual({error, {upload_path_rejected, LinkDir ++ "/model.onnx", {symlink, LinkDir}}},
                 nerl_tools:safe_upload_path(LinkDir ++ "/model.onnx")),
    ?assertEqual({error, {upload_path_rejected, RealDir ++ "/model.onnx", {symlink, RealDir ++ "/model.onnx"}}},
                 nerl_tools:safe_upload_path(RealDir ++ "/model.onnx")),
    ?assertEqual({ok, RealDir ++ "/other.onnx"}, nerl_tools:safe_upload_path(RealDir ++ "/other.onnx")),
    ?assertEqual({error, {symlink, LinkDir}}, nerl_tools:symlink_free(LinkDir ++ "/")),
    ?assertEqual({ok, []}, file:list_dir(Target))
  after
    file:delete(LinkDir),
    file:delete(RealDir ++ "/model.onnx"),
    file:del_dir(RealDir),
    file:del_dir(Target)
  end.

%%% ------------------------------------------------------------------
%%% multipart/2 (cowboy handler of this module)
%%% ------------------------------------------------------------------

%% accepted parts are written (temp file + rename, nothing left behind); a
%% rejected destination stops the upload with the reason (jsonHandler -> 400)
multipart_upload_test_() ->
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
        {"a bad destination is refused", fun() -> multipart_refuses(Port) end}]
   end}.

multipart_writes(Port) ->
  Dir = ?ONNX_DIR ++ unique("eunitup"),
  Model = binary:copy(<<"onnx\r\n--">>, 50000),
  try
    {200, Result} = post(Port, [{Dir ++ "/model.onnx", "model.onnx", Model},
                                {Dir ++ "/checkpoint", "checkpoint", <<"ckpt">>}]),
    ?assertEqual({ok, [Dir ++ "/model.onnx", Dir ++ "/checkpoint"]}, Result),
    ?assertEqual({ok, Model}, file:read_file(Dir ++ "/model.onnx")),
    ?assertEqual({ok, lists:sort(["model.onnx", "checkpoint"])}, sorted(file:list_dir(Dir))),
    %% a second upload replaces the files
    {200, _} = post(Port, [{Dir ++ "/checkpoint", "checkpoint", <<"new">>}]),
    ?assertEqual({ok, <<"new">>}, file:read_file(Dir ++ "/checkpoint")),
    ?assertEqual({ok, lists:sort(["model.onnx", "checkpoint"])}, sorted(file:list_dir(Dir)))
  after
    remove_dir(Dir)
  end.

multipart_refuses(Port) ->
  Dir = ?ONNX_DIR ++ unique("eunitbad"),
  try
    {400, Result} = post(Port, [{Dir ++ "/model.onnx", "model.onnx", <<"ok">>},
                                {"/tmp/nerlnet/logs/evil.json", "evil.json", <<"x">>},
                                {Dir ++ "/after.onnx", "after.onnx", <<"never">>}]),
    ?assertEqual({error, {upload_path_rejected, "/tmp/nerlnet/logs/evil.json", not_an_upload_destination}}, Result),
    ?assertNot(filelib:is_file("/tmp/nerlnet/logs/evil.json")),
    ?assertNot(filelib:is_file("/tmp/nerlnet/jsons/evil.json")), % no silent rewrite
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
to_list(B) when is_binary(B) -> binary_to_list(B);
to_list(L) -> L.

unique(Prefix) -> Prefix ++ integer_to_list(erlang:unique_integer([positive])).

sorted({ok, L}) -> {ok, lists:sort(L)};
sorted(Other) -> Other.

make_private_dir() ->
  Dir = "/tmp/" ++ unique("nerlnet_eunit_target"), % outside /tmp/nerlnet
  ok = filelib:ensure_dir(filename:join(Dir, "x")),
  Dir.

remove_dir(Dir) ->
  case file:list_dir(Dir) of
    {ok, Names} -> [file:delete(filename:join(Dir, N)) || N <- Names], file:del_dir(Dir);
    _ -> ok
  end.
