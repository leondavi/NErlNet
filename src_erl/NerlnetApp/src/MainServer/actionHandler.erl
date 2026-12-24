%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2020, Nerlnet
%%% @doc Actions received by the main server (apiServer requests, results
%%% and statistics of the entities).
%%%
%%% init/2 reads the whole body, dispatch/3 forwards it to mainGenserver
%%% (200 on success, 400 for an unknown action or a malformed body).
%%% clientsPhaseUpdate negotiates the results format of the phase: the
%%% apiServer asks with the header x-nerl-results: nres1, the reply carries
%%% the format that will be used (x-nerl-results: nres1 | json). The header
%%% x-nerl-results-tag (decimal u32, not 0) names the phase run: it is written
%%% into every NRES chunk of the phase and echoed in the reply; absent means
%%% tag 0 (older apiServer), any other value is refused (400).
%%% clientsPhaseUpdate and startCasting are answered 409 (body "Busy: <why>")
%%% when the main server would refuse them (mainGenserver:busy/2): a phase
%%% update while the sources cast, a startCasting the server would drop. The
%%% requester gets an error at once instead of waiting for an ack that never comes.
%%% @end
%%% Created : 31. Dec 2020 4:41 AM
%%%-------------------------------------------------------------------
-module(actionHandler).
-author("kapelnik").
-behavior(application).

-include("../nerl_tools.hrl").
-include("mainServerDefs.hrl").

-export([init/2, dispatch/3, results_tag/1, start/2, stop/1]).

init(Req0, State = [clientsPhaseUpdate, MainGenserverPid]) ->
  {Req1, Body} = nerl_tools:read_full_body(Req0),
  Requested = nerlResultsCodec:requested_format(cowboy_req:header(?NERL_RESULTS_HEADER_BIN, Req1)),
  Format = nerlResultsCodec:resolve_format(Requested, nerlSettings:get([results, format], auto)),
  Update = case results_tag(cowboy_req:header(?NERL_RESULTS_TAG_HEADER_BIN, Req1)) of
             {ok, Tag} ->
               case phase_update(Body, #{results_format => Format, results_tag => Tag}, State) of
                 ok -> {ok, Tag};
                 Error -> Error
               end;
             Error -> Error
           end,
  Req = case Update of
          {ok, Tag2} ->
            TagHeader = case Tag2 of
                          0 -> #{};
                          _ -> #{?NERL_RESULTS_TAG_HEADER_BIN => integer_to_binary(Tag2)}
                        end,
            cowboy_req:reply(200, TagHeader#{<<"content-type">> => <<"text/plain">>,
                                             ?NERL_RESULTS_HEADER_BIN => atom_to_binary(Format)}, <<"OK">>, Req1);
          {error, Reason} ->
            ?LOG_WARNING("Main server action clientsPhaseUpdate rejected: ~p", [Reason]),
            Code = error_code(Reason),
            cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, reply_body(Code, Reason), Req1)
        end,
  {ok, Req, MainGenserverPid};

init(Req0, [Action, MainGenserverPid] = State) when Action =:= restart; Action =:= saveModels; Action =:= loadModels ->
  %% restart resets every device, saveModels / loadModels write / read files on them: control requests
  case nerlAccess:check(Req0) of
    ok -> action(Req0, State);
    {deny, Code, Why} ->
      {ok, cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, Why, Req0), MainGenserverPid}
  end;
init(Req0, State) -> action(Req0, State).

action(Req0, State = [Action, MainGenserverPid]) ->
  {Req1, Body} = nerl_tools:read_full_body(Req0), % no 8 MB truncation
  {Code, ReplyBody} = case dispatch(Action, Body, State) of
                        ok -> {200, reply_body(200, ok)};
                        {error, Reason} ->
                          ?LOG_WARNING("Main server action ~p rejected: ~p", [Action, Reason]),
                          {error_code(Reason), reply_body(error_code(Reason), Reason)}
                      end,
  Req = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, ReplyBody, Req1),
  {ok, Req, MainGenserverPid}.

-spec dispatch(atom(), binary(), list()) -> ok | {error, term()}.
dispatch(clientsPhaseUpdate, Body, State) -> % no negotiation: legacy json results, no tag
  phase_update(Body, #{results_format => json, results_tag => 0}, State);
dispatch(Action, Body, [_Action, Pid]) ->
  case lists:member(Action, [clientsTraining, clientsPredict, lossFunction, lossFunctionBatch, predictRes, statistics,
                             startCasting, stopCasting, restart, saveModels, loadModels, modelsCheckpointDone]) of
    true ->
      case valid_body(Action, Body) of
        true -> cast_unless_busy(Action, Pid, {Action, Body});
        false -> {error, {bad_body, Action}}
      end;
    false -> {error, {unknown_action, Action}}
  end.

%% The phase is turned into an atom by mainGenserver: only the two phases pass
%% (a remote request must not create atoms nor leave the apiServer waiting for
%% an update_phase_done that never comes).
phase_update(Body, PhaseOpts, [_Action, Pid]) when Body =:= ?PHASE_TRAINING_BIN; Body =:= ?PHASE_PREDICTION_BIN ->
  cast_unless_busy(clientsPhaseUpdate, Pid, {clientsPhaseUpdate, Body, PhaseOpts});
phase_update(_Body, _PhaseOpts, _State) ->
  {error, {bad_body, clientsPhaseUpdate}}.

%% @doc Value of the x-nerl-results-tag header: undefined (no header) is tag 0,
%% otherwise a decimal integer in 1..2^32-1.
-spec results_tag(binary() | undefined) -> {ok, non_neg_integer()} | {error, {bad_results_tag, binary()}}.
results_tag(undefined) -> {ok, 0};
results_tag(Value) when is_binary(Value) ->
  Trimmed = string:trim(Value),
  case byte_size(Trimmed) =< 10 andalso Trimmed =/= <<>>
       andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, binary_to_list(Trimmed)) of
    true ->
      case binary_to_integer(Trimmed) of
        Tag when Tag >= 1, Tag =< ?NERL_RESULTS_TAG_MAX -> {ok, Tag};
        _ -> {error, {bad_results_tag, Value}}
      end;
    false -> {error, {bad_results_tag, Value}}
  end.

%% Bodies that mainGenserver turns into atoms (list_to_atom / binary_to_atom)
%% or decodes with binary_to_term must name existing entities / decode safely;
%% anything else would create atoms from remote input or crash the server.
valid_body(startCasting, Body) ->      % "source1,source2" (apiServer)
  Names = binary:split(Body, <<",">>, [global]),
  Names =/= [] andalso lists:all(fun is_existing_atom/1, Names);
valid_body(stopCasting, Body) -> is_existing_atom(Body);
valid_body(statistics, <<"getStatistics">>) -> true;  % request of the apiServer
valid_body(statistics, <<>>) -> true;                  % logged as wrong by mainGenserver
valid_body(statistics, Body) ->                        % term_to_binary({EntityName, StatsStr}) of an entity
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {From, Stats}} when is_atom(From), is_list(Stats) -> io_lib:latin1_char_list(Stats); % joined into the report
    _ -> false
  end;
valid_body(Action, Body) when Action =:= saveModels; Action =:= loadModels -> % json of the apiServer
  element(1, nerlCheckpoint:parse_request(Body)) =:= ok;
valid_body(modelsCheckpointDone, Body) ->              % {ReqId, Worker, Op, Result} of a client
  case nerl_tools:safe_binary_to_term(Body) of
    {ok, {ReqId, Worker, Op, {Status, Text}}} when is_integer(ReqId), is_atom(Worker), (Op =:= save orelse Op =:= load),
                                                   (Status =:= ok orelse Status =:= error), is_binary(Text) -> true;
    _ -> false
  end;
valid_body(_Action, _Body) -> true. % decoded by mainGenserver inside try/catch, or ignored

is_existing_atom(<<>>) -> false;
is_existing_atom(Name) ->
  try binary_to_existing_atom(Name) of
    _ -> true
  catch error:badarg -> false
  end.

%% requests the main server refuses while busy (mainGenserver:busy/2): 409
cast_unless_busy(Action, Pid, Msg) ->
  Kind = case Action of
           clientsPhaseUpdate -> phase_update;
           startCasting -> start_casting;
           _ -> none
         end,
  case Kind =/= none andalso mainGenserver:busy(Kind, mainGenserver:control_status(Pid)) of
    {busy, Why} -> {error, {busy, Why}};
    _ -> gen_server:cast(Pid, Msg)
  end.

error_code({busy, _Why}) -> 409;
error_code(_Reason) -> 400.

reply_body(200, _) -> <<"OK">>;
reply_body(409, {busy, Why}) -> <<"Busy: main server refused the request, ", Why/binary>>;
reply_body(_, _) -> <<"Bad request">>.

start(_StartType, _StartArgs) ->
  erlang:error(not_implemented).

stop(_State) ->
  erlang:error(not_implemented).
