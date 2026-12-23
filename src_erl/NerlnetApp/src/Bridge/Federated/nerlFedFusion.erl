%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc
%%% Prediction fusion (paradigm "fusion", a generalization of "tiles"):
%%% members train independently; at prediction time every member sends its
%%% prediction of a batch to the fuser worker, which combines the predictions
%%% of the same {source, batch} online and reports the fused prediction as its
%%% own (the apiServer sees the fuser as a regular worker).
%%%   sum_prob - element-wise mean of the members' outputs (soft voting)
%%%   majority - per sample (row) majority vote of the members' argmax,
%%%              reported as one-hot rows (ties -> the class with the highest
%%%              mean output)
%%% Messages: {fl_fusion, Token, Member, SourceName, BatchID, NT} and
%%%           {fl_fusion, Token, Member, eos} (member stream ended).
%%% Every {source, batch} is reported once per phase: a member whose
%%% predictions arrive after the batch was fused (e.g. another member's eos
%%% flushed it with the predictions available) is dropped, never re-emitted.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedFusion).
-author("David Leon").

-export([controller/2, fuse/2]).

-include("../../nerl_tools.hrl").
-include("../Common/workerDefinitions.hrl").
-include("nerlFed.hrl").

-define(FUSION_KEY, nerl_fed_fusion).

controller(FuncName, {GenWorkerEts, WorkerData}) ->
  Role = maps:get(role, get_state(), undefined),
  case {FuncName, Role} of
    {init, _}               -> init(WorkerData);
    {post_predict, member}  -> member_prediction(GenWorkerEts, WorkerData);
    {end_stream, member}    -> member_stream_end(GenWorkerEts, WorkerData);
    {fl, fuser}             -> fuser_message(GenWorkerEts, WorkerData);
    {pre_idle, fuser}       -> fuser_flush(GenWorkerEts), put(?FUSION_KEY, (get_state())#{emitted => #{}}), ok;
    {post_train, _}         -> train;
    _                       -> ok
  end.

%% WorkerData = {member | fuser, Info, Collab, WorkerName}
init({Role, Info, Collab, WorkerName}) ->
  put(?FUSION_KEY, #{role => Role,
                     name => WorkerName,
                     token => maps:get(token, Collab),
                     method => maps:get(name, maps:get(strategy, Collab)),
                     fuser => maps:get(fuser, Info, undefined),
                     members => maps:get(members, Info, []),
                     active => [],       % fuser: members currently streaming
                     pending => #{},     % fuser: {Source, BatchID} => #{Member => NT}
                     emitted => #{}}),   % fuser: {Source, BatchID} already reported this phase
  ?LOG_INFO("~p is a fusion ~p of ~s", [WorkerName, Role, maps:get(name, Collab)]),
  ok.

%%%===================================================================
%%% Member
%%%===================================================================

member_prediction(GenWorkerEts, {prediction, SourceName, BatchID, NT}) ->
  #{name := Me, token := Token, fuser := Fuser} = get_state(),
  send(GenWorkerEts, Fuser, {?FL_FUSION, Token, Me, SourceName, BatchID, NT}),
  ok;
member_prediction(_GenWorkerEts, _Other) -> ok.

member_stream_end(GenWorkerEts, [_SourceName, predict]) ->
  case ets:lookup_element(GenWorkerEts, active_streams, ?ETS_KEYVAL_VAL_IDX) of
    [] -> #{name := Me, token := Token, fuser := Fuser} = get_state(),
          send(GenWorkerEts, Fuser, {?FL_FUSION, Token, Me, eos});
    _ -> ok
  end,
  ok;
member_stream_end(_GenWorkerEts, _Other) -> ok.

%%%===================================================================
%%% Fuser
%%%===================================================================

fuser_message(GenWorkerEts, {?FL_FUSION, Token, Member, eos}) ->
  S = #{token := MyToken, active := Active} = get_state(),
  case Token =:= MyToken andalso lists:member(Member, Active) of
    false -> ok;
    true ->
      Remaining = Active -- [Member],
      put(?FUSION_KEY, S#{active => Remaining}),
      case Remaining of
        [] -> fuser_flush(GenWorkerEts),
              virtual_stream(GenWorkerEts, stream_ended);
        _ -> ok
      end
  end,
  ok;
fuser_message(GenWorkerEts, {?FL_FUSION, Token, Member, SourceName, BatchID, NT}) ->
  S = #{token := MyToken, members := Members, active := Active, pending := Pending} = get_state(),
  case Token =:= MyToken andalso lists:member(Member, Members) of
    false -> ?LOG_WARNING("fuser ~p ignored a prediction of ~p", [maps:get(name, S), Member]);
    true ->
      case Active of
        [] -> virtual_stream(GenWorkerEts, start_stream);
        _ -> ok
      end,
      Key = {SourceName, BatchID},
      Got = maps:put(Member, NT, maps:get(Key, Pending, #{})),
      S1 = S#{active => lists:usort([Member | Active])},
      Emitted = maps:get(emitted, S1, #{}),
      case {maps:is_key(Key, Emitted), map_size(Got) =:= length(Members)} of
        {true, _} -> ?LOG_WARNING("fuser ~p: late prediction of ~p for batch ~p of ~p dropped (already fused)",
                                  [maps:get(name, S), Member, BatchID, SourceName]),
                     put(?FUSION_KEY, S1);
        {false, true} -> emit(GenWorkerEts, Key, Got, S1),
                         put(?FUSION_KEY, S1#{pending => maps:remove(Key, Pending), emitted => Emitted#{Key => true}});
        {false, false} -> put(?FUSION_KEY, S1#{pending => maps:put(Key, Got, Pending)})
      end
  end,
  ok;
fuser_message(_GenWorkerEts, _Other) -> ok.

%% batches some member never predicted are fused with the predictions available
fuser_flush(GenWorkerEts) ->
  S = #{pending := Pending} = get_state(),
  maps:foreach(fun(Key, Got) -> emit(GenWorkerEts, Key, Got, S) end, Pending),
  Emitted = maps:merge(maps:get(emitted, S, #{}), maps:map(fun(_Key, _Got) -> true end, Pending)),
  put(?FUSION_KEY, S#{pending => #{}, emitted => Emitted}).

emit(GenWorkerEts, {SourceName, BatchID}, Got, #{name := Me, token := Token, method := Method}) ->
  Fused = fuse(Method, [NT || {_, NT} <- lists:sort(maps:to_list(Got))]),
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  gen_statem:cast(ClientPid, {predictRes, Me, SourceName, Fused, 0.0, Token, BatchID, erlang:system_time(nanosecond)}).

%% @doc Combine predictions (same dims and type): sum_prob | majority.
-spec fuse(atom(), [nerlFedTensor:nerltensor()]) -> nerlFedTensor:nerltensor().
fuse(_Method, [Single]) -> Single;
fuse(sum_prob, NTs = [{_, Type} | _]) ->
  nerlFedTensor:weighted_sum(NTs, [1.0 / length(NTs) || _ <- NTs], Type);
fuse(majority, NTs = [{_, Type} | _]) ->
  {X, Y, Z} = nerlFedTensor:dims(hd(NTs)),
  Rows = [rows(nerlFedTensor:to_list(NT), Y) || NT <- NTs],
  Mean = rows(nerlFedTensor:to_list(fuse(sum_prob, NTs)), Y),
  Voted = [one_hot(vote([argmax(lists:nth(R, M)) || M <- Rows], lists:nth(R, Mean)), Y) || R <- lists:seq(1, length(Mean))],
  nerlFedTensor:from_list(lists:append(Voted), {X, Y, Z}, Type).

%%%===================================================================
%%% Internal
%%%===================================================================

get_state() ->
  case get(?FUSION_KEY) of
    undefined -> #{};
    S -> S
  end.

send(GenWorkerEts, To, Msg) ->
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  StatsEts = ets:lookup_element(GenWorkerEts, worker_stats_ets, ?ETS_KEYVAL_VAL_IDX),
  Me = ets:lookup_element(GenWorkerEts, worker_name, ?ETS_KEYVAL_VAL_IDX),
  w2wCom:send_fl(ClientPid, StatsEts, Me, To, Msg).

%% the fuser holds a virtual stream on its client while members predict
virtual_stream(GenWorkerEts, Event) ->
  ClientPid = ets:lookup_element(GenWorkerEts, client_pid, ?ETS_KEYVAL_VAL_IDX),
  Me = ets:lookup_element(GenWorkerEts, worker_name, ?ETS_KEYVAL_VAL_IDX),
  Pair = {fusion, list_to_atom(maps:get(token, get_state()))},
  case Event of
    start_stream -> gen_statem:cast(ClientPid, {start_stream, {worker, Me, Pair}});
    stream_ended -> gen_statem:cast(ClientPid, {stream_ended, {Me, Pair}})
  end.

rows([], _Y) -> [];
rows(Values, Y) -> {Row, Rest} = lists:split(Y, Values), [Row | rows(Rest, Y)].

argmax(Row) -> element(2, lists:max(lists:zip(Row, lists:seq(1, length(Row))))).

%% most voted class; ties broken by the highest mean output
vote(Votes, MeanRow) ->
  Counts = lists:foldl(fun(C, Acc) -> maps:update_with(C, fun(N) -> N + 1 end, 1, Acc) end, #{}, Votes),
  Best = lists:max(maps:values(Counts)),
  Tied = [C || {C, N} <- maps:to_list(Counts), N =:= Best],
  element(2, lists:max([{lists:nth(C, MeanRow), C} || C <- Tied])).

one_hot(Class, Y) -> [case I of Class -> 1.0; _ -> 0.0 end || I <- lists:seq(1, Y)].
