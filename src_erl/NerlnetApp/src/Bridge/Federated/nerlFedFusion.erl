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
%%% The pending batches are flushed when every streaming member ended and every
%%% configured member was heard from in the phase (a fast member may end before
%%% a slow member's first prediction arrives). A configured member that sent
%%% nothing is waited for member_grace_ms (default ?FL_FUSION_MEMBER_GRACE_MS),
%%% then the batches are fused without it, so a member without a stream never
%%% blocks the phase. The fuser's per phase state is reset when a phase starts
%%% (post_idle); fusion messages that arrive while it is idle belong to a
%%% finished phase and are dropped (batch ids restart every phase).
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
    {pre_idle, fuser}       -> fuser_flush(GenWorkerEts), put(?FUSION_KEY, (new_phase(get_state()))#{idle => true}), ok;
    {post_idle, fuser}      -> put(?FUSION_KEY, (new_phase(get_state()))#{idle => false, pending => #{}}), ok;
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
                     grace_ms => maps:get(member_grace_ms, Info, ?FL_FUSION_MEMBER_GRACE_MS),
                     active => [],       % fuser: members currently streaming
                     seen => [],         % fuser: members heard from (prediction or eos) this phase
                     streaming => false, % fuser: its virtual stream is open
                     grace => undefined, % fuser: reference of the armed grace timer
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

fuser_message(GenWorkerEts, Msg) ->
  case maps:get(idle, get_state(), false) of
    false -> fuser_active_message(GenWorkerEts, Msg);
    true -> fuser_idle_message(GenWorkerEts, Msg)
  end,
  ok.

fuser_idle_message(_GenWorkerEts, Msg = {?FL_FUSION, _Token, Member, _SourceOrEos}) when Member =/= grace_timeout ->
  idle_drop(Msg);
fuser_idle_message(_GenWorkerEts, Msg = {?FL_FUSION, _Token, _Member, _SourceName, _BatchID, _NT}) ->
  idle_drop(Msg);
fuser_idle_message(_GenWorkerEts, _Other) -> ok.

%% predictions and stream ends that arrive while the fuser is idle belong to a
%% phase that is over (pre_idle fused what it had): dropped, so they neither
%% open a virtual stream nor mix with the next phase's batches of the same id
idle_drop(Msg) ->
  ?LOG_WARNING("fuser ~p dropped a late fusion message of a finished phase from ~p",
               [maps:get(name, get_state(), undefined), element(4, Msg)]),
  ok.

fuser_active_message(GenWorkerEts, {?FL_FUSION, Token, Member, eos}) ->
  S = #{token := MyToken, members := Members, active := Active} = get_state(),
  case Token =:= MyToken andalso lists:member(Member, Members) of
    false -> ok;
    true ->
      S1 = S#{active => Active -- [Member], seen => lists:usort([Member | maps:get(seen, S, [])])},
      put(?FUSION_KEY, S1),
      maybe_finish(GenWorkerEts, S1)
  end,
  ok;
fuser_active_message(GenWorkerEts, {?FL_FUSION, Token, grace_timeout, Ref}) ->
  %% the members never heard from did not show up in time: fuse without them
  case get_state() of
    S = #{token := Token, grace := Ref, active := [], streaming := true} -> finish(GenWorkerEts, S);
    _ -> ok
  end,
  ok;
fuser_active_message(GenWorkerEts, {?FL_FUSION, Token, Member, SourceName, BatchID, NT}) ->
  S0 = #{token := MyToken, members := Members, active := Active0} = get_state(),
  Ended = lists:member(Member, maps:get(seen, S0, [])) andalso not lists:member(Member, Active0),
  case Token =:= MyToken andalso lists:member(Member, Members) andalso not Ended of
    false -> ?LOG_WARNING("fuser ~p ignored a prediction of ~p", [maps:get(name, S0), Member]);
    true ->
      case fusable(NT, maps:get({SourceName, BatchID}, maps:get(pending, S0), #{})) of
        ok -> fuser_prediction(GenWorkerEts, Member, SourceName, BatchID, NT, S0);
        {error, Reason} ->
          %% remote input: fused, a prediction that is not a tensor or has other
          %% dims than the other members' raises and ends the fuser worker (and its client)
          ?LOG_WARNING("fuser ~p ignored a prediction of ~p for batch ~p of ~p: ~P",
                       [maps:get(name, S0), Member, BatchID, SourceName, Reason, 10])
      end
  end,
  ok;
fuser_active_message(_GenWorkerEts, _Other) -> ok.

fuser_prediction(GenWorkerEts, Member, SourceName, BatchID, NT, S0 = #{members := Members}) ->
  S = #{active := Active, pending := Pending} =
    case maps:get(streaming, S0, false) of
      false -> virtual_stream(GenWorkerEts, start_stream), S0#{streaming => true};
      true -> S0
    end,
  Key = {SourceName, BatchID},
  Got = maps:put(Member, NT, maps:get(Key, Pending, #{})),
  %% a member that shows up cancels the grace timer (its message is ignored)
  S1 = S#{active => lists:usort([Member | Active]), seen => lists:usort([Member | maps:get(seen, S, [])]),
          grace => undefined},
  Emitted = maps:get(emitted, S1, #{}),
  case {maps:is_key(Key, Emitted), map_size(Got) =:= length(Members)} of
    {true, _} -> ?LOG_WARNING("fuser ~p: late prediction of ~p for batch ~p of ~p dropped (already fused)",
                              [maps:get(name, S), Member, BatchID, SourceName]),
                 put(?FUSION_KEY, S1);
    {false, true} -> emit(GenWorkerEts, Key, Got, S1),
                     put(?FUSION_KEY, S1#{pending => maps:remove(Key, Pending), emitted => Emitted#{Key => true}});
    {false, false} -> put(?FUSION_KEY, S1#{pending => maps:put(Key, Got, Pending)})
  end.

%% a prediction the fuser can combine with the ones it holds for the batch:
%% a NerlTensor with the dims of the others (ok | {error, Reason})
fusable(NT, Got) ->
  try
    {Bin, Type} = NT,
    true = is_binary(Bin) andalso is_atom(Type),
    Dims = nerlFedTensor:dims(NT),
    _ = nerlFedTensor:to_list(NT),   % data of the size the dims declare
    case maps:values(Got) of
      [] -> ok;
      [Other | _] ->
        case nerlFedTensor:dims(Other) of
          Dims -> ok;
          OtherDims -> {error, {dims_mismatch, Dims, OtherDims}}
        end
    end
  catch Class:Reason -> {error, {Class, Reason}}
  end.

%% every streaming member ended: flush and end the virtual stream once every
%% configured member was heard from, otherwise give the silent ones grace_ms
maybe_finish(GenWorkerEts, S = #{active := [], streaming := true, members := Members, seen := Seen}) ->
  case Members -- Seen of
    [] -> finish(GenWorkerEts, S);
    Silent ->
      Ref = make_ref(),
      GraceMs = maps:get(grace_ms, S, ?FL_FUSION_MEMBER_GRACE_MS),
      ?LOG_INFO("fuser ~p: waiting up to ~p ms for members ~p before fusing without them", [maps:get(name, S), GraceMs, Silent]),
      {ok, _} = timer:apply_after(GraceMs, gen_statem, cast, [self(), {fl, {?FL_FUSION, maps:get(token, S), grace_timeout, Ref}}]),
      put(?FUSION_KEY, S#{grace => Ref})
  end;
maybe_finish(_GenWorkerEts, _S) -> ok.

finish(GenWorkerEts, S) ->
  put(?FUSION_KEY, S#{streaming => false, grace => undefined}),
  fuser_flush(GenWorkerEts),
  virtual_stream(GenWorkerEts, stream_ended).

%% per phase state of the fuser (members heard from, open stream, reported batches)
new_phase(S) -> S#{active => [], seen => [], streaming => false, grace => undefined, emitted => #{}}.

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
