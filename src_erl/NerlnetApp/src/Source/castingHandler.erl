%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2021, Nerlnet
%%% @doc
%%%
%%% @end
%%% Created : 02. Jan 2021 4:05 AM
%%%-------------------------------------------------------------------
-module(castingHandler).
-author("kapelnik").
-export([init/2, dispatch/3, start/2, stop/1]).
-behaviour(application).
-include("../nerl_tools.hrl").


%%setter handler for editing weights in CSV file, can also send a reply to sender
init(Req0, [Action,Source_StateM_Pid]) ->
  %Bindings also can be accesed as once, giving a map of all bindings of Req0:
%%  io:format("casting handler got Body:~p~n",[Body]),
  case Action of
    csv ->  {_ , Body} = nerl_tools:read_all_data(Req0 , <<>>),
            %% remote input: the phase must be an existing atom, the zlib CSV piece
            %% is inflated here (bounded): a bad body or piece gets 400
            case parse_csv_body(Body) of
              {ok, {WorkersList, PhaseAtom, NumOfBatches, NerlTensorType, CompressedData}} ->
                case sourceStatem:inflate_csv(CompressedData) of
                  {ok, CsvBinary} ->
                    gen_statem:cast(Source_StateM_Pid, {batchList, WorkersList, PhaseAtom, NumOfBatches, NerlTensorType , CsvBinary}),
                    reply_received(Req0, Source_StateM_Pid);
                  {error, Reason} ->
                    bad_csv_piece(Req0, Source_StateM_Pid, Reason)
                end;
              {error, Reason} ->
                bad_csv_piece(Req0, Source_StateM_Pid, Reason)
            end;
    startCasting  ->  {_,Body,_} = cowboy_req:read_body(Req0),
                      gen_statem:cast(Source_StateM_Pid, {startCasting,Body}),
                      reply_received(Req0, Source_StateM_Pid);
    statistics    ->  gen_statem:cast(Source_StateM_Pid, {statistics}),
                      reply_received(Req0, Source_StateM_Pid);
    stopCasting   ->  gen_statem:cast(Source_StateM_Pid, {stopCasting}),
                      reply_received(Req0, Source_StateM_Pid);
    credit        ->  {_, Body} = nerl_tools:read_all_data(Req0, <<>>),
                      gen_statem:cast(Source_StateM_Pid, {credit, Body}),
                      reply_received(Req0, Source_StateM_Pid);
    pushSamples   ->  push_samples(Req0, Source_StateM_Pid)
  end.

%% CSV piece body {WorkersList, Phase, NumOfBatches, NerlTensorType, CompressedData}
%% (remote input): no atom is created, the phase must already exist as an atom
%% (it does for every phase of Nerlnet), the number of batches is an integer.
parse_csv_body(Body) ->
  try
    {WorkersList, Phase, NumOfBatches, NerlTensorType, CompressedData} = binary_to_term(Body, [safe]),
    true = is_list(WorkersList),
    {ok, {WorkersList, list_to_existing_atom(Phase), list_to_integer(NumOfBatches), NerlTensorType, CompressedData}}
  catch
    error:Reason -> {error, {bad_csv_body, Reason}}
  end.

%% Every action except pushSamples is fire-and-forget: acknowledge receipt.
reply_received(Req0, State) ->
  Req = cowboy_req:reply(200, #{<<"content-type">> => <<"text/plain">>}, "Body Received", Req0),
  {ok, Req, State}.

%% CSV piece that cannot be inflated (corrupt, or above the size bound):
%% logged, counted in the source stats (the listener is named after the
%% source) and answered 400.
bad_csv_piece(Req0, State, Reason) ->
  ?LOG_ERROR("Source ~p: CSV piece rejected: ~p", [maps:get(ref, Req0, undefined), Reason]),
  nerlTransport:count_entity(maps:get(ref, Req0, undefined), bad_messages, 1),
  Req = cowboy_req:reply(400, #{<<"content-type">> => <<"text/plain">>},
                         iolist_to_binary(io_lib:format("bad CSV piece: ~p", [Reason])), Req0),
  {ok, Req, State}.

%% POST /pushSamples - body: one or more NRLS frames (src_cpp/source/sdk/nerlnet_sensor.h)
%% from a sensor/robot/camera. Pushed straight into the native source buffer from
%% this handler process; replies 200 with the number of accepted samples,
%% 409 if the source is not a stream source, 400 on malformed frames.
push_samples(Req0, Source_StateM_Pid) ->
  {_, Body} = nerl_tools:read_all_data(Req0, <<>>),
  {Code, Reply} =
    case sourceStatem:get_source_nif_ref(Source_StateM_Pid) of
      {ok, SourceRef} ->
        case sourceNIF:source_push_nif(SourceRef, Body) of
          {ok, Accepted} -> {200, integer_to_binary(Accepted)};
          {error, Reason} -> {400, Reason}
        end;
      {error, not_a_stream_source} ->
        {409, <<"source is not a sensor/camDummy stream source">>}
    end,
  Req = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, Reply, Req0),
  {ok, Req, Source_StateM_Pid}.


%% @doc K7 dispatch of a source action (NerlFrame payload or local fast path).
%% Same effect as the matching legacy request; returns ok | {error, Reason}.
-spec dispatch(atom(), binary(), list()) -> ok | {error, term()}.
dispatch(csv, Body, [SourcePid]) ->
  case parse_csv_body(Body) of
    {ok, {WorkersList, PhaseAtom, NumOfBatches, NerlTensorType, CompressedData}} ->
      case sourceStatem:inflate_csv(CompressedData) of
        {ok, CsvBinary} ->
          gen_statem:cast(SourcePid, {batchList, WorkersList, PhaseAtom, NumOfBatches, NerlTensorType, CsvBinary});
        {error, Reason} -> {error, Reason} % logged and counted by the caller (nerlFrameHandler)
      end;
    {error, Reason} -> {error, Reason}
  end;
dispatch(startCasting, Body, [SourcePid]) -> gen_statem:cast(SourcePid, {startCasting, Body});
dispatch(statistics, _Body, [SourcePid]) -> gen_statem:cast(SourcePid, {statistics});
dispatch(stopCasting, _Body, [SourcePid]) -> gen_statem:cast(SourcePid, {stopCasting});
dispatch(credit, Body, [SourcePid]) -> gen_statem:cast(SourcePid, {credit, Body});
dispatch(pushSamples, Body, [SourcePid]) ->
  case sourceStatem:get_source_nif_ref(SourcePid) of
    {ok, SourceRef} ->
      case sourceNIF:source_push_nif(SourceRef, Body) of
        {ok, _Accepted} -> ok;
        {error, Reason} -> {error, Reason}
      end;
    {error, Reason} -> {error, Reason}
  end;
dispatch(Action, _Body, _State) -> {error, {unsupported_action, Action}}.


start(_StartType, _StartArgs) ->
  erlang:error(not_implemented).

stop(_State) ->
  erlang:error(not_implemented).