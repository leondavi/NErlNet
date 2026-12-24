%%%-------------------------------------------------------------------
%%% @author kapelnik
%%% @copyright (C) 2020, Nerlnet
%%% @doc
%%%
%%% @end
%%% Created : 31. Dec 2020 4:41 AM
%%%-------------------------------------------------------------------
-module(clientStateHandler).
-author("kapelnik").
-behavior(application).

-include("../nerl_tools.hrl").

-export([init/2, dispatch/3, start/2, stop/1]).


%% Route state: [Action, ClientStatemPid]. Reads the whole body (bodies can
%% exceed cowboy's 8 MB default: model weights), dispatches it (K7) and
%% acknowledges with 200 (400 when the body is rejected).
init(Req0, [Action, Client_StateM_Pid]) ->
  {Req1, Body} = nerl_tools:read_full_body(Req0),
  {Code, Reply} = case dispatch(Action, Body, [Client_StateM_Pid]) of
                    ok -> {200, <<"ACK">>};
                    {error, _} -> {400, <<"BAD REQUEST">>}
                  end,
  Req = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, Reply, Req1),
  {ok, Req, Client_StateM_Pid}.

%% @doc K7 dispatch of a client action (legacy request body or NerlFrame payload).
-spec dispatch(atom(), binary(), list()) -> ok | {error, term()}.
dispatch(worker_to_worker_msg, Body, [Client_StateM_Pid]) ->
  case nerl_tools:safe_binary_to_term(Body) of
    %% multicast (list of targets): the sender's client already routed it - deliver locally only
    {ok, {worker_to_worker_msg, From, To, Data}} when is_list(To) ->
      gen_statem:cast(Client_StateM_Pid, {w2w_multicast_in, From, To, Data});
    {ok, {worker_to_worker_msg, From, To, Data}} ->
      gen_statem:cast(Client_StateM_Pid, {worker_to_worker_msg, From, To, Data});
    Other ->
      ?LOG_ERROR("client dropped a bad worker_to_worker_msg body: ~p", [Other]),
      {error, bad_worker_to_worker_msg}
  end;
dispatch(batch, Body, [Pid]) -> gen_statem:cast(Pid, {sample, Body});
dispatch(batchMulti, Body, [Pid]) -> gen_statem:cast(Pid, {sample_multi, Body});
dispatch(idle, _Body, [Pid]) -> gen_statem:cast(Pid, {idle});
dispatch(training, _Body, [Pid]) -> gen_statem:cast(Pid, {training});
dispatch(predict, _Body, [Pid]) -> gen_statem:cast(Pid, {predict});
dispatch(statistics, _Body, [Pid]) -> gen_statem:cast(Pid, {statistics});
dispatch(start_stream, Body, [Pid]) -> gen_statem:cast(Pid, {start_stream, Body});
dispatch(end_stream, Body, [Pid]) -> gen_statem:cast(Pid, {end_stream, Body});
dispatch(modelsCheckpoint, Body, [Pid]) -> gen_statem:cast(Pid, {models_checkpoint, Body}); % saveModels / loadModels
dispatch(Unknown, _Body, _State) ->
  ?LOG_WARNING("client handler: unsupported action ~p", [Unknown]),
  {error, {unsupported_action, Unknown}}.


start(_StartType, _StartArgs) ->
  erlang:error(not_implemented).

stop(_State) ->
  erlang:error(not_implemented).
