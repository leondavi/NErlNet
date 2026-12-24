%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Delivery of the main server messages to the apiServer (protocol v2).
%%%
%%% A gen_server linked to mainGenserver. mainGenserver only casts to it, so
%%% a slow or unreachable apiServer never blocks the main server. Messages are
%%% delivered one at a time in arrival order (FIFO): the results of a phase
%%% always reach the apiServer before the ack that ends the phase.
%%%
%%% Each message is POSTed directly to the apiServer (address of the apiServer
%%% vertex of the communication graph) with the headers
%%%   x-nerl-proto: 2
%%%   x-nerl-ack-seq: <u32>   (acks only; the same value on every retry)
%%% Delivery: up to ?API_NOTIFIER_ATTEMPTS attempts, backoff
%%% min(base*factor^(n-1), max) ms between them, and no attempt starts once
%%% ?API_NOTIFIER_BUDGET_MS passed since the first one (an apiServer that
%%% restarts within the budget loses nothing; a hung one costs one request
%%% timeout). 2xx = delivered. 4xx = rejected by the apiServer (not
%%% retried). After the last failed attempt the message is sent once through
%%% the router of the main server (legacy path, no headers).
%%% Direct path down: once a message went through the router because its
%%% attempts failed, the next messages are POSTed once (no retry, no backoff)
%%% before they go through the router, until an attempt is answered (2xx/4xx)
%%% again. An unreachable or hung apiServer then costs one attempt per message
%%% instead of every attempt plus the backoffs, so the messages behind it
%%% (the ack that ends a phase) are not held for seconds each.
%%%
%%% The ack-seq starts at a random value so that the sequence of a restarted
%%% main server does not collide with the one the apiServer de-duplicates.
%%%
%%% Options (start_link/1 map):
%%%   api_host, api_port   apiServer address (undefined: router only)
%%%   router_fun           fun(ActionStr, Body) legacy send through the router
%%%   report_fun           fun(Event) called for every outcome (statistics):
%%%                        {sent, Kind} | {fallback, Kind, Why} | {rejected, Kind, Code} | {failed, Kind, Why}
%%%   bytes_fun            fun(Bytes) called for every delivered message (statistics: bytes_sent
%%%                        of the main server): body size of a direct POST, external term
%%%                        size of the body of a router fallback
%%%   http_fun             fun(Url, Headers, ContentType, Body, HttpOptions) ->
%%%                            {ok, StatusCode, RespBody} | {error, Reason}   (default httpc)
%%%   attempts, backoff_base_ms, backoff_factor, backoff_max_ms, budget_ms,
%%%   connect_timeout_ms, timeout_ms, first_seq
%%% @end
%%%-------------------------------------------------------------------
-module(mainApiNotifier).
-author("David Leon").
-behaviour(gen_server).

-include("../nerl_tools.hrl").
-include("mainServerDefs.hrl").

-export([start_link/1, stop/1]).
-export([ack/2, main_server_error/2, results_chunk/3, legacy_results/3, sync/1, sync/2, next_seq/1]).
-export([backoff_ms/3, httpc_post/5]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-record(notifier_state, {api_url = undefined :: string() | undefined,
                         http_fun, router_fun, report_fun, bytes_fun,
                         attempts, backoff_base_ms, backoff_factor, backoff_max_ms, budget_ms,
                         connect_timeout_ms, timeout_ms,
                         seq :: non_neg_integer(),
                         direct_down = false :: boolean()}). % last message failed every direct attempt

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) when is_map(Opts) ->
  gen_server:start_link(?MODULE, Opts, []).

stop(Pid) ->
  gen_server:stop(Pid).

%% @doc Ack of an event (e.g. "update_csv_done").
-spec ack(pid(), string() | binary() | atom()) -> ok.
ack(Pid, Event) when is_atom(Event) -> ack(Pid, atom_to_list(Event));
ack(Pid, Event) ->
  gen_server:cast(Pid, {ack, iolist_to_binary(Event)}).

%% @doc Reports an error to the apiServer: every wait of the apiServer fails with Reason.
-spec main_server_error(pid(), term()) -> ok.
main_server_error(Pid, Reason) ->
  ReasonText = case Reason of
                 R when is_binary(R) -> R;
                 R when is_list(R) -> try iolist_to_binary(R) catch error:badarg -> io_lib:format("~p", [R]) end;
                 R -> io_lib:format("~p", [R])
               end,
  gen_server:cast(Pid, {ack, iolist_to_binary([?API_SERVER_ERROR_EVENT, ?API_SERVER_ERROR_SEPARATOR, ReasonText])}).

%% @doc NRES v1 chunk of phase results (encoded by this process).
-spec results_chunk(pid(), nerlResultsCodec:chunk_header(), [nerlResultsCodec:record()]) -> ok.
results_chunk(Pid, Header, Records) ->
  gen_server:cast(Pid, {results_chunk, Header, Records}).

%% @doc Legacy json phase results (Action = trainRes | predRes), encoded by this process.
-spec legacy_results(pid(), string(), [nerlResultsCodec:record()]) -> ok.
legacy_results(Pid, Action, Records) ->
  gen_server:cast(Pid, {legacy_results, Action, Records}).

%% @doc Returns once every message cast before was handled (delivered or given up).
sync(Pid) -> sync(Pid, ?API_NOTIFIER_SYNC_TIMEOUT_MS).
sync(Pid, Timeout) -> gen_server:call(Pid, sync, Timeout).

%% @doc The ack-seq the next ack will carry.
next_seq(Pid) -> gen_server:call(Pid, next_seq).

%% @doc Wait before attempt Attempt+1 (Attempt >= 1).
-spec backoff_ms(pos_integer(), non_neg_integer(), pos_integer()) -> non_neg_integer().
backoff_ms(Attempt, Base, Factor) ->
  Base * pow(Factor, Attempt - 1).

pow(_Base, 0) -> 1;
pow(Base, N) -> Base * pow(Base, N - 1).

%%% ------------------------------------------------------------------
%%% gen_server
%%% ------------------------------------------------------------------
init(Opts) ->
  ApiUrl = case {maps:get(api_host, Opts, undefined), maps:get(api_port, Opts, undefined)} of
             {undefined, _} -> undefined;
             {_, undefined} -> undefined;
             {Host, Port} -> "http://" ++ to_list(Host) ++ ":" ++ to_list(Port) ++ "/"
           end,
  FirstSeq = maps:get(first_seq, Opts, rand:uniform(?NERL_ACK_SEQ_MODULO) - 1),
  {ok, #notifier_state{api_url = ApiUrl,
                       http_fun = maps:get(http_fun, Opts, fun ?MODULE:httpc_post/5),
                       router_fun = maps:get(router_fun, Opts, undefined),
                       report_fun = maps:get(report_fun, Opts, fun(_) -> ok end),
                       bytes_fun = maps:get(bytes_fun, Opts, fun(_) -> ok end),
                       attempts = maps:get(attempts, Opts, ?API_NOTIFIER_ATTEMPTS),
                       backoff_base_ms = maps:get(backoff_base_ms, Opts, ?API_NOTIFIER_BACKOFF_BASE_MS),
                       backoff_factor = maps:get(backoff_factor, Opts, ?API_NOTIFIER_BACKOFF_FACTOR),
                       backoff_max_ms = maps:get(backoff_max_ms, Opts, ?API_NOTIFIER_BACKOFF_MAX_MS),
                       budget_ms = maps:get(budget_ms, Opts, ?API_NOTIFIER_BUDGET_MS),
                       connect_timeout_ms = maps:get(connect_timeout_ms, Opts, ?API_NOTIFIER_CONNECT_TIMEOUT_MS),
                       timeout_ms = maps:get(timeout_ms, Opts, ?API_NOTIFIER_TIMEOUT_MS),
                       seq = FirstSeq rem ?NERL_ACK_SEQ_MODULO}}.

handle_call(sync, _From, State) ->
  {reply, ok, State};
handle_call(next_seq, _From, State = #notifier_state{seq = Seq}) ->
  {reply, Seq, State};
handle_call(_Request, _From, State) ->
  {reply, {error, unknown_request}, State}.

handle_cast({ack, Body}, State = #notifier_state{seq = Seq}) ->
  Headers = [{?NERL_PROTO_HEADER, ?NERL_PROTO_VERSION}, {?NERL_ACK_SEQ_HEADER, integer_to_list(Seq)}],
  State1 = deliver(ack, ?API_SERVER_ACTION_ACK, Headers, ?CONTENT_TYPE_TEXT, Body, fun() -> Body end, State),
  {noreply, State1#notifier_state{seq = (Seq + 1) rem ?NERL_ACK_SEQ_MODULO}};

handle_cast({results_chunk, Header, Records}, State) ->
  Body = iolist_to_binary(nerlResultsCodec:encode_chunk(Header, Records)),
  Headers = [{?NERL_PROTO_HEADER, ?NERL_PROTO_VERSION}],
  {noreply, deliver(results_chunk, ?API_SERVER_ACTION_PHASE_RESULTS, Headers, ?CONTENT_TYPE_NRES, Body, fun() -> Body end, State)};

handle_cast({legacy_results, Action, Records}, State) ->
  Body = nerlResultsCodec:encode_legacy_json(Records),
  Headers = [{?NERL_PROTO_HEADER, ?NERL_PROTO_VERSION}],
  %% the router encodes {json, Term} itself (application/json towards the apiServer)
  RouterBody = fun() -> {json, nerlResultsCodec:legacy_json_term(Records)} end,
  {noreply, deliver(legacy_results, Action, Headers, ?HTTP_CONTENT_TYPE_JSON, Body, RouterBody, State)};

handle_cast(Request, State) ->
  ?LOG_WARNING("~p ignored cast ~p", [?MODULE, Request]),
  {noreply, State}.

handle_info(_Info, State) ->
  {noreply, State}.

terminate(_Reason, _State) ->
  ok.

%%% ------------------------------------------------------------------
%%% Delivery
%%% ------------------------------------------------------------------
%% Returns the state (direct_down follows the outcome of the direct attempts).
deliver(Kind, Action, _Headers, _ContentType, _Body, RouterBodyFun, State = #notifier_state{api_url = undefined}) ->
  legacy_send(Kind, Action, RouterBodyFun, no_api_server_address, State),
  State;
deliver(Kind, Action, Headers, ContentType, Body, RouterBodyFun,
        State = #notifier_state{api_url = ApiUrl, attempts = MaxAttempts, direct_down = Down}) ->
  Url = ApiUrl ++ Action,
  Attempts = case Down of
               true -> 1; % the direct path failed the last message: one try, then the router
               false -> MaxAttempts
             end,
  Deadline = erlang:monotonic_time(millisecond) + State#notifier_state.budget_ms,
  case post_with_retries(Url, Headers, ContentType, Body, {1, Attempts, Deadline}, State) of
    ok ->
      count_bytes(State, body_size(Body)),
      report(State, {sent, Kind}),
      direct_up(Down, Url, State);
    {rejected, Code} ->
      ?LOG_ERROR("apiServer rejected ~p (~s) with HTTP ~p: ~P", [Kind, Url, Code, Body, 20]),
      report(State, {rejected, Kind, Code}),
      direct_up(Down, Url, State);
    {failed, {Made, Why}} ->
      ?LOG_ERROR("Delivery of ~p to ~s failed after ~p attempts (~p) - sending through the router",
                 [Kind, Url, Made, Why]),
      case Down of
        true -> ok;
        false -> ?LOG_WARNING("apiServer at ~s is not reachable directly: the next messages are tried once "
                              "before the router, until it answers again", [ApiUrl])
      end,
      legacy_send(Kind, Action, RouterBodyFun, Why, State),
      State#notifier_state{direct_down = true}
  end.

direct_up(false, _Url, State) -> State;
direct_up(true, Url, State) ->
  ?LOG_NOTICE("apiServer answered at ~s again: direct delivery with retries resumes", [Url]),
  State#notifier_state{direct_down = false}.

%% Budget = {Attempt, Attempts, Deadline}: a retry starts only before Deadline
post_with_retries(Url, Headers, ContentType, Body, {Attempt, Attempts, Deadline},
                  State = #notifier_state{backoff_base_ms = Base, backoff_factor = Factor, backoff_max_ms = MaxWait}) ->
  case http_post(Url, Headers, ContentType, Body, State) of
    {ok, Code, _RespBody} when Code >= 200, Code < 300 -> ok;
    {ok, Code, _RespBody} when Code >= 400, Code < 500 -> {rejected, Code};
    Other ->
      Wait = min(backoff_ms(Attempt, Base, Factor), MaxWait),
      case Attempt < Attempts andalso erlang:monotonic_time(millisecond) + Wait < Deadline of
        true ->
          ?LOG_WARNING("POST ~s attempt ~p/~p failed (~p) - retrying in ~p ms", [Url, Attempt, Attempts, Other, Wait]),
          timer:sleep(Wait),
          post_with_retries(Url, Headers, ContentType, Body, {Attempt + 1, Attempts, Deadline}, State);
        false ->
          {failed, {Attempt, Other}}
      end
  end.

http_post(Url, Headers, ContentType, Body, #notifier_state{http_fun = HttpFun, connect_timeout_ms = ConnectTimeout, timeout_ms = Timeout}) ->
  try HttpFun(Url, Headers, ContentType, Body, [{connect_timeout, ConnectTimeout}, {timeout, Timeout}])
  catch Class:Reason -> {error, {Class, Reason}}
  end.

%% One send through the router of the main server (old path, no v2 headers);
%% without a router the message is lost (logged and counted as failed).
legacy_send(Kind, _Action, _RouterBodyFun, Why, State = #notifier_state{router_fun = undefined}) ->
  ?LOG_ERROR("~p to the apiServer is lost: ~p and no router fallback", [Kind, Why]),
  report(State, {failed, Kind, Why});
legacy_send(Kind, Action, RouterBodyFun, Why, State = #notifier_state{router_fun = RouterFun}) ->
  RouterBody = RouterBodyFun(),
  Result = try RouterFun(Action, RouterBody)
           catch Class:Reason -> {error, {Class, Reason}}
           end,
  Delivered = fun() -> count_bytes(State, erlang:external_size(RouterBody)), report(State, {fallback, Kind, Why}) end,
  case Result of
    {ok, {{_, Code, _}, _, _}} when Code >= 200, Code < 300 -> Delivered();
    {ok, Code, _} when is_integer(Code), Code >= 200, Code < 300 -> Delivered();
    ok -> Delivered();
    Other ->
      ?LOG_ERROR("Router fallback of ~p failed: ~p", [Kind, Other]),
      report(State, {failed, Kind, {Why, Other}})
  end.

body_size(Body) ->
  try iolist_size(Body) catch error:badarg -> erlang:external_size(Body) end.

count_bytes(#notifier_state{bytes_fun = BytesFun}, Bytes) ->
  try BytesFun(Bytes)
  catch Class:Reason -> ?LOG_WARNING("~p bytes count failed: ~p", [?MODULE, {Class, Reason}])
  end.

report(#notifier_state{report_fun = ReportFun}, Event) ->
  try ReportFun(Event)
  catch Class:Reason -> ?LOG_WARNING("~p report failed: ~p", [?MODULE, {Class, Reason}])
  end,
  ok.

%% @doc Default http_fun: httpc POST.
httpc_post(Url, Headers, ContentType, Body, HttpOptions) ->
  case httpc:request(post, {Url, Headers, ContentType, Body}, HttpOptions, [{body_format, binary}]) of
    {ok, {{_Version, Code, _Reason}, _RespHeaders, RespBody}} -> {ok, Code, RespBody};
    {error, Reason} -> {error, Reason}
  end.

to_list(Value) when is_list(Value) -> Value;
to_list(Value) when is_binary(Value) -> binary_to_list(Value);
to_list(Value) when is_integer(Value) -> integer_to_list(Value);
to_list(Value) when is_atom(Value) -> atom_to_list(Value).
