%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Reassembly of chunked NerlFrame messages.
%%%
%%% add/2 runs in the calling process (the HTTP handler that received the
%%% chunk, or a link sender that must convert a forwarded message to legacy):
%%% chunks are stored in ?REASSEMBLY_ETS as {{part, Key, Idx}, Payload} next to
%%% a {{meta, Key}, Received, Count, LastChunkMs, Owner} row; the chunk that
%%% completes the message gets the whole payload back. Chunks may arrive in any
%%% order and duplicates are ignored. Key identifies the message at the
%%% receiver, e.g. {Entity, Src, MsgId}.
%%%
%%% This process owns the table and drops incomplete messages that received
%%% no chunk for longer than the timeout (counted as reassembly_timeouts in the
%%% transport counters and in the stats of the receiving entity when Owner is
%%% one). A message still arriving is kept however long its transfer takes (a
%%% large model on a slow or busy link).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFrameReassembler).
-author("David Leon").

-behaviour(gen_server).

-include("nerl_tools.hrl").
-include("nerlTransport.hrl").

-export([start_link/0, start_link/1, add/2, add/3, sweep/0, pending/0, set_timeout/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(SERVER, ?MODULE).

start_link() -> start_link(#{}).

%% Opts: timeout_ms, sweep_ms
start_link(Opts) ->
  gen_server:start_link({local, ?SERVER}, ?MODULE, Opts, []).

%% @doc Adds a chunk. Returns {complete, Payload} (inflated when flagged
%% ZLIB) for the chunk that completes the message, incomplete otherwise;
%% {error, {inflate_failed, Reason}} when the completed ZLIB payload is corrupt
%% or inflates past ?FRAME_MAX_INFLATED_BYTES (the message is dropped).
-spec add(term(), #nerl_frame{}) -> {complete, binary()} | incomplete | {error, term()}.
add(Key, Frame) -> add(Key, Frame, undefined).

%% Owner: entity whose stats count a timeout of this message (or undefined)
%% The first chunk of a message fixes its chunk count: a chunk of the same Key
%% with another count (remote input, or a sender that restarted its message
%% ids) is dropped with {error, {chunk_count_mismatch, Cnt, Expected}}, so a
%% message never completes with a chunk missing.
add(Key, Frame = #nerl_frame{chunk_cnt = Cnt}, Owner) ->
  try
    MetaKey = {meta, Key},
    _ = ets:insert_new(?REASSEMBLY_ETS, {MetaKey, 0, Cnt, erlang:monotonic_time(millisecond), Owner}),
    case ets:lookup(?REASSEMBLY_ETS, MetaKey) of
      [{_, _, Cnt, _, _}] -> add_part(Key, Frame, Owner);
      [{_, _, Expected, _, _}] -> {error, {chunk_count_mismatch, Cnt, Expected}};
      [] -> incomplete % completed by another process meanwhile: a duplicate
    end
  catch error:badarg -> {error, reassembler_not_running}
  end.

add_part(Key, #nerl_frame{chunk_idx = Idx, chunk_cnt = Cnt, flags = Flags, payload = Payload}, Owner) ->
  case ets:insert_new(?REASSEMBLY_ETS, {{part, Key, Idx}, Payload}) of
    false -> incomplete; % duplicate chunk
    true ->
      MetaKey = {meta, Key},
      Now = erlang:monotonic_time(millisecond),
      Received = ets:update_counter(?REASSEMBLY_ETS, MetaKey, {2, 1}, {MetaKey, 0, Cnt, Now, Owner}),
      case Received >= Cnt of
        false ->
          %% still arriving: the timeout runs from the latest chunk
          ets:update_element(?REASSEMBLY_ETS, MetaKey, {4, Now}),
          incomplete;
        true ->
          Parts = [ets:take(?REASSEMBLY_ETS, {part, Key, I}) || I <- lists:seq(0, Cnt - 1)],
          ets:delete(?REASSEMBLY_ETS, MetaKey),
          case lists:member([], Parts) of
            true -> {error, missing_chunks}; % a chunk deleted by a sweep racing with this message
            false ->
              case nerlFrame:maybe_inflate(Flags, iolist_to_binary([P || [{_, P}] <- Parts])) of
                {ok, Whole} -> {complete, Whole};
                {error, Reason} -> {error, {inflate_failed, Reason}}
              end
          end
      end
  end.

%% @doc Drops now the incomplete messages without a chunk for longer than the timeout.
-spec sweep() -> non_neg_integer().
sweep() -> gen_server:call(?SERVER, sweep).

%% @doc Keys of the incomplete messages.
-spec pending() -> [term()].
pending() -> [Key || {{meta, Key}, _, _, _, _} <- ets:tab2list(?REASSEMBLY_ETS)].

-spec set_timeout(pos_integer()) -> ok.
set_timeout(Ms) -> gen_server:call(?SERVER, {set_timeout, Ms}).

init(Opts) ->
  ets:new(?REASSEMBLY_ETS, [named_table, public, set, {write_concurrency, true}]),
  State = #{timeout_ms => maps:get(timeout_ms, Opts, ?REASSEMBLY_TIMEOUT_MS),
            sweep_ms => maps:get(sweep_ms, Opts, ?REASSEMBLY_SWEEP_MS)},
  schedule(State),
  {ok, State}.

handle_call(sweep, _From, State) -> {reply, do_sweep(State), State};
handle_call({set_timeout, Ms}, _From, State) -> {reply, ok, State#{timeout_ms => Ms}};
handle_call(_Req, _From, State) -> {reply, {error, unknown_call}, State}.

handle_cast(_Msg, State) -> {noreply, State}.

handle_info(sweep, State) ->
  _ = do_sweep(State),
  schedule(State),
  {noreply, State};
handle_info(_Info, State) -> {noreply, State}.

terminate(_Reason, _State) -> ok.

schedule(#{sweep_ms := Ms}) -> erlang:send_after(Ms, self(), sweep).

do_sweep(#{timeout_ms := Timeout}) ->
  Oldest = erlang:monotonic_time(millisecond) - Timeout,
  Expired = ets:select(?REASSEMBLY_ETS, [{{{meta, '$1'}, '$2', '$3', '$4', '$5'}, [{'<', '$4', Oldest}],
                                          [{{'$1', '$2', '$3', '$5'}}]}]),
  lists:foreach(fun({Key, Received, Cnt, Owner}) ->
                    ets:delete(?REASSEMBLY_ETS, {meta, Key}),
                    ets:match_delete(?REASSEMBLY_ETS, {{part, Key, '_'}, '_'}),
                    ?LOG_WARNING("chunked message ~p incomplete after ~p ms (~p of ~p chunks): dropped",
                                 [Key, Timeout, Received, Cnt]),
                    nerlTransport:count(?STAT_REASSEMBLY_TIMEOUTS),
                    nerlTransport:count_entity(Owner, ?STAT_REASSEMBLY_TIMEOUTS, 1)
                end, Expired),
  length(Expired).
