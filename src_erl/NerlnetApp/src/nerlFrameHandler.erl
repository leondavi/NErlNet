%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Cowboy handler of POST /nerlFrame (contract K9).
%%%
%%% The body holds one or more NerlFrames. For each frame:
%%%   * destinations equal to this entity: the payload (reassembled when
%%%     chunked) goes to HandlerMod:dispatch(Action, Payload, HandlerState)
%%%     (K7), looked up in the action table of the route;
%%%   * other destinations (routers): pass-through forwarding with
%%%     nerlTransport:forward_frames/3 - header parsed only, regrouped by next
%%%     hop, payload forwarded as a sub-binary. The handler waits for room in
%%%     the next link (back-pressure to the previous hop, at most
%%%     ?LINK_FORWARD_ADMISSION_MS) before replying.
%%% Replies 200, or 400 when the body is not a valid frame sequence (frames
%%% before the error are processed).
%%%
%%% Route state (route/1 builds it from the entity's other routes):
%%%   #{actions := #{ActionBin => {HandlerMod, ActionAtom, HandlerState}},
%%%     entity => Name,                % default: the cowboy listener name
%%%     default => {HandlerMod, State}} % unknown actions: Mod:dispatch(ActionBin, Payload, State)
%% route/2 option handler_state => full passes the whole route state to
%% dispatch/3 (main server handlers) instead of the state after the action.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFrameHandler).
-author("David Leon").

-include("nerl_tools.hrl").
-include("nerlTransport.hrl").

-export([init/2, route/1, route/2, actions/1, handle_body/2]).
-export([deliverer_loop/0]).

%% @doc The /nerlFrame route of an entity whose other routes are Routes. Only
%% handlers exporting dispatch/3 are reachable through frames; the action
%% table is registered for the local fast path (nerlLocalRegistry).
-spec route(list()) -> {string(), module(), map()}.
route(Routes) -> route(Routes, #{}).

-spec route(list(), map()) -> {string(), module(), map()}.
route(Routes, Extra) ->
  Actions = actions(Routes, maps:get(handler_state, Extra, rest)),
  lists:foreach(fun(Pid) -> nerlLocalRegistry:register_actions(Pid, Actions) end, entity_pids(Routes)),
  {"/" ++ ?FRAME_PATH, ?MODULE, (maps:remove(handler_state, Extra))#{actions => Actions}}.

%% @doc Action table from cowboy routes {Path, Handler, State} or
%% {Path, Constraints, Handler, State}; State = [ActionAtom | HandlerState]
%% (or a state without action: the path names the action).
-spec actions(list()) -> map().
actions(Routes) -> actions(Routes, rest).

actions(Routes, HandlerStateMode) ->
  lists:foldl(fun(Route, Acc) ->
                  {Path, Mod, State} = case Route of
                                         {P, M, S} -> {P, M, S};
                                         {P, _Constraints, M, S} -> {P, M, S}
                                       end,
                  ActionBin = path_action(Path),
                  case ActionBin =/= <<?FRAME_PATH>> andalso dispatches(Mod) of
                    false -> Acc;
                    true ->
                      {ActionAtom, HandlerState} = case {State, HandlerStateMode} of
                                                     {[A | _], full} when is_atom(A) -> {A, State};
                                                     {[A | Rest], rest} when is_atom(A) -> {A, Rest};
                                                     _ -> {binary_to_atom(ActionBin), State}
                                                   end,
                      Acc#{ActionBin => {Mod, ActionAtom, HandlerState}}
                  end
              end, #{}, Routes).

path_action("/" ++ Path) -> unicode:characters_to_binary(Path);
path_action(<<"/", Path/binary>>) -> Path;
path_action(Path) -> unicode:characters_to_binary(Path).

dispatches(Mod) ->
  _ = code:ensure_loaded(Mod),
  erlang:function_exported(Mod, dispatch, 3).

entity_pids(Routes) ->
  lists:usort([Pid || Route <- Routes,
                      State <- [element(tuple_size(Route), Route)],
                      is_list(State),
                      Pid <- State, is_pid(Pid)]).

init(Req0, State) ->
  {Req1, Body} = read_parts(Req0, []),
  Self = maps:get(entity, State, listener_entity(Req0)),
  {Code, Reply} = case handle_body(Body, State#{entity => Self}) of
                    ok -> {200, <<>>};
                    {error, Reason} -> {400, iolist_to_binary(io_lib:format("~p", [Reason]))}
                  end,
  Req = cowboy_req:reply(Code, #{<<"content-type">> => <<"text/plain">>}, Reply, Req1),
  {ok, Req, State}.

%% The body as cowboy delivers it (?FRAME_READ_BYTES pieces): frames are parsed
%% across the pieces and forwarded payloads keep them, so a router never
%% joins a large body.
read_parts(Req0, Acc) ->
  case cowboy_req:read_body(Req0, #{length => ?FRAME_READ_BYTES, period => ?HTTP_BODY_PERIOD_MS}) of
    {more, Data, Req} -> read_parts(Req, [Data | Acc]);
    {ok, Data, Req} -> {Req, lists:reverse([Data | Acc])}
  end.

listener_entity(#{ref := Ref}) when is_atom(Ref) -> Ref;
listener_entity(_) -> undefined.

%% @doc Processes a /nerlFrame body (binary or list of binaries) for the
%% entity in State (also used by tests).
-spec handle_body(binary() | [binary()], map()) -> ok | {error, term()}.
handle_body(Body, State) when is_binary(Body) -> handle_body([Body], State);
handle_body(Body, State = #{entity := Self}) ->
  {Frames, Result} = case nerlFrame:decode_parts(Body) of
                       {ok, Fs} -> {Fs, ok};
                       {error, Reason, Fs} ->
                         ?LOG_ERROR("~p: malformed /~s body (~p) after ~p frame(s)", [Self, ?FRAME_PATH, Reason, length(Fs)]),
                         nerlTransport:count(?STAT_FRAMES_MALFORMED),
                         nerlTransport:count_entity(Self, bad_messages, 1),
                         {Fs, {error, Reason}}
                     end,
  {Local, Remote} = split(Frames, Self),
  case Remote of
    [] -> ok;
    _ ->
      %% messages: whole frames and first chunks (a chunked message counts
      %% once, as on the legacy path); bytes: payload bytes of the frames (the
      %% payload of a whole message is term_to_binary(Body), what the legacy
      %% path counts as the external size of the message; the chunks of a
      %% message add up to it). A frame also addressed to this entity is
      %% counted once, by the entity handling its part (a router counts a
      %% /broadcast it handles and forwards once as well).
      Fwd = forward_only(Frames, Self),
      nerlTransport:count_entity(Self, messages_received, length([x || #nerl_frame{chunk_idx = 0} <- Fwd])),
      nerlTransport:count_entity(Self, bytes_received, lists:sum([iolist_size(P) || #nerl_frame{payload = P} <- Fwd])),
      {ok, N, Bytes} = nerlTransport:forward_frames(Self, Remote, {wait, ?LINK_FORWARD_ADMISSION_MS}),
      nerlTransport:count_entity(Self, messages_sent, N),
      nerlTransport:count_entity(Self, bytes_sent, Bytes)
  end,
  deliver_ordered(Local, Self, State),
  Result.

%% Local frames are delivered by the entity's deliverer process (one per
%% entity, FIFO), so the HTTP reply does not wait for reassembly and dispatch
%% while the order of deliveries stays the order of the requests. A busy
%% deliverer makes the handler wait (back-pressure).
deliver_ordered([], _Self, _State) -> ok;
deliver_ordered(Frames, Self, State) ->
  case nerlLinkRegistry:deliverer(Self) of
    {ok, Pid} ->
      case erlang:process_info(Pid, message_queue_len) of
        {message_queue_len, N} when N < ?FRAME_DELIVERY_QUEUE_MAX ->
          Pid ! {deliver, Frames, Self, State, none};
        _ ->
          Ref = erlang:monitor(process, Pid),
          Pid ! {deliver, Frames, Self, State, {self(), Ref}},
          receive
            {Ref, delivered} -> erlang:demonitor(Ref, [flush]);
            {'DOWN', Ref, process, Pid, _} -> ok
          end
      end;
    {error, _} -> lists:foreach(fun(F) -> deliver(F, Self, State) end, Frames)
  end.

%% @private deliverer process (started by nerlLinkRegistry:deliverer/1). An
%% idle deliverer hibernates like an idle link sender: its heap still
%% references the payloads it delivered last (a model, a large batch), which
%% are released only by a collection.
deliverer_loop() ->
  receive
    {deliver, Frames, Self, State, ReplyTo} ->
      lists:foreach(fun(F) -> deliver(F, Self, State) end, Frames),
      case ReplyTo of
        {Pid, Ref} -> Pid ! {Ref, delivered};
        none -> ok
      end,
      deliverer_loop();
    stop -> ok
  after ?LINK_HIBERNATE_AFTER_MS ->
    erlang:hibernate(?MODULE, deliverer_loop, [])
  end.

%% frames (or parts of their destination lists) for this entity / for others
split(Frames, undefined) -> {Frames, []};
split(Frames, Self) ->
  SelfBin = atom_to_binary(Self),
  lists:foldr(fun(F = #nerl_frame{dsts = Dsts}, {L, R}) ->
                  case lists:member(SelfBin, Dsts) of
                    false -> {L, [F | R]};
                    true ->
                      L2 = [F | L],
                      case Dsts -- [SelfBin] of
                        [] -> {L2, R};
                        Others -> {L2, [F#nerl_frame{dsts = Others} | R]}
                      end
                  end
              end, {[], []}, Frames).

%% frames none of whose destinations is this entity
forward_only(Frames, Self) ->
  SelfBin = atom_to_binary(Self),
  [F || F = #nerl_frame{dsts = Dsts} <- Frames, not lists:member(SelfBin, Dsts)].

deliver(F = #nerl_frame{src = Src, msg_id = Id, flags = Flags}, Self, State) ->
  case nerlFrame:is_chunk(F) of
    false ->
      case nerlFrame:maybe_inflate(Flags, nerlFrame:payload_bin(F)) of
        {ok, Payload} -> dispatch(F, Payload, Self, State);
        {error, Reason} -> inflate_failed(Self, Src, Id, Reason)
      end;
    true ->
      case nerlFrameReassembler:add({Self, Src, Id}, F, Self) of
        {complete, Payload} -> dispatch(F, Payload, Self, State);
        incomplete -> ok;
        {error, {inflate_failed, Reason}} -> inflate_failed(Self, Src, Id, Reason);
        {error, Reason} -> ?LOG_ERROR("~p: chunk of ~p/~p dropped: ~p", [Self, Src, Id, Reason])
      end
  end.

%% a ZLIB message that is corrupt or too large (zip bomb): dropped and counted.
%% Local frames are delivered after the HTTP reply, so there is no 400 for it.
inflate_failed(Self, Src, Id, Reason) ->
  ?LOG_ERROR("~p: message ~p/~p dropped, payload not inflated: ~p", [Self, Src, Id, Reason]),
  nerlTransport:count(?STAT_FRAMES_INFLATE_FAILED),
  nerlTransport:count_entity(Self, bad_messages, 1).

dispatch(#nerl_frame{action = Action}, Payload, Self, State) ->
  Result = case maps:find(Action, maps:get(actions, State, #{})) of
             {ok, {Mod, ActionAtom, HandlerState}} -> catch Mod:dispatch(ActionAtom, Payload, HandlerState);
             error ->
               case maps:find(default, State) of
                 {ok, {Mod, HandlerState}} -> catch Mod:dispatch(Action, Payload, HandlerState);
                 error -> {error, {unknown_action, Action}}
               end
           end,
  case Result of
    ok -> ok;
    Other ->
      ?LOG_WARNING("~p: frame action ~s not handled: ~p", [Self, Action, Other]),
      nerlTransport:count_entity(Self, bad_messages, 1)
  end.
