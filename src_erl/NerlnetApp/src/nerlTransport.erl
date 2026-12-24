%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Nerlnet transport API (contract K8).
%%%
%%% Entities hand messages to the transport instead of doing HTTP themselves:
%%%   send(From, Dests, Action, Body)            routes from entity From
%%%   send_via(RouterHost, RouterPort, Dests, Action, Body)
%%%                                              through the given router
%%%                                              (nerl_tools:http_router_request/5)
%%% Both return as soon as the message is queued on the link sender of the
%%% directed edge (local entity -> next hop), see nerlLinkSender. The caller
%%% only waits when that queue is full (back-pressure, ?LINK_LOCAL_ADMISSION_MS).
%%%
%%% Wire per link (transport.wire, K6): legacy requests (/unicast, /broadcast,
%%% /<action>) or NerlFrame (/nerlFrame, K9). Messages to the apiServer are
%%% always legacy; a peer without /nerlFrame (404) downgrades its link.
%%% Local fast path (transport.localFastPath): a destination living in this
%%% BEAM gets the message through HandlerMod:dispatch/3 without HTTP, unless
%%% linksProperties emulate a link on the path.
%%%
%%% The transport is supervised by nerlTransportSup (nerlnetApp_sup child) and
%%% configured per deployment by nerlnetDeploy (configure/1 resets it).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlTransport).
-author("David Leon").

-include("nerl_tools.hrl").
-include("nerlTransport.hrl").

-export([send/4, send_via/5, class_of/1]).
-export([ensure_started/0, configure/1, reset/0, config/0]).
-export([register_entity/2, unregister_entity/1, set_origin/1, origin/0, bind_local_entities/0]).
-export([route/2, link_for/2, enqueue/3, forward_frames/3, await_forward_room/3]).
-export([routing/0, detour_tables/1, forwarding_path/2, note_forwarded/3, note_no_route/2, entity_route_stats/1, route_stat_key/2, entity_ref/2]).
-export([frame_item/5, legacy_item/5, final_legacy_item/4, frame_to_legacy/3, legacy_api_body/1]).
-export([decode_router_body/1, wire_size/1, links_properties/0]).
-export([local_deliver/3, link_pids/1, links_info/0]).
-export([count/1, count/2, count_entity/3, counters/0, entity_stats/1]).

-type dest() :: atom().
-type action() :: string() | binary() | atom().

%%% ==================================================================
%%% Sending
%%% ==================================================================

%% @doc Sends Body to Dests from entity From (registered with
%% register_entity/2): next hop per destination from the entity's graph.
-spec send(atom(), [dest()], action(), term()) -> ok | {error, term()}.
send(_From, [], _Action, _Body) ->
  ?LOG_ERROR("nerlTransport:send with an empty destination list"),
  {error, empty_destinations};
send(From, Dests, Action, Body) ->
  ensure_started(),
  Cfg = config(),
  Remote = fast_path(From, Dests, Action, Body, Cfg),
  Groups = lists:foldl(fun(D, Acc) ->
                           NextHop = route(From, D),
                           maps:update_with(NextHop, fun(L) -> L ++ [D] end, [D], Acc)
                       end, #{}, Remote),
  Results = maps:fold(fun(no_route, Unknown, Acc) ->
                          ?LOG_ERROR("~p: no route to ~p", [From, Unknown]),
                          [{error, {no_route, Unknown}} | Acc];
                         ({Name, Host, Port}, GroupDests, Acc) ->
                          [send_group(From, {From, Host, Port}, Name, GroupDests, Action, Body, Cfg) | Acc]
                      end, [], Groups),
  first_error(Results).

%% @doc Sends Body to Dests through the router at RouterHost:RouterPort (the
%% call of nerl_tools:http_router_request/5).
-spec send_via(string() | binary(), integer(), [dest()], action(), term()) -> ok | {error, term()}.
send_via(_Host, _Port, [], _Action, _Body) ->
  ?LOG_ERROR("Empty DestinationsList is given!"),
  {error, empty_destinations};
send_via(Host0, Port, Dests, Action, Body) ->
  ensure_started(),
  Cfg = config(),
  Origin = origin(),
  Remote = fast_path(Origin, Dests, Action, Body, Cfg),
  send_router(Origin, {origin_key(Origin), host_str(Host0), Port}, Remote, Action, Body, Cfg).

send_group(_From, Key, Name, [Name], Action, Body, Cfg) -> % next hop is the destination
  Class = class_of(Action),
  Item = case Name =:= ?API_SERVER_ATOM orelse maps:get(wire, Cfg) =:= legacy of
           true -> final_legacy_item(Class, Name, Action, Body);
           false -> frame_item(Class, Action, src_name(element(1, Key)), [Name], Body)
         end,
  enqueue_item(Key, Item);
send_group(From, Key, _Router, Dests, Action, Body, Cfg) ->
  send_router(From, Key, Dests, Action, Body, Cfg).

%% Dests through the router of link Key: frames (or legacy wrappers), the
%% apiServer always as a legacy request
send_router(_Origin, _Key, [], _Action, _Body, _Cfg) -> ok;
send_router(Origin, Key, Dests, Action, Body, Cfg) ->
  Class = class_of(Action),
  {Api, Others} = lists:partition(fun(D) -> D =:= ?API_SERVER_ATOM end, Dests),
  R1 = case Others of
         [] -> ok;
         _ ->
           Item = case maps:get(wire, Cfg) of
                    frame -> frame_item(Class, Action, src_name(Origin), Others, Body);
                    legacy -> legacy_item(Class, Others, Action, Body, undefined)
                  end,
           enqueue_item(Key, Item)
       end,
  R2 = case Api of
         [] -> ok;
         _ -> enqueue(Key, legacy_item(Class, Api, Action, Body, undefined), {wait, ?LINK_LOCAL_ADMISSION_MS})
       end,
  first_error([R1, R2]).

%% a message refused by frame_item/5 is not queued
enqueue_item(_Key, {error, _} = Err) -> Err;
enqueue_item(Key, Item) -> enqueue(Key, Item, {wait, ?LINK_LOCAL_ADMISSION_MS}).

%% @doc Queues an item on the link Key = {Origin, Host, Port} (created on demand).
-spec enqueue(term(), #link_item{}, nowait | force | {wait, non_neg_integer()}) -> ok | {error, term()}.
enqueue(_Key, {error, _} = Refused, _Mode) -> Refused; % an item the transport refused to build
enqueue(Key, Item, Mode) ->
  Found = case nerlLinkRegistry:lookup_link(Key) of
            {ok, _} = Ok -> Ok;
            error -> link_for(Key, config())
          end,
  case Found of
    {ok, Link} -> nerlLinkSender:enqueue(Link, Item, Mode);
    {error, _} = Err -> Err
  end.

%% @doc Forwards frames received by entity Self to their (non-local)
%% destinations: TTL check, regroup by next hop, rewritten header, payload
%% passed through untouched. Returns the number of messages queued (whole
%% frames and first chunks, one count per next hop a message is queued for,
%% as the legacy path counts) and the sum of the payload bytes of the queued
%% frames. A destination without a route or a frame its link refuses (full
%% queue) is dropped and counted (messages_dropped, router.no_route) without
%% affecting the frames queued for the other next hops.
-spec forward_frames(atom(), [#nerl_frame{}], nowait | force | {wait, non_neg_integer()}) ->
        {ok, non_neg_integer(), non_neg_integer()}.
forward_frames(Self, Frames, Mode0) ->
  Cfg = config(),
  %% {wait, Ms}: Ms in all for the links of this body, not Ms per link
  Deadline = case Mode0 of
               {wait, Ms0} -> erlang:monotonic_time(millisecond) + Ms0;
               _ -> undefined
             end,
  PerLink = lists:foldl(fun(F, Acc) -> forward_frame(Self, F, Cfg, Acc) end, #{}, Frames),
  maps:fold(fun(Key = {_, _, _, Hop}, Items, {ok, N, B}) ->
                LinkKey = erlang:delete_element(4, Key),
                Ordered = lists:reverse(Items),
                Mode = case Deadline of
                         undefined -> Mode0;
                         _ -> {wait, max(0, Deadline - erlang:monotonic_time(millisecond))}
                       end,
                Queued = case link_for(LinkKey, Cfg) of
                           {ok, Link} -> nerlLinkSender:enqueue_all(Link, Ordered, Mode);
                           {error, Reason} ->
                             ?LOG_WARNING("~p: no link towards ~p: ~p - ~p frame(s) dropped",
                                          [Self, Hop, Reason, length(Ordered)]),
                             []
                         end,
                Firsts = [I || I = #link_item{frame = #nerl_frame{chunk_idx = 0}} <- Queued],
                Dropped = length([x || #link_item{frame = #nerl_frame{chunk_idx = 0}} <- Ordered]) - length(Firsts),
                Dropped > 0 andalso count_entity(Self, messages_dropped, Dropped),
                note_forwarded(Self, Hop, [I#link_item.dests || I <- Firsts]),
                {ok, N + length(Firsts), lists:foldl(fun(#link_item{bytes = IB}, Acc) -> Acc + IB end, B, Queued)}
            end, {ok, 0, 0}, PerLink).

%% a message counts once (its whole frame or first chunk), like messages_dropped
forward_frame(Self, #nerl_frame{ttl = Ttl, src = Src, msg_id = Id, chunk_idx = Idx}, _Cfg, PerLink) when Ttl =< 1 ->
  Idx =:= 0 andalso
    begin
      ?LOG_WARNING("~p: TTL expired for message ~p of ~s - dropped", [Self, Id, Src]),
      count(?STAT_TTL_EXPIRED),
      count_entity(Self, ?STAT_TTL_EXPIRED, 1)
    end,
  PerLink;
forward_frame(Self, F = #nerl_frame{dsts = Dsts, ttl = Ttl, action = Action, class = Class}, Cfg, PerLink) ->
  Remote = case maps:get(local_fast_path, Cfg) of
             true -> [D || D <- Dsts, not fast_path_frame(Self, D, F, Cfg)];
             false -> Dsts
           end,
  Groups = lists:foldl(fun(D, Acc) ->
                           NH = route(Self, D),
                           maps:update_with(NH, fun(L) -> [D | L] end, [D], Acc)
                       end, #{}, Remote),
  maps:fold(fun(no_route, Unknown, PL) ->
                ?LOG_ERROR("~p: no route to ~p - frame dropped", [Self, Unknown]),
                F#nerl_frame.chunk_idx =:= 0 andalso
                  begin
                    count_entity(Self, messages_dropped, 1),
                    note_no_route(Self, length(Unknown))
                  end,
                PL;
               ({Name, Host, Port}, GroupRev, PL) ->
                Group = lists:reverse(GroupRev),
                NewF = F#nerl_frame{dsts = Group, ttl = Ttl - 1},
                Item = #link_item{kind = frame, class = Class, dests = Group,
                                  bytes = iolist_size(F#nerl_frame.payload), barrier = is_barrier(Action),
                                  frame = NewF, header = nerlFrame:encode_header(NewF)},
                Key = {Self, Host, Port, Name},
                maps:update_with(Key, fun(L) -> [Item | L] end, [Item], PL)
            end, PerLink, Groups).

%% @doc Back-pressure for the legacy router path: waits (up to Ms in all)
%% until the links from router Self towards the destinations of a decoded
%% /unicast or /broadcast body have room for the message class. Each link is
%% waited for once, however many destinations it carries; links that do not
%% exist yet always have room. A destination may be an atom, a binary or a
%% string.
-spec await_forward_room(atom(), term(), non_neg_integer()) -> ok.
await_forward_room(Self, {Dests, {Action, _}}, Ms) ->
  Class = class_of(Action),
  Keys = lists:usort([{Self, Host, Port} || D <- dest_list(Dests), {_, Host, Port} <- [safe_route(Self, D)]]),
  Deadline = erlang:monotonic_time(millisecond) + Ms,
  lists:foreach(fun(Key) ->
                    case nerlLinkRegistry:lookup_link(Key) of
                      {ok, Link} ->
                        Left = max(0, Deadline - erlang:monotonic_time(millisecond)),
                        _ = nerlLinkSender:await_room(Link, Class, Left), ok;
                      error -> ok
                    end
                end, Keys);
await_forward_room(_Self, _Term, _Ms) -> ok.

%% destinations of a legacy router body: a list of names, or one name (a
%% string is one name, not a list of characters)
dest_list([]) -> [];
dest_list([H | _] = L) when not is_integer(H) -> L;
dest_list(One) -> [One].

safe_route(Self, Dest) ->
  try route(Self, dest_name(Dest))
  catch _:_ -> no_route
  end.

dest_name(D) when is_atom(D); is_binary(D) -> D;
dest_name(D) when is_list(D) -> unicode:characters_to_binary(D);
dest_name(_) -> <<>>.

%%% ==================================================================
%%% Items
%%% ==================================================================

%% @doc Frame item of a whole message; Payload = term_to_binary(Body).
%% A payload above ?FRAME_MAX_INFLATED_BYTES (more than an entity accepts) is
%% refused: logged, counted as frames_too_large, {error, {message_too_large,
%% Size, Max}}.
-spec frame_item(0..3, action(), binary(), [dest()], term()) -> #link_item{} | {error, term()}.
frame_item(Class, Action, Src, Dests, Body) ->
  Payload = term_to_binary(Body),
  Cfg = config(),
  Max = maps:get(max_message, Cfg, ?FRAME_MAX_INFLATED_BYTES),
  case byte_size(Payload) of
    Size when Size > Max ->
      ?LOG_ERROR("~s message of ~p bytes to ~p not sent: above the frame limit of ~p bytes",
                 [to_bin(Action), Size, Dests, Max]),
      count(?STAT_FRAMES_TOO_LARGE),
      {error, {message_too_large, Size, Max}};
    _ -> frame_item(Class, Action, Src, Dests, Payload, maps:get(max_chunk, Cfg), maps:get(ttl, Cfg, ?FRAME_DEFAULT_TTL))
  end.

%% Ttl: initial TTL of the frame (nerlnetSettings.routing.ttl)
frame_item(Class, Action, Src, Dests, Payload, MaxChunk, Ttl) ->
  F = (nerlFrame:new(Class, next_msg_id(), Action, Src, Dests, Payload))#nerl_frame{ttl = Ttl},
  Header = case byte_size(Payload) =< MaxChunk of
             true -> nerlFrame:encode_header(F);
             false -> undefined % chunked by the link sender
           end,
  #link_item{kind = frame, class = Class, dests = F#nerl_frame.dsts, bytes = byte_size(Payload),
             barrier = is_barrier(Action), frame = F, header = Header}.

%% @doc Legacy router request: /unicast term_to_binary({Dest, {Action, Body}})
%% or /broadcast term_to_binary({Dests, {Action, Body}}). EncodedBody is the
%% already encoded request body or undefined. A Body still encoded
%% ({?ENCODED_BODY, BodyExt}, see decode_router_body/1) is not decoded: the
%% request body is built around it.
-spec legacy_item(0..3, [dest()], action(), term(), binary() | undefined) -> #link_item{}.
legacy_item(Class, Dests, Action, Body, EncodedBody) ->
  {Path, Bin} = case {Dests, EncodedBody, Body} of
                  {[Dest], undefined, {?ENCODED_BODY, Ext}} -> {"unicast", nerlFrame:legacy_unicast_ext(Dest, Action, Ext)};
                  {_, undefined, {?ENCODED_BODY, Ext}} -> {"broadcast", nerlFrame:legacy_broadcast_ext(Dests, Action, Ext)};
                  {[Dest], undefined, _} -> {"unicast", term_to_binary({Dest, {Action, Body}})};
                  {_, undefined, _} -> {"broadcast", term_to_binary({Dests, {Action, Body}})};
                  {[_], Enc, _} -> {"unicast", Enc};
                  {_, Enc, _} -> {"broadcast", Enc}
                end,
  #link_item{kind = legacy, class = Class, dests = [to_bin(D) || D <- Dests], bytes = iolist_size(Bin),
             barrier = is_barrier(Action), path = Path, ctype = ?HTTP_CONTENT_TYPE_FORM_URLENCODED, body = Bin}.

%% @doc Legacy request to the destination itself: /<Action> with
%% term_to_binary(Body), or the apiServer body (JSON / text) for the apiServer.
%% A Body still encoded ({?ENCODED_BODY, BodyExt}) is sent as it is (decoded
%% only for the apiServer).
%% The action becomes the path of the request line: an action that is not a
%% plain name (remote input forwarded by a router: CRLF, spaces, characters
%% above 255) is refused with {error, {bad_action, Action}}.
-spec final_legacy_item(0..3, dest(), action(), term()) -> #link_item{} | {error, {bad_action, term()}}.
final_legacy_item(Class, Dest, Action, Body) ->
  case valid_action(Action) of
    true -> final_item(Class, Dest, Action, Body);
    false -> bad_action(Action)
  end.

final_item(Class, ?API_SERVER_ATOM, Action, {?ENCODED_BODY, Ext}) ->
  case nerl_tools:safe_binary_to_term(<<131, Ext/binary>>) of
    {ok, Body} -> final_item(Class, ?API_SERVER_ATOM, Action, Body);
    {error, _} -> encoded_final_item(Class, ?API_SERVER_ATOM, Action, Ext)
  end;
final_item(Class, Dest, Action, {?ENCODED_BODY, Ext}) ->
  encoded_final_item(Class, Dest, Action, Ext);
final_item(Class, Dest, Action, Body) ->
  {CType, Bin} = case Dest of
                   ?API_SERVER_ATOM -> legacy_api_body(Body);
                   _ -> {?HTTP_CONTENT_TYPE_FORM_URLENCODED, term_to_binary(Body)}
                 end,
  #link_item{kind = legacy, class = Class, dests = [to_bin(Dest)], bytes = iolist_size(Bin),
             barrier = is_barrier(Action), path = to_list(Action), ctype = CType, body = Bin}.

%% an action is a name: [A-Za-z0-9_.-], 1 to 255 characters
-spec valid_action(term()) -> boolean().
valid_action(Action) ->
  case catch to_list(Action) of
    L when is_list(L), L =/= [], length(L) =< 255 -> lists:all(fun action_char/1, L);
    _ -> false
  end.

action_char(C) when C >= $a, C =< $z -> true;
action_char(C) when C >= $A, C =< $Z -> true;
action_char(C) when C >= $0, C =< $9 -> true;
action_char(C) -> C =:= $_ orelse C =:= $- orelse C =:= $..

bad_action(Action) ->
  ?LOG_WARNING("message with action ~P refused: not a plain name", [Action, 8]),
  {error, {bad_action, Action}}.

encoded_final_item(Class, Dest, Action, Ext) ->
  #link_item{kind = legacy, class = Class, dests = [to_bin(Dest)], bytes = 1 + byte_size(Ext),
             barrier = is_barrier(Action), path = to_list(Action), ctype = ?HTTP_CONTENT_TYPE_FORM_URLENCODED,
             body = [<<131>>, Ext]}.

%% @doc Decodes a legacy router body (/unicast, /broadcast) for forwarding:
%% {ok, {Dest | Dests, {Action, Body}}}. A body with the plain layout of
%% term_to_binary/1 (nerlFrame:split_legacy_router_body/1) is not decoded:
%% Body is {?ENCODED_BODY, BodyExt} (a sub-binary of the request body), so the
%% router neither decodes nor encodes the message again; the destination
%% decodes it (safe). Any other body is decoded whole with [safe].
-spec decode_router_body(binary()) -> {ok, term()} | {error, term()}.
decode_router_body(Body) when is_binary(Body) ->
  case nerlFrame:split_legacy_router_body(Body) of
    {ok, Dests, Action, BodyExt} -> {ok, {Dests, {Action, {?ENCODED_BODY, BodyExt}}}};
    not_plain -> nerl_tools:safe_binary_to_term(Body)
  end;
decode_router_body(Other) -> nerl_tools:safe_binary_to_term(Other).

%% @doc Converts a frame item for a legacy peer: the destination gets
%% /<Action> with the payload as body (the payload is the legacy final-hop
%% body), a router gets /unicast or /broadcast built from the payload.
%% {error, Reason} when a ZLIB payload cannot be inflated (corrupt / too large)
%% or a payload for a router is not an external term.
-spec frame_to_legacy(binary(), #link_item{}, #nerl_frame{}) -> #link_item{} | {error, term()}.
frame_to_legacy(Peer, Item, F = #nerl_frame{flags = Flags}) ->
  case nerlFrame:maybe_inflate(Flags, nerlFrame:payload_bin(F)) of
    {ok, P} -> frame_to_legacy(Peer, Item, F, P);
    {error, Reason} -> {error, Reason}
  end.

frame_to_legacy(Peer, Item, F = #nerl_frame{action = Action, dsts = Dsts}, P) ->
  %% the action of a frame for the destination itself becomes the request path
  case Dsts =/= [Peer] orelse valid_action(Action) of
    true -> frame_to_legacy_item(Peer, Item, F, P);
    false -> bad_action(Action)
  end.

frame_to_legacy_item(Peer, Item, #nerl_frame{action = Action, dsts = Dsts}, P) ->
  {Path, CType, Body} =
    case Dsts of
      [Peer] when Peer =:= <<?API_SERVER_STR>> ->
        case nerl_tools:safe_binary_to_term(P) of
          {ok, Term} -> {CT, B} = legacy_api_body(Term), {binary_to_list(Action), CT, B};
          {error, _} -> {binary_to_list(Action), ?HTTP_CONTENT_TYPE_FORM_URLENCODED, P}
        end;
      [Peer] -> {binary_to_list(Action), ?HTTP_CONTENT_TYPE_FORM_URLENCODED, P};
      [Dest] -> {"unicast", ?HTTP_CONTENT_TYPE_FORM_URLENCODED, legacy_router_body(fun nerlFrame:legacy_unicast_body/3, Dest, Action, P)};
      _ -> {"broadcast", ?HTTP_CONTENT_TYPE_FORM_URLENCODED, legacy_router_body(fun nerlFrame:legacy_broadcast_body/3, Dsts, Action, P)}
    end,
  case Body of
    {error, _} = Error -> Error;
    _ -> Item#link_item{kind = legacy, path = Path, ctype = CType, body = Body, frame = undefined, header = undefined}
  end.

%% a forwarded payload is remote input: one that is not an external term is
%% refused ({error, {bad_frame_payload, Reason}}), the link sender drops it
legacy_router_body(Build, Dests, Action, Payload) ->
  try iolist_to_binary(Build(Dests, Action, Payload))
  catch error:{bad_frame_payload, Reason} -> {error, {bad_frame_payload, Reason}}
  end.

%% @doc Body of a request to the apiServer: {json, Term} as JSON, text otherwise.
-spec legacy_api_body(term()) -> {string(), binary()}.
legacy_api_body({json, Term}) -> {?HTTP_CONTENT_TYPE_JSON, jsx:encode(Term)};
legacy_api_body(A) when is_atom(A) -> {?HTTP_CONTENT_TYPE_FORM_URLENCODED, atom_to_binary(A)};
legacy_api_body(B) when is_binary(B) -> {?HTTP_CONTENT_TYPE_FORM_URLENCODED, B};
legacy_api_body(L) when is_list(L) ->
  {?HTTP_CONTENT_TYPE_FORM_URLENCODED, try iolist_to_binary(L) catch error:badarg -> unicode:characters_to_binary(L) end};
legacy_api_body(Other) -> {?HTTP_CONTENT_TYPE_FORM_URLENCODED, term_to_binary(Other)}.

%% @doc Bytes of a message as the statistics count them (stats:add_bytes_*):
%% its external term size, erlang:external_size/1. A body a router forwards
%% still encoded ({?ENCODED_BODY, BodyExt}, also inside the forwarded
%% {Action, {Dests, {MsgAction, Body}}} message) counts as the body it encodes,
%% so both router paths count the same bytes.
-spec wire_size(term()) -> non_neg_integer().
wire_size({?ENCODED_BODY, Ext}) when is_binary(Ext) -> 1 + byte_size(Ext);
wire_size({Kind, {Dests, {Action, {?ENCODED_BODY, Ext}}}}) when is_binary(Ext) ->
  erlang:external_size({Kind, {Dests, {Action, []}}}) - 1 + byte_size(Ext); % [] is 1 byte (NIL_EXT)
wire_size(Term) -> erlang:external_size(Term).

%%% ==================================================================
%%% Traffic classes (K8)
%%% ==================================================================

%% @doc 0 control, 1 fl, 2 data, 3 bulk.
-spec class_of(action()) -> 0..3.
class_of(Action) when is_binary(Action) ->
  Map = case persistent_term:get({?MODULE, class_map}, undefined) of
          undefined ->
            M = maps:from_list([{A, ?CLASS_CONTROL} || A <- ?CONTROL_ACTIONS] ++
                               [{A, ?CLASS_FL} || A <- ?FL_ACTIONS] ++
                               [{A, ?CLASS_DATA} || A <- ?DATA_ACTIONS]),
            persistent_term:put({?MODULE, class_map}, M),
            M;
          M -> M
        end,
  maps:get(Action, Map, ?CLASS_BULK);
class_of(Action) -> class_of(to_bin(Action)).

is_barrier(Action) -> lists:member(to_bin(Action), ?BARRIER_ACTIONS).

%%% ==================================================================
%%% Lifecycle and configuration
%%% ==================================================================

%% @doc Starts the transport (unlinked) unless it is running.
-spec ensure_started() -> ok.
ensure_started() ->
  case whereis(nerlLinkRegistry) of
    undefined ->
      case nerlTransportSup:start() of
        {ok, _} -> ok;
        {error, {already_started, _}} -> ok;
        {error, Reason} -> erlang:error({transport_start_failed, Reason})
      end;
    _ -> ok
  end.

%% @doc New deployment: resets the transport and applies the transport
%% settings (nerlSettings, K6). Opts: links_properties (nerlLinksProperties:
%% parse/2 result), graph (communication digraph of the device), routing
%% (nerlRouting:compute/1 tables of the deployment: next hops of every
%% entity; without them every entity routes by digraph:get_short_path/3,
%% which is policy 0), max_message (tests only, see config/0).
-spec configure(map()) -> ok.
configure(Opts) when is_map(Opts) ->
  ensure_started(),
  reset(),
  %% linksProperties under their own key: config/0 is read (copied) on every send
  ets:insert(?TRANSPORT_ETS, {links_properties, maps:get(links_properties, Opts, #{})}),
  ets:insert(?TRANSPORT_ETS, {config, build_config(Opts)}),
  %% the tables and what links / registrations need of them live under their
  %% own keys: config/0 (read by every send) stays small
  Routing = maps:get(routing, Opts, undefined),
  case Routing of
    undefined -> ok;
    Tables ->
      ets:insert(?TRANSPORT_ETS, {routing_tables, Tables}),
      ets:insert(?TRANSPORT_ETS, detour_rows(Tables))
  end,
  ets:insert(?TRANSPORT_ETS, {routing_extras, routing_extras(Routing)}),
  case maps:find(graph, Opts) of
    {ok, Graph} when Graph =/= undefined -> register_peers(Graph);
    _ -> ok
  end,
  ok.

%% @doc Stops every link and forgets routes, entities and counters.
-spec reset() -> ok.
reset() ->
  case whereis(nerlLinkRegistry) of
    undefined -> ok;
    _ ->
      nerlLinkRegistry:stop_links(),
      lists:foreach(fun(Pattern) -> ets:match_delete(?TRANSPORT_ETS, Pattern) end,
                    [{config, '_'}, {links_properties, '_'}, {routing_tables, '_'}, {routing_extras, '_'}, {{detour_tables, '_'}, '_'}, {{route, '_', '_'}, '_'}, {{fast_ok, '_', '_'}, '_'}, {{entity, '_'}, '_'},
                     {{peer, '_', '_'}, '_'}, {{counter, '_'}, '_'}]),
      nerlLocalRegistry:clear(),
      catch ets:delete_all_objects(?REASSEMBLY_ETS),
      atomics:put(transport_atomics(), ?ATOMIC_FAST_PATH, 0), % like the counter rows above
      ok
  end.

%% @doc Transport configuration: #{wire, local_fast_path, max_chunk, limits,
%% pipelining, links_properties, graph, max_message, ttl, configured_at}.
%% Built from the settings
%% when not configured. max_message (largest frame message sent) is
%% ?FRAME_MAX_INFLATED_BYTES unless configure/1 gets another (tests).
-spec config() -> map().
config() ->
  case catch ets:lookup(?TRANSPORT_ETS, config) of
    [{config, Cfg}] -> Cfg;
    _ ->
      Cfg = build_config(#{}),
      catch ets:insert(?TRANSPORT_ETS, {config, Cfg}),
      Cfg
  end.

build_config(Opts) ->
  T = nerlSettings:get(transport),
  QL = maps:get(queueLimits, T),
  #{wire => maps:get(wire, T),
    local_fast_path => maps:get(localFastPath, T),
    max_chunk => maps:get(maxChunkBytes, T),
    limits => {maps:get(control, QL), maps:get(fl, QL), maps:get(data, QL), maps:get(bulk, QL)},
    pipelining => maps:get(pipelining, T),
    seed => maps:get(seed, T),
    fast_path_lp => fast_path_lp(maps:get(links_properties, Opts, #{})),
    graph => maps:get(graph, Opts, undefined),
    max_message => maps:get(max_message, Opts, ?FRAME_MAX_INFLATED_BYTES),
    ttl => nerlSettings:get([routing, ttl]),
    configured_at => erlang:monotonic_time(millisecond)}. % origin of linksProperties outages

%% linksProperties as the local fast path sees them: none emulated (any
%% destination), a non-default "default" (every link emulated: never) or
%% some links (decided per forwarding path, fast_path_ok/3)
fast_path_lp(LP) ->
  Builtin = nerlLinksProperties:builtin_defaults(),
  case {map_size(maps:remove(default, LP)), maps:get(default, LP, Builtin) =:= Builtin} of
    {0, true} -> all;
    {_, false} -> none;
    {_, true} -> paths
  end.

%% @doc linksProperties of the deployment (nerlLinksProperties:parse/2), #{} when none.
-spec links_properties() -> map().
links_properties() ->
  case catch ets:lookup(?TRANSPORT_ETS, links_properties) of
    [{_, LP}] -> LP;
    _ -> #{}
  end.

%% What link creation and entity registration take from the routing
%% configuration: failover settings, router options (qos, failover) and the
%% entities keeping route.<dest>.<hop> stats.
routing_extras(Routing) ->
  #{failover => failover_settings(Routing),
    router_options => case Routing of
                        #{router_options := RO} -> RO;
                        _ -> #{}
                      end,
    route_stats => route_stats_set(Routing)}.

extras() ->
  case catch ets:lookup(?TRANSPORT_ETS, routing_extras) of
    [{_, Extras}] -> Extras;
    _ -> routing_extras(undefined)
  end.

%% nerlnetSettings.routing.failover (health of every link, detours of routers
%% with failover on)
failover_settings(#{settings := #{failover := F}}) -> F;
failover_settings(_) ->
  F = nerlSettings:get([routing, failover]),
  #{fail_threshold => maps:get(failThreshold, F), hold_down_ms => maps:get(holdDownMs, F),
    revert => maps:get(revert, F), revert_quiet_ms => maps:get(revertQuietMs, F)}.

%% entities keeping per-destination route.<dest>.<hop> stats: routing.routeStats
%% or a policy other than 0 (nerlRouting:route_stats_enabled/2)
route_stats_set(undefined) ->
  case nerlSettings:get([routing, routeStats]) of
    true -> all;
    false -> #{}
  end;
route_stats_set(Tables = #{graph := G}) ->
  maps:from_list([{V, true} || V <- maps:get(vertices, nerlRouting:graph(G)),
                               nerlRouting:route_stats_enabled(Tables, V)]).


%%% ==================================================================
%%% Entities
%%% ==================================================================

%% @doc Registers a local entity (called from its process): Opts graph
%% (communication digraph, used for routing from this entity), stats_ets
%% (per-link statistics, K11). Binds the name for the local fast path.
-spec register_entity(atom(), map()) -> ok.
register_entity(Name, Opts) when is_atom(Name), is_map(Opts) ->
  ensure_started(),
  ets:insert(?TRANSPORT_ETS, {{entity, Name}, Opts#{route_stats => route_stats_on(Name, extras())}}),
  ets:match_delete(?TRANSPORT_ETS, {{route, Name, '_'}, '_'}),
  ets:match_delete(?TRANSPORT_ETS, {{fast_ok, Name, '_'}, '_'}),
  case maps:find(graph, Opts) of
    {ok, Graph} -> register_peers(Graph);
    error -> ok
  end,
  nerlLocalRegistry:bind(Name, maps:get(pid, Opts, self())),
  ok.

-spec unregister_entity(atom()) -> ok.
unregister_entity(Name) ->
  catch ets:delete(?TRANSPORT_ETS, {entity, Name}),
  nerlLocalRegistry:unbind(Name),
  ok.

%% @doc The calling process sends on behalf of entity Name (link key, frame
%% source, per-link statistics).
-spec set_origin(atom()) -> ok.
set_origin(Name) when is_atom(Name) ->
  put(?TRANSPORT_ORIGIN_PD_KEY, Name),
  ok.

-spec origin() -> atom() | undefined.
origin() -> get(?TRANSPORT_ORIGIN_PD_KEY).

%% @doc Binds the names of the entities running under nerlnetEntitiesSup
%% (deployment hook, covers entities that do not register themselves).
-spec bind_local_entities() -> ok.
bind_local_entities() ->
  lists:foreach(fun({{_Module, Name}, Pid}) when is_atom(Name), is_pid(Pid) -> nerlLocalRegistry:bind(Name, Pid);
                   (_) -> ok
                end, nerlnetEntitiesSup:which_entities()).

register_peers(Graph) ->
  lists:foreach(fun(V) ->
                    case digraph:vertex(Graph, V) of
                      {V, {Host, Port, _Device}} -> ets:insert(?TRANSPORT_ETS, {{peer, host_str(Host), Port}, V});
                      _ -> ok
                    end
                end, digraph:vertices(Graph)).

-spec entity_stats(atom() | undefined) -> ets:tid() | undefined.
entity_stats(undefined) -> undefined;
entity_stats(Name) ->
  case catch ets:lookup(?TRANSPORT_ETS, {entity, Name}) of
    [{_, Opts}] -> maps:get(stats_ets, Opts, undefined);
    _ -> undefined
  end.

%%% ==================================================================
%%% Routing and links
%%% ==================================================================

%% @doc Next hop {Name, Host, Port} from entity From towards Dest, or no_route.
-spec route(atom(), atom() | binary()) -> {atom(), string(), integer()} | no_route.
route(From, Dest) when is_binary(Dest) ->
  try binary_to_existing_atom(Dest) of
    DestAtom -> route(From, DestAtom)
  catch error:badarg -> no_route
  end;
route(_From, Dest) when not is_atom(Dest) ->
  no_route; % remote input that names no entity (decoded legacy body): nothing cached
route(From, Dest) ->
  case ets:lookup(?TRANSPORT_ETS, {route, From, Dest}) of
    [{_, NextHop}] -> NextHop;
    [] ->
      NextHop = compute_route(From, Dest),
      ets:insert(?TRANSPORT_ETS, {{route, From, Dest}, NextHop}),
      NextHop
  end.

%% An entity never routes to itself: digraph:get_short_path(G, V, V) returns the
%% shortest cycle through V (e.g. r1 -> apiServer -> r1), which would bounce the
%% message to an unrelated entity.
%% With the routing tables of the deployment (configure/1 routing), the first
%% miss of an origin installs its whole next-hop table in the route cache
%% (router policy, link costs, static routes); route/2 stays one ETS lookup.
%% Without tables, or for an origin they do not know (tests, anonymous
%% senders), the next hop is the one of digraph:get_short_path/3 (policy 0).
compute_route(Same, Same) -> no_route;
compute_route(From, Dest) ->
  case routing() of
    #{next_hops := NH} = Tables when is_map_key(From, NH) ->
      install_origin_table(From, Tables),
      case ets:lookup(?TRANSPORT_ETS, {route, From, Dest}) of
        [{_, NextHop}] -> NextHop;
        [] -> no_route
      end;
    _ -> short_path_route(From, Dest)
  end.

install_origin_table(From, Tables) ->
  Graph = graph_of(From),
  ets:insert(?TRANSPORT_ETS, [{{route, From, D}, hop_ref(Graph, H)}
                              || {D, H} <- maps:to_list(nerlRouting:table(Tables, From))]).

%% @doc {Name, Host, Port} of entity Name in the graph of entity From, or no_route.
-spec entity_ref(atom(), atom()) -> {atom(), string(), integer()} | no_route.
entity_ref(From, Name) -> hop_ref(graph_of(From), Name).

hop_ref(undefined, _Hop) -> no_route;
hop_ref(Graph, Hop) ->
  case digraph:vertex(Graph, Hop) of
    {Hop, {Host, Port, _Device}} -> {Hop, host_str(Host), Port};
    _ -> no_route
  end.

short_path_route(From, Dest) ->
  case graph_of(From) of
    undefined -> no_route;
    Graph ->
      case catch digraph:get_short_path(Graph, From, Dest) of
        [_, Next | _] -> hop_ref(Graph, Next);
        _ -> no_route
      end
  end.

%% @doc Routing tables of the deployment (nerlRouting:compute/1), or undefined.
%% A copy of the whole tables: read on route cache misses and detours only.
-spec routing() -> nerlRouting:tables() | undefined.
routing() ->
  case catch ets:lookup(?TRANSPORT_ETS, routing_tables) of
    [{_, Tables}] -> Tables;
    _ -> undefined
  end.

%% What failover needs of one router, under its own key: a shim link detours
%% every frame it receives, and copying the whole tables out of ETS for each
%% one costs 0.06-0.7 ms (50-200 entities).
detour_rows(#{alternates := Alt} = Tables) ->
  Static = maps:get(static, Tables, #{}),
  [{{detour_tables, R}, #{alternates => A, static => maps:get(R, Static, #{})}} || {R, A} <- maps:to_list(Alt)];
detour_rows(_) -> [].

%% @doc Loop-free alternates (#{Dest => {Alternate, Protection}}) and static
%% routes (#{Dest => NextHop}) of router Origin, or undefined without routing tables.
-spec detour_tables(atom()) -> #{alternates := map(), static := map()} | undefined.
detour_tables(Origin) ->
  case catch ets:lookup(?TRANSPORT_ETS, {detour_tables, Origin}) of
    [{_, T}] -> T;
    _ ->
      case catch ets:member(?TRANSPORT_ETS, routing_tables) of
        true -> #{alternates => #{}, static => #{}};
        _ -> undefined
      end
  end.

%% @doc Path a message from From to Dest takes: every hop forwards with its
%% own next hop (the routing tables, or digraph:get_short_path/3 of each hop
%% without them). no_route when a hop has none or the path loops.
-spec forwarding_path(atom(), atom() | binary()) -> [atom()] | no_route.
forwarding_path(From, Dest0) ->
  case catch dest_atom(Dest0) of
    Dest when is_atom(Dest), From =/= Dest ->
      %% with routing tables every hop forwards by its route cache (route/2
      %% installs an origin's table once): no copy of the whole tables per call
      case catch ets:member(?TRANSPORT_ETS, routing_tables) of
        true -> follow_routes(From, Dest, [From], max_hops(From));
        _ ->
          case graph_of(From) of
            undefined -> no_route;
            Graph -> follow_short_paths(Graph, From, Dest, [From], digraph:no_vertices(Graph))
          end
      end;
    _ -> no_route
  end.

follow_routes(Dest, Dest, Acc, _Left) -> lists:reverse(Acc);
follow_routes(_At, _Dest, _Acc, 0) -> no_route;
follow_routes(At, Dest, Acc, Left) ->
  case route(At, Dest) of
    {Next, _Host, _Port} ->
      case lists:member(Next, Acc) of
        true -> no_route;
        false -> follow_routes(Next, Dest, [Next | Acc], Left - 1)
      end;
    no_route -> no_route
  end.

max_hops(From) ->
  case graph_of(From) of
    undefined -> 255; % the largest routing.ttl: no forwarding path is longer
    Graph -> digraph:no_vertices(Graph)
  end.

follow_short_paths(_Graph, Dest, Dest, Acc, _Left) -> lists:reverse(Acc);
follow_short_paths(_Graph, _At, _Dest, _Acc, 0) -> no_route;
follow_short_paths(Graph, At, Dest, Acc, Left) ->
  case catch digraph:get_short_path(Graph, At, Dest) of
    [_, Next | _] ->
      case lists:member(Next, Acc) of
        true -> no_route;
        false -> follow_short_paths(Graph, Next, Dest, [Next | Acc], Left - 1)
      end;
    _ -> no_route
  end.

%%% ------------------------------------------------------------------
%%% Routing statistics of a forwarding entity (numeric, in its stats ETS):
%%%   router.forwarded   messages queued towards a next hop (a legacy message,
%%%                      a whole frame or the first chunk of a message; one per
%%%                      next hop)
%%%   router.no_route    destinations dropped without a route
%%%   route.<dest>.<hop> messages to dest forwarded through hop, when the
%%%                      entity runs a policy other than 0 or routing.routeStats
%%% ------------------------------------------------------------------

%% @doc Counts messages forwarded by Self through Hop: one per destination
%% list in DestLists (the destinations each message carries).
-spec note_forwarded(atom(), atom(), [[atom() | binary()]]) -> ok.
note_forwarded(_Self, _Hop, []) -> ok;
note_forwarded(Self, Hop, DestLists) ->
  case catch ets:lookup(?TRANSPORT_ETS, {entity, Self}) of
    [{_, #{stats_ets := Ets} = Opts}] ->
      catch ets:update_counter(Ets, 'router.forwarded', length(DestLists), {'router.forwarded', 0}),
      case maps:get(route_stats, Opts, false) of
        false -> ok;
        true ->
          lists:foreach(fun(Dests) ->
                            lists:foreach(fun(D) ->
                                              K = route_stat_key(D, Hop),
                                              catch ets:update_counter(Ets, K, 1, {K, 0})
                                          end, Dests)
                        end, DestLists)
      end,
      ok;
    _ -> ok
  end.

%% @doc Whether a registered entity keeps route.<dest>.<hop> stats.
-spec entity_route_stats(atom()) -> boolean().
entity_route_stats(Name) ->
  case catch ets:lookup(?TRANSPORT_ETS, {entity, Name}) of
    [{_, Opts}] -> maps:get(route_stats, Opts, false);
    _ -> false
  end.

%% @doc Counts N destinations Self dropped for lack of a route.
-spec note_no_route(atom(), non_neg_integer()) -> ok.
note_no_route(Self, N) -> count_entity(Self, 'router.no_route', N).

%% @doc Statistics key route.<Dest>.<Hop>.
-spec route_stat_key(atom() | binary() | string(), atom() | binary() | string()) -> atom().
route_stat_key(Dest, Hop) ->
  binary_to_atom(<<"route.", (to_bin(Dest))/binary, ".", (to_bin(Hop))/binary>>).

route_stats_on(Self, #{route_stats := all}) -> Self =/= undefined;
route_stats_on(Self, #{route_stats := Set}) -> is_map_key(Self, Set);
route_stats_on(_Self, _Extras) -> false.

graph_of(undefined) -> maps:get(graph, config(), undefined);
graph_of(From) ->
  case ets:lookup(?TRANSPORT_ETS, {entity, From}) of
    [{_, #{graph := Graph}}] -> Graph;
    _ -> maps:get(graph, config(), undefined)
  end.

%% @doc Link sender of Key = {Origin, Host, Port}.
-spec link_for(term(), map()) -> {ok, #link_ref{}} | {error, term()}.
link_for(Key, Cfg) ->
  case nerlLinkRegistry:lookup_link(Key) of
    {ok, Link} -> {ok, Link};
    error ->
      {Origin, Host, Port} = Key,
      Extras = extras(),
      Peer = peer_name(Host, Port),
      LinkProps = case maps:get(fast_path_lp, Cfg, all) of
                    all -> undefined;
                    _ -> link_props(Origin, Peer, links_properties())
                  end,
      Wire = case Peer of
               <<?API_SERVER_STR>> -> legacy; % the apiServer has no frame route
               _ -> maps:get(wire, Cfg)
             end,
      nerlLinkRegistry:ensure_link(Key, #{host => Host, port => Port, peer => Peer,
                                          limits => maps:get(limits, Cfg),
                                          stats_ets => entity_stats(Origin),
                                          wire => Wire, max_chunk => maps:get(max_chunk, Cfg),
                                          pipelining => maps:get(pipelining, Cfg),
                                          link_props => LinkProps, seed => maps:get(seed, Cfg, 0),
                                          qos => router_qos(Origin, Extras),
                                          failover => link_failover(Origin, Extras),
                                          configured_at => maps:get(configured_at, Cfg, erlang:monotonic_time(millisecond))})
  end.

%% health of every link (failThreshold); detours (enabled) only on links of a
%% router with failover on, frames only
link_failover(Origin, Extras) ->
  Enabled = case Extras of
              #{router_options := #{Origin := #{failover := true}}} -> true;
              _ -> false
            end,
  (maps:get(failover, Extras, #{fail_threshold => 3, hold_down_ms => 5000, revert => never, revert_quiet_ms => 1000}))#{
    enabled => Enabled, origin => Origin}.

%% qos of a router (nerlRouting router options: classWeights, dropPolicy,
%% maxQueueDelayMs) for the links it originates; undefined for other entities
router_qos(Origin, #{router_options := Options}) ->
  case maps:find(Origin, Options) of
    {ok, #{qos := Qos}} -> Qos;
    error -> undefined
  end;
router_qos(_Origin, _Cfg) -> undefined.

%% linksProperties of the directed link Origin -> Peer (K10); undefined when
%% nothing is emulated
link_props(_Origin, _Peer, LP) when map_size(LP) =:= 0 -> undefined;
link_props(Origin, Peer, LP) ->
  PeerAtom = try binary_to_existing_atom(Peer) catch error:badarg -> undefined end,
  Props = nerlLinksProperties:lookup(Origin, PeerAtom, LP),
  case Props =:= nerlLinksProperties:builtin_defaults() of
    true -> undefined;
    false -> Props
  end.

peer_name(Host, Port) ->
  case ets:lookup(?TRANSPORT_ETS, {peer, Host, Port}) of
    [{_, Name}] -> atom_to_binary(Name);
    [] -> iolist_to_binary([Host, ":", integer_to_list(Port)])
  end.

%% @doc Link sender processes of an origin (entity name or local).
-spec link_pids(atom()) -> [pid()].
link_pids(Origin) ->
  [Pid || #link_ref{key = {O, _, _}, pid = Pid} <- nerlLinkRegistry:links(), O =:= Origin].

-spec links_info() -> [map()].
links_info() ->
  [catch nerlLinkSender:info(Pid) || #link_ref{pid = Pid} <- nerlLinkRegistry:links()].

%%% ==================================================================
%%% Local fast path
%%% ==================================================================
fast_path(_Origin, Dests, _Action, _Body, #{local_fast_path := false}) -> Dests;
fast_path(Origin, Dests, Action, Body, Cfg) ->
  PayloadFun = fun() -> term_to_binary(Body) end,
  [D || D <- Dests, not (fast_path_ok(Origin, D, Cfg) andalso local_deliver(D, Action, PayloadFun))].

%% A chunk for a local destination is reassembled here and the message
%% handed over when complete: sent over HTTP to the destination, its chunks
%% would be overtaken by the smaller messages after it, which this
%% forwarder hands over at once.
fast_path_frame(Self, Dest, F = #nerl_frame{action = Action}, Cfg) ->
  fast_path_ok(Self, Dest, Cfg) andalso
    case nerlFrame:is_chunk(F) of
      false -> local_deliver(Dest, Action, fun() -> nerlFrame:maybe_inflate(F#nerl_frame.flags, nerlFrame:payload_bin(F)) end);
      true -> fast_path_chunk(Self, Dest, F)
    end.

fast_path_chunk(Self, Dest, F = #nerl_frame{action = Action, src = Src, msg_id = Id}) ->
  case local_action(Dest, Action) of
    false -> false;
    true ->
      case nerlFrameReassembler:add({fast, Dest, Src, Id}, F, Self) of
        {complete, Payload} -> _ = local_deliver(Dest, Action, fun() -> Payload end), true; % the chunks were taken here
        incomplete -> true;
        {error, Reason} ->
          ?LOG_ERROR("~p: chunk of ~s/~p for ~s dropped: ~p", [Self, Src, Id, to_bin(Dest), Reason]),
          case Reason of
            {inflate_failed, _} -> count(?STAT_FRAMES_INFLATE_FAILED);
            _ -> ok
          end,
          true
      end
  end.

%% Dest is an entity of this BEAM with a handler for Action
local_action(Dest, Action) ->
  case nerlLocalRegistry:lookup(Dest) of
    {ok, Actions} -> maps:is_key(to_bin(Action), Actions);
    error -> false
  end.

%% payload of a fast path delivery: a binary, or {ok, Bin} | {error, Reason}
%% from nerlFrame:maybe_inflate/2 (a payload that cannot be inflated is dropped
%% and counted)
local_payload(Dest, Action, PayloadFun) ->
  case PayloadFun() of
    {ok, Payload} -> {ok, Payload};
    {error, Reason} ->
      ?LOG_ERROR("fast path delivery of ~s to ~p dropped, payload not inflated: ~p", [to_bin(Action), Dest, Reason]),
      count(?STAT_FRAMES_INFLATE_FAILED),
      error;
    Payload when is_binary(Payload) -> {ok, Payload}
  end.

%% No emulated link on the path: no linksProperties at all, or none on the
%% edges of the path a message from From to Dest takes (forwarding_path/2,
%% From must be a known entity). Cached per (From, Dest) until the next
%% configure/1 or register_entity/2 of From.
fast_path_ok(_From, ?API_SERVER_ATOM, _Cfg) -> false;
fast_path_ok(_From, <<?API_SERVER_STR>>, _Cfg) -> false;
fast_path_ok(From, Dest, Cfg) ->
  case maps:get(fast_path_lp, Cfg, all) of
    all -> true;
    none -> false;
    paths when From =:= undefined -> false;
    paths ->
      case ets:lookup(?TRANSPORT_ETS, {fast_ok, From, Dest}) of
        [{_, Ok}] -> Ok;
        [] ->
          Links = maps:remove(default, links_properties()),
          Ok = case forwarding_path(From, Dest) of
                 Path when is_list(Path) ->
                   Edges = lists:zip(lists:droplast(Path), tl(Path)),
                   not lists:any(fun(E) -> maps:is_key(E, Links) end, Edges);
                 no_route -> false
               end,
          ets:insert(?TRANSPORT_ETS, {{fast_ok, From, Dest}, Ok}),
          Ok
      end
  end.

%% @doc Delivers a message to a local entity through its handler's
%% dispatch/3; false when Dest is not local or has no such action.
-spec local_deliver(atom() | binary(), action(), fun(() -> binary() | {ok, binary()} | {error, term()})) -> boolean().
local_deliver(Dest, Action, PayloadFun) ->
  case nerlLocalRegistry:lookup(Dest) of
    {ok, Actions} ->
      case maps:find(to_bin(Action), Actions) of
        {ok, {Mod, ActionAtom, HandlerState}} ->
          case local_payload(Dest, Action, PayloadFun) of
            {ok, Payload} ->
              case catch Mod:dispatch(ActionAtom, Payload, HandlerState) of
                ok -> ok;
                Other -> ?LOG_WARNING("fast path delivery of ~s to ~p: ~p", [to_bin(Action), Dest, Other])
              end;
            error -> ok
          end,
          atomics:add(transport_atomics(), ?ATOMIC_FAST_PATH, 1), % per message: not a row of the shared table
          true;
        error -> false
      end;
    error -> false
  end.

%%% ==================================================================
%%% Counters
%%% ==================================================================
-spec count(atom()) -> ok.
count(Name) -> count(Name, 1).

-spec count(atom(), integer()) -> ok.
count(Name, N) ->
  catch ets:update_counter(?TRANSPORT_ETS, {counter, Name}, N, {{counter, Name}, 0}),
  ok.

%% @doc Adds N to Stat in the stats ETS of a registered entity.
-spec count_entity(atom() | undefined, atom(), integer()) -> ok.
count_entity(Entity, Stat, N) ->
  case entity_stats(Entity) of
    undefined -> ok;
    Ets -> catch ets:update_counter(Ets, Stat, N, {Stat, 0}), ok
  end.

-spec counters() -> #{atom() => integer()}.
counters() ->
  try
    Rows = maps:from_list([{Name, N} || {{counter, Name}, N} <- ets:tab2list(?TRANSPORT_ETS)]),
    case atomics:get(transport_atomics(), ?ATOMIC_FAST_PATH) of
      0 -> Rows;
      Fast -> Rows#{?STAT_FAST_PATH => Fast}
    end
  catch error:badarg -> #{};
        exit:_ -> #{} % transport not running (atomics not created yet)
  end.

%%% ==================================================================
%%% Helpers
%%% ==================================================================
%% Message ids of this BEAM: one atomic (persistent_term, created once), not a
%% counter row of the transport table - every frame message takes an id, and
%% concurrent update_counter calls on one row of a read_concurrency table
%% serialize the senders (measured: 42 ns alone, 1.2-4.4 us with 4-16 senders).
next_msg_id() ->
  atomics:add_get(transport_atomics(), ?ATOMIC_MSG_ID, 1) band 16#FFFFFFFF.

transport_atomics() ->
  case persistent_term:get(?TRANSPORT_ATOMICS_KEY, undefined) of
    undefined -> nerlLinkRegistry:atomics_ref();
    Ref -> Ref
  end.

origin_key(undefined) -> ?TRANSPORT_ANON_ORIGIN;
origin_key(Origin) -> Origin.

%% frame source: the entity name, or an id unique to this BEAM for anonymous senders
src_name(undefined) -> anon_src();
src_name(?TRANSPORT_ANON_ORIGIN) -> anon_src();
src_name(Origin) when is_atom(Origin) -> atom_to_binary(Origin).

anon_src() ->
  case persistent_term:get({?MODULE, anon_src}, undefined) of
    undefined ->
      {ok, Host} = inet:gethostname(),
      Src = iolist_to_binary(["anon@", Host, "/", os:getpid()]),
      persistent_term:put({?MODULE, anon_src}, Src),
      Src;
    Src -> Src
  end.

first_error(Results) ->
  case [R || R <- Results, R =/= ok] of
    [] -> ok;
    [Err | _] -> Err
  end.

dest_atom(D) when is_atom(D) -> D;
dest_atom(D) when is_binary(D) -> binary_to_existing_atom(D).

host_str(H) when is_binary(H) -> binary_to_list(H);
host_str(H) when is_list(H) -> H;
host_str(H) when is_tuple(H) -> inet:ntoa(H).

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A);
to_bin(L) when is_list(L) -> unicode:characters_to_binary(L).

to_list(L) when is_list(L) -> L;
to_list(B) when is_binary(B) -> binary_to_list(B);
to_list(A) when is_atom(A) -> atom_to_list(A).
