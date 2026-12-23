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
-export([frame_item/5, legacy_item/5, final_legacy_item/4, frame_to_legacy/3, legacy_api_body/1]).
-export([decode_router_body/1, wire_size/1]).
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
enqueue(Key, Item, Mode) ->
  case link_for(Key, config()) of
    {ok, Link} -> nerlLinkSender:enqueue(Link, Item, Mode);
    {error, _} = Err -> Err
  end.

%% @doc Forwards frames received by entity Self to their (non-local)
%% destinations: TTL check, regroup by next hop, rewritten header, payload
%% passed through untouched. Returns the number of queued frames and the sum
%% of their payload bytes (one count per next hop a frame is queued for).
-spec forward_frames(atom(), [#nerl_frame{}], nowait | {wait, non_neg_integer()}) ->
        {ok, non_neg_integer(), non_neg_integer()} | {error, term()}.
forward_frames(Self, Frames, Mode) ->
  Cfg = config(),
  {PerLink, Errors} = lists:foldl(fun(F, Acc) -> forward_frame(Self, F, Cfg, Acc) end, {#{}, []}, Frames),
  Results = maps:fold(fun(Key, Items, Acc) ->
                          case link_for(Key, Cfg) of
                            {ok, Link} -> [nerlLinkSender:enqueue_many(Link, lists:reverse(Items), Mode) | Acc];
                            Err -> [Err | Acc]
                          end
                      end, Errors, PerLink),
  case first_error(Results) of
    ok -> {ok, maps:fold(fun(_, Items, N) -> N + length(Items) end, 0, PerLink),
           maps:fold(fun(_, Items, B) -> lists:foldl(fun(#link_item{bytes = IB}, Acc) -> Acc + IB end, B, Items) end,
                     0, PerLink)};
    Err -> Err
  end.

forward_frame(Self, #nerl_frame{ttl = Ttl, src = Src, msg_id = Id}, _Cfg, {PerLink, Errors}) when Ttl =< 1 ->
  ?LOG_WARNING("~p: TTL expired for message ~p of ~s - dropped", [Self, Id, Src]),
  count(?STAT_TTL_EXPIRED),
  count_entity(Self, ?STAT_TTL_EXPIRED, 1),
  {PerLink, Errors};
forward_frame(Self, F = #nerl_frame{dsts = Dsts, ttl = Ttl, action = Action, class = Class}, Cfg, {PerLink, Errors}) ->
  Remote = case maps:get(local_fast_path, Cfg) of
             true -> [D || D <- Dsts, not fast_path_frame(Self, D, F, Cfg)];
             false -> Dsts
           end,
  Groups = lists:foldl(fun(D, Acc) ->
                           NH = route(Self, D),
                           maps:update_with(NH, fun(L) -> [D | L] end, [D], Acc)
                       end, #{}, Remote),
  maps:fold(fun(no_route, Unknown, {PL, Errs}) ->
                ?LOG_ERROR("~p: no route to ~p - frame dropped", [Self, Unknown]),
                count_entity(Self, messages_dropped, 1),
                {PL, [{error, {no_route, Unknown}} | Errs]};
               ({_Name, Host, Port}, GroupRev, {PL, Errs}) ->
                Group = lists:reverse(GroupRev),
                NewF = F#nerl_frame{dsts = Group, ttl = Ttl - 1},
                Item = #link_item{kind = frame, class = Class, dests = Group,
                                  bytes = iolist_size(F#nerl_frame.payload), barrier = is_barrier(Action),
                                  frame = NewF, header = nerlFrame:encode_header(NewF)},
                Key = {Self, Host, Port},
                {maps:update_with(Key, fun(L) -> [Item | L] end, [Item], PL), Errs}
            end, {PerLink, Errors}, Groups).

%% @doc Back-pressure for the legacy router path: waits (up to Ms) until the
%% link from router Self towards the destinations of a decoded /unicast or
%% /broadcast body has room for the message class. Links that do not exist
%% yet always have room.
-spec await_forward_room(atom(), term(), non_neg_integer()) -> ok.
await_forward_room(Self, {Dests, {Action, _}}, Ms) when is_list(Dests) ->
  Class = class_of(Action),
  lists:foreach(fun(D) -> await_room(Self, D, Class, Ms) end, Dests);
await_forward_room(Self, {Dest, {Action, _}}, Ms) ->
  await_room(Self, Dest, class_of(Action), Ms);
await_forward_room(_Self, _Term, _Ms) -> ok.

await_room(Self, Dest, Class, Ms) ->
  try route(Self, Dest) of
    {_Name, Host, Port} ->
      case nerlLinkRegistry:lookup_link({Self, Host, Port}) of
        {ok, Link} -> _ = nerlLinkSender:await_room(Link, Class, Ms), ok;
        error -> ok
      end;
    no_route -> ok
  catch _:_ -> ok
  end.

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
    _ -> frame_item(Class, Action, Src, Dests, Payload, maps:get(max_chunk, Cfg))
  end.

frame_item(Class, Action, Src, Dests, Payload, MaxChunk) ->
  F = nerlFrame:new(Class, next_msg_id(), Action, Src, Dests, Payload),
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
-spec final_legacy_item(0..3, dest(), action(), term()) -> #link_item{}.
final_legacy_item(Class, ?API_SERVER_ATOM, Action, {?ENCODED_BODY, Ext}) ->
  case nerl_tools:safe_binary_to_term(<<131, Ext/binary>>) of
    {ok, Body} -> final_legacy_item(Class, ?API_SERVER_ATOM, Action, Body);
    {error, _} -> encoded_final_item(Class, ?API_SERVER_ATOM, Action, Ext)
  end;
final_legacy_item(Class, Dest, Action, {?ENCODED_BODY, Ext}) ->
  encoded_final_item(Class, Dest, Action, Ext);
final_legacy_item(Class, Dest, Action, Body) ->
  {CType, Bin} = case Dest of
                   ?API_SERVER_ATOM -> legacy_api_body(Body);
                   _ -> {?HTTP_CONTENT_TYPE_FORM_URLENCODED, term_to_binary(Body)}
                 end,
  #link_item{kind = legacy, class = Class, dests = [to_bin(Dest)], bytes = iolist_size(Bin),
             barrier = is_barrier(Action), path = to_list(Action), ctype = CType, body = Bin}.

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
%% {error, Reason} when a ZLIB payload cannot be inflated (corrupt / too large).
-spec frame_to_legacy(binary(), #link_item{}, #nerl_frame{}) -> #link_item{} | {error, term()}.
frame_to_legacy(Peer, Item, F = #nerl_frame{flags = Flags}) ->
  case nerlFrame:maybe_inflate(Flags, nerlFrame:payload_bin(F)) of
    {ok, P} -> frame_to_legacy(Peer, Item, F, P);
    {error, Reason} -> {error, Reason}
  end.

frame_to_legacy(Peer, Item, #nerl_frame{action = Action, dsts = Dsts}, P) ->
  {Path, CType, Body} =
    case Dsts of
      [Peer] when Peer =:= <<?API_SERVER_STR>> ->
        case nerl_tools:safe_binary_to_term(P) of
          {ok, Term} -> {CT, B} = legacy_api_body(Term), {binary_to_list(Action), CT, B};
          {error, _} -> {binary_to_list(Action), ?HTTP_CONTENT_TYPE_FORM_URLENCODED, P}
        end;
      [Peer] -> {binary_to_list(Action), ?HTTP_CONTENT_TYPE_FORM_URLENCODED, P};
      [Dest] -> {"unicast", ?HTTP_CONTENT_TYPE_FORM_URLENCODED, iolist_to_binary(nerlFrame:legacy_unicast_body(Dest, Action, P))};
      _ -> {"broadcast", ?HTTP_CONTENT_TYPE_FORM_URLENCODED, iolist_to_binary(nerlFrame:legacy_broadcast_body(Dsts, Action, P))}
    end,
  Item#link_item{kind = legacy, path = Path, ctype = CType, body = Body, frame = undefined, header = undefined}.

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
%% parse/2 result), graph (communication digraph of the device), max_message
%% (tests only, see config/0).
-spec configure(map()) -> ok.
configure(Opts) when is_map(Opts) ->
  ensure_started(),
  reset(),
  ets:insert(?TRANSPORT_ETS, {config, build_config(Opts)}),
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
                    [{config, '_'}, {{route, '_', '_'}, '_'}, {{entity, '_'}, '_'},
                     {{peer, '_', '_'}, '_'}, {{counter, '_'}, '_'}]),
      nerlLocalRegistry:clear(),
      catch ets:delete_all_objects(?REASSEMBLY_ETS),
      ok
  end.

%% @doc Transport configuration: #{wire, local_fast_path, max_chunk, limits,
%% pipelining, links_properties, graph, max_message}. Built from the settings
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
    links_properties => maps:get(links_properties, Opts, #{}),
    graph => maps:get(graph, Opts, undefined),
    max_message => maps:get(max_message, Opts, ?FRAME_MAX_INFLATED_BYTES)}.


%%% ==================================================================
%%% Entities
%%% ==================================================================

%% @doc Registers a local entity (called from its process): Opts graph
%% (communication digraph, used for routing from this entity), stats_ets
%% (per-link statistics, K11). Binds the name for the local fast path.
-spec register_entity(atom(), map()) -> ok.
register_entity(Name, Opts) when is_atom(Name), is_map(Opts) ->
  ensure_started(),
  ets:insert(?TRANSPORT_ETS, {{entity, Name}, Opts}),
  ets:match_delete(?TRANSPORT_ETS, {{route, Name, '_'}, '_'}),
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
route(From, Dest) ->
  case ets:lookup(?TRANSPORT_ETS, {route, From, Dest}) of
    [{_, NextHop}] -> NextHop;
    [] ->
      NextHop = compute_route(From, Dest),
      ets:insert(?TRANSPORT_ETS, {{route, From, Dest}, NextHop}),
      NextHop
  end.

%% an entity never routes to itself: digraph:get_short_path(G, V, V) returns the
%% shortest cycle through V (e.g. r1 -> apiServer -> r1), which would bounce the
%% message to an unrelated entity
compute_route(Same, Same) -> no_route;
compute_route(From, Dest) ->
  case graph_of(From) of
    undefined -> no_route;
    Graph ->
      case catch digraph:get_short_path(Graph, From, Dest) of
        [_, Next | _] ->
          case digraph:vertex(Graph, Next) of
            {Next, {Host, Port, _Device}} -> {Next, host_str(Host), Port};
            _ -> no_route
          end;
        _ -> no_route
      end
  end.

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
      Peer = peer_name(Host, Port),
      LinkProps = link_props(Origin, Peer, maps:get(links_properties, Cfg, #{})),
      Wire = case Peer of
               <<?API_SERVER_STR>> -> legacy; % the apiServer has no frame route
               _ -> maps:get(wire, Cfg)
             end,
      nerlLinkRegistry:ensure_link(Key, #{host => Host, port => Port, peer => Peer,
                                          limits => maps:get(limits, Cfg),
                                          stats_ets => entity_stats(Origin),
                                          wire => Wire, max_chunk => maps:get(max_chunk, Cfg),
                                          pipelining => maps:get(pipelining, Cfg),
                                          link_props => LinkProps, seed => maps:get(seed, Cfg, 0)})
  end.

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

fast_path_frame(Self, Dest, F = #nerl_frame{action = Action}, Cfg) ->
  not nerlFrame:is_chunk(F) andalso fast_path_ok(Self, Dest, Cfg) andalso
    local_deliver(Dest, Action, fun() -> nerlFrame:maybe_inflate(F#nerl_frame.flags, nerlFrame:payload_bin(F)) end).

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
%% edges of the path From -> Dest (From must be a known entity).
fast_path_ok(_From, ?API_SERVER_ATOM, _Cfg) -> false;
fast_path_ok(_From, <<?API_SERVER_STR>>, _Cfg) -> false;
fast_path_ok(From, Dest, #{links_properties := LP}) ->
  Builtin = nerlLinksProperties:builtin_defaults(),
  Links = maps:remove(default, LP),
  Default = maps:get(default, LP, Builtin),
  case {map_size(Links), Default =:= Builtin} of
    {0, true} -> true;
    {_, false} -> false;
    {_, true} ->
      case catch digraph:get_short_path(graph_of(From), From, dest_atom(Dest)) of
        Path when is_list(Path), From =/= undefined ->
          Edges = lists:zip(lists:droplast(Path), tl(Path)),
          not lists:any(fun(E) -> maps:is_key(E, Links) end, Edges);
        _ -> false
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
          count(?STAT_FAST_PATH),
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
  try maps:from_list([{Name, N} || {{counter, Name}, N} <- ets:tab2list(?TRANSPORT_ETS)])
  catch error:badarg -> #{}
  end.

%%% ==================================================================
%%% Helpers
%%% ==================================================================
next_msg_id() ->
  ets:update_counter(?TRANSPORT_ETS, msg_id, {2, 1, 16#FFFFFFFF, 0}, {msg_id, 0}).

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
