%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Parsing and validation of linksProperties (conn_*.json).
%%%
%%% linksProperties is a sibling of connectionsMap describing per-link network
%%% emulation (latency, jitter, bandwidth, loss, queue):
%%%   "linksProperties": {
%%%     "default": {"latencyMs": 0, "jitterMs": 0, "bandwidthKbps": 0,
%%%                 "lossPct": 0, "queuePkts": 0, "lossClasses": ["data"]},
%%%     "r1->c1":  {"latencyMs": 20},       directed link r1 to c1
%%%     "r1<->r2": {"bandwidthKbps": 1000}   both directions
%%%   }
%%% Endpoints must be adjacent in the communication graph (connectionsMap,
%%% including the mainServer/apiServer edges). Values are >= 0 (integers,
%%% floats or numeric strings), lossPct <= 100, 0 means unlimited for
%%% bandwidthKbps and queuePkts. lossClasses lists traffic classes
%%% (control | fl | data | bulk) subject to emulated loss.
%%% outages lists the windows during which the link is down, in milliseconds
%%% from the moment the transport is configured ("r2->r1": {"outages":
%%% [[20000, 35000]]}): [startMs, endMs] with 0 =< startMs < endMs (numbers or
%%% numeric strings), any order (parsed: sorted by start), no overlap
%%% (touching windows are allowed). While a window is open every request on
%%% the link fails as connect_failed without being sent (the router failover
%%% detects it). Older devices reject outages (unknown property).
%%%
%%% "default" overrides the built-in defaults; each link entry overrides the
%%% resulting default. Only parsing/validation lives here; the transport
%%% applies the result.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlLinksProperties).
-author("David Leon").

-include("nerlSettings.hrl").

-export([parse/2, lookup/3, builtin_defaults/0]).

-type link_props() :: #{latencyMs := number(), jitterMs := number(), bandwidthKbps := number(),
                        lossPct := number(), queuePkts := number(), lossClasses := [atom()],
                        outages := [{number(), number()}]}.
-type parsed() :: #{default := link_props(), {atom(), atom()} => link_props()}.
-export_type([link_props/0, parsed/0]).

%% Numeric properties: {Key, MaxValue | infinity}
-define(NUMERIC_PROPS, [{latencyMs, infinity}, {jitterMs, infinity}, {bandwidthKbps, infinity},
                        {lossPct, ?LINK_MAX_LOSS_PCT}, {queuePkts, infinity}]).

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------

%% @doc Parses linksProperties of a decoded conn JSON against the communication
%% graph. Returns #{default => Props, {From, To} => Props} (From/To are entity
%% atoms; a bidirectional entry yields both directions).
-spec parse(ConnMap :: map(), Graph :: digraph:graph()) -> {ok, parsed()} | {error, {Key :: term(), Why :: term()}}.
parse(ConnMap, Graph) when is_map(ConnMap) ->
  case maps:find(?LINKS_PROPERTIES_FIELD_BIN, ConnMap) of
    error -> {ok, #{default => builtin_defaults()}};
    {ok, Links} when is_map(Links) ->
      try {ok, parse_links(Links, Graph)}
      catch throw:{links_error, Key, Why} -> {error, {Key, Why}}
      end;
    {ok, Other} -> {error, {linksProperties, {not_an_object, Other}}}
  end;
parse(Other, _Graph) ->
  {error, {connectionsJson, {not_an_object, Other}}}.

%% @doc Properties of the directed link From -> To (default when unspecified).
-spec lookup(atom(), atom(), parsed()) -> link_props().
lookup(From, To, Parsed) ->
  case maps:find({From, To}, Parsed) of
    {ok, Props} -> Props;
    error -> maps:get(default, Parsed, builtin_defaults())
  end.

-spec builtin_defaults() -> link_props().
builtin_defaults() ->
  #{latencyMs => ?LINK_DEFAULT_LATENCY_MS,
    jitterMs => ?LINK_DEFAULT_JITTER_MS,
    bandwidthKbps => ?LINK_DEFAULT_BANDWIDTH_KBPS,
    lossPct => ?LINK_DEFAULT_LOSS_PCT,
    queuePkts => ?LINK_DEFAULT_QUEUE_PKTS,
    lossClasses => ?LINK_DEFAULT_LOSS_CLASSES,
    outages => []}.

%%% ------------------------------------------------------------------
%%% Internal
%%% ------------------------------------------------------------------
parse_links(Links, Graph) ->
  Default = case maps:find(?LINKS_DEFAULT_KEY_BIN, Links) of
              {ok, DefaultProps} -> parse_props(?LINKS_DEFAULT_KEY_BIN, DefaultProps, builtin_defaults());
              error -> builtin_defaults()
            end,
  Vertices = maps:from_list([{atom_to_binary(V), V} || V <- digraph:vertices(Graph), is_atom(V)]),
  LinkEntries = lists:sort(maps:to_list(maps:remove(?LINKS_DEFAULT_KEY_BIN, Links))),
  lists:foldl(
    fun({Key, Props}, Acc) ->
        Directions = parse_link_key(Key, Vertices, Graph),
        Parsed = parse_props(Key, Props, Default),
        lists:foldl(fun(Edge, InnerAcc) ->
                        case maps:is_key(Edge, InnerAcc) of
                          true -> fail(Key, {duplicate_link, Edge});
                          false -> InnerAcc#{Edge => Parsed}
                        end
                    end, Acc, Directions)
    end, #{default => Default}, LinkEntries).

%% "A->B" -> [{A,B}]; "A<->B" -> [{A,B},{B,A}]
parse_link_key(Key, Vertices, Graph) when is_binary(Key) ->
  {FromBin, ToBin, Bidirectional} =
    case binary:split(Key, ?LINK_BIDIRECTIONAL_SEP) of
      [F, T] -> {F, T, true};
      [_] ->
        case binary:split(Key, ?LINK_DIRECTED_SEP) of
          [F, T] -> {F, T, false};
          [_] -> fail(Key, bad_link_key)
        end
    end,
  From = endpoint(Key, string:trim(FromBin), Vertices),
  To = endpoint(Key, string:trim(ToBin), Vertices),
  From =/= To orelse fail(Key, self_link),
  adjacent(Graph, From, To) orelse fail(Key, {not_adjacent, From, To}),
  case Bidirectional of
    true ->
      adjacent(Graph, To, From) orelse fail(Key, {not_adjacent, To, From}),
      [{From, To}, {To, From}];
    false -> [{From, To}]
  end;
parse_link_key(Key, _Vertices, _Graph) ->
  fail(Key, bad_link_key).

endpoint(Key, <<>>, _Vertices) -> fail(Key, bad_link_key);
endpoint(Key, NameBin, Vertices) ->
  case maps:find(NameBin, Vertices) of
    {ok, Name} -> Name;
    error -> fail(Key, {unknown_entity, NameBin})
  end.

adjacent(Graph, From, To) -> lists:member(To, digraph:out_neighbours(Graph, From)).

parse_props(Key, Props, Base) when is_map(Props) ->
  maps:fold(
    fun(PropBin, Value, Acc) ->
        Prop = prop_name(Key, PropBin),
        Acc#{Prop => prop_value(Key, Prop, Value)}
    end, Base, Props);
parse_props(Key, Props, _Base) ->
  fail(Key, {not_an_object, Props}).

prop_name(Key, PropBin) ->
  Known = [latencyMs, jitterMs, bandwidthKbps, lossPct, queuePkts, lossClasses, outages],
  case [P || P <- Known, atom_to_binary(P) =:= to_bin(PropBin)] of
    [Prop] -> Prop;
    [] -> fail(Key, {unknown_property, PropBin})
  end.

prop_value(Key, lossClasses, Classes) when is_list(Classes) ->
  [traffic_class(Key, C) || C <- Classes];
prop_value(Key, lossClasses, Other) ->
  fail(Key, {lossClasses, {not_a_list, Other}});
prop_value(Key, outages, Windows) when is_list(Windows) ->
  Parsed = lists:sort([outage_window(Key, W) || W <- Windows]),
  lists:foldl(fun({Start, _End} = W, {_, PrevEnd}) when Start < PrevEnd -> fail(Key, {outages, {overlap, Start}}), W;
                 (W, _Prev) -> W
              end, {0, 0}, Parsed),
  Parsed;
prop_value(Key, outages, Other) ->
  fail(Key, {outages, {not_a_list, Other}});
prop_value(Key, Prop, Value) ->
  {Prop, Max} = lists:keyfind(Prop, 1, ?NUMERIC_PROPS),
  case to_number(Value) of
    error -> fail(Key, {Prop, {not_a_number, Value}});
    {ok, N} when N < 0 -> fail(Key, {Prop, {negative, Value}});
    {ok, N} when Max =/= infinity, N > Max -> fail(Key, {Prop, {above_max, Value, Max}});
    {ok, N} -> N
  end.

%% [startMs, endMs] -> {Start, End}, 0 =< Start < End
outage_window(Key, [StartRaw, EndRaw] = W) ->
  case {to_number(StartRaw), to_number(EndRaw)} of
    {{ok, Start}, {ok, End}} when Start >= 0, End > Start -> {Start, End};
    {{ok, _}, {ok, _}} -> fail(Key, {outages, {bad_bounds, W}});
    _ -> fail(Key, {outages, {not_a_number, W}})
  end;
outage_window(Key, W) -> fail(Key, {outages, {bad_window, W}}).

traffic_class(Key, Class) ->
  Normalized = string:lowercase(to_bin(Class)),
  case [C || C <- ?LINK_TRAFFIC_CLASSES, atom_to_binary(C) =:= Normalized] of
    [Atom] -> Atom;
    [] -> fail(Key, {lossClasses, {unknown_class, Class}})
  end.

to_number(N) when is_number(N) -> {ok, N};
to_number(B) when is_binary(B) ->
  Trimmed = string:trim(B),
  try {ok, binary_to_integer(Trimmed)}
  catch error:badarg ->
    try {ok, binary_to_float(Trimmed)}
    catch error:badarg -> error
    end
  end;
to_number(L) when is_list(L) ->
  case chars_to_binary(L) of
    B when is_binary(B) -> to_number(B);
    _ -> error
  end;
to_number(_) -> error.

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A);
to_bin(L) when is_list(L) ->
  case chars_to_binary(L) of
    B when is_binary(B) -> B;
    _ -> <<>>
  end;
to_bin(_) -> <<>>.

%% unicode:characters_to_binary/1 raises badarg for lists that are not
%% character data (a JSON array such as [-1] or [true]); parse/2 must return
%% {error, _} for them like for any other invalid value.
chars_to_binary(L) ->
  try unicode:characters_to_binary(L)
  catch error:badarg -> error
  end.

fail(Key, Why) -> throw({links_error, Key, Why}).
