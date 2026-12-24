%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Typed access to nerlnetSettings (dc_*.json).
%%%
%%% parse/1 validates the decoded nerlnetSettings object and fills defaults;
%%% the result is stored in the nerlnet_data ETS as {nerlnet_settings, Map}
%%% (nerlnetDeploy does this right after jsonParser) and read with get/1,2.
%%%
%%% Every numeric value accepts an integer or a numeric string ("50" or 50);
%%% enumerations and booleans accept strings. Unknown keys are ignored so
%%% newer planners keep working with older devices.
%%%
%%% Parsed map (atom keys):
%%%   batchSize, frequency                      required positive integers
%%%   workerBatchTimeoutMs                      120000 (0 disables)
%%%   transport   #{wire frame (default) | legacy, localFastPath, maxChunkBytes,
%%%                 queueLimits #{control, fl, data, bulk}, pipelining, seed}
%%%     pipelining  requests in flight on one link connection (default 2).
%%%                 Only requests holding data/bulk messages are pipelined,
%%%                 and only when the receiver cannot reorder them (other
%%%                 destinations, or more chunks of the same message): a
%%%                 request holding control or fl messages (which may be
%%%                 retried) waits until nothing is in flight, and nothing
%%%                 else is sent on the link until it completes, so a retry
%%%                 never lets a later message overtake it. 1 = one request at
%%%                 a time. Links to the apiServer send one request at a time.
%%%   flowControl #{enabled, initialCredits, creditBatch, creditWaitMs}
%%%   shuffleEachEpoch #{enabled, seed}: CSV sources send their batches of a
%%%                 training phase in a new order every epoch (deterministic:
%%%                 seed, source name and epoch)
%%%   results     #{format auto|json|nres1, chunkBytes, flushIntervalMs}
%%%   routing     #{ttl 2..255 (initial TTL of the frames an entity sends,
%%%                 default 16), routeStats (per-destination route.<dest>.<hop>
%%%                 stats with policy 0 too), failover #{failThreshold,
%%%                 holdDownMs, revert never|auto, revertQuietMs}}; the
%%%                 deployment also checks them with nerlRouting (routing.ttl
%%%                 against the longest forwarding path)
%%%
%%% Errors are {error, {Key, Why}}: Key is the top-level atom, or the path
%%% list for nested keys (e.g. [transport, queueLimits, fl]).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlSettings).
-author("David Leon").

-include("nerlSettings.hrl").

-export([parse/1, defaults/0, store/1, get/1, get/2]).
%% get/1 is also an auto-imported BIF (process dictionary); this module never uses it.
-compile({no_auto_import, [get/1]}).

-define(ETS, nerlnet_data).

%%% ------------------------------------------------------------------
%%% Schema: {Key, Type, Default}; Default = required for mandatory keys.
%%% Types: pos_int | non_neg_int | {int_range, Min, Max} | bool | {enum, [atom()]} |
%%%        {object, Schema}
%%% ------------------------------------------------------------------
schema() ->
  [{batchSize, pos_int, required},
   {frequency, pos_int, required},
   {workerBatchTimeoutMs, non_neg_int, ?NS_DEFAULT_WORKER_BATCH_TIMEOUT_MS},
   {transport, {object,
     [{wire, {enum, ?NS_TRANSPORT_WIRES}, ?NS_DEFAULT_TRANSPORT_WIRE},
      {localFastPath, bool, ?NS_DEFAULT_TRANSPORT_LOCAL_FAST_PATH},
      {maxChunkBytes, pos_int, ?NS_DEFAULT_TRANSPORT_MAX_CHUNK_BYTES},
      {queueLimits, {object,
        [{control, non_neg_int, ?NS_DEFAULT_QUEUE_LIMIT_CONTROL},
         {fl, non_neg_int, ?NS_DEFAULT_QUEUE_LIMIT_FL},
         {data, non_neg_int, ?NS_DEFAULT_QUEUE_LIMIT_DATA},
         {bulk, non_neg_int, ?NS_DEFAULT_QUEUE_LIMIT_BULK}]}, undefined},
      {pipelining, pos_int, ?NS_DEFAULT_TRANSPORT_PIPELINING},
      {seed, non_neg_int, ?NS_DEFAULT_TRANSPORT_SEED}]}, undefined},
   {flowControl, {object,
     [{enabled, bool, ?NS_DEFAULT_FLOW_CONTROL_ENABLED},
      {initialCredits, pos_int, ?NS_DEFAULT_FLOW_CONTROL_INITIAL_CREDITS},
      {creditBatch, pos_int, ?NS_DEFAULT_FLOW_CONTROL_CREDIT_BATCH},
      {creditWaitMs, non_neg_int, ?NS_DEFAULT_FLOW_CONTROL_CREDIT_WAIT_MS}]}, undefined},
   {shuffleEachEpoch, {object,
     [{enabled, bool, ?NS_DEFAULT_SHUFFLE_EACH_EPOCH_ENABLED},
      {seed, non_neg_int, ?NS_DEFAULT_SHUFFLE_EACH_EPOCH_SEED}]}, undefined},
   {results, {object,
     [{format, {enum, ?NS_RESULTS_FORMATS}, ?NS_DEFAULT_RESULTS_FORMAT},
      {chunkBytes, pos_int, ?NS_DEFAULT_RESULTS_CHUNK_BYTES},
      {flushIntervalMs, pos_int, ?NS_DEFAULT_RESULTS_FLUSH_INTERVAL_MS}]}, undefined},
   {routing, {object,
     [{ttl, {int_range, ?NS_MIN_ROUTING_TTL, ?NS_MAX_ROUTING_TTL}, ?NS_DEFAULT_ROUTING_TTL},
      {routeStats, bool, ?NS_DEFAULT_ROUTING_ROUTE_STATS},
      {failover, {object,
        [{failThreshold, pos_int, ?NS_DEFAULT_FAILOVER_FAIL_THRESHOLD},
         {holdDownMs, non_neg_int, ?NS_DEFAULT_FAILOVER_HOLD_DOWN_MS},
         {revert, {enum, ?NS_FAILOVER_REVERTS}, ?NS_DEFAULT_FAILOVER_REVERT},
         {revertQuietMs, non_neg_int, ?NS_DEFAULT_FAILOVER_REVERT_QUIET_MS}]}, undefined}]}, undefined}].

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------

%% @doc Validates a decoded nerlnetSettings object (binary or atom keys).
-spec parse(map()) -> {ok, map()} | {error, {Key :: atom() | [atom()], Why :: term()}}.
parse(SettingsMap) when is_map(SettingsMap) ->
  try {ok, parse_object(schema(), SettingsMap, [])}
  catch throw:{settings_error, Path, Why} -> {error, {error_key(Path), Why}}
  end;
parse(Other) ->
  {error, {nerlnetSettings, {not_an_object, Other}}}.

%% @doc All defaults (required keys excluded).
-spec defaults() -> map().
defaults() -> object_defaults(schema()).

%% @doc Stores a parsed settings map in nerlnet_data (caller must own the table).
-spec store(map()) -> true.
store(Settings) when is_map(Settings) ->
  ets:insert(?ETS, {?NERL_SETTINGS_ETS_KEY, Settings}).

%% @doc Value of a setting (atom key or nested path such as [transport, wire]).
%% Falls back to the built-in default when no settings are stored; raises
%% error({unknown_setting, Key}) when there is neither.
-spec get(atom() | [atom()]) -> term().
get(Key) ->
  case lookup(Key) of
    {ok, Value} -> Value;
    error ->
      case lookup_path(path(Key), defaults()) of
        {ok, Value} -> Value;
        error -> erlang:error({unknown_setting, Key})
      end
  end.

%% @doc Value of a setting or Default when it is not stored.
-spec get(atom() | [atom()], term()) -> term().
get(Key, Default) ->
  case lookup(Key) of
    {ok, Value} -> Value;
    error -> Default
  end.

%%% ------------------------------------------------------------------
%%% Internal: lookup
%%% ------------------------------------------------------------------
lookup(Key) ->
  case stored() of
    {ok, Settings} -> lookup_path(path(Key), Settings);
    error -> error
  end.

stored() ->
  try ets:lookup(?ETS, ?NERL_SETTINGS_ETS_KEY) of
    [{_, Settings}] -> {ok, Settings};
    [] -> error
  catch error:badarg -> error % table does not exist (not deployed)
  end.

path(Key) when is_atom(Key) -> [Key];
path(Path) when is_list(Path) -> Path.

lookup_path([], Value) -> {ok, Value};
lookup_path([K | Rest], Map) when is_map(Map) ->
  case maps:find(K, Map) of
    {ok, V} -> lookup_path(Rest, V);
    error -> error
  end;
lookup_path(_, _) -> error.

error_key([Key]) -> Key;
error_key(Path) -> Path.

%%% ------------------------------------------------------------------
%%% Internal: parsing
%%% ------------------------------------------------------------------
parse_object(Schema, Map, Path) ->
  lists:foldl(
    fun({Key, Type, Default}, Acc) ->
        KeyPath = Path ++ [Key],
        Value = case find(Key, Map) of
                  {ok, Raw} -> convert(Type, Raw, KeyPath);
                  error -> default_value(Type, Default, KeyPath)
                end,
        Acc#{Key => Value}
    end, #{}, Schema).

default_value({object, SubSchema}, _Default, KeyPath) -> parse_object(SubSchema, #{}, KeyPath);
default_value(_Type, required, KeyPath) -> fail(KeyPath, missing);
default_value(_Type, Default, _KeyPath) -> Default.

object_defaults(Schema) ->
  lists:foldl(
    fun({_Key, _Type, required}, Acc) -> Acc;
       ({Key, {object, SubSchema}, _}, Acc) -> Acc#{Key => object_defaults(SubSchema)};
       ({Key, _Type, Default}, Acc) -> Acc#{Key => Default}
    end, #{}, Schema).

%% JSON objects decode with binary keys; atom keys are accepted too.
find(Key, Map) ->
  case maps:find(atom_to_binary(Key), Map) of
    {ok, _} = Found -> Found;
    error -> maps:find(Key, Map)
  end.

convert({object, SubSchema}, Value, KeyPath) when is_map(Value) -> parse_object(SubSchema, Value, KeyPath);
convert({object, _}, Value, KeyPath) -> fail(KeyPath, {not_an_object, Value});
convert(pos_int, Value, KeyPath) ->
  case to_integer(Value) of
    {ok, I} when I > 0 -> I;
    {ok, _} -> fail(KeyPath, {not_positive, Value});
    error -> fail(KeyPath, {not_an_integer, Value})
  end;
convert(non_neg_int, Value, KeyPath) ->
  case to_integer(Value) of
    {ok, I} when I >= 0 -> I;
    {ok, _} -> fail(KeyPath, {negative, Value});
    error -> fail(KeyPath, {not_an_integer, Value})
  end;
convert({int_range, Min, Max}, Value, KeyPath) ->
  case to_integer(Value) of
    {ok, I} when I >= Min, I =< Max -> I;
    {ok, _} -> fail(KeyPath, {out_of_range, Value, Min, Max});
    error -> fail(KeyPath, {not_an_integer, Value})
  end;
convert(bool, Value, KeyPath) ->
  case normalize(Value) of
    <<"true">> -> true;
    <<"false">> -> false;
    _ -> fail(KeyPath, {not_a_boolean, Value})
  end;
convert({enum, Allowed}, Value, KeyPath) ->
  Normalized = normalize(Value),
  case [A || A <- Allowed, atom_to_binary(A) =:= Normalized] of
    [Atom] -> Atom;
    [] -> fail(KeyPath, {not_one_of, Allowed, Value})
  end.

fail(KeyPath, Why) -> throw({settings_error, KeyPath, Why}).

%% Integer, integral float or numeric string -> {ok, integer()} | error
to_integer(I) when is_integer(I) -> {ok, I};
to_integer(F) when is_float(F), F == trunc(F) -> {ok, trunc(F)};
to_integer(B) when is_binary(B) ->
  try {ok, binary_to_integer(string:trim(B))}
  catch error:badarg -> error
  end;
to_integer(L) when is_list(L) ->
  try to_integer(unicode:characters_to_binary(L))
  catch error:_ -> error
  end;
to_integer(_) -> error.

%% Lower-case binary form of strings/atoms (booleans and enumerations)
normalize(V) when is_atom(V) -> atom_to_binary(V);
normalize(V) when is_binary(V) -> string:lowercase(string:trim(V));
normalize(V) when is_list(V) ->
  try normalize(unicode:characters_to_binary(V))
  catch error:_ -> invalid
  end;
normalize(_) -> invalid.
