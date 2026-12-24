%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Checks of the distributed configuration (dc.json) and the
%%% communication map (conn.json) before they are parsed into atoms.
%%%
%%% validate/3 runs on the decoded JSON maps and creates no atom. It
%%%   - bounds the number of strings a deployment may turn into atoms
%%%     (atom table safety: the initiator port accepts JSONs from the LAN);
%%%   - refuses a deployment that would bring the atom table close to its
%%%     limit (the VM aborts when the table is full);
%%%   - reports the configuration mistakes that used to surface as crashes
%%%     deep in the parser or in an entity, with the JSON path of each one
%%%     ("dc.json: clients[0] (c1): worker \"w9\" is not defined in \"workers\"").
%%%
%%% format_error/1 turns any deployment failure into one line of text for
%%% GET /status "lastError" (no stack trace, no file paths).
%%%
%%% Limits: NERLNET_DC_MAX_NAMES (default ?DEFAULT_MAX_NAMES) distinct
%%% strings per deployment; names are 1..64 characters of [A-Za-z0-9_.-].
%%% @end
%%%-------------------------------------------------------------------
-module(nerlDcValidate).
-author("David Leon").

-export([validate/3, format_error/1, max_names/0, atomizable_strings/1, without_paths/1]).

-define(DEFAULT_MAX_NAMES, 16384).
-define(MAX_NAMES_ENV, "NERLNET_DC_MAX_NAMES").
-define(NAME_MAX_CHARS, 64).
-define(ATOM_HEADROOM, 0.9).        % refuse a deployment that would fill the table above this share
-define(MAX_ERRORS, 20).            % errors reported (the rest are counted)
-define(SHOW_CHARS, 40).            % characters of a bad value shown in a message
-define(SPECIAL_ENTITIES, [<<"mainServer">>, <<"apiServer">>]).
-define(ENTITY_SECTIONS, [<<"routers">>, <<"sources">>, <<"clients">>]).

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------

%% @doc ok with warnings (logged by the caller) or every error found.
-spec validate(DC :: term(), Conn :: term(), ThisDeviceIP :: string()) ->
        {ok, [binary()]} | {error, [binary()]}.
validate(DC, Conn, ThisDeviceIP) when is_map(DC), is_map(Conn) ->
  case atom_budget(DC, Conn) of
    ok ->
      {Errors, Warnings} = check(DC, Conn, ThisDeviceIP),
      case Errors of
        [] -> {ok, Warnings};
        _ -> {error, limit_errors(Errors)}
      end;
    {error, Msg} -> {error, [Msg]}
  end;
validate(DC, _Conn, _IP) when not is_map(DC) -> {error, [<<"dc.json: must be a JSON object">>]};
validate(_DC, _Conn, _IP) -> {error, [<<"conn.json: must be a JSON object">>]}.

-spec max_names() -> pos_integer().
max_names() ->
  case os:getenv(?MAX_NAMES_ENV) of
    false -> ?DEFAULT_MAX_NAMES;
    Value ->
      case string:to_integer(Value) of
        {N, ""} when N > 0 -> N;
        _ -> ?DEFAULT_MAX_NAMES
      end
  end.

%% @doc Upper bound of the atoms a parse of Term can create: the distinct
%% object keys, string values and comma separated pieces (trimmed or not)
%% of at most 255 characters (longer strings are never atoms).
-spec atomizable_strings(term()) -> non_neg_integer().
atomizable_strings(Term) ->
  map_size(collect(Term, #{})).

%% @doc One line of text for a deployment failure (GET /status lastError).
-spec format_error(term()) -> binary().
format_error(Reason) ->
  try iolist_to_binary(fmt(Reason))
  catch _:_ -> iolist_to_binary(io_lib:format("~0P", [without_paths(Reason), 12]))
  end.

%% @doc Term with every string or binary that holds a '/' replaced by
%% "<path>": the reasons of failures shown by GET /status (lastError,
%% entityFailures) are public and must not tell the file system of the device
%% (user names, home directories), e.g. {enoent, "/Users/u/m.onnx"} or the
%% file of a stack frame.
-spec without_paths(term()) -> term().
without_paths(L) when is_list(L) ->
  case io_lib:printable_unicode_list(L) of
    true -> case lists:member($/, L) of true -> "<path>"; false -> L end;
    false -> try [without_paths(E) || E <- L] catch error:_ -> L end % an improper list is kept
  end;
without_paths(B) when is_binary(B) ->
  case binary:match(B, <<"/">>) of nomatch -> B; _ -> <<"<path>">> end;
without_paths(T) when is_tuple(T) -> list_to_tuple([without_paths(E) || E <- tuple_to_list(T)]);
without_paths(M) when is_map(M) -> maps:from_list([{without_paths(K), without_paths(V)} || {K, V} <- maps:to_list(M)]);
without_paths(Other) -> Other.

%%% ------------------------------------------------------------------
%%% Atom table
%%% ------------------------------------------------------------------
atom_budget(DC, Conn) ->
  N = map_size(collect(Conn, collect(DC, #{}))),
  Max = max_names(),
  Count = erlang:system_info(atom_count),
  Limit = erlang:system_info(atom_limit),
  if
    N > Max ->
      {error, fmt_bin("dc.json + conn.json: ~b distinct names and values, at most ~b are accepted "
              "(set ~s to raise the limit)", [N, Max, ?MAX_NAMES_ENV])};
    Count + N > Limit * ?ATOM_HEADROOM ->
      {error, fmt_bin("this Nerlnet node has used ~b of its ~b atoms; restart it before the next "
              "deployment (NerlnetRun.sh daemon restart)", [Count, Limit])};
    true -> ok
  end.

collect(M, Acc) when is_map(M) ->
  maps:fold(fun(K, V, A) -> collect(V, add_string(K, A)) end, Acc, M);
collect(L, Acc) when is_list(L) -> lists:foldl(fun collect/2, Acc, L);
collect(B, Acc) when is_binary(B) -> add_string(B, Acc);
collect(_, Acc) -> Acc.

add_string(B, Acc) when is_binary(B) -> % comma separated lists of names are atomized piece by piece, at any length
  Pieces = binary:split(B, <<",">>, [global]),
  lists:foldl(fun(P, A) -> add_one(string:trim(P), add_one(P, A)) end, add_one(B, Acc), Pieces);
add_string(_, Acc) -> Acc.

%% an atom holds at most 255 characters: 255 bytes (list_to_atom of the bytes)
%% or 255 UTF-8 characters, up to 1020 bytes (binary_to_atom/1)
add_one(B, Acc) when is_binary(B), byte_size(B) =< 255 -> Acc#{B => true};
add_one(B, Acc) when is_binary(B), byte_size(B) =< 1020 ->
  case unicode:characters_to_list(B) of
    L when is_list(L), length(L) =< 255 -> Acc#{B => true};
    _ -> Acc
  end;
add_one(_, Acc) -> Acc.

%%% ------------------------------------------------------------------
%%% Structure
%%% ------------------------------------------------------------------
check(DC, Conn, ThisDeviceIP) ->
  S0 = #{errors => [], warnings => []},
  S1 = required(DC, S0),
  case maps:get(errors, S1) of
    [] ->
      {Declared, S2} = entities(DC, S1),
      S3 = sources(DC, workers(DC, S2)),
      S4 = devices(DC, Declared, ThisDeviceIP, S3),
      S5 = conn(Conn, Declared, S4),
      {lists:reverse(maps:get(errors, S5)), lists:reverse(maps:get(warnings, S5))};
    Errors -> {lists:reverse(Errors), []}
  end.

required(DC, S) ->
  Lists = [<<"devices">>, <<"clients">>, <<"workers">>, <<"routers">>, <<"sources">>],
  Objects = [<<"nerlnetSettings">>, <<"model_sha">>],
  S1 = lists:foldl(fun(K, A) ->
                       case maps:find(K, DC) of
                         {ok, L} when is_list(L) -> A;
                         {ok, _} -> err(A, "dc.json: \"~s\" must be a list", [K]);
                         error -> err(A, "dc.json: missing \"~s\" (a list)", [K])
                       end
                   end, S, Lists),
  lists:foldl(fun(K, A) ->
                  case maps:find(K, DC) of
                    {ok, M} when is_map(M) -> A;
                    {ok, _} -> err(A, "dc.json: \"~s\" must be an object", [K]);
                    error -> err(A, "dc.json: missing \"~s\" (an object)", [K])
                  end
              end, S1, Objects).

%% routers, sources, clients (+ mainServer / apiServer): names unique and well formed
entities(DC, S) ->
  {Names, S1} =
    lists:foldl(fun(Section, {Acc, A}) ->
                    lists:foldl(fun({I, E}, {Acc1, A1}) ->
                                    Path = path(Section, I),
                                    case entry_name(E, Path, A1) of
                                      {ok, Name, A2} ->
                                        case maps:find(Name, Acc1) of
                                          {ok, Other} -> {Acc1, err(A2, "dc.json: ~s: the name \"~s\" is already used by ~s", [Path, Name, Other])};
                                          error -> {Acc1#{Name => Path}, A2}
                                        end;
                                      {error, A2} -> {Acc1, A2}
                                    end
                                end, {Acc, A}, indexed(maps:get(Section, DC)))
                end, {#{}, S}, ?ENTITY_SECTIONS),
  Special = maps:from_list([{N, N} || N <- ?SPECIAL_ENTITIES, is_map_key(N, DC)]),
  S2 = maps:fold(fun(N, _, A) ->
                     case maps:find(N, Names) of
                       {ok, Path} -> err(A, "dc.json: ~s: \"~s\" is a reserved name", [Path, N]);
                       error -> A
                     end
                 end, S1, Special),
  S3 = lists:foldl(fun({I, C}, A) -> client_workers(C, path(<<"clients">>, I), A) end,
                   S2, indexed(maps:get(<<"clients">>, DC))),
  {maps:merge(Names, Special), S3}.

client_workers(C, Path, S) when is_map(C) ->
  case maps:find(<<"workers">>, C) of
    {ok, W} when is_binary(W) ->
      case [P || P <- binary:split(W, <<",">>, [global])] of
        [<<>>] -> err(S, "dc.json: ~s~s: \"workers\" is empty", [Path, label(C)]);
        Pieces -> lists:foldl(fun(P, A) -> check_name(P, [Path, label(C), ": worker"], A) end, S, Pieces)
      end;
    {ok, _} -> err(S, "dc.json: ~s~s: \"workers\" must be a comma separated string of worker names", [Path, label(C)]);
    error -> err(S, "dc.json: ~s~s: missing \"workers\"", [Path, label(C)])
  end;
client_workers(_, _, S) -> S.

%% every worker of a client is defined once in "workers" and its model is in "model_sha"
workers(DC, S) ->
  Models = maps:get(<<"model_sha">>, DC),
  {Defined, S1} =
    lists:foldl(fun({I, W}, {Acc, A}) ->
                    Path = path(<<"workers">>, I),
                    case entry_name(W, Path, A) of
                      {ok, Name, A1} ->
                        A2 = case maps:find(<<"model_sha">>, W) of
                               {ok, Sha} when is_binary(Sha) ->
                                 case is_map_key(Sha, Models) of
                                   true -> A1;
                                   false -> err(A1, "dc.json: ~s (~s): model_sha \"~s\" is not a key of \"model_sha\"", [Path, Name, show(Sha)])
                                 end;
                               _ -> err(A1, "dc.json: ~s (~s): missing \"model_sha\"", [Path, Name])
                             end,
                        case is_map_key(Name, Acc) of
                          true -> {Acc, err(A2, "dc.json: ~s: worker \"~s\" is defined twice", [Path, Name])};
                          false -> {Acc#{Name => Path}, A2}
                        end;
                      {error, A1} -> {Acc, A1}
                    end
                end, {#{}, S}, indexed(maps:get(<<"workers">>, DC))),
  {_, S2} =
    lists:foldl(fun({I, C}, {Owners, A}) ->
                    Path = path(<<"clients">>, I),
                    case is_map(C) andalso maps:find(<<"workers">>, C) of
                      {ok, Ws} when is_binary(Ws), Ws =/= <<>> ->
                        lists:foldl(fun(W, {O, A1}) ->
                                        A2 = case is_map_key(W, Defined) of
                                               true -> A1;
                                               false -> err(A1, "dc.json: ~s~s: worker \"~s\" is not defined in \"workers\"", [Path, label(C), show(W)])
                                             end,
                                        case maps:find(W, O) of
                                          {ok, Other} -> {O, err(A2, "dc.json: ~s~s: worker \"~s\" already belongs to ~s", [Path, label(C), show(W), Other])};
                                          error -> {O#{W => Path}, A2}
                                        end
                                    end, {Owners, A}, binary:split(Ws, <<",">>, [global]));
                      _ -> {Owners, A}
                    end
                end, {#{}, S1}, indexed(maps:get(<<"clients">>, DC))),
  S2.

%% the frequency of a source divides its send interval (1000 / frequency)
sources(DC, S) ->
  lists:foldl(fun({I, Src}, A) when is_map(Src) ->
                  Path = path(<<"sources">>, I),
                  case maps:find(<<"frequency">>, Src) of
                    {ok, F} ->
                      case positive_int(F) of
                        true -> A;
                        false -> err(A, "dc.json: ~s~s: \"frequency\" must be a positive integer (batches per second), got ~s",
                                     [Path, label(Src), show(F)])
                      end;
                    error -> err(A, "dc.json: ~s~s: missing \"frequency\"", [Path, label(Src)])
                  end;
                 (_, A) -> A % reported by entities/2
              end, S, indexed(maps:get(<<"sources">>, DC))).

positive_int(V) when is_integer(V) -> V > 0;
positive_int(V) when is_float(V) -> V == trunc(V) andalso V > 0;
positive_int(V) when is_binary(V) ->
  try binary_to_integer(string:trim(V)) > 0 catch error:badarg -> false end;
positive_int(_) -> false.

devices(DC, Declared, ThisDeviceIP, S) ->
  Devices = indexed(maps:get(<<"devices">>, DC)),
  {IPs, S1} =
    lists:foldl(fun({I, D}, {Acc, A}) ->
                    Path = path(<<"devices">>, I),
                    case entry_name(D, Path, A) of
                      {ok, Name, A1} ->
                        case maps:find(<<"ipv4">>, D) of
                          {ok, IP} when is_binary(IP), IP =/= <<>> ->
                            A2 = device_ports(DC, D, [Path, " (", Name, ")"],
                                              device_entities(D, [Path, " (", Name, ")"], Declared, A1)),
                            case lists:keyfind(IP, 1, Acc) of
                              {IP, Other} -> {Acc, err(A2, "dc.json: ~s (~s): ipv4 ~s is also the address of device ~s", [Path, Name, IP, Other])};
                              false -> {[{IP, Name} | Acc], A2}
                            end;
                          _ -> {Acc, err(A1, "dc.json: ~s (~s): missing \"ipv4\"", [Path, Name])}
                        end;
                      {error, A1} -> {Acc, A1}
                    end
                end, {[], S}, Devices),
  This = unicode:characters_to_binary(ThisDeviceIP),
  case IPs =/= [] andalso not lists:keymember(This, 1, IPs) of
    true ->
      Listed = lists:join(", ", [[IP, " (", N, ")"] || {IP, N} <- lists:reverse(IPs)]),
      err(S1, "dc.json: devices: this device (~s) is not listed; the devices are ~s. "
              "Fix the ipv4 of this device in the DC file, or start Nerlnet with --device-ip", [This, Listed]);
    false -> S1
  end.

device_entities(D, Path, Declared, S) ->
  case maps:find(<<"entities">>, D) of
    {ok, E} when is_binary(E) ->
      lists:foldl(fun(Name, A) ->
                      case check_name_ok(Name) of
                        false -> err(A, "dc.json: ~s: entity \"~s\" is not a valid name", [Path, show(Name)]);
                        true when is_map_key(Name, Declared) -> A;
                        true -> warn(A, "dc.json: ~s: entity \"~s\" is not defined (ignored)", [Path, Name])
                      end
                  end, S, [N || N <- binary:split(E, <<",">>, [global]), N =/= <<>>]);
    _ -> err(S, "dc.json: ~s: missing \"entities\" (a comma separated string)", [Path])
  end.

%% two entities of one device on the same port: the second never listens
device_ports(DC, D, Path, S) ->
  Names = case maps:find(<<"entities">>, D) of
            {ok, E} when is_binary(E) -> binary:split(E, <<",">>, [global]);
            _ -> []
          end,
  Entries = lists:append([[E || E <- maps:get(Sec, DC, []), is_map(E)] || Sec <- ?ENTITY_SECTIONS]) ++
            [(maps:get(N, DC))#{<<"name">> => N} || N <- ?SPECIAL_ENTITIES, is_map(maps:get(N, DC, undefined))],
  Ports = [{port_int(maps:get(<<"port">>, E, undefined)), maps:get(<<"name">>, E)}
           || E <- Entries, lists:member(maps:get(<<"name">>, E, undefined), Names)],
  {_, S1} = lists:foldl(fun({undefined, _}, Acc) -> Acc;
                           ({P, N}, {Seen, A}) ->
                              case maps:find(P, Seen) of
                                {ok, Other} -> {Seen, err(A, "dc.json: ~s: entities ~s and ~s both use port ~b", [Path, Other, N, P])};
                                error -> {Seen#{P => N}, A}
                              end
                        end, {#{}, S}, Ports),
  S1.

port_int(P) when is_integer(P) -> P;
port_int(P) when is_binary(P) -> try binary_to_integer(string:trim(P)) catch error:badarg -> undefined end;
port_int(_) -> undefined.

conn(Conn, Declared, S) ->
  case maps:find(<<"connectionsMap">>, Conn) of
    {ok, CM} when is_map(CM) ->
      maps:fold(fun(Router, Entities, A) ->
                    Path = ["connectionsMap.", show(Router)],
                    A1 = known_name(Router, Path, Declared, A),
                    case Entities of
                      L when is_list(L) -> lists:foldl(fun(E, A2) -> known_name(E, Path, Declared, A2) end, A1, L);
                      _ -> err(A1, "conn.json: ~s: must be a list of entity names", [Path])
                    end
                end, S, CM);
    {ok, _} -> err(S, "conn.json: \"connectionsMap\" must be an object", []);
    error -> err(S, "conn.json: missing \"connectionsMap\"", [])
  end.

known_name(Name, Path, Declared, S) when is_binary(Name) ->
  case check_name_ok(Name) of
    false -> err(S, "conn.json: ~s: \"~s\" is not a valid name", [Path, show(Name)]);
    true when is_map_key(Name, Declared) -> S;
    true -> warn(S, "conn.json: ~s: \"~s\" is not an entity of the DC file (ignored)", [Path, Name])
  end;
known_name(_, Path, _Declared, S) -> err(S, "conn.json: ~s: entity names must be strings", [Path]).

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
entry_name(E, Path, S) when is_map(E) ->
  case maps:find(<<"name">>, E) of
    {ok, N} when is_binary(N) ->
      case check_name_ok(N) of
        true -> {ok, N, S};
        false -> {error, err(S, "dc.json: ~s: name \"~s\" must be 1-~b characters of A-Z a-z 0-9 _ . -", [Path, show(N), ?NAME_MAX_CHARS])}
      end;
    _ -> {error, err(S, "dc.json: ~s: missing \"name\"", [Path])}
  end;
entry_name(_, Path, S) -> {error, err(S, "dc.json: ~s: must be an object", [Path])}.

check_name(N, Path, S) ->
  case check_name_ok(N) of
    true -> S;
    false -> err(S, "dc.json: ~s \"~s\" must be 1-~b characters of A-Z a-z 0-9 _ . -", [Path, show(N), ?NAME_MAX_CHARS])
  end.

check_name_ok(N) when is_binary(N), byte_size(N) >= 1, byte_size(N) =< ?NAME_MAX_CHARS ->
  lists:all(fun(C) -> (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
                      (C >= $0 andalso C =< $9) orelse C =:= $_ orelse C =:= $. orelse C =:= $- end,
            binary_to_list(N));
check_name_ok(_) -> false.

label(#{<<"name">> := N}) when is_binary(N) -> [" (", show(N), ")"];
label(_) -> "".

indexed(L) -> lists:zip(lists:seq(0, length(L) - 1), L).

path(Section, I) -> [Section, "[", integer_to_list(I), "]"].

show(B) when is_binary(B) ->
  case unicode:characters_to_list(B) of
    L when is_list(L), length(L) > ?SHOW_CHARS -> [lists:sublist(L, ?SHOW_CHARS), "..."];
    L when is_list(L) -> L;
    _ -> "<not UTF-8>"
  end;
show(T) -> io_lib:format("~0P", [T, 4]).

err(S = #{errors := E}, Fmt, Args) -> S#{errors := [fmt_bin(Fmt, Args) | E]}.
warn(S = #{warnings := W}, Fmt, Args) -> S#{warnings := [fmt_bin(Fmt, Args) | W]}.

fmt_bin(Fmt, Args) -> unicode:characters_to_binary(io_lib:format(Fmt, Args)).

limit_errors(Errors) when length(Errors) > ?MAX_ERRORS ->
  lists:sublist(Errors, ?MAX_ERRORS) ++ [fmt_bin("... and ~b more", [length(Errors) - ?MAX_ERRORS])];
limit_errors(Errors) -> Errors.

%%% ------------------------------------------------------------------
%%% Messages of deployment failures
%%% ------------------------------------------------------------------
fmt({invalid_dc, Errors}) -> lists:join("; ", Errors);
fmt({invalid_dc_field, Field, Value}) ->
  io_lib:format("dc.json: \"~s\" must be an integer (a number or a numeric string), got ~s", [Field, show(Value)]);
fmt({invalid_dc_field, Field, Value, Entity}) when is_binary(Entity) ->
  io_lib:format("dc.json: ~s: \"~s\" must be an integer (a number or a numeric string), got ~s", [show(Entity), Field, show(Value)]);
fmt({invalid_dc_field, Field, Value, _}) -> fmt({invalid_dc_field, Field, Value});
fmt({missing_dc_field, Key, Entity}) ->
  io_lib:format("dc.json: ~s: missing \"~s\"", [show(Entity), Key]);
fmt({invalid_nerlnet_settings, {Key, Why}}) ->
  io_lib:format("dc.json: nerlnetSettings.~s: ~s", [key_path(Key), why(Why)]);
fmt({invalid_links_properties, {Key, Why}}) ->
  io_lib:format("conn.json: linksProperties ~s: ~s", [key_path(Key), why(Why)]);
fmt({invalid_routing, Errors}) when is_list(Errors) -> ["routing: ", lists:join("; ", Errors)];
fmt({invalid_collaborations, Msg}) -> ["dc.json: collaborations: ", Msg];
fmt({json_invalid, Which, _}) -> io_lib:format("~s.json is not valid JSON", [Which]);
fmt({json_not_an_object, Which, _}) -> io_lib:format("~s.json must be a JSON object", [Which]);
fmt({json_read_failed, _Path, Why}) -> io_lib:format("the uploaded JSON files could not be read (~p)", [Why]);
fmt({port_in_use, Entity, Port}) ->
  io_lib:format("port ~b of entity ~s is in use on this device (another program, or a second Nerlnet node); "
                "free it or change the port in the DC file", [Port, Entity]);
fmt({listener_failed, Entity, Port, Why}) -> io_lib:format("entity ~s could not listen on port ~b (~0P)", [Entity, Port, without_paths(Why), 6]);
fmt({entity_start_failed, Entity, Why}) -> io_lib:format("entity ~s did not start: ~s", [Entity, short(Why)]);
fmt({graph_not_connected, Names}) ->
  io_lib:format("conn.json: connectionsMap leaves ~s unreachable from the rest of the network", [lists:join(", ", [atom_to_list(N) || N <- Names])]);
fmt({Class, Reason, [{M, F, A, Loc} | _]}) when Class =:= error; Class =:= exit; Class =:= throw ->
  Arity = case A of N when is_integer(N) -> N; L -> length(L) end,
  io_lib:format("internal error ~p:~0P in ~s:~s/~b line ~p (details in the Nerlnet log)",
                [Class, without_paths(Reason), 8, M, F, Arity, proplists:get_value(line, Loc, '?')]);
fmt(Other) -> io_lib:format("~0P", [without_paths(Other), 12]).

%% the innermost reason of a supervisor child start error, without child specs or pids
short({{entity_start_failed, _Mod, Why}, {child, _, _, _, _, _, _, _, _}}) -> short(Why);
short({{entity_start_failed, _Mod, Why}, _Child}) -> short(Why);
short({error, Why}) -> short(Why);
short({badmatch, Why}) -> short(Why);
short(Why) -> io_lib:format("~0P", [without_paths(Why), 8]).

key_path(K) when is_atom(K) -> atom_to_list(K);
key_path(L) when is_list(L) -> lists:join(".", [key_path(K) || K <- L]);
key_path(B) when is_binary(B) -> B;
key_path(K) -> io_lib:format("~0p", [K]).

why({not_positive, V}) -> io_lib:format("must be a positive number, got ~s", [show(V)]);
why(W) -> io_lib:format("~0P", [W, 8]).
