%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Access control of the control requests of a Nerlnet device
%%% (deploy, reset, end of session, restart of the cluster).
%%%
%%% Both checks are off unless configured, so existing setups keep working:
%%%
%%%   NERLNET_TOKEN         shared secret of the cluster (or NERLNET_TOKEN_FILE:
%%%                         a file whose first line is the secret). When set, a
%%%                         control request must carry the header
%%%                         x-nerl-token: <secret> (401 otherwise). The main
%%%                         server forwards it to the other devices, the
%%%                         apiServer sends it when NERLNET_TOKEN is set.
%%%                         A configured secret that cannot be used (file
%%%                         missing or unreadable, empty, blank first line,
%%%                         longer than 4096 bytes) refuses every control
%%%                         request: the check is never turned off by it.
%%%   NERLNET_CONTROL_ALLOW any (default) | private | comma separated list of
%%%                         IPv4 CIDRs and addresses ("10.0.0.0/24,192.168.1.7").
%%%                         Control requests from other sources get 403.
%%%
%%% Read-only routes (GET /status, GET /session, /isNerlnetDevice) and the
%%% data plane of the entities are not checked.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlAccess).
-author("David Leon").

-include("nerl_tools.hrl").
-include_lib("kernel/include/file.hrl").

-export([check/1, check/3, token_headers/0, token/0, allow/0, source_allowed/2, parse_allow/1, private_file/1]).

-define(TOKEN_ENV, "NERLNET_TOKEN").
-define(TOKEN_FILE_ENV, "NERLNET_TOKEN_FILE").
-define(ALLOW_ENV, "NERLNET_CONTROL_ALLOW").
-define(TOKEN_HEADER, <<"x-nerl-token">>).
-define(TOKEN_HEADER_STR, "x-nerl-token").
-define(TOKEN_MAX_BYTES, 4096). % a longer configured secret refuses every control request
-define(BLANKS, [$\s, $\t, $\r, $\n]).

-type allow() :: any | private | [{inet:ip4_address(), 0..32}].

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------

%% @doc ok, or {deny, HttpCode, Why} for a control request (cowboy Req).
-spec check(cowboy_req:req()) -> ok | {deny, 401 | 403, binary()}.
check(Req) ->
  {IP, _Port} = cowboy_req:peer(Req),
  check(IP, cowboy_req:header(?TOKEN_HEADER, Req), cowboy_req:path(Req)).

-spec check(inet:ip_address(), binary() | undefined, binary()) -> ok | {deny, 401 | 403, binary()}.
check(IP, Presented, Path) ->
  case source_allowed(IP, allow()) of
    false ->
      ?LOG_WARNING("Control request ~s from ~s refused: source not in ~s", [Path, inet:ntoa(IP), ?ALLOW_ENV]),
      {deny, 403, <<"source_not_allowed">>};
    true ->
      case token() of
        undefined -> ok;
        refuse -> % configured, but no usable secret (logged by token/0)
          ?LOG_WARNING("Control request ~s from ~s refused: ~s / ~s holds no usable secret",
                       [Path, inet:ntoa(IP), ?TOKEN_ENV, ?TOKEN_FILE_ENV]),
          {deny, 401, <<"token_required">>};
        Token ->
          case is_binary(Presented) andalso equal(Presented, Token) of
            true -> ok;
            false ->
              ?LOG_WARNING("Control request ~s from ~s refused: missing or wrong ~s", [Path, inet:ntoa(IP), ?TOKEN_HEADER]),
              {deny, 401, <<"token_required">>}
          end
      end
  end.

%% @doc Headers that authenticate a request of this device to another one (httpc).
-spec token_headers() -> [{string(), string()}].
token_headers() ->
  case token() of
    Token when is_binary(Token) -> [{?TOKEN_HEADER_STR, binary_to_list(Token)}];
    _ -> [] % none, or refuse: the receiver refuses the request (and logs why)
  end.

%% @doc The configured secret, undefined when none, refuse when one is
%% configured but unusable. Fail closed: a token file that cannot be read,
%% is empty or has a blank first line, or a secret above ?TOKEN_MAX_BYTES,
%% refuses every control request instead of turning the check off. The
%% secret is compared as bytes (blanks around it are removed).
-spec token() -> binary() | undefined | refuse.
token() ->
  case blank(os:getenv(?TOKEN_ENV)) of
    false ->
      case os:getenv(?TOKEN_FILE_ENV) of
        F when is_list(F), F =/= "" -> file_token(F);
        _ -> undefined
      end;
    V -> checked_token(env_bytes(V), ?TOKEN_ENV)
  end.

%% @doc true when only the owner may read or write File (mode 0600 / 0400).
-spec private_file(file:filename()) -> boolean().
private_file(File) ->
  case file:read_file_info(File) of
    {ok, #file_info{mode = Mode}} -> Mode band 8#077 =:= 0;
    {error, _} -> false
  end.
-spec allow() -> allow().
allow() ->
  case os:getenv(?ALLOW_ENV) of
    V when is_list(V), V =/= "" ->
      case parse_allow(V) of
        {ok, Allow} -> Allow;
        {error, Bad} ->
          ?LOG_ERROR("~s: cannot parse ~p: only this host may send control requests", [?ALLOW_ENV, Bad]),
          [{{127, 0, 0, 1}, 32}]
      end;
    _ -> any
  end.

-spec parse_allow(string()) -> {ok, allow()} | {error, string()}.
parse_allow(Value) ->
  case string:lowercase(string:trim(Value)) of
    "any" -> {ok, any};
    "private" -> {ok, private};
    List ->
      Items = [string:trim(I) || I <- string:split(List, ",", all), string:trim(I) =/= ""],
      try {ok, [cidr(I) || I <- Items]}
      catch throw:{bad, I} -> {error, I}
      end
  end.

-spec source_allowed(inet:ip_address(), allow()) -> boolean().
source_allowed(_IP, any) -> true;
source_allowed(IP, private) -> nerlDiscovery:source_allowed(IP, private);
source_allowed({0, 0, 0, 0, 0, 16#ffff, X, Y}, Nets) ->
  source_allowed({X bsr 8, X band 16#ff, Y bsr 8, Y band 16#ff}, Nets);
source_allowed({0, 0, 0, 0, 0, 0, 0, 1}, Nets) -> source_allowed({127, 0, 0, 1}, Nets);
source_allowed({_, _, _, _} = IP, Nets) when is_list(Nets) ->
  IPInt = ip_int(IP),
  lists:any(fun({Net, Bits}) -> mask(IPInt, Bits) =:= mask(ip_int(Net), Bits) end, Nets);
source_allowed(_IP, _Nets) -> false.

%%% ------------------------------------------------------------------
%%% Internal
%%% ------------------------------------------------------------------
file_token(F) ->
  case file:read_file(F) of
    {ok, Bin} ->
      warn_if_shared(F),
      checked_token(trim(hd(binary:split(Bin, [<<"\n">>, <<"\r">>]))), ?TOKEN_FILE_ENV);
    {error, Reason} ->
      ?LOG_ERROR("~s ~s cannot be read (~p): control requests are refused", [?TOKEN_FILE_ENV, F, Reason]),
      refuse
  end.

checked_token(<<>>, Source) ->
  ?LOG_ERROR("~s holds no secret (empty, or a blank first line): control requests are refused", [Source]),
  refuse;
checked_token(Token, Source) when byte_size(Token) > ?TOKEN_MAX_BYTES ->
  ?LOG_ERROR("~s: the secret is longer than ~b bytes: control requests are refused", [Source, ?TOKEN_MAX_BYTES]),
  refuse;
checked_token(Token, _Source) -> Token.

%% false for an unset or blank variable, else its value
blank(V) when is_list(V) ->
  case lists:all(fun(C) -> lists:member(C, ?BLANKS) end, V) of
    true -> false;
    false -> V
  end;
blank(_) -> false.

%% the bytes of an environment value (os:getenv/1 gives characters)
env_bytes(V) ->
  case unicode:characters_to_binary(V) of
    B when is_binary(B) -> trim(B);
    _ -> trim(list_to_binary([C band 16#ff || C <- V]))
  end.

%% blanks removed at both ends, byte by byte (the secret may be any bytes)
trim(B) -> trim_trailing(trim_leading(B)).

trim_leading(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t; C =:= $\r; C =:= $\n -> trim_leading(Rest);
trim_leading(B) -> B.

trim_trailing(<<>>) -> <<>>;
trim_trailing(B) ->
  case binary:last(B) of
    C when C =:= $\s; C =:= $\t; C =:= $\r; C =:= $\n -> trim_trailing(binary:part(B, 0, byte_size(B) - 1));
    _ -> B
  end.

%% once per file: a secret that other users can read is not a secret
warn_if_shared(F) ->
  Key = {?MODULE, shared_token_file_warned, F},
  case persistent_term:get(Key, false) orelse private_file(F) of
    true -> ok;
    false ->
      persistent_term:put(Key, true),
      ?LOG_WARNING("~s ~s can be read by other users: chmod 600 it", [?TOKEN_FILE_ENV, F])
  end.

%% compares every byte (no early exit on the first difference)
equal(A, B) when byte_size(A) =/= byte_size(B) -> false;
equal(A, B) ->
  0 =:= lists:foldl(fun({X, Y}, Acc) -> Acc bor (X bxor Y) end, 0,
                    lists:zip(binary_to_list(A), binary_to_list(B))).

cidr(Item) ->
  {Addr, Bits} = case string:split(Item, "/") of
                   [A] -> {A, 32};
                   [A, B] ->
                     case string:to_integer(B) of
                       {N, ""} when N >= 0, N =< 32 -> {A, N};
                       _ -> throw({bad, Item})
                     end
                 end,
  case inet:parse_ipv4strict_address(Addr) of
    {ok, IP} -> {IP, Bits};
    {error, _} -> throw({bad, Item})
  end.

ip_int({A, B, C, D}) -> (A bsl 24) bor (B bsl 16) bor (C bsl 8) bor D.

mask(_Int, 0) -> 0;
mask(Int, Bits) -> Int bsr (32 - Bits).
