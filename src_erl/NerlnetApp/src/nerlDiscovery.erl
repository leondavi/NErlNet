%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc LAN discovery responder of a Nerlnet device (protocol v1,
%%% docs/Discovery.md).
%%%
%%% Listens on UDP port 8484 (the number of the HTTP initiator port;
%%% NERLNET_DISCOVERY_PORT changes it, NERLNET_DISCOVERY=off disables the
%%% responder). A request is the ASCII datagram
%%%
%%%   NERLNET-DISCOVER 1 <nonce>        (nonce: 1..32 hex characters)
%%%
%%% and the reply, sent unicast to the address and port of the request, is
%%% one compact JSON object (response/2, at most ?MAX_RESPONSE_BYTES):
%%%
%%%   {"nerlnet":1,"nonce":"..","version":"1.7.2","release":"Serotonin",
%%%    "hostname":"..","ips":[..],"device_ip":"..","http_port":8484,
%%%    "state":"waiting_init","session":{..},"device":"..","entities":[..],
%%%    "backends":["torch","onnx"],"os":"darwin","arch":"aarch64",
%%%    "otp":"28","uptime_s":12}
%%%
%%% Hardening: datagrams longer than ?MAX_REQUEST_BYTES or not matching the
%%% request grammar are dropped silently; only sources in private networks
%%% are answered (RFC 1918, loopback, link-local, IPv6 ULA; set
%%% NERLNET_DISCOVERY_ALLOW=any to answer every source); at most
%%% ?DEFAULT_RATE_PER_S replies per source and second and
%%% ?GLOBAL_RATE_PER_S in total. The reply never holds paths, user names
%%% or environment values.
%%%
%%% host_info/0 builds the same fields for GET /status of the initiator, so a
%%% TCP sweep finds the same information as the UDP broadcast.
%%%
%%% A responder that is disabled or cannot bind its port does not start
%%% (init/1 returns ignore): discovery is optional, the device works without.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlDiscovery).
-author("David Leon").

-behaviour(gen_server).

-include("nerl_tools.hrl").
-include("nerlnetApp.hrl").

-export([start_link/1, port/0, stats/0]).
-export([options/1, parse_request/1, source_allowed/2, response/2, host_info/0, release_info/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(PROTOCOL_VERSION, 1).
-define(DEFAULT_PORT, ?NERLNET_INIT_PORT).
-define(ENV_ENABLED, "NERLNET_DISCOVERY").
-define(ENV_PORT, "NERLNET_DISCOVERY_PORT").
-define(ENV_ALLOW, "NERLNET_DISCOVERY_ALLOW").
-define(MAX_REQUEST_BYTES, 128).
-define(MAX_RESPONSE_BYTES, 1200).
-define(MAX_NONCE_CHARS, 32).
-define(DEFAULT_RATE_PER_S, 5).
-define(GLOBAL_RATE_PER_S, 200).
-define(RATE_TABLE_PRUNE_SIZE, 4096).
-define(ACTIVE_N, 50).
-define(MAX_IPS, 8).
-define(MAX_TEXT_CHARS, 64).
-define(RELEASE_KEY, {?MODULE, release_info}).
-define(FALLBACK_RELEASE, <<"unknown">>).
-define(REQUEST_PREFIX, "NERLNET-DISCOVER 1 ").

-record(state, {sockets = [] :: [gen_udp:socket()],
                port :: inet:port_number(),
                allow = private :: private | any,
                rate_per_s = ?DEFAULT_RATE_PER_S :: pos_integer(),
                rates = #{} :: #{inet:ip_address() => {integer(), non_neg_integer()}},
                global = {0, 0} :: {integer(), non_neg_integer()},
                stats = #{received => 0, replied => 0, malformed => 0, source => 0, rate => 0}}).

%%% ------------------------------------------------------------------
%%% API
%%% ------------------------------------------------------------------

%% Opts (each overrides its environment variable): enabled (boolean),
%% port (0 = any free port, tests), allow (private | any), rate_per_s.
-spec start_link(map()) -> {ok, pid()} | ignore | {error, term()}.
start_link(Opts) when is_map(Opts) ->
  gen_server:start_link({local, ?MODULE}, ?MODULE, Opts, []).

%% @doc The bound UDP port (IPv4 socket), undefined when not running.
-spec port() -> inet:port_number() | undefined.
port() ->
  try gen_server:call(?MODULE, port, 5000)
  catch exit:_ -> undefined
  end.

%% @doc Counters: received, replied, malformed, source (not allowed), rate (limited).
-spec stats() -> map().
stats() -> gen_server:call(?MODULE, stats, 5000).

%% @doc Effective options: Opts over the environment over the defaults.
-spec options(map()) -> #{enabled := boolean(), port := inet:port_number(), allow := private | any,
                          rate_per_s := pos_integer()}.
options(Opts) ->
  #{enabled => maps:get(enabled, Opts, env_enabled()),
    port => maps:get(port, Opts, env_port()),
    allow => maps:get(allow, Opts, env_allow()),
    rate_per_s => maps:get(rate_per_s, Opts, ?DEFAULT_RATE_PER_S)}.

%% @doc {ok, Nonce} for a valid request datagram (one trailing newline is
%% accepted), {error, oversized | malformed} otherwise.
-spec parse_request(binary()) -> {ok, binary()} | {error, oversized | malformed}.
parse_request(Packet) when is_binary(Packet), byte_size(Packet) > ?MAX_REQUEST_BYTES -> {error, oversized};
parse_request(Packet) when is_binary(Packet) ->
  Line = strip_newline(Packet),
  case Line of
    <<?REQUEST_PREFIX, Nonce/binary>> when byte_size(Nonce) >= 1, byte_size(Nonce) =< ?MAX_NONCE_CHARS ->
      case lists:all(fun is_hex/1, binary_to_list(Nonce)) of
        true -> {ok, Nonce};
        false -> {error, malformed}
      end;
    _ -> {error, malformed}
  end;
parse_request(_) -> {error, malformed}.

%% @doc private: loopback, RFC 1918, link-local (IPv4 and IPv6), IPv6 ULA
%% fc00::/7 and IPv4-mapped IPv6 forms of those. any: every source.
-spec source_allowed(inet:ip_address(), private | any) -> boolean().
source_allowed(_IP, any) -> true;
source_allowed({127, _, _, _}, private) -> true;
source_allowed({10, _, _, _}, private) -> true;
source_allowed({172, B, _, _}, private) when B >= 16, B =< 31 -> true;
source_allowed({192, 168, _, _}, private) -> true;
source_allowed({169, 254, _, _}, private) -> true;
source_allowed({0, 0, 0, 0, 0, 0, 0, 1}, private) -> true;
source_allowed({0, 0, 0, 0, 0, 16#ffff, X, Y}, private) ->
  source_allowed({X bsr 8, X band 16#ff, Y bsr 8, Y band 16#ff}, private);
source_allowed({W, _, _, _, _, _, _, _}, private) when W band 16#fe00 =:= 16#fc00 -> true; % ULA
source_allowed({W, _, _, _, _, _, _, _}, private) when W band 16#ffc0 =:= 16#fe80 -> true; % link-local
source_allowed(_IP, private) -> false.

%% @doc The reply datagram for Nonce: host_info/0 plus the protocol fields,
%% shortened (entities first, then ips, then the session name) to at most
%% ?MAX_RESPONSE_BYTES.
-spec response(binary(), map()) -> binary().
response(Nonce, Info) ->
  fit(Info#{<<"nerlnet">> => ?PROTOCOL_VERSION, <<"nonce">> => Nonce}).

%% @doc What a device tells about itself (UDP reply and GET /status).
%% Never fails: every field has a fallback.
-spec host_info() -> map().
host_info() ->
  {Version, Release} = release_info(),
  Status = safe(fun nerlnetInitiator:status/0, #{state => down}),
  Deployment = safe(fun nerlnetInitiator:deployment_info/0, #{}),
  Base = #{<<"version">> => Version,
           <<"release">> => Release,
           <<"hostname">> => hostname(),
           <<"ips">> => local_ips(),
           <<"device_ip">> => device_ip_value(),
           <<"http_port">> => safe(fun nerlnetInitiator:http_port/0, ?NERLNET_INIT_PORT),
           <<"state">> => atom_to_binary(maps:get(state, Status, down)),
           <<"session">> => safe(fun nerlnetInitiator:session_summary/0, #{<<"state">> => <<"no_session">>}),
           <<"backends">> => backends(),
           <<"os">> => os_name(),
           <<"arch">> => arch(),
           <<"otp">> => list_to_binary(erlang:system_info(otp_release)),
           <<"uptime_s">> => element(1, erlang:statistics(wall_clock)) div 1000},
  maps:merge(Base, Deployment).

%% @doc {Version, ReleaseName} from VERSION / RELEASE_NAME of the checkout
%% (nerl_paths:home/0), read once; the application version and "unknown"
%% when a file is missing or does not hold a plain token.
-spec release_info() -> {binary(), binary()}.
release_info() ->
  case persistent_term:get(?RELEASE_KEY, undefined) of
    undefined ->
      Info = read_release_info(),
      persistent_term:put(?RELEASE_KEY, Info),
      Info;
    Info -> Info
  end.

%%% ------------------------------------------------------------------
%%% gen_server callbacks
%%% ------------------------------------------------------------------
init(Opts) ->
  #{enabled := Enabled, port := Port, allow := Allow, rate_per_s := Rate} = options(Opts),
  case Enabled of
    false ->
      ?LOG_NOTICE("LAN discovery responder disabled (~s=off)", [?ENV_ENABLED]),
      ignore;
    true ->
      case gen_udp:open(Port, [binary, inet, {active, ?ACTIVE_N}]) of
        {ok, Socket4} ->
          {ok, Bound} = inet:port(Socket4),
          Sockets = [Socket4 | open_ipv6(Port)],
          ?LOG_INFO("LAN discovery responder on UDP port ~p (sources: ~p)", [Bound, Allow]),
          {ok, #state{sockets = Sockets, port = Bound, allow = Allow, rate_per_s = Rate}};
        {error, Reason} ->
          ?LOG_WARNING("LAN discovery responder not started: UDP port ~p: ~p "
                       "(set ~s to another port or ~s=off)", [Port, Reason, ?ENV_PORT, ?ENV_ENABLED]),
          ignore
      end
  end.

handle_call(port, _From, State = #state{port = Port}) ->
  {reply, Port, State};
handle_call(stats, _From, State = #state{stats = Stats}) ->
  {reply, Stats, State};
handle_call(_Request, _From, State) ->
  {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
  {noreply, State}.

handle_info({udp, Socket, IP, InPort, Packet}, State0) ->
  State1 = count(received, State0),
  State = case handle_datagram(IP, Packet, State1) of
            {reply, Reply, S} ->
              _ = gen_udp:send(Socket, IP, InPort, Reply),
              count(replied, S);
            {drop, Why, S} ->
              count(Why, S)
          end,
  {noreply, State};
handle_info({udp_passive, Socket}, State) ->
  ok = inet:setopts(Socket, [{active, ?ACTIVE_N}]),
  {noreply, State};
handle_info(_Msg, State) ->
  {noreply, State}.

terminate(_Reason, #state{sockets = Sockets}) ->
  lists:foreach(fun gen_udp:close/1, Sockets).

%%% ------------------------------------------------------------------
%%% Internal
%%% ------------------------------------------------------------------
handle_datagram(IP, Packet, State = #state{allow = Allow}) ->
  case source_allowed(IP, Allow) of
    false -> {drop, source, State};
    true ->
      case parse_request(Packet) of
        {error, _} -> {drop, malformed, State};
        {ok, Nonce} ->
          case rate_check(IP, State) of
            {false, S} -> {drop, rate, S};
            {true, S} -> {reply, response(Nonce, host_info()), S}
          end
      end
  end.

%% fixed one second windows, per source and global
rate_check(IP, State = #state{rates = Rates0, global = {GSec, GCount}, rate_per_s = Limit}) ->
  Now = erlang:monotonic_time(second),
  Global = case GSec of
             Now -> {Now, GCount + 1};
             _ -> {Now, 1}
           end,
  Rates = case map_size(Rates0) > ?RATE_TABLE_PRUNE_SIZE of
            true -> maps:filter(fun(_, {Sec, _}) -> Sec =:= Now end, Rates0);
            false -> Rates0
          end,
  Entry = case maps:find(IP, Rates) of
            {ok, {Now, Count}} -> {Now, Count + 1};
            _ -> {Now, 1}
          end,
  NewState = State#state{rates = Rates#{IP => Entry}, global = Global},
  Allowed = element(2, Entry) =< Limit andalso element(2, Global) =< ?GLOBAL_RATE_PER_S,
  {Allowed, NewState}.

count(Key, State = #state{stats = Stats}) ->
  State#state{stats = maps:update_with(Key, fun(V) -> V + 1 end, 1, Stats)}.

%% best effort: a host without IPv6 (or a test on port 0) answers on IPv4 only
open_ipv6(0) -> [];
open_ipv6(Port) ->
  case gen_udp:open(Port, [binary, inet6, {ipv6_v6only, true}, {active, ?ACTIVE_N}]) of
    {ok, Socket6} -> [Socket6];
    {error, Reason} ->
      ?LOG_DEBUG("LAN discovery: no IPv6 socket on port ~p: ~p", [Port, Reason]),
      []
  end.

fit(Map) ->
  Json = jsx:encode(Map),
  case byte_size(Json) =< ?MAX_RESPONSE_BYTES of
    true -> Json;
    false -> fit(shorten(Map))
  end.

%% one shortening step; terminates: every step removes something
shorten(Map = #{<<"entities">> := Entities}) when length(Entities) > 0 ->
  Map#{<<"entities">> => lists:sublist(Entities, length(Entities) div 2), <<"entities_truncated">> => true};
shorten(Map = #{<<"ips">> := IPs}) when length(IPs) > 1 ->
  Map#{<<"ips">> => lists:sublist(IPs, length(IPs) div 2)};
shorten(Map = #{<<"session">> := Session}) when map_size(Session) > 2 ->
  Map#{<<"session">> => maps:with([<<"id">>, <<"state">>], Session)};
shorten(Map) ->
  maps:with([<<"nerlnet">>, <<"nonce">>, <<"version">>, <<"release">>, <<"http_port">>, <<"state">>], Map).

strip_newline(Bin) ->
  case Bin of
    <<Line:(byte_size(Bin) - 2)/binary, "\r\n">> -> Line;
    <<Line:(byte_size(Bin) - 1)/binary, "\n">> -> Line;
    _ -> Bin
  end.

is_hex(C) -> (C >= $0 andalso C =< $9) orelse (C >= $a andalso C =< $f) orelse (C >= $A andalso C =< $F).

env_enabled() ->
  case os:getenv(?ENV_ENABLED) of
    false -> true;
    Value -> not lists:member(string:lowercase(string:trim(Value)), ["off", "0", "false", "no", "disabled"])
  end.

env_port() ->
  case os:getenv(?ENV_PORT) of
    false -> ?DEFAULT_PORT;
    Value ->
      case string:to_integer(string:trim(Value)) of
        {Port, ""} when Port >= 0, Port =< 65535 -> Port;
        _ ->
          ?LOG_WARNING("Ignoring ~s=~p (expected a port number): using ~p", [?ENV_PORT, Value, ?DEFAULT_PORT]),
          ?DEFAULT_PORT
      end
  end.

env_allow() ->
  case os:getenv(?ENV_ALLOW) of
    false -> private;
    Value ->
      case string:lowercase(string:trim(Value)) of
        "any" -> any;
        _ -> private
      end
  end.

read_release_info() ->
  case catch nerl_paths:home() of
    {ok, Home} ->
      {token_file(filename:join(Home, "VERSION"), list_to_binary(?NERLNET_APP_VERSION)),
       token_file(filename:join(Home, "RELEASE_NAME"), ?FALLBACK_RELEASE)};
    _ -> {list_to_binary(?NERLNET_APP_VERSION), ?FALLBACK_RELEASE}
  end.

%% first line of File when it is a plain token ([A-Za-z0-9._+-], up to 32 chars)
token_file(File, Fallback) ->
  case file:read_file(File) of
    {ok, Bin} ->
      [First | _] = binary:split(Bin, <<"\n">>),
      Token = string:trim(First),
      case byte_size(Token) >= 1 andalso byte_size(Token) =< 32 andalso
           lists:all(fun token_char/1, binary_to_list(Token)) of
        true -> Token;
        false -> Fallback
      end;
    {error, _} -> Fallback
  end.

token_char(C) -> (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
                 (C >= $0 andalso C =< $9) orelse lists:member(C, "._+-").

hostname() ->
  case inet:gethostname() of
    {ok, Name} -> list_to_binary(lists:sublist([C || C <- Name, token_char(C)], ?MAX_TEXT_CHARS));
    _ -> <<"unknown">>
  end.

%% IPv4 addresses of the interfaces that are up (loopback only when there is no other)
local_ips() ->
  case inet:getifaddrs() of
    {ok, IfAddrs} ->
      All = lists:usort([IP || {_Name, Props} <- IfAddrs,
                               lists:member(up, proplists:get_value(flags, Props, [])),
                               {addr, IP = {_, _, _, _}} <- Props]),
      Chosen = case [IP || IP <- All, element(1, IP) =/= 127] of
                 [] -> All;
                 External -> External
               end,
      [list_to_binary(inet:ntoa(IP)) || IP <- lists:sublist(Chosen, ?MAX_IPS)];
    _ -> []
  end.

device_ip_value() ->
  case safe(fun nerlnetInitiator:device_ip/0, undefined) of
    IP when is_list(IP) -> list_to_binary(IP);
    IP when is_binary(IP) -> IP;
    _ -> null
  end.

%% worker infrastructures whose NIF module is loaded (a NIF that failed to
%% load leaves its module unloaded: nerlnetApp_app:load_worker_nifs/0)
backends() ->
  [Name || {Name, Module} <- [{<<"torch">>, nerlTorchNIF}, {<<"onnx">>, nerlOnnxNIF}],
           code:is_loaded(Module) =/= false].

os_name() ->
  {_Family, Name} = os:type(),
  atom_to_binary(Name).

arch() ->
  [Arch | _] = string:split(erlang:system_info(system_architecture), "-"),
  list_to_binary(Arch).

safe(Fun, Default) ->
  try Fun()
  catch _:_ -> Default
  end.
