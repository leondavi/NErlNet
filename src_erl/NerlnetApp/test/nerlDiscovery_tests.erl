%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc LAN discovery responder (nerlDiscovery, docs/Discovery.md):
%%% request grammar, source filter, reply fields and size, rate limit,
%%% NERLNET_DISCOVERY=off, NERLNET_DISCOVERY_PORT and the absence of paths,
%%% user names and environment values in the reply. The responder runs on
%%% a free port of 127.0.0.1 (no initiator: state "down").
%%% @end
%%%-------------------------------------------------------------------
-module(nerlDiscovery_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(KEYS, [<<"nerlnet">>, <<"nonce">>, <<"version">>, <<"release">>, <<"hostname">>, <<"ips">>,
               <<"device_ip">>, <<"http_port">>, <<"state">>, <<"session">>, <<"backends">>, <<"os">>,
               <<"arch">>, <<"otp">>, <<"uptime_s">>, <<"device">>, <<"entities">>, <<"entities_truncated">>]).

%%% ------------------------------------------------------------------
%%% Pure functions
%%% ------------------------------------------------------------------
parse_request_test_() ->
  [?_assertEqual({ok, <<"abc123">>}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 abc123">>)),
   ?_assertEqual({ok, <<"ABCDEF0123456789abcdef0123456789">>},
                 nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 ABCDEF0123456789abcdef0123456789">>)),
   ?_assertEqual({ok, <<"ff">>}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 ff\n">>)),
   ?_assertEqual({ok, <<"ff">>}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 ff\r\n">>)),
   ?_assertEqual({error, malformed}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 ">>)),
   ?_assertEqual({error, malformed}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 xyz">>)),
   ?_assertEqual({error, malformed}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 2 ab">>)),
   ?_assertEqual({error, malformed}, nerlDiscovery:parse_request(<<"nerlnet-discover 1 ab">>)),
   ?_assertEqual({error, malformed}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 ab cd">>)),
   ?_assertEqual({error, malformed}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 ", (binary:copy(<<"a">>, 33))/binary>>)),
   ?_assertEqual({error, malformed}, nerlDiscovery:parse_request(<<>>)),
   ?_assertEqual({error, oversized}, nerlDiscovery:parse_request(<<"NERLNET-DISCOVER 1 ab", (binary:copy(<<" ">>, 120))/binary>>))].

source_allowed_test_() ->
  Private = [{127, 0, 0, 1}, {10, 1, 2, 3}, {172, 16, 0, 1}, {172, 31, 255, 254}, {192, 168, 1, 7},
             {169, 254, 3, 4}, {0, 0, 0, 0, 0, 0, 0, 1}, {16#fd12, 0, 0, 0, 0, 0, 0, 1},
             {16#fe80, 0, 0, 0, 0, 0, 0, 5}, {0, 0, 0, 0, 0, 16#ffff, 16#c0a8, 16#0101}],
  Public = [{8, 8, 8, 8}, {172, 32, 0, 1}, {172, 15, 0, 1}, {192, 169, 1, 1}, {100, 64, 0, 1},
            {16#2001, 16#db8, 0, 0, 0, 0, 0, 1}, {0, 0, 0, 0, 0, 16#ffff, 16#0808, 16#0808}],
  [?_assert(nerlDiscovery:source_allowed(IP, private)) || IP <- Private] ++
  [?_assertNot(nerlDiscovery:source_allowed(IP, private)) || IP <- Public] ++
  [?_assert(nerlDiscovery:source_allowed(IP, any)) || IP <- Public].

options_test() ->
  with_env([{"NERLNET_DISCOVERY", false}, {"NERLNET_DISCOVERY_PORT", false}, {"NERLNET_DISCOVERY_ALLOW", false}],
    fun() ->
        ?assertMatch(#{enabled := true, port := 8484, allow := private, rate_per_s := 5}, nerlDiscovery:options(#{})),
        os:putenv("NERLNET_DISCOVERY", "OFF"),
        os:putenv("NERLNET_DISCOVERY_PORT", "9999"),
        os:putenv("NERLNET_DISCOVERY_ALLOW", "any"),
        ?assertMatch(#{enabled := false, port := 9999, allow := any}, nerlDiscovery:options(#{})),
        ?assertMatch(#{enabled := true, port := 1}, nerlDiscovery:options(#{enabled => true, port => 1})),
        os:putenv("NERLNET_DISCOVERY_PORT", "not-a-port"),
        ?assertMatch(#{port := 8484}, nerlDiscovery:options(#{}))
    end).

response_fields_test() ->
  Reply = nerlDiscovery:response(<<"00ff">>, nerlDiscovery:host_info()),
  ?assert(byte_size(Reply) =< 1200),
  Map = jsx:decode(Reply, [return_maps]),
  ?assertMatch(#{<<"nerlnet">> := 1, <<"nonce">> := <<"00ff">>, <<"version">> := <<"1.7.5">>,
                 <<"http_port">> := 8484, <<"state">> := <<"down">>,
                 <<"session">> := #{<<"state">> := <<"no_session">>}}, Map),
  Expected = case nerl_paths:home() of
               {ok, Home} ->
                 {ok, Release} = file:read_file(filename:join(Home, "RELEASE_NAME")),
                 string:trim(Release);
               {error, _} -> <<"unknown">> % a build outside the checkout without NERLNET_HOME
             end,
  ?assertEqual(Expected, maps:get(<<"release">>, Map)),
  ?assert(is_list(maps:get(<<"ips">>, Map))),
  ?assert(is_list(maps:get(<<"backends">>, Map))),
  ?assert(is_integer(maps:get(<<"uptime_s">>, Map))),
  lists:foreach(fun(K) -> ?assert(lists:member(K, ?KEYS)) end, maps:keys(Map)).

response_is_shortened_test() ->
  Info = (nerlDiscovery:host_info())#{<<"device">> => <<"d1">>,
                                      <<"entities">> => [iolist_to_binary(["worker_entity_", integer_to_list(N)]) || N <- lists:seq(1, 200)]},
  Reply = nerlDiscovery:response(<<"aa">>, Info),
  ?assert(byte_size(Reply) =< 1200),
  Map = jsx:decode(Reply, [return_maps]),
  ?assertMatch(#{<<"nonce">> := <<"aa">>, <<"entities_truncated">> := true, <<"device">> := <<"d1">>}, Map),
  ?assert(length(maps:get(<<"entities">>, Map)) < 200).

%% nothing of the environment, no path, no user name
no_secrets_test() ->
  Reply = nerlDiscovery:response(<<"01">>, nerlDiscovery:host_info()),
  Map = jsx:decode(Reply, [return_maps]),
  Values = values(maps:remove(<<"hostname">>, Map)),
  ?assertNot(lists:any(fun(V) -> binary:match(V, <<"/">>) =/= nomatch end, Values)),
  Home = list_to_binary(os:getenv("HOME", "/nonexistent-home")),
  ?assertEqual(nomatch, binary:match(Reply, Home)),
  case os:getenv("USER") of
    User when is_list(User), length(User) >= 3 ->
      ?assertNot(lists:member(list_to_binary(User), Values));
    _ -> ok
  end,
  ?assertEqual(nomatch, binary:match(Reply, <<"NERLNET_">>)).

%%% ------------------------------------------------------------------
%%% Responder
%%% ------------------------------------------------------------------
responder_test_() ->
  {foreach,
   fun() -> ok end,
   fun(_) -> stop_responder() end,
   [{"well-formed request gets the reply with its nonce", fun reply_with_nonce/0},
    {"malformed and oversized datagrams are ignored", fun ignored_datagrams/0},
    {"non-private sources are ignored", fun non_private_source/0},
    {"replies are rate limited per source", fun rate_limited/0},
    {"NERLNET_DISCOVERY=off disables the responder", fun disabled_by_env/0},
    {"NERLNET_DISCOVERY_PORT selects the port", fun port_from_env/0},
    {"a busy port does not fail the start", fun busy_port/0}]}.

reply_with_nonce() ->
  Port = start_responder(#{port => 0, enabled => true}),
  {ok, Sock} = gen_udp:open(0, [binary, {active, false}]),
  try
    ok = gen_udp:send(Sock, {127, 0, 0, 1}, Port, <<"NERLNET-DISCOVER 1 c0ffee">>),
    {ok, {{127, 0, 0, 1}, Port, Reply}} = gen_udp:recv(Sock, 0, 2000),
    ?assert(byte_size(Reply) =< 1200),
    ?assertMatch(#{<<"nerlnet">> := 1, <<"nonce">> := <<"c0ffee">>, <<"hostname">> := _, <<"os">> := _},
                 jsx:decode(Reply, [return_maps])),
    ?assertMatch(#{received := 1, replied := 1}, nerlDiscovery:stats())
  after gen_udp:close(Sock)
  end.

ignored_datagrams() ->
  Port = start_responder(#{port => 0, enabled => true}),
  {ok, Sock} = gen_udp:open(0, [binary, {active, false}]),
  try
    lists:foreach(fun(D) -> ok = gen_udp:send(Sock, {127, 0, 0, 1}, Port, D) end,
                  [<<"hello">>, <<"NERLNET-DISCOVER 1 nothex">>, <<"NERLNET-DISCOVER 1 ab", (binary:copy(<<"0">>, 200))/binary>>,
                   <<0, 1, 2, 3>>]),
    ?assertEqual({error, timeout}, gen_udp:recv(Sock, 0, 300)),
    ?assertMatch(#{received := 4, malformed := 4, replied := 0}, nerlDiscovery:stats()),
    %% still answering afterwards
    ok = gen_udp:send(Sock, {127, 0, 0, 1}, Port, <<"NERLNET-DISCOVER 1 01">>),
    ?assertMatch({ok, _}, gen_udp:recv(Sock, 0, 2000))
  after gen_udp:close(Sock)
  end.

%% a datagram of a public source (delivered to the responder as the socket would)
non_private_source() ->
  _Port = start_responder(#{port => 0, enabled => true}),
  {ok, Sock} = gen_udp:open(0, [binary, {active, false}]),
  try
    whereis(nerlDiscovery) ! {udp, Sock, {8, 8, 8, 8}, 9, <<"NERLNET-DISCOVER 1 ab">>},
    ?assertMatch(#{received := 1, source := 1, replied := 0}, nerlDiscovery:stats())
  after gen_udp:close(Sock)
  end.

rate_limited() ->
  Port = start_responder(#{port => 0, enabled => true, rate_per_s => 3}),
  {ok, Sock} = gen_udp:open(0, [binary, {active, false}]),
  try
    [ok = gen_udp:send(Sock, {127, 0, 0, 1}, Port, <<"NERLNET-DISCOVER 1 0a">>) || _ <- lists:seq(1, 20)],
    Replies = count_replies(Sock, 0),
    %% fixed one second windows: a burst that crosses a second boundary gets two windows
    ?assert(Replies >= 3 andalso Replies =< 6),
    #{rate := Limited, replied := Replied} = nerlDiscovery:stats(),
    ?assertEqual(20, Limited + Replied)
  after gen_udp:close(Sock)
  end.

disabled_by_env() ->
  with_env([{"NERLNET_DISCOVERY", "off"}],
    fun() ->
        ?assertEqual(ignore, nerlDiscovery:start_link(#{})),
        ?assertEqual(undefined, whereis(nerlDiscovery)),
        ?assertEqual(undefined, nerlDiscovery:port())
    end).

port_from_env() ->
  Free = free_udp_port(),
  with_env([{"NERLNET_DISCOVERY_PORT", integer_to_list(Free)}, {"NERLNET_DISCOVERY", false}],
    fun() ->
        {ok, Pid} = nerlDiscovery:start_link(#{}),
        unlink(Pid),
        ?assertEqual(Free, nerlDiscovery:port())
    end).

busy_port() ->
  {ok, Busy} = gen_udp:open(0, [inet]),
  {ok, Port} = inet:port(Busy),
  try
    ?assertEqual(ignore, nerlDiscovery:start_link(#{port => Port, enabled => true}))
  after gen_udp:close(Busy)
  end.

%%% ------------------------------------------------------------------
%%% Helpers
%%% ------------------------------------------------------------------
start_responder(Opts) ->
  stop_responder(),
  {ok, Pid} = nerlDiscovery:start_link(Opts),
  unlink(Pid),
  nerlDiscovery:port().

stop_responder() ->
  case whereis(nerlDiscovery) of
    undefined -> ok;
    Pid ->
      Ref = monitor(process, Pid),
      exit(Pid, shutdown),
      receive {'DOWN', Ref, process, Pid, _} -> ok after 5000 -> ok end
  end.

count_replies(Sock, N) ->
  case gen_udp:recv(Sock, 0, 300) of
    {ok, _} -> count_replies(Sock, N + 1);
    {error, timeout} -> N
  end.

free_udp_port() ->
  {ok, S} = gen_udp:open(0, [inet]),
  {ok, P} = inet:port(S),
  gen_udp:close(S),
  P.

%% runs Fun with the variables set (false = unset) and restores them
with_env(Vars, Fun) ->
  Saved = [{Name, os:getenv(Name)} || {Name, _} <- Vars],
  lists:foreach(fun set_env/1, Vars),
  try Fun()
  after lists:foreach(fun set_env/1, Saved)
  end.

set_env({Name, false}) -> os:unsetenv(Name);
set_env({Name, Value}) -> os:putenv(Name, Value).

values(Map) when is_map(Map) -> lists:append([values(V) || V <- maps:values(Map)]);
values(List) when is_list(List) -> lists:append([values(V) || V <- List]);
values(Bin) when is_binary(Bin) -> [Bin];
values(_) -> [].
