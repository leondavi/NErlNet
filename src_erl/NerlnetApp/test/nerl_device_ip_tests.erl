%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Tests of the device IP resolution (nerl_tools:resolve_device_ip/4,
%%% device_ip/0, getNerlSubnets/0): NERLNET_DEVICE_IP, then the nerlnetApp
%%% env device_ip, then the subnets file; every IPv4 address of every
%%% interface is considered, non-loopback addresses first.
%%% @end
%%%-------------------------------------------------------------------
-module(nerl_device_ip_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% inet:getifaddrs/0 as on a Mac: loopback first, IPv6 before IPv4 on en0
ifaddrs() ->
  [{"lo0", [{flags, [up, loopback, running, multicast]},
            {addr, {0, 0, 0, 0, 0, 0, 0, 1}}, {netmask, {65535, 65535, 65535, 65535, 65535, 65535, 65535, 65535}},
            {addr, {127, 0, 0, 1}}, {netmask, {255, 0, 0, 0}}]},
   {"gif0", [{flags, [pointtopoint, multicast]}]},
   {"en0", [{flags, [up, broadcast, running, multicast]},
            {hwaddr, [1, 2, 3, 4, 5, 6]},
            {addr, {65152, 0, 0, 0, 4, 5, 6, 7}}, {netmask, {65535, 65535, 65535, 65535, 0, 0, 0, 0}},
            {addr, {192, 168, 1, 23}}, {netmask, {255, 255, 255, 0}}, {broadaddr, {192, 168, 1, 255}}]},
   {"en1", [{flags, [up, broadcast, running]}, {addr, {10, 0, 0, 5}}, {netmask, {255, 255, 0, 0}}]}].

resolve(Env, App, Subnets) ->
  nerl_tools:resolve_device_ip(Env, App, ifaddrs(), Subnets).

no_subnets() -> erlang:error(subnets_must_not_be_read).

env_beats_app_env_and_subnets_test() ->
  ?assertEqual({ok, "10.0.0.5", env}, resolve("10.0.0.5", {ok, "192.168.1.23"}, ["192.168."])),
  ?assertEqual({ok, "10.0.0.5", env}, resolve(" 10.0.0.5\n", undefined, fun no_subnets/0)),
  %% app env beats the subnets
  ?assertEqual({ok, "10.0.0.5", app_env}, resolve(false, {ok, "10.0.0.5"}, ["192.168."])),
  ?assertEqual({ok, "10.0.0.5", app_env}, resolve(false, "10.0.0.5", fun no_subnets/0)).

empty_env_ignored_test() ->
  ?assertEqual({ok, "192.168.1.23", app_env}, resolve("", {ok, "192.168.1.23"}, ["10."])),
  ?assertEqual({ok, "192.168.1.23", app_env}, resolve("   ", {ok, "192.168.1.23"}, ["10."])),
  ?assertEqual({ok, "10.0.0.5", subnets}, resolve("", {ok, ""}, ["10."])),
  ?assertEqual({ok, "10.0.0.5", subnets}, resolve(false, undefined, ["10."])).

loopback_override_test() ->
  ?assertEqual({ok, "127.0.0.1", env}, resolve("127.0.0.1", undefined, fun no_subnets/0)),
  %% 127.0.0.1 is always accepted, even on a host without a loopback interface listed
  ?assertEqual({ok, "127.0.0.1", env}, nerl_tools:resolve_device_ip("127.0.0.1", undefined, [], [])).

local_override_test() ->
  ?assertEqual({ok, "192.168.1.23", env}, resolve("192.168.1.23", undefined, fun no_subnets/0)),
  ?assertEqual({ok, "192.168.1.23", app_env}, resolve(false, {ok, <<"192.168.1.23">>}, fun no_subnets/0)).

not_local_override_test() ->
  ?assertEqual({error, {invalid_device_ip, "8.8.8.8", not_local}}, resolve("8.8.8.8", undefined, ["8."])),
  ?assertEqual({error, {invalid_device_ip, "127.0.0.2", not_local}}, resolve("127.0.0.2", undefined, [])),
  %% a bad override is an error, never a silent fallback to the next source
  ?assertEqual({error, {invalid_device_ip, "8.8.8.8", not_local}}, resolve(false, {ok, "8.8.8.8"}, ["192."])).

bad_format_override_test_() ->
  [?_assertEqual({error, {invalid_device_ip, V, bad_format}}, resolve(V, undefined, ["192."]))
   || V <- ["1.2.3", "abc", "::1", "999.1.1.1", "192.168.1.23:8484", "1.2.3.4.5"]].

ipv4_not_first_address_test() ->
  %% en0 lists its IPv6 address first: its IPv4 address is still found
  ?assertEqual({ok, "192.168.1.23", subnets}, resolve(false, undefined, ["192.168.1."])).

loopback_skipped_unless_listed_test() ->
  %% lo0 comes first, but non-loopback addresses are matched first
  ?assertEqual({ok, "10.0.0.5", subnets}, resolve(false, undefined, ["10.0.", "127.0.0."])),
  ?assertEqual({ok, "192.168.1.23", subnets}, resolve(false, undefined, ["1"])),
  %% only the loopback subnet listed: 127.0.0.1 (single machine)
  ?assertEqual({ok, "127.0.0.1", subnets}, resolve(false, undefined, ["127.0.0."])),
  %% not listed: never chosen
  ?assertEqual({error, no_device_ip_in_subnet}, resolve(false, undefined, ["172.16."])).

no_match_test() ->
  ?assertEqual({error, no_device_ip_in_subnet}, resolve(false, undefined, [])),
  ?assertEqual({error, no_device_ip_in_subnet}, resolve(false, undefined, fun() -> [] end)),
  ?assertEqual({error, no_device_ip_in_subnet}, nerl_tools:resolve_device_ip(false, undefined, [], ["192."])).

subnets_file_test_() ->
  {setup,
   fun() ->
       Dir = nerl_test_runtime:scratch_dir("nerlnet-eunit-subnets"),
       {Dir, os:getenv("NERLNET_SUBNETS_FILE")}
   end,
   fun({Dir, Previous}) ->
       case Previous of
         false -> os:unsetenv("NERLNET_SUBNETS_FILE");
         Value -> os:putenv("NERLNET_SUBNETS_FILE", Value)
       end,
       file:del_dir_r(Dir)
   end,
   fun({Dir, _}) ->
       [{"subnets are read from NERLNET_SUBNETS_FILE",
         fun() ->
             File = filename:join(Dir, "subnets.nerlconfig"),
             ok = file:write_file(File, <<"# subnets\n192.168.\n\n  10.0.  \n#172.16.\n127.0.0.\n">>),
             os:putenv("NERLNET_SUBNETS_FILE", File),
             ?assertEqual({ok, File}, nerl_tools:subnets_file()),
             ?assertEqual(["10.0.", "127.0.0.", "192.168."], nerl_tools:getNerlSubnets())
         end},
        {"a missing subnets file is no subnet, not a crash",
         fun() ->
             os:putenv("NERLNET_SUBNETS_FILE", filename:join(Dir, "missing.nerlconfig")),
             ?assertEqual([], nerl_tools:getNerlSubnets())
         end}]
   end}.

%% the impure wrapper reads NERLNET_DEVICE_IP
device_ip_env_test() ->
  Previous = os:getenv("NERLNET_DEVICE_IP"),
  try
    true = os:putenv("NERLNET_DEVICE_IP", "127.0.0.1"),
    ?assertEqual({ok, "127.0.0.1", env}, nerl_tools:device_ip()),
    true = os:putenv("NERLNET_DEVICE_IP", "8.8.8.8"),
    ?assertEqual({error, {invalid_device_ip, "8.8.8.8", not_local}}, nerl_tools:device_ip())
  after
    case Previous of
      false -> os:unsetenv("NERLNET_DEVICE_IP");
      Value -> os:putenv("NERLNET_DEVICE_IP", Value)
    end
  end.
