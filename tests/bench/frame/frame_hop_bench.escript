#!/usr/bin/env escript
%% -*- erlang -*-
%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Single-hop microbenchmark of a Nerlnet link sender.
%%%
%%% One BEAM: a sender process -> nerlTransport link sender -> one cowboy
%%% sink (nerlFrameHandler for the frame wire, a plain handler for legacy).
%%% Isolates the per-hop cost of the transport from the router.
%%%
%%%   frame_hop_bench.escript --rebar-base DIR [--wire frame|legacy]
%%%       [--size BYTES] [--count N] [--chunk BYTES] [--pipelining N]
%%%       [--window N]
%%% Prints msgs/s and MB/s.
%%% @end
%%%-------------------------------------------------------------------
-mode(compile).
-export([init/2, dispatch/3]).

main(Args) ->
  Opts = parse(Args, #{wire => frame, size => 4194304, count => 200, chunk => 1048576,
                       pipelining => 1, window => 8, base => os:getenv("REBAR_BASE_DIR", "")}),
  [code:add_patha(D) || D <- filelib:wildcard(maps:get(base, Opts) ++ "/default/lib/*/ebin")],
  erlang:system_flag(schedulers_online, 4),
  {ok, _} = application:ensure_all_started(cowboy),
  {ok, _} = application:ensure_all_started(inets),
  logger:set_primary_config(level, warning),
  ets:new(nerlnet_data, [named_table, public, set]),
  {ok, S} = nerlSettings:parse(#{<<"batchSize">> => 1, <<"frequency">> => 1,
                                 <<"transport">> => #{<<"wire">> => atom_to_binary(maps:get(wire, Opts)),
                                                      <<"maxChunkBytes">> => maps:get(chunk, Opts),
                                                      <<"pipelining">> => maps:get(pipelining, Opts)}}),
  nerlSettings:store(S),
  ok = nerlTransport:configure(#{}),
  Self = self(),
  Routes = [{"/nerlFrame", nerlFrameHandler, #{entity => sink, actions => #{}, default => {?MODULE, Self}}},
            {"/:action", ?MODULE, Self}],
  {ok, _} = cowboy:start_clear(hop_sink, [{port, 0}], #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}),
  Port = ranch:get_port(hop_sink),
  G = digraph:new(),
  digraph:add_vertex(G, src, {"127.0.0.1", 1, d}),
  digraph:add_vertex(G, sink, {"127.0.0.1", Port, d}),
  digraph:add_edge(G, src, sink),
  ok = nerlTransport:register_entity(src, #{graph => G}),
  Payload = binary:copy(<<7>>, maps:get(size, Opts)),
  N = maps:get(count, Opts),
  run(Payload, 20, maps:get(window, Opts)), % warm up
  T0 = erlang:monotonic_time(microsecond),
  run(Payload, N, maps:get(window, Opts)),
  Us = erlang:monotonic_time(microsecond) - T0,
  io:format("wire=~p size=~p chunk=~p pipelining=~p: ~.1f msgs/s ~.1f MB/s~n",
            [maps:get(wire, Opts), maps:get(size, Opts), maps:get(chunk, Opts), maps:get(pipelining, Opts),
             N * 1.0e6 / Us, N * byte_size(Payload) * 1.0e6 / Us / 1048576]).

run(Payload, N, Window) -> run(Payload, N, Window, 0, 0).
run(_Payload, N, _Window, N, N) -> ok;
run(Payload, N, Window, Sent, Got) when Sent < N, Sent - Got < Window ->
  ok = nerlTransport:send(src, [sink], "batch", {hop, Payload}),
  run(Payload, N, Window, Sent + 1, Got);
run(Payload, N, Window, Sent, Got) ->
  receive got -> run(Payload, N, Window, Sent, Got + 1) end.

init(Req0, Pid) ->
  {Req1, Body} = nerl_tools:read_full_body(Req0),
  dispatch(batch, Body, Pid),
  {ok, cowboy_req:reply(200, #{}, <<>>, Req1), Pid}.

dispatch(_Action, Body, Pid) ->
  {hop, _} = binary_to_term(Body),
  Pid ! got,
  ok.

parse([], O) -> O;
parse(["--rebar-base", B | R], O) -> parse(R, O#{base => B});
parse(["--wire", W | R], O) -> parse(R, O#{wire => list_to_atom(W)});
parse([K, V | R], O) when K =:= "--size"; K =:= "--count"; K =:= "--chunk"; K =:= "--pipelining"; K =:= "--window" ->
  parse(R, O#{list_to_atom(tl(tl(K))) => list_to_integer(V)}).
