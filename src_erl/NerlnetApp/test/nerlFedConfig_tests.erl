%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlFedConfig (legacy lowering, collaborations schema,
%%% validation errors and role resolution).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedConfig_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%%% ------------------------------------------------------------------
%%% Fixtures
%%% ------------------------------------------------------------------

model(Type, Token, Args) ->
  #{<<"distributedSystemType">> => Type, <<"distributedSystemToken">> => Token,
    <<"distributedSystemArgs">> => Args, <<"infraType">> => <<"0">>}.

dc(Workers, Models) -> dc(Workers, Models, undefined).
dc(Workers, Models, Collabs) ->
  Base = #{<<"workers">> => [#{<<"name">> => W, <<"model_sha">> => S} || {W, S} <- Workers],
           <<"model_sha">> => Models},
  case Collabs of
    undefined -> Base;
    _ -> Base#{<<"collaborations">> => Collabs}
  end.

legacy_dc(ClientToken, ServerToken, Args) ->
  dc([{<<"w1">>, <<"c">>}, {<<"w2">>, <<"c">>}, {<<"ws">>, <<"s">>}],
     #{<<"c">> => model(<<"1">>, ClientToken, Args), <<"s">> => model(<<"2">>, ServerToken, Args)}).

plain_dc(Names) ->
  dc([{N, <<"m">>} || N <- Names], #{<<"m">> => model(<<"0">>, <<"none">>, <<"none">>)}).

fed_entry() ->
  #{<<"name">> => <<"fedA">>, <<"paradigm">> => <<"federated">>,
    <<"roles">> => #{<<"server">> => [<<"ws">>], <<"clients">> => [<<"w1">>, <<"w2">>]},
    <<"strategy">> => #{<<"name">> => <<"fedadam">>, <<"params">> => #{<<"server_lr">> => 0.05, <<"beta1">> => <<"0.8">>}},
    <<"round">> => #{<<"local_steps">> => 20, <<"weighting">> => <<"uniform">>, <<"on_wait">> => <<"continue">>},
    <<"participation">> => #{<<"fraction">> => 0.5, <<"min_clients">> => 1, <<"deadline_ms">> => 1000, <<"seed">> => 3},
    <<"privacy">> => #{<<"mode">> => <<"local">>, <<"clip_norm">> => 2, <<"noise_multiplier">> => 0.5},
    <<"compression">> => #{<<"uplink">> => <<"int8">>, <<"downlink">> => <<"float16">>, <<"delta">> => true}}.

err(Fun) ->
  try Fun(), no_error
  catch throw:{nerlfed_config_error, Msg} -> Msg
  end.

%%% ------------------------------------------------------------------
%%% Legacy
%%% ------------------------------------------------------------------

legacy_lowering_test() ->
  [C] = nerlFedConfig:from_dc(legacy_dc(<<"ab12x">>, <<"ab12x">>, <<"SyncMaxCount=150">>)),
  ?assertEqual("legacy_ab12x", maps:get(name, C)),
  ?assertEqual(federated, maps:get(paradigm, C)),
  ?assertEqual(#{server => ws, clients => [w1, w2]}, maps:get(roles, C)),
  ?assertEqual(150, maps:get(local_steps, maps:get(round, C))),
  ?assertEqual(num_samples, maps:get(weighting, maps:get(round, C))),
  ?assert(maps:get(legacy, C)).

legacy_none_args_and_long_token_test() ->
  %% "none" / "" args mean defaults; tokens of any length are accepted
  [C1] = nerlFedConfig:from_dc(legacy_dc(<<"token9chr">>, <<"token9chr">>, <<"none">>)),
  ?assertEqual(100, maps:get(local_steps, maps:get(round, C1))),
  [C2] = nerlFedConfig:from_dc(legacy_dc(<<"t">>, <<"t">>, <<"">>)),
  ?assertEqual("t", maps:get(token, C2)),
  ?assertEqual(#{}, nerlFedConfig:parse_legacy_args(<<"  NONE ">>)),
  ?assertEqual(#{"SyncMaxCount" => "5", "a" => "b"}, nerlFedConfig:parse_legacy_args("SyncMaxCount=5, a=b")).

legacy_token_mismatch_test() ->
  Msg = err(fun() -> nerlFedConfig:from_dc(legacy_dc(<<"9922u">>, <<"8249j">>, <<"SyncMaxCount=150">>)) end),
  ?assertNotEqual(no_error, Msg),
  ?assertNotEqual(nomatch, string:find(Msg, "check distributedSystemToken")).

legacy_weighted_types_test() ->
  DC = dc([{<<"w1">>, <<"c">>}, {<<"ws">>, <<"s">>}],
          #{<<"c">> => model(<<"3">>, <<"tok">>, <<"local_steps=7">>), <<"s">> => model(<<"4">>, <<"tok">>, <<>>)}),
  [C] = nerlFedConfig:from_dc(DC),
  ?assertEqual(num_samples, maps:get(weighting, maps:get(round, C))),   % label counts sum to the samples
  ?assertEqual(7, maps:get(local_steps, maps:get(round, C))),
  DCAE = dc([{<<"w1">>, <<"c">>}, {<<"ws">>, <<"s">>}],
            #{<<"c">> => model(<<"5">>, <<"tok">>, <<>>), <<"s">> => model(<<"6">>, <<"tok">>, <<>>)}),
  [CAE] = nerlFedConfig:from_dc(DCAE),
  ?assertMatch([_], maps:get(warnings, CAE)).

legacy_two_servers_test() ->
  DC = dc([{<<"w1">>, <<"c">>}, {<<"s1">>, <<"s">>}, {<<"s2">>, <<"s">>}],
          #{<<"c">> => model(<<"1">>, <<"t">>, <<>>), <<"s">> => model(<<"2">>, <<"t">>, <<>>)}),
  ?assertNotEqual(nomatch, string:find(err(fun() -> nerlFedConfig:from_dc(DC) end), "exactly one server")).

no_collaboration_test() ->
  ?assertEqual([], nerlFedConfig:from_dc(plain_dc([<<"w1">>, <<"w2">>]))).

%%% ------------------------------------------------------------------
%%% Collaborations schema
%%% ------------------------------------------------------------------

collaboration_full_schema_test() ->
  [C] = nerlFedConfig:from_dc((plain_dc([<<"w1">>, <<"w2">>, <<"ws">>]))#{<<"collaborations">> => [fed_entry()]}),
  ?assertEqual("fedA", maps:get(name, C)),
  ?assertEqual(nerlFedConfig:derive_token("fedA"), maps:get(token, C)),
  ?assertEqual(5, length(maps:get(token, C))),
  ?assertEqual(#{name => fedadam, params => #{server_lr => 0.05, beta1 => 0.8}}, maps:get(strategy, C)),
  ?assertMatch(#{local_steps := 20, weighting := uniform, on_wait := continue, final_sync := true, buffer_batches := 64},
               maps:get(round, C)),
  ?assertEqual(#{fraction => 0.5, min_clients => 1, deadline_ms => 1000, seed => 3, unselected => train}, maps:get(participation, C)),
  ?assertEqual(#{mode => local, clip_norm => 2.0, noise_multiplier => 0.5}, maps:get(privacy, C)),
  ?assertEqual(#{uplink => int8, downlink => float16, delta => true, ratio => 0.01, error_feedback => false}, maps:get(compression, C)),
  ?assertEqual(#{eval_model => global}, maps:get(evaluation, C)).

collaboration_defaults_test() ->
  Entry = #{<<"name">> => <<"x">>, <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => <<"w1,w2">>}},
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  ?assertEqual(federated, maps:get(paradigm, C)),
  ?assertEqual(#{name => fedavg, params => #{}}, maps:get(strategy, C)),
  ?assertMatch(#{local_steps := 50, weighting := num_samples, on_wait := buffer}, maps:get(round, C)),
  ?assertMatch(#{fraction := 1.0, min_clients := 1, deadline_ms := 30000}, maps:get(participation, C)),
  ?assertEqual(#{uplink => none, downlink => none, delta => false, ratio => 0.01, error_feedback => false}, maps:get(compression, C)).

explicit_token_test() ->
  Entry = (fed_entry())#{<<"token">> => <<"myTok">>},
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  ?assertEqual("myTok", maps:get(token, C)).

validation_errors_test_() ->
  Workers = plain_dc([<<"w1">>, <<"w2">>, <<"ws">>]),
  Parse = fun(Entries) -> fun() -> nerlFedConfig:from_dc(Workers#{<<"collaborations">> => Entries}) end end,
  E = fed_entry(),
  [?_assertNotEqual(nomatch, string:find(err(Parse([E#{<<"paradigm">> => <<"star">>}])), "paradigm")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E#{<<"strategy">> => #{<<"name">> => <<"fedfoo">>}}])), "strategy.name")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E#{<<"roles">> => #{<<"server">> => [<<"ws">>], <<"clients">> => [<<"w9">>]}}])), "unknown worker")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E#{<<"roles">> => #{<<"server">> => [<<"ws">>], <<"clients">> => []}}])), "at least one client")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E#{<<"participation">> => #{<<"fraction">> => 1.5}}])), "fraction")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E#{<<"round">> => #{<<"local_steps">> => 0}}])), "local_steps")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E, E])), "duplicate")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E, E#{<<"name">> => <<"fedB">>}])), "more than one collaboration")),
   ?_assertNotEqual(nomatch, string:find(err(Parse([E#{<<"roles">> => #{<<"server">> => [<<"w1">>], <<"clients">> => [<<"w1">>, <<"w2">>]}}])), "more than one role"))].

legacy_conflict_test() ->
  DC = dc([{<<"w1">>, <<"c">>}, {<<"w2">>, <<"z">>}, {<<"ws">>, <<"z">>}],
          #{<<"c">> => model(<<"1">>, <<"t">>, <<>>), <<"z">> => model(<<"0">>, <<"none">>, <<>>)},
          [fed_entry()]),
  ?assertNotEqual(nomatch, string:find(err(fun() -> nerlFedConfig:from_dc(DC) end), "set it to 0")).

fedprox_warning_test() ->
  Entry = (fed_entry())#{<<"strategy">> => #{<<"name">> => <<"fedprox">>, <<"params">> => #{<<"mu">> => 0.1}}},
  OnnxModel = (model(<<"0">>, <<"none">>, <<>>))#{<<"infraType">> => <<"onnx">>},
  DC = dc([{<<"w1">>, <<"m">>}, {<<"w2">>, <<"m">>}, {<<"ws">>, <<"m">>}], #{<<"m">> => OnnxModel}, [Entry]),
  [C] = nerlFedConfig:from_dc(DC),
  ?assertMatch([_ | _], maps:get(warnings, C)),
  %% libtorch (and legacy definitions, which run on libtorch) apply mu: no warning
  [CT] = nerlFedConfig:from_dc((plain_dc([<<"w1">>, <<"w2">>, <<"ws">>]))#{<<"collaborations">> => [Entry]}),
  ?assertEqual([], maps:get(warnings, CT)).

%% the client workers of a fedprox collaboration get the train param fedprox_mu
%% (the torch bridge applies the proximal term); the server and other workers do not
fedprox_mu_train_param_test() ->
  Entry = (fed_entry())#{<<"strategy">> => #{<<"name">> => <<"fedprox">>, <<"params">> => #{<<"mu">> => 0.1}}},
  [C] = nerlFedConfig:from_dc((plain_dc([<<"w1">>, <<"w2">>, <<"ws">>, <<"wx">>]))#{<<"collaborations">> => [Entry]}),
  Owned = ets:info(nerlnet_data) =:= undefined,
  Owned andalso ets:new(nerlnet_data, [named_table, public, set]),
  Saved = ets:lookup(nerlnet_data, collaborations),
  ets:insert(nerlnet_data, {collaborations, [C]}),
  try
    Client = clientWorkersFunctions:add_collaboration_train_params(w1, #{"lr" => "0.1"}),
    ?assertEqual("0.1", maps:get("fedprox_mu", Client)),
    ?assertEqual("0.1", maps:get("lr", Client)),
    ?assert(maps:is_key("seed", Client)),
    ?assertNot(maps:is_key("fedprox_mu", clientWorkersFunctions:add_collaboration_train_params(ws, #{}))),
    ?assertEqual(#{}, clientWorkersFunctions:add_collaboration_train_params(wx, #{}))
  after
    case Owned of
      true -> ets:delete(nerlnet_data);
      false -> ets:delete(nerlnet_data, collaborations), ets:insert(nerlnet_data, Saved)
    end
  end.

%%% ------------------------------------------------------------------
%%% Roles and topologies
%%% ------------------------------------------------------------------

roles_federated_test() ->
  [C] = nerlFedConfig:parse_collaborations([fed_entry()], #{}),
  ?assertMatch({server, #{clients := [w1, w2]}, _}, nerlFedConfig:role_of(ws, [C])),
  ?assertMatch({client, #{server := ws}, _}, nerlFedConfig:role_of(w2, [C])),
  ?assertEqual(none, nerlFedConfig:role_of(w3, [C])).

roles_hierarchical_test() ->
  Entry = #{<<"name">> => <<"h">>, <<"paradigm">> => <<"hierarchical">>,
            <<"roles">> => #{<<"server">> => [<<"wg">>],
                             <<"aggregators">> => #{<<"aggA">> => [<<"w1">>, <<"w2">>], <<"aggB">> => [<<"w3">>]}}},
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  ?assertMatch({server, #{clients := [aggA, aggB]}, _}, nerlFedConfig:role_of(wg, [C])),
  ?assertMatch({aggregator, #{parent := wg, clients := [w1, w2]}, _}, nerlFedConfig:role_of(aggA, [C])),
  ?assertMatch({client, #{server := aggB}, _}, nerlFedConfig:role_of(w3, [C])).

roles_gossip_ring_test() ->
  Entry = #{<<"name">> => <<"g">>, <<"paradigm">> => <<"gossip">>,
            <<"roles">> => #{<<"peers">> => [<<"p1">>, <<"p2">>, <<"p3">>, <<"p4">>]},
            <<"topology">> => #{<<"graph">> => <<"ring">>, <<"mix_every_steps">> => 5}},
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  ?assertEqual([p2, p4], nerlFedConfig:neighbours(p1, C)),
  ?assertEqual([p1, p3], nerlFedConfig:neighbours(p2, C)),
  {peer, #{weights := W}, _} = nerlFedConfig:role_of(p1, [C]),
  ?assert(abs(lists:sum(maps:values(W)) - 1.0) < 1.0e-12),
  ?assert(abs(maps:get(p2, W) - 1 / 3) < 1.0e-12).

roles_gossip_topologies_test() ->
  Peers = [<<"a">>, <<"b">>, <<"c">>, <<"d">>, <<"e">>, <<"f">>],
  Mk = fun(Topo) ->
         [C] = nerlFedConfig:parse_collaborations([#{<<"name">> => <<"g">>, <<"paradigm">> => <<"gossip">>,
                                                     <<"roles">> => #{<<"peers">> => Peers}, <<"topology">> => Topo}], #{}),
         C
       end,
  ?assertEqual([b, c, d, e, f], nerlFedConfig:neighbours(a, Mk(#{<<"graph">> => <<"full">>}))),
  ?assertEqual([b, c, e, f], nerlFedConfig:neighbours(a, Mk(#{<<"graph">> => <<"k_regular">>, <<"degree">> => 4}))),
  CM = Mk(#{<<"graph">> => <<"connection_map">>,
            <<"connections">> => #{<<"a">> => [<<"b">>], <<"c">> => [<<"a">>], <<"d">> => [<<"e">>, <<"f">>], <<"b">> => [<<"e">>]}}),
  ?assertEqual([b, c], nerlFedConfig:neighbours(a, CM)),
  ?assertEqual([d], nerlFedConfig:neighbours(f, CM)),
  %% Metropolis weights are symmetric
  ?assertEqual(maps:get(b, nerlFedConfig:metropolis_weights(a, CM)), maps:get(a, nerlFedConfig:metropolis_weights(b, CM))).

roles_fusion_test() ->
  Entry = #{<<"name">> => <<"fu">>, <<"paradigm">> => <<"fusion">>,
            <<"roles">> => #{<<"members">> => [<<"m1">>, <<"m2">>], <<"fuser">> => [<<"f">>]},
            <<"strategy">> => #{<<"name">> => <<"majority">>}},
  [C] = nerlFedConfig:parse_collaborations([Entry], #{}),
  ?assertEqual(majority, maps:get(name, maps:get(strategy, C))),
  ?assertMatch({fuser, #{members := [m1, m2]}, _}, nerlFedConfig:role_of(f, [C])),
  ?assertMatch({member, #{fuser := f}, _}, nerlFedConfig:role_of(m1, [C])).

%%% ------------------------------------------------------------------
%%% Strategy and participation parameters (golden vectors shared with
%%% src_py/apiServer/collaboration_params.py)
%%% ------------------------------------------------------------------

params_golden_test() ->
  logger:set_primary_config(level, none),
  Root = filename:dirname(filename:dirname(filename:dirname(filename:dirname(filename:absname(?FILE))))),
  {ok, Bin} = file:read_file(filename:join(Root, "src_erl/NerlnetApp/test/data/collab/params_golden.json")),
  #{<<"cases">> := Cases} = jsx:decode(Bin, [return_maps]),
  ?assert(length(Cases) >= 20),
  [params_case(Case) || Case <- Cases],
  logger:set_primary_config(level, notice).

params_case(Case) ->
  Base = #{<<"name">> => <<"fedP">>,
           <<"roles">> => #{<<"server">> => <<"ws">>, <<"clients">> => [<<"w1">>, <<"w2">>]}},
  Entry = case Case of
            #{<<"strategy">> := S, <<"params">> := P} -> Base#{<<"strategy">> => #{<<"name">> => S, <<"params">> => P}};
            #{<<"participation">> := P} -> Base#{<<"participation">> => P}
          end,
  Parse = fun() -> nerlFedConfig:parse_collaborations([Entry], #{}) end,
  case maps:get(<<"error">>, Case) of
    null ->
      [C] = Parse(),
      Section = case maps:is_key(<<"strategy">>, Case) of
                  true -> maps:get(params, maps:get(strategy, C));
                  false -> maps:get(participation, C)
                end,
      [?assertEqual({Case, V}, {Case, maps:get(binary_to_atom(K), Section)})
       || {K, V} <- maps:to_list(maps:get(<<"normalized">>, Case))],
      [?assert(lists:member(binary_to_list(W), maps:get(warnings, C))) || W <- [maps:get(<<"warning">>, Case, <<>>)], W =/= <<>>];
    Message ->
      ?assertEqual({Case, "collaboration fedP: " ++ binary_to_list(Message)}, {Case, err(Parse)})
  end.
