%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of the numeric DC field helpers of jsonParser:
%%% JSON numbers and numeric strings are accepted (batchSize 50 or "50"),
%%% anything else is reported as a deploy error naming the field.
%%% @end
%%%-------------------------------------------------------------------
-module(jsonParser_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

%% the helpers log every invalid value; keep the test output quiet
quiet(Tests) ->
  {setup,
   fun() -> #{level := Level} = logger:get_primary_config(), logger:set_primary_config(level, none), Level end,
   fun(Level) -> logger:set_primary_config(level, Level) end,
   fun(_) -> Tests end}.

json_int_accepts_numbers_and_numeric_strings_test_() ->
  [?_assertEqual(50, jsonParser:json_int(<<"batchSize">>, 50)),
   ?_assertEqual(50, jsonParser:json_int(<<"batchSize">>, <<"50">>)),
   ?_assertEqual(50, jsonParser:json_int(<<"batchSize">>, <<" 50 ">>)),
   ?_assertEqual(50, jsonParser:json_int(<<"batchSize">>, "50")),
   ?_assertEqual(50, jsonParser:json_int(<<"batchSize">>, 50.0)),
   ?_assertEqual(0, jsonParser:json_int(<<"policy">>, <<"0">>)),
   ?_assertEqual(-1, jsonParser:json_int(<<"policy">>, -1))].

json_int_rejects_non_integers_test_() ->
  quiet(json_int_rejects_non_integers()).

json_int_rejects_non_integers() ->
  Invalid = fun(Value) ->
                try jsonParser:json_int(<<"port">>, Value) of
                  Result -> {unexpected, Result}
                catch throw:Thrown -> Thrown
                end
            end,
  [?_assertEqual({deploy_error, {invalid_dc_field, <<"port">>, V}}, Invalid(V))
   || V <- [<<"80a">>, <<>>, 8080.5, true, null, #{}]].

json_int_field_test_() ->
  Router = #{<<"name">> => <<"r1">>, <<"port">> => <<"8086">>, <<"policy">> => 0},
  [?_assertEqual(8086, jsonParser:json_int_field(Router, <<"port">>)),
   ?_assertEqual(0, jsonParser:json_int_field(Router, <<"policy">>)),
   ?_assertThrow({deploy_error, {missing_dc_field, <<"epochs">>, <<"r1">>}},
                 jsonParser:json_int_field(Router, <<"epochs">>))].

parse_settings_test_() ->
  quiet(parse_settings()).

parse_settings() ->
  AsStrings = jsonParser:parse_settings(#{<<"batchSize">> => <<"50">>, <<"frequency">> => <<"5">>}),
  AsNumbers = jsonParser:parse_settings(#{<<"batchSize">> => 50, <<"frequency">> => 5}),
  [?_assertEqual(50, maps:get(batchSize, AsStrings)),
   ?_assertEqual(5, maps:get(frequency, AsStrings)),
   ?_assertEqual(AsStrings, AsNumbers),
   ?_assertThrow({deploy_error, {invalid_nerlnet_settings, {batchSize, _}}},
                 jsonParser:parse_settings(#{<<"batchSize">> => <<"fifty">>, <<"frequency">> => 5})),
   ?_assertThrow({deploy_error, {invalid_nerlnet_settings, {frequency, _}}},
                 jsonParser:parse_settings(#{<<"batchSize">> => 50}))].
