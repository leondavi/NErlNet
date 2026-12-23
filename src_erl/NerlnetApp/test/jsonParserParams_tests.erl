%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc train_params / DC string fields: JSON arrays keep their JSON text,
%%% strings stay strings (jsonParser:normalize_param_value/1).
%%% @end
%%%-------------------------------------------------------------------
-module(jsonParserParams_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

decoded(Json) -> jsx:decode(Json, []).

array_values_test_() ->
  [?_assertEqual("[100,10]", jsonParser:normalize_param_value(decoded(<<"[100,10]">>))),
   ?_assertEqual("[50,5]", jsonParser:normalize_param_value(decoded(<<"[50,5]">>))),
   ?_assertEqual("[[1,2],[3,4]]", jsonParser:normalize_param_value(decoded(<<"[[1,2],[3,4]]">>))),
   ?_assertEqual("[1.5,2]", jsonParser:normalize_param_value(decoded(<<"[1.5,2]">>))),
   ?_assertEqual("[]", jsonParser:normalize_param_value(decoded(<<"[]">>)))].

scalar_values_test_() ->
  [?_assertEqual("100x10", jsonParser:normalize_param_value(decoded(<<"\"100x10\"">>))),
   ?_assertEqual("[100,10]", jsonParser:normalize_param_value(decoded(<<"\"[100,10]\"">>))),
   ?_assertEqual("7", jsonParser:normalize_param_value(7)),
   ?_assertEqual("true", jsonParser:normalize_param_value(true))].
