%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc The native models of a torn down deployment are released: workers are
%%% killed with their client (no terminate), so their models would stay in the
%%% registry of the backend NIF and every further experiment on the device
%%% would add its models to them. This module is the backend here: the
%%% get_active_models_ids_list/0 and remove_nerlworker_nif/1 of a worker NIF.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlnetInitiatorModels_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-export([get_active_models_ids_list/0, remove_nerlworker_nif/1]).

get_active_models_ids_list() -> persistent_term:get({?MODULE, models}).

remove_nerlworker_nif(Id) ->
  persistent_term:put({?MODULE, models}, get_active_models_ids_list() -- [Id]),
  ok.

release_native_models_test() ->
  persistent_term:put({?MODULE, models}, [11, 12, 13]),
  try
    ok = nerlnetInitiator:release_native_models([?MODULE, nerlnetInitiatorModelsNotLoaded]),
    ?assertEqual([], get_active_models_ids_list())
  after
    persistent_term:erase({?MODULE, models})
  end.
