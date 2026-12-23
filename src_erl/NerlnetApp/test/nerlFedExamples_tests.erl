%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Every distributed config shipped with the repository (inputJsonsFiles,
%%% examples) passes the collaboration validation (legacy and
%%% "collaborations"), and the collaborative learning examples define the
%%% paradigm they are named after.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlFedExamples_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

repo_root() -> filename:join(filename:dirname(?FILE), "../../..").

dc_files() ->
  Root = repo_root(),
  filelib:wildcard(filename:join(Root, "inputJsonsFiles/**/dc_*.json")) ++
    filelib:wildcard(filename:join(Root, "examples/**/dc_*.json")).

parse(File) ->
  {ok, Bin} = file:read_file(File),
  nerlFedConfig:from_dc(jsx:decode(Bin, [return_maps])).

all_dc_files_valid_test_() ->
  [{filename:basename(F), ?_assertMatch(L when is_list(L), parse(F))} || F <- dc_files()].

collaborative_examples_test_() ->
  Dir = filename:join(repo_root(), "inputJsonsFiles/DistributedConfig"),
  Expect = [{"dc_fl_fedavg_1d_3c_4s_5w.json", federated},
            {"dc_fl_hierarchical_1d_3c_4s_7w.json", hierarchical},
            {"dc_fl_gossip_ring_1d_2c_4s_4w.json", gossip},
            {"dc_fl_fusion_1d_2c_3s_4w.json", fusion}],
  [{File, ?_assertMatch([#{paradigm := Paradigm}], parse(filename:join(Dir, File)))} || {File, Paradigm} <- Expect].
