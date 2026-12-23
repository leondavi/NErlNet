%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Router failover: detours the frames of a link that is down to the
%%% loop-free alternates of its router (nerlRouting:alternate/3).
%%%
%%% A link sender whose link went down (failThreshold consecutive hard
%%% failures) on a router with "failover": "true" becomes a forwarding shim:
%%% it hands its frames back, in the order it received them, to detour/2.
%%% For every frame item, the destinations are regrouped by their alternate
%%% next hop; each group is queued on the link from the router to that
%%% alternate as a copy of the frame with the REROUTED flag (16#10), the same
%%% TTL and a re-encoded header (control/fl: force, data/bulk: nowait - a
%%% full alternate queue drops it). What is not detoured stays on the primary
%%% link (returned to the link sender):
%%%   * legacy items (frames only),
%%%   * frames already REROUTED (one detour per message: with loop-free
%%%     alternates this keeps forwarding loop free; the TTL is a backstop),
%%%   * destinations without an alternate,
%%%   * destinations with a static route at this router (never failed over).
%%% The chunks of one message may take both paths: the destination
%%% reassembles them whatever the path.
%%% Stats of the router: router.detours (messages queued on an alternate:
%%% whole frames and first chunks, one per alternate); the link sender counts
%%% link.<peer>.detoured.
%%% @end
%%%-------------------------------------------------------------------
-module(nerlDetour).
-author("David Leon").

-include("nerl_tools.hrl").
-include("nerlTransport.hrl").

-export([detour/2, detourable/1]).

%% @doc Detours Items (in order) of router Origin to their alternates.
%% Returns the items (or the parts of them, with fewer destinations) that
%% stay on the primary link, in order, and the number of messages detoured.
-spec detour(atom(), [#link_item{}]) -> {[#link_item{}], non_neg_integer()}.
detour(Origin, Items) ->
  case nerlTransport:routing() of
    undefined -> {Items, 0};
    Tables ->
      Cfg = nerlTransport:config(),
      {KeptRev, N} = lists:foldl(fun(Item, {Kept, Count}) ->
                                     {K, C} = detour_item(Origin, Item, Tables, Cfg),
                                     {lists:reverse(K, Kept), Count + C}
                                 end, {[], 0}, Items),
      N > 0 andalso nerlTransport:count_entity(Origin, 'router.detours', N),
      {lists:reverse(KeptRev), N}
  end.

%% @doc A frame item that may leave its primary next hop (not legacy, not
%% already REROUTED).
-spec detourable(#link_item{}) -> boolean().
detourable(#link_item{kind = frame, frame = #nerl_frame{flags = Flags}}) -> Flags band ?FRAME_FLAG_REROUTED =:= 0;
detourable(_) -> false.

detour_item(Origin, Item = #link_item{dests = Dests, frame = F, class = Class}, Tables, Cfg) ->
  case detourable(Item) of
    false -> {[Item], 0};
    true ->
      Static = maps:get(Origin, maps:get(static, Tables), #{}),
      Groups = lists:foldl(fun(D, Acc) ->
                               Alt = alternate_of(Origin, D, Static, Tables),
                               maps:update_with(Alt, fun(L) -> [D | L] end, [D], Acc)
                           end, #{}, Dests),
      Detoured = lists:sort([{Alt, lists:reverse(Ds)} || {Alt, Ds} <- maps:to_list(Groups), Alt =/= primary]),
      Mode = case Class of
               ?CLASS_CONTROL -> force;
               ?CLASS_FL -> force;
               _ -> nowait
             end,
      Count = lists:foldl(fun({Alt, Ds}, C) ->
                              F2 = F#nerl_frame{dsts = Ds, flags = F#nerl_frame.flags bor ?FRAME_FLAG_REROUTED},
                              Copy = Item#link_item{dests = Ds, frame = F2, header = nerlFrame:encode_header(F2),
                                                    retries = 0, mark = undefined},
                              case enqueue_alternate(Origin, Alt, Copy, Mode, Cfg) of
                                ok when F#nerl_frame.chunk_idx =:= 0 -> C + 1;
                                ok -> C;
                                {error, Reason} ->
                                  ?LOG_WARNING("~p: detour of ~p to ~p failed: ~p", [Origin, Ds, Alt, Reason]),
                                  C
                              end
                          end, 0, Detoured),
      Kept = case maps:find(primary, Groups) of
               {ok, PDs} ->
                 Ds = lists:reverse(PDs),
                 case length(Ds) =:= length(Dests) of
                   true -> [Item];
                   false ->
                     F3 = F#nerl_frame{dsts = Ds},
                     [Item#link_item{dests = Ds, frame = F3, header = nerlFrame:encode_header(F3)}]
                 end;
               error -> []
             end,
      {Kept, Count}
  end.

%% alternate next hop of destination D at router Origin, or primary
alternate_of(Origin, D, Static, Tables) ->
  case dest_atom(D) of
    undefined -> primary;
    DA ->
      case maps:is_key(DA, Static) of
        true -> primary; % static routes are never failed over
        false ->
          case nerlRouting:alternate(Tables, Origin, DA) of
            {N, _Protection} -> N;
            none -> primary
          end
      end
  end.

enqueue_alternate(Origin, Alt, Item, Mode, Cfg) ->
  case nerlTransport:entity_ref(Origin, Alt) of
    {Alt, Host, Port} ->
      case nerlTransport:link_for({Origin, Host, Port}, Cfg) of
        {ok, Link} -> nerlLinkSender:enqueue(Link, Item, Mode);
        {error, _} = Err -> Err
      end;
    no_route -> {error, {unknown_alternate, Alt}}
  end.

dest_atom(D) when is_atom(D) -> D;
dest_atom(D) when is_binary(D) ->
  try binary_to_existing_atom(D) catch error:badarg -> undefined end.
