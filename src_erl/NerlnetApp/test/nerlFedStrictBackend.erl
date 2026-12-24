-module(nerlFedStrictBackend).
-author("David Leon").
%% @doc Test double: nerlFedMockBackend whose set_weights_nif rejects other sizes like the real NIFs ({error, Reason})
-export([new_nerlworker_nif/4, start_train_negotiator/2, start_predict_negotiator/2,
         stop_train_negotiator/0, stop_predict_negotiator/0, call_to_train/4, call_to_predict/4,
         get_weights_nif/1, set_weights_nif/3]).
new_nerlworker_nif(A, B, C, D) -> nerlFedMockBackend:new_nerlworker_nif(A, B, C, D).
start_train_negotiator(A, B) -> nerlFedMockBackend:start_train_negotiator(A, B).
start_predict_negotiator(A, B) -> nerlFedMockBackend:start_predict_negotiator(A, B).
stop_train_negotiator() -> ok.
stop_predict_negotiator() -> ok.
call_to_train(A, B, C, D) -> nerlFedMockBackend:call_to_train(A, B, C, D).
call_to_predict(A, B, C, D) -> nerlFedMockBackend:call_to_predict(A, B, C, D).
get_weights_nif(M) -> nerlFedMockNif:get_weights_nif(M).
set_weights_nif(M, Bin, Type) ->
  {Cur, _} = nerlFedMockNif:get_weights_nif(M),
  case byte_size(Cur) =:= byte_size(Bin) of
    true -> nerlFedMockNif:set_weights_nif(M, Bin, Type);
    false -> {error, <<"set_weights: expected N values (model weights), got M">>}
  end.
