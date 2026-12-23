%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc EUnit tests of nerlMultipart: bodies built from binaries/iolists
%%% round-trip through cow_multipart (the parser behind cowboy_req:read_part).
%%% @end
%%%-------------------------------------------------------------------
-module(nerlMultipart_tests).
-author("David Leon").

-include_lib("eunit/include/eunit.hrl").

-define(BOUNDARY, <<"------NerlnetFormBoundaryTest">>).

%% Parses a full body with cow_multipart: [{Headers, Body}]
parse_all(Body, Boundary) ->
  parse_parts(cow_multipart:parse_headers(Body, Boundary), Boundary, []).

parse_parts({ok, Headers, Rest}, Boundary, Acc) ->
  {done, PartBody, Rest2} = cow_multipart:parse_body(Rest, Boundary),
  parse_parts(cow_multipart:parse_headers(Rest2, Boundary), Boundary, [{Headers, PartBody} | Acc]);
parse_parts({done, _Rest}, _Boundary, Acc) ->
  lists:reverse(Acc).

round_trip_test() ->
  Binary = tricky_bytes(70000), % arbitrary bytes incl. CR/LF and boundary-like dashes
  Files = [{"/tmp/nerlnet/jsons/dc.json", "dc.json", <<"{\"a\": 1}">>},
           {<<"/tmp/nerlnet/jsons/conn.json">>, <<"conn.json">>, [<<"{\"connectionsMap\"">>, ": {}}"]},
           {"/tmp/model.pt", "model.pt", Binary}],
  Body = nerlMultipart:build(?BOUNDARY, [{"note", <<"hello\r\nworld">>}], Files),
  ?assert(is_binary(Body)),
  Parts = parse_all(Body, ?BOUNDARY),
  ?assertEqual(4, length(Parts)),
  [{FieldHeaders, FieldBody} | FileParts] = Parts,
  ?assertEqual({data, <<"note">>}, cow_multipart:form_data(FieldHeaders)),
  ?assertEqual(<<"hello\r\nworld">>, FieldBody),
  Expected = [{<<"/tmp/nerlnet/jsons/dc.json">>, <<"dc.json">>, <<"{\"a\": 1}">>},
              {<<"/tmp/nerlnet/jsons/conn.json">>, <<"conn.json">>, <<"{\"connectionsMap\": {}}">>},
              {<<"/tmp/model.pt">>, <<"model.pt">>, Binary}],
  lists:foreach(
    fun({{Headers, PartBody}, {FieldName, FileName, Content}}) ->
        ?assertEqual({file, FieldName, FileName, <<"application/octet-stream">>}, cow_multipart:form_data(Headers)),
        ?assertEqual(Content, PartBody)
    end, lists:zip(FileParts, Expected)).

%% Byte layout of the legacy list based builder (nerl_tools:format_multipart_formdata/3)
legacy_layout_test() ->
  Expected = <<"--B\r\n"
               "Content-Disposition: form-data; name=\"f\"\r\n"
               "\r\n"
               "v\r\n"
               "--B\r\n"
               "Content-Disposition: form-data; name=\"/tmp/x/dc.json\"; filename=\"dc.json\"\r\n"
               "Content-Type: application/octet-stream\r\n"
               "\r\n"
               "{}\r\n"
               "--B--\r\n">>,
  ?assertEqual(Expected, nerlMultipart:build("B", [{"f", "v"}], [{"/tmp/x/dc.json", "dc.json", "{}"}])).

explicit_content_type_test() ->
  Body = nerlMultipart:build(?BOUNDARY, [], [{"f", "a.json", "application/json", <<"{}">>}]),
  [{Headers, <<"{}">>}] = parse_all(Body, ?BOUNDARY),
  ?assertEqual({file, <<"f">>, <<"a.json">>, <<"application/json">>}, cow_multipart:form_data(Headers)).

content_type_test() ->
  ?assertEqual("multipart/form-data; boundary=abc", nerlMultipart:content_type(<<"abc">>)),
  ?assertMatch({<<"multipart">>, <<"form-data">>, [{<<"boundary">>, <<"abc">>}]},
               cow_http_hd:parse_content_type(list_to_binary(nerlMultipart:content_type("abc")))).

new_boundary_test() ->
  B1 = nerlMultipart:new_boundary(<<"--P">>),
  B2 = nerlMultipart:new_boundary(<<"--P">>),
  ?assertMatch(<<"--P", _:24/binary>>, B1),
  ?assertNotEqual(B1, B2).

empty_body_test() ->
  ?assertEqual(<<"--B--\r\n">>, nerlMultipart:build(<<"B">>, [], [])).

tricky_bytes(N) ->
  Base = rand:bytes(N),
  <<"\r\n--other-boundary\r\n--", Base/binary, "\r\n--">>.
