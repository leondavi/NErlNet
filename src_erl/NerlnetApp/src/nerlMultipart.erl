%%%-------------------------------------------------------------------
%%% @author David Leon
%%% @copyright (C) 2026, Nerlnet
%%% @doc Binary multipart/form-data body builder.
%%%
%%% Replaces the list based nerl_tools:format_multipart_formdata/3 on the
%%% deployment path: file contents (JSONs, Torch model artifacts) stay
%%% binaries/iolists end to end and the body is flattened exactly once, so a
%%% multi-megabyte model is never expanded into a byte list (8-16 bytes per
%%% byte on the heap).
%%%
%%% The wire layout is identical to the legacy builder, so receivers using
%%% cowboy_req:read_part/1 + cow_multipart:form_data/1 are unaffected:
%%%   --B CRLF Content-Disposition: form-data; name="F" CRLF CRLF Value CRLF
%%%   --B CRLF Content-Disposition: form-data; name="F"; filename="N" CRLF
%%%           Content-Type: application/octet-stream CRLF CRLF Content CRLF
%%%   --B-- CRLF
%%% @end
%%%-------------------------------------------------------------------
-module(nerlMultipart).
-author("David Leon").

-export([build/3, content_type/1, new_boundary/1]).

-define(CRLF, <<"\r\n">>).
-define(DEFAULT_FILE_CONTENT_TYPE, <<"application/octet-stream">>).

-type field() :: {Name :: iodata(), Value :: iodata()}.
-type file() :: {FieldName :: iodata(), FileName :: iodata(), Content :: iodata()}
              | {FieldName :: iodata(), FileName :: iodata(), ContentType :: iodata(), Content :: iodata()}.
-export_type([field/0, file/0]).

%% @doc Builds a multipart/form-data body. Names, file names and contents may be
%% binaries, strings or iolists. Returns one flat binary (httpc needs a binary or
%% a string; a binary is shared between processes without copying).
-spec build(Boundary :: iodata(), Fields :: [field()], Files :: [file()]) -> binary().
build(Boundary, Fields, Files) ->
  Delimiter = [<<"--">>, Boundary, ?CRLF],
  FieldParts = [field_part(Delimiter, Field) || Field <- Fields],
  FileParts = [file_part(Delimiter, File) || File <- Files],
  Closing = [<<"--">>, Boundary, <<"--">>, ?CRLF],
  iolist_to_binary([FieldParts, FileParts, Closing]).

%% @doc Value of the Content-Type request header for a body built with Boundary.
-spec content_type(Boundary :: iodata()) -> string().
content_type(Boundary) ->
  "multipart/form-data; boundary=" ++ binary_to_list(iolist_to_binary(Boundary)).

%% @doc Random boundary with the given prefix (prefix + 24 hex chars).
-spec new_boundary(Prefix :: binary()) -> binary().
new_boundary(Prefix) when is_binary(Prefix) ->
  Hex = binary:encode_hex(rand:bytes(12)),
  <<Prefix/binary, Hex/binary>>.

%%% ------------------------------------------------------------------
%%% Internal
%%% ------------------------------------------------------------------
field_part(Delimiter, {Name, Value}) ->
  [Delimiter,
   <<"Content-Disposition: form-data; name=\"">>, Name, <<"\"">>, ?CRLF,
   ?CRLF,
   Value, ?CRLF].

file_part(Delimiter, {FieldName, FileName, Content}) ->
  file_part(Delimiter, {FieldName, FileName, ?DEFAULT_FILE_CONTENT_TYPE, Content});
file_part(Delimiter, {FieldName, FileName, ContentType, Content}) ->
  [Delimiter,
   <<"Content-Disposition: form-data; name=\"">>, FieldName,
   <<"\"; filename=\"">>, FileName, <<"\"">>, ?CRLF,
   <<"Content-Type: ">>, ContentType, ?CRLF,
   ?CRLF,
   Content, ?CRLF].
