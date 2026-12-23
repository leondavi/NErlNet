%%%-------------------------------------------------------------------
%%% @author David Leon
%%%
%%% Nerlnet - Source NIF (libsource_nif.so)
%%%
%%% Native support for Nerlnet sources:
%%%   * fast CSV -> NerlTensor batches parsing (CSV sources)
%%%   * live data streams for sensor / camDummy sources: cameras, robots,
%%%     TCP/UDP/HTTP NRLS frames, user plugins and synthetic test signals.
%%%
%%% See src_cpp/source/README.md for the drivers and their arguments.
%%% License: https://github.com/leondavi/NErlNet/blob/master/LICENSE
%%%-------------------------------------------------------------------
-module(sourceNIF).
-author("David Leon").

-include("sourceNIFdefs.hrl").

-export([init/0, nif_preload/0, nif_lib_path/0]).
-export([set_source_nif/4, source_start_nif/1, source_stop_nif/1,
         source_get_batches_nif/3, source_set_output_nif/3, source_more_batches_nif/1,
         source_push_nif/2, source_info_nif/1,
         source_parse_csv_nif/4, source_drivers_nif/0]).
-export([parse_csv/3]).

-on_load(init/0).

%% home/0, build_dir/0, ... (local functions: usable inside -on_load)
-include("../nerl_paths.hrl").

init() ->
    case build_dir() of
        {ok, Dir} -> erlang:load_nif(filename:join(Dir, ?SOURCE_NIF_LIB), 0);
        {error, Reason} -> {error, {source_nif_not_loaded, Reason}}
    end.

%% make sure nif can be loaded (activates on_load)
nif_preload() -> done.

%% Library path: build_dir() of nerl_paths.hrl ($NERLNET_BUILD_DIR, else
%% <home>/build/release) ++ libsource_nif; {error, Message} when no home is found.
-spec nif_lib_path() -> string() | {error, string()}.
nif_lib_path() ->
    case build_dir() of
        {ok, Dir} -> filename:join(Dir, ?SOURCE_NIF_LIB);
        Error -> Error
    end.

%%% ------------------------------------------------------------------
%%% Live sources
%%% ------------------------------------------------------------------

%% Creates a source. SourceType: csv | camDummy | sensor (or DC code "0"|"1"|"2").
%% DataType: float | double | int32 | int16. BatchSize: positive integer (or string).
%% CustomParamsStr: DC source "args", e.g. "driver=tcp;port=5555;shape=64x64x1".
%% Returns {ok, SourceRef} | {error, Reason :: binary()}
set_source_nif(_SourceType, _DataType, _BatchSize, _CustomParamsStr) ->
    exit(nif_library_not_loaded).

%% Starts the capture thread / sockets of the source.
source_start_nif(_SourceRef) ->
    exit(nif_library_not_loaded).

%% Stops the source (also happens automatically when SourceRef is garbage collected).
source_stop_nif(_SourceRef) ->
    exit(nif_library_not_loaded).

%% Waits up to TimeoutMs for at least one full batch, returns at most MaxBatches.
%% Returns {ok, [{NerlTensorBinary, DataType}], more | eos}
source_get_batches_nif(_SourceRef, _MaxBatches, _TimeoutMs) ->
    exit(nif_library_not_loaded).

%% Sets the wire type and batch size of the next batches (per experiment phase),
%% e.g. a sensor producing FP32 transmitted as float16 for a quantized run.
source_set_output_nif(_SourceRef, _DataType, _BatchSize) ->
    exit(nif_library_not_loaded).

%% false once the stream ended and all buffered samples were consumed.
source_more_batches_nif(_SourceRef) ->
    exit(nif_library_not_loaded).

%% Pushes NRLS frames (binary) into a sensor source (driver push|tcp|udp).
%% Returns {ok, SamplesAccepted} | {error, Reason}
source_push_nif(_SourceRef, _NrlsFrames) ->
    exit(nif_library_not_loaded).

%% Returns a map with driver, shape, sample_size, counters and last_error.
source_info_nif(_SourceRef) ->
    exit(nif_library_not_loaded).

%% Names of the sensor drivers compiled into this build.
source_drivers_nif() ->
    exit(nif_library_not_loaded).

%%% ------------------------------------------------------------------
%%% CSV
%%% ------------------------------------------------------------------

%% Parses CSV text (binary or iolist) into NerlTensor batches.
%% Returns {ok, [{NerlTensorBinary, DataType}], SampleSize, NumOfSamples} | {error, Reason}
source_parse_csv_nif(_CsvData, _BatchSize, _DataType, _OptsStr) ->
    exit(nif_library_not_loaded).

%% Convenience wrapper with default options.
parse_csv(CsvData, BatchSize, DataType) ->
    source_parse_csv_nif(CsvData, BatchSize, DataType, ?SOURCE_CSV_NIF_OPTS).
