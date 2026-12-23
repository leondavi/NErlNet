%% Source NIF definitions (libsource_nif.so)
-define(SOURCE_NIF_LIB,"libsource_nif"). % in nerl_paths.hrl build_dir/0

%% Source supported types and data types
-define(SOURCE_TYPES,[csv, camDummy, sensor]).
-define(SOURCE_DATA_TYPES,[float, double, int32, int16]).

%% Streaming (sensor / camDummy sources)
-define(SOURCE_STREAM_FETCH_MAX_BATCHES, 8).     % batches pulled from the NIF per call
-define(SOURCE_STREAM_FETCH_TIMEOUT_MS, 1000).   % max wait of a single fetch (dirty IO scheduler)
-define(SOURCE_STREAM_IDLE_LOG_EVERY, 10).       % log a warning after N empty fetches in a row
-define(SOURCE_CSV_NIF_OPTS, "").                % options string for source_parse_csv_nif/4
