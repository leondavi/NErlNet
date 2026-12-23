%% Source NIF definitions (libsource_nif.so)
-define(SOURCE_NIF_LIB,"libsource_nif").
-define(NERLNET_PATH,"/usr/local/lib/nerlnet-lib/NErlNet").
-define(NERLNET_PATH_ENV,"NERLNET_PATH").           % overrides ?NERLNET_PATH (e.g. running from a git checkout)
-define(NERLNET_BUILD_DIR_ENV,"NERLNET_BUILD_DIR"). % overrides <NERLNET_PATH>/build/release
-define(BUILD_TYPE_DEBUG,"debug").
-define(BUILD_TYPE_RELEASE,"/build/release").

%% Source supported types and data types
-define(SOURCE_TYPES,[csv, camDummy, sensor]).
-define(SOURCE_DATA_TYPES,[float, double, int32, int16]).

%% Streaming (sensor / camDummy sources)
-define(SOURCE_STREAM_FETCH_MAX_BATCHES, 8).     % batches pulled from the NIF per call
-define(SOURCE_STREAM_FETCH_TIMEOUT_MS, 1000).   % max wait of a single fetch (dirty IO scheduler)
-define(SOURCE_STREAM_IDLE_LOG_EVERY, 10).       % log a warning after N empty fetches in a row
-define(SOURCE_CSV_NIF_OPTS, "").                % options string for source_parse_csv_nif/4
