-module(stats).

-include("stats.hrl").

-define(MODULE_CPU_PHASE_START, {?MODULE, cpu_phase_start}). % process dictionary key

-export([generate_stats_ets/0]).
-export([get_messages_received/1, increment_messages_received/1, increment_messages_received/2]).
-export([get_messages_sent/1, increment_messages_sent/1, increment_messages_sent/2]).
-export([get_messages_dropped/1, increment_messages_dropped/1, increment_messages_dropped/2]).
-export([get_bytes_received/1, increment_bytes_received/2]).
-export([get_bytes_sent/1, increment_bytes_sent/2]).
-export([count_received/2, count_sent/2, add_bytes_received/2, add_bytes_sent/2]).
-export([get_bad_messages/1, increment_bad_messages/1]).
-export([get_value/2, increment_by_value/3]).
-export([set_value/3]).
-export([encode_ets_to_http_bin_str/1 , decode_http_bin_str_to_ets/1 , encode_workers_ets_to_http_bin_str/1]).
-export([update_workers_ets/4, increment_workers_ets/4 , generate_workers_stats_ets/0, tic/2, toc/2]).
-export([add_worker_batch_time/3]).

% performance stats
-export([generate_performance_stats_ets/0]).
-export([start_os_mon/0]).
-export([performance_stats_reset/1, communication_stats_reset/1]).
% perofmance stats getters/setters
-export([get_time_train_active/1, increment_time_train_active/2]).
-export([get_time_train_total/1, increment_time_train_total/2]).
-export([get_time_predict_active/1, increment_time_predict_active/2]).
-export([get_time_predict_total/1, increment_time_predict_total/2]).
-export([get_memory_peak_usage_train/1, update_memory_peak_usage_train/2]).
-export([get_memory_peak_usage_predict/1, update_memory_peak_usage_predict/2]).
-export([get_memory_train_ema_usage/1, update_memory_train_ema_usage/2]).
-export([get_memory_predict_ema_usage/1, update_memory_predict_ema_usage/2]).
-export([update_cpu_util_per_core/2, reset_query_cpu_util_cores/0]).

% performance stats queries
-export([query_memory_usage/0, query_cpu_util_cores/0, num_of_cores/0]).

get_numeric_type(Value) ->
    case Value of
        _ when is_integer(Value) -> int;
        _ when is_float(Value) -> float;
        _ -> throw("Value is not numeric")
    end.

encode_ets_to_http_bin_str(StatsEts) ->
    %% Takes value from ets and converts it to "<EntitiyName1>SEPERATOR<Value1 <EntityName2>SEPERATOR<Value2>" string.
    StatsList = ets:tab2list(StatsEts),
    Func = fun({Key , Value}) ->
                Type = get_numeric_type(Value),
                KeyStr = key_to_str(Key),
                ValueStr = lists:flatten(io_lib:format("~p" , [Value])),
                TypeStr = lists:flatten(io_lib:format("~p" , [Type])),
                %% StatsKey:StatsValue:StatsType#StatsKey:StatsValue:StatsType#...
                KeyStr ++ ?SEPERATOR_WITHIN_TRIPLET ++ ValueStr ++ ?SEPERATOR_WITHIN_TRIPLET ++ TypeStr ++ ?SEPERATOR_TRIPLETS
        end,
    lists:flatten(lists:map(Func , StatsList)).

encode_workers_ets_to_http_bin_str(StatsEts) -> 
    %% Takes value from ets and converts it to "<EntitiyName1>SEPERATOR<Value1 <EntityName2>SEPERATOR<Value2>" string.
    StatsList = ets:tab2list(StatsEts),
    Func = fun({Key , Value}) ->
                Type = get_numeric_type(Value),
                KeyStr = key_to_str(Key),
                ValueStr = lists:flatten(io_lib:format("~p" , [Value])),
                TypeStr = lists:flatten(io_lib:format("~p" , [Type])),
                %% StatsKey:StatsValue:StatsType#StatsKey:StatsValue:StatsType#...
                KeyStr ++ ?WORKER_SEPERATOR_WITHIN_TRIPLET ++ ValueStr ++ ?WORKER_SEPERATOR_WITHIN_TRIPLET ++ TypeStr ++ ?WORKER_SEPERATOR_TRIPLETS
        end,
    lists:flatten(lists:map(Func , StatsList)).

decode_http_bin_str_to_ets(EncodedStr) -> 
    ReturnedEts = ets:new(ets_to_merge , [set]),
    KeyValTypeTokens = string:tokens(EncodedStr , ?SEPERATOR_TRIPLETS),
    Func = fun(Triplet) ->
                [Key , ValueStr , Type] = string:tokens(Triplet , ?SEPERATOR_WITHIN_TRIPLET),
                TypeAtom = list_to_atom(Type),
                Value = case TypeAtom of
                    int -> list_to_integer(ValueStr);
                    float -> list_to_float(ValueStr);
                    _ -> throw("Type is not numeric")
                end,
                ets:insert(ReturnedEts , {Key , Value})
        end,
    lists:foreach(Func , KeyValTypeTokens),
    ReturnedEts.
    

%% atom keys as plain text (per-link keys such as 'link.r1.msgs_sent' must not be quoted)
key_to_str(Key) when is_atom(Key) -> atom_to_list(Key);
key_to_str(Key) -> lists:flatten(io_lib:format("~p" , [Key])).

generate_stats_ets() -> %% sources, clients , routers , mainserver...
    StatsEts = ets:new(stats_ets , [set, public, {write_concurrency, auto}]), % updated by link senders and HTTP handlers concurrently
    ets:insert(StatsEts, {messages_received , 0}),
    ets:insert(StatsEts, {messages_sent , 0}),
    ets:insert(StatsEts, {messages_dropped , 0}),
    ets:insert(StatsEts, {bytes_received , 0}),
    ets:insert(StatsEts, {bytes_sent , 0}),
    ets:insert(StatsEts, {bad_messages , 0}),
    ets:insert(StatsEts, {batches_received , 0}), % related with client only
    ets:insert(StatsEts, {batches_dropped , 0}), % related with client only
    ets:insert(StatsEts, {batches_sent , 0}), % related with source only
    ets:insert(StatsEts, {actual_frequency, 0}), % related with source only
    StatsEts.

%% Starts the os_mon application if it is not already started.
%% This is necessary for monitoring system performance.

start_apps_if_not_started(Apps) ->
    lists:foreach(fun(App) ->
        case lists:keymember(App, 1, application:which_applications()) of
        true ->
            ok;  % Already running
        false ->
            case application:ensure_all_started(App) of
                {ok, _} -> ok;
                {error, {already_started, App}} -> ok;
                {error, Reason} -> {error, Reason}
            end
        end
    end, Apps).


%% It also ensures that the sasl application is started, as os_mon depends on it.
start_os_mon() ->
    Apps = [sasl, os_mon],
    start_apps_if_not_started(Apps).


%% Performance stats of a client measure the Nerlnet VM it runs in (the BEAM OS
%% process with its NIF threads, e.g. libtorch), not the machine; clients on the
%% same VM report the same VM:
%%   memory_<phase>_peak_usage / memory_<phase>_ema_usage - resident set size of the
%%       VM in bytes, sampled during the phase (query_memory_usage/0)
%%   num_of_cores - logical processors of the machine
%%   cpu_<phase>_util_core_<i> - CPU utilization of the VM over the phase, in percent
%%       of one core: VM CPU time / (phase wall time x num_of_cores) x 100, the same
%%       value for every core (the VM is not pinned to cores); the sum over the cores
%%       / 100 is the number of cores the VM kept busy
generate_performance_stats_ets() -> %% clients
    PerformanceStatsEts = ets:new(performance_stats_ets , [set, public]),
    ets:insert(PerformanceStatsEts, {time_train_active , 0}), % Client Aggregate training times of workers
    ets:insert(PerformanceStatsEts, {time_train_total , 0}), % Client counts the total time spent in training state
    ets:insert(PerformanceStatsEts, {time_predict_active , 0}), % Client Aggregate prediction times of workers
    ets:insert(PerformanceStatsEts, {time_predict_total , 0}), % Client counts the total time spent in prediction state

    ets:insert(PerformanceStatsEts, {average_gpu_usage_train , 0}),
    ets:insert(PerformanceStatsEts, {average_gpu_memory_usage_predict , 0}),

    ets:insert(PerformanceStatsEts, {memory_train_ema_usage , 0}),
    ets:insert(PerformanceStatsEts, {memory_predict_ema_usage , 0}),
    ets:insert(PerformanceStatsEts, {memory_train_peak_usage , 0}),
    ets:insert(PerformanceStatsEts, {memory_predict_peak_usage , 0}),

    % cores usage
    NumberOfCores = num_of_cores(),
    ets:insert(PerformanceStatsEts, {num_of_cores , NumberOfCores}),
    lists:foreach(fun(CoreIndex) ->
        KeyUtilTrainingPerCoreStr = lists:flatten(io_lib:format("cpu_train_util_core_~p" , [CoreIndex])),
        KeyUtilTrainingPerCoreAtom = list_to_atom(KeyUtilTrainingPerCoreStr),
        ets:insert(PerformanceStatsEts, {KeyUtilTrainingPerCoreAtom, 0}),
        KeyUtilPredictPerCoreStr = lists:flatten(io_lib:format("cpu_predict_util_core_~p" , [CoreIndex])),
        KeyUtilPredictPerCoreAtom = list_to_atom(KeyUtilPredictPerCoreStr),
        ets:insert(PerformanceStatsEts, {KeyUtilPredictPerCoreAtom, 0})
    end, 
    lists:seq(0, NumberOfCores - 1)),
    PerformanceStatsEts.

% TODO add setters/getters 

generate_workers_stats_ets() -> %% workers..
    WorkersStatsEts = ets:new(workers_ets , [set, public]),
    ets:insert(WorkersStatsEts, {bytes_received , 0}),
    ets:insert(WorkersStatsEts, {bytes_sent , 0}),
    ets:insert(WorkersStatsEts, {bad_messages , 0}),
    ets:insert(WorkersStatsEts, {batches_received_train , 0}), % related with client only
    ets:insert(WorkersStatsEts, {batches_received_predict , 0}), % related with client only
    ets:insert(WorkersStatsEts, {batches_dropped_train , 0}), % related with client only
    ets:insert(WorkersStatsEts, {batches_dropped_predict , 0}), % related with client only
    ets:insert(WorkersStatsEts, {batches_sent_train , 0}), % related with source
    ets:insert(WorkersStatsEts, {empty_batches , 0}), % related with source
    ets:insert(WorkersStatsEts, {batches_sent_predict , 0}), % related with source
    ets:insert(WorkersStatsEts, {average_time_training , 0}),
    ets:insert(WorkersStatsEts, {average_time_prediction , 0}),
    ets:insert(WorkersStatsEts, {acc_time_training , 0}),
    ets:insert(WorkersStatsEts, {acc_time_prediction , 0}),
    ets:insert(WorkersStatsEts, {nan_loss_count , 0}),
    % collaborative learning (federated / gossip / fusion) traffic and buffering
    ets:insert(WorkersStatsEts, {fl_bytes_sent , 0}),
    ets:insert(WorkersStatsEts, {fl_bytes_received , 0}),
    ets:insert(WorkersStatsEts, {fl_messages_sent , 0}),
    ets:insert(WorkersStatsEts, {fl_messages_received , 0}),
    ets:insert(WorkersStatsEts, {batches_buffered , 0}), % batches kept while waiting for a global model
    WorkersStatsEts.

%% ---- Workers Stats ETS Methods ----%%

%% NIF time of one batch of a worker (microseconds, as reported by the backend):
%% acc_time_<phase> is the sum of the batch times and average_time_<phase> that sum
%% over the batches received in the phase (batches_received_<phase>).
add_worker_batch_time(WorkerStatsEts, Phase, TimeUs) when is_number(TimeUs), TimeUs >= 0 ->
    {AccKey, AvgKey, CountKey} = case Phase of
                                   train -> {acc_time_training, average_time_training, batches_received_train};
                                   predict -> {acc_time_prediction, average_time_prediction, batches_received_predict}
                                 end,
    Acc = ets:update_counter(WorkerStatsEts, AccKey, trunc(TimeUs)),
    Count = ets:lookup_element(WorkerStatsEts, CountKey, ?STATS_KEYVAL_VAL_IDX),
    ets:update_element(WorkerStatsEts, AvgKey, {?STATS_KEYVAL_VAL_IDX, Acc / max(Count, 1)}),
    ok;
add_worker_batch_time(_WorkerStatsEts, _Phase, _TimeUs) -> ok.

update_workers_ets(StatsEts, WorkerName, WorkerAttribute, Value) ->
    WorkerStatsEts = ets:lookup_element(StatsEts, workers_ets, ?STATS_KEYVAL_VAL_IDX),
    Key = {WorkerName, WorkerAttribute},
    ets:insert(WorkerStatsEts, {Key, Value}).

increment_workers_ets(StatsEts, WorkerName, WorkerAttribute, Value) ->
    WorkerStatsEts = ets:lookup_element(StatsEts, workers_ets, ?STATS_KEYVAL_VAL_IDX),
    Key = {WorkerName, WorkerAttribute},
    ets:update_counter(WorkerStatsEts, Key, Value).

%% ---- Stats ETS Methods -----%%
set_value(StatsEts, Key, Value) ->
    ets:update_element(StatsEts, Key, {?STATS_KEYVAL_VAL_IDX, Value}).

increment_by_value(StatsEts, Key, Value) ->
    ets:update_counter(StatsEts, Key, Value).

get_value(StatsEts, Key) ->
    ets:lookup_element(StatsEts, Key , ?STATS_KEYVAL_VAL_IDX).

get_messages_received(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_MSG_RECV , ?STATS_KEYVAL_VAL_IDX).

increment_messages_received(StatsEts) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_MSG_RECV, 1).

increment_messages_received(StatsEts , Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_MSG_RECV, Value).

get_messages_sent(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_MSG_SENT , ?STATS_KEYVAL_VAL_IDX).

increment_messages_sent(StatsEts) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_MSG_SENT, 1).

increment_messages_sent(StatsEts , Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_MSG_SENT, Value).

get_messages_dropped(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_MSG_DROP , ?STATS_KEYVAL_VAL_IDX).

increment_messages_dropped(StatsEts) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_MSG_DROP, 1).

increment_messages_dropped(StatsEts , Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_MSG_DROP, Value).

get_bytes_received(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_BYTES_RECV , ?STATS_KEYVAL_VAL_IDX).

increment_bytes_received(StatsEts , Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_BYTES_RECV, Value).

get_bytes_sent(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_BYTES_SENT , ?STATS_KEYVAL_VAL_IDX).

increment_bytes_sent(StatsEts , Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_BYTES_SENT, Value).

%% Communication bytes of every entity (clients, sources, routers, main server):
%% the external term size of the message an entity handles / sends
%% (nerl_tools:calculate_size/1), i.e. the size of its encoded body.
%% count_received / count_sent: one message and its bytes.
count_received(StatsEts, Message) ->
    increment_messages_received(StatsEts),
    add_bytes_received(StatsEts, Message).

count_sent(StatsEts, Body) ->
    increment_messages_sent(StatsEts),
    add_bytes_sent(StatsEts, Body).

%% (nerlTransport:wire_size/1: a body a router forwards without decoding it
%% counts as the body it encodes)
add_bytes_received(StatsEts, Message) ->
    increment_bytes_received(StatsEts, nerlTransport:wire_size(Message)).

add_bytes_sent(StatsEts, Body) ->
    increment_bytes_sent(StatsEts, nerlTransport:wire_size(Body)).

get_bad_messages(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_BAD_MSG , ?STATS_KEYVAL_VAL_IDX).

increment_bad_messages(StatsEts) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_BAD_MSG, 1).

communication_stats_reset(ComStatsEts) ->
    % Reset all communication stats to zero
    ets:update_element(ComStatsEts, ?STATS_ATOM_MSG_RECV, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(ComStatsEts, ?STATS_ATOM_MSG_SENT, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(ComStatsEts, ?STATS_ATOM_MSG_DROP, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(ComStatsEts, ?STATS_ATOM_BYTES_RECV, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(ComStatsEts, ?STATS_ATOM_BYTES_SENT, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(ComStatsEts, ?STATS_ATOM_BAD_MSG, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(ComStatsEts, ?STATS_ATOM_BATCHES_RECEIVED, {?STATS_KEYVAL_VAL_IDX, 0}), % related with client only
    ets:update_element(ComStatsEts, ?STATS_ATOM_BATCHES_DROPPED, {?STATS_KEYVAL_VAL_IDX, 0}), % related with client only
    ets:update_element(ComStatsEts, ?STATS_ATOM_BATCHES_SENT, {?STATS_KEYVAL_VAL_IDX, 0}), % related with source only
    ets:update_element(ComStatsEts, ?STATS_ATOM_ACTUAL_FREQUENCY, {?STATS_KEYVAL_VAL_IDX, 0}), % related with source only
    link_stats_reset(ComStatsEts),
    ok.

%% per-link transport statistics ('link.<peer>.<stat>', K11) restart with the phase
link_stats_reset(ComStatsEts) ->
    LinkKeys = ets:foldl(fun({Key, _}, Acc) when is_atom(Key) ->
                                 case atom_to_list(Key) of
                                     ?STATS_LINK_PREFIX ++ _ -> [Key | Acc];
                                     _ -> Acc
                                 end;
                            (_, Acc) -> Acc
                         end, [], ComStatsEts),
    [ets:update_element(ComStatsEts, Key, {?STATS_KEYVAL_VAL_IDX, 0}) || Key <- LinkKeys],
    ok.

performance_stats_reset(PerfStatsEts) ->
    % Reset all performance stats to zero
    ets:update_element(PerfStatsEts, time_train_active, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, time_train_total, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, time_predict_active, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, time_predict_total, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, average_gpu_usage_train, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, average_gpu_memory_usage_predict, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, memory_train_ema_usage, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, memory_predict_ema_usage, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, memory_train_peak_usage, {?STATS_KEYVAL_VAL_IDX, 0}),
    ets:update_element(PerfStatsEts, memory_predict_peak_usage, {?STATS_KEYVAL_VAL_IDX, 0}),
    % Reset CPU utilization per core
    NumberOfCores = ets:lookup_element(PerfStatsEts, num_of_cores, ?STATS_KEYVAL_VAL_IDX),
    lists:foreach(fun(CoreIndex) -> 
        KeyUtilTrainingPerCoreStr = lists:flatten(io_lib:format("cpu_train_util_core_~p" , [CoreIndex])),
        KeyUtilTrainingPerCoreAtom = list_to_atom(KeyUtilTrainingPerCoreStr),
        ets:update_element(PerfStatsEts, KeyUtilTrainingPerCoreAtom, {?STATS_KEYVAL_VAL_IDX, 0}),
        KeyUtilPredictPerCoreStr = lists:flatten(io_lib:format("cpu_predict_util_core_~p" , [CoreIndex])),
        KeyUtilPredictPerCoreAtom = list_to_atom(KeyUtilPredictPerCoreStr),
        ets:update_element(PerfStatsEts, KeyUtilPredictPerCoreAtom, {?STATS_KEYVAL_VAL_IDX, 0})
    end,
    lists:seq(0, NumberOfCores - 1)),
    ok.

%% Performance Stats Methods
ema_calc(OldValue, NewValue) ->
    %% Exponential Moving Average (EMA) calculation
    Coefficient = ?EMA_COEFFICIENT_HIST,
    NewValue * Coefficient + OldValue * (1 - Coefficient).

tic(StatsEts, TimerID) ->
    Tic = erlang:monotonic_time(microsecond),
    Key = {tic, TimerID},
    % Check if key TimerID exists, if not insert it
    case ets:lookup(StatsEts, Key) of
        [] -> ets:insert(StatsEts, {Key, Tic});
        _ -> ets:update_element(StatsEts, Key, {?STATS_KEYVAL_VAL_IDX, Tic})
    end,
    ok.

toc(StatsEts, TimerID) ->
    Toc = erlang:monotonic_time(microsecond),
    Key = {tic, TimerID},
    case ets:lookup(StatsEts, Key) of
        [] -> throw("TimerID not found. Did you call tic/2 first?");
        [{Key, Tic}] -> 
            Toc - Tic
    end.

%% Performance Stats Query Methods

%% Resident set size of the Nerlnet VM (this OS process, NIF allocations included)
%% in bytes: /proc/self/status on Linux, ps elsewhere; erlang:memory(total) (the
%% VM's own allocations) when neither is available.
query_memory_usage() ->
    case vm_rss_proc() of
        {ok, Bytes} -> Bytes;
        error ->
            case vm_rss_ps() of
                {ok, Bytes} -> Bytes;
                error -> erlang:memory(total)
            end
    end.

vm_rss_proc() ->
    case file:read_file("/proc/self/status") of
        {ok, Status} ->
            case re:run(Status, "VmRSS:\\s+(\\d+)\\s+kB", [{capture, all_but_first, list}]) of
                {match, [Kb]} -> {ok, list_to_integer(Kb) * 1024};
                nomatch -> error
            end;
        {error, _} -> error
    end.

vm_rss_ps() ->
    case os:find_executable("ps") of
        false -> error;
        _ ->
            Out = string:trim(os:cmd("ps -o rss= -p " ++ os:getpid())),
            case string:to_integer(Out) of
                {Kb, _} when is_integer(Kb), Kb > 0 -> {ok, Kb * 1024};
                _ -> error
            end
    end.

%% logical processors of the machine
num_of_cores() ->
    case erlang:system_info(logical_processors_available) of
        N when is_integer(N), N > 0 -> N;
        _ ->
            case erlang:system_info(logical_processors) of
                N when is_integer(N), N > 0 -> N;
                _ -> erlang:system_info(schedulers_online)
            end
    end.

%% Start of a phase for the CPU utilization of the VM (kept in the process
%% dictionary of the caller, the client): CPU time of the VM, all threads
%% (statistics(runtime)), and wall time.
reset_query_cpu_util_cores() ->
    {RuntimeMs, _} = erlang:statistics(runtime),
    put(?MODULE_CPU_PHASE_START, {RuntimeMs, erlang:monotonic_time(millisecond)}),
    ok.

%% CPU utilization of the VM since reset_query_cpu_util_cores/0 (or since the VM
%% started): [{CoreIndex, Percent}] with the same percent of every core.
query_cpu_util_cores() ->
    {RuntimeMs, _} = erlang:statistics(runtime),
    Now = erlang:monotonic_time(millisecond),
    {Runtime0, Wall0} = case get(?MODULE_CPU_PHASE_START) of
                            undefined -> {0, erlang:convert_time_unit(erlang:system_info(start_time), native, millisecond)};
                            Start -> Start
                        end,
    Cores = num_of_cores(),
    Util = vm_cpu_util(RuntimeMs - Runtime0, Now - Wall0, Cores),
    [{CoreIndex, Util} || CoreIndex <- lists:seq(0, Cores - 1)].

vm_cpu_util(_CpuMs, WallMs, _Cores) when WallMs =< 0 -> 0.0;
vm_cpu_util(CpuMs, WallMs, Cores) -> min(100.0, max(0.0, 100 * CpuMs / (WallMs * Cores))).

%% Performance Stats Getters/Setters
get_time_train_active(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_TIME_TRAIN_ACTIVE , ?STATS_KEYVAL_VAL_IDX).

increment_time_train_active(StatsEts, Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_TIME_TRAIN_ACTIVE, Value).

get_time_train_total(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_TIME_TRAIN_TOTAL , ?STATS_KEYVAL_VAL_IDX).

increment_time_train_total(StatsEts, Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_TIME_TRAIN_TOTAL, Value).

get_time_predict_active(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_TIME_PREDICT_ACTIVE , ?STATS_KEYVAL_VAL_IDX).  

increment_time_predict_active(StatsEts, Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_TIME_PREDICT_ACTIVE, Value).

get_time_predict_total(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_ATOM_TIME_PREDICT_TOTAL , ?STATS_KEYVAL_VAL_IDX).

increment_time_predict_total(StatsEts, Value) ->
    ets:update_counter(StatsEts, ?STATS_ATOM_TIME_PREDICT_TOTAL, Value).

get_memory_peak_usage_train(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_MEMORY_TRAIN_PEAK_USAGE , ?STATS_KEYVAL_VAL_IDX).

update_memory_peak_usage_train(StatsEts, Value) ->
    % get the current peak usage
    CurrentPeak = get_memory_peak_usage_train(StatsEts),
    % update the peak usage if the new value is greater
    NewPeak = max(CurrentPeak, Value),
    ets:update_element(StatsEts, ?STATS_MEMORY_TRAIN_PEAK_USAGE, { ?STATS_KEYVAL_VAL_IDX, NewPeak }).

get_memory_peak_usage_predict(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_MEMORY_PREDICT_PEAK_USAGE , ?STATS_KEYVAL_VAL_IDX).

update_memory_peak_usage_predict(StatsEts, Value) ->
    % get the current peak usage
    CurrentPeak = get_memory_peak_usage_predict(StatsEts),
    % update the peak usage if the new value is greater
    NewPeak = max(CurrentPeak, Value),
    ets:update_element(StatsEts, ?STATS_MEMORY_PREDICT_PEAK_USAGE, { ?STATS_KEYVAL_VAL_IDX, NewPeak }).

get_memory_train_ema_usage(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_MEMORY_TRAIN_EMA_USAGE , ?STATS_KEYVAL_VAL_IDX).

update_memory_train_ema_usage(StatsEts, Value) ->
    % get the current EMA usage
    CurrentEma = get_memory_train_ema_usage(StatsEts),
    % calculate the new EMA usage
    NewEma = ema_calc(CurrentEma, Value),
    ets:update_element(StatsEts, ?STATS_MEMORY_TRAIN_EMA_USAGE, { ?STATS_KEYVAL_VAL_IDX, NewEma }).

get_memory_predict_ema_usage(StatsEts) ->
    ets:lookup_element(StatsEts, ?STATS_MEMORY_PREDICT_EMA_USAGE , ?STATS_KEYVAL_VAL_IDX).

update_memory_predict_ema_usage(StatsEts, Value) ->
    % get the current EMA usage
    CurrentEma = get_memory_predict_ema_usage(StatsEts),
    % calculate the new EMA usage
    NewEma = ema_calc(CurrentEma, Value),
    ets:update_element(StatsEts, ?STATS_MEMORY_PREDICT_EMA_USAGE, { ?STATS_KEYVAL_VAL_IDX, NewEma }). 

update_cpu_util_per_core(StatsEts, Phase) when Phase == train ; Phase == predict ->
    UtilList = query_cpu_util_cores(),
    %% UtilList is a list of tuples {CoreIndex, Util}
    lists:foreach(fun({CoreIndex, Util}) ->
        KeyUtilPhasePerCoreStr = lists:flatten(io_lib:format("cpu_~p_util_core_~p" , [Phase, CoreIndex])),
        KeyUtilPhasePerCoreAtom = list_to_atom(KeyUtilPhasePerCoreStr),
        ets:update_element(StatsEts, KeyUtilPhasePerCoreAtom, { ?STATS_KEYVAL_VAL_IDX, Util })
    end, UtilList).