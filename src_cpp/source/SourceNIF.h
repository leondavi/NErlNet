/*****************************************************
 * Nerlnet Source NIF - Erlang interface (module sourceNIF)
 *
 * Exposed functions (see src_erl/NerlnetApp/src/Source/sourceNIF.erl):
 *
 *   set_source_nif(SourceType, DataType, BatchSize, ArgsStr)
 *       -> {ok, SourceRef} | {error, Reason}                       [dirty IO]
 *   source_start_nif(SourceRef)            -> ok | {error, Reason}  [dirty IO]
 *   source_stop_nif(SourceRef)             -> ok                    [dirty IO]
 *   source_get_batches_nif(SourceRef, MaxBatches, TimeoutMs)
 *       -> {ok, [{Binary, DataType}], more | eos}                   [dirty IO]
 *   source_set_output_nif(SourceRef, DataType, BatchSize) -> ok      (per phase)
 *   source_more_batches_nif(SourceRef)     -> boolean()
 *   source_push_nif(SourceRef, NrlsFramesBinary)
 *       -> {ok, SamplesAccepted} | {error, Reason}
 *   source_info_nif(SourceRef)             -> map()
 *   source_parse_csv_nif(CsvBinary, BatchSize, DataType, OptsStr)
 *       -> {ok, [{Binary, DataType}], SampleSize, NumSamples} | {error, Reason}
 *                                                                   [dirty CPU]
 *   source_drivers_nif()                   -> [binary()]
 *
 * SourceType: csv | camDummy | sensor (atom, string or DC code "0"|"1"|"2").
 * DataType:   float | double | int32 | int16 (legacy layout) or the compact,
 *             quantized float16 | bfloat16 | uint8 | int8 (uint32 dims header).
 * ArgsStr:    "driver=tcp;port=5555;shape=64x64x1" (DC source "args" field).
 *
 * No C++ exception ever crosses the NIF boundary: failures become
 * {error, Reason} (Reason is a binary) or badarg for malformed arguments.
 *****************************************************/
#pragma once

#include <erl_nif.h>

#include <memory>

#include "Source.h"

namespace nerlsource
{

// Erlang resource holding one live source. Destroyed (and its threads
// stopped) when the last Erlang reference is garbage collected.
struct SourceResource
{
    std::shared_ptr<StreamSource> source;
};

} // namespace nerlsource

extern "C"
{
ERL_NIF_TERM set_source_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_start_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_stop_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_get_batches_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_set_output_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_more_batches_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_push_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_info_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_parse_csv_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
ERL_NIF_TERM source_drivers_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[]);
}
