/*****************************************************
 * Nerlnet Source NIF - implementation
 * See SourceNIF.h for the Erlang-facing API.
 *****************************************************/
#include "SourceNIF.h"

#include <cstring>
#include <string>
#include <vector>

#include "nifpp.h"

using namespace nerlsource;

namespace
{

// ---------------------------------------------------------------------------
// Term helpers
// ---------------------------------------------------------------------------
ERL_NIF_TERM make_atom(ErlNifEnv *env, const char *name)
{
    ERL_NIF_TERM atom;
    if (enif_make_existing_atom(env, name, &atom, ERL_NIF_LATIN1)) return atom;
    return enif_make_atom(env, name);
}

ERL_NIF_TERM make_binary_str(ErlNifEnv *env, const std::string &s)
{
    ERL_NIF_TERM term;
    unsigned char *buf = enif_make_new_binary(env, s.size(), &term);
    if (!s.empty()) std::memcpy(buf, s.data(), s.size());
    return term;
}

ERL_NIF_TERM make_error(ErlNifEnv *env, const std::string &reason)
{
    return enif_make_tuple2(env, make_atom(env, "error"), make_binary_str(env, reason));
}

ERL_NIF_TERM make_ok(ErlNifEnv *env, ERL_NIF_TERM value)
{
    return enif_make_tuple2(env, make_atom(env, "ok"), value);
}

// Accepts an atom, a binary or a charlist (Erlang string).
bool get_text(ErlNifEnv *env, ERL_NIF_TERM term, std::string &out)
{
    unsigned len = 0;
    if (enif_get_atom_length(env, term, &len, ERL_NIF_LATIN1))
    {
        std::vector<char> buf(len + 1);
        if (!enif_get_atom(env, term, buf.data(), len + 1, ERL_NIF_LATIN1)) return false;
        out.assign(buf.data(), len);
        return true;
    }
    ErlNifBinary bin;
    if (enif_inspect_binary(env, term, &bin))
    {
        out.assign(reinterpret_cast<const char *>(bin.data), bin.size);
        return true;
    }
    if (enif_is_list(env, term))
    {
        // iolists (charlists, nested lists of binaries) are accepted
        if (!enif_inspect_iolist_as_binary(env, term, &bin)) return false;
        out.assign(reinterpret_cast<const char *>(bin.data), bin.size);
        return true;
    }
    return false;
}

bool get_positive(ErlNifEnv *env, ERL_NIF_TERM term, long &out)
{
    if (enif_get_long(env, term, &out) && out > 0) return true;
    std::string s;
    if (get_text(env, term, s)) // DC values arrive as strings, e.g. "10"
    {
        char *end = nullptr;
        out = std::strtol(s.c_str(), &end, 10);
        return end != s.c_str() && *end == '\0' && out > 0;
    }
    return false;
}

ERL_NIF_TERM make_batch_list(ErlNifEnv *env, std::vector<EncodedBatch> &batches, NerlTensorType type)
{
    const ERL_NIF_TERM type_atom = make_atom(env, tensor_type_name(type));
    std::vector<ERL_NIF_TERM> items;
    items.reserve(batches.size());
    for (auto &b : batches)
    {
        ERL_NIF_TERM bin_term;
        unsigned char *dst = enif_make_new_binary(env, b.bin.size(), &bin_term);
        std::memcpy(dst, b.bin.data(), b.bin.size());
        items.push_back(enif_make_tuple2(env, bin_term, type_atom));
    }
    return enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size()));
}

bool get_source(ErlNifEnv *env, ERL_NIF_TERM term, std::shared_ptr<StreamSource> &out)
{
    nifpp::resource_ptr<SourceResource> res;
    if (!nifpp::get(env, term, res) || !res->source) return false;
    out = res->source;
    return true;
}

// Every NIF body runs inside this guard: no exception may reach the VM.
template <typename F>
ERL_NIF_TERM guarded(ErlNifEnv *env, F &&body)
{
    try
    {
        return body();
    }
    catch (const nifpp::badarg &)
    {
        return enif_make_badarg(env);
    }
    catch (const std::exception &e)
    {
        return make_error(env, e.what());
    }
    catch (...)
    {
        return make_error(env, "unknown C++ exception in sourceNIF");
    }
}

} // namespace

// ===========================================================================
// NIFs
// ===========================================================================
extern "C"
{

ERL_NIF_TERM set_source_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    enum { ARG_SOURCE_TYPE, ARG_DATA_TYPE, ARG_BATCH_SIZE, ARG_CUSTOM_PARAMS_STR };
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::string source_type, data_type, params_str;
        long batch_size = 0;
        if (!get_text(env, argv[ARG_SOURCE_TYPE], source_type) || !get_text(env, argv[ARG_DATA_TYPE], data_type) ||
            !get_positive(env, argv[ARG_BATCH_SIZE], batch_size) || !get_text(env, argv[ARG_CUSTOM_PARAMS_STR], params_str))
            return enif_make_badarg(env);

        SourceConfig cfg;
        cfg.source_type = source_type;
        cfg.tensor_type = tensor_type_from_string(data_type);
        cfg.batch_size = static_cast<size_t>(batch_size);
        cfg.params.parse(params_str);
        cfg.driver = resolve_driver(source_type, cfg.params);

        auto res = nifpp::construct_resource<SourceResource>();
        res->source = std::make_shared<StreamSource>(std::move(cfg));
        return make_ok(env, nifpp::make(env, res));
    });
}

ERL_NIF_TERM source_start_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::shared_ptr<StreamSource> src;
        if (!get_source(env, argv[0], src)) return enif_make_badarg(env);
        src->start();
        return make_atom(env, "ok");
    });
}

ERL_NIF_TERM source_stop_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::shared_ptr<StreamSource> src;
        if (!get_source(env, argv[0], src)) return enif_make_badarg(env);
        src->stop();
        return make_atom(env, "ok");
    });
}

ERL_NIF_TERM source_get_batches_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    enum { ARG_SOURCE, ARG_MAX_BATCHES, ARG_TIMEOUT_MS };
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::shared_ptr<StreamSource> src;
        long max_batches = 0;
        int timeout_ms = 0;
        if (!get_source(env, argv[ARG_SOURCE], src) || !enif_get_long(env, argv[ARG_MAX_BATCHES], &max_batches) ||
            max_batches <= 0 || !enif_get_int(env, argv[ARG_TIMEOUT_MS], &timeout_ms))
            return enif_make_badarg(env);
        // Bounded wait: this runs on a dirty IO scheduler, never block forever.
        timeout_ms = std::min(std::max(timeout_ms, 0), 60000);
        auto batches = src->fetch_batches(static_cast<size_t>(max_batches), timeout_ms);
        ERL_NIF_TERM list = make_batch_list(env, batches, src->config().tensor_type);
        ERL_NIF_TERM status = make_atom(env, src->more() ? "more" : "eos");
        return enif_make_tuple3(env, make_atom(env, "ok"), list, status);
    });
}

ERL_NIF_TERM source_set_output_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    enum { ARG_SOURCE, ARG_DATA_TYPE, ARG_BATCH_SIZE };
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::shared_ptr<StreamSource> src;
        std::string data_type;
        long batch_size = 0;
        if (!get_source(env, argv[ARG_SOURCE], src) || !get_text(env, argv[ARG_DATA_TYPE], data_type) ||
            !get_positive(env, argv[ARG_BATCH_SIZE], batch_size))
            return enif_make_badarg(env);
        src->set_output(tensor_type_from_string(data_type), static_cast<size_t>(batch_size));
        return make_atom(env, "ok");
    });
}

ERL_NIF_TERM source_more_batches_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::shared_ptr<StreamSource> src;
        if (!get_source(env, argv[0], src)) return enif_make_badarg(env);
        return make_atom(env, src->more() ? "true" : "false");
    });
}

ERL_NIF_TERM source_push_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::shared_ptr<StreamSource> src;
        ErlNifBinary bin;
        if (!get_source(env, argv[0], src) || !enif_inspect_binary(env, argv[1], &bin)) return enif_make_badarg(env);
        size_t n = src->push_frames(bin.data, bin.size);
        return make_ok(env, enif_make_uint64(env, n));
    });
}

ERL_NIF_TERM source_info_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    return guarded(env, [&]() -> ERL_NIF_TERM {
        std::shared_ptr<StreamSource> src;
        if (!get_source(env, argv[0], src)) return enif_make_badarg(env);
        SourceStats s = src->stats();
        std::vector<ERL_NIF_TERM> dims;
        for (uint32_t d : s.shape) dims.push_back(enif_make_uint(env, d));

        ERL_NIF_TERM map = enif_make_new_map(env);
        auto put = [&](const char *key, ERL_NIF_TERM value) { enif_make_map_put(env, map, make_atom(env, key), value, &map); };
        put("driver", make_binary_str(env, s.driver));
        put("sample_size", enif_make_uint64(env, s.sample_size));
        put("shape", enif_make_list_from_array(env, dims.data(), static_cast<unsigned>(dims.size())));
        put("batch_size", enif_make_uint64(env, s.batch_size));
        put("data_type", make_atom(env, s.tensor_type.c_str()));
        put("running", make_atom(env, s.running ? "true" : "false"));
        put("end_of_stream", make_atom(env, s.end_of_stream ? "true" : "false"));
        put("samples_received", enif_make_uint64(env, s.samples_received));
        put("samples_dropped", enif_make_uint64(env, s.samples_dropped));
        put("batches_emitted", enif_make_uint64(env, s.batches_emitted));
        put("frames_rejected", enif_make_uint64(env, s.frames_rejected));
        put("buffered_samples", enif_make_uint64(env, s.buffered_samples));
        put("last_error", make_binary_str(env, s.last_error));
        return map;
    });
}

ERL_NIF_TERM source_parse_csv_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM argv[])
{
    enum { ARG_CSV, ARG_BATCH_SIZE, ARG_DATA_TYPE, ARG_OPTS };
    return guarded(env, [&]() -> ERL_NIF_TERM {
        ErlNifBinary csv;
        long batch_size = 0;
        std::string data_type, opts_str;
        if (!enif_inspect_iolist_as_binary(env, argv[ARG_CSV], &csv) || !get_positive(env, argv[ARG_BATCH_SIZE], batch_size) ||
            !get_text(env, argv[ARG_DATA_TYPE], data_type) || !get_text(env, argv[ARG_OPTS], opts_str))
            return enif_make_badarg(env);

        const NerlTensorType type = tensor_type_from_string(data_type);
        SourceParams opts(opts_str);
        CsvParseOptions po;
        po.skip_header = opts.get_bool("skip_header", false);
        const std::string delim = opts.get("delimiter", ",");
        po.delimiter = delim.empty() ? ',' : delim[0];

        CsvMatrix m = parse_csv(reinterpret_cast<const char *>(csv.data), csv.size, po);
        if (m.rows == 0) return make_error(env, "CSV contains no data rows");

        const size_t bs = static_cast<size_t>(batch_size);
        const ERL_NIF_TERM type_atom = make_atom(env, tensor_type_name(type));
        std::vector<ERL_NIF_TERM> items;
        items.reserve((m.rows + bs - 1) / bs);
        for (size_t r = 0; r < m.rows; r += bs)
        {
            const size_t end = std::min(m.rows, r + bs);
            const size_t n = end - r;
            std::vector<unsigned char> enc = encode_csv_rows(m, r, end, type);
            ERL_NIF_TERM bin_term;
            unsigned char *dst = enif_make_new_binary(env, enc.size(), &bin_term);
            std::memcpy(dst, enc.data(), enc.size());
            items.push_back(enif_make_tuple2(env, bin_term, type_atom));
        }
        ERL_NIF_TERM list = enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size()));
        return enif_make_tuple4(env, make_atom(env, "ok"), list, enif_make_uint64(env, m.cols), enif_make_uint64(env, m.rows));
    });
}

ERL_NIF_TERM source_drivers_nif(ErlNifEnv *env, int /*argc*/, const ERL_NIF_TERM /*argv*/[])
{
    std::vector<ERL_NIF_TERM> names;
    for (const auto &n : available_drivers()) names.push_back(make_binary_str(env, n));
    return enif_make_list_from_array(env, names.data(), static_cast<unsigned>(names.size()));
}

} // extern "C"

// ===========================================================================
// Registration
// ===========================================================================
static ErlNifFunc nif_funcs[] = {
    {"set_source_nif", 4, set_source_nif, ERL_NIF_DIRTY_JOB_IO_BOUND},
    {"source_start_nif", 1, source_start_nif, ERL_NIF_DIRTY_JOB_IO_BOUND},
    {"source_stop_nif", 1, source_stop_nif, ERL_NIF_DIRTY_JOB_IO_BOUND},
    {"source_get_batches_nif", 3, source_get_batches_nif, ERL_NIF_DIRTY_JOB_IO_BOUND},
    {"source_set_output_nif", 3, source_set_output_nif, 0},
    {"source_more_batches_nif", 1, source_more_batches_nif, 0},
    {"source_push_nif", 2, source_push_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"source_info_nif", 1, source_info_nif, 0},
    {"source_parse_csv_nif", 4, source_parse_csv_nif, ERL_NIF_DIRTY_JOB_CPU_BOUND},
    {"source_drivers_nif", 0, source_drivers_nif, 0},
};

static int load(ErlNifEnv *env, void ** /*priv*/, ERL_NIF_TERM /*load_info*/)
{
    return nifpp::register_resource<SourceResource>(env, nullptr, "nerlnet_source") ? 0 : -1;
}

static int upgrade(ErlNifEnv *env, void ** /*priv*/, void ** /*old_priv*/, ERL_NIF_TERM /*load_info*/)
{
    return nifpp::register_resource<SourceResource>(env, nullptr, "nerlnet_source") ? 0 : -1;
}

ERL_NIF_INIT(sourceNIF, nif_funcs, load, NULL, upgrade, NULL)
