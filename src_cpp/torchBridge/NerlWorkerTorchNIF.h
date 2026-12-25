/*****************************************************
 * Authors: David Leon
 *
 * NerlWorkerTorchNIF - worker NIFs of nerlTorchNIF (Erlang API, see nerlTorchNIF.erl).
 *
 *   new_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)   -> ok | {error, Msg}
 *   test_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)  -> ok | {error, Msg}  (validate only, not registered)
 *   remove_nerlworker_nif(ModelId)                             -> ok | {error, Msg}
 *   update_nerlworker_train_params_nif(ModelId, Lr, Epochs, Optimizer, OptimizerArgs, Loss) -> ok | {error, Msg}
 *   train_nif(ModelId, Binary, Type)    -> {nerlnif, LossBinary, float, TimeUs} | {nerlnif, nan, TimeUs} | {error, Msg}
 *   predict_nif(ModelId, Binary, Type)  -> {nerlnif, PredBinary, PredType, TimeUs} | {error, Msg}
 *   get_weights_nif(ModelId)            -> {Binary, float} | {error, Msg}
 *   set_weights_nif(ModelId, Binary, Type) -> ok | {error, Msg}
 *   set_fedprox_anchor_nif(ModelId, Binary, Type) -> ok | {error, Msg}  (FedProx w_global, model unchanged)
 *   train_accuracy_nif(ModelId)         -> float() | undefined | {error, Msg}
 *       accuracy of the forward pass of the last reported train loss (undefined: not a classification)
 *   get_param_count_nif(ModelId)        -> integer() | {error, Msg}
 *   save_model_nif(ModelId, Path)       -> ok | {error, Msg}
 *   load_model_nif(ModelId, Path)       -> ok | {error, Msg}
 *   get_model_info_nif(ModelId)         -> map() | {error, Msg}
 *       #{kind, device, dtype, model_dtype, optimizer, loss, lr, lr_scheduler, optimizer_steps,
 *         scheduler_steps, param_count, weights_count, layers, output_shape}
 *   get_distributed_system_train_labels_count_nif(ModelId) -> {Binary, float} | {error, Msg}
 *   get_torch_info_nif()                -> map()
 *
 * Model heavy NIFs run on dirty CPU schedulers (see torchNIF.h), inline and
 * synchronously: the results are returned directly (no threads, no messages).
 * TimeUs is the NIF wall time in microseconds (float).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <chrono>

#include "../common/bridgeController.h"
#include "../common/common_definitions.h"
#include "NerlWorkerTorch.h"
#include "TorchDevice.h"
#include "TorchTensorCodec.h"
#include "torchNifUtils.h"

namespace nerlnet::torchbridge::nif
{

namespace detail
{

inline std::shared_ptr<NerlWorkerTorch> worker_of(ErlNifEnv *env, ERL_NIF_TERM model_id_term)
{
    return BridgeController::GetInstance().getModelPtrAs<NerlWorkerTorch>(get_model_id(env, model_id_term));
}

inline int parse_ds_type(ErlNifEnv *env, ERL_NIF_TERM term)
{
    const std::string text = term_to_string(env, term);
    if (text.empty() || text == "none") return 0;
    try
    {
        return std::stoi(text);
    }
    catch (const std::exception &)
    {
        throw TorchBridgeError("distributed system type must be an integer, got '" + text + "'");
    }
}

inline std::shared_ptr<NerlWorkerTorch> make_worker(ErlNifEnv *env, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_DS_TYPE, ARG_DS_ARGS, ARG_TRAIN_PARAMS };
    (void)get_model_id(env, argv[ARG_MODEL_ID]);
    const int ds_type = parse_ds_type(env, argv[ARG_DS_TYPE]);
    std::string ds_args = term_to_string(env, argv[ARG_DS_ARGS]);
    TrainParamsMap params = get_params_map(env, argv[ARG_TRAIN_PARAMS]);
    return std::make_shared<NerlWorkerTorch>(ds_type, std::move(ds_args), std::move(params));
}

inline double elapsed_us(std::chrono::steady_clock::time_point start)
{
    return std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - start).count();
}

inline ERL_NIF_TERM make_nerltensor(ErlNifEnv *env, const TorchTensor &tensor, NerlTensorType type)
{
    return make_binary(env, encoded_nerltensor_size(tensor, type), [&](unsigned char *dst) { encode_nerltensor(tensor, type, dst); });
}

inline ERL_NIF_TERM make_shape_list(ErlNifEnv *env, const std::vector<int64_t> &shape)
{
    std::vector<ERL_NIF_TERM> items;
    for (int64_t d : shape) items.push_back(enif_make_int64(env, d));
    return enif_make_list_from_array(env, items.data(), static_cast<unsigned>(items.size()));
}

inline ERL_NIF_TERM make_map(ErlNifEnv *env, const std::vector<std::pair<const char *, ERL_NIF_TERM>> &entries)
{
    std::vector<ERL_NIF_TERM> keys, values;
    for (const auto &e : entries)
    {
        keys.push_back(make_atom(env, e.first));
        values.push_back(e.second);
    }
    ERL_NIF_TERM map;
    enif_make_map_from_arrays(env, keys.data(), values.data(), keys.size(), &map);
    return map;
}

inline ERL_NIF_TERM make_bool(ErlNifEnv *env, bool value) { return make_atom(env, value ? "true" : "false"); }

} // namespace detail

// ---------------------------------------------------------------------------
// Lifecycle
// ---------------------------------------------------------------------------

static ERL_NIF_TERM new_nerlworker_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "new_nerlworker_nif", [&]() -> ERL_NIF_TERM {
        std::shared_ptr<NerlWorkerTorch> worker = detail::make_worker(env, argv);
        BridgeController::GetInstance().setData(worker, get_model_id(env, argv[0]));
        return make_ok(env);
    });
}

static ERL_NIF_TERM test_nerlworker_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    // Builds and shape checks the worker, then drops it (nothing is registered).
    return guard(env, "test_nerlworker_nif", [&]() -> ERL_NIF_TERM {
        (void)detail::make_worker(env, argv);
        return make_ok(env);
    });
}

static ERL_NIF_TERM remove_nerlworker_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "remove_nerlworker_nif", [&]() -> ERL_NIF_TERM {
        (void)detail::worker_of(env, argv[0]); // only libtorch workers are removed through this module
        BridgeController::GetInstance().deleteModel(get_model_id(env, argv[0]));
        return make_ok(env);
    });
}

static ERL_NIF_TERM update_nerlworker_train_params_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_LR, ARG_EPOCHS, ARG_OPTIMIZER, ARG_OPTIMIZER_ARGS, ARG_LOSS };
    return guard(env, "update_nerlworker_train_params_nif", [&]() -> ERL_NIF_TERM {
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        TrainParamsMap updates;
        const std::pair<int, const char *> fields[] = {{ARG_LR, param::LEARNING_RATE},
                                                       {ARG_EPOCHS, param::EPOCHS},
                                                       {ARG_OPTIMIZER, param::OPTIMIZER},
                                                       {ARG_OPTIMIZER_ARGS, param::OPTIMIZER_ARGS},
                                                       {ARG_LOSS, param::LOSS}};
        for (const auto &field : fields)
        {
            const std::string value = term_to_string(env, argv[field.first]);
            if (!value.empty() && value != "undefined") updates[field.second] = value; // "" keeps the current value
        }
        worker->update_train_params(updates);
        return make_ok(env);
    });
}

// ---------------------------------------------------------------------------
// Train / predict
// ---------------------------------------------------------------------------

static ERL_NIF_TERM train_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_TENSOR, ARG_TYPE };
    return guard(env, "train_nif", [&]() -> ERL_NIF_TERM {
        const auto start = std::chrono::steady_clock::now();
        const ErlNifBinary bin = get_binary(env, argv[ARG_TENSOR]); // malformed terms -> badarg first
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        // Zero-copy view: valid for this call only (the worker keeps no reference to it).
        const DecodedNerlTensor batch = decode_nerltensor(bin.data, bin.size, type);
        const NerlWorkerTorch::TrainResult result = worker->train_batch(batch.tensor);
        const ERL_NIF_TERM nerlnif = make_atom(env, NERLNIF_ATOM_STR);
        if (!result.finite)
        {
            return enif_make_tuple3(env, nerlnif, make_atom(env, NERLNIF_NAN_ATOM_STR), enif_make_double(env, detail::elapsed_us(start)));
        }
        const ERL_NIF_TERM loss = detail::make_nerltensor(env, torch::tensor({result.loss}, torch::kFloat), NerlTensorType::Float);
        return enif_make_tuple4(env, nerlnif, loss, make_atom(env, "float"), enif_make_double(env, detail::elapsed_us(start)));
    });
}

static ERL_NIF_TERM predict_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_TENSOR, ARG_TYPE };
    return guard(env, "predict_nif", [&]() -> ERL_NIF_TERM {
        const auto start = std::chrono::steady_clock::now();
        const ErlNifBinary bin = get_binary(env, argv[ARG_TENSOR]); // malformed terms -> badarg first
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        const DecodedNerlTensor batch = decode_nerltensor(bin.data, bin.size, type);
        const TorchTensor prediction = worker->predict_batch(batch.tensor);
        const NerlTensorType out_type = worker->prediction_type(type);
        const ERL_NIF_TERM pred = detail::make_nerltensor(env, prediction, out_type);
        return enif_make_tuple4(env, make_atom(env, NERLNIF_ATOM_STR), pred, make_atom(env, nerltensor::tensor_type_name(out_type)),
                                enif_make_double(env, detail::elapsed_us(start)));
    });
}

// ---------------------------------------------------------------------------
// Federated learning
// ---------------------------------------------------------------------------

static ERL_NIF_TERM get_weights_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "get_weights_nif", [&]() -> ERL_NIF_TERM {
        auto worker = detail::worker_of(env, argv[0]);
        const TorchTensor flat = worker->get_weights();
        const TorchTensor wire = flat.reshape(wire_shape_for_flat(flat.numel(), NerlTensorType::Float));
        return enif_make_tuple2(env, detail::make_nerltensor(env, wire, NerlTensorType::Float), make_atom(env, "float"));
    });
}

static ERL_NIF_TERM set_weights_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_TENSOR, ARG_TYPE };
    return guard(env, "set_weights_nif", [&]() -> ERL_NIF_TERM {
        const ErlNifBinary bin = get_binary(env, argv[ARG_TENSOR]); // malformed terms -> badarg first
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        worker->set_weights(decode_nerltensor(bin.data, bin.size, type).tensor);
        return make_ok(env);
    });
}

static ERL_NIF_TERM set_fedprox_anchor_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_TENSOR, ARG_TYPE };
    return guard(env, "set_fedprox_anchor_nif", [&]() -> ERL_NIF_TERM {
        const ErlNifBinary bin = get_binary(env, argv[ARG_TENSOR]); // malformed terms -> badarg first
        const NerlTensorType type = get_tensor_type(env, argv[ARG_TYPE]);
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        worker->set_fedprox_anchor(decode_nerltensor(bin.data, bin.size, type).tensor);
        return make_ok(env);
    });
}

static ERL_NIF_TERM train_accuracy_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "train_accuracy_nif", [&]() -> ERL_NIF_TERM {
        const std::optional<double> accuracy = detail::worker_of(env, argv[0])->last_train_accuracy();
        return accuracy ? enif_make_double(env, *accuracy) : make_atom(env, "undefined");
    });
}

static ERL_NIF_TERM get_param_count_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "get_param_count_nif", [&]() -> ERL_NIF_TERM {
        return enif_make_int64(env, detail::worker_of(env, argv[0])->param_count());
    });
}

static ERL_NIF_TERM get_distributed_system_train_labels_count_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "get_distributed_system_train_labels_count_nif", [&]() -> ERL_NIF_TERM {
        auto counts = detail::worker_of(env, argv[0])->get_distributed_system_train_labels_count();
        if (counts->empty())
        {
            throw TorchBridgeError("no label counts: train a batch first (distributed system type 3 / 4 only)");
        }
        std::vector<float> values(counts->begin(), counts->end());
        const TorchTensor tensor = torch::tensor(values, torch::kFloat);
        return enif_make_tuple2(env, detail::make_nerltensor(env, tensor, NerlTensorType::Float), make_atom(env, "float"));
    });
}

// ---------------------------------------------------------------------------
// Checkpoints / introspection
// ---------------------------------------------------------------------------

static ERL_NIF_TERM save_model_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "save_model_nif", [&]() -> ERL_NIF_TERM {
        auto worker = detail::worker_of(env, argv[0]);
        worker->save_model(term_to_string(env, argv[1]));
        return make_ok(env);
    });
}

static ERL_NIF_TERM load_model_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "load_model_nif", [&]() -> ERL_NIF_TERM {
        auto worker = detail::worker_of(env, argv[0]);
        worker->load_model(term_to_string(env, argv[1]));
        return make_ok(env);
    });
}

static ERL_NIF_TERM get_model_info_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "get_model_info_nif", [&]() -> ERL_NIF_TERM {
        const NerlWorkerTorch::Info i = detail::worker_of(env, argv[0])->info();
        return detail::make_map(env, {{"kind", make_binary(env, i.kind)},
                                      {"device", make_binary(env, i.device)},
                                      {"dtype", make_binary(env, i.dtype)},
                                      {"model_dtype", make_binary(env, i.model_dtype_policy)},
                                      {"optimizer", make_binary(env, i.optimizer)},
                                      {"loss", make_binary(env, i.loss)},
                                      {"lr", enif_make_double(env, i.lr)},
                                      {"lr_scheduler", make_binary(env, i.lr_scheduler)},
                                      {"fedprox_mu", enif_make_double(env, i.fedprox_mu)},
                                      {"optimizer_steps", enif_make_int64(env, i.optimizer_steps)},
                                      {"scheduler_steps", enif_make_int64(env, i.scheduler_steps)},
                                      {"param_count", enif_make_int64(env, i.param_count)},
                                      {"weights_count", enif_make_int64(env, i.weights_count)},
                                      {"layers", enif_make_uint64(env, i.layers)},
                                      {"output_shape", detail::make_shape_list(env, i.output_shape)}});
    });
}

static ERL_NIF_TERM get_torch_info_nif(ErlNifEnv *env, int, const ERL_NIF_TERM[])
{
    return guard(env, "get_torch_info_nif", [&]() -> ERL_NIF_TERM {
        return detail::make_map(env, {{"version", make_binary(env, torch_version())},
                                      {"cuda", detail::make_bool(env, cuda_available())},
                                      {"cuda_devices", enif_make_int64(env, cuda_device_count())},
                                      {"mps", detail::make_bool(env, mps_available())},
                                      {"num_threads", enif_make_int(env, at::get_num_threads())},
                                      {"num_interop_threads", enif_make_int(env, at::get_num_interop_threads())}});
    });
}

} // namespace nerlnet::torchbridge::nif
