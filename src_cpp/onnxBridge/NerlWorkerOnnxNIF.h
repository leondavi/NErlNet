/*****************************************************
 * Authors: David Leon
 *
 * NerlWorkerOnnxNIF - worker NIFs of nerlOnnxNIF (Erlang API, see nerlOnnxNIF.erl).
 * Same contract as the torch NIFs, so workers of both infrastructures are interchangeable:
 *
 *   new_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)   -> ok | {error, Msg}
 *   test_nerlworker_nif(ModelId, DsType, DsArgs, TrainParams)  -> ok | {error, Msg}  (validate only, not registered)
 *   remove_nerlworker_nif(ModelId)                             -> ok | {error, Msg}
 *   update_nerlworker_train_params_nif(ModelId, Lr, Epochs, Optimizer, OptimizerArgs, Loss) -> ok | {error, Msg}
 *   train_nif(ModelId, Binary, Type)    -> {nerlnif, LossBinary, float, TimeUs} | {nerlnif, nan, TimeUs} | {error, Msg}
 *   predict_nif(ModelId, Binary, Type)  -> {nerlnif, PredBinary, PredType, TimeUs} | {error, Msg}
 *   get_weights_nif(ModelId)            -> {Binary, float} | {error, Msg}
 *   set_weights_nif(ModelId, Binary, Type) -> ok | {error, Msg}
 *   train_accuracy_nif(ModelId)         -> float() | undefined | {error, Msg}
 *       accuracy of the forward pass of the last train step (needs the predictions as the training
 *       model's second output; undefined otherwise and when the task is not a classification)
 *   get_param_count_nif(ModelId)        -> integer() | {error, Msg}
 *   get_distributed_system_train_labels_count_nif(ModelId) -> {Binary, float} | {error, Msg}
 *   save_model_nif(ModelId, Path)       -> ok | {error, Msg}
 *   get_model_info_nif(ModelId)         -> map() | {error, Msg}
 *   get_onnx_info_nif()                 -> map()
 *   inspect_model_nif(Path)             -> map() | {error, Msg}
 *
 * Inference-only workers answer train_nif with
 *   {error, <<"onnx worker is inference-only: provide onnx_training_artifacts with an ORT training build or use infraType torch">>}
 *
 * Model heavy NIFs run on dirty CPU schedulers (see onnxNIF.h), inline and
 * synchronously. TimeUs is the NIF wall time in microseconds (float).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <chrono>

#include <Logger.h>

#include "../common/bridgeController.h"
#include "../common/common_definitions.h"
#include "NerlWorkerOnnx.h"
#include "OnnxRuntimeEnv.h"
#include "onnxNifUtils.h"

namespace nerlnet::onnxbridge::nif
{

namespace detail
{

inline std::shared_ptr<NerlWorkerOnnx> worker_of(ErlNifEnv *env, ERL_NIF_TERM model_id_term)
{
    return BridgeController::GetInstance().getModelPtrAs<NerlWorkerOnnx>(get_model_id(env, model_id_term));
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
        throw OnnxBridgeError("distributed system type must be an integer, got '" + text + "'");
    }
}

inline std::shared_ptr<NerlWorkerOnnx> make_worker(ErlNifEnv *env, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_DS_TYPE, ARG_DS_ARGS, ARG_TRAIN_PARAMS };
    (void)get_model_id(env, argv[ARG_MODEL_ID]);
    const int ds_type = parse_ds_type(env, argv[ARG_DS_TYPE]);
    std::string ds_args = term_to_string(env, argv[ARG_DS_ARGS]);
    TrainParamsMap params = get_params_map(env, argv[ARG_TRAIN_PARAMS]);
    return std::make_shared<NerlWorkerOnnx>(ds_type, std::move(ds_args), std::move(params));
}

inline double elapsed_us(std::chrono::steady_clock::time_point start)
{
    return std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - start).count();
}

/// {Binary, TypeAtom} parts: encodes values with shape as a NerlTensor of type t.
inline ERL_NIF_TERM make_nerltensor(ErlNifEnv *env, const std::vector<float> &values, const Shape &shape, NerlTensorType t)
{
    const NerlDims dims = nerltensor_dims_of(shape);
    return make_binary(env, encoded_size(values.size(), t), [&](unsigned char *dst) { encode_floats(values.data(), values.size(), dims, t, dst); });
}

inline ERL_NIF_TERM make_flat_float_tensor(ErlNifEnv *env, const std::vector<float> &values)
{
    const ERL_NIF_TERM bin = make_nerltensor(env, values, wire_shape_for_flat(values.size(), NerlTensorType::Float), NerlTensorType::Float);
    return enif_make_tuple2(env, bin, make_atom(env, "float"));
}

inline NerlTensorView view_arg(ErlNifEnv *env, const ERL_NIF_TERM argv[], int bin_idx, int type_idx)
{
    const ErlNifBinary bin = get_binary(env, argv[bin_idx]); // malformed terms -> badarg first
    const NerlTensorType type = get_tensor_type(env, argv[type_idx]);
    return view_nerltensor(bin.data, bin.size, type);
}

inline ERL_NIF_TERM value_info_map(ErlNifEnv *env, const OnnxValueInfo &v)
{
    return make_map(env, {{"name", make_binary(env, v.name)},
                          {"type", make_binary(env, onnx_dtype_name(v.elem_type))},
                          {"shape", make_shape_list(env, v.dims)}});
}

} // namespace detail

// ---------------------------------------------------------------------------
// Lifecycle
// ---------------------------------------------------------------------------

static ERL_NIF_TERM new_nerlworker_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "new_nerlworker_nif", [&]() -> ERL_NIF_TERM {
        std::shared_ptr<NerlWorkerOnnx> worker = detail::make_worker(env, argv);
        BridgeController::GetInstance().setData(worker, get_model_id(env, argv[0]));
        return make_ok(env);
    });
}

static ERL_NIF_TERM test_nerlworker_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "test_nerlworker_nif", [&]() -> ERL_NIF_TERM {
        (void)detail::make_worker(env, argv);
        return make_ok(env);
    });
}

static ERL_NIF_TERM remove_nerlworker_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "remove_nerlworker_nif", [&]() -> ERL_NIF_TERM {
        (void)detail::worker_of(env, argv[0]); // only ONNX workers are removed through this module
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
                                                       {ARG_OPTIMIZER, "optimizer"},
                                                       {ARG_OPTIMIZER_ARGS, "optimizer_args"},
                                                       {ARG_LOSS, "loss"}};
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
        const NerlTensorView batch = detail::view_arg(env, argv, ARG_TENSOR, ARG_TYPE);
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        if (!worker->trainable()) return make_nif_error(env, INFERENCE_ONLY_MSG); // exact message, no NIF prefix
        const NerlWorkerOnnx::TrainResult result = worker->train_batch(batch);
        const ERL_NIF_TERM nerlnif = make_atom(env, NERLNIF_ATOM_STR);
        if (!result.finite)
        {
            return enif_make_tuple3(env, nerlnif, make_atom(env, NERLNIF_NAN_ATOM_STR), enif_make_double(env, detail::elapsed_us(start)));
        }
        const ERL_NIF_TERM loss = detail::make_nerltensor(env, {result.loss}, {1}, NerlTensorType::Float);
        return enif_make_tuple4(env, nerlnif, loss, make_atom(env, "float"), enif_make_double(env, detail::elapsed_us(start)));
    });
}

static ERL_NIF_TERM predict_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_TENSOR, ARG_TYPE };
    return guard(env, "predict_nif", [&]() -> ERL_NIF_TERM {
        const auto start = std::chrono::steady_clock::now();
        const NerlTensorView batch = detail::view_arg(env, argv, ARG_TENSOR, ARG_TYPE);
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        const OnnxRunResult prediction = worker->predict_batch(batch);
        const NerlTensorType out_type = worker->prediction_type();
        const ERL_NIF_TERM pred = detail::make_nerltensor(env, prediction.values, prediction.shape, out_type);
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
        return detail::make_flat_float_tensor(env, detail::worker_of(env, argv[0])->get_weights());
    });
}

static ERL_NIF_TERM set_weights_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    enum { ARG_MODEL_ID, ARG_TENSOR, ARG_TYPE };
    return guard(env, "set_weights_nif", [&]() -> ERL_NIF_TERM {
        const NerlTensorView weights = detail::view_arg(env, argv, ARG_TENSOR, ARG_TYPE);
        auto worker = detail::worker_of(env, argv[ARG_MODEL_ID]);
        std::vector<float> values(weights.num_elements);
        convert_elements(weights.data, weights.type, weights.num_elements, onnx_type_of(NerlTensorType::Float), 1.0,
                         reinterpret_cast<unsigned char *>(values.data()));
        worker->set_weights(values);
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
        if (counts->empty()) throw OnnxBridgeError("no label counts: train a batch first (distributed system type 3 / 4 only)");
        std::vector<float> values(counts->begin(), counts->end());
        return detail::make_flat_float_tensor(env, values);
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

static ERL_NIF_TERM get_model_info_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "get_model_info_nif", [&]() -> ERL_NIF_TERM {
        const NerlWorkerOnnx::Info i = detail::worker_of(env, argv[0])->info();
        return make_map(env, {{"kind", make_binary(env, i.kind)},
                              {"execution_provider", make_binary(env, i.execution_provider)},
                              {"model_path", make_binary(env, i.model_path)},
                              {"model_dtype", make_binary(env, i.model_dtype_policy)},
                              {"fp16_variant", make_bool(env, i.fp16_variant)},
                              {"trainable", make_bool(env, i.trainable)},
                              {"input_name", make_binary(env, i.input_name)},
                              {"input_type", make_binary(env, i.input_type)},
                              {"input_shape", make_shape_list(env, i.input_shape)},
                              {"output_name", make_binary(env, i.output_name)},
                              {"output_type", make_binary(env, i.output_type)},
                              {"output_shape", make_shape_list(env, i.output_shape)},
                              {"opset", enif_make_int64(env, i.opset)},
                              {"ir_version", enif_make_int64(env, i.ir_version)},
                              {"producer", make_binary(env, i.producer)},
                              {"param_count", enif_make_int64(env, i.param_count)},
                              {"weights_count", enif_make_int64(env, i.weights_count)}});
    });
}

static ERL_NIF_TERM get_onnx_info_nif(ErlNifEnv *env, int, const ERL_NIF_TERM[])
{
    return guard(env, "get_onnx_info_nif", [&]() -> ERL_NIF_TERM {
        return make_map(env, {{"version", make_binary(env, ort_version())},
                              {"api_version", enif_make_int(env, ORT_API_VERSION)},
                              {"providers", make_string_list(env, available_providers())},
                              {"training_api", make_bool(env, training_api_available())},
                              {"training_compiled", make_bool(env, NERL_ONNX_TRAINING != 0)}});
    });
}

static ERL_NIF_TERM inspect_model_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "inspect_model_nif", [&]() -> ERL_NIF_TERM {
        const OnnxModelInfo m = read_onnx_model(term_to_string(env, argv[0]), false);
        std::vector<ERL_NIF_TERM> inputs, outputs;
        for (const auto &v : m.inputs) inputs.push_back(detail::value_info_map(env, v));
        for (const auto &v : m.outputs) outputs.push_back(detail::value_info_map(env, v));
        return make_map(env, {{"ir_version", enif_make_int64(env, m.ir_version)},
                              {"opset", enif_make_int64(env, m.default_opset())},
                              {"producer", make_binary(env, m.producer_name)},
                              {"inputs", enif_make_list_from_array(env, inputs.data(), static_cast<unsigned>(inputs.size()))},
                              {"outputs", enif_make_list_from_array(env, outputs.data(), static_cast<unsigned>(outputs.size()))},
                              {"initializers", enif_make_uint64(env, m.initializers.size())},
                              {"weights_count", enif_make_uint64(env, m.floating_initializer_elements())}});
    });
}

static ERL_NIF_TERM print_tensor_nif(ErlNifEnv *env, int, const ERL_NIF_TERM argv[])
{
    return guard(env, "printTensor", [&]() -> ERL_NIF_TERM {
        const NerlTensorView t = detail::view_arg(env, argv, 0, 1);
        std::vector<float> values(t.num_elements);
        convert_elements(t.data, t.type, t.num_elements, onnx_type_of(NerlTensorType::Float), 1.0,
                         reinterpret_cast<unsigned char *>(values.data()));
        std::ostringstream oss;
        oss << "NerlTensor<" << nerltensor::tensor_type_name(t.type) << "> dims [" << t.dims[0] << ", " << t.dims[1] << ", " << t.dims[2]
            << "]:";
        const size_t shown = std::min<size_t>(values.size(), 64);
        for (size_t i = 0; i < shown; i++) oss << (i % static_cast<size_t>(std::max<uint32_t>(t.dims[1], 1)) == 0 ? "\n  " : " ") << values[i];
        if (shown < values.size()) oss << "\n  ... (" << values.size() - shown << " more)";
        LogInfo << oss.str() << std::endl;
        return make_ok(env);
    });
}

} // namespace nerlnet::onnxbridge::nif
