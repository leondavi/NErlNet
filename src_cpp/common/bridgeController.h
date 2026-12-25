/*****************************************************
 * Authors: David Leon
 *
 * BridgeController - process wide registry of NerlWorkers (model id -> worker).
 * Thread safe: NIFs run concurrently on (dirty) schedulers, so every access is
 * guarded by a shared_mutex (shared for lookups, exclusive for insert/erase).
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#pragma once

#include <memory>
#include <mutex>
#include <shared_mutex>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <vector>

#include <nifpp.h>

#include "nerlWorker.h"

namespace nerlnet
{

// Neural network manager singleton
class BridgeController
{
protected:
    BridgeController() = default;
    ~BridgeController() = default;

    std::unordered_map<unsigned long, std::shared_ptr<NerlWorker>> _MidNumModel; // model id -> worker
    mutable std::shared_mutex _mutex;

public:
    BridgeController(const BridgeController &other) = delete;   // Singletons should not be cloneable
    void operator=(const BridgeController &) = delete;          // Singletons should not be assignable

    /**
     * Never destroyed: the VM halts with exit(), which runs static destructors while dirty schedulers
     * may still be inside a NIF of a registered worker, and possibly after the statics of libtorch /
     * ONNX Runtime (device allocators, Env) are gone. Destroying the registry there would free models
     * under a live lookup or call into a torn down runtime; leaving it to the OS is safe. On a clean
     * stop the initiator removes every model before the VM exits (release_native_models).
     */
    static BridgeController &GetInstance()
    {
        static BridgeController *instance = new BridgeController();
        return *instance;
    }

    /// Returns the worker of model id mid, or nullptr when no such model exists (no phantom entries).
    std::shared_ptr<NerlWorker> getModelPtr(unsigned long mid) const
    {
        std::shared_lock<std::shared_mutex> lock(_mutex);
        auto it = _MidNumModel.find(mid);
        return it == _MidNumModel.end() ? nullptr : it->second;
    }

    /**
     * Returns the worker of model id mid cast to WorkerType.
     * Throws std::invalid_argument if the model does not exist or has another type.
     */
    template <typename WorkerType>
    std::shared_ptr<WorkerType> getModelPtrAs(unsigned long mid) const
    {
        std::shared_ptr<NerlWorker> worker = getModelPtr(mid);
        if (!worker)
        {
            throw std::invalid_argument("model id " + std::to_string(mid) + " does not exist");
        }
        std::shared_ptr<WorkerType> typed = std::dynamic_pointer_cast<WorkerType>(worker);
        if (!typed)
        {
            throw std::invalid_argument("model id " + std::to_string(mid) + " belongs to another infrastructure");
        }
        return typed;
    }

    void get_models_ids_list(std::vector<unsigned long> &output_vec) const
    {
        std::shared_lock<std::shared_mutex> lock(_mutex);
        output_vec.reserve(output_vec.size() + _MidNumModel.size());
        for (const auto &entry : _MidNumModel)
        {
            output_vec.push_back(entry.first);
        }
    }

    // Insert new record to the MidNumModel map (new model ptr)
    void setData(std::shared_ptr<NerlWorker> modelPtr, unsigned long modelId)
    {
        if (!modelPtr)
        {
            throw std::invalid_argument("cannot register a null worker");
        }
        std::unique_lock<std::shared_mutex> lock(_mutex);
        if (!_MidNumModel.emplace(modelId, std::move(modelPtr)).second)
        {
            throw std::invalid_argument("model id " + std::to_string(modelId) + " already exists");
        }
    }

    void deleteModel(unsigned long mid)
    {
        std::shared_ptr<NerlWorker> removed; // destroyed after the lock is released
        {
            std::unique_lock<std::shared_mutex> lock(_mutex);
            auto it = _MidNumModel.find(mid);
            if (it == _MidNumModel.end())
            {
                throw std::invalid_argument("model id " + std::to_string(mid) + " does not exist");
            }
            removed = std::move(it->second);
            _MidNumModel.erase(it);
        }
    }
};

} // namespace nerlnet

static ERL_NIF_TERM get_active_models_ids_list_nif(ErlNifEnv *env, int argc, const ERL_NIF_TERM argv[])
{
    using namespace nerlnet;
    std::vector<unsigned long> mids_list;
    BridgeController::GetInstance().get_models_ids_list(mids_list);
    return nifpp::make(env, mids_list);
}
