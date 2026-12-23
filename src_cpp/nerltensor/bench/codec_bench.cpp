/*****************************************************
 * NerlTensor codec throughput benchmark
 *   cmake --build <build> --target nerltensor_bench && <build>/src_cpp/nerltensor/nerltensor_bench [num_elements] [repeats]
 *
 * Model sized float32 tensor (default 10M elements). Reports the best of
 * `repeats` runs per operation: GB/s of float32 input processed, or ms.
 * Targets (checked, exit code 1 when missed):
 *   int8 quantization           >= 1 GB/s
 *   top-k 1% of 10M floats      <  150 ms
 *****************************************************/
#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <functional>
#include <random>
#include <string>
#include <vector>

#include "NerlTensorCodec.h"
#include "NerlTensorCompression.h"

using namespace nerltensor;

namespace
{

// best wall time (seconds) of `repeats` runs
double best_of(int repeats, const std::function<void()> &f)
{
    double best = 1e30;
    for (int r = 0; r < repeats; r++)
    {
        const auto t0 = std::chrono::steady_clock::now();
        f();
        const auto t1 = std::chrono::steady_clock::now();
        best = std::min(best, std::chrono::duration<double>(t1 - t0).count());
    }
    return best;
}

std::vector<unsigned char> random_tensor(size_t n, uint64_t seed)
{
    std::mt19937_64 rng(seed);
    std::normal_distribution<float> g(0.0f, 0.05f);
    std::vector<float> v(n);
    for (auto &x : v) x = g(rng);
    std::vector<unsigned char> out(nerltensor_binary_size(NerlTensorType::Float, n));
    encode_nerltensor(v.data(), 1, n, NerlTensorType::Float, out.data());
    return out;
}

size_t g_sink = 0; // keeps results observable

void report_rate(const char *name, double seconds, size_t input_bytes)
{
    std::printf("  %-34s %8.2f ms   %6.2f GB/s\n", name, seconds * 1e3, input_bytes / seconds / 1e9);
}

void report_ms(const char *name, double seconds)
{
    std::printf("  %-34s %8.2f ms\n", name, seconds * 1e3);
}

} // namespace

int main(int argc, char **argv)
{
    const size_t n = argc > 1 ? std::strtoull(argv[1], nullptr, 10) : 10000000;
    const int repeats = argc > 2 ? std::atoi(argv[2]) : 5;
    const size_t chunk = 256;
    const size_t k = sparse_k(n, 0.01);
    const NerlTensorType f = NerlTensorType::Float;
    const auto w = random_tensor(n, 1);
    const auto base = random_tensor(n, 2);
    const size_t bytes = n * sizeof(float);
    std::printf("nerltensor_bench: %zu float32 elements (%.1f MB), chunk %zu, k = %zu (1%%), best of %d\n", n, bytes / 1e6, chunk, k,
                repeats);

    const double t_q8 = best_of(repeats, [&] { g_sink += quantize_int8(w.data(), w.size(), f, chunk).data.size(); });
    report_rate("quantize_int8 (nearest)", t_q8, bytes);
    const double t_q8s = best_of(repeats, [&] { g_sink += quantize_int8_stochastic(w.data(), w.size(), f, chunk, 7).data.size(); });
    report_rate("quantize_int8_stochastic", t_q8s, bytes);
    const double t_d8 = best_of(repeats, [&] { g_sink += delta_int8(w.data(), w.size(), base.data(), base.size(), f, chunk, false, 0).data.size(); });
    report_rate("delta_int8 (w - base)", t_d8, bytes);
    const Int8Quantized q = quantize_int8(w.data(), w.size(), f, chunk);
    const double t_dq = best_of(repeats, [&] {
        g_sink += dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), chunk, q.dims, f).size();
    });
    report_rate("dequantize_int8", t_dq, bytes);

    const double t_topk = best_of(repeats, [&] { g_sink += topk(w.data(), w.size(), f, k).nnz(); });
    report_ms("topk 1%", t_topk);
    const double t_randk = best_of(repeats, [&] { g_sink += randk(w.data(), w.size(), f, k, 3).nnz(); });
    report_ms("randk 1%", t_randk);
    const double t_ef = best_of(repeats, [&] {
        g_sink += ef_compress(w.data(), w.size(), base.data(), base.size(), f, SparseMethod::TopK, k, 0).compressed.nnz();
    });
    report_ms("ef_compress topk 1% (+residual)", t_ef);
    const SparseTensor s = topk(w.data(), w.size(), f, k);
    const double t_s2d = best_of(repeats, [&] {
        g_sink += sparse_to_dense(s.indices.data(), s.indices.size(), s.values.data(), s.values.size(), s.dims, f).size();
    });
    report_ms("sparse_to_dense 1%", t_s2d);

    Accumulator acc(s.dims, NerlTensorType::Double);
    const double t_acc = best_of(repeats, [&] { acc.add(w.data(), w.size(), f, 0.5); });
    report_rate("accumulator add (dense)", t_acc, bytes);
    const double t_acc8 = best_of(repeats, [&] { acc.add_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), chunk, 0.5); });
    report_rate("accumulator add_int8", t_acc8, bytes);
    const double t_accs = best_of(repeats, [&] { acc.add_sparse(s.indices.data(), s.indices.size(), s.values.data(), s.values.size(), 0.5); });
    report_ms("accumulator add_sparse 1%", t_accs);
    const double t_res = best_of(repeats, [&] { g_sink += acc.result(0.25).size(); });
    report_rate("accumulator result -> double", t_res, bytes);

    const double q8_rate = bytes / t_q8 / 1e9;
    const bool q8_ok = q8_rate >= 1.0;
    const bool topk_ok = n != 10000000 || t_topk * 1e3 < 150.0;
    std::printf("targets: int8 quantization %.2f GB/s (>= 1 GB/s) %s, top-k 1%% %.1f ms (< 150 ms at 10M) %s\n", q8_rate,
                q8_ok ? "OK" : "MISSED", t_topk * 1e3, topk_ok ? "OK" : "MISSED");
    return (q8_ok && topk_ok && g_sink > 0) ? 0 : 1;
}
