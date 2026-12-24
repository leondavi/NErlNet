/*****************************************************
 * Robust aggregation kernels benchmark: time and peak extra heap memory of
 * coord_median, trimmed_mean and pairwise_sq_dist (Krum) for N updates of W weights.
 *
 *   cmake --build <build> --target nerltensor_robust_bench
 *   <build>/src_cpp/nerltensor/nerltensor_robust_bench [Ns] [Ws] [types] [repeats] [max_n_times_w]
 *     Ns       comma separated update counts   (default 8,16,32,64)
 *     Ws       comma separated weight counts   (default 100000,1000000,10000000)
 *     types    comma separated tensor types    (default float,double)
 *     repeats  best of this many runs          (default 3)
 *     max_n_times_w  skip larger N x W combinations (default 160000000)
 *
 * "extra MB" is the peak heap allocated by the kernel call on top of its inputs
 * (the result binary included), measured with a counting operator new.
 * "N*W*8 MB" is what a kernel expanding every update to double would need.
 *****************************************************/
#include <algorithm>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <functional>
#include <new>
#include <random>
#include <sstream>
#include <string>
#include <vector>

#include "NerlTensorCodec.h"

using namespace nerltensor;

namespace
{
std::atomic<size_t> g_current{0};
std::atomic<size_t> g_peak{0};
constexpr size_t kHeader = 16; // keeps the max_align_t alignment of the returned pointer

void *counted_alloc(size_t n)
{
    void *p = std::malloc(n + kHeader);
    if (!p) return nullptr;
    *static_cast<size_t *>(p) = n;
    const size_t now = g_current.fetch_add(n) + n;
    size_t peak = g_peak.load();
    while (now > peak && !g_peak.compare_exchange_weak(peak, now)) {}
    return static_cast<char *>(p) + kHeader;
}

void counted_free(void *p) noexcept
{
    if (!p) return;
    char *base = static_cast<char *>(p) - kHeader;
    g_current.fetch_sub(*reinterpret_cast<size_t *>(base));
    std::free(base);
}
} // namespace

void *operator new(size_t n)
{
    if (void *p = counted_alloc(n)) return p;
    throw std::bad_alloc();
}
void *operator new[](size_t n) { return operator new(n); }
void *operator new(size_t n, const std::nothrow_t &) noexcept { return counted_alloc(n); }
void *operator new[](size_t n, const std::nothrow_t &) noexcept { return counted_alloc(n); }
void operator delete(void *p) noexcept { counted_free(p); }
void operator delete[](void *p) noexcept { counted_free(p); }
void operator delete(void *p, size_t) noexcept { counted_free(p); }
void operator delete[](void *p, size_t) noexcept { counted_free(p); }

namespace
{
std::vector<size_t> parse_list(const char *arg, std::vector<size_t> dflt)
{
    if (!arg) return dflt;
    std::vector<size_t> out;
    std::stringstream ss(arg);
    std::string item;
    while (std::getline(ss, item, ',')) out.push_back(static_cast<size_t>(std::stod(item)));
    return out;
}

std::vector<std::string> parse_names(const char *arg)
{
    if (!arg) return {"float", "double"};
    std::vector<std::string> out;
    std::stringstream ss(arg);
    std::string item;
    while (std::getline(ss, item, ',')) out.push_back(item);
    return out;
}

std::vector<unsigned char> random_tensor(size_t w, NerlTensorType t, uint64_t seed)
{
    std::mt19937_64 rng(seed);
    std::normal_distribution<double> g(0.0, 0.05);
    std::vector<double> v(w);
    for (auto &x : v) x = g(rng);
    const uint32_t dims[3] = {1, static_cast<uint32_t>(w), 1};
    return encode(v, dims, t);
}

size_t g_sink = 0;

struct Measure
{
    double seconds = 1e30;
    size_t peak_extra = 0;
};

Measure measure(int repeats, const std::function<size_t()> &f)
{
    Measure m;
    for (int r = 0; r < repeats; r++)
    {
        const size_t base = g_current.load();
        g_peak.store(base);
        const auto t0 = std::chrono::steady_clock::now();
        g_sink += f();
        const auto t1 = std::chrono::steady_clock::now();
        m.seconds = std::min(m.seconds, std::chrono::duration<double>(t1 - t0).count());
        m.peak_extra = std::max(m.peak_extra, g_peak.load() - base);
    }
    return m;
}
} // namespace

int main(int argc, char **argv)
{
    const std::vector<size_t> ns = parse_list(argc > 1 ? argv[1] : nullptr, {8, 16, 32, 64});
    const std::vector<size_t> ws = parse_list(argc > 2 ? argv[2] : nullptr, {100000, 1000000, 10000000});
    const std::vector<std::string> types = parse_names(argc > 3 ? argv[3] : nullptr);
    const int repeats = argc > 4 ? std::max(1, std::atoi(argv[4])) : 3;
    const double max_nw = argc > 5 ? std::stod(argv[5]) : 1.6e8;

    std::printf("%-17s %-7s %4s %10s %11s %11s %11s\n", "kernel", "type", "N", "W", "ms", "extra MB", "N*W*8 MB");
    for (const auto &type_name : types)
    {
        const NerlTensorType t = tensor_type_from_string(type_name);
        for (size_t w : ws)
        {
            for (size_t n : ns)
            {
                if (static_cast<double>(n) * static_cast<double>(w) > max_nw) continue;
                std::vector<std::vector<unsigned char>> data;
                data.reserve(n);
                for (size_t k = 0; k < n; k++) data.push_back(random_tensor(w, t, 1000 + k));
                std::vector<TensorView> views;
                for (const auto &d : data) views.push_back({d.data(), d.size()});
                const double naive_mb = static_cast<double>(n) * w * 8 / 1e6;
                const size_t trim = n / 10 > 0 ? n / 10 : 1;
                const struct
                {
                    const char *name;
                    std::function<size_t()> run;
                } kernels[] = {
                    {"coord_median", [&] { return coord_median(views, t).size(); }},
                    {"trimmed_mean", [&] { return trimmed_mean(views, t, trim).size(); }},
                    {"pairwise_sq_dist", [&] { return pairwise_sq_dist(views, t).size(); }},
                };
                for (const auto &k : kernels)
                {
                    const Measure m = measure(repeats, k.run);
                    std::printf("%-17s %-7s %4zu %10zu %11.1f %11.2f %11.1f\n", k.name, type_name.c_str(), n, w, m.seconds * 1e3,
                                m.peak_extra / 1e6, naive_mb);
                    std::fflush(stdout);
                }
            }
        }
    }
    return g_sink == 0 ? 1 : 0;
}
