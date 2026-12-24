/*****************************************************
 * Native unit tests for the NerlTensor codec.
 *   cmake --build <build> --target nerltensor_tests && <build>/src_cpp/nerltensor/nerltensor_tests
 *****************************************************/
#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <functional>
#include <numeric>
#include <random>
#include <string>
#include <vector>

#include "NerlTensorCodec.h"
#include "NerlTensorCompression.h"

using namespace nerltensor;

namespace
{
int g_checks = 0, g_failures = 0;
#define CHECK(cond)                                                                \
    do                                                                             \
    {                                                                              \
        g_checks++;                                                                \
        if (!(cond))                                                               \
        {                                                                          \
            g_failures++;                                                          \
            std::fprintf(stderr, "  FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
        }                                                                          \
    } while (0)

template <typename F>
bool throws(F &&f)
{
    try { f(); } catch (const CodecError &) { return true; }
    return false;
}

void test_half()
{
    const float exact[] = {0.0f, 1.0f, -2.0f, 0.5f, 65504.0f, 6.103515625e-05f /* min normal */, 5.960464477539063e-08f /* min subnormal */};
    for (float f : exact) CHECK(half_to_float(float_to_half(f)) == f);
    CHECK(std::isinf(half_to_float(float_to_half(1e6f))));
    CHECK(std::isnan(half_to_float(float_to_half(NAN))));
    CHECK(float_to_half(1.0f + 1.0f / 2048) == float_to_half(1.0f)); // ties to even
    CHECK(std::fabs(half_to_float(float_to_half(3.14159f)) - 3.14159f) < 2e-3f);
    CHECK(bfloat16_to_float(float_to_bfloat16(1.0f)) == 1.0f);
    CHECK(std::fabs(bfloat16_to_float(float_to_bfloat16(3.14159f)) - 3.14159f) < 2e-2f);
}

void test_roundtrip_all_types()
{
    const uint32_t dims[3] = {2, 3, 1};
    const std::vector<double> v = {1, -2, 3, 4, 5, 100};
    for (const auto &name : all_tensor_type_names())
    {
        NerlTensorType t = tensor_type_from_string(name);
        auto bin = encode(v, dims, t);
        CHECK(bin.size() == nerltensor_binary_size(t, 6));
        Decoded d = decode(bin.data(), bin.size(), t);
        CHECK(d.dims[0] == 2 && d.dims[1] == 3 && d.dims[2] == 1);
        const double expected_neg = (t == NerlTensorType::UInt8) ? 0.0 : -2.0; // uint8 saturates
        CHECK(d.values[1] == expected_neg);
        CHECK(d.values[5] == 100.0);
    }
}

void test_large_dims_compact()
{
    // 224*224*3 = 150528 is not representable in FP16: compact header keeps it exact
    const uint32_t dims[3] = {1, 150528, 1};
    std::vector<double> v(150528, 0.25);
    auto bin = encode(v, dims, NerlTensorType::Float16);
    uint32_t got[3];
    read_dims(bin.data(), bin.size(), NerlTensorType::Float16, got);
    CHECK(got[1] == 150528);
    CHECK(bin.size() == 12 + 2 * 150528); // half the payload of float32
}

void test_convert_sum_scale()
{
    const uint32_t dims[3] = {1, 4, 1};
    auto f32 = encode({0.1, 0.2, 0.3, 0.4}, dims, NerlTensorType::Float);
    auto f16 = convert(f32.data(), f32.size(), NerlTensorType::Float, NerlTensorType::Float16);
    auto back = convert(f16.data(), f16.size(), NerlTensorType::Float16, NerlTensorType::Float);
    Decoded d = decode(back.data(), back.size(), NerlTensorType::Float);
    CHECK(std::fabs(d.values[2] - 0.3) < 1e-3);
    auto s = sum(f32.data(), f32.size(), f32.data(), f32.size(), NerlTensorType::Float);
    CHECK(std::fabs(decode(s.data(), s.size(), NerlTensorType::Float).values[3] - 0.8) < 1e-6);
    auto h = scale(f32.data(), f32.size(), 0.5, NerlTensorType::Float);
    CHECK(std::fabs(decode(h.data(), h.size(), NerlTensorType::Float).values[0] - 0.05) < 1e-6);
    const uint32_t other[3] = {2, 2, 1};
    auto g = encode({1, 2, 3, 4}, other, NerlTensorType::Float);
    CHECK(throws([&] { sum(f32.data(), f32.size(), g.data(), g.size(), NerlTensorType::Float); }));
}

void test_validation()
{
    const uint32_t dims[3] = {1, 4, 1};
    auto f32 = encode({1, 2, 3, 4}, dims, NerlTensorType::Float);
    CHECK(throws([&] { decode(f32.data(), f32.size() - 1, NerlTensorType::Float); }));  // truncated
    CHECK(throws([&] { decode(f32.data(), f32.size(), NerlTensorType::Double); }));     // wrong type
    std::vector<unsigned char> bad = f32;
    store_le<float>(bad.data(), -1.0f);
    CHECK(throws([&] { decode(bad.data(), bad.size(), NerlTensorType::Float); }));      // negative dim
    store_le<float>(bad.data(), NAN);
    CHECK(throws([&] { decode(bad.data(), bad.size(), NerlTensorType::Float); }));      // NaN dim
    CHECK(throws([] { tensor_type_from_string("float128"); }));
}

// Dims whose product wraps around 64 bits must be rejected: (2^22)^3 = 2^66 == 0 (mod 2^64), so
// a 12 byte header-only binary used to pass read_dims while claiming 2^66 elements (consumers such
// as torch::from_blob then built a tensor far larger than the binary).
void test_dims_overflow()
{
    const float big = 4194304.0f; // 2^22, exact in float32
    std::vector<unsigned char> f32(12);
    for (int i = 0; i < 3; i++) store_le<float>(f32.data() + 4 * i, big);
    uint32_t dims[3];
    CHECK(throws([&] { read_dims(f32.data(), f32.size(), NerlTensorType::Float, dims); }));
    CHECK(throws([&] { decode(f32.data(), f32.size(), NerlTensorType::Float); }));
    // compact header: (2^22)^3 * 1 byte == 0 (mod 2^64)
    std::vector<unsigned char> u8(12);
    for (int i = 0; i < 3; i++) store_le<uint32_t>(u8.data() + 4 * i, 1u << 22);
    CHECK(throws([&] { read_dims(u8.data(), u8.size(), NerlTensorType::UInt8, dims); }));
    // explicit dims given by the caller (Erlang tuples) are checked the same way
    const uint32_t wrap[3] = {1u << 22, 1u << 22, 1u << 22};
    CHECK(throws([&] { encode({}, wrap, NerlTensorType::Float); }));
    CHECK(throws([&] { sparse_to_dense(nullptr, 0, nullptr, 0, wrap, NerlTensorType::Float); }));
    CHECK(throws([&] { dequantize_int8(nullptr, 0, nullptr, 0, 16, wrap, NerlTensorType::Float); }));
    CHECK(throws([&] { Accumulator acc(wrap, NerlTensorType::Float); }));
    // NaN / huge values encoded into integer types saturate instead of hitting undefined casts
    const uint32_t d3[3] = {1, 3, 1};
    auto i32 = encode({NAN, 1e300, -1e300}, d3, NerlTensorType::Int32);
    const auto v = decode(i32.data(), i32.size(), NerlTensorType::Int32).values;
    CHECK(v[0] == 0.0 && v[1] == 2147483647.0 && v[2] == -2147483648.0);
    for (NerlTensorType t : {NerlTensorType::Int16, NerlTensorType::UInt8, NerlTensorType::Int8})
    {
        auto b = encode({NAN, -NAN, 1.0}, d3, t);
        const auto q = decode(b.data(), b.size(), t).values;
        CHECK(q[0] == 0.0 && q[1] == 0.0 && q[2] == 1.0);
    }
}

// ---------------------------------------------------------------------------
// Federated learning operations
// ---------------------------------------------------------------------------
const uint32_t kDims4[3] = {1, 4, 1};
const uint32_t kDims22[3] = {2, 2, 1};

std::vector<double> values_of(const std::vector<unsigned char> &bin, NerlTensorType t)
{
    return decode(bin.data(), bin.size(), t).values;
}

TensorView view(const std::vector<unsigned char> &bin)
{
    return TensorView{bin.data(), bin.size()};
}

bool near(const std::vector<double> &got, const std::vector<double> &expected, double tol)
{
    if (got.size() != expected.size()) return false;
    for (size_t i = 0; i < got.size(); i++)
        if (std::fabs(got[i] - expected[i]) > tol) return false;
    return true;
}

void test_weighted_sum()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        const double tol = (t == NerlTensorType::Float) ? 1e-6 : 1e-2;
        auto a = encode({1, 2, 3, 4}, kDims4, t);
        auto b = encode({4, 3, 2, 1}, kDims4, t);
        auto c = encode({0.5, 0.5, 0.5, 0.5}, kDims4, t);
        // FedAvg with sample-count weights 0.25 / 0.25 / 0.5, result in double
        auto r = weighted_sum({view(a), view(b), view(c)}, t, {0.25, 0.25, 0.5}, NerlTensorType::Double);
        CHECK(near(values_of(r, NerlTensorType::Double), {1.5, 1.5, 1.5, 1.5}, tol));
        Decoded d = decode(r.data(), r.size(), NerlTensorType::Double);
        CHECK(d.dims[0] == 1 && d.dims[1] == 4 && d.dims[2] == 1);
        // same type out
        auto s = weighted_sum({view(a), view(b)}, t, {1.0, -1.0}, t);
        CHECK(near(values_of(s, t), {-3, -1, 1, 3}, tol));
    }
    auto a = encode({1, 2, 3, 4}, kDims4, NerlTensorType::Float);
    auto g = encode({1, 2, 3, 4}, kDims22, NerlTensorType::Float);
    CHECK(throws([&] { weighted_sum({}, NerlTensorType::Float, {}, NerlTensorType::Float); }));
    CHECK(throws([&] { weighted_sum({view(a)}, NerlTensorType::Float, {1.0, 2.0}, NerlTensorType::Float); }));        // lengths
    CHECK(throws([&] { weighted_sum({view(a), view(g)}, NerlTensorType::Float, {1, 1}, NerlTensorType::Float); }));    // dims
    CHECK(throws([&] { weighted_sum({view(a)}, NerlTensorType::Float16, {1.0}, NerlTensorType::Float); }));            // type
}

void test_axpby()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        const double tol = (t == NerlTensorType::Float) ? 1e-6 : 1e-2;
        auto x = encode({1, 2, 3, 4}, kDims4, t);
        auto y = encode({1, 1, 1, 1}, kDims4, t);
        CHECK(near(values_of(axpby(x.data(), x.size(), y.data(), y.size(), t, 0.9, 0.1), t), {1.0, 1.9, 2.8, 3.7}, tol));
    }
    auto x = encode({1, 2, 3, 4}, kDims4, NerlTensorType::Float);
    auto g = encode({1, 2, 3, 4}, kDims22, NerlTensorType::Float);
    CHECK(throws([&] { axpby(x.data(), x.size(), g.data(), g.size(), NerlTensorType::Float, 1, 1); }));
    CHECK(throws([&] { axpby(x.data(), x.size() - 2, x.data(), x.size(), NerlTensorType::Float, 1, 1); }));
}

void test_map2()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        const double tol = (t == NerlTensorType::Float) ? 1e-6 : 1e-2;
        auto a = encode({6, -2, 3, 0}, kDims4, t);
        auto b = encode({2, 4, 0, -1}, kDims4, t);
        auto run = [&](Map2Op op) { return values_of(map2(op, a.data(), a.size(), b.data(), b.size(), t), t); };
        CHECK(near(run(Map2Op::Add), {8, 2, 3, -1}, tol));
        CHECK(near(run(Map2Op::Sub), {4, -6, 3, 1}, tol));
        CHECK(near(run(Map2Op::Mul), {12, -8, 0, 0}, tol));
        CHECK(near(run(Map2Op::Div), {3, -0.5, 0, 0}, tol)); // 3 / 0 -> 0
        CHECK(near(run(Map2Op::Max), {6, 4, 3, 0}, tol));
        CHECK(near(run(Map2Op::Min), {2, -2, 0, -1}, tol));
    }
    Map2Op op;
    CHECK(map2_op_from_string("div", op) && op == Map2Op::Div);
    CHECK(!map2_op_from_string("pow", op));
    auto a = encode({1, 2, 3, 4}, kDims4, NerlTensorType::Float);
    auto g = encode({1, 2, 3, 4}, kDims22, NerlTensorType::Float);
    CHECK(throws([&] { map2(Map2Op::Add, a.data(), a.size(), g.data(), g.size(), NerlTensorType::Float); }));
}

void test_map1()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        const double tol = (t == NerlTensorType::Float) ? 1e-6 : 1e-2;
        auto a = encode({4, -9, 0, 2.5}, kDims4, t);
        auto run = [&](Map1Op op, double arg) { return values_of(map1(op, a.data(), a.size(), t, arg), t); };
        CHECK(near(run(Map1Op::Sqrt, 0), {2, 0, 0, std::sqrt(2.5)}, tol)); // sqrt(max(x, 0))
        CHECK(near(run(Map1Op::Square, 0), {16, 81, 0, 6.25}, tol));
        CHECK(near(run(Map1Op::Abs, 0), {4, 9, 0, 2.5}, tol));
        CHECK(near(run(Map1Op::Sign, 0), {1, -1, 0, 1}, tol));
        CHECK(near(run(Map1Op::AddScalar, 0.5), {4.5, -8.5, 0.5, 3}, tol));
        CHECK(near(run(Map1Op::ClipValue, 3), {3, -3, 0, 2.5}, tol));
        CHECK(near(run(Map1Op::Fill, 0.25), {0.25, 0.25, 0.25, 0.25}, tol));
        CHECK(throws([&] { run(Map1Op::ClipValue, -1); }));
    }
    Map1Op op;
    CHECK(map1_op_from_string("clip_value", op) && op == Map1Op::ClipValue);
    CHECK(!map1_op_from_string("exp", op));
    auto a = encode({1, 2, 3, 4}, kDims4, NerlTensorType::Float);
    CHECK(throws([&] { map1(Map1Op::Abs, a.data(), a.size() - 1, NerlTensorType::Float, 0); }));
}

void test_l2_norm()
{
    auto a = encode({3, 4, 0, 0}, kDims4, NerlTensorType::Float);
    CHECK(std::fabs(l2_norm(a.data(), a.size(), NerlTensorType::Float) - 5.0) < 1e-9);
    auto h = encode({3, 4, 0, 0}, kDims4, NerlTensorType::Float16);
    CHECK(std::fabs(l2_norm(h.data(), h.size(), NerlTensorType::Float16) - 5.0) < 1e-9);
    CHECK(throws([&] { l2_norm(a.data(), a.size(), NerlTensorType::Float16); }));
}

void test_pairwise_sq_dist()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        auto a = encode({0, 0, 0, 0}, kDims4, t);
        auto b = encode({1, 1, 1, 1}, kDims4, t);
        auto c = encode({3, 0, 0, 4}, kDims4, t);
        auto m = pairwise_sq_dist({view(a), view(b), view(c)}, t);
        CHECK(m.size() == 3 && m[0].size() == 3);
        CHECK(m[0][0] == 0 && m[1][1] == 0 && m[2][2] == 0);
        CHECK(std::fabs(m[0][1] - 4) < 1e-9 && std::fabs(m[0][2] - 25) < 1e-9 && std::fabs(m[1][2] - 15) < 1e-9);
        CHECK(m[0][1] == m[1][0] && m[0][2] == m[2][0] && m[1][2] == m[2][1]);
    }
    auto a = encode({1, 2, 3, 4}, kDims4, NerlTensorType::Float);
    auto g = encode({1, 2, 3, 4}, kDims22, NerlTensorType::Float);
    CHECK(pairwise_sq_dist({view(a)}, NerlTensorType::Float).size() == 1);
    CHECK(throws([&] { pairwise_sq_dist({}, NerlTensorType::Float); }));
    CHECK(throws([&] { pairwise_sq_dist({view(a), view(g)}, NerlTensorType::Float); }));
}

void test_coord_median()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        const double tol = (t == NerlTensorType::Float) ? 1e-6 : 1e-2;
        // honest clients around 1..4 and one Byzantine client with huge values
        auto a = encode({1.0, 2.0, 3.0, 4.0}, kDims4, t);
        auto b = encode({1.1, 2.1, 2.9, 4.2}, kDims4, t);
        auto c = encode({0.9, 1.9, 3.1, 3.8}, kDims4, t);
        auto evil = encode({1000, -1000, 1000, -1000}, kDims4, t);
        auto odd = coord_median({view(a), view(b), view(evil)}, t);
        CHECK(near(values_of(odd, t), {1.1, 2.0, 3.0, 4.0}, tol));
        auto even = coord_median({view(a), view(b), view(c), view(evil)}, t);
        CHECK(near(values_of(even, t), {1.05, 1.95, 3.05, 3.9}, tol)); // mean of the two middle values
        CHECK(near(values_of(coord_median({view(a)}, t), t), {1, 2, 3, 4}, tol));
    }
    auto a = encode({1, 2, 3, 4}, kDims4, NerlTensorType::Float);
    auto g = encode({1, 2, 3, 4}, kDims22, NerlTensorType::Float);
    CHECK(throws([&] { coord_median({}, NerlTensorType::Float); }));
    CHECK(throws([&] { coord_median({view(a), view(g)}, NerlTensorType::Float); }));
}

void test_trimmed_mean()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        const double tol = (t == NerlTensorType::Float) ? 1e-6 : 1e-2;
        auto a = encode({1, 2, 3, 4}, kDims4, t);
        auto b = encode({2, 3, 4, 5}, kDims4, t);
        auto c = encode({3, 4, 5, 6}, kDims4, t);
        auto hi = encode({1000, 1000, 1000, 1000}, kDims4, t);
        auto lo = encode({-1000, -1000, -1000, -1000}, kDims4, t);
        std::vector<TensorView> all = {view(a), view(hi), view(b), view(lo), view(c)};
        CHECK(near(values_of(trimmed_mean(all, t, 1), t), {2, 3, 4, 5}, tol));       // outliers dropped
        CHECK(near(values_of(trimmed_mean(all, t, 0), t), {1.2, 1.8, 2.4, 3.0}, tol)); // plain mean
        CHECK(near(values_of(trimmed_mean(all, t, 2), t), {2, 3, 4, 5}, tol));       // == median for 5
        CHECK(throws([&] { trimmed_mean(all, t, 3); }));                                // 2*3 >= 5
    }
    auto a = encode({1, 2, 3, 4}, kDims4, NerlTensorType::Float);
    auto g = encode({1, 2, 3, 4}, kDims22, NerlTensorType::Float);
    CHECK(throws([&] { trimmed_mean({view(a), view(a)}, NerlTensorType::Float, 1); }));           // 2*1 >= 2
    CHECK(throws([&] { trimmed_mean({}, NerlTensorType::Float, 0); }));
    CHECK(throws([&] { trimmed_mean({view(a), view(g), view(a)}, NerlTensorType::Float, 0); }));  // dims
    CHECK(throws([&] { trimmed_mean({view(a)}, NerlTensorType::Float, static_cast<size_t>(-1)); })); // no overflow
}

void test_gaussian_noise()
{
    const size_t n = 100000;
    const uint32_t dims[3] = {1, static_cast<uint32_t>(n), 1};
    std::vector<double> base(n, 1.0);
    auto x = encode(base, dims, NerlTensorType::Double);
    auto n1 = gaussian_noise(x.data(), x.size(), NerlTensorType::Double, 0.5, 42);
    auto n2 = gaussian_noise(x.data(), x.size(), NerlTensorType::Double, 0.5, 42);
    auto n3 = gaussian_noise(x.data(), x.size(), NerlTensorType::Double, 0.5, 43);
    CHECK(n1 == n2); // same seed -> bit identical
    CHECK(n1 != n3); // different seed -> different noise
    std::vector<double> v = values_of(n1, NerlTensorType::Double);
    double mean = 0, var = 0;
    for (double e : v) mean += e - 1.0;
    mean /= n;
    for (double e : v) var += (e - 1.0 - mean) * (e - 1.0 - mean);
    const double stddev = std::sqrt(var / (n - 1));
    CHECK(std::fabs(mean) < 0.01);         // ~ 0.5 / sqrt(n) = 0.0016 standard error
    CHECK(std::fabs(stddev - 0.5) < 0.01);
    // odd number of elements and float16 input
    const uint32_t odd[3] = {1, 3, 1};
    auto h = encode({1, 2, 3}, odd, NerlTensorType::Float16);
    auto hn = gaussian_noise(h.data(), h.size(), NerlTensorType::Float16, 0.1, 7);
    CHECK(hn.size() == h.size());
    CHECK(near(values_of(hn, NerlTensorType::Float16), {1, 2, 3}, 1.0));
    // sigma 0 is the identity
    auto z = gaussian_noise(x.data(), x.size(), NerlTensorType::Double, 0.0, 1);
    CHECK(z == x);
    CHECK(throws([&] { gaussian_noise(x.data(), x.size(), NerlTensorType::Double, -1.0, 1); }));
    CHECK(throws([&] { gaussian_noise(x.data(), x.size(), NerlTensorType::Double, NAN, 1); }));
    CHECK(throws([&] { gaussian_noise(x.data(), x.size(), NerlTensorType::Float, 1.0, 1); }));
}

void test_int8_quantization()
{
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Float16})
    {
        const size_t n = 1003, chunk = 64; // last chunk is partial
        const uint32_t dims[3] = {1, static_cast<uint32_t>(n), 1};
        std::vector<double> v(n);
        for (size_t i = 0; i < n; i++) v[i] = std::sin(0.37 * i) * (1.0 + (i / chunk)); // per-chunk magnitudes differ
        for (size_t i = 128; i < 192; i++) v[i] = 0.0;                                   // an all-zero chunk
        auto bin = encode(v, dims, t);
        const std::vector<double> src = values_of(bin, t); // values after encoding in t
        Int8Quantized q = quantize_int8(bin.data(), bin.size(), t, chunk);
        CHECK(q.dims[0] == 1 && q.dims[1] == n && q.dims[2] == 1);
        CHECK(q.scales.size() == int8_num_chunks(n, chunk) * 4 && int8_num_chunks(n, chunk) == 16);
        CHECK(q.data.size() == n);
        CHECK(load_le<float>(q.scales.data() + 2 * 4) == 0.0f); // all-zero chunk -> scale 0
        bool in_range = true;
        for (unsigned char c : q.data) in_range = in_range && static_cast<int8_t>(c) >= -127;
        CHECK(in_range);
        auto back = dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), chunk, q.dims, NerlTensorType::Double);
        const std::vector<double> r = values_of(back, NerlTensorType::Double);
        bool within = true;
        for (size_t i = 0; i < n; i++)
        {
            const double scale = load_le<float>(q.scales.data() + (i / chunk) * 4);
            within = within && std::fabs(r[i] - src[i]) <= scale / 2 + 1e-6 * scale;
        }
        CHECK(within);
        // a chunk's max |x| maps to +-127
        const auto mx = std::max_element(src.begin(), src.begin() + chunk, [](double a, double b) { return std::fabs(a) < std::fabs(b); });
        CHECK(std::abs(static_cast<int8_t>(q.data[mx - src.begin()])) == 127);
        // dequantize straight into the compute type
        auto as_t = dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), chunk, q.dims, t);
        CHECK(as_t.size() == bin.size());
    }
    const uint32_t dims[3] = {1, 4, 1};
    auto a = encode({1, -2, 3, -4}, dims, NerlTensorType::Float);
    CHECK(throws([&] { quantize_int8(a.data(), a.size(), NerlTensorType::Float, 0); }));
    CHECK(throws([&] { quantize_int8(a.data(), a.size() - 1, NerlTensorType::Float, 2); }));
    auto inf = encode({1, INFINITY, 3, 4}, dims, NerlTensorType::Float);
    CHECK(throws([&] { quantize_int8(inf.data(), inf.size(), NerlTensorType::Float, 2); }));
    Int8Quantized q = quantize_int8(a.data(), a.size(), NerlTensorType::Float, 3); // 2 chunks
    CHECK(q.scales.size() == 8);
    const uint32_t wrong[3] = {1, 5, 1};
    const uint32_t zero[3] = {1, 0, 1};
    CHECK(throws([&] { dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), 3, wrong, NerlTensorType::Float); }));
    CHECK(throws([&] { dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), 3, zero, NerlTensorType::Float); }));
    CHECK(throws([&] { dequantize_int8(q.scales.data(), 4, q.data.data(), q.data.size(), 3, q.dims, NerlTensorType::Float); }));
    CHECK(throws([&] { dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), 0, q.dims, NerlTensorType::Float); }));
    auto back = dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), 3, q.dims, NerlTensorType::Float);
    CHECK(near(values_of(back, NerlTensorType::Float), {1, -2, 3, -4}, 3.0 / 127 / 2 + 1e-6));
}

// ---------------------------------------------------------------------------
// Column-blocked robust kernels vs the reference (decode every update to double)
// ---------------------------------------------------------------------------
// The pre-blocking implementations, kept as the oracle: results must be bit identical.
std::vector<Decoded> ref_decode_all(const std::vector<TensorView> &tensors, NerlTensorType t, const char *op)
{
    if (tensors.empty()) throw CodecError(std::string("nerltensor ") + op + ": empty tensor list");
    std::vector<Decoded> out;
    for (const auto &v : tensors)
    {
        out.push_back(decode(v.bin, v.len, t));
        const uint32_t *a = out.front().dims, *b = out.back().dims;
        if (a[0] != b[0] || a[1] != b[1] || a[2] != b[2]) throw CodecError(std::string("nerltensor ") + op + ": dims mismatch");
    }
    return out;
}

std::vector<std::vector<double>> ref_pairwise_sq_dist(const std::vector<TensorView> &tensors, NerlTensorType t)
{
    std::vector<Decoded> ds = ref_decode_all(tensors, t, "pairwise_sq_dist");
    const size_t n = ds.size();
    std::vector<std::vector<double>> out(n, std::vector<double>(n, 0.0));
    for (size_t i = 0; i < n; i++)
        for (size_t j = i + 1; j < n; j++)
        {
            double acc = 0.0;
            for (size_t e = 0; e < ds[i].values.size(); e++)
            {
                const double diff = ds[i].values[e] - ds[j].values[e];
                acc += diff * diff;
            }
            out[i][j] = out[j][i] = acc;
        }
    return out;
}

std::vector<unsigned char> ref_coord_median(const std::vector<TensorView> &tensors, NerlTensorType t)
{
    std::vector<Decoded> ds = ref_decode_all(tensors, t, "coord_median");
    const size_t n = ds.size(), mid = n / 2;
    std::vector<double> column(n), result(ds[0].values.size());
    for (size_t e = 0; e < result.size(); e++)
    {
        for (size_t k = 0; k < n; k++) column[k] = ds[k].values[e];
        std::nth_element(column.begin(), column.begin() + mid, column.end());
        const double upper = column[mid];
        result[e] = (n % 2 == 1) ? upper : 0.5 * (*std::max_element(column.begin(), column.begin() + mid) + upper);
    }
    return encode(result, ds[0].dims, t);
}

std::vector<unsigned char> ref_trimmed_mean(const std::vector<TensorView> &tensors, NerlTensorType t, size_t trim_k)
{
    if (tensors.empty()) throw CodecError("nerltensor trimmed_mean: empty tensor list");
    if (trim_k > (tensors.size() - 1) / 2) throw CodecError("trim");
    std::vector<Decoded> ds = ref_decode_all(tensors, t, "trimmed_mean");
    const size_t n = ds.size();
    std::vector<double> column(n), result(ds[0].values.size());
    for (size_t e = 0; e < result.size(); e++)
    {
        for (size_t k = 0; k < n; k++) column[k] = ds[k].values[e];
        std::sort(column.begin(), column.end());
        double acc = 0.0;
        for (size_t k = trim_k; k < n - trim_k; k++) acc += column[k];
        result[e] = acc / static_cast<double>(n - 2 * trim_k);
    }
    return encode(result, ds[0].dims, t);
}

// Values with ties, signed zeros and (for float types) NaN / +-Inf.
std::vector<double> robust_values(size_t w, NerlTensorType t, uint64_t seed, bool specials)
{
    std::mt19937_64 rng(seed);
    std::normal_distribution<double> g(0.0, tensor_type_is_float(t) ? 1.0 : 60.0);
    std::uniform_int_distribution<int> pick(0, 99);
    std::vector<double> v(w);
    for (auto &x : v)
    {
        const int p = pick(rng);
        if (p < 10) x = 0.5;                                   // ties across tensors
        else if (p < 13) x = -0.0;
        else if (specials && p < 16) x = std::nan("");
        else if (specials && p < 18) x = HUGE_VAL;
        else if (specials && p < 20) x = -HUGE_VAL;
        else x = g(rng);
    }
    return v;
}

bool same_bytes(const std::vector<std::vector<double>> &a, const std::vector<std::vector<double>> &b)
{
    if (a.size() != b.size()) return false;
    for (size_t i = 0; i < a.size(); i++)
        if (a[i].size() != b[i].size() || std::memcmp(a[i].data(), b[i].data(), a[i].size() * sizeof(double)) != 0) return false;
    return true;
}

template <typename F>
std::string error_of(F &&f)
{
    try { f(); } catch (const CodecError &e) { return e.what(); }
    return "";
}

void test_robust_blocked_equivalence()
{
    const NerlTensorType types[] = {NerlTensorType::Float,   NerlTensorType::Double,   NerlTensorType::Int32, NerlTensorType::Int16,
                                    NerlTensorType::Float16, NerlTensorType::BFloat16, NerlTensorType::UInt8, NerlTensorType::Int8};
    const size_t counts[] = {1, 2, 3, 4, 5, 7, 8, 16, 33};
    const uint32_t shapes[][3] = {{1, 1, 1}, {1, 5, 1}, {3, 7, 3}, {1, 64, 1}, {1, 65, 1}, {4, 250, 1}, {1, 4099, 1}};
    uint64_t seed = 1;
    int cases = 0, mismatches = 0;
    for (NerlTensorType t : types)
        for (const auto &dims : shapes)
            for (size_t n : counts)
                for (bool specials : {false, true})
                {
                    if (specials && !tensor_type_is_float(t)) continue;
                    const size_t w = static_cast<size_t>(dims[0]) * dims[1] * dims[2];
                    std::vector<std::vector<unsigned char>> data;
                    for (size_t k = 0; k < n; k++) data.push_back(encode(robust_values(w, t, seed++, specials), dims, t));
                    std::vector<TensorView> views;
                    for (const auto &d : data) views.push_back(view(d));
                    const auto med = ref_coord_median(views, t);
                    const auto dist = ref_pairwise_sq_dist(views, t);
                    std::vector<std::vector<unsigned char>> trims;
                    for (size_t k = 0; 2 * k < n; k++) trims.push_back(ref_trimmed_mean(views, t, k));
                    for (size_t block : {size_t(0), size_t(1), size_t(3), size_t(64), w, w + 5})
                    {
                        cases++;
                        const bool med_ok = coord_median(views, t, block) == med;
                        const bool dist_ok = same_bytes(pairwise_sq_dist(views, t, block), dist);
                        bool trim_ok = true;
                        for (size_t k = 0; k < trims.size(); k++) trim_ok = trim_ok && trimmed_mean(views, t, k, block) == trims[k];
                        if (!(med_ok && dist_ok && trim_ok))
                        {
                            mismatches++;
                            std::fprintf(stderr, "  robust mismatch: type %s dims %ux%ux%u N %zu block %zu specials %d (median %d dist %d trim %d)\n",
                                         tensor_type_name(t), dims[0], dims[1], dims[2], n, block, specials, med_ok, dist_ok, trim_ok);
                        }
                    }
                }
    CHECK(cases > 1000);
    CHECK(mismatches == 0);
}

void test_robust_blocked_validation()
{
    const NerlTensorType f = NerlTensorType::Float;
    auto a = encode({1, 2, 3, 4}, kDims4, f);
    auto b = encode({5, 6, 7, 8}, kDims4, f);
    auto g = encode({1, 2, 3, 4}, kDims22, f);
    auto truncated = a;
    truncated.pop_back();
    // same errors, in the same order, as decoding every update
    const std::vector<std::vector<TensorView>> bad = {{}, {view(a), view(g)}, {view(a), view(truncated)}, {view(truncated), view(g)}};
    for (const auto &in : bad)
    {
        CHECK(!error_of([&] { coord_median(in, f); }).empty());
        CHECK(error_of([&] { coord_median(in, f); }) == error_of([&] { ref_coord_median(in, f); }));
        CHECK(error_of([&] { pairwise_sq_dist(in, f); }) == error_of([&] { ref_pairwise_sq_dist(in, f); }));
        CHECK(error_of([&] { trimmed_mean(in, f, 0); }) == error_of([&] { ref_trimmed_mean(in, f, 0); }));
    }
    // caller buffers: exact size of the inputs only
    std::vector<unsigned char> out(a.size());
    coord_median_into({view(a), view(b)}, f, out.data(), out.size());
    CHECK(out == coord_median({view(a), view(b)}, f));
    trimmed_mean_into({view(a), view(b), view(a)}, f, 1, out.data(), out.size());
    CHECK(out == a);
    CHECK(throws([&] { coord_median_into({view(a)}, f, out.data(), out.size() - 1); }));
    CHECK(throws([&] { trimmed_mean_into({view(a)}, f, 0, out.data(), out.size() + 1); }));
    CHECK(throws([&] { trimmed_mean_into({view(a), view(b)}, f, 1, out.data(), out.size()); })); // 2*1 >= 2
    CHECK(robust_block_cols(1) * sizeof(double) <= 64 * 1024 && robust_block_cols(1000) >= 64);
}

// ---------------------------------------------------------------------------
// Update compression codecs and the accumulator
// ---------------------------------------------------------------------------
std::vector<double> random_values(size_t n, uint64_t seed, double amplitude = 1.0)
{
    std::mt19937_64 rng(seed);
    std::uniform_real_distribution<double> u(-amplitude, amplitude);
    std::vector<double> v(n);
    for (auto &x : v) x = u(rng);
    return v;
}

std::vector<unsigned char> f32_tensor(const std::vector<double> &v)
{
    const uint32_t dims[3] = {1, static_cast<uint32_t>(v.size()), 1};
    return encode(v, dims, NerlTensorType::Float);
}

std::vector<double> dense_of(const SparseTensor &s, NerlTensorType t = NerlTensorType::Double)
{
    return values_of(sparse_to_dense(s.indices.data(), s.indices.size(), s.values.data(), s.values.size(), s.dims, t), t);
}

std::vector<uint32_t> indices_of(const SparseTensor &s)
{
    std::vector<uint32_t> r(s.nnz());
    for (size_t j = 0; j < r.size(); j++) r[j] = load_le<uint32_t>(s.indices.data() + 4 * j);
    return r;
}

std::vector<double> dequantized(const Int8Quantized &q, size_t chunk)
{
    return values_of(dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), chunk, q.dims, NerlTensorType::Double),
                     NerlTensorType::Double);
}

void test_xoshiro()
{
    Xoshiro256ss a(42), b(42), c(43);
    bool same = true, differ = false;
    for (int i = 0; i < 100; i++)
    {
        const uint64_t x = a.next();
        same = same && x == b.next();
        differ = differ || x != c.next();
    }
    CHECK(same);
    CHECK(differ);
    Xoshiro256ss r(7);
    bool in_range = true;
    double mean = 0;
    for (int i = 0; i < 100000; i++)
    {
        const double u = r.uniform();
        in_range = in_range && u >= 0.0 && u < 1.0;
        mean += u;
        in_range = in_range && r.below(10) < 10;
    }
    CHECK(in_range);
    CHECK(std::fabs(mean / 100000 - 0.5) < 0.01);
}

void test_int8_stochastic_unbiased()
{
    const size_t n = 200, chunk = 64; // 4 chunks, the last one partial
    auto x = random_values(n, 11);
    x[5] = 0.0;
    auto bin = f32_tensor(x);
    const std::vector<double> src = values_of(bin, NerlTensorType::Float);
    const int seeds = 10000;
    std::vector<double> mean(n, 0.0);
    double max_dev_single = 0.0;
    for (int s = 0; s < seeds; s++)
    {
        Int8Quantized q = quantize_int8_stochastic(bin.data(), bin.size(), NerlTensorType::Float, chunk, static_cast<uint64_t>(s) + 1);
        const std::vector<double> r = dequantized(q, chunk);
        for (size_t i = 0; i < n; i++)
        {
            mean[i] += r[i] / seeds;
            const double scale = load_le<float>(q.scales.data() + (i / chunk) * 4);
            max_dev_single = std::max(max_dev_single, std::fabs(r[i] - src[i]) / scale);
        }
    }
    CHECK(near(mean, src, 1e-3));      // unbiased: mean over 10k seeds
    CHECK(max_dev_single < 1.0 + 1e-6); // one draw is within one quantization step
    // same seed -> same stream; the scales are those of quantize_int8
    Int8Quantized a = quantize_int8_stochastic(bin.data(), bin.size(), NerlTensorType::Float, chunk, 99);
    Int8Quantized b = quantize_int8_stochastic(bin.data(), bin.size(), NerlTensorType::Float, chunk, 99);
    Int8Quantized nearest = quantize_int8(bin.data(), bin.size(), NerlTensorType::Float, chunk);
    CHECK(a.data == b.data);
    CHECK(a.scales == nearest.scales);
    auto inf = f32_tensor({1, INFINITY, 3});
    CHECK(throws([&] { quantize_int8_stochastic(inf.data(), inf.size(), NerlTensorType::Float, 2, 1); }));
}

void test_delta_int8()
{
    const size_t n = 300, chunk = 128;
    auto w = random_values(n, 3), b = random_values(n, 4);
    auto wb = f32_tensor(w), bb = f32_tensor(b);
    const std::vector<double> ws = values_of(wb, NerlTensorType::Float), bs = values_of(bb, NerlTensorType::Float);
    std::vector<double> d(n);
    for (size_t i = 0; i < n; i++) d[i] = ws[i] - bs[i];
    Int8Quantized q = delta_int8(wb.data(), wb.size(), bb.data(), bb.size(), NerlTensorType::Float, chunk, false, 0);
    const std::vector<double> r = dequantized(q, chunk);
    bool within = true;
    for (size_t i = 0; i < n; i++)
        within = within && std::fabs(r[i] - d[i]) <= load_le<float>(q.scales.data() + (i / chunk) * 4) / 2 + 1e-9;
    CHECK(within);
    std::vector<double> mean(n, 0.0);
    for (int s = 0; s < 4000; s++)
    {
        Int8Quantized qs = delta_int8(wb.data(), wb.size(), bb.data(), bb.size(), NerlTensorType::Float, chunk, true, s);
        const std::vector<double> rs = dequantized(qs, chunk);
        for (size_t i = 0; i < n; i++) mean[i] += rs[i] / 4000;
    }
    CHECK(near(mean, d, 2e-3));
    auto other = f32_tensor(random_values(n + 1, 5));
    CHECK(throws([&] { delta_int8(wb.data(), wb.size(), other.data(), other.size(), NerlTensorType::Float, chunk, false, 0); }));
}

void test_topk_exact()
{
    // ties at |x| = 3: lowest indices first
    auto bin = f32_tensor({0.5, -3, 2, 3, -7, 3, 0, 1});
    SparseTensor s = topk(bin.data(), bin.size(), NerlTensorType::Float, 3);
    CHECK((indices_of(s) == std::vector<uint32_t>{1, 3, 4}));
    CHECK(near(dense_of(s), {0, -3, 0, 3, -7, 0, 0, 0}, 0));
    CHECK(topk(bin.data(), bin.size(), NerlTensorType::Float, 100).nnz() == 8); // k capped
    CHECK(topk(bin.data(), bin.size(), NerlTensorType::Float, 0).nnz() == 0);
    // against a full sort, float and double inputs
    for (NerlTensorType t : {NerlTensorType::Float, NerlTensorType::Double})
    {
        const size_t n = 10000, k = 137;
        auto v = random_values(n, 21);
        const uint32_t dims[3] = {10, 1000, 1};
        auto b = encode(v, dims, t);
        const std::vector<double> src = values_of(b, t);
        std::vector<uint32_t> order(n);
        std::iota(order.begin(), order.end(), 0u);
        std::sort(order.begin(), order.end(), [&](uint32_t x, uint32_t y) {
            const double ax = std::fabs(src[x]), ay = std::fabs(src[y]);
            return ax != ay ? ax > ay : x < y;
        });
        std::vector<uint32_t> expected(order.begin(), order.begin() + k);
        std::sort(expected.begin(), expected.end());
        SparseTensor got = topk(b.data(), b.size(), t, k);
        CHECK(indices_of(got) == expected);
        CHECK(got.dims[0] == 10 && got.dims[1] == 1000 && got.dims[2] == 1);
    }
    // many ties: the float32 (radix selection) path equals the generic double path
    std::mt19937_64 rng(5);
    bool same = true;
    for (int trial = 0; trial < 200; trial++)
    {
        const size_t n = 1 + rng() % 300;
        std::vector<double> v(n);
        for (auto &x : v) x = static_cast<double>(static_cast<int>(rng() % 7) - 3) * 0.5; // values in {-1.5, ..., 1.5}
        const uint32_t dims[3] = {1, static_cast<uint32_t>(n), 1};
        auto fb = encode(v, dims, NerlTensorType::Float), db = encode(v, dims, NerlTensorType::Double);
        const size_t k = rng() % (n + 2);
        SparseTensor a = topk(fb.data(), fb.size(), NerlTensorType::Float, k), b = topk(db.data(), db.size(), NerlTensorType::Double, k);
        same = same && indices_of(a) == indices_of(b) && dense_of(a) == dense_of(b);
    }
    CHECK(same);
    auto nan = f32_tensor({1, NAN, 3});
    CHECK(throws([&] { topk(nan.data(), nan.size(), NerlTensorType::Float, 1); }));
    auto inf = f32_tensor({1, -INFINITY, 3});
    CHECK(throws([&] { topk(inf.data(), inf.size(), NerlTensorType::Float, 1); }));
}

void test_randk()
{
    const size_t n = 50, k = 5;
    auto v = random_values(n, 8);
    auto bin = f32_tensor(v);
    const std::vector<double> src = values_of(bin, NerlTensorType::Float);
    std::vector<int> hits(n, 0);
    bool valid = true;
    for (int s = 0; s < 2000; s++)
    {
        SparseTensor r = randk(bin.data(), bin.size(), NerlTensorType::Float, k, s);
        const std::vector<uint32_t> idx = indices_of(r);
        valid = valid && idx.size() == k && std::is_sorted(idx.begin(), idx.end()) &&
                std::adjacent_find(idx.begin(), idx.end()) == idx.end();
        for (size_t j = 0; j < idx.size(); j++)
        {
            hits[idx[j]]++;
            valid = valid && load_le<float>(r.values.data() + 4 * j) == static_cast<float>(src[idx[j]]);
        }
    }
    CHECK(valid);
    // uniform: 2000 * 5 / 50 = 200 expected hits per coordinate
    CHECK(*std::min_element(hits.begin(), hits.end()) > 140 && *std::max_element(hits.begin(), hits.end()) < 260);
    CHECK(indices_of(randk(bin.data(), bin.size(), NerlTensorType::Float, k, 5)) ==
          indices_of(randk(bin.data(), bin.size(), NerlTensorType::Float, k, 5)));
    CHECK(randk(bin.data(), bin.size(), NerlTensorType::Float, 500, 1).nnz() == n);
}

void test_sparse_to_dense()
{
    const uint32_t dims[3] = {1, 5, 1};
    std::vector<unsigned char> idx(12), vals(12);
    const uint32_t is[3] = {4, 1, 4};
    const float vs[3] = {1.5f, -2.0f, 0.5f};
    for (int j = 0; j < 3; j++)
    {
        store_le<uint32_t>(idx.data() + 4 * j, is[j]);
        store_le<float>(vals.data() + 4 * j, vs[j]);
    }
    CHECK(near(values_of(sparse_to_dense(idx.data(), idx.size(), vals.data(), vals.size(), dims, NerlTensorType::Float), NerlTensorType::Float),
               {0, -2, 0, 0, 2}, 0)); // duplicates are summed
    const uint32_t small[3] = {1, 4, 1};
    CHECK(throws([&] { sparse_to_dense(idx.data(), idx.size(), vals.data(), vals.size(), small, NerlTensorType::Float); }));
    CHECK(throws([&] { sparse_to_dense(idx.data(), idx.size(), vals.data(), 8, dims, NerlTensorType::Float); }));
    CHECK(sparse_k(1000, 0.01) == 10 && sparse_k(10, 0.01) == 1 && sparse_k(10, 1.0) == 10 && sparse_k(7, 0.5) == 4);
    CHECK(throws([&] { sparse_k(10, 0.0); }));
}

void test_error_feedback()
{
    // residual conservation: new residual + sent == delta + old residual
    const size_t n = 1000, k = 25;
    auto delta = f32_tensor(random_values(n, 31));
    auto residual = f32_tensor(random_values(n, 32, 0.1));
    for (SparseMethod m : {SparseMethod::TopK, SparseMethod::RandK})
    {
        ErrorFeedbackResult r = ef_compress(delta.data(), delta.size(), residual.data(), residual.size(), NerlTensorType::Float, m, k, 3);
        CHECK(r.compressed.nnz() == k);
        const std::vector<double> d = values_of(delta, NerlTensorType::Float), e = values_of(residual, NerlTensorType::Float);
        const std::vector<double> sent = dense_of(r.compressed), e1 = values_of(r.residual, NerlTensorType::Float);
        bool conserved = true, cleared = true;
        for (size_t i = 0; i < n; i++)
        {
            conserved = conserved && std::fabs(e1[i] + sent[i] - (d[i] + e[i])) < 1e-6;
            if (sent[i] != 0.0) cleared = cleared && std::fabs(e1[i]) < 1e-6;
        }
        CHECK(conserved);
        CHECK(cleared);
        if (m == SparseMethod::TopK)
        {
            // top-k of delta + residual
            std::vector<double> c(n);
            for (size_t i = 0; i < n; i++) c[i] = d[i] + e[i];
            const uint32_t dims[3] = {1, static_cast<uint32_t>(n), 1};
            auto cd = encode(c, dims, NerlTensorType::Double);
            CHECK(indices_of(r.compressed) == indices_of(topk(cd.data(), cd.size(), NerlTensorType::Double, k)));
        }
    }
    // no residual = zeros
    ErrorFeedbackResult z = ef_compress(delta.data(), delta.size(), nullptr, 0, NerlTensorType::Float, SparseMethod::TopK, k, 0);
    CHECK(indices_of(z.compressed) == indices_of(topk(delta.data(), delta.size(), NerlTensorType::Float, k)));
    auto wrong = f32_tensor(random_values(n - 1, 1));
    CHECK(throws([&] { ef_compress(delta.data(), delta.size(), wrong.data(), wrong.size(), NerlTensorType::Float, SparseMethod::TopK, k, 0); }));

    // convergence on f(x) = 1/2 ||x - target||^2 with compressed gradient steps:
    // x <- x - C(lr * grad + e), e <- residual. 2% of the coordinates per step
    // (lr * d / k must stay below ~1: the residual delays coordinates by ~d/k steps).
    for (SparseMethod m : {SparseMethod::TopK, SparseMethod::RandK})
    {
        const size_t dim = 200, kk = 4;
        const std::vector<double> target = random_values(dim, 41, 3.0);
        std::vector<double> x(dim, 0.0);
        std::vector<unsigned char> e; // empty: no residual yet
        const uint32_t dims[3] = {1, static_cast<uint32_t>(dim), 1};
        for (int step = 0; step < 6000; step++)
        {
            std::vector<double> g(dim);
            for (size_t i = 0; i < dim; i++) g[i] = 0.01 * (x[i] - target[i]);
            auto gb = encode(g, dims, NerlTensorType::Double);
            ErrorFeedbackResult r = ef_compress(gb.data(), gb.size(), e.empty() ? nullptr : e.data(), e.size(), NerlTensorType::Double, m,
                                                kk, static_cast<uint64_t>(step));
            const std::vector<double> sent = dense_of(r.compressed);
            for (size_t i = 0; i < dim; i++) x[i] -= sent[i];
            e = r.residual;
        }
        double err = 0;
        for (size_t i = 0; i < dim; i++) err = std::max(err, std::fabs(x[i] - target[i]));
        CHECK(err < 1e-3);
    }
}

void test_accumulator()
{
    const size_t n = 4096, chunk = 256;
    const uint32_t dims[3] = {4, 1024, 1};
    std::vector<std::vector<unsigned char>> tensors;
    std::vector<TensorView> views;
    const std::vector<double> weights = {0.5, 1.25, 3.0, 0.0, 2.0};
    for (size_t i = 0; i < weights.size(); i++) tensors.push_back(encode(random_values(n, 50 + i, 2.0), dims, NerlTensorType::Float));
    for (auto &t : tensors) views.push_back(view(t));
    Accumulator acc(dims, NerlTensorType::Double);
    for (size_t i = 0; i < tensors.size(); i++)
    {
        const double norm = acc.add(tensors[i].data(), tensors[i].size(), NerlTensorType::Float, weights[i]);
        CHECK(std::fabs(norm - l2_norm(tensors[i].data(), tensors[i].size(), NerlTensorType::Float)) < 1e-9);
    }
    CHECK(acc.count() == weights.size());
    const auto expected = values_of(weighted_sum(views, NerlTensorType::Float, weights, NerlTensorType::Double), NerlTensorType::Double);
    CHECK(near(values_of(acc.result(1.0), NerlTensorType::Double), expected, 1e-6));
    std::vector<double> half(expected);
    for (auto &v : half) v *= 0.5;
    CHECK(near(values_of(acc.result(0.5), NerlTensorType::Double), half, 1e-6));
    // int8 and sparse adds equal adding their dense forms
    Accumulator a8(dims, NerlTensorType::Double), ad(dims, NerlTensorType::Double);
    Int8Quantized q = quantize_int8(tensors[0].data(), tensors[0].size(), NerlTensorType::Float, chunk);
    auto deq = dequantize_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), chunk, q.dims, NerlTensorType::Double);
    const double n8 = a8.add_int8(q.scales.data(), q.scales.size(), q.data.data(), q.data.size(), chunk, 2.0);
    ad.add(deq.data(), deq.size(), NerlTensorType::Double, 2.0);
    CHECK(std::fabs(n8 - l2_norm(deq.data(), deq.size(), NerlTensorType::Double)) < 1e-9);
    SparseTensor s = topk(tensors[1].data(), tensors[1].size(), NerlTensorType::Float, 40);
    auto sd = sparse_to_dense(s.indices.data(), s.indices.size(), s.values.data(), s.values.size(), s.dims, NerlTensorType::Double);
    a8.add_sparse(s.indices.data(), s.indices.size(), s.values.data(), s.values.size(), -1.5);
    ad.add(sd.data(), sd.size(), NerlTensorType::Double, -1.5);
    CHECK(near(values_of(a8.result(1.0), NerlTensorType::Double), values_of(ad.result(1.0), NerlTensorType::Double), 1e-9));
    // output type, reset, validation (a rejected add leaves the sum unchanged)
    Accumulator af(dims, NerlTensorType::Float);
    af.add(tensors[2].data(), tensors[2].size(), NerlTensorType::Float, 1.0);
    CHECK(af.result(1.0) == tensors[2]);
    std::vector<double> bad = random_values(n, 1);
    bad[17] = NAN;
    auto badt = encode(bad, dims, NerlTensorType::Double);
    CHECK(throws([&] { af.add(badt.data(), badt.size(), NerlTensorType::Double, 1.0); }));
    CHECK(af.result(1.0) == tensors[2]);
    auto other = f32_tensor(random_values(n, 2)); // 1 x 4096 x 1: other dims
    CHECK(throws([&] { af.add(other.data(), other.size(), NerlTensorType::Float, 1.0); }));
    CHECK(throws([&] { af.add_int8(q.scales.data(), 4, q.data.data(), q.data.size(), chunk, 1.0); }));
    af.reset();
    CHECK(af.count() == 0);
    CHECK(near(values_of(af.result(1.0), NerlTensorType::Float), std::vector<double>(n, 0.0), 0));
    const uint32_t zero[3] = {1, 0, 1};
    CHECK(throws([&] { Accumulator z(zero, NerlTensorType::Float); }));
}
} // namespace

int main()
{
    const std::vector<std::pair<const char *, std::function<void()>>> tests = {
        {"half_precision", test_half},
        {"roundtrip_all_types", test_roundtrip_all_types},
        {"large_dims_compact", test_large_dims_compact},
        {"convert_sum_scale", test_convert_sum_scale},
        {"validation", test_validation},
        {"dims_overflow", test_dims_overflow},
        {"weighted_sum", test_weighted_sum},
        {"axpby", test_axpby},
        {"map2", test_map2},
        {"map1", test_map1},
        {"l2_norm", test_l2_norm},
        {"pairwise_sq_dist", test_pairwise_sq_dist},
        {"coord_median", test_coord_median},
        {"trimmed_mean", test_trimmed_mean},
        {"robust_blocked_equivalence", test_robust_blocked_equivalence},
        {"robust_blocked_validation", test_robust_blocked_validation},
        {"gaussian_noise", test_gaussian_noise},
        {"int8_quantization", test_int8_quantization},
        {"xoshiro256ss", test_xoshiro},
        {"int8_stochastic_unbiased", test_int8_stochastic_unbiased},
        {"delta_int8", test_delta_int8},
        {"topk_exact", test_topk_exact},
        {"randk", test_randk},
        {"sparse_to_dense", test_sparse_to_dense},
        {"error_feedback", test_error_feedback},
        {"accumulator", test_accumulator},
    };
    for (auto &t : tests)
    {
        const int before = g_failures;
        t.second();
        std::printf("[%s] %s\n", g_failures == before ? " OK " : "FAIL", t.first);
    }
    std::printf("%d checks, %d failures\n", g_checks, g_failures);
    return g_failures == 0 ? 0 : 1;
}
