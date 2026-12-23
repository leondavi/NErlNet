/*****************************************************
 * Native unit tests for the Nerlnet source core (no Erlang VM needed).
 * Build & run:  cmake --build build/release --target source_core_tests
 *               ./build/release/src_cpp/source/source_core_tests
 *****************************************************/
#include <arpa/inet.h>
#include <netinet/in.h>
#include <sys/socket.h>
#include <unistd.h>

#include <atomic>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <functional>
#include <memory>
#include <string>
#include <thread>
#include <vector>

#include "Source.h"
#include "SourceCore.h"
#include "sdk/nerlnet_sensor_client.h"

using namespace nerlsource;

namespace
{
int g_failures = 0;
int g_checks = 0;

#define CHECK(cond)                                                                      \
    do                                                                                   \
    {                                                                                    \
        g_checks++;                                                                      \
        if (!(cond))                                                                     \
        {                                                                                \
            g_failures++;                                                                \
            std::fprintf(stderr, "  FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond);       \
        }                                                                                \
    } while (0)

template <typename E, typename F>
bool throws(F &&f)
{
    try
    {
        f();
    }
    catch (const E &)
    {
        return true;
    }
    return false;
}

template <typename T>
T elem(const std::vector<unsigned char> &bin, size_t i)
{
    T v;
    std::memcpy(&v, bin.data() + i * sizeof(T), sizeof(T));
    return v;
}

std::vector<unsigned char> make_frame(uint32_t n, uint32_t ss, const std::vector<float> &data, uint16_t flags = 0)
{
    std::vector<unsigned char> f(NRLS_HEADER_SIZE + data.size() * 4);
    f[0] = 'N'; f[1] = 'R'; f[2] = 'L'; f[3] = 'S';
    f[4] = 1; f[5] = NRLS_FLOAT32;
    std::memcpy(&f[6], &flags, 2);
    std::memcpy(&f[8], &n, 4);
    std::memcpy(&f[12], &ss, 4);
    std::memcpy(&f[16], data.data(), data.size() * 4);
    return f;
}

void test_params()
{
    SourceParams p(" driver = tcp ; port=5555\nshape=64x64x3; gray");
    CHECK(p.get("driver") == "tcp");
    CHECK(p.get_int("port", 0) == 5555);
    CHECK(p.get_bool("gray", false));
    CHECK(SourceParams::parse_shape(p.get("shape")) == (std::vector<uint32_t>{64, 64, 3}));
    CHECK(throws<SourceError>([&] { p.get_int("driver", 0); }));
    CHECK(throws<SourceError>([] { SourceParams::parse_shape("1x2x3x4"); }));
    CHECK(throws<SourceError>([] { SourceParams::parse_shape("0x2"); }));
}

void test_csv_parse()
{
    const std::string text = "f1,f2,label\r\n1.5,-2e-05,1\r\n+3, 4 ,0\n\n5,6,1";
    CsvMatrix m = parse_csv(text.data(), text.size(), CsvParseOptions{});
    CHECK(m.rows == 3); // header auto-detected, blank line skipped, CRLF handled
    CHECK(m.cols == 3);
    CHECK(std::fabs(m.values[1] - (-2e-05)) < 1e-12);
    CHECK(m.values[3] == 3.0);
    const std::string ragged = "1,2\n3\n";
    CHECK(throws<SourceError>([&] { parse_csv(ragged.data(), ragged.size(), CsvParseOptions{}); }));
    const std::string bad = "1,2\n3,x\n";
    CHECK(throws<SourceError>([&] { parse_csv(bad.data(), bad.size(), CsvParseOptions{}); }));

    // An auto-detected header is not one of the skip_rows data rows (driver=csv start_row=N)
    const std::string with_header = "a,b\n1,2\n3,4\n5,6\n";
    CsvParseOptions skip1;
    skip1.skip_rows = 1;
    CsvMatrix s = parse_csv(with_header.data(), with_header.size(), skip1);
    CHECK(s.rows == 2 && s.values[0] == 3.0);
    // only the first line may be an implicit header: a non-numeric row later is an error
    const std::string two_headers = "a,b\nc,d\n1,2\n";
    CHECK(throws<SourceError>([&] { parse_csv(two_headers.data(), two_headers.size(), CsvParseOptions{}); }));
}

void test_encode()
{
    const std::string text = "1,2,3\n4,5,6\n7,8,9\n";
    CsvMatrix m = parse_csv(text.data(), text.size(), CsvParseOptions{});
    auto f = encode_csv_rows(m, 0, 2, NerlTensorType::Float);
    CHECK(f.size() == (3 + 6) * sizeof(float));
    CHECK(elem<float>(f, 0) == 2.0f && elem<float>(f, 1) == 3.0f && elem<float>(f, 2) == 1.0f);
    CHECK(elem<float>(f, 3) == 1.0f && elem<float>(f, 8) == 6.0f);
    auto d = encode_csv_rows(m, 2, 3, NerlTensorType::Double);
    CHECK(elem<double>(d, 0) == 1.0 && elem<double>(d, 3) == 7.0);
    auto i16 = encode_csv_rows(m, 0, 3, NerlTensorType::Int16);
    CHECK(elem<int16_t>(i16, 0) == 3 && elem<int16_t>(i16, 11) == 9);
    CHECK(throws<nerltensor::CodecError>([] { tensor_type_from_string("uint64"); }));
}

void test_quantized_stream()
{
    // Sensor produces FP32, the source transmits FP16: half the payload, compact uint32 dims.
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 2;
    cfg.tensor_type = NerlTensorType::Float16;
    cfg.params.parse("sample_size=3");
    StreamSource src(cfg);
    src.start();
    auto frame = make_frame(2, 3, {0.5f, -1.0f, 2.0f, 0.25f, 3.0f, -4.0f});
    src.push_frames(frame.data(), frame.size());
    auto batches = src.fetch_batches(1, 200);
    CHECK(batches.size() == 1);
    CHECK(batches[0].bin.size() == 12 + 6 * 2);
    uint32_t dims[3];
    std::memcpy(dims, batches[0].bin.data(), 12);
    CHECK(dims[0] == 2 && dims[1] == 3 && dims[2] == 1);
    uint16_t h;
    std::memcpy(&h, batches[0].bin.data() + 12 + 2, 2);
    CHECK(nerltensor::half_to_float(h) == -1.0f);
}

void test_ring()
{
    SampleRing r(2, 3, OverflowPolicy::DropOldest);
    float s[] = {1, 1, 2, 2, 3, 3, 4, 4};
    CHECK(r.push(s, 4) == 4);
    CHECK(r.size() == 3 && r.total_dropped() == 1);
    std::vector<float> out;
    CHECK(r.pop_batches(out, 2, 10, 0, false) == 2); // whole batches only
    CHECK(out.size() == 4 && out[0] == 2.0f);        // oldest (1) was dropped
    CHECK(r.size() == 1);
    out.clear();
    CHECK(r.pop_batches(out, 2, 10, 10, false) == 0); // partial not released
    r.close();
    CHECK(r.pop_batches(out, 2, 10, 10, false) == 1); // released at end of stream
}

void test_synthetic_source()
{
    SourceConfig cfg;
    cfg.source_type = "camDummy";
    cfg.batch_size = 4;
    cfg.params.parse("shape=8x8x1;rate_hz=0;count=10");
    StreamSource src(cfg);
    src.start();
    size_t samples = 0, batches = 0;
    for (int i = 0; i < 20 && src.more(); i++)
        for (auto &b : src.fetch_batches(8, 500))
        {
            batches++;
            samples += b.num_samples;
            CHECK(elem<float>(b.bin, 1) == 64.0f);
        }
    CHECK(samples == 10);
    CHECK(batches == 3); // 4 + 4 + 2 (partial flushed at end of stream)
    src.stop();
}

void test_csv_driver(const std::string &dir)
{
    const std::string path = dir + "/nerl_csv_driver_test.csv";
    {
        std::ofstream f(path);
        for (int i = 0; i < 25; i++) f << i << "," << i * 2 << "\n";
    }
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 10;
    cfg.params.parse("driver=csv;file=" + path);
    StreamSource src(cfg);
    src.start();
    std::vector<size_t> sizes;
    float first = -1;
    for (int i = 0; i < 20 && src.more(); i++)
        for (auto &b : src.fetch_batches(4, 500))
        {
            if (first < 0) first = elem<float>(b.bin, 3);
            sizes.push_back(b.num_samples);
        }
    CHECK((sizes == std::vector<size_t>{10, 10, 5}));
    CHECK(first == 0.0f); // file order preserved, nothing dropped (Block policy)
    std::remove(path.c_str());
}

void test_push_driver()
{
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 2;
    cfg.params.parse("sample_size=3");
    StreamSource src(cfg); // sensor without driver= -> push
    src.start();
    auto frame = make_frame(3, 3, {1, 2, 3, 4, 5, 6, 7, 8, 9});
    CHECK(src.push_frames(frame.data(), frame.size()) == 3);
    auto wrong = make_frame(1, 4, {1, 2, 3, 4});
    src.push_frames(wrong.data(), wrong.size());
    CHECK(src.stats().frames_rejected == 1);
    auto batches = src.fetch_batches(4, 200);
    CHECK(batches.size() == 1 && batches[0].num_samples == 2);
    auto eos = make_frame(0, 3, {}, NRLS_FLAG_EOS);
    src.push_frames(eos.data(), eos.size());
    batches = src.fetch_batches(4, 200);
    CHECK(batches.size() == 1 && batches[0].num_samples == 1);
    CHECK(!src.more());
    unsigned char junk[20] = {'X'};
    CHECK(throws<SourceError>([&] { src.push_frames(junk, sizeof(junk)); }));
}

// overflow=block: a frame pushed (from the NIF, on a dirty scheduler) while
// nothing consumes the inbox must not wait forever - bounded by push_timeout_ms
void test_push_block_is_bounded()
{
    SampleRing r(1, 2, OverflowPolicy::Block);
    float s[] = {1, 2, 3};
    auto t0 = std::chrono::steady_clock::now();
    CHECK(r.push(s, 3, 50) == 2); // the third sample never fits
    auto waited = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - t0).count();
    CHECK(waited >= 40 && waited < 2000);
    CHECK(r.total_dropped() == 1);

    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 2;
    cfg.params.parse("sample_size=1;inbox=2;buffer=2;overflow=block;push_timeout_ms=50");
    StreamSource src(cfg); // not started: nothing drains the inbox
    auto fits = make_frame(2, 1, {1, 2});
    CHECK(src.push_frames(fits.data(), fits.size()) == 2);
    auto more = make_frame(1, 1, {3});
    bool full = false;
    try
    {
        src.push_frames(more.data(), more.size());
    }
    catch (const SourceBufferFull &e)
    {
        full = std::string(e.what()) == "buffer_full";
    }
    CHECK(full);
}

// SDK client: an out of range dtype is rejected (it indexed the size table)
void test_sdk_client_bad_dtype()
{
    nerl_client c;
    CHECK(nerl_client_open(&c, "127.0.0.1", 47199, NERL_CLIENT_UDP, 2) == 0);
    float v[2] = {1, 2};
    errno = 0;
    CHECK(nerl_client_send(&c, v, 1, static_cast<nrls_dtype>(7)) == -1 && errno == EINVAL);
    CHECK(nerl_client_send(&c, nullptr, 1, NRLS_FLOAT32) == -1 && errno == EINVAL);
    CHECK(nerl_client_send(&c, v, 1, NRLS_FLOAT32) == 0); // a valid datagram (nobody listens: UDP)
    nerl_client_close(&c, 0);
}

void test_tcp_driver()
{
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 4;
    cfg.params.parse("driver=tcp;port=47123;bind=127.0.0.1;shape=2");
    StreamSource src(cfg);
    src.start();
    int fd = ::socket(AF_INET, SOCK_STREAM, 0);
    sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(47123);
    inet_pton(AF_INET, "127.0.0.1", &addr.sin_addr);
    bool connected = false;
    for (int i = 0; i < 50 && !connected; i++)
    {
        connected = ::connect(fd, reinterpret_cast<sockaddr *>(&addr), sizeof(addr)) == 0;
        if (!connected) std::this_thread::sleep_for(std::chrono::milliseconds(20));
    }
    CHECK(connected);
    std::vector<float> data;
    for (int i = 0; i < 8; i++) { data.push_back(static_cast<float>(i)); data.push_back(static_cast<float>(-i)); }
    auto frame = make_frame(8, 2, data);
    CHECK(::send(fd, frame.data(), frame.size(), 0) == static_cast<ssize_t>(frame.size()));
    size_t samples = 0;
    for (int i = 0; i < 20 && samples < 8; i++)
        for (auto &b : src.fetch_batches(4, 200)) samples += b.num_samples;
    CHECK(samples == 8);
    ::close(fd);
    src.stop();
}

// Connects to 127.0.0.1:port (retrying while the listener comes up), sends one frame of
// n samples of size 2 and returns the number of samples the source emitted.
size_t tcp_roundtrip(StreamSource &src, uint16_t port, uint32_t n)
{
    int fd = ::socket(AF_INET, SOCK_STREAM, 0);
    sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(port);
    inet_pton(AF_INET, "127.0.0.1", &addr.sin_addr);
    bool connected = false;
    for (int i = 0; i < 50 && !connected; i++)
    {
        connected = ::connect(fd, reinterpret_cast<sockaddr *>(&addr), sizeof(addr)) == 0;
        if (!connected) std::this_thread::sleep_for(std::chrono::milliseconds(20));
    }
    size_t samples = 0;
    if (connected)
    {
        std::vector<float> data(2 * n, 1.0f);
        auto frame = make_frame(n, 2, data);
        if (::send(fd, frame.data(), frame.size(), 0) == static_cast<ssize_t>(frame.size()))
            for (int i = 0; i < 20 && samples < n; i++)
                for (auto &b : src.fetch_batches(4, 200)) samples += b.num_samples;
    }
    ::close(fd);
    return samples;
}

// Socket lifecycle of the network drivers:
//  - a source that was opened but never started must release its port when destroyed
//  - stop() followed by start() must accept connections again
void test_tcp_lifecycle()
{
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 4;
    cfg.params.parse("driver=tcp;port=47124;bind=127.0.0.1;shape=2");
    {
        StreamSource never_started(cfg);
    }
    bool rebound = false;
    try
    {
        StreamSource again(cfg);
        rebound = true;
    }
    catch (const SourceError &e)
    {
        std::fprintf(stderr, "  %s\n", e.what());
    }
    CHECK(rebound);

    StreamSource src(cfg);
    src.start();
    CHECK(tcp_roundtrip(src, 47124, 4) == 4);
    src.stop();
    src.start();
    CHECK(tcp_roundtrip(src, 47124, 4) == 4);
    src.stop();

    SourceConfig ucfg = cfg;
    ucfg.params = SourceParams("driver=udp;port=47125;bind=127.0.0.1;shape=2");
    {
        StreamSource never_started(ucfg);
    }
    bool udp_rebound = false;
    try
    {
        StreamSource again(ucfg);
        udp_rebound = true;
    }
    catch (const SourceError &e)
    {
        std::fprintf(stderr, "  %s\n", e.what());
    }
    CHECK(udp_rebound);
}

// stop() must return when socket threads are blocked on a full overflow=block inbox:
// the producer outpaces the consumer (nobody fetches), so the network thread waits
// for room that only the (already stopped) capture thread would make.
// On a hang the source is leaked and the check fails instead of blocking the suite.
bool stop_returns_with_full_block_inbox(const std::string &driver, uint16_t port, int sock_type)
{
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 4;
    cfg.params.parse("driver=" + driver + ";port=" + std::to_string(port) +
                     ";bind=127.0.0.1;shape=2;overflow=block;inbox=4;buffer=4");
    auto *src = new StreamSource(cfg);
    src->start();
    int fd = ::socket(AF_INET, sock_type, 0);
    sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(port);
    inet_pton(AF_INET, "127.0.0.1", &addr.sin_addr);
    bool connected = false;
    for (int i = 0; i < 50 && !connected; i++)
    {
        connected = ::connect(fd, reinterpret_cast<sockaddr *>(&addr), sizeof(addr)) == 0;
        if (!connected) std::this_thread::sleep_for(std::chrono::milliseconds(20));
    }
    CHECK(connected);
    std::vector<float> data(2 * 8, 1.0f);
    auto frame = make_frame(8, 2, data);
    for (int i = 0; i < 4; i++) ::send(fd, frame.data(), frame.size(), 0); // 32 samples > inbox 4 + buffer 4
    std::this_thread::sleep_for(std::chrono::milliseconds(300));
    auto stopped = std::make_shared<std::atomic<bool>>(false);
    std::thread([src, stopped] {
        src->stop();
        stopped->store(true);
    }).detach();
    for (int i = 0; i < 50 && !stopped->load(); i++) std::this_thread::sleep_for(std::chrono::milliseconds(100));
    ::close(fd);
    if (!stopped->load())
    {
        std::fprintf(stderr, "  %s driver: stop() still blocked after 5 s\n", driver.c_str());
        return false; // src is leaked on purpose: its stop() never returned
    }
    delete src;
    return true;
}

void test_network_stop_with_full_block_inbox()
{
    CHECK(stop_returns_with_full_block_inbox("tcp", 47126, SOCK_STREAM));
    CHECK(stop_returns_with_full_block_inbox("udp", 47127, SOCK_DGRAM));
}

// The NRLS size check must not wrap: 2^31 samples x 2^31 floats = 2^64 bytes == 0 (mod 2^64)
void test_nrls_header_overflow()
{
    auto f = make_frame(0, 0, {});
    const uint32_t big = 1u << 31;
    std::memcpy(&f[8], &big, 4);
    std::memcpy(&f[12], &big, 4);
    CHECK(throws<SourceError>([&] { nrls_parse_header(f.data(), 64u * 1024u * 1024u); }));
}

void test_plugin_driver()
{
#ifdef NERL_SENSOR_EXAMPLE_PLUGIN
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 5;
    cfg.params.parse(std::string("driver=plugin;path=") + NERL_SENSOR_EXAMPLE_PLUGIN + ";joints=3;count=12");
    StreamSource src(cfg);
    CHECK(src.stats().sample_size == 6);
    src.start();
    size_t samples = 0;
    for (int i = 0; i < 20 && src.more(); i++)
        for (auto &b : src.fetch_batches(4, 500)) samples += b.num_samples;
    CHECK(samples == 12);
    SourceConfig bad = cfg;
    bad.params = SourceParams("driver=plugin;path=/nonexistent/lib.so");
    CHECK(throws<SourceError>([&] { StreamSource s(bad); }));
#endif
}

void test_bad_configs()
{
    SourceConfig cfg;
    cfg.source_type = "sensor";
    cfg.batch_size = 4;
    cfg.params.parse("driver=warp_drive");
    CHECK(throws<SourceError>([&] { StreamSource s(cfg); }));
    cfg.params = SourceParams("driver=tcp"); // missing shape
    CHECK(throws<SourceError>([&] { StreamSource s(cfg); }));
    cfg.params = SourceParams("driver=csv;file=/does/not/exist.csv");
    CHECK(throws<SourceError>([&] { StreamSource s(cfg); }));
}

} // namespace

int main(int argc, char **argv)
{
    const std::string tmp = argc > 1 ? argv[1] : "/tmp";
    const std::vector<std::pair<const char *, std::function<void()>>> tests = {
        {"params", test_params},
        {"csv_parse", test_csv_parse},
        {"encode", test_encode},
        {"ring", test_ring},
        {"quantized_stream", test_quantized_stream},
        {"synthetic_source", test_synthetic_source},
        {"csv_driver", [&] { test_csv_driver(tmp); }},
        {"push_driver", test_push_driver},
        {"push_block_is_bounded", test_push_block_is_bounded},
        {"sdk_client_bad_dtype", test_sdk_client_bad_dtype},
        {"tcp_driver", test_tcp_driver},
        {"tcp_lifecycle", test_tcp_lifecycle},
        {"network_stop_with_full_block_inbox", test_network_stop_with_full_block_inbox},
        {"nrls_header_overflow", test_nrls_header_overflow},
        {"plugin_driver", test_plugin_driver},
        {"bad_configs", test_bad_configs},
    };
    for (auto &t : tests)
    {
        const int before = g_failures;
        try
        {
            t.second();
        }
        catch (const std::exception &e)
        {
            g_failures++;
            std::fprintf(stderr, "  EXCEPTION in %s: %s\n", t.first, e.what());
        }
        std::printf("[%s] %s\n", g_failures == before ? " OK " : "FAIL", t.first);
    }
    std::printf("%d checks, %d failures\n", g_checks, g_failures);
    return g_failures == 0 ? 0 : 1;
}
