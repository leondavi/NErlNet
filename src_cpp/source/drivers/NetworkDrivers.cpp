// Network sensor drivers - NRLS frames (see sdk/nerlnet_sensor.h)
//
// driver=tcp   port=5555 bind=0.0.0.0 shape=<dims>|sample_size=<n>
//              max_clients=16 max_frame_mb=64 inbox=4096 (samples)
//              Nerlnet listens; any number of producers (robots, cameras,
//              scripts) connect and stream frames.
// driver=udp   port=5556 bind=0.0.0.0 shape=...   (one frame per datagram)
// driver=push  shape=...  samples arrive via HTTP POST /pushSamples on the
//              source port or sourceNIF:source_push_nif/2 (no sockets here).
//
// Frames whose sample_size differs from the configured one are rejected and
// counted (frames_rejected in source info).
#include "SensorDriver.h"

#include <arpa/inet.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/socket.h>
#include <unistd.h>

#include <atomic>
#include <cerrno>
#include <list>
#include <memory>
#include <mutex>
#include <thread>

namespace nerlsource
{

namespace
{

std::vector<uint32_t> shape_from_params(const SourceParams &p, const char *driver)
{
    if (p.has("shape")) return SourceParams::parse_shape(p.get("shape"));
    long long n = p.get_int("sample_size", 0);
    if (n <= 0)
        throw SourceError(std::string(driver) + " driver: specify the sample layout with 'shape=<HxWxC|n>' or 'sample_size=<n>'");
    return {static_cast<uint32_t>(n)};
}

sockaddr_in make_addr(const std::string &bind_ip, int port)
{
    sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(static_cast<uint16_t>(port));
    if (inet_pton(AF_INET, bind_ip.c_str(), &addr.sin_addr) != 1)
        throw SourceError("invalid bind address '" + bind_ip + "'");
    return addr;
}

// Base for drivers whose samples arrive asynchronously (network threads or push NIF).
class InboxDriver : public SensorDriver
{
public:
    int read(std::vector<float> &out, uint32_t max_samples, int timeout_ms) override
    {
        size_t got = _inbox->pop(out, 1, max_samples, timeout_ms);
        if (got) return static_cast<int>(got);
        if (_inbox->closed()) return NERL_SENSOR_EOF;
        return NERL_SENSOR_TIMEOUT;
    }

    // Accepts one or more concatenated NRLS frames. Returns samples accepted.
    // push_timeout_ms >= 0 bounds the wait for room of a full Block inbox
    // (frames pushed from the NIF: never block a dirty scheduler forever) and
    // throws SourceBufferFull when a frame did not fit; < 0 waits (socket
    // threads: back-pressure on the sender).
    size_t ingest_frames(const unsigned char *data, size_t len, int push_timeout_ms = -1)
    {
        size_t off = 0, accepted = 0;
        std::vector<float> tmp;
        while (off + NRLS_HEADER_SIZE <= len)
        {
            NrlsHeader h = nrls_parse_header(data + off, _max_frame_bytes);
            const size_t total = NRLS_HEADER_SIZE + h.payload_bytes();
            if (off + total > len) throw SourceError("truncated NRLS frame");
            accepted += ingest_payload(h, data + off + NRLS_HEADER_SIZE, push_timeout_ms);
            off += total;
        }
        if (off != len) throw SourceError("trailing bytes after NRLS frames");
        return accepted;
    }

    uint64_t frames_rejected() const { return _rejected.load(); }
    int push_timeout_ms() const { return _push_timeout_ms; }

protected:
    void init_inbox(const SourceParams &p, const char *driver)
    {
        set_shape(shape_from_params(p, driver));
        _max_frame_bytes = static_cast<size_t>(p.get_int("max_frame_mb", 64)) * 1024 * 1024;
        _inbox = std::make_unique<SampleRing>(_sample_size, static_cast<size_t>(p.get_int("inbox", 4096)),
                                              overflow_policy_from_string(p.get("overflow", "drop_oldest")));
        _rate_hz = p.get_double("rate_hz", 0.0);
        _push_timeout_ms = static_cast<int>(std::max<long long>(0, p.get_int("push_timeout_ms", 1000)));
    }

    size_t ingest_payload(const NrlsHeader &h, const unsigned char *payload, int push_timeout_ms = -1)
    {
        if (h.num_samples == 0)
        {
            if (h.end_of_stream()) _inbox->close();
            return 0;
        }
        if (h.sample_size != _sample_size)
        {
            _rejected++;
            return 0;
        }
        std::vector<float> tmp;
        tmp.reserve(static_cast<size_t>(h.num_samples) * h.sample_size);
        nrls_payload_to_float(h, payload, tmp);
        size_t n = _inbox->push(tmp.data(), h.num_samples, push_timeout_ms);
        if (n < h.num_samples && push_timeout_ms >= 0 && _inbox->policy() == OverflowPolicy::Block && !_inbox->closed())
            throw SourceBufferFull();
        if (h.end_of_stream()) _inbox->close();
        return n;
    }

    std::unique_ptr<SampleRing> _inbox;
    size_t _max_frame_bytes{64u * 1024u * 1024u};
    int _push_timeout_ms{1000};
    std::atomic<uint64_t> _rejected{0};
};

// ---------------------------------------------------------------------------
class PushDriver : public InboxDriver
{
public:
    std::string name() const override { return "push"; }
    void open(const SourceParams &p) override { init_inbox(p, "push"); }
};

// ---------------------------------------------------------------------------
class TcpDriver : public InboxDriver
{
public:
    ~TcpDriver() override { stop(); }
    std::string name() const override { return "tcp"; }

    void open(const SourceParams &p) override
    {
        init_inbox(p, "tcp");
        _port = static_cast<int>(p.get_int("port", 5555));
        _bind = p.get("bind", "0.0.0.0");
        _max_clients = static_cast<int>(p.get_int("max_clients", 16));
        bind_listener(); // fail fast on a busy port / bad address
    }

    void start() override
    {
        if (_running.exchange(true)) return;
        try
        {
            if (_listen_fd < 0) bind_listener(); // restarted after stop()
        }
        catch (...)
        {
            _running = false;
            throw;
        }
        _inbox->reopen();
        _accept_thread = std::thread([this] { accept_loop(); });
    }

    // Closes the inbox, joins all threads and always releases the listening socket, also
    // when the driver was opened but never started (the port must be free for the next source).
    void stop() override
    {
        if (_running.exchange(false))
        {
            _inbox->close(); // wakes client threads blocked on a full overflow=block inbox (start() reopens it)
            if (_accept_thread.joinable()) _accept_thread.join();
            std::lock_guard<std::mutex> lk(_clients_mtx);
            for (auto &c : _clients)
                if (c.thread.joinable()) c.thread.join();
            _clients.clear();
        }
        if (_listen_fd >= 0) { ::close(_listen_fd); _listen_fd = -1; }
    }

private:
    struct Client
    {
        std::thread thread;
        std::shared_ptr<std::atomic<bool>> done;
    };

    void bind_listener()
    {
        _listen_fd = ::socket(AF_INET, SOCK_STREAM, 0);
        if (_listen_fd < 0) throw SourceError("tcp driver: socket() failed");
        int one = 1;
        setsockopt(_listen_fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof(one));
        sockaddr_in addr = make_addr(_bind, _port);
        if (::bind(_listen_fd, reinterpret_cast<sockaddr *>(&addr), sizeof(addr)) != 0 || ::listen(_listen_fd, 16) != 0)
        {
            int e = errno;
            ::close(_listen_fd);
            _listen_fd = -1;
            throw SourceError("tcp driver: cannot bind " + _bind + ":" + std::to_string(_port) + " (" + std::strerror(e) + ")");
        }
    }

    void accept_loop()
    {
        while (_running)
        {
            pollfd pfd{_listen_fd, POLLIN, 0};
            if (::poll(&pfd, 1, 200) <= 0) continue;
            int fd = ::accept(_listen_fd, nullptr, nullptr);
            if (fd < 0) continue;
            if (_active_clients.load() >= _max_clients) { ::close(fd); continue; }
            int one = 1;
            setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof(one));
#ifdef SO_NOSIGPIPE
            setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &one, sizeof(one));
#endif
            _active_clients++;
            std::lock_guard<std::mutex> lk(_clients_mtx);
            // Join finished connections: a terminated but unjoined thread keeps its stack,
            // so producers that reconnect often would otherwise leak memory until stop().
            for (auto it = _clients.begin(); it != _clients.end();)
            {
                if (it->done->load())
                {
                    it->thread.join();
                    it = _clients.erase(it);
                }
                else
                    ++it;
            }
            auto done = std::make_shared<std::atomic<bool>>(false);
            _clients.push_back(Client{std::thread([this, fd, done] {
                                          client_loop(fd);
                                          _active_clients--;
                                          done->store(true);
                                      }),
                                      done});
        }
    }

    // Reads exactly n bytes; false on disconnect/stop.
    bool read_exact(int fd, unsigned char *dst, size_t n)
    {
        size_t got = 0;
        while (got < n)
        {
            if (!_running) return false;
            pollfd pfd{fd, POLLIN, 0};
            int pr = ::poll(&pfd, 1, 200);
            if (pr == 0) continue;
            if (pr < 0) return false;
            ssize_t r = ::recv(fd, dst + got, n - got, 0);
            if (r <= 0) return false;
            got += static_cast<size_t>(r);
        }
        return true;
    }

    void client_loop(int fd)
    {
        std::vector<unsigned char> payload;
        unsigned char hdr[NRLS_HEADER_SIZE];
        try
        {
            while (_running && read_exact(fd, hdr, sizeof(hdr)))
            {
                NrlsHeader h = nrls_parse_header(hdr, _max_frame_bytes);
                payload.resize(h.payload_bytes());
                if (!payload.empty() && !read_exact(fd, payload.data(), payload.size())) break;
                ingest_payload(h, payload.data());
            }
        }
        catch (const std::exception &)
        {
            _rejected++; // protocol error: drop the connection
        }
        ::close(fd);
    }

    int _port{5555};
    std::string _bind;
    int _max_clients{16};
    int _listen_fd{-1};
    std::atomic<bool> _running{false};
    std::atomic<int> _active_clients{0};
    std::thread _accept_thread;
    std::mutex _clients_mtx;
    std::list<Client> _clients;
};

// ---------------------------------------------------------------------------
class UdpDriver : public InboxDriver
{
public:
    ~UdpDriver() override { stop(); }
    std::string name() const override { return "udp"; }

    void open(const SourceParams &p) override
    {
        init_inbox(p, "udp");
        _port = static_cast<int>(p.get_int("port", 5556));
        _bind = p.get("bind", "0.0.0.0");
        bind_socket(); // fail fast on a busy port / bad address
    }

    void start() override
    {
        if (_running.exchange(true)) return;
        try
        {
            if (_fd < 0) bind_socket(); // restarted after stop()
        }
        catch (...)
        {
            _running = false;
            throw;
        }
        _inbox->reopen();
        _thread = std::thread([this] { loop(); });
    }

    // Closes the inbox, joins the thread and always releases the socket, also when the
    // driver was never started.
    void stop() override
    {
        if (_running.exchange(false))
        {
            _inbox->close(); // wakes the socket thread blocked on a full overflow=block inbox (start() reopens it)
            if (_thread.joinable()) _thread.join();
        }
        if (_fd >= 0) { ::close(_fd); _fd = -1; }
    }

private:
    void bind_socket()
    {
        _fd = ::socket(AF_INET, SOCK_DGRAM, 0);
        if (_fd < 0) throw SourceError("udp driver: socket() failed");
        int one = 1;
        setsockopt(_fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof(one));
        int rcvbuf = 8 * 1024 * 1024;
        setsockopt(_fd, SOL_SOCKET, SO_RCVBUF, &rcvbuf, sizeof(rcvbuf));
        sockaddr_in addr = make_addr(_bind, _port);
        if (::bind(_fd, reinterpret_cast<sockaddr *>(&addr), sizeof(addr)) != 0)
        {
            int e = errno;
            ::close(_fd);
            _fd = -1;
            throw SourceError("udp driver: cannot bind " + _bind + ":" + std::to_string(_port) + " (" + std::strerror(e) + ")");
        }
    }

    void loop()
    {
        std::vector<unsigned char> buf(65536);
        while (_running)
        {
            pollfd pfd{_fd, POLLIN, 0};
            if (::poll(&pfd, 1, 200) <= 0) continue;
            ssize_t r = ::recv(_fd, buf.data(), buf.size(), 0);
            if (r <= 0) continue;
            try
            {
                ingest_frames(buf.data(), static_cast<size_t>(r));
            }
            catch (const std::exception &)
            {
                _rejected++;
            }
        }
    }

    int _port{5556};
    std::string _bind;
    int _fd{-1};
    std::atomic<bool> _running{false};
    std::thread _thread;
};

} // namespace

std::unique_ptr<SensorDriver> make_tcp_driver() { return std::make_unique<TcpDriver>(); }
std::unique_ptr<SensorDriver> make_udp_driver() { return std::make_unique<UdpDriver>(); }
std::unique_ptr<SensorDriver> make_push_driver() { return std::make_unique<PushDriver>(); }

// Used by StreamSource for HTTP/NIF pushes into inbox-based drivers.
size_t driver_ingest_frames(SensorDriver &d, const unsigned char *data, size_t len)
{
    auto *inbox = dynamic_cast<InboxDriver *>(&d);
    if (!inbox) throw SourceError("driver '" + d.name() + "' does not accept pushed frames (use driver=push|tcp|udp)");
    return inbox->ingest_frames(data, len, inbox->push_timeout_ms());
}

uint64_t driver_frames_rejected(const SensorDriver &d)
{
    auto *inbox = dynamic_cast<const InboxDriver *>(&d);
    return inbox ? inbox->frames_rejected() : 0;
}

} // namespace nerlsource
