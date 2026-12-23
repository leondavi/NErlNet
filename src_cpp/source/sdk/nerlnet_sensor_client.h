/*
 * Nerlnet Sensor SDK - header-only C/C++ client (POSIX sockets).
 *
 * Streams samples from any C/C++ program (robot controller, embedded Linux
 * board, camera SDK callback, simulator) to a Nerlnet sensor source over TCP
 * or UDP using NRLS frames (see nerlnet_sensor.h).
 *
 *   #include "nerlnet_sensor_client.h"
 *
 *   nerl_client c;
 *   if (nerl_client_open(&c, "10.0.0.21", 5555, NERL_CLIENT_TCP, 6) != 0) { ... }
 *   float joints[6] = {...};
 *   nerl_client_send_f32(&c, joints, 1);       // one sample of 6 values
 *   nerl_client_close(&c, 1);                   // 1 = signal end of stream
 *
 * Source args to pair with: "driver=tcp;port=5555;sample_size=6"
 */
#ifndef NERLNET_SENSOR_CLIENT_H
#define NERLNET_SENSOR_CLIENT_H

#include <arpa/inet.h>
#include <errno.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/socket.h>
#include <unistd.h>

#include "nerlnet_sensor.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef enum { NERL_CLIENT_TCP = 0, NERL_CLIENT_UDP = 1 } nerl_client_transport;

typedef struct nerl_client
{
    int fd;
    nerl_client_transport transport;
    uint32_t sample_size;
    struct sockaddr_storage addr;
    socklen_t addr_len;
    uint64_t samples_sent;
} nerl_client;

/* Internal: send all bytes (TCP) or one datagram (UDP). Returns 0 on success. */
static inline int nerl_client__write(nerl_client *c, const void *buf, size_t len)
{
    if (c->transport == NERL_CLIENT_UDP)
        return sendto(c->fd, buf, len, 0, (const struct sockaddr *)&c->addr, c->addr_len) == (ssize_t)len ? 0 : -1;
    const char *p = (const char *)buf;
    while (len > 0)
    {
#ifdef MSG_NOSIGNAL
        ssize_t n = send(c->fd, p, len, MSG_NOSIGNAL);
#else
        ssize_t n = send(c->fd, p, len, 0);
#endif
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) return -1;
        p += n;
        len -= (size_t)n;
    }
    return 0;
}

static inline void nerl_client__header(unsigned char h[NRLS_HEADER_SIZE], uint8_t dtype, uint16_t flags,
                                       uint32_t num_samples, uint32_t sample_size)
{
    h[0] = NRLS_MAGIC_0; h[1] = NRLS_MAGIC_1; h[2] = NRLS_MAGIC_2; h[3] = NRLS_MAGIC_3;
    h[4] = NRLS_VERSION;
    h[5] = dtype;
    memcpy(h + 6, &flags, 2);        /* little-endian hosts */
    memcpy(h + 8, &num_samples, 4);
    memcpy(h + 12, &sample_size, 4);
}

/* Connects (TCP) or prepares (UDP). Returns 0 on success, -1 on error (errno set). */
static inline int nerl_client_open(nerl_client *c, const char *host, int port,
                                   nerl_client_transport transport, uint32_t sample_size)
{
    struct addrinfo hints, *res = NULL;
    char port_str[16];
    memset(c, 0, sizeof(*c));
    c->fd = -1;
    c->transport = transport;
    c->sample_size = sample_size;
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = transport == NERL_CLIENT_TCP ? SOCK_STREAM : SOCK_DGRAM;
    snprintf(port_str, sizeof(port_str), "%d", port);
    if (sample_size == 0 || getaddrinfo(host, port_str, &hints, &res) != 0 || !res) return -1;
    c->fd = socket(res->ai_family, res->ai_socktype, res->ai_protocol);
    if (c->fd < 0) { freeaddrinfo(res); return -1; }
    memcpy(&c->addr, res->ai_addr, res->ai_addrlen);
    c->addr_len = (socklen_t)res->ai_addrlen;
    freeaddrinfo(res);
    if (transport == NERL_CLIENT_TCP)
    {
        int one = 1;
        if (connect(c->fd, (const struct sockaddr *)&c->addr, c->addr_len) != 0) { close(c->fd); c->fd = -1; return -1; }
        setsockopt(c->fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof(one));
#ifdef SO_NOSIGPIPE
        setsockopt(c->fd, SOL_SOCKET, SO_NOSIGPIPE, &one, sizeof(one));
#endif
    }
    return 0;
}

/* Sends num_samples samples (num_samples * sample_size values) of the given NRLS dtype.
 * Returns -1 with errno = EINVAL for an unknown dtype (or values == NULL with samples). */
static inline int nerl_client_send(nerl_client *c, const void *values, uint32_t num_samples, nrls_dtype dtype)
{
    static const size_t sizes[] = {4, 8, 4, 2, 1};
    unsigned char header[NRLS_HEADER_SIZE];
    if ((unsigned)dtype >= sizeof(sizes) / sizeof(sizes[0]) || (values == NULL && num_samples > 0)) { errno = EINVAL; return -1; }
    const size_t payload = (size_t)num_samples * c->sample_size * sizes[dtype];
    nerl_client__header(header, (uint8_t)dtype, 0, num_samples, c->sample_size);
    if (c->transport == NERL_CLIENT_UDP)
    {
        /* one datagram per frame: header + payload must be contiguous */
        unsigned char buf[65536];
        if (payload + NRLS_HEADER_SIZE > sizeof(buf)) { errno = EMSGSIZE; return -1; }
        memcpy(buf, header, NRLS_HEADER_SIZE);
        memcpy(buf + NRLS_HEADER_SIZE, values, payload);
        if (nerl_client__write(c, buf, payload + NRLS_HEADER_SIZE) != 0) return -1;
    }
    else if (nerl_client__write(c, header, sizeof(header)) != 0 || nerl_client__write(c, values, payload) != 0)
    {
        return -1;
    }
    c->samples_sent += num_samples;
    return 0;
}

static inline int nerl_client_send_f32(nerl_client *c, const float *values, uint32_t num_samples)
{
    return nerl_client_send(c, values, num_samples, NRLS_FLOAT32);
}

static inline int nerl_client_send_u8(nerl_client *c, const uint8_t *values, uint32_t num_samples)
{
    return nerl_client_send(c, values, num_samples, NRLS_UINT8);
}

/* Closes the client; end_of_stream != 0 tells the source that no more data will come. */
static inline void nerl_client_close(nerl_client *c, int end_of_stream)
{
    if (c->fd < 0) return;
    if (end_of_stream)
    {
        unsigned char header[NRLS_HEADER_SIZE];
        nerl_client__header(header, NRLS_FLOAT32, NRLS_FLAG_EOS, 0, c->sample_size);
        nerl_client__write(c, header, sizeof(header));
    }
    close(c->fd);
    c->fd = -1;
}

#ifdef __cplusplus
} /* extern "C" */
#endif

#endif /* NERLNET_SENSOR_CLIENT_H */
