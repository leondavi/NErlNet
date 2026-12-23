/*
 * Nerlnet Sensor SDK - stable C ABI (v1)
 * ---------------------------------------
 * Attach any data producer (camera, robot telemetry, IMU, LiDAR, microphone,
 * PLC, simulator ...) to a Nerlnet source.
 *
 * There are three ways to feed a Nerlnet "sensor" source (DC source type
 * "sensor", see docs in src_cpp/source/README.md):
 *
 *  1. Network stream  (driver=tcp | driver=udp | HTTP POST /pushSamples)
 *     Your process sends NRLS frames (format below). Language agnostic;
 *     ready-made clients: src_py/nerlSensors (Python) and
 *     sdk/nerlnet_sensor_client.h (header-only C/C++).
 *
 *  2. Plugin          (driver=plugin;path=/abs/path/libmysensor.so)
 *     Implement the nerl_sensor_api below in a shared library and export
 *     nerl_sensor_entry(). Nerlnet loads it in-process (zero copy, no network).
 *     Works from C, C++, Rust (extern "C"), Zig ...
 *
 *  3. Built-in drivers (driver=camera | synthetic | csv)
 *
 * Every sample is a flat vector of `sample_size` float32 values (features
 * followed by labels, when training). Sources group samples into batches of
 * the DC batchSize and encode them as NerlTensors.
 *
 * ---------------------------------------------------------------------------
 * NRLS wire frame (all integers little-endian):
 *
 *   offset size  field
 *   0      4     magic       'N' 'R' 'L' 'S'
 *   4      1     version     1
 *   5      1     dtype       0=float32 1=float64 2=int32 3=int16 4=uint8
 *   6      2     flags       bit0: end-of-stream (no more frames will follow)
 *   8      4     num_samples
 *   12     4     sample_size (elements per sample)
 *   16     ...   payload     num_samples * sample_size * sizeof(dtype), row-major
 *
 * TCP: frames are concatenated on the stream. UDP: exactly one frame per
 * datagram (<= 65507 bytes). HTTP: one or more frames in the POST body.
 * ---------------------------------------------------------------------------
 */
#ifndef NERLNET_SENSOR_H
#define NERLNET_SENSOR_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define NERL_SENSOR_ABI_VERSION 1u

#define NERL_SENSOR_OK        0
#define NERL_SENSOR_TIMEOUT   0   /* read(): no sample within timeout */
#define NERL_SENSOR_EOF      (-1) /* read(): stream ended, no more samples */
#define NERL_SENSOR_ERROR    (-2) /* any call: failure, see last_error() */

#define NERL_SENSOR_MAX_DIMS 3

#define NRLS_MAGIC_0 'N'
#define NRLS_MAGIC_1 'R'
#define NRLS_MAGIC_2 'L'
#define NRLS_MAGIC_3 'S'
#define NRLS_VERSION 1u
#define NRLS_HEADER_SIZE 16u
#define NRLS_FLAG_EOS 0x0001u

typedef enum nrls_dtype {
    NRLS_FLOAT32 = 0,
    NRLS_FLOAT64 = 1,
    NRLS_INT32   = 2,
    NRLS_INT16   = 3,
    NRLS_UINT8   = 4
} nrls_dtype;

typedef struct nerl_sensor_info {
    uint32_t sample_size;                 /* elements per sample (required)            */
    uint32_t dims[NERL_SENSOR_MAX_DIMS];  /* logical shape, e.g. {64,64,1}; 0 = unused */
    double   rate_hz;                     /* nominal sample rate, 0 if unknown         */
} nerl_sensor_info;

typedef struct nerl_sensor_api {
    uint32_t    abi_version;   /* must be NERL_SENSOR_ABI_VERSION */
    const char* name;          /* short driver name, e.g. "realsense" */

    /* Create an instance from the source's args string (the full
     * "key=value;key=value" text from the DC). Return NULL on failure and
     * write a message into err (err_len bytes). */
    void* (*create)(const char* params, char* err, size_t err_len);

    /* Describe the samples this instance produces. Called after create(). */
    int   (*get_info)(void* self, nerl_sensor_info* info);

    /* Start producing (open device, connect, spawn threads...). */
    int   (*start)(void* self);

    /* Block up to timeout_ms for data and write up to max_samples samples
     * (max_samples * sample_size floats) into out.
     * Return: number of samples written (>0), NERL_SENSOR_TIMEOUT (0),
     * NERL_SENSOR_EOF or NERL_SENSOR_ERROR. Called from a single Nerlnet
     * capture thread. */
    int   (*read)(void* self, float* out, uint32_t max_samples, int timeout_ms);

    /* Stop producing; read() may be called again only after start(). */
    void  (*stop)(void* self);

    /* Free the instance. */
    void  (*destroy)(void* self);

    /* Optional (may be NULL): human readable description of the last error. */
    const char* (*last_error)(void* self);
} nerl_sensor_api;

#if defined(_WIN32)
#  define NERL_SENSOR_EXPORT __declspec(dllexport)
#else
#  define NERL_SENSOR_EXPORT __attribute__((visibility("default")))
#endif

/* Every plugin exports exactly this symbol. */
typedef const nerl_sensor_api* (*nerl_sensor_entry_fn)(void);
#define NERL_SENSOR_ENTRY_SYMBOL "nerl_sensor_entry"

#ifdef __cplusplus
} /* extern "C" */
#endif

#endif /* NERLNET_SENSOR_H */
