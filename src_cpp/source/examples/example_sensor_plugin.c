/*
 * Example Nerlnet sensor plugin (sdk/nerlnet_sensor.h, ABI v1).
 *
 * Simulates a robot arm: each sample holds `joints` joint angles followed by
 * their angular velocities (sample_size = 2 * joints), at `rate_hz` Hz.
 * `count` limits the number of samples (0 = endless).
 *
 * Build : part of the Nerlnet CMake build (target nerl_sensor_example)
 * Use   : DC source  type "sensor", args
 *         "driver=plugin;path=<NERLNET_HOME>/build/release/libnerl_sensor_example.so;joints=6;rate_hz=50"
 *         (<NERLNET_HOME> = absolute path of the checkout on the device; dlopen does not expand ~)
 *
 * Copy this file as the starting point for a real device (camera SDK,
 * ROS bridge, CAN bus, serial IMU ...): fill create/start/read/stop.
 */
#include "nerlnet_sensor.h"

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

typedef struct robot_arm
{
    unsigned joints;
    double rate_hz;
    unsigned long long count;
    unsigned long long produced;
    int running;
    char error[128];
} robot_arm;

/* Minimal "key=value;key=value" lookup. */
static double param_double(const char *params, const char *key, double fallback)
{
    size_t klen = strlen(key);
    const char *p = params;
    while (p && *p)
    {
        while (*p == ' ' || *p == ';') p++;
        if (strncmp(p, key, klen) == 0 && p[klen] == '=') return atof(p + klen + 1);
        p = strchr(p, ';');
    }
    return fallback;
}

static void sleep_seconds(double s)
{
    struct timespec ts;
    ts.tv_sec = (time_t)s;
    ts.tv_nsec = (long)((s - (double)ts.tv_sec) * 1e9);
    nanosleep(&ts, NULL);
}

static void *arm_create(const char *params, char *err, size_t err_len)
{
    robot_arm *arm = (robot_arm *)calloc(1, sizeof(robot_arm));
    if (!arm)
    {
        snprintf(err, err_len, "out of memory");
        return NULL;
    }
    arm->joints = (unsigned)param_double(params, "joints", 6);
    arm->rate_hz = param_double(params, "rate_hz", 0);
    arm->count = (unsigned long long)param_double(params, "count", 0);
    if (arm->joints == 0 || arm->joints > 64)
    {
        snprintf(err, err_len, "joints must be in [1,64]");
        free(arm);
        return NULL;
    }
    return arm;
}

static int arm_get_info(void *self, nerl_sensor_info *info)
{
    robot_arm *arm = (robot_arm *)self;
    memset(info, 0, sizeof(*info));
    info->sample_size = 2 * arm->joints;
    info->dims[0] = 2;
    info->dims[1] = arm->joints;
    info->rate_hz = arm->rate_hz;
    return NERL_SENSOR_OK;
}

static int arm_start(void *self)
{
    ((robot_arm *)self)->running = 1;
    return NERL_SENSOR_OK;
}

static int arm_read(void *self, float *out, uint32_t max_samples, int timeout_ms)
{
    robot_arm *arm = (robot_arm *)self;
    (void)timeout_ms;
    if (!arm->running) return NERL_SENSOR_ERROR;
    uint32_t n = 0;
    while (n < max_samples)
    {
        if (arm->count && arm->produced >= arm->count) return n ? (int)n : NERL_SENSOR_EOF;
        double t = (double)arm->produced * 0.02;
        for (unsigned j = 0; j < arm->joints; j++)
        {
            double w = 0.5 + 0.25 * j;
            out[n * 2 * arm->joints + j] = (float)sin(w * t);
            out[n * 2 * arm->joints + arm->joints + j] = (float)(w * cos(w * t));
        }
        arm->produced++;
        n++;
        if (arm->rate_hz > 0)
        {
            sleep_seconds(1.0 / arm->rate_hz);
            break;
        }
    }
    return (int)n;
}

static void arm_stop(void *self) { ((robot_arm *)self)->running = 0; }
static void arm_destroy(void *self) { free(self); }
static const char *arm_last_error(void *self) { return ((robot_arm *)self)->error; }

static const nerl_sensor_api ROBOT_ARM_API = {
    NERL_SENSOR_ABI_VERSION, "robot_arm_example",
    arm_create, arm_get_info, arm_start, arm_read, arm_stop, arm_destroy, arm_last_error};

NERL_SENSOR_EXPORT const nerl_sensor_api *nerl_sensor_entry(void) { return &ROBOT_ARM_API; }
