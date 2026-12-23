# Nerlnet Sources & Sensor API

Sources feed data batches (NerlTensors) to the edge workers. This directory is
the native **source NIF** (`libsource_nif.so`, Erlang module `sourceNIF`):

* **CSV sources** – the experiment's CSV piece is parsed natively into NerlTensor
  batches (CRLF files, scientific notation and header rows are handled).
* **Live sources** – cameras, robots, IMUs, microphones, simulators or any
  program stream samples into Nerlnet through one of the **sensor drivers**.
* **Quantized transmission** – sensors produce FP32, the source transmits the
  experiment's wire type (`float16`, `bfloat16`, `uint8`, `int8`, ...).

```
 camera / robot / script ──NRLS frames──▶ driver ──▶ ring buffer ──▶ batches ──▶ routers ──▶ clients ──▶ workers
  (tcp · udp · http · plugin · camera)     (C++ thread)  (bounded)    (wire dtype)
```

## 1. Declare a sensor source

In the distributed config (`dc_*.json`) a source of type **`"2"` (sensor)** takes its
driver from the optional `args` field (`key=value;key=value`):

```json
"sources": [
  { "name": "s1", "port": "8085", "frequency": "30", "policy": "1", "epochs": "1",
    "type": "2", "args": "driver=tcp;port=5555;shape=3x64x64" }
]
```

| `type` | meaning |
|---|---|
| `"0"` csv | data shipped by the API server from the experiment's CSV (default) |
| `"1"` camDummy | synthetic stream (test signals / camera stand-in), driver `synthetic` |
| `"2"` sensor | live stream, driver chosen by `args` (default `push`) |

The experiment flow still lists the source in its phases: `numOfBatches` is the
number of batches streamed in that phase (`0` = until the phase is stopped or the
stream ends), `workers` the targets, and **`nerltensorType` the wire type** — e.g.
`"float16"` halves the bandwidth of an FP32 sensor (quantized run). The CSV piece
shipped by the API server is ignored for live sources.

## 2. Drivers

| driver | how data arrives | key arguments |
|---|---|---|
| `tcp` | producers connect to the source host | `port=5555` `bind=0.0.0.0` `shape=…`/`sample_size=…` `max_clients=16` `max_frame_mb=64` |
| `udp` | one NRLS frame per datagram | `port=5556` `bind` `shape` |
| `push` | HTTP `POST http://<source host>:<source port>/pushSamples` (no extra port) | `shape` |
| `plugin` | your shared library implementing [`sdk/nerlnet_sensor.h`](sdk/nerlnet_sensor.h), in process | `path=/abs/libmysensor.so` + any plugin keys |
| `camera` | OpenCV `VideoCapture` (built when OpenCV is found, `-DNERL_OPENCV=AUTO|ON|OFF`) | `device=0\|file.mp4\|rtsp://…` `width` `height` `gray` `layout=chw\|hwc` `normalize=1` `rate_hz` `flip` `labels=…` |
| `synthetic` | generated: `pattern=gaussian\|sine\|image` | `shape` `features` `classes` `labels` `rate_hz` `count` `seed` `noise` |
| `csv` | replay a CSV file as a stream | `file=…` `loop=0\|1` `rate_hz` `start_row` `rows` `delimiter` |

Common arguments: `buffer=<samples>` (default 64 batches), `overflow=drop_oldest|drop_newest|block`
(live sensors keep the freshest data by default; file replays never drop).
With `overflow=block`, a frame pushed to `/pushSamples` waits at most `push_timeout_ms`
(default 1000) for room in a full inbox, then the push fails with `buffer_full`.

A **sample** is a flat vector of `shape` values (features followed by labels when
training). `shape=3x64x64` and `sample_size=12288` are equivalent; up to 3 dims.

## 3. Attach a device

### Python (cameras, ROS 2, serial devices, scripts) — `src_py/nerlSensors`

```python
from nerlSensors import SensorStream
with SensorStream("10.0.0.21", 5555, sample_shape=(6,)) as stream:   # driver=tcp;port=5555;shape=6
    while robot.running:
        stream.send(robot.read_joints())            # one sample, or an (N, 6) numpy array
```

Ready-made adapters:

```bash
python3 -m nerlSensors synthetic --url tcp://10.0.0.21:5555 --shape 5 --rate 50
python3 -m nerlSensors camera    --url tcp://10.0.0.21:5555 --width 64 --height 64 --gray --fps 15
python3 -m nerlSensors replay    --url udp://10.0.0.21:5556 --csv telemetry.csv --rate 100
python3 -m nerlSensors.examples.ros2_bridge --url tcp://10.0.0.21:5555 --topic /joint_states --type joint_states
python3 -m nerlSensors.examples.serial_sensor --url tcp://10.0.0.21:5555 --port /dev/ttyUSB0
```

`http://<host>:<source port>` URLs use the `push` driver (works through firewalls).

### C / C++ (robot controllers, embedded Linux) — header only

```c
#include "nerlnet_sensor_client.h"            /* src_cpp/source/sdk */
nerl_client c;
nerl_client_open(&c, "10.0.0.21", 5555, NERL_CLIENT_TCP, 6);
nerl_client_send_f32(&c, joints, 1);          /* 1 sample of 6 floats */
nerl_client_close(&c, 1);                     /* 1 = end of stream */
```

### In-process plugin (zero copy, any language with a C ABI)

Implement `nerl_sensor_api` (create / get_info / start / read / stop / destroy) and
export `nerl_sensor_entry()`. Start from
[`examples/example_sensor_plugin.c`](examples/example_sensor_plugin.c) (a simulated
robot arm, built as `libnerl_sensor_example.so`):

```json
"args": "driver=plugin;path=/home/me/NErlNet/build/release/libnerl_sensor_example.so;joints=6;rate_hz=50"
```

`path` is passed to `dlopen` as is: give the absolute path of the library on the device that
runs the source (`<NERLNET_HOME>/build/release/...` for the example plugin, where `NERLNET_HOME`
is that device's checkout; `~` and environment variables are not expanded).

### Any language: the NRLS frame

16-byte little-endian header + row-major payload:
`"NRLS"` · version `1` · dtype (`0` f32, `1` f64, `2` i32, `3` i16, `4` u8) · flags (bit0 = end of stream) ·
`num_samples:u32` · `sample_size:u32` · payload. TCP: concatenated frames. UDP: one frame
per datagram. HTTP: frames in the POST body. Frames whose sample size differs from
the source's are rejected (counted as `frames_rejected`).

## 4. Erlang API (`sourceNIF`)

```erlang
{ok, Src} = sourceNIF:set_source_nif(sensor, float, BatchSize, "driver=tcp;port=5555;shape=6"),
ok = sourceNIF:source_start_nif(Src),
ok = sourceNIF:source_set_output_nif(Src, float16, BatchSize),      % per phase
{ok, Batches, more | eos} = sourceNIF:source_get_batches_nif(Src, MaxBatches, TimeoutMs),
{ok, Accepted} = sourceNIF:source_push_nif(Src, NrlsFrames),
#{driver := _, shape := _, samples_received := _, samples_dropped := _} = sourceNIF:source_info_nif(Src),
{ok, Batches, SampleSize, NumSamples} = sourceNIF:parse_csv(CsvBinary, BatchSize, float).
```

All blocking calls run on dirty schedulers; no C++ exception crosses into the VM
(errors are `{error, Binary}`; malformed arguments raise `badarg`).

## 5. NerlTensor wire types

| type | layout | bytes/value |
|---|---|---|
| `float`, `double`, `int32`, `int16` | legacy: 3 dims stored as the element type, then data | 4, 8, 4, 2 |
| `float16`, `bfloat16`, `uint8`, `int8` | compact: 3 × `uint32` dims, then data | 2, 2, 1, 1 |

Conversions are shared with the backend-independent `nerlTensorNIF`
(`src_cpp/nerltensor`), e.g. `nerlTensorNIF:quantize({Bin, float}, float16)`.
Integer types round half to even and saturate.

## 6. Tests

```bash
tests/NerlnetSourceNifTest.sh            # native C++ + Erlang (in BEAM) + Python SDK tests
```

## Files

| file | role |
|---|---|
| `SourceNIF.{h,cpp}` | Erlang NIF interface (`sourceNIF`) |
| `Source.{h,cpp}` | `StreamSource`: driver + capture thread + bounded buffer + batching |
| `SourceCore.{h,cpp}` | params, bounded sample ring, NRLS frames, CSV parser |
| `drivers/` | `csv`, `synthetic`, `tcp`/`udp`/`push`, `plugin`, `camera` drivers |
| `sdk/nerlnet_sensor.h` | stable C ABI for plugins + NRLS frame definition |
| `sdk/nerlnet_sensor_client.h` | header-only C/C++ streaming client |
| `examples/example_sensor_plugin.c` | plugin template (simulated robot arm) |
| `tests/source_core_tests.cpp` | native unit tests |
