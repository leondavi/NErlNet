"""
nerlSensors - attach real sensors (cameras, robots, IMUs, microphones, simulators)
to Nerlnet "sensor" sources.

A Nerlnet sensor source (DC source type "sensor") receives NRLS frames
(see src_cpp/source/sdk/nerlnet_sensor.h) over TCP, UDP or HTTP and turns them
into NerlTensor batches for the edge workers.

Quick start::

    from nerlSensors import SensorStream
    with SensorStream("10.0.0.21", 5555, sample_shape=(5,)) as stream:
        stream.send([0.1, 0.2, 0.3, 0.4, 0.5])        # one sample
        stream.send(numpy_array_of_shape_N_by_5)        # N samples

DC source entry for this stream::

    {"name": "s1", "port": "8085", "frequency": "50", "policy": "0",
     "epochs": "1", "type": "2", "args": "driver=tcp;port=5555;shape=5"}
"""
from .protocol import NrlsDType, encode_frame, encode_eos_frame, FRAME_HEADER_SIZE
from .stream import SensorStream, HttpSensorStream, open_stream

__all__ = ["NrlsDType", "encode_frame", "encode_eos_frame", "FRAME_HEADER_SIZE",
           "SensorStream", "HttpSensorStream", "open_stream"]
__version__ = "1.7.0"
