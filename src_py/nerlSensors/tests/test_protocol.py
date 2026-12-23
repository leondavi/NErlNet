"""Unit tests for the NRLS protocol and the TCP/UDP clients (no Nerlnet needed)."""
import socket
import struct
import threading
import unittest

from nerlSensors.protocol import NrlsDType, decode_frame, encode_eos_frame, encode_frame, FRAME_HEADER_SIZE
from nerlSensors.stream import SensorStream


class ProtocolTests(unittest.TestCase):
    def test_header_layout(self):
        frame = encode_frame([1.0, 2.0, 3.0, 4.0], sample_size=2)
        self.assertEqual(frame[:4], b"NRLS")
        magic, ver, dtype, flags, n, ss = struct.unpack_from("<4sBBHII", frame)
        self.assertEqual((ver, dtype, flags, n, ss), (1, 0, 0, 2, 2))
        self.assertEqual(len(frame), FRAME_HEADER_SIZE + 4 * 4)

    def test_roundtrip_dtypes(self):
        for dtype in NrlsDType:
            values = [1, 2, 3, 4, 5, 6]
            header, decoded = decode_frame(encode_frame(values, 3, dtype))
            self.assertEqual(header["num_samples"], 2)
            self.assertEqual([round(v) for v in decoded], values)

    def test_nested_rows_and_errors(self):
        header, _ = decode_frame(encode_frame([[1, 2], [3, 4], [5, 6]], 2))
        self.assertEqual(header["num_samples"], 3)
        with self.assertRaises(ValueError):
            encode_frame([1, 2, 3], 2)

    def test_eos(self):
        header, values = decode_frame(encode_eos_frame(5))
        self.assertEqual((header["flags"], header["num_samples"], values), (1, 0, []))

    def test_numpy(self):
        try:
            import numpy as np
        except ImportError:
            self.skipTest("numpy not installed")
        arr = np.arange(12, dtype=np.float64).reshape(4, 3)
        header, values = decode_frame(encode_frame(arr, 3, NrlsDType.FLOAT32))
        self.assertEqual(header["num_samples"], 4)
        self.assertEqual(values[-1], 11.0)


class TransportTests(unittest.TestCase):
    def test_tcp_stream_delivers_frames(self):
        server = socket.socket()
        server.bind(("127.0.0.1", 0))
        server.listen(1)
        port = server.getsockname()[1]
        received = bytearray()

        def serve():
            conn, _ = server.accept()
            with conn:
                while chunk := conn.recv(65536):
                    received.extend(chunk)

        thread = threading.Thread(target=serve)
        thread.start()
        with SensorStream("127.0.0.1", port, sample_shape=(3,)) as stream:
            stream.send([1, 2, 3])
            stream.send([[4, 5, 6], [7, 8, 9]])
        thread.join(timeout=5)
        server.close()
        first, _ = decode_frame(bytes(received))
        self.assertEqual(first["num_samples"], 1)
        self.assertEqual(stream.samples_sent, 3)

    def test_udp_splits_large_batches(self):
        server = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        server.bind(("127.0.0.1", 0))
        server.settimeout(2)
        port = server.getsockname()[1]
        stream = SensorStream("127.0.0.1", port, sample_shape=(1000,), transport="udp")
        rows = [[float(i)] * 1000 for i in range(40)]  # 160 KB > one datagram on any OS
        stream.send(rows)
        total = 0
        while total < 40:
            header, _ = decode_frame(server.recv(65536))
            total += header["num_samples"]
        stream.close()
        server.close()
        self.assertEqual(total, 40)


if __name__ == "__main__":
    unittest.main()
