"""SensorStream TCP send timeout and frame-sync handling (no Nerlnet needed)."""
import socket
import unittest

from nerlSensors.stream import SensorStream


class TcpSendTimeoutTests(unittest.TestCase):
    def setUp(self):
        # a sensor source that accepts the connection but never reads (stalled consumer)
        self.server = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        self.server.bind(("127.0.0.1", 0))
        self.server.listen(1)
        self.port = self.server.getsockname()[1]
        self.peers = []

    def tearDown(self):
        for peer in self.peers:
            peer.close()
        self.server.close()

    def _accept(self):
        peer, _ = self.server.accept()
        peer.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
        self.peers.append(peer)

    def test_connect_timeout_does_not_bound_sends(self):
        stream = SensorStream("127.0.0.1", self.port, 4, connect_timeout=0.2, retries=1)
        self._accept()
        try:
            # before the fix the 0.2 s connect timeout stayed on the socket and limited sendall()
            self.assertIsNone(stream._sock.gettimeout())
        finally:
            stream.close()

    def test_failed_send_closes_the_out_of_sync_stream(self):
        stream = SensorStream("127.0.0.1", self.port, 1024, connect_timeout=1.0, retries=1, send_timeout=0.2)
        self._accept()
        self.assertEqual(stream._sock.gettimeout(), 0.2)
        try:
            import numpy as np
            big_batch = np.zeros((16 * 1024, 1024), dtype=np.float32)   # 64 MB frame: cannot be buffered
        except ImportError:
            big_batch = [[0.0] * 1024 for _ in range(16 * 1024)]
        with self.assertRaises(ConnectionError):
            stream.send(big_batch)
        # part of the frame was written: the next frame would start mid-frame, so the stream is closed
        self.assertIsNone(stream._sock)
        with self.assertRaises(ConnectionError):
            stream.send([0.0] * 1024)
        stream.close(end_of_stream=True)   # no AttributeError on a closed stream


if __name__ == "__main__":
    unittest.main()
