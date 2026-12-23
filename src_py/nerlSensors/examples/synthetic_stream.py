"""Synthetic test signal: verifies the whole path producer -> source -> workers."""
import math
import random

from ..stream import open_stream


def run(url, sample_size=5, rate_hz=50.0, count=0):
    with open_stream(url, (sample_size,), **({} if url.startswith("http") else {"rate_hz": rate_hz})) as stream:
        t = 0
        while count == 0 or t < count:
            sample = [math.sin(0.05 * t + k) + random.gauss(0, 0.05) for k in range(sample_size)]
            stream.send(sample)
            t += 1
    return 0
