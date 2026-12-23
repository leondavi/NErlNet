"""Replays a numeric CSV (e.g. recorded robot telemetry) as a live stream."""
import csv

from ..stream import open_stream


def _rows(path):
    with open(path, newline="") as f:
        for row in csv.reader(f):
            try:
                yield [float(v) for v in row]
            except ValueError:
                continue  # header or malformed row


def run(url, path, rate_hz=100.0, loop=False):
    first = next(_rows(path), None)
    if first is None:
        raise SystemExit(f"{path}: no numeric rows")
    kwargs = {} if url.startswith("http") else {"rate_hz": rate_hz}
    with open_stream(url, (len(first),), **kwargs) as stream:
        while True:
            for row in _rows(path):
                stream.send(row)
            if not loop:
                break
        stream.close(end_of_stream=True)
    return 0
