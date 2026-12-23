"""
Serial (UART) sensor -> Nerlnet, e.g. an Arduino/ESP32 printing comma separated readings:
    "0.12,0.98,-9.81\n"

    python3 -m nerlSensors.examples.serial_sensor --url tcp://10.0.0.21:5555 --port /dev/ttyUSB0 --baud 115200
"""
import argparse
import sys

from ..stream import open_stream


def main(argv=None):
    parser = argparse.ArgumentParser(description="serial line sensor -> Nerlnet")
    parser.add_argument("--url", required=True)
    parser.add_argument("--port", required=True)
    parser.add_argument("--baud", type=int, default=115200)
    args = parser.parse_args(argv)
    try:
        import serial
    except ImportError:
        print("pip install pyserial", file=sys.stderr)
        return 1
    stream = None
    with serial.Serial(args.port, args.baud, timeout=1) as dev:
        for raw in iter(dev.readline, None):
            try:
                sample = [float(v) for v in raw.decode(errors="ignore").strip().split(",") if v]
            except ValueError:
                continue
            if not sample:
                continue
            if stream is None:
                print(f"[nerlSensors] sample_size={len(sample)}")
                stream = open_stream(args.url, (len(sample),))
            stream.send(sample)
    return 0


if __name__ == "__main__":
    sys.exit(main())
