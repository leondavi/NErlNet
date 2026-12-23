"""
Command line sensor streamer.

    python3 -m nerlSensors synthetic --url tcp://127.0.0.1:5555 --shape 5 --rate 50
    python3 -m nerlSensors camera    --url tcp://10.0.0.21:5555 --width 64 --height 64 --gray
    python3 -m nerlSensors replay    --url udp://10.0.0.21:5556 --csv data.csv --rate 100
"""
import argparse
import sys

from .examples import camera_stream, csv_replay, synthetic_stream


def main(argv=None):
    parser = argparse.ArgumentParser(prog="nerlSensors", description="Stream sensor data to a Nerlnet sensor source")
    sub = parser.add_subparsers(dest="command", required=True)

    syn = sub.add_parser("synthetic", help="sine/gaussian test signal")
    syn.add_argument("--url", required=True, help="tcp://host:port | udp://host:port | http://host:sourcePort")
    syn.add_argument("--shape", type=int, default=5, help="values per sample")
    syn.add_argument("--rate", type=float, default=50.0, help="samples per second")
    syn.add_argument("--count", type=int, default=0, help="number of samples (0 = endless)")

    cam = sub.add_parser("camera", help="OpenCV camera / video file / RTSP stream")
    cam.add_argument("--url", required=True)
    cam.add_argument("--device", default="0", help="camera index, file path or rtsp:// url")
    cam.add_argument("--width", type=int, default=64)
    cam.add_argument("--height", type=int, default=64)
    cam.add_argument("--gray", action="store_true")
    cam.add_argument("--fps", type=float, default=15.0)
    cam.add_argument("--uint8", action="store_true", help="send raw pixels as uint8 (4x less bandwidth)")

    rep = sub.add_parser("replay", help="replay a numeric CSV file as a live stream")
    rep.add_argument("--url", required=True)
    rep.add_argument("--csv", required=True)
    rep.add_argument("--rate", type=float, default=100.0)
    rep.add_argument("--loop", action="store_true")

    args = parser.parse_args(argv)
    if args.command == "synthetic":
        return synthetic_stream.run(args.url, args.shape, args.rate, args.count)
    if args.command == "camera":
        return camera_stream.run(args.url, args.device, args.width, args.height, args.gray, args.fps, args.uint8)
    return csv_replay.run(args.url, args.csv, args.rate, args.loop)


if __name__ == "__main__":
    sys.exit(main())
