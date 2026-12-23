"""
Camera -> Nerlnet (OpenCV). Works with USB/built-in cameras, video files and RTSP.

Source args to pair with (CHW layout, matches torch conv2d inputs):
    driver=tcp;port=5555;shape=1x64x64       (gray)   or   shape=3x64x64 (color)

Frames are sent as float32 in [0,1] by default, or raw uint8 with --uint8
(set the experiment nerltensorType to float16/float to let the source convert,
and train_params input_scale=0.00392 for torch workers when sending uint8).
"""
import time

from ..protocol import NrlsDType
from ..stream import open_stream


def frames(device="0", width=64, height=64, gray=False, as_uint8=False):
    """Yields frames as numpy arrays of shape (C, H, W)."""
    try:
        import cv2
        import numpy as np
    except ImportError as err:
        raise SystemExit("camera streaming needs: pip install opencv-python numpy") from err
    cap = cv2.VideoCapture(int(device) if str(device).isdigit() else device)
    if not cap.isOpened():
        raise SystemExit(f"cannot open camera/video '{device}'")
    try:
        while True:
            ok, frame = cap.read()
            if not ok:
                return
            frame = cv2.resize(frame, (width, height), interpolation=cv2.INTER_AREA)
            if gray:
                img = cv2.cvtColor(frame, cv2.COLOR_BGR2GRAY)[None, :, :]
            else:
                img = cv2.cvtColor(frame, cv2.COLOR_BGR2RGB).transpose(2, 0, 1)
            yield img if as_uint8 else img.astype(np.float32) / 255.0
    finally:
        cap.release()


def run(url, device="0", width=64, height=64, gray=False, fps=15.0, as_uint8=False):
    channels = 1 if gray else 3
    dtype = NrlsDType.UINT8 if as_uint8 else NrlsDType.FLOAT32
    kwargs = {"dtype": dtype}
    if not url.startswith("http"):
        kwargs["rate_hz"] = fps
    sent, t0 = 0, time.time()
    with open_stream(url, (channels, height, width), **kwargs) as stream:
        for img in frames(device, width, height, gray, as_uint8):
            stream.send(img.reshape(1, -1))
            sent += 1
            if sent % 100 == 0:
                print(f"[nerlSensors] {sent} frames, {sent / (time.time() - t0):.1f} fps")
    return 0
