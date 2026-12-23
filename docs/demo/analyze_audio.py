#!/usr/bin/env python3
"""Soundtrack analysis for the Nerlnet demo video.

Prints the per-second loudness profile, the tempo and the beat grid of an audio
file, so that the 60-second segment and the scene cuts can be aligned to the music.
Requires ffmpeg on PATH and numpy.

    python3 analyze_audio.py "Distributed Demo.mp3"

Author: David Leon. License: GPL-3.0.
"""
import subprocess
import sys

import numpy as np

SR, HOP, NFFT = 22050, 256, 1024


def decode(path):
    raw = subprocess.run(["ffmpeg", "-v", "error", "-i", path, "-ac", "1", "-ar", str(SR), "-f", "f32le", "-"],
                         check=True, capture_output=True).stdout
    return np.frombuffer(raw, dtype=np.float32)


def main(path):
    x = decode(path)
    print(f"duration {len(x) / SR:.2f} s")
    n = len(x) // SR
    db = 20 * np.log10(np.sqrt((x[:n * SR].reshape(n, SR) ** 2).mean(1)) + 1e-9)
    for i, d in enumerate(db):
        print(f"{i:4d}s {d:6.1f} " + "#" * int(max(0, d + 40)))
    # spectral flux onset envelope
    frames = (len(x) - NFFT) // HOP
    idx = np.arange(NFFT)[None, :] + HOP * np.arange(frames)[:, None]
    spec = np.log1p(100 * np.abs(np.fft.rfft(x[idx] * np.hanning(NFFT).astype(np.float32), axis=1)))
    flux = np.concatenate([[0], np.maximum(0, np.diff(spec, axis=0)).sum(1)])
    fps = SR / HOP
    t = np.arange(len(flux)) / fps
    sig = flux / flux.std()
    best = None
    for bpm in np.arange(70, 180, 0.05):
        p = 60 / bpm
        for ph in np.arange(0, p, 0.01):
            bt = np.arange(ph, t[-1], p)
            s = np.interp(bt, t, sig).mean()
            if best is None or s > best[0]:
                best = (s, bpm, ph)
    _, bpm, ph = best
    print(f"tempo {bpm:.2f} BPM, beat {60 / bpm:.4f} s, bar {240 / bpm:.4f} s, first beat ~{ph:.3f} s "
          "(onset envelope lags ~0.05 s; the video uses 0.29 s)")


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "Distributed Demo.mp3")
