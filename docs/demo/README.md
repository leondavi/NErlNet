# Nerlnet 60-second demo video

Source of the 60-second Nerlnet demo video (1920×1080, 60 fps). Every frame is drawn
procedurally on an HTML canvas — including the pseudo-3D hero sequence (sensor → tube →
brain-chip worker) — and rendered frame by frame in headless Chrome, so the video can be
regenerated exactly, edited as code and re-timed to another soundtrack.
No rendered media is stored in the repository.

| File | Purpose |
|---|---|
| `demo.html`, `demo.js` | The animation. `window.renderFrame(t)` draws the frame at time `t` (pure function of `t`). |
| `render.mjs` | Drives headless Chrome (puppeteer-core): key-frame stills or the full video as lossless chunks. |
| `build.sh` | End-to-end build: audio cut/normalization, frame rendering, final H.264/AAC encode, stills, 10 s preview (MP4 + GIF). |
| `analyze_audio.py` | Loudness profile, tempo and beat grid of the soundtrack (used to pick the segment and the cuts). |

## Regenerate

Requirements: Node.js ≥ 18, ffmpeg, Google Chrome (set `CHROME=/path/to/chrome` if it is not in
the default macOS location), Python 3 + numpy for `analyze_audio.py`.

```bash
cd docs/demo
npm install                                   # puppeteer-core only (uses the installed Chrome)
./build.sh "/path/to/Distributed Demo.mp3" out [shots_dir]
# -> out/Nerlnet_Demo_60s_1080p.mp4, out/stills/*.png, out/stills/Nerlnet_Demo_preview_10s.{mp4,gif}
```

`shots_dir` (optional) holds two UI screenshots used in the industry scene:
`nerldesigner.png` (NerlDesigner, cluster view) and `nerlworld.png` (NerlWorld, results view),
with status bars cropped. Without it the scene shows stylized windows.

Previews while editing:

```bash
node render.mjs --stills=9,14.2,30 --out=out/stills     # key frames at 1920x1080
open "demo.html?ss=1&t=14.2"                           # one frame in a browser
```

`render.mjs` options: `--ss=2` supersampling (frames are drawn at 3840×2160 and downscaled with
Lanczos), `--workers=5` parallel Chrome instances, `--mb=0` disables sub-frame motion blur,
`--from/--to` frame range.

## Soundtrack and timing

`analyze_audio.py` finds 112.5 BPM with the first beat at ≈0.29 s. The video uses the first
60 s of the track (natural start and build-up, drop at 17.36 s, lift at 51.49 s, cut on a
4-bar boundary at 60 s) with a 1 s fade-in, a 2 s fade-out and +1.55 dB gain (≈ −14 LUFS
integrated, true peak ≈ −3.4 dBFS). Scene cuts sit on the beat grid (`T` in `demo.js`):

| Time (s) | Scene |
|---|---|
| 0.00 – 4.56 | Brand open: Nerlnet mark, wordmark, tagline |
| 4.56 – 17.36 | Hero (3D): sensor emits a NerlTensor packet → glass tube → brain-chip worker shatters it into binary, neural pulses, illustrative outputs (class probabilities, tokens, feature maps, signal/clusters) → pull back: one worker among many |
| 17.36 – 25.89 | Distributed system graph on the drop: devices, mainServer/apiServer, sources, routers, clients, workers; control, data and result edges |
| 25.89 – 34.42 | Federated learning: local training, updates, aggregation, global model; strategies, privacy, compression, topologies; illustrative accuracy curve |
| 34.42 – 42.96 | Distributed ML on real devices: live sensors, quantized tensors (FP32 → FP16 / BF16 / INT8), libtorch (CPU / CUDA / Apple MPS) and ONNX Runtime workers |
| 42.96 – 47.22 | Research: reproducible JSON experiments, non-IID partitioning, strategy comparison, communication statistics, citation |
| 47.22 – 51.49 | Industry: real devices and sensors, edge deployment, NerlDesigner, NerlWorld, Python API |
| 51.49 – 60.00 | Closing: mark, open source (GPL-3.0), github.com/leondavi/NErlNet, fade out |

All values shown as model outputs or accuracy curves are illustrative and labeled as such.

## Look

Palette: crimson `#A90533` (brand), cyan `#22D3EE` (data), violet `#8B5CF6` (federated sync),
amber `#F59E0B` (accents) on `#07070A`–`#0E0E14`. The Nerlnet mark (brand open and closing,
`drawMark` in `demo.js`) follows `src_rs/assets/nerlnet_logo.png`: crimson N, black triangles,
light separator strips and the thin black outer ring of every Nerlnet mark, with a crimson glow
and rings around it. Fonts: Inter and JetBrains Mono from
`src_rs/assets/fonts`. 3D: perspective camera, painter's-order meshes with Lambert/Blinn
lighting and rim light, depth-of-field blur on the tube, additive glow, two-level bloom,
sub-frame motion blur for fast motion. Final encode: H.264 High, yuv420p, BT.709, CRF 16,
preset slow, light temporal grain against banding, AAC 320 kbps, `+faststart`.
