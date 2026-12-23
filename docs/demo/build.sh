#!/usr/bin/env bash
# Build the 60-second Nerlnet demo video (1920x1080, 60 fps, H.264 High + AAC).
#
#   ./build.sh "/path/to/Distributed Demo.mp3" [OUT_DIR] [SHOTS_DIR]
#
# OUT_DIR   work + output directory (default: ./out)          -> OUT_DIR/Nerlnet_Demo_60s_1080p.mp4
# SHOTS_DIR optional dir with nerldesigner.png / nerlworld.png UI screenshots
# Needs: node >= 18 (npm install once), ffmpeg, Google Chrome (or CHROME=/path/to/chrome).
# Author: David Leon. License: GPL-3.0.
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
MP3="${1:?usage: build.sh <soundtrack.mp3> [out_dir] [shots_dir]}"
OUT="$(mkdir -p "${2:-$HERE/out}" && cd "${2:-$HERE/out}" && pwd)"
SHOTS="${3:-}"
WORKERS="${WORKERS:-5}"
cd "$HERE"
[ -d node_modules ] || npm install --no-audit --no-fund

# 1) audio: song segment 0-60 s, 1 s fade-in, 2 s fade-out, +1.55 dB -> about -14 LUFS (true peak about -3.4 dBFS)
ffmpeg -hide_banner -loglevel error -y -ss 0 -t 60 -i "$MP3" -vn \
  -af "afade=t=in:st=0:d=1:curve=qsin,afade=t=out:st=58:d=2:curve=qsin,volume=1.55dB" \
  -ar 48000 -c:a pcm_s24le "$OUT/audio_60s.wav"

# 2) video frames -> lossless 1080p60 chunks (parallel headless Chrome instances)
node render.mjs --video --workers="$WORKERS" --out="$OUT/render" ${SHOTS:+--shots="$SHOTS"}

# 3) final encode + mux
ffmpeg -hide_banner -loglevel error -y -f concat -safe 0 -i "$OUT/render/chunks.txt" -i "$OUT/audio_60s.wav" \
  -map 0:v:0 -map 1:a:0 -t 60 \
  -vf "noise=c0s=2:c0f=t,format=yuv420p" \
  -c:v libx264 -profile:v high -level:v 4.2 -preset slow -crf 16 \
  -x264-params "aq-mode=3:aq-strength=0.9:deblock=-1,-1:colorprim=bt709:transfer=bt709:colormatrix=bt709:range=tv" -g 120 -bf 3 -r 60 \
  -color_primaries bt709 -color_trc bt709 -colorspace bt709 -color_range tv \
  -c:a aac -b:a 320k -ar 48000 \
  -movflags +faststart \
  -metadata title="Nerlnet — Distributed Machine Learning on the Edge" -metadata artist="Nerlnet" \
  "$OUT/Nerlnet_Demo_60s_1080p.mp4"

# 4) stills + 10-second preview (hero sequence) as MP4 and GIF
node render.mjs --stills=2.6,6.0,9.0,11.4,15.2,16.9,22.0,30.0,38.5,45.0,49.5,55.5 --out="$OUT/stills" ${SHOTS:+--shots="$SHOTS"}
ffmpeg -hide_banner -loglevel error -y -ss 4.6 -t 10 -i "$OUT/Nerlnet_Demo_60s_1080p.mp4" -c:v libx264 -preset slow -crf 18 -pix_fmt yuv420p \
  -c:a aac -b:a 192k -movflags +faststart "$OUT/stills/Nerlnet_Demo_preview_10s.mp4"
ffmpeg -hide_banner -loglevel error -y -ss 4.6 -t 10 -i "$OUT/Nerlnet_Demo_60s_1080p.mp4" \
  -vf "fps=12,scale=720:-1:flags=lanczos,split[a][b];[a]palettegen=max_colors=160:stats_mode=diff[p];[b][p]paletteuse=dither=sierra2_4a:diff_mode=rectangle" \
  "$OUT/stills/Nerlnet_Demo_preview_10s.gif"
ffprobe -v error -show_entries format=duration:stream=codec_name,width,height,r_frame_rate,pix_fmt,sample_rate,channels -of default=nw=1 "$OUT/Nerlnet_Demo_60s_1080p.mp4"
