#!/usr/bin/env bash
# Capture ffmpeg and ffprobe output for the tests.
# Run this script from any directory.  It writes the files next to itself.
set -euo pipefail
cd "$(dirname "$0")"

cap() { local name=$1; shift; ffmpeg -hide_banner "$@" > "$name.txt" 2>&1 || true; }

ffmpeg -version | head -1 > VERSION
cap encoders -encoders
cap codecs -codecs
cap muxers -muxers
cap muxer-mp4 -h muxer=mp4
cap muxer-matroska -h muxer=matroska
cap encoder-libx264 -h encoder=libx264
cap encoder-h264_nvenc -h encoder=h264_nvenc

tmp=$(mktemp -d "${TMPDIR:-/tmp}/ffmpeg-transient.XXXXXX")
trap 'rm -rf "$tmp"' EXIT
printf '1\n00:00:01,000 --> 00:00:02,000\nHello\n' > "$tmp/eng.srt"
printf '1\n00:00:01,000 --> 00:00:02,000\nHola\n' > "$tmp/spa.srt"
ffmpeg -hide_banner -loglevel error -y \
  -f lavfi -i testsrc=size=1280x720:rate=25:duration=10 \
  -f lavfi -i sine=frequency=440:duration=10 \
  -i "$tmp/eng.srt" -i "$tmp/spa.srt" \
  -map 0:v -map 1:a -map 2:s -map 3:s \
  -c:v libx264 -preset ultrafast -c:a aac -ac 2 -c:s srt \
  -metadata:s:a:0 language=eng \
  -metadata:s:s:0 language=eng -metadata:s:s:1 language=spa \
  "$tmp/movie.mkv"
ffprobe -v error -show_format -show_streams -of json "$tmp/movie.mkv" > probe-movie.json

# ffmpeg cannot encode PGS subtitles.  Change the codec name in a copy.
sed 's/"codec_name": "subrip"/"codec_name": "hdmv_pgs_subtitle"/' probe-movie.json > probe-pgs.json
# Remove the duration of the format section in another copy.
sed '/"format": {/,$ {/"duration":/d}' probe-movie.json > probe-noduration.json
