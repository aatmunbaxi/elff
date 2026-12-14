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
cap filters -filters
cap filter-crop -h filter=crop
cap filter-transpose -h filter=transpose
cap filter-amix -h filter=amix
cap filter-split -h filter=split
cap filter-overlay -h filter=overlay
cap filter-showwaves -h filter=showwaves
cap filter-asplit -h filter=asplit
cap filter-aphasemeter -h filter=aphasemeter

tmp=$(mktemp -d "${TMPDIR:-/tmp}/elff.XXXXXX")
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

# Fixtures for per-stream editing: several streams, cover art, an image, ffmetadata.
printf 'font data\n' > "$tmp/font.ttf"
ffmpeg -hide_banner -loglevel error -y \
  -f lavfi -i testsrc=size=1280x720:rate=25:duration=2 \
  -f lavfi -i sine=frequency=440:duration=2 \
  -f lavfi -i sine=frequency=220:duration=2 \
  -i "$tmp/eng.srt" \
  -map 0:v -map 1:a -map "2:a" -map 3:s \
  -c:v libx264 -preset ultrafast -pix_fmt yuv420p -c:a aac \
  -ac:a:0 2 -ac:a:1 6 -c:s srt \
  -metadata:s:a:0 language=eng -metadata:s:a:1 language=jpn \
  -metadata:s:a:1 title=Japanese -metadata:s:s:0 language=eng \
  -attach "$tmp/font.ttf" -metadata:s:t mimetype=application/x-truetype-font \
  "$tmp/multi.mkv"
ffprobe -v error -show_format -show_streams -of json "$tmp/multi.mkv" > probe-multi.json

ffmpeg -hide_banner -loglevel error -y \
  -f lavfi -i testsrc=size=600x600:rate=1:duration=1 \
  -f lavfi -i sine=frequency=440:duration=2 \
  -map 1:a -map 0:v -c:a flac -c:v mjpeg -frames:v:0 1 -disposition:v:0 attached_pic \
  "$tmp/cover.flac"
ffprobe -v error -show_format -show_streams -of json "$tmp/cover.flac" > probe-cover.json

ffmpeg -hide_banner -loglevel error -y -f lavfi -i testsrc=size=64x64 -frames:v 1 "$tmp/image.png"
ffprobe -v error -show_format -show_streams -of json "$tmp/image.png" > probe-image.json

printf ';FFMETADATA1\ntitle=Demo\n[CHAPTER]\nTIMEBASE=1/1000\nSTART=0\nEND=1000\ntitle=One\n' > "$tmp/meta.txt"
ffprobe -v error -show_format -show_streams -of json "$tmp/meta.txt" > probe-ffmetadata.json
