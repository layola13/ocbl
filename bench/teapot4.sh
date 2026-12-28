#!/bin/bash
# 4-view coarse teapot loop: 2D定位 ROI + bbox + sketch CSG diff.
# Renders examples/teapot_coarse.pipe from 4 cameras matched to
# the 4 reference photos, compares each view, assembles sheet.
set -e
cd "$(dirname "$0")/.."
export PATH="$HOME/workspace/local-tools/ocaml414/bin:$PATH"
mkdir -p bench/shots /tmp/tp4
ocamlc -O2 -o /tmp/tp4/multiview_compare bench/multiview_compare.ml 2>/dev/null \
  || ocamlc -o /tmp/tp4/multiview_compare bench/multiview_compare.ml

declare -A REF CAM
REF[side]=$HOME/workspace/user/files/1798386487704_3_od26.jpg
REF[top]=$HOME/workspace/user/files/1798386498380_4_fv2l.jpg
REF[front]=$HOME/workspace/user/files/1798386509802_5_5ftr.jpg
REF[bottom]=$HOME/workspace/user/files/1798386523852_6_761m.jpg
CAM[side]='camera((0.050,-1.525,0.630), (0.001,0,0.304), fov=36.2)'
CAM[top]='camera((0.050,-0.570,2.090), (0,0,0.290), fov=26)'
CAM[front]='camera((-1.525,0.050,0.630), (0,0,0.304), fov=36.2)'
CAM[bottom]='camera((0.0,-0.100,-1.720), (0,0,0.250), fov=22.5)'

for v in side top front bottom; do
  sed "s|^camera(.*|${CAM[$v]}|" examples/teapot_coarse.pipe > /tmp/tp4/$v.pipe
  ./bob eval --overlay --size 512x384 --render /tmp/tp4/$v.png \
    /tmp/tp4/$v.pipe > /tmp/tp4/$v.log 2>&1
  ffmpeg -y -loglevel error -i "${REF[$v]}" -vf scale=512:384 /tmp/tp4/$v.ref.ppm
  ffmpeg -y -loglevel error -i /tmp/tp4/$v.png /tmp/tp4/$v.wire.ppm
  echo "== $v =="
  /tmp/tp4/multiview_compare /tmp/tp4/$v.ref.ppm /tmp/tp4/$v.wire.ppm \
    /tmp/tp4/$v.sheet.ppm $v
done
ffmpeg -y -loglevel error \
  -i /tmp/tp4/side.sheet.ppm -i /tmp/tp4/top.sheet.ppm \
  -i /tmp/tp4/front.sheet.ppm -i /tmp/tp4/bottom.sheet.ppm \
  -filter_complex "[0][1]vstack[top];[2][3]vstack[bot];[top][bot]vstack" \
  bench/shots/teapot4_compare.png
echo "sheet bench/shots/teapot4_compare.png"
