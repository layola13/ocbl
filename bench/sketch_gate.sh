#!/bin/bash
# Sketch composition gate: spatial positioning + part
# bounding boxes vs reference, BEFORE any detail/render.
# Usage: bench/sketch_gate.sh MODEL.pipe REF_SPEC REF_IMAGE OUT.png
set -u
cd "$(dirname "$0")/.." || exit 1
MODEL=${1:?model.pipe} SPEC=${2:?ref spec} REF=${3:?reference image} OUT=${4:?out.png}
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT
./bob eval --scene "$MODEL" > "$TMP/model.txt" 2>&1
./bob eval --overlay --render "$TMP/wire.png" "$MODEL" >/dev/null 2>&1
ffmpeg -v error -y -i "$REF" -vf scale=1024:-1 "$TMP/ref.ppm" || exit 1
ocamlopt -o "$TMP/sketch_gate" bench/sketch_gate.ml || exit 1
"$TMP/sketch_gate" "$SPEC" "$TMP/model.txt" "$TMP/ref.ppm" "$TMP/overlay.ppm"
rc=$?
ffmpeg -v error -y -i "$TMP/overlay.ppm" "$OUT" || exit 1
echo "overlay: $OUT (green=reference box, red=model box, yellow=missing part)"
echo "wireframe sketch: rendered alongside for shape check"
exit $rc
