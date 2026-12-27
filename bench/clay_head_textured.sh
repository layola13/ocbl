#!/usr/bin/env bash
# Reference-map textured clay head: decode user maps with
# ffmpeg (C), export sculpted head OBJ via bob, run OCaml
# front-projection displacement/texture bench, encode PNG.
set -euo pipefail
cd "$(dirname "$0")/.."
MAPS="$HOME/workspace/user/media_library/image"
mkdir -p /tmp/headmaps
for n in Head_Height_16bit Head_Normal_GL PBR; do
  ffmpeg -y -v error -i "$MAPS/$n.jpg" -vf scale=1024:1024 "/tmp/headmaps/$n.ppm"
done
./bob eval --out /tmp/clay_head.obj examples/clay_head.pipe
export PATH="$HOME/workspace/local-tools/ocaml414/bin:$PATH"
ocamlopt -I src -o /tmp/clay_head_textured \
  src/sculpt.ml bench/clay_head_textured.ml
/tmp/clay_head_textured /tmp/clay_head.obj \
  /tmp/headmaps/Head_Height_16bit.ppm \
  /tmp/headmaps/Head_Normal_GL.ppm \
  /tmp/headmaps/PBR.ppm
ffmpeg -y -v error -i bench/shots/clay_head_textured.ppm \
  bench/shots/clay_head_textured.png
echo "wrote bench/shots/clay_head_textured.png"
