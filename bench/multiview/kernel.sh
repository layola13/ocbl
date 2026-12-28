#!/usr/bin/env bash
# Run the geometry probes without compiling the renderer and plugin.
set -euo pipefail
cd "$(dirname "$0")/../.."
stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
cp lib/json.ml src/{math,eval_kernel,mesh,calibrate,sculpt,gaussian,multiview}.ml \
   src/{eval_hot,gaussian}_kernel.c bench/multiview/raster.ml "$stage/"
cd "$stage"
ocamlopt -thread -I +unix -o probe unix.cmxa threads.cmxa json.ml math.ml eval_kernel.ml mesh.ml \
  calibrate.ml sculpt.ml gaussian.ml multiview.ml raster.ml \
  gaussian_kernel.c eval_hot_kernel.c -cclib -lpthread -cclib -lm
./probe
