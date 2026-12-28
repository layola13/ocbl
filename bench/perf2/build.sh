#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
stage=$(mktemp -d); trap 'rm -rf "$stage"' EXIT
cp src/math.ml src/eval_kernel.ml src/eval_hot_kernel.c src/mesh.ml src/sculpt.ml src/implicit.ml src/gaussian.ml src/read.ml src/sculpt_kernel.c src/gaussian_kernel.c src/mv_kernel.c bench/perf2/probe.ml bench/perf2/sculpt_probe.ml "$stage/"
(cd "$stage" && ocamlopt -ccopt -O3 -thread -o "$OLDPWD/bench/perf2/probe" unix.cmxa threads.cmxa math.ml eval_kernel.ml mesh.ml sculpt.ml implicit.ml gaussian.ml read.ml probe.ml sculpt_kernel.c eval_hot_kernel.c gaussian_kernel.c mv_kernel.c -cclib -lm -cclib -lpthread)
echo built
stage2=$(mktemp -d); trap 'rm -rf "$stage" "$stage2"' EXIT
cp src/math.ml src/eval_kernel.ml src/eval_hot_kernel.c src/mesh.ml src/sculpt.ml src/implicit.ml src/gaussian.ml src/read.ml src/sculpt_kernel.c src/gaussian_kernel.c src/mv_kernel.c bench/perf2/sculpt_probe.ml "$stage2/"
(cd "$stage2" && ocamlopt -ccopt -O3 -thread -o "$OLDPWD/bench/perf2/sculpt_probe" unix.cmxa threads.cmxa math.ml eval_kernel.ml mesh.ml sculpt.ml implicit.ml gaussian.ml read.ml sculpt_probe.ml sculpt_kernel.c eval_hot_kernel.c gaussian_kernel.c mv_kernel.c -cclib -lm -cclib -lpthread)
echo built sculpt_probe
