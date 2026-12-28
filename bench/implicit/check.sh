#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp src/{math,eval_kernel,mesh,sculpt,implicit}.ml \
   src/{eval_hot,sculpt,mv}_kernel.c bench/implicit/check.ml "$work/"
cd "$work"
ocamlopt -I +unix -thread -ccopt -O3 -o check unix.cmxa threads.cmxa \
  math.ml eval_kernel.ml mesh.ml sculpt.ml implicit.ml check.ml \
  eval_hot_kernel.c sculpt_kernel.c mv_kernel.c -cclib -lm -cclib -lpthread
./check
