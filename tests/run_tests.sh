#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
./bob version
./bob spec >/dev/null
# eval subset of the 42-example differential surface (bench pipes)
for p in bench/shots/cornell.pipe examples/home_renovation.pipe bench/render_box1.pipe; do
  echo "eval $p"; ./bob eval -q "$p"
done
echo 'box(1,1,1)' | ./bob eval -q -
python3 bench/shots/test_constraint_engine.py
python3 bench/shots/test_cabinet_custom.py
python3 bench/shots/test_window_custom.py
echo TESTS_OK
