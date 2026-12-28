#!/usr/bin/env bash
# Differential probes: ours vs oracle 1.3.2, same script.
cd "$(dirname "$0")"
OURS=../../bob
ORACLE=$HOME/workspace/bob-ocaml/bob-upstream/dist/bob-linux-x86_64
norm() { sed -E 's/\[[0-9.]+ms\]//; s/"elapsed_ms":[0-9]+/"elapsed_ms":0/'; }
for f in vol_far flat_far shell_empty bevel_fill_short load_glb_uv load_glb_norm load_mf3_root load_mf3_spaces load_mf3_norels load_warped_uv neg_load_missing; do
  echo "== $f"
  o=$($OURS eval $f.pipe 2>&1 | norm); orc=$?
  r=$($ORACLE eval $f.pipe 2>&1 | norm); rrc=$?
  if [ "$o" = "$r" ]; then echo "SAME"; else echo "-- ours:"; echo "$o"; echo "-- oracle:"; echo "$r"; fi
done
# export byte compares
for f in load_glb_uv load_warped_uv bevel_fill_short vol_far; do
  for ext in obj glb stl 3mf; do
    $OURS eval --out /tmp/ours.$ext $f.pipe >/dev/null 2>&1; a=$?
    $ORACLE eval --out /tmp/oracle.$ext $f.pipe >/dev/null 2>&1; b=$?
    if [ $a -ne 0 ] || [ $b -ne 0 ]; then echo "$f.$ext rc ours=$a oracle=$b";
    elif cmp -s /tmp/ours.$ext /tmp/oracle.$ext; then echo "$f.$ext IDENTICAL $(stat -c%s /tmp/ours.$ext)";
    else echo "$f.$ext DIFF ours=$(stat -c%s /tmp/ours.$ext) oracle=$(stat -c%s /tmp/oracle.$ext)"; fi
  done
done
# inspect fixtures
for f in glb_uv.glb glb_norm.glb glb_uv_norm.glb mf3_root.3mf mf3_spaces.3mf mf3_norels.3mf warped_quad.obj; do
  echo "== inspect $f"
  o=$($OURS inspect $f 2>&1); r=$($ORACLE inspect $f 2>&1)
  if [ "$o" = "$r" ]; then echo "SAME: $o"; else echo "-- ours: $o"; echo "-- oracle: $r"; fi
done
