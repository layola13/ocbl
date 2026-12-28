#!/bin/bash
# Sculpt P0 probes (review section 10.2): each pair must export
# byte-identical OBJ. Run from bench/sculpt_p0/.
set -u
BOB=../../bob
BASE='c=0.02
base = clay("ellipsoid", size=(0.86,0.91,1), cell=c)'
pass=0; fail=0
probe() { # name scriptA scriptB
  local name=$1
  printf '%s\n%s\n' "$BASE" "$2" > "$name.a.pipe"
  printf '%s\n%s\n' "$BASE" "$3" > "$name.b.pipe"
  $BOB eval --scene --out "$name.a.obj" "$name.a.pipe" >/dev/null 2>"$name.a.err"
  local ra=$?
  $BOB eval --scene --out "$name.b.obj" "$name.b.pipe" >/dev/null 2>"$name.b.err"
  local rb=$?
  local fa=$(grep -c '^f ' "$name.a.obj" 2>/dev/null || echo 0)
  local fb=$(grep -c '^f ' "$name.b.obj" 2>/dev/null || echo 0)
  if [ $ra -eq 0 ] && [ $rb -eq 0 ] && cmp -s "$name.a.obj" "$name.b.obj"; then
    echo "PASS $name faces=$fa/$fb md5=$(md5sum "$name.a.obj" | cut -c1-12)"
    pass=$((pass+1))
  else
    echo "FAIL $name rc=$ra/$rb faces=$fa/$fb"
    fail=$((fail+1))
  fi
}
probe identity_zero \
  'a = base' \
  'a = base | sculpt("smooth", at=(0,-0.455,0), r=0.08, strength=0)'
probe identity_chain \
  'a = base' \
  'a = base | sculpt("smooth", at=(0,-0.455,0), r=0.08, strength=0) | sculpt("add", at=(0.2,0,0.2), r=0.1, strength=0) | sculpt("pinch", at=(0,0,0.4), r=0.1, strength=0)'
probe identity_far \
  'a = base' \
  'a = base | sculpt("subtract", at=(3,3,3), r=0.08, strength=0)'
probe inherits_sculpt \
  'a = base | sculpt("subtract", at=(0,-0.455,0), r=0.08, strength=0.45)' \
  'a = base | sculpt("subtract", at=(0,-0.455,0), r=0.08, strength=0.45, cell=c)'
probe inherits_carve \
  'a = base | carve("knife", a=(-0.3,-0.4,0.2), b=(0.3,-0.4,0.2), normal=(0,-1,0), width=0.05, depth=0.1)' \
  'a = base | carve("knife", a=(-0.3,-0.4,0.2), b=(0.3,-0.4,0.2), normal=(0,-1,0), width=0.05, depth=0.1, cell=c)'
probe blend_forward \
  '_a = sphere(0.60,segs=28,rings=16)
_b = sphere(0.44,segs=24,rings=14) | move(0,0,-0.59)
a = _a | smooth_add(_b, 0.08, voxel_size=0.075)' \
  '_a = sphere(0.60,segs=28,rings=16)
_b = sphere(0.44,segs=24,rings=14) | move(0,0,-0.59)
a = _a | smooth_add(_b, r=0.08, voxel_size=0.075)'
probe stroke_zero_length \
  'a = base | sculpt("subtract", at=(0,-0.455,0), r=0.08, strength=0.45)' \
  'a = base | sculpt("subtract", at=(0,-0.455,0), to=(0,-0.455,0), r=0.08, strength=0.45)'
echo "sculpt P0 probes: $pass pass, $fail fail"
[ $fail -eq 0 ]
