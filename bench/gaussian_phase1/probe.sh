#!/bin/bash
# Gaussian phase-1 probes. Run from bench/gaussian_phase1/.
set -u
BOB=../../bob
pass=0; fail=0
ok() { echo "PASS $1"; pass=$((pass+1)); }
bad() { echo "FAIL $1"; fail=$((fail+1)); }

# 1. mesh -> gaussians -> PLY + three previews + lowpoly + sculpt identity
$BOB eval --scene --out scene.obj teapot_gaussian.pipe > main.log 2>&1
[ $? -eq 0 ] && ok main_eval || bad main_eval
grep -E "gaussian:|gaussian_preview|gaussian_lowpoly" main.log

# 2. inspect reports the layer; mesh load refuses it explicitly
$BOB inspect teapot_body.ply > inspect.log 2>&1 \
  && grep -q "gaussians=65582 sh_degree=0" inspect.log \
  && ok inspect_gaussian || bad inspect_gaussian
printf 'x = load("teapot_body.ply")\n' > load_mesh.pipe
$BOB eval load_mesh.pipe > load_mesh.log 2>&1
[ $? -ne 0 ] && grep -q "not a mesh; use load_gaussian" load_mesh.log \
  && ok load_refuses_gaussian || bad load_refuses_gaussian

# 3. PLY round trip: load + save again, byte-identical
cat > roundtrip.pipe <<'EOF'
g = load_gaussian("teapot_body.ply") | gaussian_save("teapot_body_rt.ply")
EOF
$BOB eval roundtrip.pipe > roundtrip.log 2>&1 \
  && cmp -s teapot_body.ply teapot_body_rt.ply \
  && ok ply_roundtrip_bytes || bad ply_roundtrip_bytes

# 4. silhouette IoU / PSNR mesh vs gaussian
python3 compare.py preview_mesh.png preview_gaussian.png | tee compare.log
iou=$(sed -n 's/IoU=\([0-9.]*\).*/\1/p' compare.log)
python3 -c "exit(0 if $iou > 0.95 else 1)" && ok iou_gt_095 || bad iou_gt_095

# 5. thread-count determinism
cat > threads.pipe <<'EOF'
camera((0.05,-1.545,0.63), (0.001,0,0.2), fov=36.2)
g = load_gaussian("teapot_body.ply") | gaussian_preview("p1.png", mode="gaussian", size=(640,480), threads=1) | gaussian_preview("p8.png", mode="gaussian", size=(640,480), threads=8)
EOF
$BOB eval threads.pipe > threads.log 2>&1 && cmp -s p1.png p8.png \
  && ok threads_identical || bad threads_identical
grep gaussian_preview threads.log

# 6. zero-strength sculpt on the lowpoly is identity (P0 calibre)
cat > zero_a.pipe <<'EOF'
g = load_gaussian("teapot_body.ply")
low = g | gaussian_lowpoly(cell=0.008, iso=0)
EOF
cat > zero_b.pipe <<'EOF'
g = load_gaussian("teapot_body.ply")
low = g | gaussian_lowpoly(cell=0.008, iso=0) | sculpt("smooth", at=(0,-0.27,0.2), r=0.08, strength=0)
EOF
$BOB eval --scene --out zero_a.obj zero_a.pipe > zero_a.log 2>&1; ra=$?
$BOB eval --scene --out zero_b.obj zero_b.pipe > zero_b.log 2>&1; rb=$?
# compare only the low part faces: whole-scene obj includes g (empty)
[ $ra -eq 0 ] && [ $rb -eq 0 ] && cmp -s zero_a.obj zero_b.obj \
  && ok lowpoly_zero_identity || bad lowpoly_zero_identity

# 7. negatives: truncated PLY, missing property, bad mode, no layer
head -c 1000 teapot_body.ply > truncated.ply
$BOB inspect truncated.ply > truncated.log 2>&1
[ $? -ne 0 ] && grep -q "cut short" truncated.log \
  && ok truncated_ply || bad truncated_ply
cat > missing.ply <<'EOF'
ply
format ascii 1.0
element vertex 1
property float x
property float y
property float z
property float f_dc_0
property float f_dc_1
property float f_dc_2
property float scale_0
property float scale_1
property float scale_2
property float rot_0
property float rot_1
property float rot_2
property float rot_3
end_header
0 0 0 0 0 0 0 0 0 1 0 0 0
EOF
$BOB inspect missing.ply > missing.log 2>&1
# no opacity: not classified gaussian, mesh path reports no parts
[ $? -ne 0 ] && ok missing_opacity_rejected || bad missing_opacity_rejected
cat > badmode.pipe <<'EOF'
g = load_gaussian("teapot_body.ply") | gaussian_preview("x.png", mode="wire")
EOF
$BOB eval badmode.pipe > badmode.log 2>&1
[ $? -ne 0 ] && grep -q "mode must be mesh, gaussian or hybrid" badmode.log \
  && ok bad_mode || bad bad_mode
cat > nolayer.pipe <<'EOF'
b = box(1,1,1) | gaussian_lowpoly(cell=0.1)
EOF
$BOB eval nolayer.pipe > nolayer.log 2>&1
[ $? -ne 0 ] && grep -q "no gaussian layer" nolayer.log \
  && ok no_layer || bad no_layer

# 8. mesh PLY still loads as mesh (no regression in分流)
cat > meshply.pipe <<'EOF'
b = box(0.4,0.4,0.4)
EOF
$BOB eval --scene --out box.ply meshply.pipe > meshply.log 2>&1
$BOB inspect box.ply > box_inspect.log 2>&1 \
  && grep -q "WT=" box_inspect.log && ok mesh_ply_inspect || bad mesh_ply_inspect

echo "== $pass pass $fail fail"
[ $fail -eq 0 ]
