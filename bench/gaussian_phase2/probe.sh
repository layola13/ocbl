#!/bin/bash
# Gaussian phase-2 probes. Run from bench/gaussian_phase2/.
set -u
BOB=../../bob
[ -f teapot_body.ply ] || cp ../gaussian_phase1/teapot_body.ply .
pass=0; fail=0
ok() { echo "PASS $1"; pass=$((pass+1)); }
bad() { echo "FAIL $1"; fail=$((fail+1)); }

# 1. lowpoly repair: watertight, nonmanifold/genus/boundary 0,
#    rim not grown past the splat centres, volume kept
cat > low.pipe <<'EOF'
g = load_gaussian("teapot_body.ply")
low = g | gaussian_lowpoly(cell=0.008, iso=0)
EOF
$BOB eval --scene --out low.obj low.pipe > low.log 2>&1
grep -E "gaussian_lowpoly" low.log
grep -q "after\[.*watertight=ok boundary=0 nonmanifold=0 shells=1 genus=0" low.log \
  && grep -q "self_intersections=0" low.log \
  && ok lowpoly_repaired || bad lowpoly_repaired
python3 - <<'PY' && ok lowpoly_rim_volume || bad lowpoly_rim_volume
import re
vs=[list(map(float,l.split()[1:4])) for l in open('low.obj') if l.startswith('v ')]
top=max(v[2] for v in vs)
log=open('low.log').read()
vol=float(re.search(r'after\[.*volume=([0-9.]+)',log).group(1))
print(f"top={top:.4f} (centres 0.3930, phase1 0.416) vol={vol:.5f} (orig 0.07811)")
assert top < 0.398, top
assert abs(vol-0.07811)/0.07811 < 0.01, vol
PY

# 2. follow after sculpt + carve (topology changed twice):
#    binding rewritten for all, splats move with the dab
cat > follow.pipe <<'EOF'
camera((0.05,-1.545,0.63), (0.001,0,0.2), fov=36.2)
body = revolve([(0.001,-0.018),(0.150,-0.018),(0.162,-0.006),(0.178,0.014),(0.222,0.036),(0.252,0.068),(0.262,0.118),(0.270,0.178),(0.268,0.232),(0.268,0.282),(0.262,0.322),(0.236,0.345),(0.200,0.355),(0.188,0.372),(0.188,0.388),(0.190,0.393)], segs=128) | smooth(60) | mat("red")
g = body | gaussian(spacing=0.004, opacity=0.92)
low = g | gaussian_lowpoly(cell=0.008, iso=0) | sculpt("add", at=(0,-0.27,0.2), r=0.08, strength=0.9) | carve("gouge", at=(0.2,0,0.2), r=0.05, depth=0.03) | gaussian_follow() | gaussian_save("followed.ply") | gaussian_preview("follow_hybrid.png", mode="hybrid", size=(640,480))
EOF
$BOB eval follow.pipe > follow.log 2>&1
grep -E "gaussian_follow|gaussian_save" follow.log
grep -q "gaussian_follow: bound=65582/65582" follow.log \
  && python3 - <<'PY' && ok follow_reproject || bad follow_reproject
import re
log=open('follow.log').read()
mean=float(re.search(r'mean_dist=([0-9.e-]+)',log).group(1))
ymin=float(re.search(r'gaussian_save:.*bbox=\[[^,]+,(-[0-9.]+),',log).group(1))
print(f"mean_dist={mean:.5f} followed ymin={ymin:.4f} (was -0.2702)")
assert mean < 0.01 and ymin < -0.29
PY
# negatives: follow without layer / without mesh
printf 'b = box(1,1,1) | gaussian_follow()\n' > follow_nolayer.pipe
$BOB eval follow_nolayer.pipe > follow_nolayer.log 2>&1
[ $? -ne 0 ] && grep -q "no gaussian layer" follow_nolayer.log \
  && ok follow_no_layer || bad follow_no_layer
printf 'g = load_gaussian("teapot_body.ply") | gaussian_follow()\n' > follow_nomesh.pipe
$BOB eval follow_nomesh.pipe > follow_nomesh.log 2>&1
[ $? -ne 0 ] && grep -q "needs a nonempty part" follow_nomesh.log \
  && ok follow_no_mesh || bad follow_no_mesh

# 3. SH degree 3 preview: colour depends on view direction
python3 - <<'PY'
rest=[0.0]*45
rest[2]=-2.0  # R, SH1 m=1 basis -0.4886*x: bright from -x camera
props=["x","y","z","nx","ny","nz","f_dc_0","f_dc_1","f_dc_2"] \
  +[f"f_rest_{i}" for i in range(45)] \
  +["opacity","scale_0","scale_1","scale_2","rot_0","rot_1","rot_2","rot_3"]
vals=[0,0,0, 0,0,1, 0,0,0]+rest+[4.0,-1.6,-1.6,-1.6, 1,0,0,0]
with open('sh3.ply','w') as f:
    f.write("ply\nformat ascii 1.0\nelement vertex 1\n")
    for p in props: f.write(f"property float {p}\n")
    f.write("end_header\n"+" ".join(str(v) for v in vals)+"\n")
PY
cat > sh_a.pipe <<'EOF'
camera((1,0,0), (0,0,0), fov=40)
g = load_gaussian("sh3.ply") | gaussian_preview("sh_a.png", mode="gaussian", size=(64,64))
EOF
cat > sh_b.pipe <<'EOF'
camera((-1,0,0), (0,0,0), fov=40)
g = load_gaussian("sh3.ply") | gaussian_preview("sh_b.png", mode="gaussian", size=(64,64))
EOF
$BOB eval sh_a.pipe > sh_a.log 2>&1 && $BOB eval sh_b.pipe > sh_b.log 2>&1
grep -q "sh_degree=3" sh_a.log && python3 - <<'PY' && ok sh_view_dependent || bad sh_view_dependent
import zlib,struct
def centre(path):
    d=open(path,'rb').read(); i=8; idat=b''; w=h=None
    while i<len(d):
        n=struct.unpack('>I',d[i:i+4])[0]; typ=d[i+4:i+8]
        if typ==b'IHDR': w,h=struct.unpack('>II',d[i+8:i+16])
        if typ==b'IDAT': idat+=d[i+8:i+8+n]
        i+=12+n
    raw=zlib.decompress(idat); stride=w*4+1
    # undo Sub filter (filter type 1 written by Export.png)
    out=bytearray()
    for y in range(h):
        row=bytearray(raw[y*stride+1:(y+1)*stride])
        for x in range(4,len(row)): row[x]=(row[x]+row[x-4])&255
        out+=row
    p=(h//2*w+w//2)*4
    return tuple(out[p:p+3])
a=centre('sh_a.png'); b=centre('sh_b.png')
print("centre from +x cam",a,"from -x cam",b)
assert a[0] < 60 and b[0] > 180, (a,b)
PY

# 4. hybrid timing, median of 3 (teapot 65k, 640x480)
cat > timing.pipe <<'EOF'
camera((0.05,-1.545,0.63), (0.001,0,0.2), fov=36.2)
body = revolve([(0.001,-0.018),(0.150,-0.018),(0.162,-0.006),(0.178,0.014),(0.222,0.036),(0.252,0.068),(0.262,0.118),(0.270,0.178),(0.268,0.232),(0.268,0.282),(0.262,0.322),(0.236,0.345),(0.200,0.355),(0.188,0.372),(0.188,0.388),(0.190,0.393)], segs=128) | smooth(60) | mat("red")
g = body | gaussian(spacing=0.004, opacity=0.92)
h = g | gaussian_preview("t.png", mode="hybrid", size=(640,480)) | gaussian_preview("t.png", mode="hybrid", size=(640,480)) | gaussian_preview("t.png", mode="hybrid", size=(640,480))
m = g | gaussian_preview("t.png", mode="mesh", size=(640,480))
p = g | gaussian_preview("t.png", mode="gaussian", size=(640,480))
EOF
$BOB eval timing.pipe > timing.log 2>&1
grep gaussian_preview timing.log
python3 - <<'PY' && ok hybrid_faster_than_phase1 || bad hybrid_faster_than_phase1
import re,statistics
ts=[float(x) for x in re.findall(r'mode=hybrid .*? ([0-9.]+)ms',open('timing.log').read())]
print("hybrid runs",ts,"median",statistics.median(ts),"phase1 127ms")
assert len(ts)==3 and statistics.median(ts) < 127
PY

# 5. thread-count determinism still holds
cat > threads.pipe <<'EOF'
camera((0.05,-1.545,0.63), (0.001,0,0.2), fov=36.2)
g = load_gaussian("teapot_body.ply") | gaussian_preview("p1.png", mode="gaussian", size=(640,480), threads=1) | gaussian_preview("p8.png", mode="gaussian", size=(640,480), threads=8)
EOF
$BOB eval threads.pipe > threads.log 2>&1 && cmp -s p1.png p8.png \
  && ok threads_identical || bad threads_identical

echo "== $pass pass $fail fail"
[ $fail -eq 0 ]
