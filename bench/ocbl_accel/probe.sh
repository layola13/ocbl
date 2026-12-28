#!/bin/bash
# ocbl residual acceleration probes. Run from bench/ocbl_accel/.
set -u
export PATH=$HOME/workspace/local-tools/ocaml414/bin:$PATH
BOB=../../bob
pass=0; fail=0
ok() { echo "PASS $1"; pass=$((pass+1)); }
bad() { echo "FAIL $1"; fail=$((fail+1)); }

# synthetic views: ellipsoid masks + brightness (side light)
python3 - <<'PY'
import json, math, os
for d in ('views','views_shade'):
    os.makedirs(d, exist_ok=True)
W=H=256; ortho=0.44
rx,ry,rz=0.09,0.11,0.14
# light in camera frame: right, up, toward camera
lx,ly,lz=0.6,0.3,0.74
ln=math.sqrt(lx*lx+ly*ly+lz*lz); lx,ly,lz=lx/ln,ly/ln,lz/ln
views=[]; views_s=[]
for i,yaw in enumerate(range(0,360,30)):
    a=math.radians(yaw)
    hw=math.sqrt((rx*math.cos(a))**2+(ry*math.sin(a))**2)
    mask=[]; img=[]
    for py in range(H):
        iy=(H/2-py-0.5)/H*ortho
        mrow=[]; irow=[]
        for px in range(W):
            ix=(px+0.5-W/2)/H*ortho
            q=(ix/hw)**2+(iy/rz)**2
            if q<=1:
                # ellipsoid normal in camera frame approx:
                # depth from surface, gradient of implicit fn
                dep=math.sqrt(max(0.,1-q))
                nx,ny,nz=ix/(hw*hw), iy/(rz*rz), dep/max(hw,1e-9)
                nl=math.sqrt(nx*nx+ny*ny+nz*nz)
                b=max(0.,(nx*lx+ny*ly+nz*lz)/nl)
                mrow.append(200); irow.append(int(255*b))
            else:
                mrow.append(0); irow.append(0)
        mask.append(mrow); img.append(irow)
    for d,rows,name in (('views',mask,f'm{i}.pgm'),
                        ('views_shade',mask,f'm{i}.pgm'),
                        ('views_shade',img,f'i{i}.pgm')):
        with open(f'{d}/{name}','w') as f:
            f.write(f'P2\n{W} {H}\n255\n')
            for r in rows: f.write(' '.join(map(str,r))+'\n')
    views.append({"yaw":yaw,"pitch":0,"mask":f"m{i}.pgm",
                  "holdout":i in (3,8)})
    views_s.append({"yaw":yaw,"pitch":0,"mask":f"m{i}.pgm",
                    "image":f"i{i}.pgm","light":[lx,ly,lz],
                    "holdout":i in (3,8)})
json.dump({"ortho_h":ortho,"center":[0,0,0],"views":views},
          open('views/views.json','w'))
json.dump({"ortho_h":ortho,"center":[0,0,0],"albedo":1.0,
           "views":views_s}, open('views_shade/views.json','w'))
PY

# unit2: genus / sparse / shading / mikk
if ocamlopt -I ../../src -o unit2 unix.cmxa \
     ../../src/math.ml ../../src/eval_kernel.ml ../../src/mesh.ml \
     ../../src/sculpt.ml ../../src/implicit.ml unit2.ml \
     ../../src/eval_hot_kernel.c ../../src/sculpt_kernel.c ../../src/mv_kernel.c ../../src/csgfit_kernel.c -cclib -lm -cclib -lpthread > unit2.log 2>&1 \
   && ./unit2 >> unit2.log 2>&1; then
  ok unit2; cat unit2.log
else bad unit2; cat unit2.log; fi

run() { printf '%s\n' "$2" > "$1.pipe"
  $BOB eval --json --out "$1.obj" "$1.pipe" > "$1.json" 2> "$1.err"
  echo $?; }

# 1: csg_fit 3mm / 900 spheres timing + IoU
printf 'a = csg_fit("views/views.json", cell=0.003, spheres=900, min_radius=0.002)\n' > fit.pipe
t0=$(date +%s.%N)
$BOB eval --json --out fit.obj fit.pipe > fit.json 2> fit.err; rc=$?
t1=$(date +%s.%N)
echo "csg_fit 3mm/900 wall: $(echo "$t1 $t0" | awk '{printf "%.2f", $1-$2}')s"
grep -o 'csg_fit:[^"]*' fit.json || cat fit.err
[ "$rc" = 0 ] && grep -q 'csg_fit: 900 spheres' fit.json \
  && ok csg_fit-3mm-900 || bad csg_fit-3mm-900

# 2: sparse sculpt script path (bust box, 1.5mm cell)
rc=$(run sparse 'a = box(0.47,0.29,0.39) | sculpt("subtract", at=(0,-0.145,0.05), r=0.02, strength=0.9, cell=0.0015)')
if [ "$rc" = 0 ] && grep -q 'sparse: cell' sparse.json; then
  ok sparse-sculpt; grep -o 'sparse:[^"]*' sparse.json
else bad sparse-sculpt; cat sparse.err; fi

# 3: remesh max_genus on torus
rc=$(run genus 'a = torus(0.05,0.04,segs=48,rings=24) | remesh(0.008, max_genus=0)')
if [ "$rc" = 0 ] && grep -q 'genus 0' genus.json; then
  ok remesh-max_genus; grep -o 'cleanup:[^"]*' genus.json
else bad remesh-max_genus; grep -o 'cleanup:[^"]*' genus.json; cat genus.err; fi

# 4: multiview shade script surface
rc=$(run shade 'a = sphere(0.13,segs=32,rings=24) | mv_score("views_shade/views.json") | multiview("views_shade/views.json", steps=10, shade=1.0)')
if [ "$rc" = 0 ] && grep -q 'shading RMSE' shade.json; then
  ok multiview-shade; grep -o 'mv_score:[^"]*\|multiview:[^"]*' shade.json
else bad multiview-shade; cat shade.err; fi

# 5: tangent GLB still emitted
python3 - <<'PYEOF'
# unit cube with per-face UVs, mirrored on -x face
faces=[[(0,0,0),(0,1,0),(0,1,1),(0,0,1)],
       [(1,0,1),(1,1,1),(1,1,0),(1,0,0)],
       [(0,0,1),(0,1,1),(1,1,1),(1,0,1)],
       [(1,0,0),(1,1,0),(0,1,0),(0,0,0)],
       [(0,1,0),(1,1,0),(1,1,1),(0,1,1)],
       [(0,0,1),(1,0,1),(1,0,0),(0,0,0)]]
uv=[(0,0),(1,0),(1,1),(0,1)]
with open('cube_uv.obj','w') as f:
    n=0
    for face in faces:
        for (x,y,z) in face: f.write(f'v {x} {y} {z}\n')
        for (u,v) in uv: f.write(f'vt {u} {v}\n')
        idx=[n+i+1 for i in range(4)]
        f.write('f '+' '.join(f'{i}/{i}' for i in idx)+'\n')
        n+=4
# flat normal map PNG via zlib
import zlib,struct
def chunk(t,d):
    c=struct.pack('>I',len(d))+t+d
    return c+struct.pack('>I',zlib.crc32(t+d)&0xffffffff)
raw=b''.join(b'\x00'+bytes([128,128,255])*4 for _ in range(4))
png=b'\x89PNG\r\n\x1a\n'
png+=chunk(b'IHDR',struct.pack('>IIBBBBB',4,4,8,2,0,0,0))
png+=chunk(b'IDAT',zlib.compress(raw))
png+=chunk(b'IEND',b'')
open('n.png','wb').write(png)
PYEOF
printf 'a = load("cube_uv.obj") | mat("plastic", normal_tex="n.png")\n' > tang.pipe
$BOB eval --out tang.glb tang.pipe > tang.json 2> tang.err; rc=$?
[ "$rc" = 0 ] && grep -aq 'TANGENT' tang.glb && ok tangent-glb || bad tangent-glb

# 6: ARM cross-compile all C kernels (clang target)
arm_ok=1
OCAML_INC=$(ocamlc -where)
for c in ../../src/*_kernel.c; do
  aarch64-linux-gnu-gcc -fsyntax-only -I"$OCAML_INC" "$c" \
    2>> arm.log || arm_ok=0
  aarch64-linux-gnu-gcc -c -O2 -I"$OCAML_INC" "$c" \
    -o "/tmp/$(basename $c).arm.o" 2>> arm.log || arm_ok=0
done
file /tmp/trace_kernel.c.arm.o 2>/dev/null
[ $arm_ok = 1 ] && ok arm-cross-compile || { bad arm-cross-compile; head -20 arm.log; }

echo "ocbl accel probes: $pass pass, $fail fail"
[ $fail -eq 0 ]
