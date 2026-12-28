#!/bin/bash
# Gaussian phase-3 probes. Run from bench/gaussian_phase3/.
# Synthetic known-geometry scene: 16,000 gaussians on a sphere
# with direction-varying true colour; 8 training views +
# 2 held-out views rendered by the product preview, grey
# start, gaussian_optimize must recover colour that
# generalises to the held-out cameras.
set -u
BOB=../../bob
pass=0; fail=0
ok() { echo "PASS $1"; pass=$((pass+1)); }
bad() { echo "FAIL $1"; fail=$((fail+1)); }

python3 - <<'PY'
import math
SH0=0.28209479177387814
N=16000
pts=[]
ga=math.pi*(3-math.sqrt(5))
for i in range(N):
    y=1-(i/(N-1))*2; r=math.sqrt(max(0,1-y*y)); th=ga*i
    pts.append((math.cos(th)*r,y,math.sin(th)*r))
def write(path,grey,deg=0):
    props=["x","y","z","nx","ny","nz","f_dc_0","f_dc_1","f_dc_2"]
    if deg: props+=[f"f_rest_{i}" for i in range(3*((deg+1)**2-1))]
    props+=["opacity","scale_0","scale_1","scale_2",
            "rot_0","rot_1","rot_2","rot_3"]
    with open(path,'w') as f:
        f.write("ply\nformat ascii 1.0\nelement vertex %d\n"%N)
        for p in props: f.write(f"property float {p}\n")
        f.write("end_header\n")
        for (dx,dy,dz) in pts:
            x,y,z=dx*0.5,dz*0.5,dy*0.5
            c=(0.5,0.5,0.5) if grey else \
              (0.5+0.45*dx,0.5+0.45*dz,0.5+0.45*dy)
            dc=[(v-0.5)/SH0 for v in c]
            rest=[0.0]*(3*((deg+1)**2-1)) if deg else []
            vals=[x,y,z,dx,dz,dy]+dc+rest+[2.0] \
                 +[math.log(0.009)]*3+[1,0,0,0]
            f.write(" ".join(f"{v:.6f}" for v in vals)+"\n")
write('true.ply',False); write('grey.ply',True)
write('grey_sh1.ply',True,1)
views=[]
for k in range(8):
    az=math.radians(k*45); el=math.radians(15)
    views.append((f"ref{k}.png",2.2*math.cos(el)*math.sin(az),
                  -2.2*math.cos(el)*math.cos(az),
                  2.2*math.sin(el),False))
for k,(azdeg,eldeg) in enumerate([(22.5,-10),(202.5,35)]):
    az=math.radians(azdeg); el=math.radians(eldeg)
    views.append((f"hold{k}.png",2.2*math.cos(el)*math.sin(az),
                  -2.2*math.cos(el)*math.cos(az),
                  2.2*math.sin(el),True))
with open('views.txt','w') as f:
    for name,x,y,z,hold in views:
        f.write(f"{'holdout ' if hold else ''}{name} "
                f"{x:.6f} {y:.6f} {z:.6f} 0 0 0 40\n")
for name,x,y,z,hold in views:
    with open(f"render_{name}.pipe",'w') as f:
        f.write(f"camera(({x:.6f},{y:.6f},{z:.6f}), (0,0,0), fov=40)\n")
        f.write(f'g = load_gaussian("true.ply") | '
                f'gaussian_preview("{name}", mode="gaussian", '
                f'size=(320,240), threads=4)\n')
    if hold:
        for tag,ply in [('grey','grey.ply'),('opt','opt.ply')]:
            with open(f"render_{tag}_{name}.pipe",'w') as f:
                f.write(f"camera(({x:.6f},{y:.6f},{z:.6f}), "
                        f"(0,0,0), fov=40)\n")
                f.write(f'g = load_gaussian("{ply}") | '
                        f'gaussian_preview("{tag}_{name}", '
                        f'mode="gaussian", size=(320,240), '
                        f'threads=4)\n')
print("generated",N,"gaussians,",len(views),"views")
PY
for p in render_ref*.pipe render_hold*.pipe; do
  $BOB eval "$p" >/dev/null 2>&1 || bad "render_$p"
done

# 1. SH0 fit from grey: held-out PSNR must jump
cat > opt.pipe <<'EOF'
g = load_gaussian("grey.ply") | gaussian_optimize("views.txt", rounds=50, lr=0.1, threads=4) | gaussian_save("opt.ply")
EOF
$BOB eval opt.pipe > opt.log 2>&1
grep -E "gaussian_optimize" opt.log
python3 - <<'PY' && ok optimize_holdout_psnr || bad optimize_holdout_psnr
import re
log=open('opt.log').read()
m=re.search(r'train_psnr=([\d.]+)->([\d.]+) '
            r'holdout_psnr=([\d.]+)->([\d.]+) ([\d.]+)s',log)
tb,ta,hb,ha,sec=map(float,m.groups())
print(f"train {tb}->{ta} holdout {hb}->{ha} {sec}s")
assert ha>=30 and ha-hb>=12 and ta>=35, (tb,ta,hb,ha)
PY

# 2. held-out renders vs reference: sRGB PSNR + alpha IoU
for p in render_grey_hold*.pipe render_opt_hold*.pipe; do
  $BOB eval "$p" >/dev/null 2>&1 || bad "render_$p"
done
python3 - <<'PY' && ok holdout_render_iou_psnr || bad holdout_render_iou_psnr
import math
from PIL import Image
def load(p):
    im=Image.open(p).convert('RGBA')
    return list(im.getdata())
for k in (0,1):
    ref=load(f'hold{k}.png')
    for tag in ('grey','opt'):
        img=load(f'{tag}_hold{k}.png')
        mse=sum((a[c]-b[c])**2 for a,b in zip(img,ref)
                for c in range(3))/(len(ref)*3*255*255)
        psnr=-10*math.log10(mse)
        inter=sum(1 for a,b in zip(img,ref)
                  if a[3]>128 and b[3]>128)
        union=sum(1 for a,b in zip(img,ref)
                  if a[3]>128 or b[3]>128)
        print(f"hold{k} {tag}: srgb_psnr={psnr:.2f} "
              f"alpha_iou={inter/union:.4f}")
        if tag=='grey': grey_psnr=psnr
        else:
            assert psnr>=grey_psnr+10 and inter/union>0.98
PY

# 3. SH1 layer: higher-degree coefficients fit too
cat > opt_sh1.pipe <<'EOF'
g = load_gaussian("grey_sh1.ply") | gaussian_optimize("views.txt", rounds=30, lr=0.15, threads=4) | gaussian_save("opt_sh1.ply")
EOF
$BOB eval opt_sh1.pipe > opt_sh1.log 2>&1
grep -E "gaussian_optimize" opt_sh1.log
python3 - <<'PY' && ok optimize_sh1 || bad optimize_sh1
import re
m=re.search(r'holdout_psnr=([\d.]+)->([\d.]+)',
            open('opt_sh1.log').read())
hb,ha=map(float,m.groups())
print(f"sh1 holdout {hb}->{ha}")
assert ha>=30 and ha-hb>=12
PY
$BOB inspect opt_sh1.ply 2>&1 | grep -q "sh_degree=1" \
  && ok sh1_degree_kept || bad sh1_degree_kept

# 4. negatives: explicit errors, no silent fallback
printf 'g = load_gaussian("grey.ply") | gaussian_optimize("nope.txt")\n' > neg1.pipe
$BOB eval neg1.pipe > neg1.log 2>&1
[ $? -ne 0 ] && grep -q "can't read manifest" neg1.log \
  && ok neg_missing_manifest || bad neg_missing_manifest
printf '# nothing\n' > empty.txt
printf 'g = load_gaussian("grey.ply") | gaussian_optimize("empty.txt")\n' > neg2.pipe
$BOB eval neg2.pipe > neg2.log 2>&1
[ $? -ne 0 ] && grep -q "has no views" neg2.log \
  && ok neg_empty_manifest || bad neg_empty_manifest
printf 'ref0.png 0 -2 0 0 0\n' > bad.txt
printf 'g = load_gaussian("grey.ply") | gaussian_optimize("bad.txt")\n' > neg3.pipe
$BOB eval neg3.pipe > neg3.log 2>&1
[ $? -ne 0 ] && grep -q "manifest line 1" neg3.log \
  && ok neg_bad_line || bad neg_bad_line
printf 'missing.png 0 -2.2 0 0 0 0 40\n' > missimg.txt
printf 'g = load_gaussian("grey.ply") | gaussian_optimize("missimg.txt")\n' > neg4.pipe
$BOB eval neg4.pipe > neg4.log 2>&1
[ $? -ne 0 ] && grep -q "reference image not found" neg4.log \
  && ok neg_missing_image || bad neg_missing_image
printf 'holdout hold0.png 0 -2.2 0 0 0 0 40\n' > allhold.txt
printf 'g = load_gaussian("grey.ply") | gaussian_optimize("allhold.txt")\n' > neg5.pipe
$BOB eval neg5.pipe > neg5.log 2>&1
[ $? -ne 0 ] && grep -q "no training views" neg5.log \
  && ok neg_all_holdout || bad neg_all_holdout
printf 'b = box(1,1,1) | gaussian_optimize("views.txt")\n' > neg6.pipe
$BOB eval neg6.pipe > neg6.log 2>&1
[ $? -ne 0 ] && grep -q "no gaussian layer" neg6.log \
  && ok neg_no_layer || bad neg_no_layer

echo "== $pass pass $fail fail"
[ $fail -eq 0 ]
