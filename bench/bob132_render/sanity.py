import os, subprocess, time
import numpy as np
from PIL import Image
OURS="../../bob"; ORACLE=os.path.expanduser("~/workspace/bob-ocaml/bob-upstream/dist/bob-linux-x86_64")
def run(binpath, script, extra, out, env=None):
    e=dict(os.environ); e.update(env or {})
    t0=time.time()
    r=subprocess.run([binpath,"eval","--render",out]+extra+[script],capture_output=True,text=True,env=e)
    dt=time.time()-t0
    log=[l for l in (r.stdout+r.stderr).splitlines() if "render " in l]
    print(f"  {binpath.split('/')[-1]} rc={r.returncode} {dt:.2f}s {log[-1] if log else (r.stdout+r.stderr)[-200:]}")
    return dt
def stats(a,b):
    A=np.asarray(Image.open(a).convert("RGBA"),dtype=float); B=np.asarray(Image.open(b).convert("RGBA"),dtype=float)
    d=np.abs(A-B); print(f"  mean|d|={d.mean():.2f} p99={np.percentile(d,99):.0f} exact={100*np.mean(np.all(d==0,axis=2)):.1f}% mean {A[...,:3].mean():.1f}/{B[...,:3].mean():.1f}")
print("== spp4 (no two-pass gate)"); run(OURS,"room.pipe",["--spp","4"],"/tmp/s_ours.png"); run(ORACLE,"room.pipe",["--spp","4"],"/tmp/s_oracle.png"); stats("/tmp/s_ours.png","/tmp/s_oracle.png")
print("== spp2"); run(OURS,"room.pipe",["--spp","2"],"/tmp/s_ours.png"); run(ORACLE,"room.pipe",["--spp","2"],"/tmp/s_oracle.png"); stats("/tmp/s_ours.png","/tmp/s_oracle.png")
print("== OCaml path BOB_TRACE_KERNEL=0 room spp32")
run(OURS,"room.pipe",["--spp","32"],"/tmp/s_ocaml.png",{"BOB_TRACE_KERNEL":"0"})
run(OURS,"room.pipe",["--spp","32"],"/tmp/s_c.png")
run(ORACLE,"room.pipe",["--spp","32"],"/tmp/s_oracle.png")
print(" ocaml vs oracle:"); stats("/tmp/s_ocaml.png","/tmp/s_oracle.png")
print(" c vs oracle:"); stats("/tmp/s_c.png","/tmp/s_oracle.png")
print(" ocaml vs c:"); stats("/tmp/s_ocaml.png","/tmp/s_c.png")
print("== buildings small spp4 240x135")
b=os.path.expanduser("~/workspace/bob-ocaml/bob-upstream/examples/buildings.pipe")
run(OURS,b,["--size","240x135","--spp","4"],"/tmp/b_ours.png")
run(ORACLE,b,["--size","240x135","--spp","4"],"/tmp/b_oracle.png")
stats("/tmp/b_ours.png","/tmp/b_oracle.png")
