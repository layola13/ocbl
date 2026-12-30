#!/usr/bin/env python3
"""Segment I.2 differential probe vs upstream Bob 1.4 binary:
drop() stills (bbox/log) + wrong-input errors + examples."""
import json, subprocess, sys, time
import os
OCBL = os.environ.get("OURS", os.path.join(os.path.dirname(__file__), "..", "..", "bob"))
OFF = os.environ.get("UP", os.path.expanduser("~/workspace/bob-upstream-1.4/dist/bob-linux-x86_64"))
def run(bob, script):
    t0 = time.time()
    r = subprocess.run([bob, "eval", "--json", "-"], input=script,
                       capture_output=True, text=True, timeout=120)
    return r, time.time() - t0
CASES = {
 "ball_bounce": "ball = sphere(0.1, at=(0,0,2))\ndrop(ball, bounce=0.5)\n",
 "pipe": "ball = sphere(0.1, at=(0,0,2)) | drop(bounce=0.5)\n",
 "slide": "b = box(0.2,0.2,0.2,z0=0)\ndrop(b, speed=(2,0,0), friction=0.5)\n",
 "stack": "_b = box(0.1,0.1,0.1)\ninst(_b, name=\"b\", at=[(0,0,0.05+0.1*i) for i in range(10)])\ndrop(\"b\")\n",
 "stack_mm": "units(mm)\n_b = box(100,100,100)\ninst(_b, name=\"b\", at=[(0,0,(0.05+0.1*i)*1000) for i in range(10)])\ndrop(\"b\")\n",
 "bowl": "bowl = revolve([(0,0),(0.09,0),(0.2,0.09),(0.24,0.16),(0.23,0.165),(0.185,0.1),(0.08,0.015),(0,0.015)])\n_a = sphere(0.04)\ninst(_a, name=\"apple\", at=[(0.09*(i%3-1), 0.09*(i//3%3-1), 0.3+0.1*(i//9)) for i in range(20)])\ndrop(\"apple\", friction=0.6)\n",
 "thin_fast": "table = box(1,1,0.002,z0=0.5)\na = box(0.1,0.1,0.1,at=(0.3,0,2))\nb = sphere(0.02,at=(-0.3,0,2))\nc = cyl(0.05,0.004,at=(0,0.3,0.6))\ndrop([a,b,c], speed=(0,0,-15), bounce=0)\n",
 "slope": "r = box(8,2,0.2) | rot(0,29,0)\nb = box(0.2,0.2,0.2,at=(0,0,0.2)) | rot(0,29,0)\ndrop(b, friction=0.5, floor=-9)\n",
 "spin": "b = box(0.1,0.2,0.3, at=(0,0,1))\ndrop(b, spin=(300,40,60))\n",
 "carrier": "top = box(0.2,0.1,0.1,at=(0,0,0.15))\nlow = box(0.2,0.1,0.1,at=(0,0,0.05))\nball = sphere(0.05,at=(0,-9,0.6))\ndrop([top,low], friction=0.1)\ndrop(ball, speed=(0,12,2.8), density=9000)\n",
 "last_wins": "b = box(0.2,0.2,0.2,z0=0)\ndrop(b, speed=(5,0,0))\ndrop(b, speed=(0,0,0), friction=0.5)\n",
 "still_stands": "s = box(1,1,1,at=(0,0,5))\nb = sphere(0.1, at=(0,0,2))\ndrop(b)\n",
}
for name in ("dominoes", "falling_apples", "wrecking_ball"):
    CASES[name] = open(os.path.expanduser(f"~/workspace/bob-upstream-1.4/examples/{name}.pipe")).read()
ERRS = {
 "err_none": "b = box(1,1,1)\ndrop()\n",
 "err_nobody": "b = box(1,1,1)\ndrop(\"nobody\")\n",
 "err_bounce": "b = box(1,1,1)\ndrop(b, bounce=2)\n",
 "err_density": "b = box(1,1,1)\ndrop(b, density=0)\n",
 "err_friction": "b = box(1,1,1)\ndrop(b, friction=-1)\n",
 "err_mass": "b = box(1,1,1)\ndrop(b, mass=-1)\n",
 "err_sped": "b = box(1,1,1)\ndrop(b, sped=(1,0,0))\n",
 "err_num": "b = box(1,1,1)\ndrop(3)\n",
}
fails = 0
for name, script in CASES.items():
    (r1, t1), (r2, t2) = run(OCBL, script), run(OFF, script)
    try:
        o1, o2 = json.loads(r1.stdout), json.loads(r2.stdout)
    except Exception:
        print(f"{name}: JSON FAIL ocbl rc={r1.returncode} {r1.stdout[:200]} {r1.stderr[:200]}")
        fails += 1; continue
    if not o1.get("ok") or not o2.get("ok"):
        print(f"{name}: NOT OK ocbl={o1.get('error')} off={o2.get('error')}")
        fails += 1; continue
    p1, p2 = o1["parts"], o2["parts"]
    worst, worst_part = 0.0, ""
    for pn in sorted(set(p1) | set(p2)):
        if pn not in p1 or pn not in p2:
            worst, worst_part = 9e9, pn + " missing"; continue
        for k in ("bbox_min", "bbox_max"):
            for a, b in zip(p1[pn][k], p2[pn][k]):
                if abs(a - b) > worst: worst, worst_part = abs(a - b), pn
    log_ok = o1.get("log") == o2.get("log")
    ok = worst < 0.01 and log_ok
    if not ok: fails += 1
    print(f"{name}: {'OK ' if ok else 'DIFF'} worst_bbox={worst:.6g} ({worst_part}) log={'same' if log_ok else (o1.get('log'), o2.get('log'))} t={t1:.2f}/{t2:.2f}s parts={len(p1)}")
for name, script in ERRS.items():
    (r1, _), (r2, _) = run(OCBL, script), run(OFF, script)
    o1, o2 = json.loads(r1.stdout), json.loads(r2.stdout)
    ok = r1.returncode == 1 and not o1.get("ok")
    if not ok: fails += 1
    print(f"{name}: {'OK ' if ok else 'DIFF'} ocbl_err={o1.get('error')!r} off_err={o2.get('error')!r}")
print(f"TOTAL {len(CASES)+len(ERRS)-fails}/{len(CASES)+len(ERRS)}")
sys.exit(1 if fails else 0)
