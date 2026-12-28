#!/usr/bin/env python3
"""Differential render probes: ours vs oracle 1.3.2, same script/size.
Usage: probe.py [name ...]   (default: all)
Each side rendered REPS times; median wall time, pixel stats on last."""
import os, statistics, subprocess, sys, time
import numpy as np
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
OURS = os.path.join(HERE, "..", "..", "bob")
ORACLE = os.path.expanduser("~/workspace/bob-ocaml/bob-upstream/dist/bob-linux-x86_64")
REPS = int(os.environ.get("REPS", "3"))
CASES = {
    "room": ["room.pipe", []],
    "room8": ["room.pipe", ["--spp", "8"]],
    "glass_alpha": ["glass_alpha.pipe", []],
    "transparent": ["transparent.pipe", []],
    "motion_static": ["motion_static.pipe", []],
    "motion_move": ["motion_move.pipe", []],
    "motion_colour": ["motion_colour.pipe", []],
    "fast_room": ["room.pipe", ["--fast"]],
    "fast_glass": ["glass_alpha.pipe", ["--fast"]],
    "buildings": [os.path.expanduser(
        "~/workspace/bob-ocaml/bob-upstream/examples/buildings.pipe"),
        ["--size", "480x270", "--spp", "16"]],
}

def run(binpath, script, extra, out):
    for suffix in ("", "_0000", "_0001"):
        p = out.replace(".png", suffix + ".png")
        if os.path.exists(p):
            os.remove(p)
    t0 = time.time()
    r = subprocess.run([binpath, "eval", "--render", out] + extra + [script],
                       capture_output=True, text=True, cwd=HERE)
    return time.time() - t0, r

def frames(out):
    got = []
    for suffix in ("", "_0000", "_0001"):
        p = out.replace(".png", suffix + ".png")
        if os.path.exists(p):
            got.append(p)
    return got

def stats(a_path, b_path):
    a = np.asarray(Image.open(a_path).convert("RGBA"), dtype=np.float64)
    b = np.asarray(Image.open(b_path).convert("RGBA"), dtype=np.float64)
    if a.shape != b.shape:
        return f"shape ours={a.shape} oracle={b.shape}"
    d = np.abs(a - b)
    exact = 100.0 * np.mean(np.all(d == 0, axis=2))
    return (f"mean|d|={d.mean():.2f} p99={np.percentile(d, 99):.0f} "
            f"max={d.max():.0f} exact_px={exact:.1f}% "
            f"mean_ours={a[..., :3].mean():.1f} mean_oracle={b[..., :3].mean():.1f} "
            f"alpha_ours={a[..., 3].mean():.1f} alpha_oracle={b[..., 3].mean():.1f}")

names = sys.argv[1:] or list(CASES)
for name in names:
    script, extra = CASES[name]
    res = {}
    for side, binpath in (("ours", OURS), ("oracle", ORACLE)):
        out = os.path.join(HERE, f"{name}_{side}.png")
        times, last = [], None
        for _ in range(REPS):
            dt, last = run(binpath, script, extra, out)
            times.append(dt)
        res[side] = (statistics.median(times), frames(out), last)
    (to, fo, ro), (tr, fr, rr) = res["ours"], res["oracle"]
    print(f"== {name}: ours {to:.2f}s oracle {tr:.2f}s "
          f"ratio ours/oracle={to / max(tr, 1e-9):.2f} "
          f"rc ours={ro.returncode} oracle={rr.returncode} "
          f"frames ours={len(fo)} oracle={len(fr)}")
    for i in range(min(len(fo), len(fr))):
        same = open(fo[i], "rb").read() == open(fr[i], "rb").read()
        print(f"   frame{i}: {'BYTE-IDENTICAL' if same else stats(fo[i], fr[i])} "
              f"size ours={os.path.getsize(fo[i])} oracle={os.path.getsize(fr[i])}")
    for side, r in (("ours", ro), ("oracle", rr)):
        lines = [l for l in (r.stdout + r.stderr).splitlines()
                 if "render " in l or "warn" in l.lower()]
        print(f"   {side} log: {lines[-1] if lines else ''}")
