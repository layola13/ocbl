#!/usr/bin/env python3
"""Real MPFB DIFF fit: female white-model skin -> silhouette IoU
coordinate descent on bipolar morph params -> fitted OBJ + weights.
Base/targets: demos/assets/mpfb (CC0). Targets are MakeHuman dm,
full-mesh indices; index_map.txt maps base_head rows to full indices.
Shipped deltas are already ocbl axes (x right, y back,
z up) in metres, subset-indexed (race targets bridged
2026-12-28: raw MH dm 5030-space -> subset ocbl m).
"""
import json, os, sys
import numpy as np
sys.path.insert(0, os.path.dirname(__file__))
import fit_morph as fm
from scipy.ndimage import binary_dilation

ROOT = os.path.join(os.path.dirname(__file__), "..", "..")
ASSETS = os.path.join(ROOT, "demos/assets/mpfb")

def load_base():
    V, F = fm.load_obj(os.path.join(ASSETS, "base_head.obj"))
    idx = [int(x) for x in open(os.path.join(ASSETS, "index_map.txt")).read().split()]
    return V, F, idx

def load_deltas(idx):
    pos = {full: i for i, full in enumerate(idx)}
    names, deltas = [], []
    tdir = os.path.join(ASSETS, "targets")
    for fn in sorted(os.listdir(tdir)):
        if not fn.endswith(".target"): continue
        d = np.zeros((len(idx), 3))
        for l in open(os.path.join(tdir, fn)):
            p = l.split()
            if len(p) != 4: continue
            try: full = int(p[0]); dx, dy, dz = map(float, p[1:4])
            except ValueError: continue
            if 0 <= full < len(idx):  # subset index, metres, ocbl axes
                d[full] = [dx, dy, dz]  # shipped deltas: ocbl metres
        if np.abs(d).max() > 0:
            names.append(fn[:-7]); deltas.append(d)
    return names, np.array(deltas)

PAIRS = [("-incr", "-decr"), ("-up", "-down"), ("-in", "-out"),
         ("-forward", "-backward"), ("-convex", "-concave"),
         ("-more", "-less"), ("-big", "-small"), ("-long", "-short"),
         ("-wide", "-narrow"), ("-high", "-low"), ("-open", "-close")]

def bipolar(names, deltas):
    """Fold incr/decr etc + l-/r- into symmetric bipolar params [-1,1]."""
    by = {n: i for i, n in enumerate(names)}
    used = set(); params = []  # (name, delta_pos, delta_neg or None)
    # symmetric l/r merge first: average deltas mirrored is already in data
    merged = {}
    for n in names:
        if n.startswith(("l-", "r-")):
            merged.setdefault(n[2:], []).append(n)
    eff = {}
    for base, lst in merged.items():
        if len(lst) == 2:
            eff[base] = sum(deltas[by[x]] for x in lst)
            for x in lst: used.add(x)
    for n in names:
        if n in used: continue
        eff[n] = deltas[by[n]]
    keys = sorted(eff)
    done = set()
    for k in keys:
        if k in done: continue
        paired = False
        for a, b in PAIRS:
            if k.endswith(a):
                stem = k[:-len(a)]; other = stem + b
                if other in eff:
                    params.append((stem, eff[k], eff[other]))
                    done.add(k); done.add(other); paired = True
                break
            if k.endswith(b):
                stem = k[:-len(b)]; other = stem + a
                if other in eff:
                    params.append((stem, eff[other], eff[k]))
                    done.add(k); done.add(other); paired = True
                break
        if not paired:
            params.append((k, eff[k], None)); done.add(k)
    return params

def main():
    V, F, idx = load_base()
    names, deltas = load_deltas(idx)
    params = bipolar(names, deltas)
    print(f"base {V.shape} targets {len(names)} bipolar params {len(params)}")
    # align to reference frame: z centre ~ -0.01, face toward -y
    base = V.copy(); base[:, 2] -= 0.69
    P = len(params)
    views = fm.Views()
    masks128 = [m.reshape(128,2,128,2).mean((1,3)) > 0.5 for m in views.masks]
    Dpos = np.array([dp for _, dp, _ in params])
    Dneg = np.array([dn if dn is not None else np.zeros_like(dp) for _, dp, dn in params])
    def fast_iou(out, holdout=False):
        vals = []
        for vw, ref in zip(views.views, masks128):
            if vw["holdout"] != holdout: continue
            u, w = views.project(out, vw); u /= 2; w /= 2
            ui, wi = np.round(u).astype(int), np.round(w).astype(int)
            ok = (ui >= 0) & (ui < 128) & (wi >= 0) & (wi < 128)
            m = np.zeros((128, 128), bool); m[wi[ok], ui[ok]] = True
            m = binary_dilation(m, iterations=2)
            # crop to head+neck rows: reference includes torso/hair below
            m, r = m[:96], ref[:96]
            vals.append((m & r).sum() / max((m | r).sum(), 1))
        return float(np.mean(vals))
    def build(p):
        w = p[:P]
        out = base + np.tensordot(np.clip(w, 0, None), Dpos, axes=1) \
                   + np.tensordot(np.clip(-w, 0, None), Dneg, axes=1)
        s, ty, tz = p[P], p[P+1], p[P+2]
        out = out * s; out[:, 1] += ty; out[:, 2] += tz
        return out
    def loss(p):
        iou = fast_iou(build(p))
        return (1 - iou) + 0.002 * float(np.abs(p[:P]).sum()), iou
    p = np.zeros(P + 3); p[P] = 1.0
    # coarse global alignment search
    best = loss(p); print("start loss/iou", best)
    for s in np.arange(0.85, 1.31, 0.05):
        for tz in np.arange(-0.06, 0.061, 0.02):
            for ty in np.arange(-0.04, 0.041, 0.02):
                q = p.copy(); q[P], q[P+1], q[P+2] = s, ty, tz
                l = loss(q)
                if l[0] < best[0]: best, p = l, q
    print("aligned", best, "scale/ty/tz", p[P:])
    # coordinate descent, decreasing step
    lo = np.full(P + 3, -1.0); hi = np.full(P + 3, 1.0)
    lo[P], hi[P] = 0.8, 1.2; lo[P+1:], hi[P+1:] = -0.08, 0.08
    for step in (0.5, 0.25, 0.125):
        improved = True; rounds = 0
        while improved and rounds < 3:
            improved = False; rounds += 1
            order = np.argsort(-np.abs(p[:P] + 0.01)) if step < 0.5 else range(P + 3)
            for i in list(order) + [P, P+1, P+2]:
                st = step if i < P else step * 0.02
                for sgn in (st, -st):
                    q = p.copy(); q[i] = np.clip(q[i] + sgn, lo[i], hi[i])
                    if q[i] == p[i]: continue
                    l = loss(q)
                    if l[0] < best[0] - 1e-5:
                        p, best, improved = q, l, True
            print(f"step {step} round {rounds} loss {best[0]:.4f} iou {best[1]:.4f} nonzero {(np.abs(p[:P])>0.01).sum()}")
    out = build(p)
    hi_iou = fast_iou(out, holdout=True)
    print(f"FINAL train IoU {best[1]:.4f} holdout IoU {hi_iou:.4f}")
    fm.save_obj(os.path.join(os.path.dirname(__file__), "female_fitted.obj"), out, F)
    weights = {params[i][0]: round(float(p[i]), 4) for i in range(P) if abs(p[i]) > 0.01}
    json.dump({"preset": "young_caucasian_female(base identity)",
               "scale": float(p[P]), "ty": float(p[P+1]), "tz": float(p[P+2]),
               "train_iou": best[1], "holdout_iou": hi_iou,
               "weights": weights},
              open(os.path.join(os.path.dirname(__file__), "female_weights.json"), "w"), indent=1)
    print("weights", weights)

if __name__ == "__main__":
    main()
