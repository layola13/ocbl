#!/usr/bin/env python3
"""Morph-weight fitting: base mesh + .target offsets -> weights.

Loss = black/white silhouette IoU vs bench/head2/views masks (train views;
holdout reported only) + measured-76 proportion penalty when landmark
vertex indices are supplied. Optimiser: coordinate descent, weights in
[0,1] (MPFB target convention). Silhouette by vertex splatting (fast,
approx); final IoU also reported with the same splat for comparability.

Usage:
  fit_morph.py --base base.obj --targets dir_of_.target --out fitted.obj
  fit_morph.py --synthetic        # self-test on iter20 + synthetic morphs
Target file format (MakeHuman/MPFB .target): lines "vidx dx dy dz".
"""
import argparse, json, os, sys
import numpy as np
from PIL import Image

ROOT = os.path.join(os.path.dirname(__file__), "..", "..")
VIEWS = os.path.join(ROOT, "bench/head2/views")
MEASURED = os.path.join(ROOT, "demos/head/measured-76.json")

def load_obj(path):
    V, F = [], []
    for l in open(path):
        if l.startswith("v "): V.append([float(x) for x in l.split()[1:4]])
        elif l.startswith("f "):
            idx = [int(x.split("/")[0]) - 1 for x in l.split()[1:]]
            for i in range(1, len(idx) - 1): F.append([idx[0], idx[i], idx[i + 1]])
    return np.array(V), np.array(F)

def save_obj(path, V, F):
    with open(path, "w") as f:
        for v in V: f.write(f"v {v[0]:.6f} {v[1]:.6f} {v[2]:.6f}\n")
        for t in F: f.write(f"f {t[0]+1} {t[1]+1} {t[2]+1}\n")

def load_targets(dirpath, nverts):
    names, deltas = [], []
    for fn in sorted(os.listdir(dirpath)):
        if not fn.endswith(".target"): continue
        d = np.zeros((nverts, 3))
        for l in open(os.path.join(dirpath, fn)):
            p = l.split()
            if len(p) == 4:
                try: d[int(p[0])] = [float(x) for x in p[1:4]]
                except ValueError: pass
        names.append(fn[:-7]); deltas.append(d)
    return names, np.array(deltas) if deltas else np.zeros((0, nverts, 3))

class Views:
    def __init__(self):
        d = json.load(open(os.path.join(VIEWS, "views_aligned.json")))
        self.center = np.array(d["center"]); self.ortho = d["ortho_h"]
        self.views = d["views"]
        self.masks = [np.array(Image.open(os.path.join(VIEWS, v["mask"]))) > 45
                      for v in self.views]
    def project(self, V, v):
        P = V - self.center
        a = np.radians(-v["yaw"]); b = np.radians(v["pitch"])
        ca, sa, cb, sb = np.cos(a), np.sin(a), np.cos(b), np.sin(b)
        x1 = ca * P[:, 0] - sa * P[:, 1]; y1 = sa * P[:, 0] + ca * P[:, 1]
        z2 = sb * y1 + cb * P[:, 2]
        oh = self.ortho * v["scale"]
        u = (x1 + v["tx"]) / oh * 256 + 128
        w = 128 - (z2 + v["ty"]) / oh * 256
        return u, w
    def silhouette(self, V, v, radius=1):
        u, w = self.project(V, v)
        ui, wi = np.round(u).astype(int), np.round(w).astype(int)
        m = np.zeros((256, 256), bool)
        for du in range(-radius, radius + 1):
            for dw in range(-radius, radius + 1):
                x, y = ui + du, wi + dw
                ok = (x >= 0) & (x < 256) & (y >= 0) & (y < 256)
                m[y[ok], x[ok]] = True
        return m
    def iou(self, V, holdout=False):
        vals = []
        for v, ref in zip(self.views, self.masks):
            if v["holdout"] != holdout: continue
            s = self.silhouette(V, v)
            vals.append((s & ref).sum() / max((s | ref).sum(), 1))
        return float(np.mean(vals)), vals

def proportion_penalty(V, landmarks, measured):
    """landmarks: {item_name: (idx_a, idx_b, axis)} -> |dist/W - rel| mean.
    W = measured head width reference distance if 'head_width' landmark
    given, else bbox x-extent of landmark set. No landmarks -> 0."""
    if not landmarks: return 0.0, {}
    items = measured["items"]; errs = {}
    if "front_head_width" in landmarks:
        a, b, ax = landmarks["front_head_width"]
        W = abs(V[a][ax] - V[b][ax])
    else:
        W = 1.0
    for name, (a, b, ax) in landmarks.items():
        if name not in items or "rel" not in items[name]: continue
        got = abs(V[a][ax] - V[b][ax]) / W
        errs[name] = got - items[name]["rel"]
    return (float(np.mean(np.abs(list(errs.values())))) if errs else 0.0), errs

def fit(base, deltas, views, landmarks=None, measured=None, lam_prop=2.0,
        w0=None, rounds=6):
    n = len(deltas)
    w = np.zeros(n) if w0 is None else w0.copy()
    def loss(w):
        V = base + np.tensordot(w, deltas, axes=1) if n else base
        iou, _ = views.iou(V, holdout=False)
        pen, _ = proportion_penalty(V, landmarks or {}, measured or {"items": {}})
        return (1 - iou) + lam_prop * pen, iou, pen
    best, iou, pen = loss(w)
    print(f"init loss={best:.4f} trainIoU={iou:.4f} propPen={pen:.4f}")
    step = 0.25
    for r in range(rounds):
        improved = False
        for i in range(n):
            for s in (step, -step):
                cand = w.copy(); cand[i] = np.clip(cand[i] + s, 0, 1)
                if cand[i] == w[i]: continue
                l, io, pn = loss(cand)
                if l < best - 1e-5:
                    w, best, iou, pen, improved = cand, l, io, pn, True
        print(f"round{r} step={step:.3f} loss={best:.4f} trainIoU={iou:.4f} w={np.round(w,3)}")
        if not improved: step /= 2
        if step < 0.01: break
    V = base + np.tensordot(w, deltas, axes=1) if n else base
    return w, V

def synthetic():
    """Self-test: iter20 base + synthetic morphs vs reference masks."""
    V, F = load_obj(os.path.join(ROOT, "bench/head2/iter20.obj"))
    z = V[:, 2]; zc = (z.max() + z.min()) / 2
    defs = {
        "syn_width_x":  np.stack([V[:,0]*0.10, np.zeros(len(V)), np.zeros(len(V))],1),
        "syn_height_z": np.stack([np.zeros(len(V)), np.zeros(len(V)), (z-zc)*0.10],1),
        "syn_depth_y":  np.stack([np.zeros(len(V)), V[:,1]*0.10, np.zeros(len(V))],1),
        "syn_jaw_taper":np.stack([V[:,0]*-0.15*np.clip((0.0-z)/0.15,0,1),
                                  np.zeros(len(V)), np.zeros(len(V))],1),
        "syn_cheek":    np.stack([np.sign(V[:,0])*0.006*np.exp(-((z+0.02)/0.05)**2),
                                  np.zeros(len(V)), np.zeros(len(V))],1),
    }
    names = list(defs); deltas = np.array([defs[k] for k in names])
    views = Views(); measured = json.load(open(MEASURED))
    print("measured items:", len(measured["items"]))
    base_iou, _ = views.iou(V); base_ho, _ = views.iou(V, holdout=True)
    print(f"base splatIoU train={base_iou:.4f} holdout={base_ho:.4f} "
          f"(exact iter20: 0.8961/0.8707)")
    w, Vf = fit(V, deltas, views, measured=measured)
    tr, _ = views.iou(Vf); ho, _ = views.iou(Vf, holdout=True)
    print("weights:", dict(zip(names, np.round(w,3))))
    print(f"fitted splatIoU train={tr:.4f} holdout={ho:.4f}")
    out = os.path.join(os.path.dirname(__file__), "synthetic_fitted.obj")
    save_obj(out, Vf, F); print("wrote", out)
    json.dump({"names": names, "weights": w.tolist(),
               "base_iou": [base_iou, base_ho], "fitted_iou": [tr, ho]},
              open(os.path.join(os.path.dirname(__file__), "synthetic_result.json"), "w"), indent=1)

if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--base"); ap.add_argument("--targets"); ap.add_argument("--out")
    ap.add_argument("--synthetic", action="store_true")
    a = ap.parse_args()
    if a.synthetic: synthetic(); sys.exit()
    V, F = load_obj(a.base)
    names, deltas = load_targets(a.targets, len(V))
    print(f"base {len(V)} verts, {len(names)} targets")
    views = Views(); measured = json.load(open(MEASURED))
    w, Vf = fit(V, deltas, views, measured=measured)
    tr, _ = views.iou(Vf); ho, _ = views.iou(Vf, holdout=True)
    print("weights:", dict(zip(names, np.round(w,3))))
    print(f"fitted splatIoU train={tr:.4f} holdout={ho:.4f}")
    if a.out: save_obj(a.out, Vf, F)
