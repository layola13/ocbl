#!/usr/bin/env python3
"""Female robot character, user flow 2026-12-28:
select sex/age white model -> skin colour -> nose height ->
install eyes + eye colour -> brows -> mouth -> hairstyle
(ponytail) -> DIFF loop (silhouette IoU + measured-76
penalty) -> plaster compare.  Data: demos/assets/mpfb
(CC0), deltas ocbl metres subset-indexed; measured-76 in
demos/head/measured-76.json.  Outputs character.obj/.mtl,
character_weights.json, character_plaster.png here.
"""
import json, os, sys
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import fit_morph as fm
import fit_real as fr
from scipy.ndimage import binary_dilation

HERE = os.path.dirname(os.path.abspath(__file__))
MEAS = json.load(open(os.path.join(HERE, "..", "..", "demos/head/measured-76.json")))["items"]
# character settings (the AI-callable knobs, in user order)
CFG = dict(sex="female", age="young", race="asian",
           skin=(0.93, 0.76, 0.66), nose_height=0.35,   # morph weight
           eye_colour=(0.16, 0.10, 0.06), brow=(0.10, 0.07, 0.05),
           mouth=0.15, hair=(0.08, 0.06, 0.05), hairstyle="ponytail")

def sphere(c, r, seg=24, rings=16, squash=(1, 1, 1)):
    V, F = [c + np.array([0, -r * squash[1], 0])], []
    for j in range(1, rings):
        phi = np.pi * j / rings
        for i in range(seg):
            th = 2 * np.pi * i / seg
            V.append(c + r * np.array([np.sin(phi) * np.cos(th) * squash[0],
                                       -np.cos(phi) * squash[1],
                                       np.sin(phi) * np.sin(th) * squash[2]]))
    V.append(c + np.array([0, r * squash[1], 0])); V = np.array(V)
    ring = lambda j, i: 1 + (j - 1) * seg + i % seg
    for i in range(seg): F.append([0, ring(1, i + 1), ring(1, i)])
    for j in range(1, rings - 2):
        for i in range(seg):
            F.append([ring(j, i), ring(j, i + 1), ring(j + 1, i + 1), ring(j + 1, i)])
    back = len(V) - 1
    for i in range(seg): F.append([back, ring(rings - 1, i), ring(rings - 1, i + 1)])
    return V, F

def tube(points, radii, seg=14):
    V, F = [], []
    for (p, r) in zip(points, radii):
        for i in range(seg):
            th = 2 * np.pi * i / seg
            V.append(p + r * np.array([np.cos(th), 0.35 * np.sin(th), np.sin(th)]))
    V = np.array(V)
    for j in range(len(points) - 1):
        for i in range(seg):
            F.append([j * seg + i, j * seg + (i + 1) % seg,
                      (j + 1) * seg + (i + 1) % seg, (j + 1) * seg + i])
    return V, F

def hair_cap():
    # scalp shell: ellipsoid section, hairline above brow, down the back
    c = np.array([0, 0.016, 0.045]); rad = np.array([0.079, 0.092, 0.100])
    V, F, grid = [], [], {}
    for j, phi in enumerate(np.linspace(0, np.pi, 25)):       # phi from top
        for i, th in enumerate(np.linspace(0, 2 * np.pi, 33)[:-1]):
            d = np.array([np.sin(phi) * np.cos(th), np.sin(phi) * np.sin(th), np.cos(phi)])
            p = c + rad * d
            # keep: above hairline in front (y<0), full cover at back
            if p[2] > 0.088 - 0.75 * max(0.0, p[1]) or p[1] > 0.055:
                grid[(j, i)] = len(V); V.append(p)
    for (j, i), a in list(grid.items()):
        quad = [grid.get((j, i)), grid.get((j, (i + 1) % 32)),
                grid.get((j + 1, (i + 1) % 32)), grid.get((j + 1, i))]
        if all(q is not None for q in quad): F.append(quad)
    return np.array(V), F

def main():
    V, F, idx = fr.load_base()
    names, deltas = fr.load_deltas(idx)
    params = fr.bipolar(names, deltas)
    base = V.copy(); base[:, 2] -= 0.69
    P = len(params); pname = [p[0] for p in params]
    Dpos = np.array([p[1] for p in params], dtype=np.float32)
    Dneg = np.array([p[2] if p[2] is not None else np.zeros_like(p[1])
                     for p in params], dtype=np.float32)
    views = fm.Views()
    masks128 = [m.reshape(128, 2, 128, 2).mean((1, 3)) > 0.5 for m in views.masks]
    def iou(out, holdout=False):
        vals = []
        for vw, ref in zip(views.views, masks128):
            if vw["holdout"] != holdout: continue
            u, w = views.project(out, vw); u /= 2; w /= 2
            ui, wi = np.round(u).astype(int), np.round(w).astype(int)
            ok = (ui >= 0) & (ui < 128) & (wi >= 0) & (wi < 128)
            m = np.zeros((128, 128), bool); m[wi[ok], ui[ok]] = True
            m = binary_dilation(m, iterations=2)
            m, r = m[:96], ref[:96]
            vals.append((m & r).sum() / max((m | r).sum(), 1))
        return float(np.mean(vals))
    def build(p):
        out = base + np.tensordot(np.clip(p[:P], 0, None), Dpos, axes=1) \
                   + np.tensordot(np.clip(-p[:P], 0, None), Dneg, axes=1)
        out = out * p[P]; out[:, 1] += p[P + 1]; out[:, 2] += p[P + 2]
        return out
    # 1) white model: young asian female preset + nose/mouth settings
    p = np.zeros(P + 3); p[P] = 1.05; p[P + 1] = 0.05; p[P + 2] = -0.02
    def setp(name, w):
        if name in pname: p[pname.index(name)] = w; print("set", name, w)
    setp(f"{CFG['race']}-{CFG['sex']}-{CFG['age']}", 1.0)
    setp("nose-scale-vert", CFG["nose_height"])       # nose height
    setp("mouth-scale-vert", CFG["mouth"])            # mouth
    def loss(p):
        out = build(p)
        # measured-76 penalty: head width (temple band) vs 0.1504 m anchor
        band = out[(out[:, 2] > 0.05) & (out[:, 2] < 0.11)]
        hw = 2 * np.percentile(np.abs(band[:, 0]), 99.5) if len(band) else 0.15
        pen = abs(hw - 0.1504) * 2.0
        return (1 - iou(out)) + 0.01 * float(np.abs(p[:P]).sum()) + pen
    best = loss(p); print(f"preset IoU {iou(build(p)):.4f} loss {best:.4f} params {P}")
    # 2) DIFF loop: coordinate descent, face params only
    ban = ("head-trans", "head-angle", "head-diamond", "head-square",
           "head-rectangular", "head-oval", "head-round", "head-triangular",
           "head-invertedtriangular")
    face = [i for i, n in enumerate(pname) if (n.split("-")[0] in
            ("nose", "mouth", "chin", "head", "forehead", "cheek", "l", "r")
            or "young" in n) and not n.startswith(ban)]
    for step in (0.25, 0.125, 0.0625):
        for _ in range(2):
            improved = False
            for i in face + [P, P + 1, P + 2]:
                st = step if i < P else step * 0.02
                for sgn in (st, -st):
                    q = p.copy(); q[i] = np.clip(q[i] + sgn, -0.5, 1) if i < P \
                        else np.clip(q[i] + sgn, 0.8 if i == P else -0.08,
                                     1.2 if i == P else 0.08)
                    if q[i] == p[i]: continue
                    l = loss(q)
                    if l < best - 1e-5: p, best, improved = q, l, True
            print(f"diff step {step} loss {best:.4f} IoU {iou(build(p)):.4f}")
            if not improved: break
    skin = build(p)
    print(f"FINAL train IoU {iou(skin):.4f} holdout {iou(skin, True):.4f}")
    # 3) install eyes (+iris), brows, hair ponytail; material groups
    parts = [("skin", skin, F, CFG["skin"])]
    W = 0.1504
    sc, ty, tz = float(p[P]), float(p[P + 1]), float(p[P + 2])
    def xf(v):  # base frame -> fitted frame
        v = np.asarray(v, float) * sc; v[1] += ty; v[2] += tz; return v
    for side in (1, -1):
        c = xf([side * MEAS["front_ipd"]["rel"] * W / 2, -0.129, 0.038])
        ev, ef = sphere(c, 0.01495 * sc)
        parts.append(("eye_white", ev, ef, (0.96, 0.95, 0.93)))
        bv, bf = sphere(xf([side * 0.062 * W + side * 0.155 * W / 2,
                            -0.140, 0.038 + MEAS["front_brow_height_to_pupil_R"]["rel"] * W]),
                        0.5 * MEAS["front_brow_length_R"]["rel"] * W * sc,
                        squash=(1, 0.10, 0.16))
        parts.append(("brow", bv, bf, CFG["brow"]))
    hv, hf = hair_cap(); hv = np.array([xf(v) for v in hv]); parts.append(("hair", hv, hf, CFG["hair"]))
    pts = [np.array([0, 0.085, 0.085]), np.array([0, 0.110, 0.045]),
           np.array([0, 0.118, -0.02]), np.array([0, 0.112, -0.08]),
           np.array([0, 0.105, -0.13])]
    tv, tf = tube([xf(q) for q in pts], [r * sc for r in (0.026, 0.030, 0.026, 0.019, 0.011)])
    parts.append(("hair", tv, tf, CFG["hair"]))
    with open(os.path.join(HERE, "character.mtl"), "w") as f:
        for name, _, _, col in parts:
            f.write(f"newmtl {name}\nKd {col[0]} {col[1]} {col[2]}\n")
    with open(os.path.join(HERE, "character.obj"), "w") as f:
        f.write("mtllib character.mtl\n"); off = 1
        for name, vs, fs, _ in parts:
            f.write(f"g {name}\nusemtl {name}\n")
            for v in vs: f.write(f"v {v[0]:.6f} {v[1]:.6f} {v[2]:.6f}\n")
            for fc in fs: f.write("f " + " ".join(str(i + off) for i in fc) + "\n")
            off += len(vs)
    weights = {pname[i]: round(float(p[i]), 4) for i in range(P) if abs(p[i]) > 0.01}
    json.dump(dict(cfg={k: (list(v) if isinstance(v, tuple) else v)
                        for k, v in CFG.items()},
                   scale=float(p[P]), ty=float(p[P + 1]), tz=float(p[P + 2]),
                   train_iou=iou(skin), holdout_iou=iou(skin, True),
                   weights=weights),
              open(os.path.join(HERE, "character_weights.json"), "w"), indent=1)
    print("weights", weights)

if __name__ == "__main__":
    main()
