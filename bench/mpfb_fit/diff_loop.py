#!/usr/bin/env python3
"""User workflow: white-model skin (no eyes) -> install eyes -> install
brows -> DIFF loop auto-tunes parameters until IoU target.

Stages:
 1 skin : morph weights fit to black/white silhouette IoU (train views)
 2 eyes : eyeball spheres installed; eye params fit to measured-76
          (IPD 0.412W, eye width 0.181W) + silhouette
 3 brows: brow ellipsoids installed; brow params fit to measured-76
          (length 0.311W, 0.117W above pupil, interbrow 0.124W)
 4 diff : joint loop, loss = (1-IoU) + lam_n * normal-map diff
          + lam_m * measured-76 penalty; iterate to IoU target / max rounds.
Presets: age/sex/race macro-weight starting points (applied by target-name
substring match; real MPFB macro targets plug in unchanged).
Normal diff: rendered front normal map vs reference normal map if an
aligned 256x256 reference is supplied (--ref-normal), else term reported 0.
"""
import argparse, json, os
import numpy as np
import fit_morph as fm

PRESETS = {  # macro starting weights by name substring
    "age":  {"young": {"age": 0.25}, "adult": {"age": 0.5}, "old": {"age": 0.9}},
    "sex":  {"female": {"female": 1.0, "male": 0.0}, "male": {"male": 1.0, "female": 0.0}},
    "race": {"caucasian": {"caucasian": 1.0}, "asian": {"asian": 1.0},
             "african": {"african": 1.0}},
}
MEAS = {"ipd": 0.412, "eye_w": 0.181, "brow_len": 0.311,
        "brow_above_pupil": 0.117, "interbrow": 0.124, "head_w": 1.0}

def preset_weights(names, age="adult", sex="female", race="caucasian"):
    w = np.zeros(len(names))
    for group, choice in (("age", age), ("sex", sex), ("race", race)):
        for sub, val in PRESETS[group][choice].items():
            for i, n in enumerate(names):
                if sub in n.lower(): w[i] = val
    return w

def sphere(c, r, nu=14, nv=10, squash=(1, 1, 1)):
    V, F = [], []
    for i in range(nv + 1):
        th = np.pi * i / nv
        for j in range(nu):
            ph = 2 * np.pi * j / nu
            V.append(c + r * np.array([np.sin(th) * np.cos(ph) * squash[0],
                                       np.sin(th) * np.sin(ph) * squash[1],
                                       np.cos(th) * squash[2]]))
    for i in range(nv):
        for j in range(nu):
            a, b = i * nu + j, i * nu + (j + 1) % nu
            F += [[a, b, a + nu], [b, b + nu, a + nu]]
    return np.array(V), np.array(F)

class Model:
    """base + morph deltas + eye/brow params. Head width W metres."""
    def __init__(self, base, faces, deltas, W=0.165, pupil_z=0.035, front_y=-0.085):
        self.base, self.faces, self.deltas = base, faces, deltas
        self.W, self.pupil_z, self.front_y = W, pupil_z, front_y
        # params: [morph..., eye_ipd_scale, eye_r_scale, eye_z_off,
        #          brow_len_scale, brow_z_off, brow_thick_scale]
        self.n_morph = len(deltas)
    def skin(self, p):
        w = p[:self.n_morph]
        return self.base + (np.tensordot(w, self.deltas, axes=1) if self.n_morph else 0)
    def build(self, p, eyes=True, brows=True):
        V, F = self.skin(p), [self.faces]
        ipd = MEAS["ipd"] * self.W * p[self.n_morph]
        er = MEAS["eye_w"] * self.W / 2 * p[self.n_morph + 1]
        ez = self.pupil_z + p[self.n_morph + 2]
        if eyes:
            for s in (-1, 1):
                sv, sf = sphere(np.array([s * ipd / 2, self.front_y, ez]), er)
                F.append(sf + len(V)); V = np.vstack([V, sv])
        if brows:
            bl = MEAS["brow_len"] * self.W * p[self.n_morph + 3]
            bz = ez + MEAS["brow_above_pupil"] * self.W + p[self.n_morph + 4]
            bt = 0.008 * p[self.n_morph + 5]
            for s in (-1, 1):
                cx = s * (MEAS["interbrow"] * self.W / 2 + bl / 2)
                sv, sf = sphere(np.array([cx, self.front_y - 0.004, bz]), 1.0,
                                squash=(bl / 2, bt, bt * 0.7))
                F.append(sf + len(V)); V = np.vstack([V, sv])
        return V, np.vstack(F)
    def measured_err(self, p):
        e = [abs(p[self.n_morph] - 1), abs(p[self.n_morph + 1] - 1),
             abs(p[self.n_morph + 3] - 1), abs(p[self.n_morph + 5] - 1),
             abs(p[self.n_morph + 2]) / self.W, abs(p[self.n_morph + 4]) / self.W]
        return float(np.mean(e))

def vertex_normals(V, F):
    n = np.zeros_like(V)
    tri = V[F]
    fn = np.cross(tri[:, 1] - tri[:, 0], tri[:, 2] - tri[:, 0])
    for k in range(3): np.add.at(n, F[:, k], fn)
    return n / np.maximum(np.linalg.norm(n, axis=1, keepdims=True), 1e-12)

def normal_map(views, V, F):
    """Front view (yaw~0) splatted normal map 256x256x3 in [-1,1]."""
    v = min(views.views, key=lambda v: abs(v["yaw"]))
    u, w = views.project(V, v)
    ui, wi = np.round(u).astype(int), np.round(w).astype(int)
    ok = (ui >= 0) & (ui < 256) & (wi >= 0) & (wi < 256)
    img = np.zeros((256, 256, 3)); cnt = np.zeros((256, 256))
    N = vertex_normals(V, F)
    np.add.at(img, (wi[ok], ui[ok]), N[ok]); np.add.at(cnt, (wi[ok], ui[ok]), 1)
    m = cnt > 0
    img[m] /= np.maximum(np.linalg.norm(img[m], axis=1, keepdims=True), 1e-12)
    return img, m

def descend(loss_fn, p, idx, lo, hi, step0=0.2, rounds=8, label=""):
    p = p.copy(); best = loss_fn(p)
    step = step0
    for r in range(rounds):
        improved = False
        for i in idx:
            for s in (step, -step):
                c = p.copy(); c[i] = np.clip(c[i] + s, lo[i], hi[i])
                if c[i] == p[i]: continue
                l = loss_fn(c)
                if l < best - 1e-5: p, best, improved = c, l, True
        print(f"  {label} round{r} step={step:.3f} loss={best:.4f}")
        if not improved: step /= 2
        if step < 0.01: break
    return p, best

def run(model, views, p0, ref_normal=None, iou_target=0.946):
    n = model.n_morph
    lo = np.concatenate([np.zeros(n), [0.7, 0.7, -0.02, 0.7, -0.02, 0.5]])
    hi = np.concatenate([np.ones(n), [1.3, 1.3, 0.02, 1.3, 0.02, 1.8]])
    sub = slice(None, None, 2)  # silhouette subsample for speed
    def iou_of(V): return views.iou(V[sub])[0]
    # stage 1: white skin, no eyes/brows
    print("stage1 white skin (no eyes)")
    p, _ = descend(lambda p: 1 - iou_of(model.skin(p)), p0,
                   list(range(n)), lo, hi, label="skin")
    print(f"  skin trainIoU={iou_of(model.skin(p)):.4f}")
    # stage 2: install eyes
    print("stage2 install eyes")
    p, _ = descend(lambda p: (1 - iou_of(model.build(p, brows=False)[0]))
                   + 0.5 * model.measured_err(p), p,
                   [n, n + 1, n + 2], lo, hi, step0=0.1, label="eyes")
    # stage 3: install brows
    print("stage3 install brows")
    p, _ = descend(lambda p: (1 - iou_of(model.build(p)[0]))
                   + 0.5 * model.measured_err(p), p,
                   [n + 3, n + 4, n + 5], lo, hi, step0=0.1, label="brows")
    # stage 4: diff loop, all params
    print("stage4 diff loop (silhouette + normal + measured)")
    def diff_loss(p):
        V, F = model.build(p)
        loss = 1 - iou_of(V) + 0.5 * model.measured_err(p)
        if ref_normal is not None:
            img, m = normal_map(views, V, F)
            rm, rmask = ref_normal
            both = m & rmask
            if both.sum(): loss += 0.3 * float(np.mean(np.abs(img[both] - rm[both])))
        return loss
    for it in range(3):
        p, loss = descend(diff_loss, p, list(range(len(p))), lo, hi,
                          step0=0.1, rounds=5, label=f"diff{it}")
        V, F = model.build(p)
        tr = views.iou(V)[0]; ho = views.iou(V, holdout=True)[0]
        print(f"  diff{it}: trainIoU={tr:.4f} holdoutIoU={ho:.4f} target={iou_target}")
        if tr >= iou_target: break
    return p

def selftest():
    V, F = fm.load_obj(os.path.join(fm.ROOT, "bench/head2/iter20.obj"))
    z = V[:, 2]; zc = (z.max() + z.min()) / 2
    defs = {
        "syn_width_x":  np.stack([V[:,0]*0.10, np.zeros(len(V)), np.zeros(len(V))],1),
        "syn_height_z": np.stack([np.zeros(len(V)), np.zeros(len(V)), (z-zc)*0.10],1),
        "syn_depth_y":  np.stack([np.zeros(len(V)), V[:,1]*0.10, np.zeros(len(V))],1),
        "syn_jaw_taper":np.stack([V[:,0]*-0.15*np.clip((0.0-z)/0.15,0,1),
                                  np.zeros(len(V)), np.zeros(len(V))],1),
    }
    names = list(defs); deltas = np.array([defs[k] for k in names])
    model = Model(V, F, deltas)
    views = fm.Views()
    p0 = np.concatenate([preset_weights(names), [1, 1, 0, 1, 0, 1]])
    print("preset start weights:", dict(zip(names, p0[:len(names)])))
    p = run(model, views, p0)
    Vf, Ff = model.build(p)
    tr, _ = views.iou(Vf); ho, _ = views.iou(Vf, holdout=True)
    print("final params morph:", dict(zip(names, np.round(p[:len(names)], 3))),
          "eye/brow:", np.round(p[len(names):], 3))
    print(f"final trainIoU={tr:.4f} holdoutIoU={ho:.4f} (iter20 exact 0.8961/0.8707)")
    here = os.path.dirname(__file__)
    fm.save_obj(os.path.join(here, "diff_fitted.obj"), Vf, Ff)
    json.dump({"names": names, "params": p.tolist(), "iou": [tr, ho]},
              open(os.path.join(here, "diff_result.json"), "w"), indent=1)
    print("wrote diff_fitted.obj")

if __name__ == "__main__":
    ap = argparse.ArgumentParser(); ap.add_argument("--selftest", action="store_true")
    a = ap.parse_args()
    if a.selftest: selftest()
