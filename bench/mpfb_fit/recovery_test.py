#!/usr/bin/env python3
"""Recovery test: ground-truth weights -> silhouettes -> fit from zero.
Validates optimiser + IoU loss end to end without external data."""
import json, os
import numpy as np
import fit_morph as fm

V, F = fm.load_obj(os.path.join(fm.ROOT, "bench/head2/iter20.obj"))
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
w_true = np.array([0.6, 0.4, 0.8, 0.5, 0.7])
V_true = V + np.tensordot(w_true, deltas, axes=1)

views = fm.Views()
views.masks = [views.silhouette(V_true, v) for v in views.views]  # GT masks
w, Vf = fm.fit(V, deltas, views)
tr, _ = views.iou(Vf); ho, _ = views.iou(Vf, holdout=True)
print("w_true ", w_true)
print("w_fit  ", np.round(w, 3))
print("max|dw|", float(np.abs(w - w_true).max()))
print(f"IoU vs GT train={tr:.4f} holdout={ho:.4f}")
here = os.path.dirname(__file__)
fm.save_obj(os.path.join(here, "recovery_true.obj"), V_true, F)
fm.save_obj(os.path.join(here, "recovery_fitted.obj"), Vf, F)
json.dump({"names": names, "w_true": w_true.tolist(), "w_fit": w.tolist(),
           "iou": [tr, ho]}, open(os.path.join(here, "recovery_result.json"), "w"), indent=1)
