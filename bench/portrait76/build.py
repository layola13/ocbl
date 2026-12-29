"""Build an editable OCBl skin cage and closed sculpt mesh from measured-76."""
import argparse
import json
import os
from pathlib import Path
import subprocess
import tempfile

os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")
import numpy as np
from scipy.spatial import cKDTree

from cage import edges, extend_neck, initial_shape, sub, tri
from calibrate import deltas, fit, profile, read_measurements

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def evaluate(bob, cwd, script, path):
    subprocess.run([str(bob), "eval", "--out", str(path), str(script)],
                   cwd=cwd, check=True)


def load_skin(path):
    ids = np.loadtxt(ROOT / "demos/assets/mpfb/index_map.txt", dtype=int)
    vertices, faces = [], []
    with path.open() as src:
        for line in src:
            if line.startswith("v "):
                vertices.append([float(x) for x in line.split()[1:4]])
            elif line.startswith("f "):
                faces.append([int(x.split("/")[0]) - 1 for x in line.split()[1:]])
    skin = ids < 13380
    f = np.asarray(faces, dtype=int)
    if len(ids) != len(vertices) or f.min() < 0 or f.max() >= len(ids):
        raise ValueError("MPFB export and index_map.txt disagree")
    v = np.asarray(vertices)[skin] * 1000
    f = (skin.cumsum() - 1)[f[skin[f].all(axis=1)]]
    if v.shape != (4244, 3) or f.shape != (4220, 4):
        raise ValueError("Expected the OCBl MPFB head skin subset")
    mirror = cKDTree(v).query(v * [-1, 1, 1])[1]
    return v, f, mirror


def save_basis(path, v, faces, cap):
    with path.open("w") as dst:
        dst.write("# OCBl / MPFB | metres, Z up, front -Y\n")
        np.savetxt(dst, v * .001, fmt="v %.11f %.11f %.11f")
        if cap:
            dst.write("v %.11f %.11f %.11f\n" % tuple(cap[0] * .001))
        np.savetxt(dst, faces + 1, fmt="f %d %d %d %d")
        if cap:
            for a, b in cap[1]:
                dst.write(f"f {b+1} {a+1} {len(v)+1}\n")


def target(path, delta):
    with path.open("w") as dst:
        for i, p in enumerate(delta * .001):
            if np.linalg.norm(p) > 1e-12:
                dst.write("%d %.11f %.11f %.11f\n" % (i, *p))


def sample(v, faces, mirror):
    a = sub(v, faces, 2)[0]
    def width(i):
        return a[mirror[i], 0] - a[i, 0]
    values = profile(a[:, 1:])
    values.update(front_intercanthal_width=width(66),
                  front_biocular_outer_width=width(21),
                  front_nose_width_alare=width(318),
                  front_nose_length_glabella_to_subnasale=a[234, 2] - a[343, 2],
                  front_nose_base_to_mouth_center=a[343, 2] - a[[474, 494], 2].mean(),
                  front_mouth_width=width(424),
                  front_bizygomatic_width=width(1564),
                  front_jaw_width_bigonial=width(877),
                  front_three_thirds_lower=a[343, 2] - a[953, 2])
    return values


def build(args):
    m = read_measurements(args.measurements)
    bob = args.bob.resolve(strict=True)
    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=False)
    targets = out / "targets"
    targets.mkdir()
    with tempfile.TemporaryDirectory(dir=out) as tmp:
        seed = Path(tmp) / "base.obj"
        evaluate(bob, ROOT, HERE / "neutral.pipe", seed)
        v, f, mirror = load_skin(seed)

    coarse = initial_shape(v)
    refined = fit(coarse, f, mirror, m)
    base, faces = extend_neck(v, f, m)
    prev, _ = extend_neck(coarse, f, m)
    head, _ = extend_neck(refined, f, m)

    def normals(points):
        a, b, c = points[tri(faces)].transpose(1, 0, 2)
        return np.cross(b - a, c - a)

    if not np.all(np.sum(normals(prev) * normals(head), axis=1) > 0):
        raise ValueError("Invalid deformation: inverted or degenerate face")
    pairs = set(map(tuple, edges(faces)))
    border = sorted((a, b) for a, b in pairs if (b, a) not in pairs)
    if len(border) != 46:
        raise ValueError("Unexpected open edges")
    center = head[np.unique(border)].mean(0)
    save_basis(out / "neutral.obj", base, faces, None)
    save_basis(out / "closed.obj", base, faces, (center, border))
    target(targets / "portrait.target", head - base)
    weights = ["portrait=1"]
    for name, delta in deltas(head).items():
        for suffix, sign in [("plus", 1), ("minus", -1)]:
            key = name + "_" + suffix
            target(targets / (key + ".target"), sign * delta)
            weights.append(key + "=0")

    for name, basis, keys in [("portrait", "neutral", weights[:1]),
                              ("sculpt_base", "closed", weights[:1]),
                              ("controls", "closed", weights)]:
        pipe = out / (name + ".pipe")
        pipe.write_text(f'head = load("{basis}.obj") | morph(dir="targets",weights="{",".join(keys)}")\n')
    evaluate(bob, out, "sculpt_base.pipe", out / "Sculpt.obj")
    with (out / "Sculpt.obj").open() as src:
        replay = np.array([list(map(float, l.split()[1:4])) for l in src if l.startswith("v ")])
    if not np.allclose(replay * 1000, np.vstack((head, center)), rtol=0, atol=1e-6):
        raise ValueError("OCBl target replay differs from fitted mesh")
    before = sample(prev, faces, mirror)
    after = sample(head, faces, mirror)
    report = {k: dict(unit="deg" if k.endswith("_deg") else "mm", target=m[k],
                      before=float(before[k]), after=float(after[k])) for k in after}
    (out / "landmark_check.json").write_text(json.dumps(report, indent=2, allow_nan=False) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("out", type=Path, help="New output directory")
    parser.add_argument("--bob", type=Path, default=ROOT / "bob")
    parser.add_argument("--measurements", type=Path, default=ROOT / "demos/head/measured-76.json")
    build(parser.parse_args())
