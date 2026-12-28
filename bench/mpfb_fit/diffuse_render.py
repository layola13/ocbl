#!/usr/bin/env python3
"""Apply user diffuse (albedo) to the white-model character.

The shipped base_head.obj has no vt (stripped on import), so UVs are
generated to match the diffuse layout (face centre, ears at
u~0.20/0.80, scalp top, shoulders bottom): u from azimuth about the
head axis calibrated on the ears, v from height calibrated on
eye/chin rows of the texture.  Skin faces sample the texture;
eyes/brows/hair keep their material colours.  Writes
character_uv.obj (+vt, map_Kd diffuse.jpg) and
character_diffuse.png (front/side/3-4/back + close-up), plus
character_compare.png (plaster | diffuse front).
"""
import os, shutil, sys
import numpy as np
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
SRC_TEX = os.path.expanduser("~/workspace/user/files/1798473108158_0_9nnc.jpg")
TEX = os.path.join(HERE, "diffuse.jpg")
if os.path.exists(SRC_TEX):
    shutil.copy(SRC_TEX, TEX)
tex = np.asarray(Image.open(TEX).convert("RGB")).astype(float) / 255
TH, TW = tex.shape[:2]
EYE_SRC = os.path.expanduser("~/workspace/user/files/1798473392573_1_0jpa.jpg")
EYE_TEX = os.path.join(HERE, "eye_diffuse.jpg")
if os.path.exists(EYE_SRC):
    shutil.copy(EYE_SRC, EYE_TEX)
eye_tex = np.asarray(Image.open(EYE_TEX).convert("RGB")).astype(float) / 255
EH, EW = eye_tex.shape[:2]

def eye_colour(local, right):
    """local: (x,z)/radius on eyeball front. Iris disc from top circle,
    sclera from bottom ring of the sheet; right eye = right half."""
    x0 = 0.5 if right else 0.0
    r = np.hypot(local[0], local[1])
    if r < 0.40:  # iris + pupil (shrunk)
        u = x0 + 0.25 + local[0] / 0.40 * 0.175
        v = 0.295 - local[1] / 0.40 * 0.175
    else:         # sclera ring (hole in middle maps to limbus)
        u = x0 + 0.25 + local[0] * 0.225
        v = 0.745 - local[1] * 0.225
    return eye_tex[min(EH - 1, max(0, int(v * EH))),
                   min(EW - 1, max(0, int(u * EW)))]

def load_groups(path):
    parts, name, V, F = [], "skin", [], []
    off = 0
    for line in open(path):
        if line.startswith("g "):
            if V: parts.append((name, np.array(V), F)); off += len(V); V, F = [], []
            name = line.split()[1]
        elif line.startswith("v "):
            V.append([float(x) for x in line.split()[1:4]])
        elif line.startswith("f "):
            F.append([int(x.split("/")[0]) - 1 - off for x in line.split()[1:]])
    if V: parts.append((name, np.array(V), F))
    return parts

def uv_of(V):
    # aligned to plaster landmarks (2026-12-29): texture eye centres
    # u=0.415/0.582 at mesh x=+-0.031 -> azimuth scale 1.55; v piecewise
    # through chin/mouth/eye/brow rows measured on diffuse.jpg
    theta = np.arctan2(V[:, 0], -(V[:, 1] - 0.0))
    u = 0.5 + theta / (2 * np.pi) * 1.55
    # night22 landmark audit (1024px diffuse): eye centre
    # u err 9px, vimg err 3px; nostril u err 2px; lip seam
    # vimg err 4px; chin vimg err ~2px -- all aligned.  Brow
    # was the outlier: diffuse brow centre vimg 0.370 vs mesh
    # brow z 0.045 mapping to vimg 0.344 (26px, double brow).
    # Compress v between eye and brow knots so diffuse brow
    # lands on the brow tube (z 0.045 -> v 0.630, vimg 0.370;
    # tube top z 0.051 -> vimg 0.350 = diffuse brow top 0.349),
    # restoring slope by z 0.085 for the forehead.
    zk = np.array([-0.12, -0.09, -0.058, -0.024, 0.023, 0.045, 0.085, 0.15])
    vk = np.array([0.22, 0.317, 0.429, 0.50, 0.60, 0.630, 0.760, 0.95])
    v = np.interp(V[:, 2], zk, vk)
    return np.stack([np.clip(u, 0, 1), np.clip(v, 0, 1)], 1)

COL = dict(eye_white=(0.96, 0.95, 0.93), iris=(0.16, 0.10, 0.06),
           brow=(0.16, 0.11, 0.08), hair=(0.155, 0.110, 0.076),
           hair_s1=(0.165, 0.118, 0.082), hair_s2=(0.185, 0.134, 0.094),
           hair_s3=(0.205, 0.150, 0.106), hair_s4=(0.228, 0.168, 0.120),
           lid=(0.80, 0.58, 0.47), neck=(0.80, 0.58, 0.47), collar=(0.16, 0.22, 0.28),  # diffuse skin median, no white band
           skin=(0.93, 0.76, 0.66))

def vertex_normals(V, F):
    """Area-weighted smooth vertex normals (kills low-poly facets)."""
    N = np.zeros_like(V)
    for f in F:
        for k in range(1, len(f) - 1):
            i0, i1, i2 = f[0], f[k], f[k + 1]
            n = np.cross(V[i1] - V[i0], V[i2] - V[i0])
            N[i0] += n; N[i1] += n; N[i2] += n
    ln = np.linalg.norm(N, axis=1, keepdims=True)
    return N / np.maximum(ln, 1e-12)

def bilinear(img, uu, vv):
    """Bilinear sample img[H,W,3] at float uv in [0,1] (v down)."""
    h, w = img.shape[:2]
    x = np.clip(uu, 0, 1) * (w - 1); y = np.clip(vv, 0, 1) * (h - 1)
    x0 = np.floor(x).astype(int); y0 = np.floor(y).astype(int)
    x1 = np.minimum(x0 + 1, w - 1); y1 = np.minimum(y0 + 1, h - 1)
    fx = (x - x0)[..., None]; fy = (y - y0)[..., None]
    return (img[y0, x0] * (1 - fx) * (1 - fy) + img[y0, x1] * fx * (1 - fy)
            + img[y1, x0] * (1 - fx) * fy + img[y1, x1] * fx * fy)

def render(parts, yaw, W=480, H=600, textured=True):
    """Z-buffer rasteriser, barycentric texture interpolation."""
    c, s = np.cos(yaw), np.sin(yaw)
    R = np.array([[c, -s, 0], [s, c, 0], [0, 0, 1.]])
    scale = H / 0.42
    img = np.full((H, W, 3), 18.0)
    zbuf = np.full((H, W), 1e9)
    light = np.array([-0.4, -0.8, 0.45]); light /= np.linalg.norm(light)
    for name, V, F in parts:
        P = V @ R.T
        VN = vertex_normals(V, F) @ R.T
        xy = np.stack([P[:, 0] * scale + W / 2, H / 2 - P[:, 2] * scale], 1)
        uv = uv_of(V) if name == "skin" else None
        cen = V.mean(0); rad = np.linalg.norm(V - cen, axis=1).max() if len(V) else 1
        for f in F:
            for k in range(1, len(f) - 1):
                idx = [f[0], f[k], f[k + 1]]
                tri = P[idx]; pts = xy[idx]
                n = np.cross(tri[1] - tri[0], tri[2] - tri[0])
                if np.linalg.norm(n) < 1e-12: continue
                x0, x1 = int(max(0, pts[:, 0].min())), int(min(W - 1, pts[:, 0].max()))
                y0, y1 = int(max(0, pts[:, 1].min())), int(min(H - 1, pts[:, 1].max()))
                if x1 < x0 or y1 < y0: continue
                gx, gy = np.meshgrid(np.arange(x0, x1 + 1), np.arange(y0, y1 + 1))
                d = (pts[1, 1] - pts[2, 1]) * (pts[0, 0] - pts[2, 0]) + \
                    (pts[2, 0] - pts[1, 0]) * (pts[0, 1] - pts[2, 1])
                if abs(d) < 1e-9: continue
                a = ((pts[1, 1] - pts[2, 1]) * (gx - pts[2, 0]) +
                     (pts[2, 0] - pts[1, 0]) * (gy - pts[2, 1])) / d
                b = ((pts[2, 1] - pts[0, 1]) * (gx - pts[2, 0]) +
                     (pts[0, 0] - pts[2, 0]) * (gy - pts[2, 1])) / d
                cc = 1 - a - b
                m = (a >= 0) & (b >= 0) & (cc >= 0)
                if not m.any(): continue
                depth = a * tri[0, 1] + b * tri[1, 1] + cc * tri[2, 1]
                sub_z = zbuf[y0:y1 + 1, x0:x1 + 1]
                m &= depth < sub_z
                if not m.any(): continue
                # smooth shading: barycentric vertex-normal interpolation
                nrm = (a[..., None] * VN[idx[0]] + b[..., None] * VN[idx[1]]
                       + cc[..., None] * VN[idx[2]])
                nrm /= np.maximum(np.linalg.norm(nrm, axis=-1, keepdims=True), 1e-12)
                shade = 0.35 + 0.65 * np.abs(nrm @ light)
                if textured and name == "skin":
                    uu = a * uv[idx[0], 0] + b * uv[idx[1], 0] + cc * uv[idx[2], 0]
                    vv = a * uv[idx[0], 1] + b * uv[idx[1], 1] + cc * uv[idx[2], 1]
                    col = bilinear(tex, uu, 1 - vv)
                elif textured and name == "eye_white":
                    loc = (a[..., None] * V[idx[0]] + b[..., None] * V[idx[1]] +
                           cc[..., None] * V[idx[2]] - cen) / rad
                    r = np.hypot(loc[..., 0], loc[..., 2])
                    xoff = 0.5 if cen[0] > 0 else 0.0
                    # night22: iris 0.52r -> 0.46r (13.5mm -> 12.0mm
                    # diameter, human ~11.7); upper lid at +0.30r
                    # then covers ~17% of the iris, awake gaze
                    iris = r < 0.46
                    uu = np.where(iris, xoff + 0.25 + loc[..., 0] / 0.46 * 0.175,
                                  xoff + 0.25 + loc[..., 0] * 0.225)
                    vv = np.where(iris, 0.295 - loc[..., 2] / 0.46 * 0.175,
                                  0.745 - loc[..., 2] * 0.225)
                    col = eye_tex[np.clip((vv * EH).astype(int), 0, EH - 1),
                                  np.clip((uu * EW).astype(int), 0, EW - 1)]
                    col = col * np.where(iris[..., None], 0.80, 1.0)  # deeper iris
                    # sclera veins too pink at full strength: lift
                    # toward white outside the iris
                    col = np.where(iris[..., None], col,
                                   col * 0.72 + np.array([0.28, 0.27, 0.26]))
                    # corneal catchlight (eye texture has none):
                    # small gaussian upper-inner, the gaze cue
                    hl = np.exp(-(((loc[..., 0] + 0.16) / 0.13) ** 2
                                  + ((loc[..., 2] - 0.20) / 0.13) ** 2))
                    col = np.clip(col + hl[..., None] * 0.55, 0, 1)
                elif textured and name == "iris":
                    col = np.full(gx.shape + (3,), [0.05, 0.04, 0.03])
                elif textured and name == "hair":
                    # procedural strand stripes along hair flow:
                    # azimuth stripes swept back + height falloff +
                    # anisotropic highlight band (no strand geometry)
                    pos = (a[..., None] * V[idx[0]] + b[..., None] * V[idx[1]] +
                           cc[..., None] * V[idx[2]])
                    az = np.arctan2(pos[..., 0], -(pos[..., 1] + 0.04))
                    # dense strand texture along the flow (azimuth
                    # lines swept back, phase drifting with height
                    # and a low-freq wave so lines are not ruler-
                    # straight); two octaves + per-strand jitter
                    # night23: coarser flow stripes, visible
                    ph = az * 185 + pos[..., 2] * 150 \
                        + 3.0 * np.sin(az * 23 + pos[..., 2] * 55) \
                        + 1.2 * np.sin(az * 61 - pos[..., 2] * 90)
                    stripe = 0.76 + 0.24 * np.sin(ph)  # night23: strand direction readable
                    fine = 0.94 + 0.06 * np.sin(ph * 2.7 + 1.3)
                    # anisotropic highlight band across the crown
                    band = np.exp(-((pos[..., 2] - 0.095) / 0.045) ** 2) \
                        * (0.30 + 0.12 * np.sin(ph))  # night23: stronger warm highlight band
                    base = np.array(COL["hair"])  # night23: deep brown base, was near-black
                    col = base * (stripe * fine)[..., None] + band[..., None] * \
                        np.array([0.20, 0.14, 0.09])
                elif textured:
                    col = np.full(gx.shape + (3,), COL.get(name, (0.8, 0.8, 0.8)))
                else:
                    col = np.full(gx.shape + (3,), [0.92, 0.91, 0.90])
                sub = img[y0:y1 + 1, x0:x1 + 1]
                sub[m] = np.clip(col[m] * shade[m][:, None], 0, 1) * 255
                sub_z[m] = depth[m]
    return Image.fromarray(img.astype(np.uint8))

def main():
    parts = load_groups(os.path.join(HERE, "character.obj"))
    print([(n, len(v), len(f)) for n, v, f in parts])
    # UV obj + mtl
    with open(os.path.join(HERE, "character.mtl"), "a") as f:
        f.write("newmtl skin_diffuse\nKd 1 1 1\nmap_Kd diffuse.jpg\n")
    with open(os.path.join(HERE, "character_uv.obj"), "w") as f:
        f.write("mtllib character.mtl\n"); off = 1
        for name, V, F in parts:
            f.write(f"g {name}\nusemtl {'skin_diffuse' if name == 'skin' else name}\n")
            for v in V: f.write(f"v {v[0]:.6f} {v[1]:.6f} {v[2]:.6f}\n")
            for u, vv in uv_of(V): f.write(f"vt {u:.6f} {vv:.6f}\n")
            for fc in F:
                f.write("f " + " ".join(f"{i+off}/{i+off}" for i in fc) + "\n")
            off += len(V)
    sheet = Image.new("RGB", (1920, 1200), (18, 18, 18)); dr = ImageDraw.Draw(sheet)
    for i, (name, yaw) in enumerate([("FRONT", 0), ("SIDE", np.pi / 2),
                                     ("3/4", 0.6), ("BACK", np.pi)]):
        sheet.paste(render(parts, yaw), (i * 480, 0))
        dr.text((i * 480 + 16, 12), name, fill=(255, 255, 255))
    sheet.paste(render(parts, 0, W=960, H=560), (480, 620))
    dr.text((496, 632), "DIFFUSE CLOSE-UP", fill=(255, 255, 255))
    sheet.save(os.path.join(HERE, "character_diffuse.png"))
    psheet = Image.new("RGB", (1920, 600), (18, 18, 18)); pdr = ImageDraw.Draw(psheet)
    for i, (name, yaw) in enumerate([("FRONT", 0), ("SIDE", np.pi / 2),
                                     ("3/4", 0.6), ("BACK", np.pi)]):
        psheet.paste(render(parts, yaw, textured=False), (i * 480, 0))
        pdr.text((i * 480 + 16, 12), "PLASTER " + name, fill=(255, 255, 255))
    psheet.save(os.path.join(HERE, "character_plaster.png"))
    comp = Image.new("RGB", (960, 600), (18, 18, 18)); dr = ImageDraw.Draw(comp)
    comp.paste(render(parts, 0, textured=False), (0, 0))
    comp.paste(render(parts, 0, textured=True), (480, 0))
    dr.text((16, 12), "PLASTER (76-param fit)", fill=(255, 255, 255))
    dr.text((496, 12), "DIFFUSE", fill=(255, 255, 255))
    comp.save(os.path.join(HERE, "character_compare.png"))
    print("character_diffuse.png character_compare.png character_uv.obj")

if __name__ == "__main__":
    main()
