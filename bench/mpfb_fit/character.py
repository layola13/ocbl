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
           skin=(0.93, 0.76, 0.66), lid=(0.80, 0.58, 0.47), nose_height=0.35,  # night22 lid lightened (was 0.70/0.48/0.38 heavy band)
           eye_colour=(0.16, 0.10, 0.06), brow=(0.16, 0.11, 0.08),  # night22 lighter: diffuse carries brow pigment
           mouth=0.15, hair=(0.17, 0.13, 0.10), hairstyle="ponytail")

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

def tube(points, radii, seg=14, squash_y=0.7):
    """Tube along points, cross-section in tangent frame
    (x-ish axis full radius, y-ish axis squash_y)."""
    V, F = [], []
    pts = [np.asarray(p, float) for p in points]
    a = None
    for j, (p, r) in enumerate(zip(pts, radii)):
        t = pts[min(j + 1, len(pts) - 1)] - pts[max(j - 1, 0)]
        t = t / max(np.linalg.norm(t), 1e-9)
        if a is None:  # parallel-transport frame (no flips)
            a = np.cross(t, [0, 0, 1.0])
            if np.linalg.norm(a) < 0.1: a = np.cross(t, [1.0, 0, 0])
        a = a - t * (a @ t)
        if np.linalg.norm(a) < 1e-6:
            a = np.cross(t, [1.0, 0, 0])
        a /= np.linalg.norm(a); b = np.cross(t, a)
        for i in range(seg):
            th = 2 * np.pi * i / seg
            V.append(p + r * (np.cos(th) * a + squash_y * np.sin(th) * b))
    V = np.array(V)
    for j in range(len(pts) - 1):
        for i in range(seg):
            F.append([j * seg + i, j * seg + (i + 1) % seg,
                      (j + 1) * seg + (i + 1) % seg, (j + 1) * seg + i])
    return V, F

CAP_C = np.array([0, -0.042, 0.062])
# R x/y enlarged ~2% so the harder crown/side taper below
# keeps the same silhouette without scalp poking through
CAP_R = np.array([0.0905, 0.1035, 0.100])  # z 0.104->0.100 night 20: follow forehead-vert crown press, hair top 0.852->0.824W, no scalp poke in render

def hairline_z(d):
    # hairline by azimuth: front high, sides above ear, back low.
    # Front edge is a natural curve, not a straight beanie rim:
    # slight widow's peak dipping at centre, shallow recession
    # arcs either side, then temples descending to wrap the
    # temple band in front of the ears.
    yd = d[1]  # -1 front .. +1 back
    x = abs(d[0]); f = max(0.0, -yd)
    # swept-back hairline, no fringe: centre raised again
    # (0.195W -> ~0.27W above pupil) and widow dip shallowed
    # (-0.012 -> -0.006; the deep centre dip + low centre read
    # as a straight bowl fringe with a centre point), recession
    # arcs deepened then smoothed (0.017 read as an M-shaped
    # hairline in render; 0.009, ~0.30W), temples still
    # descend to wrap (-0.024 -> -0.018) so the forehead is
    # fully exposed and the edge arcs back at the sides
    # night 23: front edge read as a straight black fringe --
    # centre/recession z were within 2mm across the forehead.
    # Natural arc: centre slightly high, shallow dip either
    # side, recession arcs back, temples/sideburns descend;
    # plus a small per-azimuth wave so no straight cut edge.
    az = np.arctan2(d[1], d[0])
    return 0.0435 - 0.028 * yd - 0.050 * max(0.0, yd) ** 2 \
        + 0.030 * f * (1 - x) \
        + 0.012 * x * f \
        - 0.108 * x ** 2.5 * (1 - abs(yd)) \
        + 0.045 * x ** 2.5 * np.exp(-(yd / 0.30) ** 2) \
        - 0.002 * np.exp(-(x / 0.15) ** 2) * f \
        - 0.007 * np.exp(-((x - 0.26) / 0.16) ** 2) * f \
        + 0.010 * np.exp(-((x - 0.50) / 0.20) ** 2) * f \
        - 0.022 * np.exp(-((x - 0.84) / 0.19) ** 2) * f \
        + f * (0.0008 * np.sin(9 * az + 1.1)  # first wave read scalloped
               + 0.0005 * np.sin(17 * az + 0.3))

def cap_point(d, lift=0.0):
    p = CAP_C + CAP_R * d * (1 + lift)
    # widen low sides: ellipsoid narrows below z 0.02 and
    # left the ears (x +-0.087 base) outside the cap
    p[0] *= 1 + 0.045 * np.clip((0.04 - p[2]) / 0.08, 0, 1) * abs(d[0])  # 0.06 bowl width, 0.02 ears poked through side panels in render; 0.045 covers
    # temple wrap: cap x-radius is under skin width at temple
    # height, leaving a skin band above the ears; bulge the
    # front-side quadrant out over the temples
    temple = np.exp(-((abs(d[0]) - 0.78) / 0.28) ** 2) \
        * max(0.0, -d[1]) * np.clip((0.11 - p[2]) / 0.09, 0, 1)
    p[0] *= 1 + 0.030 * temple
    # flatten/narrow the crown: full-width dome read as a beanie;
    # taper x/y above z 0.08 (ear-level sides untouched), top
    # stays ~1mm over the scalp dome (skin top fitted 0.1458,
    # cap top fitted ~0.1468)
    # narrow the sides to the temple: cap shell sat 11-14mm
    # off the skin at z 0.06-0.10 (wide helmet sides); taper
    # x above ear level only, ear coverage below untouched
    # beanie volume: cap half-width sat 3-12mm off the skin at
    # fitted z 0.04-0.14; narrow sides harder (-9% -> -10%;
    # -13% + crown -5.5% let scalp poke through upper sides,
    # seen in render, backed off)
    # and taper the crown more, plus flatten the very top
    # (z above 0.12 compressed 2%; cap top fitted 0.1499 vs
    # skin 0.1484, so only ~1mm of flattening is safe)
    # night 19: crown read as a tall pompadour/beanie (hair top
    # 5mm over skin, sides 9mm off skin at z 0.08 fitted).
    # Sides pulled to the temples harder and crown compressed
    # more; ear-level coverage below z 0.02 untouched so the
    # ear lower third stays exposed.  -14% sides poked scalp
    # in night 17, so -13.5% here and verified in render.
    p[0] *= 1 - 0.135 * np.clip((p[2] - 0.020) / 0.050, 0, 1) * abs(d[0])
    taper = np.clip((p[2] - 0.08) / 0.085, 0, 1)
    p[0] *= 1 - 0.055 * taper
    p[1] = CAP_C[1] + (p[1] - CAP_C[1]) * (1 - 0.020 * taper)
    if p[2] > 0.115:
        p[2] = 0.115 + (p[2] - 0.115) * 0.97
    # round the top corners (night 21): front silhouette had
    # square corners -- cap half-width sat 5-10mm off the skin
    # at fitted z 0.04-0.14, staying wide high then dropping.
    # Progressive superellipse-style taper: x pulled in with a
    # power curve in height (ear level untouched), and the
    # side crown dropped a few mm so the dome arcs instead of
    # a flat top with corners.  Centre top unchanged.
    rnd = np.clip((p[2] - 0.020) / 0.100, 0, 1)
    # first attempt 0.090 / drop 0.004 poked scalp patches
    # through both top corners (diffuse); backed off below
    p[0] *= 1 - 0.035 * rnd ** 1.2 * abs(d[0])  # 0.055 still poked top corners
    p[2] -= 0.001 * np.clip((p[2] - 0.08) / 0.06, 0, 1) ** 2 * d[0] ** 2
    # azimuthal lump noise: a perfect ellipsoid outline reads
    # as a beanie in every view; radius waves (strands use
    # cap_point too, so they follow the lumps).  Amplitude
    # halved night 19: the outward bias was adding crown volume.
    az = np.arctan2(d[1], d[0])
    lump = 1.011 + 0.009 * np.sin(11 * az + 2.0 * np.sin(5 * d[2] + 1.3)) \
        + 0.006 * np.sin(23 * az - 3.0 * d[2])  # mostly outward: inward poked scalp spots
    p = CAP_C + (p - CAP_C) * lump
    return p

def hair_cap():
    # scalp shell hugging the skull (base frame): skin bbox fitted
    # x +-0.091 y[-0.122,0.096] z top 0.147; cap top fitted 0.151
    # (was 0.158, egg; 0.148 let scalp poke through), front fitted
    # -0.112 (was -0.134 protruding shell), sides fitted +-0.096.
    # Hairline front centre fitted
    # z 0.086 vs measured-76 thirds target 0.093 (glabella pupil
    # +0.106W + upper third 0.358W); temple raise flattens the arc
    # whose centre peak read as a high hairline / huge forehead.
    # Dark under-layer only: strand bundles cover its smooth edge.
    V, F, grid = [], [], {}
    for j, phi in enumerate(np.linspace(0, np.pi, 65)):       # phi from top
        for i, th in enumerate(np.linspace(0, 2 * np.pi, 97)[:-1]):
            d = np.array([np.sin(phi) * np.cos(th), np.sin(phi) * np.sin(th), np.cos(phi)])
            corner = np.exp(-((abs(d[0]) - 0.68) / 0.30) ** 2) \
                * np.clip((d[2] - 0.25) / 0.5, 0, 1)
            p = cap_point(d, lift=0.008 + 0.012 * corner)  # night23: extra lift only at top corners, kills scalp specks without crown volume
            zmin = hairline_z(d)
            if p[2] > zmin:
                grid[(j, i)] = len(V); V.append(p)
            elif p[2] > zmin - 0.014:  # snap edge ring to hairline
                q = p.copy(); q[2] = zmin
                grid[(j, i)] = len(V); V.append(q)
    for (j, i), a in list(grid.items()):
        quad = [grid.get((j, i)), grid.get((j, (i + 1) % 96)),
                grid.get((j + 1, (i + 1) % 96)), grid.get((j + 1, i))]
        if all(q is not None for q in quad): F.append(quad)
    return np.array(V), F

PONY_CTRL = np.array([[0, 0.055, 0.090], [0, 0.075, 0.045],
                      [0, 0.085, -0.01], [0, 0.082, -0.06],
                      [0, 0.078, -0.10]])
PONY_RAD = np.array([0.029, 0.033, 0.028, 0.020, 0.011])

def pony_centre(t):
    tt = [0, .25, .5, .75, 1]
    return np.array([0, np.interp(t, tt, PONY_CTRL[:, 1]),
                     np.interp(t, tt, PONY_CTRL[:, 2])]), \
        float(np.interp(t, tt, PONY_RAD))

def hair_strands(xf, sc, n=1100, seed=20261229):
    """Strand-bundle assembly, hairline ring only (night 22):
    900 fine tapered tubes all rooted at the hairline; the
    crown is the dark strand-textured cap base alone, so no
    full-head strand volume stacks into a beanie.  Was 1200
    with ~55% crown/side roots,
    all sweeping back toward the gather with per-strand radius,
    lift and length jitter so the silhouette breaks up instead
    of the cap shell's smooth beanie outline.  The cap shell
    (shrunk, darkened) is only a gap under-layer now.
    4 shade groups hair_s1..s4 (validator and renderer treat
    hair* as assembly, not skin)."""
    rng = np.random.default_rng(seed)
    # hairline phi per azimuth (scan cap surface vs hairline_z)
    ths = np.linspace(-np.pi, np.pi, 721); phi_h = np.full(721, np.pi)
    for k, th in enumerate(ths):
        for phi in np.linspace(0.05, np.pi, 400):
            d = np.array([np.sin(phi) * np.cos(th),
                          np.sin(phi) * np.sin(th), np.cos(phi)])
            if cap_point(d)[2] <= hairline_z(d):
                phi_h[k] = phi; break
    G = np.array([0, 0.058, 0.088])           # gather, base frame
    dg = (G - CAP_C) / CAP_R; dg /= np.linalg.norm(dg)
    shades = [(0.165, 0.118, 0.082), (0.185, 0.134, 0.094),
              (0.205, 0.150, 0.106), (0.228, 0.168, 0.120)]  # night23: deep brown, was near-black helmet
    buckets = [([], []) for _ in shades]
    for _ in range(n):
        # bias roots to front/sides (visible hairline); uniform
        # azimuth left a smooth cap band above the forehead
        if rng.random() < 0.55:
            th = -np.pi / 2 + rng.normal(0, 0.85)
            th = (th + np.pi) % (2 * np.pi) - np.pi
        else:
            th = rng.uniform(-np.pi, np.pi)
        ph = float(np.interp(th, ths, phi_h))
        ring = True  # night22: hairline ring only
        if ring:   # rooted at the hairline edge
            # tips irregular along the curve: smooth per-azimuth
            # wave (clusters of longer/shorter tips) + per-strand
            # jitter, so the edge reads as hair, not a cut rim
            wave = 0.020 * np.sin(7 * th + 1.7) \
                + 0.013 * np.sin(13 * th + 0.4) \
                + 0.008 * np.sin(23 * th + 2.9)
            # tips never hang past the edge (clip max 0.0,
            # mean -0.020 rad): any tip past the hairline over
            # the forehead reads as fringe; roots start just
            # behind the edge and sweep back
            phi0 = ph + float(np.clip(
                wave * 0.6 + rng.normal(-0.006, 0.016), -0.060, 0.016))  # night23: wispy irregular tips just past edge, no straight cut
        else:                     # crown/side interior roots
            phi0 = ph * rng.uniform(0.12, 0.92)
        d0 = np.array([np.sin(phi0) * np.cos(th),
                       np.sin(phi0) * np.sin(th), np.cos(phi0)])
        ang = float(np.arccos(np.clip(d0 @ dg, -1, 1)))
        k1 = int(np.clip(round(ang / 0.15), 4, 10))
        # night 19: lift near zero at the crown (was up to
        # 3.8mm, which stacked on the cap into a pompadour);
        # strands hug the cap, outline broken by radius/length
        # jitter instead of lift
        lift = rng.uniform(0.0001, 0.0012)
        wig, wamp = rng.uniform(0, 2 * np.pi), rng.uniform(0.001, 0.005)
        # side part, lying flat: front/top strands drift
        # diagonally toward +x (part on -x) instead of all
        # slicking straight back; roots stay behind the
        # hairline (clip above) so no fringe drape.  Back/side
        # roots run straight to the gather.
        # night23: all swept back, expose forehead (was 0.42
        # side-part diagonal drift)
        sweep = 0.10 * float(np.clip((0.25 - d0[1]) / 0.9, 0, 1)) \
            * float(np.clip(d0[2] / 0.55, 0, 1))
        perp = np.cross(d0, dg)
        perp = perp / np.linalg.norm(perp) if np.linalg.norm(perp) > 0.05 \
            else np.array([1.0, 0, 0])
        r0 = rng.uniform(0.0006, 0.0013)  # irregular bundle radius
        pts, radii = [], []
        t_max = rng.uniform(0.30, 0.50) if ring else rng.uniform(0.55, 1.0)
        for j in range(k1 + 1):
            t = t_max * j / k1
            if ang < 1e-6:
                d = d0.copy()
            else:
                d = (np.sin((1 - t) * ang) * d0
                     + np.sin(t * ang) * dg) / np.sin(ang)
            d = d + perp * (wamp * np.sin(wig + t * 6) * np.sin(np.pi * t))
            d /= np.linalg.norm(d)
            # diagonal side-part drift: rotate azimuth about z,
            # in by t=0.35, held, unwound into the gather
            az = sweep * np.sin(np.pi * min(t * 1.12, 1.0)) ** 0.8
            ca, sa = np.cos(az), np.sin(az)
            d = np.array([ca * d[0] - sa * d[1],
                          sa * d[0] + ca * d[1], d[2]])
            pts.append(cap_point(d, lift * (0.35 + 0.65 * t) * (1 + 0.5 * np.sin(wig + t * 9))))
            radii.append(r0 * min(1.0, 0.65 + 0.20 * j) * (1 - 0.55 * (j / k1) ** 2))
        V, F = tube([xf(p) for p in pts], [r * sc for r in radii],
                    seg=5, squash_y=0.75)
        si = int(rng.choice(4, p=[0.30, 0.35, 0.25, 0.10]))
        if d0[0] < -0.25 and d0[2] > 0.45:
            si = 0  # part zone (-x crown): darkest, reads as the parting line
        bv, bf = buckets[si]; off = len(bv)
        bv.extend(V); bf.extend([[i + off for i in f] for f in F])
    return [(f"hair_s{k + 1}", np.array(bv), bf, shades[k])
            for k, (bv, bf) in enumerate(buckets) if bv]

def lid_shell(c, r):
    """Eyelid shell wrapping eyeball: ellipsoid (1.08,1.04,1.10)r
    centred on the eyeball so its front surface sits 0.04r in
    front of the cornea everywhere (previous 0.62 squash put the
    lid 1.5mm BEHIND the ball, which covered it).  Almond
    aperture: upper margin +0.36r at centre (covers top ~1/5 of
    the iris disc diameter 1.2r, awake not sleepy), lower
    margin -0.45r; fissure height 0.81r = 0.070W (76: 0.067W), width
    2.16r = 0.186W (76: 0.181W), corners taper to points."""
    V, F, grid = [], [], {}
    seg, rings = 48, 32
    for j in range(rings + 1):
        phi = np.pi * j / rings            # from front pole (-y)
        for i in range(seg):
            th = 2 * np.pi * i / seg
            d = np.array([np.sin(phi) * np.cos(th), -np.cos(phi),
                          np.sin(phi) * np.sin(th)])
            loc = r * d * np.array([1.08, 1.04, 1.10])
            t = min(1.0, abs(loc[0]) / (1.02 * r))
            taper = max(0.0, 1 - t * t) ** 0.35
            if d[1] < 0.30 and (loc[2] > 0.30 * r * taper
                                or loc[2] < -0.45 * r * taper):
                grid[(j, i)] = len(V); V.append(c + loc)
    for (j, i), a in list(grid.items()):
        quad = [grid.get((j, i)), grid.get((j, (i + 1) % seg)),
                grid.get((j + 1, (i + 1) % seg)), grid.get((j + 1, i))]
        if all(q is not None for q in quad): F.append(quad)
    return np.array(V), F

def measure_face(out, W=0.1504):
    """Measured-76 nose/mouth items from mesh (W units)."""
    def front(x0, x1, z0, z1):
        m = (np.abs(out[:, 0]) >= x0) & (np.abs(out[:, 0]) <= x1) & \
            (out[:, 2] >= z0) & (out[:, 2] <= z1)
        return float(out[m, 1].min()) if m.sum() > 2 else None
    tipm = (np.abs(out[:, 0]) < 0.01) & (out[:, 2] > -0.06) & (out[:, 2] < 0.01)
    ti = np.argmin(out[tipm, 1]); tip = out[tipm][ti]
    tz, ty = float(tip[2]), float(tip[1])
    sub_y = front(0, 0.006, tz - 0.012, tz - 0.006)
    bridge_y = front(0, 0.006, tz + 0.024, tz + 0.030)
    lip_y = front(0, 0.006, tz - 0.034, tz - 0.026)
    def ang(a, b, c):
        u, w = np.array(a) - b, np.array(c) - b
        return float(np.degrees(np.arccos(np.clip(
            u @ w / np.linalg.norm(u) / np.linalg.norm(w), -1, 1))))
    m = (out[:, 1] < ty + 0.022) & (np.abs(out[:, 2] - tz) < 0.016)
    width = float(out[m, 0].max() - out[m, 0].min()) / W if m.sum() > 4 else 0
    nost = front(0.004, 0.010, tz - 0.010, tz - 0.004)
    ala = front(0.012, 0.018, tz - 0.008, tz - 0.002)
    return dict(
        protrusion=(sub_y - ty) / W if sub_y else 0,
        tip_angle=ang((bridge_y, tz + 0.027), (ty, tz), (sub_y, tz - 0.009))
        if bridge_y and sub_y else 180,
        nasolabial=ang((ty, tz), (sub_y, tz - 0.009), (lip_y, tz - 0.030))
        if sub_y and lip_y else 180,
        width=width,
        nostril_dep=(nost - ala) / W if nost and ala else -0.03,
        lip_recess=_lip_recess(out, tz, W),
        lip_upper=_lip_heights(out, tz, W)[0],
        lip_lower=_lip_heights(out, tz, W)[1])

def _lip_recess(out, tz, W):
    def prof(z0, z1, fn):
        m = (np.abs(out[:, 0]) < 0.005) & (out[:, 1] < -0.095) & (out[:, 1] > -0.12) & (out[:, 2] > tz + z0) & (out[:, 2] < tz + z1)
        return fn(out[m, 1]) if m.sum() > 2 else None
    up = prof(-0.032, -0.020, np.min); seam = prof(-0.042, -0.034, np.max)
    lo = prof(-0.052, -0.040, np.min)
    if None in (up, seam, lo): return -0.03
    return float(seam - max(up, lo)) / W

def _lip_heights(out, tz, W):
    # midline front profile in 2mm bins rel. nose tip
    zs = np.arange(-0.060, -0.010, 0.002); ys = []
    for z in zs:
        m = (np.abs(out[:, 0]) < 0.004) & (out[:, 1] < -0.09) & \
            (np.abs(out[:, 2] - (tz + z)) < 0.0015)
        ys.append(out[m, 1].min() if m.sum() > 1 else np.nan)
    ys = np.array(ys); ok = ~np.isnan(ys); ys = np.where(ok, ys, -0.12)
    if ok.sum() < 10: return 0.13, 0.03
    seam_i = 10 + int(np.argmax(ys[10:17]))       # recess below nose
    up_i = int(np.nanargmin(ys[max(0, seam_i - 8):seam_i])) + max(0, seam_i - 8)
    lo_i = seam_i + 1 + int(np.nanargmin(ys[seam_i + 1:seam_i + 9]))
    return (2 * (zs[up_i] - zs[seam_i]) / W, 2 * (zs[seam_i] - zs[lo_i]) / W)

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
    setp("mouth-scale-vert", -0.2)   # lip heights vs 76
    setp("mouth-upperlip-height", -0.5)
    setp("eyebrows-trans", 0.6)   # brow ridge forward: socket depth
    setp("forehead-trans", 0.1)
    setp("cheek-bones", -0.65); setp("cheek-volume", -0.25)  # bizyg 0.44W->76 0.428 half
    setp("chin-width", -0.35); setp("chin-triangle", 0.0)  # rounder chin tip (was pointed: 0.079W wide within 10mm)
    setp("chin-prominent", -0.30); setp("chin-height", -0.475); setp("forehead-temple", -0.2)  # was +0.15 lengthening lower third; night 21 -0.475 chin 0.785->0.783W 0 warn (-0.50 lip peaks not found, -0.55 opens upper lip)
    setp("head-oval", 0.38); setp("neck-scale-horiz", -0.35)  # neck slimmer
    setp("head-scale-vert", 0.10); setp("head-scale-horiz", -0.30)  # H/W vs 76 1.358
    setp("head-round", 0.05); setp("head-fat", -0.20)  # jaw soften: round/fat widened jaw band
    setp("chin-bones", -0.75)  # narrower jaw
    setp("chin-jaw-drop", -0.55); setp("forehead-scale-vert", -0.35)  # night 20 crown press: skin top 0.833->0.803W above pupil (-0.55 broke lip_lower)
    setp("mouth-upperlip-volume", 0.55); setp("mouth-lowerlip-volume", 0.35)  # fuller lips, heights stay 76
    setp("mouth-upperlip-volume", 0.55); setp("mouth-lowerlip-volume", 0.35)
    # baseline nose weights frozen (fit path unstable: any
    # refit breaks lip/nostril estimators); only flaring
    # 0.25 -> 0.125 narrows the alae vs baseline width 0.196W
    for _n, _w in dict(nose_base=0.25, nose_compression_uncompress=0.0625,
                       nose_curve=-0.0625, nose_flaring=0.125, nose_greek=0.1875,
                       nose_hump=-0.0625, nose_nostrils_width=-0.25,
                       nose_point=-0.125, nose_scale_depth=-0.0625,
                       nose_scale_horiz=-0.375, nose_scale_vert=0.1,
                       nose_septumangle=0.25, nose_trans=0.125,
                       nose_volume=0.125).items():
        setp(_n.replace("_", "-"), _w)  # alae/volume narrower (width already 0.196W vs 76 0.197, visual width is flare)
    setp("mouth-lowerlip-height", -0.30)  # lower lip height 76 0.067W, DIFF had +0.375  # fuller lips, heights stay 76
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
           "head-invertedtriangular", "cheek-", "chin-width",
           "chin-triangle", "chin-prominent", "chin-height", "neck-", "forehead-temple",
           "head-scale-vert", "head-scale-horiz", "head-fat",
           "chin-jaw-drop", "forehead-scale-vert", "chin-bones",
           "nose-")  # all nose params frozen at baseline, flaring narrowed
    face = [i for i, n in enumerate(pname) if (n.split("-")[0] in
            ("nose", "chin", "head", "cheek", "l", "r")
            or "young" in n) and not n.startswith(ban) and not n.endswith("-young")]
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
    # 2b) nose/mouth parameter fit vs measured-76 item by item
    # (DIFF = parameter tuning only, no clay sculpting)
    TGT = dict(protrusion=MEAS["side_nose_protrusion"]["rel"],
               tip_angle=105.714, nasolabial=121.961,
               width=MEAS["front_nose_width_alare"]["rel"], nostril_dep=0.01)
    def nose_loss(p):
        mf = measure_face(build(p))
        e = ((mf["protrusion"] - TGT["protrusion"]) / 0.02) ** 2 \
            + ((mf["width"] - TGT["width"]) / 0.03) ** 2 \
            + ((mf["tip_angle"] - TGT["tip_angle"]) / 15) ** 2 \
            + ((mf["nasolabial"] - TGT["nasolabial"]) / 15) ** 2 \
            + (max(0.0, TGT["nostril_dep"] - mf["nostril_dep"]) / 0.01) ** 2 \
            + (max(0.0, 0.012 - mf["lip_recess"]) / 0.008) ** 2 \

        return e + 2.0 * (1 - iou(build(p))), mf
    nl, mf = nose_loss(p); print("nose before", {k: round(v, 3) for k, v in mf.items()}, round(nl, 3))
    nose_i = [i for i, n in enumerate(pname)
              if n.split("-")[0] in ("mouth",)  # nose frozen
              and n not in ("mouth-scale-vert", "mouth-upperlip-height",
                          "mouth-upperlip-volume", "mouth-lowerlip-volume",
                          "nose-flaring", "nose-volume", "nose-scale-horiz",
                          "nose-nostrils-width")]  # frozen narrower (fit compensated width back)
    for step in (0.25, 0.125, 0.0625):
        for i in nose_i:
            for sgn in (step, -step):
                q = p.copy(); q[i] = np.clip(q[i] + sgn, -1, 1)
                if q[i] == p[i]: continue
                l, _ = nose_loss(q)
                if l < nl - 1e-4: p, nl = q, l
        print(f"nose step {step} loss {nl:.3f}",
              {k: round(v, 3) for k, v in measure_face(build(p)).items()})
    skin = build(p)
    print(f"FINAL train IoU {iou(skin):.4f} holdout {iou(skin, True):.4f}")
    # 3) install eyes (+iris), brows, hair ponytail; material groups
    # drop MPFB helper geometry (orig idx >= 13380: eye/teeth helpers)
    keep = np.array(idx) < 13380
    remap = -np.ones(len(skin), int); remap[keep] = np.arange(keep.sum())
    skinF = [[int(remap[i]) for i in f] for f in F if all(keep[i] for i in f)
             and not (skin[list(f), 2].mean() < -0.095
                      and abs(skin[list(f), 0].mean()) > 0.03)
             and not (skin[list(f), 2].mean() < -0.075
                      and skin[list(f), 1].mean() > 0.0)]  # neck cut spikes
    parts = [("skin", skin[keep], skinF, CFG["skin"])]
    W = 0.1504
    sc, ty, tz = float(p[P]), float(p[P + 1]), float(p[P + 2])
    def xf(v):  # base frame -> fitted frame
        v = np.asarray(v, float) * sc; v[1] += ty; v[2] += tz; return v
    for side in (1, -1):
        # eyeball forward + up for gaze; lid shell wraps it
        c = xf([side * MEAS["front_ipd"]["rel"] * W / 2, -0.1185, 0.044])  # recessed 4mm total vs diffuse bulge
        ev, ef = sphere(c, 0.0125 * sc)
        parts.append(("eye_white", ev, ef, (0.96, 0.95, 0.93)))
        lv, lf = lid_shell(c, 0.0125 * sc)
        parts.append(("lid", lv, lf, CFG["lid"]))
        _r = 0.0125 * sc
        _lpts = []
        for _t in np.linspace(-0.95, 0.95, 9):
            _tap = max(0.0, 1 - _t * _t) ** 0.35
            _lx, _lz = _t * 1.02 * _r, 0.30 * _r * _tap
            _ly = -1.04 * _r * np.sqrt(max(0.05, 1 - (_lx / (1.08 * _r)) ** 2
                                           - (_lz / (1.10 * _r)) ** 2))
            _lpts.append(c + np.array([_lx, _ly - 0.0006, _lz]))
        _lv, _lf = tube(_lpts, [0.0011 * sc] * 9, seg=8)
        parts.append(("brow", _lv, _lf, CFG["brow"]))  # lash line
        bz = 0.044 + MEAS["front_brow_height_to_pupil_R"]["rel"] * W
        bpts = [xf([side * (0.062 + t * MEAS["front_brow_length_R"]["rel"]) * W,
                    -0.154 + 0.016 * t * t,
                    bz + 0.052 * W * np.sin(np.pi * t) - 0.030 * W * t])
                for t in (0, 0.25, 0.5, 0.75, 1.0)]
        bv, bf = tube(bpts, [r * sc for r in (0.0008, 0.0012, 0.0013, 0.0010, 0.0005)], seg=10, squash_y=0.45)  # night22 ~25% thinner
        parts.append(("brow", bv, bf, CFG["brow"]))
    # neck skin rings + round-shoulder collar/clothing assembly:
    # crew-neck rim scooped at the front, shoulder dome curving
    # out and down, bottom edge arcing up at centre (was a flat
    # trapezoid slab with a pointed V bottom)
    _rings = ((-0.065, 0.036, 0.030), (-0.095, 0.040, 0.033),
              (-0.108, 0.048, 0.037))
    _collar = ((-0.100, 0.046, 0.036), (-0.116, 0.064, 0.042),
               (-0.131, 0.084, 0.047), (-0.145, 0.100, 0.051),
               (-0.157, 0.108, 0.053), (-0.166, 0.105, 0.052))
    for _part, _col, _rr in (("neck", CFG["lid"], _rings),
                             ("collar", (0.16, 0.22, 0.28), _collar)):
        _nv, _nf = [], []
        for _j, (_z, _rx, _ry) in enumerate(_rr):
            for _i in range(40):
                _th = 2 * np.pi * _i / 40
                _zz = _z
                if _part == "collar" and _j == 0:
                    _zz += 0.008 * np.sin(_th)   # front scoop (sin<0)
                if _part == "collar" and _j == len(_rr) - 1:
                    _zz -= 0.020 * abs(np.cos(_th)) ** 1.5
                _nv.append(xf([_rx * np.cos(_th),
                               -0.075 + _ry * np.sin(_th), _zz]))
        for _j in range(len(_rr) - 1):
            for _i in range(40):
                _nf.append([_j * 40 + _i, _j * 40 + (_i + 1) % 40,
                            (_j + 1) * 40 + (_i + 1) % 40, (_j + 1) * 40 + _i])
        parts.append((_part, np.array(_nv), _nf, _col))
    # side hair panels over the upper half of the ears (cap
    # ellipsoid leaves the ear front outside): thin shell patch
    # x ~+-0.090 base, ear x max 0.087, bottom at ear mid height
    for _side in (1, -1):
        _pv, _pf = [], []
        for _j in range(9):
            for _i, _y in enumerate(np.linspace(-0.098, 0.006, 13)):
                # curved top edge: high over the temple at front,
                # descending toward the ear (was a rectangle edge);
                # bottom edge likewise rises at front so the panel
                # tapers into the temple instead of a dark block
                _ztop = 0.080 - 0.048 * ((_y + 0.098) / 0.104) ** 2
                _zbot = 0.028 + 0.034 * max(0.0, (-0.045 - _y) / 0.053) ** 2
                _z = _ztop + (_zbot - _ztop) * _j / 8
                # hug the head ellipsoid: x falls toward front/
                # top (steep fall + floor clamp made a flat sheet
                # reading as a white rectangle from the side);
                # night 21: pulled to the temple (0.0880 -> 0.0862)
                # and bottom raised so more of the ear shows
                _x = 0.0862 - 0.055 * ((_y + 0.049) / 0.070) ** 2 \
                    - 0.030 * ((_z - 0.038) / 0.060) ** 2
                _pv.append(xf([_side * max(_x, 0.052), _y, _z]))
        for _j in range(8):
            for _i in range(12):
                _pf.append([_j * 13 + _i, _j * 13 + _i + 1,
                            (_j + 1) * 13 + _i + 1, (_j + 1) * 13 + _i])
        parts.append(("hair", np.array(_pv), _pf, (0.155, 0.110, 0.076)))
    # cap shell (strand texture in renderer) + hairline strand
    # ring breaking the smooth edge; ponytail core near-full
    # radius, textured like the cap
    hv, hf = hair_cap(); hv = np.array([xf(v) for v in hv])
    parts.append(("hair", hv, hf, (0.155, 0.110, 0.076)))  # night22: dark strand base
    _tt = np.linspace(0, 1, 17)
    pts = [pony_centre(t)[0] for t in _tt]
    _rad = [pony_centre(t)[1] * 0.95 for t in _tt]
    tv, tf = tube([xf(q) for q in pts], [r * sc for r in _rad], seg=20)
    parts.append(("hair", tv, tf, (0.175, 0.126, 0.088)))
    parts.extend(hair_strands(xf, sc))
    # no fringe / no side locks / no shoulder strand (read as a
    # straight slab from the front); ponytail hangs at the back
    # only, visible side/back.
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
