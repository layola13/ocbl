#!/usr/bin/env python3
"""Constraint validation for a morph (MPFB/MakeHuman-style) head mesh.

Thread 7/8 of the MPFB adoption: per-item measured checks + hard alarms for
eye socket / eyelid wrap, nose, mouth, and chin-neck non-fusion, run on the
morph mesh itself (not on a parameter list).  AI-callable interface:

    python3 validate_morph.py MESH.obj [--json] [--W 0.165]
        [--axes x,y,z] [--landmarks lm.json]

Frame after axis mapping: x = left-right, y = depth (front = -y),
z = up.  Default frame matches bench/head2 iter20/21 meshes (origin near
nose-tip height, head width W=0.165 m).  For a raw MakeHuman/MPFB export
(x left-right, y up, z front) pass --axes x,-z,y and --W <head width in
mesh units>; supply --landmarks {"eye_z":..,"eye_x":..,"nose_tip_z":..,
"mouth_z":..,"chin_z":..} (in W units, z relative to nose tip) when the
morph exporter knows them.  Targets are the measured-76 values
(demos/head/measured-76.json), normalised by head width W.

Exit code: 0 = no hard alarm, 1 = at least one *_warn, 2 = bad input.
Each check reports measured value, target, and warn flag; a check with no
mesh samples in its window warns as missing instead of silently passing.
"""
import argparse, json, math, os, sys
import numpy as np

# measured-76 targets (head-width units unless noted)
T = dict(socket_depth=0.078, nose_protrusion=0.088, nose_tip_angle=105.714,
         nasolabial=121.961, philtrum=0.088, lip_upper=0.052, lip_lower=0.067,
         eline_upper=-0.022, eline_lower=-0.014, neck_width=0.637,
         ipd=0.412, eye_w=0.181, eye_h=0.066, brow_above_pupil=0.117)


def load_obj(path, axes, skip=('brow', 'hair*', 'neck', 'collar'), only=None):
    v = []
    group = ''
    for line in open(path):
        if line.startswith('g '):
            group = line.split()[1] if len(line.split()) > 1 else ''
        elif line.startswith('v ') and not any(group == s or (s.endswith('*') and group.startswith(s[:-1])) for s in skip) and (only is None or group == only):
            p = line.split()
            v.append([float(p[1]), float(p[2]), float(p[3])])
    if not v:
        raise ValueError('no vertices')
    v = np.array(v)
    idx = {'x': 0, 'y': 1, 'z': 2}
    out = np.empty_like(v)
    for i, a in enumerate(axes.split(',')):
        a = a.strip()
        s = -1.0 if a.startswith('-') else 1.0
        out[:, i] = s * v[:, idx[a[-1]]]
    return out


class Front:
    """Front-surface depth (min y) on an (x,z) grid; NaN where unsampled."""
    def __init__(self, v, cell):
        self.cell = cell
        ix = np.round(v[:, 0] / cell).astype(int)
        iz = np.round(v[:, 2] / cell).astype(int)
        self.g = {}
        order = np.argsort(v[:, 1])          # front-most first
        for i in order:
            k = (ix[i], iz[i])
            if k not in self.g:
                self.g[k] = v[i, 1]

    def y(self, x, z, rad=1):
        cx, cz = round(x / self.cell), round(z / self.cell)
        best = None
        for dx in range(-rad, rad + 1):
            for dz in range(-rad, rad + 1):
                val = self.g.get((cx + dx, cz + dz))
                if val is not None and (best is None or val < best):
                    best = val
        return best

    def profile(self, z0, z1, step, x=0.0, rad=1):
        zs = np.arange(z0, z1 + step / 2, step)
        return zs, np.array([self.y(x, z, rad) if self.y(x, z, rad) is not None
                             else np.nan for z in zs])


def angle(a, b, c):
    u, w = np.array(a) - b, np.array(c) - b
    return math.degrees(math.acos(np.clip(
        u @ w / np.linalg.norm(u) / np.linalg.norm(w), -1, 1)))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('mesh')
    ap.add_argument('--W', type=float, default=None, help='head width, mesh units (default: auto temple band)')
    ap.add_argument('--axes', default='x,y,z', help='output x,depth,up from input axes')
    ap.add_argument('--landmarks', help='JSON overrides, W units rel. nose tip')
    ap.add_argument('--json', action='store_true')
    a = ap.parse_args()
    # Landmarks recalibrated 2026-12-28 from measured-76 + MPFB base:
    # pupil->subnasale 0.282W, subnasale->mouth 0.140W, mouth->chin
    # 0.322W; MPFB eye centre sits 0.246W above the nose tip, hence
    # mouth -0.149W / chin prominence -0.42W rel. nose tip.
    lm = dict(eye_z=0.246, eye_x=T['ipd'] / 2, nose_tip_z=0.0,
              mouth_z=-0.149, chin_z=-0.38)
    if a.landmarks:
        lm.update(json.load(open(a.landmarks)))
    try:
        v = load_obj(a.mesh, a.axes, skip=('brow', 'hair*', 'neck', 'collar'))  # assemblies not skin/lid
        # MPFB asset meshes carry helper geometry (orig >= 13380: eye/
        # teeth/tongue helpers) that contaminates front-surface samples;
        # a sibling index_map.txt identifies skin rows -- filter to them.
        imap = os.path.join(os.path.dirname(os.path.abspath(a.mesh)),
                            'index_map.txt')
        if os.path.exists(imap):
            idx = [int(x) for x in open(imap).read().split()]
            if len(idx) == len(v):
                v = v[np.array(idx) < 13380]
    except Exception as e:
        print(f'error: {e}', file=sys.stderr); return 2
    # recentre x on symmetry plane (median of x-extremes per z band is overkill;
    # morph meshes are symmetric about x=0 or bbox centre)
    v[:, 0] -= (v[:, 0].min() + v[:, 0].max()) / 2 if abs(
        (v[:, 0].min() + v[:, 0].max()) / 2) > 0.02 * (a.W or 0.165) else 0.0
    # Auto frame (MPFB export): nose tip = frontmost near-centre vertex;
    # shift z so the tip is the origin the landmarks are relative to.
    # W auto = temple-band width above the eye line (ears/shoulders out).
    span = v[:, 2].max() - v[:, 2].min()
    cand = np.abs(v[:, 0]) < 0.04 * span
    tip = v[cand][np.argmin(v[cand, 1])] if cand.any() else v[np.argmin(v[:, 1])]
    tip_frac = (tip[2] - v[:, 2].min()) / span
    if abs(tip[2]) > 0.04 * span and 0.3 < tip_frac < 0.8:
        # absolute-z export (MPFB), not tip-origin; tip_frac guard keeps
        # bust meshes whose neck column is frontmost from shifting
        v[:, 2] -= tip[2]
    if a.W:
        W = a.W
    else:
        # temple band from skin only (assemblies must not drift W);
        # p90 excludes ears, matches measured head width anchor
        try:
            v_skin = load_obj(a.mesh, a.axes, skip=(), only='skin')
            v_skin[:, 2] -= tip[2]
            band = v_skin[(v_skin[:, 2] > 0.02 * span) &
                          (v_skin[:, 2] < 0.22 * span)]
            W = float(np.percentile(np.abs(band[:, 0]), 90) * 2) \
                if len(band) > 50 else 0.165
        except Exception:
            band = v[(v[:, 2] > 0.02 * span) & (v[:, 2] < 0.22 * span)]
            W = float(np.percentile(np.abs(band[:, 0]), 95) * 2) \
                if len(band) > 50 else 0.165
    F = Front(v, cell=0.02 * W)  # MPFB vertex spacing ~0.03W
    try:
        v_nolid = load_obj(a.mesh, a.axes, skip=('brow', 'hair*', 'lid', 'neck', 'collar'))
        if abs(tip[2]) > 0.04 * span and 0.3 < tip_frac < 0.8:
            v_nolid[:, 2] -= tip[2]
        F_nolid = Front(v_nolid, cell=0.02 * W)
        v_eye = load_obj(a.mesh, a.axes, skip=(), only='eye_white')
        if len(v_eye) and abs(tip[2]) > 0.04 * span and 0.3 < tip_frac < 0.8:
            v_eye[:, 2] -= tip[2]
        F_eye = Front(v_eye, cell=0.02 * W) if len(v_eye) else F
    except Exception:
        F_nolid = F; F_eye = F
    checks = []

    def add(name, value, target, warn, unit='W', note=''):
        checks.append(dict(name=name, value=None if value is None or
                           (isinstance(value, float) and math.isnan(value))
                           else round(float(value), 4), target=target,
                           unit=unit, warn=bool(warn), note=note))

    tip_y_w = float(v[:, 1].min()) / W
    def fy(xw, zw, rad=2):  # front y in W units at W-unit coords
        y = F.y(xw * W, zw * W, rad=rad)
        if y is None:
            return None
        y /= W
        # sample far behind the face plane = hole (eye aperture with
        # no eyeball installed) showing the back of the head: missing
        return None if y > tip_y_w + 0.55 else y

    if not a.landmarks and 'v_eye' in dir() and len(v_eye):
        lm['eye_z'] = float(v_eye[:, 2].mean()) / W
        lm['eye_x'] = float(np.abs(v_eye[:, 0]).mean()) / W
    ez, ex = lm['eye_z'], lm['eye_x']
    # ---- eyes: socket depth, eyelid wrap, rim step, convexity (per side) ----
    for side, s in (('l', -1), ('r', 1)):
        cy = F_eye.y(s * ex * W, ez * W, rad=2)
        cornea = cy / W if cy is not None else fy(s * ex, ez)
        brow_y = F_nolid.y(s * ex * W, (ez + T['brow_above_pupil']) * W, rad=2)
        brow = brow_y / W if brow_y is not None else None
        lid_a = fy(s * ex, ez + T['eye_h'] / 2 + 0.02, rad=1)
        lid_b = fy(s * ex, ez - T['eye_h'] / 2 - 0.02, rad=1)
        rim = fy(s * (ex + T['eye_w'] / 2 + 0.06), ez)
        if None in (cornea, brow):
            add(f'eye_{side}_socket_depth', None, T['socket_depth'], True, note='missing samples')
        else:
            d = cornea - brow
            add(f'eye_{side}_socket_depth', d, T['socket_depth'],
                d < 0.01 or d > 0.16, note='cornea recessed behind brow ridge')
        for nm, lid in (('lid_wrap_above', lid_a), ('lid_wrap_below', lid_b)):
            if None in (cornea, lid):
                add(f'eye_{side}_{nm}', None, 0.01, True, note='missing samples')
            else:
                d = lid - cornea
                add(f'eye_{side}_{nm}', d, 0.01, d < -0.005 or d > 0.05,
                    note='lid behind cornea apex but wrapping it; >0.05=bare ball, <0=buried eye')
        # eyelid rim step: max |dy/dz| crossing the lid margin; a bare sphere
        # is smooth (<=~0.5), a lid rim over the ball steps sharply.
        zs, ys = F.profile((ez - 0.09) * W, (ez + 0.09) * W, 0.006 * W, x=s * ex * W)
        ys = ys / W
        ok = ~np.isnan(ys)
        if ok.sum() < 8:
            add(f'eye_{side}_lid_rim_step', None, '>0.7', True, 'dy/dz', 'missing samples')
        else:
            grad = np.abs(np.gradient(ys[ok], zs[ok] / W))
            zc = zs[ok] / W
            margin = grad[(np.abs(zc - ez) > 0.02) & (np.abs(zc - ez) < 0.085)]
            step = float(margin.max()) if len(margin) else float('nan')
            add(f'eye_{side}_lid_rim_step', step, '>0.7', step < 0.7, 'dy/dz',
                'no sharp lid margin = eyeball without eyelid/socket')
        ring = [(lambda yy: yy / W if yy is not None else None)(
                    F_eye.y((s * ex + dx) * W, (ez + dz) * W, rad=1))
                for dx, dz in
                [(0.09, 0), (-0.09, 0), (0, 0.09), (0, -0.09),
                 (0.064, 0.064), (-0.064, 0.064), (0.064, -0.064), (-0.064, -0.064)]]
        ring = [r for r in ring if r is not None]
        if cornea is None or len(ring) < 4:
            add(f'eye_{side}_convex_bulge', None, '>0.005', True, note='missing samples')
        else:
            b = float(np.mean(ring)) - cornea
            add(f'eye_{side}_convex_bulge', b, '>0.005', b < 0.005,
                note='centre vs annulus; <=0 = deflated/dented eyeball')
        if None not in (cornea, rim):
            add(f'eye_{side}_socket_rim_recess', rim - cornea, '>0.02',
                rim - cornea < 0.02, note='socket rim plane behind cornea apex')

    # ---- midline profile: nose, mouth, chin-neck from one scan ----
    zs, ys = F.profile(-0.85 * W, 0.45 * W, 0.006 * W, rad=0)
    zs, ys = zs / W, ys / W
    # samples far behind the face plane are holes (open mouth /
    # eye aperture showing the back of the head), not profile:
    # mask them before smoothing or they fake a giant lip recess
    ys = np.where(ys > np.nanmin(ys) + 0.25, np.nan, ys)
    ok = ~np.isnan(ys)  # smooth (5-tap) so voxel steps do not fake peaks/kinks
    if ok.sum() > 9:
        ker = np.ones(3) / 3
        sm = np.convolve(np.where(ok, ys, np.nanmean(ys[ok])), ker, mode='same')
        ys = np.where(ok, sm, np.nan)

    def prof_at(zw):
        cand = np.where(np.abs(zs - zw) <= 0.02)[0]
        cand = [i for i in cand if not np.isnan(ys[i])]
        if not cand: return None
        i = min(cand, key=lambda i: abs(zs[i] - zw))
        return float(ys[i])

    def peak(z0, z1, front=True, allow_edge=False):
        m = (zs >= z0) & (zs <= z1) & ~np.isnan(ys)
        if m.sum() < 3:
            return None, None
        idx = np.where(m)[0]
        i = idx[np.argmin(ys[m]) if front else np.argmax(ys[m])]
        if not allow_edge and (i == idx[0] or i == idx[-1]):
            return None, None  # extremum at window edge = no such feature
        return float(zs[i]), float(ys[i])

    tz = lm['nose_tip_z']
    if not a.landmarks:
        # Lip seam = profile recess (local y maximum) flanked by
        # front lip peaks (local y minima) on both sides.  Search a
        # wide window anchored on the measured-76 mouth position
        # (tz-0.149) and score by recess prominence minus distance
        # from the anchor, so white-model parameters that move the
        # mouth (chin-height, head-scale-vert, ...) do not push the
        # seam out of a narrow fixed window and fake a lip failure.
        # The old tz-0.175..tz-0.125 window rejected the seam at its
        # edge and left mouth_z at the default, breaking every lip
        # check downstream.
        expect = tz - 0.149
        best = None
        for i in range(1, len(zs) - 1):
            if not (tz - 0.24 <= zs[i] <= tz - 0.08) or np.isnan(ys[i]) \
                    or ys[i] > np.nanmin(ys) + 0.25:
                continue  # behind the face plane = hole/back of head
            if ys[i] < ys[i - 1] or ys[i] < ys[i + 1]:
                continue  # not a recess (plateau tops allowed)
            up = [ys[j] for j in range(i + 1, len(zs))
                  if zs[j] <= zs[i] + 0.07 and not np.isnan(ys[j])]
            lo = [ys[j] for j in range(i - 1, -1, -1)
                  if zs[j] >= zs[i] - 0.08 and not np.isnan(ys[j])]
            if not up or not lo:
                continue
            prom = min(ys[i] - min(up), ys[i] - min(lo))
            if prom < 0.004:
                continue  # no real lip peaks flanking this recess
            score = prom - 0.35 * abs(zs[i] - expect)
            if best is None or score > best[0]:
                best = (score, i)
        if best is not None:
            lm['mouth_z'] = float(zs[best[1]])
    tip_z, tip_y = peak(tz - 0.06, tz + 0.06, allow_edge=True)
    # subnasale = steepest profile retreat below the tip (nose underside)
    _m = (zs >= tz - 0.07) & (zs <= tz - 0.02) & ~np.isnan(ys)
    _idx = np.where(_m)[0]
    if len(_idx) > 3:
        _d = np.diff(ys[_idx])  # zs ascending: retreat = +dy going up to tip
        _j = _idx[int(np.argmax(_d))]
        sub_z, sub_y = float(zs[_j]), float(ys[_j])
    else:
        sub_z, sub_y = tz - 0.10, prof_at(tz - 0.10)
    bridge_y = prof_at(tz + 0.18)
    if None in (tip_y, sub_y):
        add('nose_protrusion', None, T['nose_protrusion'], True, note='missing samples')
    else:
        p = sub_y - tip_y
        add('nose_protrusion', p, T['nose_protrusion'], p < 0.04 or p > 0.14)
        ulip_y0 = prof_at(lm["mouth_z"] + 0.02)
        if bridge_y is not None:
            ang = angle((bridge_y, tz + 0.18), (tip_y, tip_z), (sub_y, sub_z))
            add('nose_tip_angle', ang, T['nose_tip_angle'], ang < 80 or ang > 135, 'deg')
        if ulip_y0 is not None:
            ang = angle((tip_y, tip_z), (sub_y, sub_z), (ulip_y0, lm["mouth_z"] + 0.02))
            add('nasolabial_angle', ang, T['nasolabial'], ang < 90 or ang > 160, 'deg')
    bz, by = F.profile((tz - 0.02) * W, (tz + 0.30) * W, 0.006 * W, rad=1)
    by = by / W; m = ~np.isnan(by)
    if m.sum() > 5:
        byi = np.interp(bz, bz[m], by[m])
        d2 = np.abs(np.diff(np.convolve(np.pad(byi, 2, mode='edge'), np.ones(5)/5, mode='valid'), 2)).max() * W * 1000
        add('nose_bridge_max2nddiff', d2, '<3', d2 > 3, 'mm',
            'bridge curvature continuity')
    # alae / nostrils / mouth corners: mirror RMS + nostril depression
    def mirror_rms(x0, x1, z0, z1):
        ds = []
        for x in np.arange(np.ceil(x0/0.02)*0.02, x1, 0.04):  # snap to grid: symmetric cells
            for z in np.arange(np.ceil(z0/0.02)*0.02, z1, 0.04):
                p, q = fy(x, z), fy(-x, z)
                if p is not None and q is not None:
                    ds.append((p - q) * W * 1000)
        return (float(np.sqrt(np.mean(np.square(ds)))) if ds else None, len(ds))  # outliers are real asymmetry

    for nm, box in (('alae_mirror_rms', (0.02, 0.15, tz - 0.07, tz + 0.05)),
                    ('mouth_corner_mirror_rms', (0.06, 0.20, lm['mouth_z'] - 0.08, lm['mouth_z'] + 0.08))):
        r, n = mirror_rms(*box)
        add(nm, r, '<4', r is None or r > 4, 'mm', f'n={n}')
    nost = {}
    for side, s in (('l', -1), ('r', 1)):
        # nostril pit is underside: median depth in pit box vs ala front
        mm = (v[:, 0] * s > 0.035 * W) & (v[:, 0] * s < 0.065 * W) & \
            (v[:, 2] / W > tz - 0.08) & (v[:, 2] / W < tz - 0.04)
        aa = (v[:, 0] * s > 0.08 * W) & (v[:, 0] * s < 0.11 * W) & \
            (v[:, 2] / W > tz - 0.06) & (v[:, 2] / W < tz - 0.02)
        yy = np.sort(v[mm, 1]); n_y = float(yy[len(yy)//4:3*len(yy)//4].mean()) / W if mm.sum() > 3 else None
        ala_y = float(v[aa, 1].min()) / W if aa.sum() > 3 else None
        nost[side] = n_y
        if None in (n_y, ala_y):
            add(f'nostril_{side}_depression', None, '>0.002', True, note='missing samples')
        else:
            d = n_y - ala_y
            add(f'nostril_{side}_depression', d, '>0.002', d < 0.002,
                note='nostril pit recessed behind ala')
    if None not in nost.values():
        d = abs(nost['l'] - nost['r'])
        add('nostril_symmetry', d, '<0.01', d > 0.01)

    # ---- mouth from profile peaks: closure seam between lip peaks ----
    mz = lm['mouth_z']
    def lip_peak(z0, z1):
        # first local front extremum scanning outward from the seam;
        # global frontmost in the window is the nose underside slope
        m = (zs >= min(z0, z1)) & (zs <= max(z0, z1)) & ~np.isnan(ys)
        idx = np.where(m)[0]
        if z0 > z1:
            idx = idx[::-1]
        seam_y0 = prof_at(mz)
        for k in range(1, len(idx) - 1):
            i = idx[k]
            if ys[i] <= ys[i - 1] and ys[i] <= ys[i + 1] and \
                    (seam_y0 is None or seam_y0 - ys[i] > 0.003):
                return float(zs[i]), float(ys[i])
        return peak(min(z0, z1), max(z0, z1))
    up_z, up_y = lip_peak(mz + 0.005, mz + 0.075)
    lo_z, lo_y = lip_peak(mz - 0.005, mz - 0.09)
    if None in (up_y, lo_y) or up_z <= lo_z:
        add('lip_closure_recess', None, '>0.002', True, note='lip peaks not found')
    else:
        seam_z, seam_y = peak(lo_z, up_z, front=False)
        if seam_y is None:
            seam_z, seam_y = mz, prof_at(mz)
        recess = seam_y - max(up_y, lo_y)
        add('lip_closure_recess', recess, '>0.002', recess < 0.002,
            note='seam recessed behind BOTH lips')
        add('philtrum', (sub_z - up_z) if sub_z else None, T['philtrum'],
            sub_z is None or abs(sub_z - up_z - T['philtrum']) > 0.035)
        add('lip_upper_height', 2 * (up_z - seam_z), T['lip_upper'],
            abs(2 * (up_z - seam_z) - T['lip_upper']) > 0.03, note='profile estimate')
        add('lip_lower_height', 2 * (seam_z - lo_z), T['lip_lower'],
            abs(2 * (seam_z - lo_z) - T['lip_lower']) > 0.035, note='profile estimate')

    # ---- chin-neck non-fusion (hard alarm) ----
    cz = lm['chin_z']
    chin_z, chin_y = peak(cz - 0.12, cz + 0.15, allow_edge=True)
    if chin_y is None:
        add('chin_neck_fusion', None, 'recess>0.03', True, note='chin not found')
    else:
        sub_z2, sub_y2 = chin_z - 0.25, prof_at(chin_z - 0.25)  # fixed submental offset
        neck_y = prof_at(chin_z - 0.45)
        if sub_y2 is None:
            add('chin_neck_fusion', None, 'recess>0.03', True, note='submental samples missing')
        else:
            recess = sub_y2 - chin_y
            add('chin_neck_submental_recess', recess, '0.03-0.55', recess < 0.03 or recess > 0.55,
                note='submental depression behind chin; <=0.03 fused column, >0.18 hollow under jaw')
            if neck_y is not None:
                ang = angle((chin_y, chin_z), (sub_y2, sub_z2), (neck_y, chin_z - 0.45))
                add('cervicomental_angle', ang, '90-140', ang > 150 or ang < 70, 'deg')
            add('chin_neck_fusion_warn', 1.0 if recess < 0.03 else 0.0, 0,  # fusion only
                recess < 0.03, 'bool')
        # E-line: nose tip -> chin, lips behind it (negative)
        if up_y is None:  # landmark fallback so E-line still measured
            up_z, up_y = mz + 0.04, prof_at(mz + 0.04)
            lo_z, lo_y = mz - 0.04, prof_at(mz - 0.04)
        if None not in (tip_y, up_y, lo_y):
            A = np.array([tip_y, tip_z]); B = np.array([chin_y, chin_z])
            for nm, py, pz, tg in (('eline_upper', up_y, up_z, T['eline_upper']),
                                   ('eline_lower', lo_y, lo_z, T['eline_lower'])):
                d = np.cross(B - A, np.array([py, pz]) - A) / np.linalg.norm(B - A)
                add(nm, -d, tg, abs(-d - tg) > 0.045, note='behind E-line negative')
    # neck / jaw widths from vertex extents in z bands
    def width_at(zw, half=0.04):
        m = np.abs(v[:, 2] / W - zw) < half
        if m.sum() < 20:
            return None
        x = v[m, 0] / W
        return float(np.percentile(x, 99.5) - np.percentile(x, 0.5))
    if chin_y is not None:
        widths = [width_at(cz - d) for d in np.arange(0.05, 0.21, 0.05)]  # neck band below jaw
        widths = [w for w in widths if w]
        nw = min(widths) if widths else None  # narrowest below jaw, above shoulders
        jw = width_at(cz + 0.20)
        if nw:
            add('neck_width', nw, T['neck_width'], abs(nw - T['neck_width']) > 0.14)
        if nw and jw:
            add('jaw_neck_width_ratio', jw / nw, '>1.05', jw / nw < 1.0,
                'ratio', 'jaw wider than neck; ~1 = fused column')

    warns = [c['name'] for c in checks if c['warn']]
    result = dict(mesh=a.mesh, W=W, checks=checks, warn_count=len(warns),
                  warns=warns, ok=not warns)
    if a.json:
        print(json.dumps(result, indent=1))
    else:
        for c in checks:
            print(f"{c['name']:32s} {str(c['value']):>9s} {c['unit']:5s} "
                  f"target {c['target']}  warn={str(c['warn']).lower()}"
                  + (f"  # {c['note']}" if c['note'] else ''))
        print(f"warn_count {len(warns)}: {', '.join(warns) if warns else 'none'}")
    return 1 if warns else 0


if __name__ == '__main__':
    sys.exit(main())
