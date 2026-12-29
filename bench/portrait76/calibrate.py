"""Image-scale landmarks in mm. Negative X = subject R. Front = -Y. Up = Z."""
import json
from pathlib import Path
import numpy as np
from scipy.optimize import least_squares
from scipy.interpolate import RBFInterpolator
from cage import sub, smooth, gauss


def read_measurements(path):
    raw = json.loads(Path(path).read_text(encoding='utf-8'))['items']
    width = raw['front_head_width']['mm_est']
    values = {k: float(v['mm_est'] if 'mm_est' in v else v['deg'] if 'deg' in v else width * v['rel']) for k, v in raw.items()}
    if len(values) != 76 or not np.isfinite(list(values.values())).all() or width <= 0:
        raise ValueError('Expected 76 finite measurements and a positive head width')
    return values


def angle(a, b, c):
    u, v = (a - b, c - b)
    return np.degrees(np.arctan2(abs(u[0] * v[1] - u[1] * v[0]), u @ v))


def e_line(lip, tip, pog):
    """negative behind the tip-to-pogonion line"""
    d = pog - tip
    v = lip - tip
    return (v[0] * d[1] - v[1] * d[0]) / np.linalg.norm(d)


def profile(a):
    """midsagittal samples, all in Y,Z"""
    g, n, br, t, s, ul, ll, p, fore = [a[i] for i in [234, 132, 131, 297, 343, 466, 495, 1540, 1570]]
    return dict(
        side_nose_protrusion=s[0] - t[0],
        side_nose_length=np.linalg.norm(t - n),
        side_nasal_tip_angle_deg=angle(br, t, s),
        side_nasolabial_angle_deg=angle(t, s, ul),
        side_forehead_tilt_angle_deg=np.degrees(np.arctan2(fore[0] - g[0], fore[1] - g[1])),
        side_brow_ridge_protrusion_vs_nasion=n[0] - g[0],
        side_upper_lip_to_E_line=e_line(ul, t, p),
        side_lower_lip_to_E_line=e_line(ll, t, p),
        side_chin_protrusion_vs_subnasale=s[0] - p[0])


def solve_profile(q, M, GL, SUB, CORNEA):
    """Regularise each sagittal landmark around the initial sculpt in Y and Z."""
    ids = [234, 132, 131, 297, 343, 466, 495, 1540, 1570]
    initial = q[ids, 1:].copy()
    sd = np.array([[1.6, 2], [1.25, 2.3], [1.35, 1.1], [1.6, 1.8], [1.3, 1.5], [1.2, 0.35], [1.2, 0.42], [1.8, 1], [1.7, 1.1]])

    def fun(x):
        x = x.reshape(-1, 2)
        a = dict(zip(ids, x))
        pr = profile(a)
        r = [(v - M[k]) / ((2.15 if 'tip' in k else 3.8) if 'angle' in k else 0.36) for k, v in pr.items()]
        r += list(((x - initial) / sd).ravel())
        r += [
            (a[234][1] - GL) / 0.12,
            (a[343][1] - SUB) / 0.12,
            (a[234][0] + M['side_head_depth_glabella_to_occiput'] - M['side_ear_to_occiput_x']) / 0.85,
            (a[234][0] + M['side_eye_socket_depth_brow_to_cornea'] + CORNEA) / 0.7]
        return r
    result = least_squares(fun, initial.ravel(), loss='soft_l1', f_scale=1.75)
    if not result.success:
        raise ValueError(result.message)
    return dict(zip(ids, result.x.reshape(-1, 2)))


def fit(v, f, mirror, M):
    """The input image has its vertical coordinate increasing downwards."""
    GL = -M['front_glabella_y_rel_pupil']
    SUB = -M['front_subnasale_y_rel_pupil']
    CHIN = SUB - M['front_three_thirds_lower']
    TOL = M['asymmetry_half_width_tolerance']
    PUPIL = M['front_ipd'] / 2
    CORNEA = M['side_ear_to_eye_cornea_x']
    # Samples are taken on the smoothed surface, not on the edit cage.
    q = sub(v, f, 2)[0][:len(v)]
    P = {}
    Y = solve_profile(q, M, GL, SUB, CORNEA)
    for i, p in Y.items():
        P[i] = np.r_[0, p - q[i, 1:]]

    def pin(i, x=None, y=None, z=None):
        P[i] = np.array([0 if t is None else t - u for t, u in zip((x, y, z), q[i])])
    # Guide the line of the bridge, join the philtrum smoothly to the nose.
    for j, l, h in [(227, 234, 132),
        (169, 234, 132),
        (136, 234, 132),
        (134, 132, 131),
        (164, 131, 297),
        (291, 131, 297),
        (294, 131, 297),
        (302, 297, 343),
        (307, 297, 343),
        (317, 297, 343)]:
        a = np.clip((q[j, 2] - q[l, 2]) / (q[h, 2] - q[l, 2]), 0, 1)
        P[j] = (1 - a) * P[l] + a * P[h]
    pin(1720, y=Y[343][0] + 0.7, z=SUB - 4.6)
    pin(362, y=Y[466][0] + 1.25, z=SUB - 9.85)
    mouth = SUB - M['front_nose_base_to_mouth_center']
    pin(455, y=Y[466][0] + 0.24, z=SUB - M['front_nose_base_to_upper_lip'])
    pin(467, y=Y[466][0] + 0.35, z=mouth + 4.25)
    pin(509, y=Y[466][0] + 1.3, z=mouth + 2.34)
    pin(468, y=Y[466][0] + 2.38, z=mouth + 1.04)
    pin(474, y=Y[466][0] + 4.32, z=mouth + 0.21)
    pin(494, y=Y[495][0] + 1.02, z=mouth - 0.25)
    pin(493, y=Y[495][0] + 2.83, z=mouth + 0.31)
    pin(523, y=Y[495][0] + 4.35, z=mouth + 0.64)
    pin(513, y=Y[495][0] - 0.24, z=mouth - 1.62)
    pin(496, y=Y[495][0] + 0.19, z=mouth - 6.52)
    pin(492, y=Y[495][0] + 1.9, z=mouth - M['front_lower_lip_height'])
    for j in [491, 724, 733, 1589, 1549, 1674, 747, 770, 953, 773, 777]:
        amt = np.clip((-q[j, 2] - 74) / 29, 0, 1)
        P[j] = np.array([0, P[1540][1] * (0.67 + 0.33 * gauss((q[j, 2] + 90) / 9)), (CHIN - q[953, 2]) * amt])
    pin(781, z=-105)
    for j in (786, 822, 823, 975, 977, 945, 846, 819, 903):
        pin(j)
    # The file notes a mild yaw. Only a small part of half-width imbalance is used.
    for side, letter in [(-1, 'R'), (1, 'L')]:

        def i(idx):
            return idx if side < 0 else int(mirror[idx])

        def lateral(label, whole):
            a = M['front_' + label + '_half_L'] - M['front_' + label + '_half_R']
            return side * M['front_' + whole] / 2 + np.clip(0.22 * a / 2, -TOL * 0.16, TOL * 0.16)
        inner = M['front_intercanthal_width'] / 2
        outer = M['front_biocular_outer_width'] / 2
        for j in [66, 69]:
            pin(i(j), x=side * (inner + (0.025 if j == 69 else 0)), y=q[i(j), 1] + 0.08)
        pin(i(21), x=side * outer, y=-M['side_ear_to_eye_outer_x'])
        h = M['front_eye_height_' + letter]
        pin(i(1), x=side * (PUPIL + 0.32), z=0.523 * h, y=-CORNEA + 2.04)
        pin(i(44), x=side * (PUPIL + 0.53), z=-0.477 * h, y=-CORNEA + 2.24)
        for j in [60, 57, 54, 53, 1458, 50, 47]:
            k = i(j)
            a = abs(q[k, 0])
            P[k] = [side * (inner - abs(q[i(66), 0])) * smooth((32 - a) / 14), 0.15, q[k, 2] * (h / 10.36 - 1)]
        for j in [0, 6, 9, 36, 41]:
            k = i(j)
            P[k] = [0, 0.25, q[k, 2] * (h / 10.36 - 1)]
        # Keep the alae connected to the bridge and preserve nostril relief.
        for j in [318, 319, 287, 313, 276, 295]:
            k = i(j)
            b = abs(q[k, 0]) / 15
            P[k] = (1 - b) * P[297] + 0.45 * b * P[343]
            P[k][0] = (lateral('nose', 'nose_width_alare') - q[i(318), 0]) * b
        x = lateral('mouth', 'mouth_width')
        desired = CHIN + np.sqrt(max(M['front_mouth_corner_to_chin_' + letter] ** 2 - x * x, 0))
        pin(i(424), x=x, y=-82.6, z=mouth * 0.68 + desired * 0.32 + 0.1)
        pin(i(410), z=-55.9)
        pin(i(406), z=-70.2)
        pin(i(1608), x=lateral('forehead', 'forehead_width_temples'))
        pin(i(1564), x=lateral('bizygomatic', 'bizygomatic_width'))
        pin(i(877), x=lateral('jaw', 'jaw_width_bigonial'))
        for j in (1619, 739):
            P[i(j)] = P[i(877)] * 0.72
        for j in (939, 970, 837, 1930, 858, 754, 755, 766):
            pin(i(j))
        for j in [1803, 1793, 1791, 1817, 1797, 1819, 1798, 2110, 1806, 2128, 1789, 1822, 1849, 2139, 2140, 2143, 2145, 1795, 1792]:
            k = i(j)
            a, b, c = q[k]
            h0 = q[i(1793), 2]
            h1 = q[i(2110), 2]
            up = -M['front_ear_top_y_' + letter]
            dn = -M['front_ear_bottom_y_' + letter]
            targetZ = up + (dn - up) * (h0 - c) / (h0 - h1)
            width = M['front_ear_width_' + letter]
            depth = M['side_ear_width_profile']
            extra = width - abs(q[i(1822), 0] - q[i(2128), 0])
            edge = smooth((abs(a) - 64) / 6)
            P[k] = [side * extra * (np.clip((abs(a) - 65) / 11, 0, 1) - 0.4),
                (0.75 + 0.25 * edge) * b * (depth / (q[i(1819), 1] - q[i(1789), 1]) - 1),
                (targetZ - c) * (0.58 + 0.42 * edge)]
    # Posterior head: maintain distance from the ears independently of the ponytail.
    for j in (924, 1767, 917, 931, 1746, 844):
        P[j] = [0, (M['side_ear_to_occiput_x'] - 93.32) * gauss((q[j, 2] - 14) / 53), 0]
    # Smooth, bounded deformation field pinned to neighbouring cranial regions.
    idx = np.array(list(P))
    knots = q[idx]
    delta = np.array(list(P.values()))
    for x, y, z in [(0, 0, 0),
        (0, 0, -100),
        (0, 61, -93),
        (0, 24, 81),
        (27, -79, 17),
        (47, -69, 15),
        (33, -76, -26),
        (39, -64, -49),
        (36, -60, -73),
        (52, -53, -33),
        (58, 27, -36),
        (49, 44, -63),
        (24, -68, -88)]:
        for s in [1, -1] if x else [1]:
            knots = np.vstack((knots, [s * x, y, z]))
            delta = np.vstack((delta, [0, 0, 0]))
    # Correct once for smoothing of displacements by subdivision.

    def field(d):
        return RBFInterpolator(knots, d, kernel='thin_plate_spline', smoothing=0.73)(v)
    u = v + field(delta)
    residual = delta[:len(idx)] - (sub(u, f, 2)[0][idx] - q[idx])
    delta[:len(idx)] += 0.9 * residual
    result = v + field(delta)
    if not np.isfinite(result).all() or np.linalg.norm(result - v, axis=1).max() >= 12:
        raise ValueError('Displacement over 12 mm or non-finite. Check the seed, units and landmarks.')
    return result


def deltas(v):
    """Eight compactly supported correction fields in mm, with positive weights."""
    x, y, z = v.T

    def band(center, width):
        r = np.clip(np.linalg.norm((v - center) / width, axis=1), 0.0, 1.0)
        return (1 - r) ** 4 * (1 + 4 * r)

    def pair(idx, w):
        q = v[idx]
        return band(q, w) + band(q * [-1, 1, 1], w)
    side = np.sign(x)
    result = {}

    def add(name, weight, d, axis, symmetric=False):
        arr = np.zeros_like(v)
        arr[:, axis] = weight * d * (side if symmetric else 1.0)
        result[name] = arr
    add('nose', band(v[297], [22, 36, 36]), -3.0, 1)
    add('bridge', band(v[164], [21, 26, 32]), -2.0, 1)
    add('ala', pair(318, [13, 23, 17]), 1.7, 0, True)
    add('chin', band(v[1540], [47, 53, 35]), -3.0, 1)
    add('jaw', pair(877, [47, 65, 46]), 3.0, 0, True)
    add('corners', pair(424, [25, 25, 20]), 2.0, 2)
    add('mouth_width', pair(424, [27, 25, 20]), 2.0, 0, True)
    add('cheeks', pair(1564, [33, 39, 33]), 2.0, 0, True)
    return result
