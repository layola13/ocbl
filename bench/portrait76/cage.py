"""Quad control cages in mm. Keep source vertex ids through subdivision."""
import numpy as np
from scipy import sparse
from scipy.sparse import csgraph
from scipy.interpolate import RBFInterpolator
from numpy import pi, sin as sn, cos as cs


def edges(F):
    e = np.stack([F, np.roll(F, -1, axis=1)], axis=2).reshape(-1, 2)
    return e


def tri(F):
    return np.concatenate([F[:, [0, i, i + 1]] for i in range(1, F.shape[1] - 1)])


def graph(V, F):
    a, b = edges(F).T
    A = sparse.csr_matrix((np.ones(len(a)), (a, b)), shape=(len(V), len(V)))
    A = A + A.T
    A.data[:] = 1
    return A


def sub(V, F, iterations=1):
    """Catmull-Clark with a cubic boundary rule. Old ids remain at the start."""
    for _ in range(iterations):
        m, k = F.shape
        e = edges(F)
        ed, inverse, counts = np.unique(np.sort(e, axis=1), axis=0, return_inverse=True, return_counts=True)
        inverse = inverse.ravel()
        n = len(V)
        ne = len(ed)
        ec = V[ed].mean(1)
        fc = V[F].mean(1)
        ee = np.zeros((ne, 3))
        np.add.at(ee, inverse, np.repeat(fc, k, axis=0))
        E = (ec * 2 + ee) * 0.25
        E[counts != 2] = ec[counts != 2]
        P = np.zeros_like(V)
        R = P.copy()
        nr = np.maximum(1, np.bincount(F.ravel(), minlength=n))[:, None]
        np.add.at(P, F.ravel(), np.repeat(fc, k, axis=0))
        np.add.at(R, ed.ravel(), np.repeat(ec, 2, axis=0))
        vert = (P / nr + 2 * R / nr + (nr - 3) * V) / nr
        be = ed[counts == 1]
        vert[be.ravel()] = 0.75 * V[be.ravel()]
        np.add.at(vert, be.ravel(), 0.125 * V[be[:, ::-1].ravel()])
        vert[np.bincount(F.ravel(), minlength=n) == 0] = V[np.bincount(F.ravel(), minlength=n) == 0]
        V = np.vstack([vert, E, fc])
        f2 = inverse.reshape(m, k) + n
        F = np.stack([F, f2, np.repeat((np.arange(m) + n + ne)[:, None], k, axis=1), np.roll(f2, 1, axis=1)], axis=2).reshape(-1, 4)
    return (V, F)


def gauss(x):
    return np.exp(-np.square(x))


def sat(x):
    return np.clip(x, 0, 1)


def smooth(x):
    x = sat(x)
    return x * x * (3 - 2 * x)


def grid(n, m, loop=False, reverse=False):
    a = np.arange(n * m).reshape(n, m)
    b = np.roll(a, -1, axis=1)
    f = np.stack([a[:-1], b[:-1], b[1:], a[1:]], axis=-1)
    if not loop:
        f = f[:, :-1]
    if reverse:
        f = f[:, :, ::-1]
    return f.reshape(-1, 4)


def ring(n):
    return np.arange(n) * 2 * pi / n


def extend_neck(v, f, M):
    v = v.copy()
    ee = edges(f)
    pairs = set(map(tuple, ee))
    e = {a: b for a, b in pairs if (b, a) not in pairs}
    j = 786
    seq = []
    for _ in range(len(e)):
        seq.append(j)
        j = e[j]
    if len(set(seq)) != 46 or len(seq) != 46 or j != 786:
        raise ValueError('Expected one MPFB neck loop of 46 edges')
    # relax cut ring into the neck, keep the full jaw and throat
    seq = np.array(seq)
    a = ring(len(seq))
    a += -0.08 * sn(a * 2)
    cap = np.array([46 * sn(a), 25 - 48 * cs(a), -122 + 3 * cs(a)]).T
    A = graph(v, f)
    D = sparse.diags(1 / np.asarray(A.sum(axis=1)).ravel()) @ A
    mask = csgraph.dijkstra(A, indices=seq, min_only=True, unweighted=True)
    for _ in range(13):
        v[seq] = cap
        d = (D @ v - v) * (0.63 * smooth((5 - mask) / 4))[:, None]
        v += d
    v[seq] = cap
    rows = [seq]
    for x0, y0, cy, z0, z1 in [(46, 48, 25, -129, 0),
        ((M['front_neck_width'] + 0.53) / 2, 50, 26, -141, -3),
        (52, 56, 24, -153, -10),
        (61, 65, 21, -160, -17),
        (80, 78, 17, -168, -26),
        (125, 93, 15, -184, -29),
        (139, 95, 15, -211, -21)]:
        shift = 0.12 * (M['front_neck_half_L'] - M['front_neck_half_R']) * gauss((z0 + 141) / 18)
        row = np.array([shift + x0 * sn(a), cy - y0 * cs(a), z0 + z1 * cs(a)]).T
        rows.append(len(v) + np.arange(len(a)))
        v = np.vstack([v, row])
    f = np.vstack((f, np.array(rows).ravel()[grid(len(rows), len(seq), True, True)]))
    return (v, f)


def initial_shape(V):
    """manual front/profile constraints, millimetres. origin centred between pupils in XZ."""
    mid = [(846, 13, 93),
        (847, -16, 89),
        (844, 39, 88),
        (1746, 67, 71),
        (931, 79, 48),
        (924, 86, 19),
        (917, 83, -9),
        (903, 70, -34),
        (819, 62, -63),
        (822, 62, -94),
        (823, 66, -118),
        (975, -36, 84),
        (1932, -46, 78),
        (977, -54, 71),
        (945, -64, 61),
        (1621, -71, 54),
        (251, -76, 48),
        (1570, -81, 42),
        (1374, -86, 31),
        (237, -88.7, 21),
        (227, -89.6, 13),
        (169, -89.5, 7),
        (132, -88.7, 3),
        (134, -89.6, -2),
        (131, -93.5, -8),
        (164, -98.8, -16),
        (291, -103, -22.8),
        (294, -107.5, -29),
        (297, -109.1, -35.2),
        (302, -108.4, -37.8),
        (307, -106.4, -39.9),
        (317, -99.7, -42.1),
        (343, -96.5, -43.8),
        (1720, -95.5, -47.4),
        (362, -96.7, -52),
        (455, -98.4, -56),
        (467, -98.1, -58.6),
        (509, -96.9, -60.2),
        (468, -95.3, -61.5),
        (474, -92.6, -62.5),
        (494, -92.7, -63.6),
        (513, -94.1, -65.3),
        (495, -95.0, -67.3),
        (496, -95.0, -69.7),
        (492, -93.1, -73.9),
        (491, -90.0, -76.7),
        (724, -88.3, -79.6),
        (733, -88.7, -83.4),
        (1540, -88.9, -88.7),
        (1589, -88.2, -94.6),
        (1549, -86.2, -98.8),
        (1674, -81, -101.7),
        (747, -75, -102.9),
        (953, -66, -103.2),
        (773, -56, -103.2),
        (777, -44, -103),
        (781, -32, -103.5),
        (786, -20, -117.8)]
    src = [V[i] for i, y, z in mid]
    dst = [[0, y, z] for i, y, z in mid]

    def pair(pos, x, y, z):
        for s in [1, -1]:
            src.append(np.array(pos) * [s, 1, 1])
            dst.append([-x * s, y, z])
    for i, x, y, z in [(1, 31.3, -74.8, 4.9),
        (44, 31.4, -74.5, -4.35),
        (21, 46.5, -66.8, -0.25),
        (69, 17.2, -72.35, -2.15),
        (60, 20.8, -73.4, 1.1),
        (9, 43.1, -70.2, 3.1),
        (36, 39.6, -72.35, -3.5),
        (276, 8.0, -104, -34.7),
        (295, 5.45, -107.7, -34.6),
        (287, 13.3, -98.0, -37.4),
        (318, 15.0, -91.3, -39.8),
        (313, 5.8, -97.0, -41.7),
        (424, 25.3, -82, -64.2),
        (410, 17.2, -90.8, -55.9),
        (406, 18.8, -87.0, -70.1),
        (1791, 74.1, 4, -6.5),
        (1817, 76.1, 18.2, -17.6),
        (1798, 69.8, 2, -51.3),
        (1797, 73.5, 20.4, -22.8),
        (1849, 68.9, -4, -15.3),
        (939, 64.5, 18.0, 53),
        (970, 69.8, 12.2, 29),
        (837, 69.7, 5.5, 10),
        (1930, 67, -23, 39),
        (877, 59.7, -16.3, -53.5),
        (1619, 56.5, -28, -59.5),
        (739, 54, -17, -67),
        (858, 47, -34, -77),
        (754, 42.5, 22, -90),
        (755, 45.8, 24, -115),
        (766, 42.4, 24, -123)]:
        pair(V[i], x, y, z)
    for p, q in [((-27, -78, 17),
        (28, -82, 16)),
        ((-48, -68, 16),
        (49, -72, 14)),
        ((-55, -58, -19),
        (54, -62, -19)),
        ((-34, -72, -24),
        (34, -78, -23)),
        ((-66, -32, -15),
        (63.8, -41, -16)),
        ((-56, -43, -45),
        (54, -49, -45)),
        ((-38, -66, -52),
        (38, -70, -48)),
        ((-36, -65, -79),
        (35, -72, -73)),
        ((-25, -64, -95),
        (24, -71, -89)),
        ((-72, 0, -15),
        (65.2, -9, -18)),
        ((-70, 19, -38),
        (62.7, 9, -41)),
        ((-54, 60, 42),
        (53, 47, 33)),
        ((-48, 76, 3),
        (48, 59, -7)),
        ((-37, 70, -53),
        (38, 52, -58)),
        ((-45, 49, 95),
        (41, 45, 72.5)),
        ((-55, -36, 82),
        (49, -31, 67)),
        ((-30, -69, 64),
        (30, -68, 54))]:
        pair(p, *q)
    src = np.array(src)
    dst = np.array(dst)
    V = V + RBFInterpolator(src, dst - src, kernel='thin_plate_spline', smoothing=1.65)(V)
    x, y, z = V.T.copy()
    V[:, 2] += 0.155 * z * gauss((abs(x) - 31) / 21) * gauss(z / 11) * smooth((-y - 48) / 12)
    # Lift the lip corners slightly, relax the jaw angle and support the lower lip.
    x, y, z = V.T.copy()
    V[:, 2] += 1.02 * gauss((abs(x) - 24) / 11) * gauss((z + 63) / 11) * smooth((-y - 55) / 16)
    V[:, 2] += 0.38 * gauss((z + 64.5) / 2.1) * gauss(x / 18) * smooth((-y - 74) / 10)
    V[:, 1] += 0.7 * gauss((z + 58) / 6) * gauss(x / 15) * smooth((-y - 80) / 9)
    V[:, 0] *= 1 + 0.017 * gauss((z + 87) / 12) * smooth((-y - 22) / 22)
    return V
