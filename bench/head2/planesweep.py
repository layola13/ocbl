#!/usr/bin/env python3
"""Visual hull + orthogonal plane-sweep photometric carving.

Hull: voxel inside every train mask.  Plane-sweep: for each
hull voxel, sample clay brightness in every train view where
it is near the front surface along that view ray; surface
voxels whose brightness variance across views is high are
photometrically inconsistent and get carved, iteratively
(boundary layer only).  Outputs voxel-face OBJs for hull and
carved variants; smoothing/scoring done by bob afterwards.
"""
import json, math, os, sys, time
import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))
CELL = float(sys.argv[1]) if len(sys.argv) > 1 else 0.003

def read_pgm(path):
    with open(path, 'rb') as f:
        data = f.read()
    # P5 header: magic, w, h, maxval, single whitespace
    parts = data.split(None, 4)
    w, h, maxv = int(parts[1]), int(parts[2]), int(parts[3])
    # header length: find end of 4th token
    idx, ntok = 0, 0
    while ntok < 4:
        while data[idx:idx+1].isspace():
            idx += 1
        while not data[idx:idx+1].isspace():
            idx += 1
        ntok += 1
    idx += 1
    img = np.frombuffer(data[idx:idx + w * h], dtype=np.uint8)
    return img.reshape(h, w).astype(np.float32)

def main():
    t0 = time.time()
    views = json.load(open(os.path.join(HERE, 'views/views.json')))
    ortho = views['ortho_h']; center = np.array(views['center'])
    vs = views['views']
    imgs = [read_pgm(os.path.join(HERE, 'views', v['mask'])) for v in vs]
    masks = [im > 45 for im in imgs]
    train = [i for i, v in enumerate(vs) if not v.get('holdout')]
    n = int(math.ceil(ortho / CELL))
    half = ortho / 2
    ax = center[0] - half + (np.arange(n) + 0.5) * CELL
    # voxel centres, chunked over z to bound memory
    hull = np.zeros((n, n, n), dtype=bool)
    coefs = []
    for i in train:
        v = vs[i]
        a = math.radians(-v['yaw']); b = math.radians(v['pitch'])
        h = masks[i].shape[0]; w = masks[i].shape[1]
        k = h / (ortho * v.get('scale', 1))
        coefs.append((math.cos(a), math.sin(a), math.sin(b),
                      math.cos(b), k, v.get('tx', 0) * k + w / 2,
                      h / 2 - v.get('ty', 0) * k, w, h, i))
    yy, xx = np.meshgrid(ax - center[1], ax - center[0], indexing='ij')
    for z in range(n):
        qz = ax[z] - center[2]
        inside = np.ones((n, n), dtype=bool)
        for (ca, sa, sb, cb, k, ox, oy, w, h, i) in coefs:
            px = np.floor((ca * xx - sa * yy) * k + ox).astype(int)
            py = np.floor(oy - (sb * (sa * xx + ca * yy) + cb * qz) * k).astype(int)
            ok = (px >= 0) & (px < w) & (py >= 0) & (py < h)
            sampled = np.zeros((n, n), dtype=bool)
            sampled[ok] = masks[i][py[ok], px[ok]]
            inside &= sampled
            if not inside.any():
                break
        hull[z] = inside
    t_hull = time.time() - t0
    print(f"hull cell={CELL} n={n} voxels={hull.sum()} time={t_hull:.2f}s")

    def write_obj(occ, path):
        # exposed voxel faces
        verts = {}
        faces = []
        def vid(x, y, z):
            key = (x, y, z)
            if key not in verts:
                verts[key] = len(verts) + 1
            return verts[key]
        occp = np.pad(occ, 1)
        dirs = [(1,0,0),(-1,0,0),(0,1,0),(0,-1,0),(0,0,1),(0,0,-1)]
        zs, ys, xs = np.nonzero(occ)
        for z, y, x in zip(zs.tolist(), ys.tolist(), xs.tolist()):
            for dx, dy, dz in dirs:
                if occp[z+1+dz, y+1+dy, x+1+dx]:
                    continue
                # face corners on the exposed side
                c = [(x, y, z), (x+1, y, z), (x+1, y+1, z), (x, y+1, z),
                     (x, y, z+1), (x+1, y, z+1), (x+1, y+1, z+1), (x, y+1, z+1)]
                quad = {(1,0,0):[1,2,6,5], (-1,0,0):[3,0,4,7],
                        (0,1,0):[2,3,7,6], (0,-1,0):[0,1,5,4],
                        (0,0,1):[4,5,6,7], (0,0,-1):[3,2,1,0]}[(dx,dy,dz)]
                ids = [vid(*c[q]) for q in quad]
                faces.append((ids[0], ids[1], ids[2]))
                faces.append((ids[0], ids[2], ids[3]))
        with open(path, 'w') as f:
            for (x, y, z) in verts:
                f.write(f"v {center[0]-half+x*CELL:.5f} "
                        f"{center[1]-half+y*CELL:.5f} "
                        f"{center[2]-half+z*CELL:.5f}\n")
            for a, b, c in faces:
                f.write(f"f {a} {b} {c}\n")
        return len(faces)

    t1 = time.time()
    nf = write_obj(hull, os.path.join(HERE, 'ps_hull.obj'))
    print(f"hull obj faces={nf} write={time.time()-t1:.2f}s")

    # ---- plane-sweep photometric carving ----
    t2 = time.time()
    occ = hull.copy()
    zs, ys, xs = np.nonzero(occ)
    pts = np.stack([ax[xs] - center[0], ax[ys] - center[1],
                    ax[zs] - center[2]], axis=1).astype(np.float32)
    # brightness + depth per train view for hull voxels
    bright = np.full((len(train), len(pts)), np.nan, dtype=np.float32)
    depth = np.full((len(train), len(pts)), 1e9, dtype=np.float32)
    pix = []
    for ti, i in enumerate(train):
        v = vs[i]
        a = math.radians(-v['yaw']); b = math.radians(v['pitch'])
        ca, sa, sb, cb = math.cos(a), math.sin(a), math.sin(b), math.cos(b)
        h, w = masks[i].shape
        k = h / (ortho * v.get('scale', 1))
        x1 = ca * pts[:, 0] - sa * pts[:, 1]
        y1 = sa * pts[:, 0] + ca * pts[:, 1]
        z2 = sb * y1 + cb * pts[:, 2]
        px = np.floor(x1 * k + v.get('tx', 0) * k + w / 2).astype(int)
        py = np.floor(h / 2 - (z2 + v.get('ty', 0)) * k).astype(int)
        ok = (px >= 0) & (px < w) & (py >= 0) & (py < h)
        bright[ti, ok] = imgs[i][py[ok], px[ok]]
        depth[ti, ok] = y1[ok]
        pix.append((px, py, ok, w, h))
    # visibility: near front surface per pixel (min depth + 2 cells)
    vis = np.zeros_like(bright, dtype=bool)
    for ti in range(len(train)):
        px, py, ok, w, h = pix[ti]
        dmin = np.full(w * h, 1e9, dtype=np.float32)
        idx = np.where(ok)[0]
        np.minimum.at(dmin, py[idx] * w + px[idx], depth[ti, idx])
        vis[ti, idx] = depth[ti, idx] <= dmin[py[idx] * w + px[idx]] + 2 * CELL
    bvis = np.where(vis, bright, np.nan)
    with np.errstate(all='ignore'):
        var = np.nanvar(bvis, axis=0)
        cnt = np.sum(~np.isnan(bvis), axis=0)
    var[cnt < 3] = 0
    print(f"plane-sweep sample+var time={time.time()-t2:.2f}s "
          f"var median={np.median(var):.0f} p90={np.percentile(var,90):.0f}")
    # iterative boundary carving at variance threshold
    index_of = -np.ones((n, n, n), dtype=np.int32)
    index_of[zs, ys, xs] = np.arange(len(pts))
    for thresh in (2500., 1600.):
        occ2 = occ.copy()
        for rnd in range(6):
            pad = np.pad(occ2, 1)
            boundary = occ2 & (~pad[:-2,1:-1,1:-1] | ~pad[2:,1:-1,1:-1] |
                               ~pad[1:-1,:-2,1:-1] | ~pad[1:-1,2:,1:-1] |
                               ~pad[1:-1,1:-1,:-2] | ~pad[1:-1,1:-1,2:])
            bz, by, bx = np.nonzero(boundary)
            ids = index_of[bz, by, bx]
            bad = var[ids] > thresh
            if not bad.any():
                break
            occ2[bz[bad], by[bad], bx[bad]] = False
        name = f'ps_carve{int(thresh)}.obj'
        nf = write_obj(occ2, os.path.join(HERE, name))
        print(f"carve thresh={thresh} voxels={occ2.sum()} "
              f"faces={nf} total_time={time.time()-t0:.2f}s")
    print(f"total {time.time()-t0:.2f}s")

if __name__ == '__main__':
    main()
