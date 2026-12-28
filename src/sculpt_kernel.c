/* sculpt_kernel.c -- narrow-band sparse field fill.
 *
 * Fills candidate 8^3 blocks with exact signed distance
 * (clamped to band) from the closest triangle, sign from
 * the angle-weighted pseudo-normal of the closest feature.
 * Triangles live in a uniform bucket grid (bucket >= band);
 * a query searches expanding bucket cubes and stops when
 * the best distance is within the searched margin, so the
 * result is exact, never an approximation.  Block and
 * subblock centre queries are capped: far space is culled
 * with a parity sign instead of an exact distance.
 *
 * This replaces three whole-mesh OCaml passes that made a
 * dab on a 440k-tri bust take minutes: per-block parity
 * rays over all triangles, splatting every triangle into
 * its band-expanded bbox grid, and bucket sign repair.
 */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <stdio.h>
#include <pthread.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>

typedef struct {
  const double *tris;      /* 9 per tri */
  const intnat *corner;    /* 3 per tri, tagged welded ids */
  const double *vnorm;     /* 3 per welded vertex */
  const double *fnorm;     /* 3 per tri */
  const double *enorm;     /* 9 per tri: edge ab, ac, bc normals */
  double ox, oy, oz, cell, band;
  /* bucket grid */
  double bx0, by0, bz0, bsize;
  int bnx, bny, bnz;
  int *bstart;             /* bucket -> start in border, +1 sentinel */
  int *border;             /* tri ids by bucket */
  double *tbbox;           /* 6 per tri */
  int n;
  int *seen;               /* parity dedup timestamps */
  long nquery, ncand, nclosest, nparity, nexpand;
  int hint;
  struct RowCache { int gy, gz, n, cap; double *cross; } *rows;
  int *bin_start; int *bin_tris;
  int seen_cur;
} Fill;

static double closest_tri(Fill *f, double px, double py, double pz,
                          int t, double *qx, double *qy, double *qz,
                          int *feat, int *id1, int *id2) {
  const double *tr = f->tris + (size_t)t * 9;
  double ax = tr[0], ay = tr[1], az = tr[2];
  double bx = tr[3], by = tr[4], bz = tr[5];
  double cx = tr[6], cy = tr[7], cz = tr[8];
  double abx = bx - ax, aby = by - ay, abz = bz - az;
  double acx = cx - ax, acy = cy - ay, acz = cz - az;
  double apx = px - ax, apy = py - ay, apz = pz - az;
  double d1 = abx * apx + aby * apy + abz * apz;
  double d2 = acx * apx + acy * apy + acz * apz;
  double x, y, z;
  if (d1 <= 0 && d2 <= 0) {
    x = ax; y = ay; z = az; *feat = 1; *id1 = (int)Int_val(f->corner[t*3]);
  } else {
    double bpx = px - bx, bpy = py - by, bpz = pz - bz;
    double d3 = abx * bpx + aby * bpy + abz * bpz;
    double d4 = acx * bpx + acy * bpy + acz * bpz;
    if (d3 >= 0 && d4 <= d3) {
      x = bx; y = by; z = bz; *feat = 1; *id1 = (int)Int_val(f->corner[t*3+1]);
    } else {
      double vc = d1 * d4 - d3 * d2;
      if (vc <= 0 && d1 >= 0 && d3 <= 0) {
        double s = d1 / (d1 - d3);
        x = ax + s * abx; y = ay + s * aby; z = az + s * abz;
        *feat = 2; *id1 = t; *id2 = 0;
      } else {
        double cpx = px - cx, cpy = py - cy, cpz = pz - cz;
        double d5 = abx * cpx + aby * cpy + abz * cpz;
        double d6 = acx * cpx + acy * cpy + acz * cpz;
        if (d6 >= 0 && d5 <= d6) {
          x = cx; y = cy; z = cz; *feat = 1;
          *id1 = (int)Int_val(f->corner[t*3+2]);
        } else {
          double vb = d5 * d2 - d1 * d6;
          if (vb <= 0 && d2 >= 0 && d6 <= 0) {
            double s = d2 / (d2 - d6);
            x = ax + s * acx; y = ay + s * acy; z = az + s * acz;
            *feat = 2; *id1 = t; *id2 = 1;
          } else {
            double va = d3 * d6 - d5 * d4;
            if (va <= 0 && (d4 - d3) >= 0 && (d5 - d6) >= 0) {
              double s = (d4 - d3) / ((d4 - d3) + (d5 - d6));
              x = bx + s * (cx - bx); y = by + s * (cy - by);
              z = bz + s * (cz - bz);
              *feat = 2; *id1 = t; *id2 = 2;
            } else {
              double den = 1.0 / (va + vb + vc);
              double s = vb * den, u = vc * den;
              x = ax + s * abx + u * acx;
              y = ay + s * aby + u * acy;
              z = az + s * abz + u * acz;
              *feat = 0; *id1 = t;
            }
          }
        }
      }
    }
  }
  *qx = x; *qy = y; *qz = z;
  double dx = px - x, dy = py - y, dz = pz - z;
  return dx * dx + dy * dy + dz * dz;
}

static double sign_of(Fill *f, double px, double py, double pz,
                      double qx, double qy, double qz,
                      int feat, int id1, int id2) {
  const double *n;
  if (feat == 1) n = f->vnorm + (size_t)id1 * 3;
  else if (feat == 2) n = f->enorm + (size_t)id1 * 9 + id2 * 3;
  else n = f->fnorm + (size_t)id1 * 3;
  double d = (px - qx) * n[0] + (py - qy) * n[1] + (pz - qz) * n[2];
  return d < 0 ? -1.0 : 1.0;
}

static int bucket_coord(double v, double o, double bs, int dim) {
  int i = (int)floor((v - o) / bs);
  if (i < 0) i = 0;
  if (i >= dim) i = dim - 1;
  return i;
}

/* parity sign by bucket-marched jittered axis rays,
   majority of 3; only for far points where exact closest
   sign is not needed (uniform fill / culling) */
static int cmp_double(const void *a, const void *b) {
  double x = *(const double *)a, y = *(const double *)b;
  return x < y ? -1 : x > y ? 1 : 0;
}

/* parity sign by a jittered +x ray; crossings for the
   (gy,gz) grid row are cached -- scanline fill asks for
   hundreds of thousands of far-point signs, most sharing
   rows with the previous query */
static double parity_sign(Fill *f, double px, double py, double pz) {
  f->nparity++;
  int gy = (int)lround((py - f->oy) / f->cell);
  int gz = (int)lround((pz - f->oz) / f->cell);
  if (!f->rows) {
    f->rows = calloc(8192, sizeof(struct RowCache));
    for (int i = 0; i < 8192; i++) f->rows[i].gy = INT32_MIN;
  }
  unsigned h = ((unsigned)(gy * 2654435761u)
                ^ (unsigned)(gz * 40503u)) & 8191;
  struct RowCache *row = &f->rows[h];
  if (row->gy != gy || row->gz != gz) {
    row->gy = gy; row->gz = gz; row->n = 0;
    double pu = py + f->cell * 0.317;
    double pv = pz + f->cell * 0.731;
    int bu = bucket_coord(pu, f->by0, f->bsize, f->bny);
    int bv = bucket_coord(pv, f->bz0, f->bsize, f->bnz);
    f->seen_cur++;
    for (int b = 0; b < f->bnx; b++) {
      int bi = (bv * f->bny + bu) * f->bnx + b;
      for (int i = f->bstart[bi]; i < f->bstart[bi + 1]; i++) {
        int t = f->border[i];
        if (f->seen[t] == f->seen_cur) continue;
        f->seen[t] = f->seen_cur;
        const double *tr = f->tris + (size_t)t * 9;
        double au = tr[1], av = tr[2];
        double buu = tr[4], bvv = tr[5];
        double cu = tr[7], cv = tr[8];
        double den = (buu - cu) * (av - cv)
                   + (cv - bvv) * (au - cu);
        if (fabs(den) <= 1e-30) continue;
        double a = ((buu - cu) * (pv - cv)
                    + (cv - bvv) * (pu - cu)) / den;
        double bb = ((cu - au) * (pv - cv)
                     + (av - cv) * (pu - cu)) / den;
        double c = 1 - a - bb;
        if (a > 1e-9 && bb > 1e-9 && c > 1e-9) {
          if (row->n >= row->cap) {
            row->cap = row->cap ? row->cap * 2 : 64;
            row->cross = realloc(row->cross,
                                 sizeof(double) * row->cap);
          }
          row->cross[row->n++] =
            a * tr[0] + bb * tr[3] + c * tr[6];
        }
      }
    }
    qsort(row->cross, row->n, sizeof(double), cmp_double);
  }
  int crossings = 0;
  for (int i = 0; i < row->n; i++)
    if (row->cross[i] > px) crossings++;
  return crossings % 2 == 1 ? -1.0 : 1.0;
}

/* Signed distance, exact when |d| <= cap; when the true
   distance exceeds cap, returns sign * (cap + band) with
   parity sign (enough for culling / uniform fill). */
static double query_capped(Fill *f, double px, double py, double pz,
                           double cap) {
  f->nquery++;
  int bx = bucket_coord(px, f->bx0, f->bsize, f->bnx);
  int by = bucket_coord(py, f->by0, f->bsize, f->bny);
  int bz = bucket_coord(pz, f->bz0, f->bsize, f->bnz);
  double best = 1e300, sign = 1.0;
  if (f->hint >= 0) {
    double qx, qy, qz; int feat, id1, id2 = 0;
    best = closest_tri(f, px, py, pz, f->hint,
                       &qx, &qy, &qz, &feat, &id1, &id2);
    sign = sign_of(f, px, py, pz, qx, qy, qz, feat, id1, id2);
  }
  for (int r = 1; ; r++) { if (r > 1) f->nexpand++;
    int x0 = bx - r < 0 ? 0 : bx - r;
    int x1 = bx + r >= f->bnx ? f->bnx - 1 : bx + r;
    int y0 = by - r < 0 ? 0 : by - r;
    int y1 = by + r >= f->bny ? f->bny - 1 : by + r;
    int z0 = bz - r < 0 ? 0 : bz - r;
    int z1 = bz + r >= f->bnz ? f->bnz - 1 : bz + r;
    /* only the shell at radius r on expansion rounds */
    for (int gz = z0; gz <= z1; gz++)
      for (int gy = y0; gy <= y1; gy++)
        for (int gx = x0; gx <= x1; gx++) {
          if (r > 1 && gx > x0 && gx < x1 && gy > y0 && gy < y1
              && gz > z0 && gz < z1
              && gx > bx - r && gx < bx + r
              && gy > by - r && gy < by + r
              && gz > bz - r && gz < bz + r)
            continue;
          int bi = (gz * f->bny + gy) * f->bnx + gx;
          for (int i = f->bstart[bi]; i < f->bstart[bi + 1]; i++) {
            int t = f->border[i];
            f->ncand++;
            const double *tb = f->tbbox + (size_t)t * 6;
            double dx = tb[0] - px; if (px - tb[3] > dx) dx = px - tb[3];
            if (dx < 0) dx = 0;
            double dy = tb[1] - py; if (py - tb[4] > dy) dy = py - tb[4];
            if (dy < 0) dy = 0;
            double dz = tb[2] - pz; if (pz - tb[5] > dz) dz = pz - tb[5];
            if (dz < 0) dz = 0;
            if (dx * dx + dy * dy + dz * dz >= best) continue;
            double qx, qy, qz; int feat, id1, id2 = 0;
            f->nclosest++;
            double d2 = closest_tri(f, px, py, pz, t,
                                    &qx, &qy, &qz, &feat, &id1, &id2);
            if (d2 < best) {
              best = d2; f->hint = t;
              sign = sign_of(f, px, py, pz, qx, qy, qz,
                             feat, id1, id2);
            }
          }
        }
    double margin = r * f->bsize;
    int covers = (x0 == 0 && y0 == 0 && z0 == 0
                  && x1 == f->bnx - 1 && y1 == f->bny - 1
                  && z1 == f->bnz - 1);
    if (best <= margin * margin || covers)
      return sign * sqrt(best);
    if (margin >= cap)
      return parity_sign(f, px, py, pz) * (cap + f->band);
  }
}

typedef struct {
  Fill f;
  const intnat *blocks;
  double *out;
  intnat *near;
  int boff, nb;
} FillJob;

static void *fill_worker(void *arg) {
  FillJob *job = arg;
  Fill *f = &job->f;
  const intnat *blocks = job->blocks;
  double *out = job->out;
  intnat *near = job->near;
  int boff = job->boff, nb = job->nb;
  f->seen = calloc((size_t)f->n, sizeof(int));
  f->seen_cur = 0;
  f->hint = -1;
  double band2 = f->band * f->band;
  double *best = malloc(sizeof(double) * 512);
  signed char *bsign = malloc(512);
  for (int bi = 0; bi < nb; bi++) {
    int gbi = boff + bi;
    int bx = (int)Int_val(blocks[gbi*3]),
        by = (int)Int_val(blocks[gbi*3+1]),
        bz = (int)Int_val(blocks[gbi*3+2]);
    for (int i = 0; i < 512; i++) {
      best[i] = band2 + 1;
      bsign[i] = 0;
    }
    /* splat only triangles binned to this block */
    for (int ti = f->bin_start[gbi]; ti < f->bin_start[gbi+1];
         ti++) {
      int t = f->bin_tris[ti];
      const double *tb = f->tbbox + (size_t)t * 6;
      int gx0 = (int)ceil((tb[0] - f->band - f->ox) / f->cell);
      int gx1 = (int)floor((tb[3] + f->band - f->ox) / f->cell);
      int gy0 = (int)ceil((tb[1] - f->band - f->oy) / f->cell);
      int gy1 = (int)floor((tb[4] + f->band - f->oy) / f->cell);
      int gz0 = (int)ceil((tb[2] - f->band - f->oz) / f->cell);
      int gz1 = (int)floor((tb[5] + f->band - f->oz) / f->cell);
      int x0 = gx0 > bx * 8 ? gx0 : bx * 8;
      int x1 = gx1 < bx * 8 + 7 ? gx1 : bx * 8 + 7;
      int y0 = gy0 > by * 8 ? gy0 : by * 8;
      int y1 = gy1 < by * 8 + 7 ? gy1 : by * 8 + 7;
      int z0 = gz0 > bz * 8 ? gz0 : bz * 8;
      int z1 = gz1 < bz * 8 + 7 ? gz1 : bz * 8 + 7;
      const double *fn = f->fnorm + (size_t)t * 3;
      for (int gz = z0; gz <= z1; gz++) {
        double wz = f->oz + gz * f->cell;
        double dz = tb[2] - wz;
        if (wz - tb[5] > dz) dz = wz - tb[5];
        if (dz < 0) dz = 0;
        for (int gy = y0; gy <= y1; gy++) {
          double wy = f->oy + gy * f->cell;
          double dy = tb[1] - wy;
          if (wy - tb[4] > dy) dy = wy - tb[4];
          if (dy < 0) dy = 0;
          double dyz = dy * dy + dz * dz;
          for (int gx = x0; gx <= x1; gx++) {
            int idx = ((gz - bz * 8) * 8 + (gy - by * 8)) * 8
                      + (gx - bx * 8);
            double cur = best[idx];
            double wx = f->ox + gx * f->cell;
            double dx = tb[0] - wx;
            if (wx - tb[3] > dx) dx = wx - tb[3];
            if (dx < 0) dx = 0;
            if (dx * dx + dyz >= cur) continue;
            double pd = fn[0] * (wx - f->tris[t*9])
                      + fn[1] * (wy - f->tris[t*9+1])
                      + fn[2] * (wz - f->tris[t*9+2]);
            if (pd * pd >= cur) continue;
            f->ncand++;
            double qx, qy, qz; int feat, id1, id2 = 0;
            double d2 = closest_tri(f, wx, wy, wz, t,
                                    &qx, &qy, &qz,
                                    &feat, &id1, &id2);
            f->nclosest++;
            if (d2 < cur) {
              best[idx] = d2;
              bsign[idx] = (signed char)sign_of(
                f, wx, wy, wz, qx, qy, qz, feat, id1, id2);
            }
          }
        }
      }
    }
    double *blk = out + (size_t)gbi * 512;
    int any_near = 0;
    for (int i = 0; i < 512; i++)
      if (best[i] < band2) { any_near = 1; break; }
    near[gbi] = Val_int(any_near);
    if (!any_near) {
      double cx = f->ox + (bx * 8 + 4) * f->cell;
      double cy = f->oy + (by * 8 + 4) * f->cell;
      double cz = f->oz + (bz * 8 + 4) * f->cell;
      double v = parity_sign(f, cx, cy, cz) * f->band;
      for (int i = 0; i < 512; i++) blk[i] = v;
      continue;
    }
    for (int sz = 0; sz < 2; sz++)
      for (int sy = 0; sy < 2; sy++)
        for (int sx = 0; sx < 2; sx++) {
          int sub_near = 0;
          for (int lz = 0; lz < 4 && !sub_near; lz++)
            for (int ly = 0; ly < 4 && !sub_near; ly++)
              for (int lx = 0; lx < 4; lx++) {
                int idx = ((sz*4+lz) * 8 + (sy*4+ly)) * 8
                          + (sx*4+lx);
                if (best[idx] <= band2) sub_near = 1;
              }
          double far_v = 0;
          if (!sub_near) {
            double px = f->ox + (bx * 8 + sx * 4 + 2) * f->cell;
            double py = f->oy + (by * 8 + sy * 4 + 2) * f->cell;
            double pz = f->oz + (bz * 8 + sz * 4 + 2) * f->cell;
            far_v = parity_sign(f, px, py, pz) * f->band;
          }
          for (int lz = 0; lz < 4; lz++)
            for (int ly = 0; ly < 4; ly++)
              for (int lx = 0; lx < 4; lx++) {
                int idx = ((sz*4+lz) * 8 + (sy*4+ly)) * 8
                          + (sx*4+lx);
                if (best[idx] <= band2)
                  blk[idx] = bsign[idx] * sqrt(best[idx]);
                else if (!sub_near)
                  blk[idx] = far_v;
                else if (bsign[idx] != 0)
                  blk[idx] = bsign[idx] * f->band;
                else {
                  double wx = f->ox + (bx * 8 + sx * 4 + lx) * f->cell;
                  double wy = f->oy + (by * 8 + sy * 4 + ly) * f->cell;
                  double wz = f->oz + (bz * 8 + sz * 4 + lz) * f->cell;
                  blk[idx] = parity_sign(f, wx, wy, wz) * f->band;
                }
              }
        }
  }
  free(best); free(bsign);
  free(f->seen);
  if (f->rows) {
    for (int i = 0; i < 8192; i++) free(f->rows[i].cross);
    free(f->rows);
  }
  return NULL;
}

CAMLprim value caml_sculpt_fill(value v_tris, value v_corner,
                               value v_vnorm, value v_fnorm,
                               value v_enorm, value v_params,
                               value v_blocks, value v_out,
                               value v_near) {
  CAMLparam5(v_tris, v_corner, v_vnorm, v_fnorm, v_enorm);
  CAMLxparam4(v_params, v_blocks, v_out, v_near);
  Fill f;
  memset(&f, 0, sizeof f);
  f.tris = (const double *)v_tris;
  f.corner = (const intnat *)v_corner;
  f.vnorm = (const double *)v_vnorm;
  f.fnorm = (const double *)v_fnorm;
  f.enorm = (const double *)v_enorm;
  const double *par = (const double *)v_params;
  f.ox = par[0]; f.oy = par[1]; f.oz = par[2];
  f.cell = par[3]; f.band = par[4];
  f.n = (int)(Wosize_val(v_tris) / Double_wosize / 9);
  const intnat *blocks = (const intnat *)v_blocks;
  int nblocks = (int)(Wosize_val(v_blocks) / 3);
  double *out = (double *)v_out;
  intnat *near = (intnat *)v_near;

  f.tbbox = malloc(sizeof(double) * 6 * (size_t)f.n);
  double lo[3] = {1e300, 1e300, 1e300};
  double hi[3] = {-1e300, -1e300, -1e300};
  for (int t = 0; t < f.n; t++) {
    for (int a = 0; a < 3; a++) {
      double v0 = f.tris[t*9+a], v1 = f.tris[t*9+3+a],
             v2 = f.tris[t*9+6+a];
      double mn = v0 < v1 ? (v0 < v2 ? v0 : v2) : (v1 < v2 ? v1 : v2);
      double mx = v0 > v1 ? (v0 > v2 ? v0 : v2) : (v1 > v2 ? v1 : v2);
      f.tbbox[t*6+a] = mn; f.tbbox[t*6+a+3] = mx;
      if (mn < lo[a]) lo[a] = mn;
      if (mx > hi[a]) hi[a] = mx;
    }
  }
  f.bsize = f.band;
  for (;;) {
    f.bnx = (int)((hi[0] - lo[0]) / f.bsize) + 3;
    f.bny = (int)((hi[1] - lo[1]) / f.bsize) + 3;
    f.bnz = (int)((hi[2] - lo[2]) / f.bsize) + 3;
    if ((double)f.bnx * f.bny * f.bnz <= 4000000.0) break;
    f.bsize *= 2;
  }
  f.bx0 = lo[0] - f.bsize; f.by0 = lo[1] - f.bsize;
  f.bz0 = lo[2] - f.bsize;
  int nbuck = f.bnx * f.bny * f.bnz;
  f.bstart = calloc((size_t)nbuck + 1, sizeof(int));
  for (int t = 0; t < f.n; t++) {
    int x0 = bucket_coord(f.tbbox[t*6], f.bx0, f.bsize, f.bnx);
    int x1 = bucket_coord(f.tbbox[t*6+3], f.bx0, f.bsize, f.bnx);
    int y0 = bucket_coord(f.tbbox[t*6+1], f.by0, f.bsize, f.bny);
    int y1 = bucket_coord(f.tbbox[t*6+4], f.by0, f.bsize, f.bny);
    int z0 = bucket_coord(f.tbbox[t*6+2], f.bz0, f.bsize, f.bnz);
    int z1 = bucket_coord(f.tbbox[t*6+5], f.bz0, f.bsize, f.bnz);
    for (int gz = z0; gz <= z1; gz++)
      for (int gy = y0; gy <= y1; gy++)
        for (int gx = x0; gx <= x1; gx++)
          f.bstart[(gz * f.bny + gy) * f.bnx + gx + 1]++;
  }
  for (int i = 0; i < nbuck; i++) f.bstart[i + 1] += f.bstart[i];
  f.border = malloc(sizeof(int) * (size_t)(f.bstart[nbuck] + 1));
  int *cursor = malloc(sizeof(int) * (size_t)nbuck);
  memcpy(cursor, f.bstart, sizeof(int) * (size_t)nbuck);
  for (int t = 0; t < f.n; t++) {
    int x0 = bucket_coord(f.tbbox[t*6], f.bx0, f.bsize, f.bnx);
    int x1 = bucket_coord(f.tbbox[t*6+3], f.bx0, f.bsize, f.bnx);
    int y0 = bucket_coord(f.tbbox[t*6+1], f.by0, f.bsize, f.bny);
    int y1 = bucket_coord(f.tbbox[t*6+4], f.by0, f.bsize, f.bny);
    int z0 = bucket_coord(f.tbbox[t*6+2], f.bz0, f.bsize, f.bnz);
    int z1 = bucket_coord(f.tbbox[t*6+5], f.bz0, f.bsize, f.bnz);
    for (int gz = z0; gz <= z1; gz++)
      for (int gy = y0; gy <= y1; gy++)
        for (int gx = x0; gx <= x1; gx++) {
          int bi = (gz * f.bny + gy) * f.bnx + gx;
          f.border[cursor[bi]++] = t;
        }
  }
  free(cursor);
  f.seen = calloc((size_t)f.n, sizeof(int));
  f.hint = -1;
  f.seen_cur = 0;
  /* bin triangles to candidate blocks (band-expanded bbox
     intersects block), so workers never scan all triangles */
  {
    int cap = 1;
    while (cap < nblocks * 2) cap <<= 1;
    int64_t *hkey = malloc(sizeof(int64_t) * (size_t)cap);
    int *hval = malloc(sizeof(int) * (size_t)cap);
    for (int i = 0; i < cap; i++) hkey[i] = INT64_MIN;
    for (int bi = 0; bi < nblocks; bi++) {
      int bx = (int)Int_val(blocks[bi*3]),
          by = (int)Int_val(blocks[bi*3+1]),
          bz = (int)Int_val(blocks[bi*3+2]);
      int64_t k = ((int64_t)(bx + 1048576) << 42)
                | ((int64_t)(by + 1048576) << 21)
                | (int64_t)(bz + 1048576);
      int h = (int)((k * 11400714819323198485ull) >> 32)
              & (cap - 1);
      while (hkey[h] != INT64_MIN) h = (h + 1) & (cap - 1);
      hkey[h] = k; hval[h] = bi;
    }
    f.bin_start = calloc((size_t)nblocks + 1, sizeof(int));
    for (int pass = 0; pass < 2; pass++) {
      int *cursor = NULL;
      if (pass == 1) {
        for (int i = 0; i < nblocks; i++)
          f.bin_start[i+1] += f.bin_start[i];
        f.bin_tris = malloc(sizeof(int)
                            * (size_t)(f.bin_start[nblocks] + 1));
        cursor = malloc(sizeof(int) * (size_t)nblocks);
        memcpy(cursor, f.bin_start, sizeof(int) * (size_t)nblocks);
      }
      for (int t = 0; t < f.n; t++) {
        const double *tb = f.tbbox + (size_t)t * 6;
        int gx0 = (int)ceil((tb[0] - f.band - f.ox) / f.cell);
        int gx1 = (int)floor((tb[3] + f.band - f.ox) / f.cell);
        int gy0 = (int)ceil((tb[1] - f.band - f.oy) / f.cell);
        int gy1 = (int)floor((tb[4] + f.band - f.oy) / f.cell);
        int gz0 = (int)ceil((tb[2] - f.band - f.oz) / f.cell);
        int gz1 = (int)floor((tb[5] + f.band - f.oz) / f.cell);
        int bx0 = gx0 >= 0 ? gx0 / 8 : -((-gx0 + 7) / 8);
        int bx1 = gx1 >= 0 ? gx1 / 8 : -((-gx1 + 7) / 8);
        int by0 = gy0 >= 0 ? gy0 / 8 : -((-gy0 + 7) / 8);
        int by1 = gy1 >= 0 ? gy1 / 8 : -((-gy1 + 7) / 8);
        int bz0 = gz0 >= 0 ? gz0 / 8 : -((-gz0 + 7) / 8);
        int bz1 = gz1 >= 0 ? gz1 / 8 : -((-gz1 + 7) / 8);
        for (int bz = bz0; bz <= bz1; bz++)
          for (int by = by0; by <= by1; by++)
            for (int bx = bx0; bx <= bx1; bx++) {
              int64_t k = ((int64_t)(bx + 1048576) << 42)
                        | ((int64_t)(by + 1048576) << 21)
                        | (int64_t)(bz + 1048576);
              int h = (int)((k * 11400714819323198485ull) >> 32)
                      & (cap - 1);
              while (hkey[h] != INT64_MIN && hkey[h] != k)
                h = (h + 1) & (cap - 1);
              if (hkey[h] == INT64_MIN) continue;
              int bi = hval[h];
              if (pass == 0) f.bin_start[bi+1]++;
              else f.bin_tris[cursor[bi]++] = t;
            }
      }
      free(cursor);
    }
    free(hkey); free(hval);
  }

  {
    int nthreads = 4;
    const char *te = getenv("OCBL_THREADS");
    if (te) nthreads = atoi(te);
    if (nthreads < 1) nthreads = 1;
    if (nthreads > 16) nthreads = 16;
    while (nthreads > 1 && nblocks / nthreads < 512) nthreads--;
    FillJob jobs[16];
    pthread_t th[16];
    for (int i = 0; i < nthreads; i++) {
      jobs[i].f = f;
      jobs[i].blocks = blocks;
      jobs[i].out = out;
      jobs[i].near = near;
      jobs[i].boff = nblocks * i / nthreads;
      jobs[i].nb = nblocks * (i + 1) / nthreads - jobs[i].boff;
      jobs[i].f.nquery = jobs[i].f.ncand = jobs[i].f.nclosest = 0;
      jobs[i].f.nparity = jobs[i].f.nexpand = 0;
    }
    if (nthreads == 1) {
      fill_worker(&jobs[0]);
    } else {
      for (int i = 0; i < nthreads; i++)
        pthread_create(&th[i], NULL, fill_worker, &jobs[i]);
      for (int i = 0; i < nthreads; i++) pthread_join(th[i], NULL);
    }
    for (int i = 0; i < nthreads; i++) {
      f.ncand += jobs[i].f.ncand;
      f.nclosest += jobs[i].f.nclosest;
      f.nparity += jobs[i].f.nparity;
    }
  }
  if (getenv("OCBL_DEBUG"))
    fprintf(stderr, "sculpt_fill: queries %ld cand %ld closest %ld "
            "parity %ld expand %ld\n",
            f.nquery, f.ncand, f.nclosest, f.nparity, f.nexpand);
  free(f.tbbox); free(f.bstart); free(f.border);
  free(f.bin_start); free(f.bin_tris); free(f.seen);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_sculpt_fill_byte(value *argv, int argn) {
  (void)argn;
  return caml_sculpt_fill(argv[0], argv[1], argv[2], argv[3],
                          argv[4], argv[5], argv[6], argv[7],
                          argv[8]);
}

/* pseudo-normals + tri bboxes in C: fnorm, angle-weighted
   vnorm, edge normals (hash accumulation), tri_bbox */
CAMLprim value caml_sculpt_normals(value v_tris, value v_corner,
                                   value v_vnorm, value v_fnorm,
                                   value v_enorm, value v_tbbox) {
  CAMLparam5(v_tris, v_corner, v_vnorm, v_fnorm, v_enorm);
  CAMLxparam1(v_tbbox);
  const double *tris = (const double *)v_tris;
  const intnat *corner = (const intnat *)v_corner;
  double *vnorm = (double *)v_vnorm;
  double *fnorm = (double *)v_fnorm;
  double *enorm = (double *)v_enorm;
  double *tbbox = (double *)v_tbbox;
  int n = (int)(Wosize_val(v_tris) / Double_wosize / 9);
  int nv = (int)(Wosize_val(v_vnorm) / Double_wosize / 3);
  memset(vnorm, 0, sizeof(double) * 3 * (size_t)nv);
  int cap = 1;
  while (cap < n * 4) cap <<= 1;
  int64_t *ekey = malloc(sizeof(int64_t) * (size_t)cap);
  double *eval_ = calloc((size_t)cap * 3, sizeof(double));
  for (int i = 0; i < cap; i++) ekey[i] = -1;
  for (int t = 0; t < n; t++) {
    const double *tr = tris + (size_t)t * 9;
    double abx = tr[3]-tr[0], aby = tr[4]-tr[1], abz = tr[5]-tr[2];
    double acx = tr[6]-tr[0], acy = tr[7]-tr[1], acz = tr[8]-tr[2];
    double nx = aby*acz - abz*acy;
    double ny = abz*acx - abx*acz;
    double nz = abx*acy - aby*acx;
    double len = sqrt(nx*nx + ny*ny + nz*nz);
    if (len < 1e-12) { nx = ny = nz = 0; }
    else { nx /= len; ny /= len; nz /= len; }
    fnorm[t*3] = nx; fnorm[t*3+1] = ny; fnorm[t*3+2] = nz;
    for (int a = 0; a < 3; a++) {
      double v0 = tr[a], v1 = tr[3+a], v2 = tr[6+a];
      double mn = v0 < v1 ? (v0 < v2 ? v0 : v2) : (v1 < v2 ? v1 : v2);
      double mx = v0 > v1 ? (v0 > v2 ? v0 : v2) : (v1 > v2 ? v1 : v2);
      tbbox[t*6+a] = mn; tbbox[t*6+a+3] = mx;
    }
    for (int c = 0; c < 3; c++) {
      const double *p = tr + c * 3;
      const double *q = tr + ((c + 1) % 3) * 3;
      const double *r = tr + ((c + 2) % 3) * 3;
      double ux = q[0]-p[0], uy = q[1]-p[1], uz = q[2]-p[2];
      double vx = r[0]-p[0], vy = r[1]-p[1], vz = r[2]-p[2];
      double lu = sqrt(ux*ux+uy*uy+uz*uz);
      double lv = sqrt(vx*vx+vy*vy+vz*vz);
      if (lu > 1e-9 && lv > 1e-9) {
        double cosang = (ux*vx+uy*vy+uz*vz) / (lu*lv);
        if (cosang > 1) cosang = 1;
        if (cosang < -1) cosang = -1;
        double ang = acos(cosang);
        int id = (int)Int_val(corner[t*3+c]);
        vnorm[id*3] += ang * nx;
        vnorm[id*3+1] += ang * ny;
        vnorm[id*3+2] += ang * nz;
      }
    }
    static const int eslot[3][2] = {{0,1},{0,2},{1,2}};
    for (int e = 0; e < 3; e++) {
      int i = (int)Int_val(corner[t*3+eslot[e][0]]);
      int j = (int)Int_val(corner[t*3+eslot[e][1]]);
      int64_t k = i < j ? ((int64_t)i << 32) | (uint32_t)j
                        : ((int64_t)j << 32) | (uint32_t)i;
      int h = (int)((k * 11400714819323198485ull) >> 32)
              & (cap - 1);
      while (ekey[h] != -1 && ekey[h] != k) h = (h + 1) & (cap - 1);
      ekey[h] = k;
      eval_[h*3] += nx; eval_[h*3+1] += ny; eval_[h*3+2] += nz;
    }
  }
  for (int t = 0; t < n; t++) {
    static const int eslot[3][2] = {{0,1},{0,2},{1,2}};
    for (int e = 0; e < 3; e++) {
      int i = (int)Int_val(corner[t*3+eslot[e][0]]);
      int j = (int)Int_val(corner[t*3+eslot[e][1]]);
      int64_t k = i < j ? ((int64_t)i << 32) | (uint32_t)j
                        : ((int64_t)j << 32) | (uint32_t)i;
      int h = (int)((k * 11400714819323198485ull) >> 32)
              & (cap - 1);
      while (ekey[h] != -1 && ekey[h] != k) h = (h + 1) & (cap - 1);
      double *dst = enorm + (size_t)t * 9 + e * 3;
      if (ekey[h] == k) {
        dst[0] = eval_[h*3]; dst[1] = eval_[h*3+1];
        dst[2] = eval_[h*3+2];
      } else {
        dst[0] = fnorm[t*3]; dst[1] = fnorm[t*3+1];
        dst[2] = fnorm[t*3+2];
      }
    }
  }
  free(ekey); free(eval_);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_sculpt_normals_byte(value *argv, int argn) {
  (void)argn;
  return caml_sculpt_normals(argv[0], argv[1], argv[2], argv[3],
                             argv[4], argv[5]);
}

/* caml_weld_split : soup float array -> eps ->
   (verts float array * fidx int array)
   Quantised weld of a triangle soup, then split vertices
   where face fans meet only at non-manifold edges (surface
   nets checkerboard configurations), so the result is
   edge-manifold when the soup is closed. */
static int uf_find(int *uf, int x) {
  int r = x;
  while (uf[r] != r) r = uf[r];
  while (uf[x] != r) { int n = uf[x]; uf[x] = r; x = n; }
  return r;
}
static void uf_union(int *uf, int a, int b) {
  a = uf_find(uf, a); b = uf_find(uf, b);
  if (a != b) uf[a] = b;
}
CAMLprim value caml_weld_split(value v_soup, value v_eps) {
  CAMLparam2(v_soup, v_eps);
  CAMLlocal3(v_verts, v_fidx, v_pair);
  const double *soup = (const double *)v_soup;
  long nc = Wosize_val(v_soup) / Double_wosize / 3;
  double eps = Double_val(v_eps);
  if (eps <= 0) eps = 1e-9;
  double inv = 1.0 / eps;
  long cap = 1;
  while (cap < nc * 2) cap <<= 1;
  int64_t *hkey = malloc(sizeof(int64_t) * 3 * (size_t)cap);
  int *hval = malloc(sizeof(int) * (size_t)cap);
  for (long i = 0; i < cap; i++) hval[i] = -1;
  double *verts = malloc(sizeof(double) * 3 * (size_t)(nc ? nc : 1));
  int *corner_v = malloc(sizeof(int) * (size_t)(nc ? nc : 1));
  long nv = 0;
  for (long i = 0; i < nc; i++) {
    int64_t q[3];
    for (int a = 0; a < 3; a++)
      q[a] = (int64_t)llround(soup[i*3+a] * inv);
    unsigned long h = (unsigned long)(q[0] * 11400714819323198485ull
      ^ q[1] * 14029467366897019727ull
      ^ q[2] * 1609587929392839161ull) >> 32;
    long slot = h & (cap - 1);
    while (hval[slot] >= 0
           && (hkey[slot*3] != q[0] || hkey[slot*3+1] != q[1]
               || hkey[slot*3+2] != q[2]))
      slot = (slot + 1) & (cap - 1);
    if (hval[slot] < 0) {
      hkey[slot*3] = q[0]; hkey[slot*3+1] = q[1];
      hkey[slot*3+2] = q[2];
      hval[slot] = (int)nv;
      verts[nv*3] = soup[i*3]; verts[nv*3+1] = soup[i*3+1];
      verts[nv*3+2] = soup[i*3+2];
      nv++;
    }
    corner_v[i] = hval[slot];
  }
  if (getenv("OCBL_DEBUG")) fprintf(stderr, "weld_split: weld nv=%ld nc=%ld\n", nv, nc);
  free(hkey); free(hval);
  /* drop degenerate triangles, compact corners */
  long nf = nc / 3, nf2 = 0;
  int *faces = malloc(sizeof(int) * 3 * (size_t)(nf ? nf : 1));
  for (long f = 0; f < nf; f++) {
    int a = corner_v[f*3], b = corner_v[f*3+1], c = corner_v[f*3+2];
    if (a == b || b == c || a == c) continue;
    faces[nf2*3] = a; faces[nf2*3+1] = b; faces[nf2*3+2] = c;
    nf2++;
  }
  if (getenv("OCBL_DEBUG")) fprintf(stderr, "weld_split: faces done nv=%ld nf=%ld\n", nv, nf2);
  free(corner_v);
  /* edge map: key (min,max) -> count, first face, first pos */
  long ecap = 1;
  while (ecap < nf2 * 6) ecap <<= 1;
  int64_t *ekey = malloc(sizeof(int64_t) * (size_t)ecap);
  int *ecnt = calloc((size_t)ecap, sizeof(int));
  int *eface = malloc(sizeof(int) * (size_t)ecap);
  int *epos = malloc(sizeof(int) * (size_t)ecap);
  for (long i = 0; i < ecap; i++) ekey[i] = -1;
  int *uf = malloc(sizeof(int) * 3 * (size_t)(nf2 ? nf2 : 1));
  for (long i = 0; i < nf2 * 3; i++) uf[i] = (int)i;
  for (long f = 0; f < nf2; f++) {
    for (int e = 0; e < 3; e++) {
      int a = faces[f*3+e], b = faces[f*3+(e+1)%3];
      int lo = a < b ? a : b, hi = a < b ? b : a;
      int64_t k = ((int64_t)lo << 32) | (unsigned)hi;
      unsigned long h = (unsigned long)(k * 11400714819323198485ull)
                        >> 32;
      long slot = h & (ecap - 1);
      while (ekey[slot] >= 0 && ekey[slot] != k)
        slot = (slot + 1) & (ecap - 1);
      if (ekey[slot] < 0) {
        ekey[slot] = k; ecnt[slot] = 1;
        eface[slot] = (int)f; epos[slot] = e;
      } else {
        ecnt[slot]++;
        if (ecnt[slot] == 2) {
          long f2 = eface[slot]; int e2 = epos[slot];
          /* union corners at both endpoints across the edge */
          for (int end = 0; end < 2; end++) {
            int vtx = end ? b : a;
            int p1 = faces[f*3] == vtx ? 0
                     : faces[f*3+1] == vtx ? 1 : 2;
            int p2 = faces[f2*3] == vtx ? 0
                     : faces[f2*3+1] == vtx ? 1 : 2;
            (void)e2;
            uf_union(uf, (int)(f*3+p1), (int)(f2*3+p2));
          }
        }
      }
    }
  }
  if (getenv("OCBL_DEBUG")) fprintf(stderr, "weld_split: edges done nv=%ld nf=%ld\n", nv, nf2);
  free(ekey); free(ecnt); free(eface); free(epos);
  /* one output vertex per corner component */
  long rcap = 1;
  while (rcap < nf2 * 6) rcap <<= 1;
  int *rkey = malloc(sizeof(int) * (size_t)rcap);
  int *rval = malloc(sizeof(int) * (size_t)rcap);
  for (long i = 0; i < rcap; i++) rkey[i] = -1;
  double *overts = malloc(sizeof(double) * 3
                          * (size_t)(nf2 * 3 ? nf2 * 3 : 1));
  int *ofaces = malloc(sizeof(int) * 3 * (size_t)(nf2 ? nf2 : 1));
  long onv = 0;
  for (long f = 0; f < nf2; f++) {
    for (int e = 0; e < 3; e++) {
      int root = uf_find(uf, (int)(f*3+e));
      unsigned long h = (unsigned long)((uint64_t)root * 11400714819323198485ull) >> 32;
      long slot = h & (rcap - 1);
      while (rkey[slot] >= 0 && rkey[slot] != root)
        slot = (slot + 1) & (rcap - 1);
      if (rkey[slot] < 0) {
        rkey[slot] = root;
        rval[slot] = (int)onv;
        int vtx = faces[f*3+e];
        overts[onv*3] = verts[vtx*3];
        overts[onv*3+1] = verts[vtx*3+1];
        overts[onv*3+2] = verts[vtx*3+2];
        onv++;
      }
      ofaces[f*3+e] = rval[slot];
    }
  }
  free(rkey); free(rval); free(uf); free(faces); free(verts);
  v_verts = caml_alloc_float_array(onv * 3);
  memcpy((double *)v_verts, overts, sizeof(double) * 3 * onv);
  v_fidx = caml_alloc(onv ? nf2 * 3 : 0, 0);
  for (long i = 0; i < nf2 * 3; i++)
    Field(v_fidx, i) = Val_int(ofaces[i]);
  free(overts); free(ofaces);
  v_pair = caml_alloc_tuple(2);
  Field(v_pair, 0) = v_verts;
  Field(v_pair, 1) = v_fidx;
  CAMLreturn(v_pair);
}

/* caml_assemble_quads : vkeys (8 ints/entry: cellkey,comp x4)
   -> pos (12 floats/entry) -> flips -> (verts, fidx) */
CAMLprim value caml_assemble_quads(value v_vkeys, value v_pos,
                                   value v_flips) {
  CAMLparam3(v_vkeys, v_pos, v_flips);
  CAMLlocal3(v_verts, v_fidx, v_pair);
  long ne = Wosize_val(v_flips);
  const double *pos = (const double *)v_pos;
  long cap = 1;
  while (cap < ne * 8) cap <<= 1;
  int64_t *hkey = malloc(sizeof(int64_t) * 2 * (size_t)cap);
  int *hval = malloc(sizeof(int) * (size_t)cap);
  for (long i = 0; i < cap; i++) hval[i] = -1;
  double *verts = malloc(sizeof(double) * 3
                         * (size_t)(ne * 4 ? ne * 4 : 1));
  int *fidx = malloc(sizeof(int) * 6 * (size_t)(ne ? ne : 1));
  long nv = 0;
  static const int tri_flip[6] = {0,2,1, 0,3,2};
  static const int tri_norm[6] = {0,1,2, 0,2,3};
  for (long e = 0; e < ne; e++) {
    int q[4];
    for (int k = 0; k < 4; k++) {
      int64_t ck = (int64_t)Long_val(Field(v_vkeys, e*8+k*2));
      int64_t comp = (int64_t)Long_val(Field(v_vkeys, e*8+k*2+1));
      unsigned long h = (unsigned long)(
        (uint64_t)ck * 11400714819323198485ull
        ^ (uint64_t)(comp + 0x9e3779b97f4a7c15ull)) >> 32;
      long slot = h & (cap - 1);
      while (hval[slot] >= 0
             && (hkey[slot*2] != ck || hkey[slot*2+1] != comp))
        slot = (slot + 1) & (cap - 1);
      if (hval[slot] < 0) {
        hkey[slot*2] = ck; hkey[slot*2+1] = comp;
        hval[slot] = (int)nv;
        verts[nv*3] = pos[e*12+k*3];
        verts[nv*3+1] = pos[e*12+k*3+1];
        verts[nv*3+2] = pos[e*12+k*3+2];
        nv++;
      }
      q[k] = hval[slot];
    }
    const int *tri = Long_val(Field(v_flips, e)) ? tri_flip : tri_norm;
    for (int k = 0; k < 6; k++) fidx[e*6+k] = q[tri[k]];
  }
  free(hkey); free(hval);
  v_verts = caml_alloc_float_array(nv * 3);
  memcpy((double *)v_verts, verts, sizeof(double) * 3 * nv);
  v_fidx = caml_alloc(ne * 6, 0);
  for (long i = 0; i < ne * 6; i++)
    Field(v_fidx, i) = Val_int(fidx[i]);
  free(verts); free(fidx);
  v_pair = caml_alloc_tuple(2);
  Field(v_pair, 0) = v_verts;
  Field(v_pair, 1) = v_fidx;
  CAMLreturn(v_pair);
}

/* ---- sparse extract generation (manifold surface nets) ---- */
typedef struct {
  const intnat *bcoords; const double *bdata; long nb;
  const intnat *scoords; const unsigned char *sdata; long ns;
  double ox, oy, oz, cell, band;
  int64_t *bhkey; int *bhval; long bhcap;
  int64_t *shkey; int *shval; long shcap;
  int64_t last_bkey; long last_bi;
  /* parity fallback over original tris */
  const double *tris; long ntri;
  Fill pf; int pf_ready;
} Extract;

static int64_t pack3(long x, long y, long z) {
  return ((int64_t)(x + 1048576) << 42)
       | ((int64_t)(y + 1048576) << 21)
       | (int64_t)(z + 1048576);
}
static long hash_lookup(int64_t *keys, int *vals, long cap,
                        int64_t k) {
  unsigned long h = (unsigned long)((uint64_t)k
                    * 11400714819323198485ull) >> 32;
  long slot = h & (cap - 1);
  while (vals[slot] >= 0 && keys[slot] != k)
    slot = (slot + 1) & (cap - 1);
  return vals[slot] >= 0 ? vals[slot] : -1;
}
static void hash_insert(int64_t *keys, int *vals, long cap,
                        int64_t k, int v) {
  unsigned long h = (unsigned long)((uint64_t)k
                    * 11400714819323198485ull) >> 32;
  long slot = h & (cap - 1);
  while (vals[slot] >= 0 && keys[slot] != k)
    slot = (slot + 1) & (cap - 1);
  keys[slot] = k; vals[slot] = v;
}

static double extract_get(Extract *e, long x, long y, long z) {
  long bx = x >= 0 ? x / 8 : -((-x + 7) / 8);
  long by = y >= 0 ? y / 8 : -((-y + 7) / 8);
  long bz = z >= 0 ? z / 8 : -((-z + 7) / 8);
  int64_t k = pack3(bx, by, bz);
  long bi;
  if (k == e->last_bkey) bi = e->last_bi;
  else {
    bi = hash_lookup(e->bhkey, e->bhval, e->bhcap, k);
    e->last_bkey = k; e->last_bi = bi;
  }
  long lx = x - bx * 8, ly = y - by * 8, lz = z - bz * 8;
  long idx = (lz * 8 + ly) * 8 + lx;
  if (bi >= 0) return e->bdata[bi * 512 + idx];
  long si = hash_lookup(e->shkey, e->shval, e->shcap, k);
  if (si >= 0)
    return e->sdata[si * 512 + idx] ? -e->band : e->band;
  /* far from stored band: parity sign of original mesh */
  if (!e->pf_ready) {
    Fill *f = &e->pf;
    memset(f, 0, sizeof *f);
    f->tris = e->tris; f->n = (int)e->ntri;
    f->ox = e->ox; f->oy = e->oy; f->oz = e->oz;
    f->cell = e->cell; f->band = e->band;
    f->tbbox = malloc(sizeof(double) * 6 * (size_t)f->n);
    double lo[3] = {1e300,1e300,1e300};
    double hi[3] = {-1e300,-1e300,-1e300};
    for (int t = 0; t < f->n; t++)
      for (int a = 0; a < 3; a++) {
        double v0 = f->tris[t*9+a], v1 = f->tris[t*9+3+a],
               v2 = f->tris[t*9+6+a];
        double mn = fmin(v0, fmin(v1, v2));
        double mx = fmax(v0, fmax(v1, v2));
        f->tbbox[t*6+a] = mn; f->tbbox[t*6+a+3] = mx;
        if (mn < lo[a]) lo[a] = mn;
        if (mx > hi[a]) hi[a] = mx;
      }
    f->bsize = f->band;
    for (;;) {
      f->bnx = (int)((hi[0]-lo[0]) / f->bsize) + 3;
      f->bny = (int)((hi[1]-lo[1]) / f->bsize) + 3;
      f->bnz = (int)((hi[2]-lo[2]) / f->bsize) + 3;
      if ((double)f->bnx * f->bny * f->bnz <= 4000000.0) break;
      f->bsize *= 2;
    }
    f->bx0 = lo[0]-f->bsize; f->by0 = lo[1]-f->bsize;
    f->bz0 = lo[2]-f->bsize;
    int nbuck = f->bnx * f->bny * f->bnz;
    f->bstart = calloc((size_t)nbuck + 1, sizeof(int));
    for (int t = 0; t < f->n; t++) {
      int x0 = bucket_coord(f->tbbox[t*6], f->bx0, f->bsize, f->bnx);
      int x1 = bucket_coord(f->tbbox[t*6+3], f->bx0, f->bsize, f->bnx);
      int y0 = bucket_coord(f->tbbox[t*6+1], f->by0, f->bsize, f->bny);
      int y1 = bucket_coord(f->tbbox[t*6+4], f->by0, f->bsize, f->bny);
      int z0 = bucket_coord(f->tbbox[t*6+2], f->bz0, f->bsize, f->bnz);
      int z1 = bucket_coord(f->tbbox[t*6+5], f->bz0, f->bsize, f->bnz);
      for (int gz = z0; gz <= z1; gz++)
        for (int gy = y0; gy <= y1; gy++)
          for (int gx = x0; gx <= x1; gx++)
            f->bstart[(gz*f->bny+gy)*f->bnx+gx+1]++;
    }
    for (int i = 0; i < nbuck; i++) f->bstart[i+1] += f->bstart[i];
    f->border = malloc(sizeof(int) * (size_t)(f->bstart[nbuck]+1));
    int *cursor = malloc(sizeof(int) * (size_t)nbuck);
    memcpy(cursor, f->bstart, sizeof(int) * (size_t)nbuck);
    for (int t = 0; t < f->n; t++) {
      int x0 = bucket_coord(f->tbbox[t*6], f->bx0, f->bsize, f->bnx);
      int x1 = bucket_coord(f->tbbox[t*6+3], f->bx0, f->bsize, f->bnx);
      int y0 = bucket_coord(f->tbbox[t*6+1], f->by0, f->bsize, f->bny);
      int y1 = bucket_coord(f->tbbox[t*6+4], f->by0, f->bsize, f->bny);
      int z0 = bucket_coord(f->tbbox[t*6+2], f->bz0, f->bsize, f->bnz);
      int z1 = bucket_coord(f->tbbox[t*6+5], f->bz0, f->bsize, f->bnz);
      for (int gz = z0; gz <= z1; gz++)
        for (int gy = y0; gy <= y1; gy++)
          for (int gx = x0; gx <= x1; gx++) {
            int bi2 = (gz*f->bny+gy)*f->bnx+gx;
            f->border[cursor[bi2]++] = t;
          }
    }
    free(cursor);
    f->seen = calloc((size_t)f->n, sizeof(int));
    e->pf_ready = 1;
  }
  double wx = e->ox + x * e->cell;
  double wy = e->oy + y * e->cell;
  double wz = e->oz + z * e->cell;
  return parity_sign(&e->pf, wx, wy, wz) * e->band;
}

static const int ex_corners[8][3] = {
  {0,0,0},{1,0,0},{1,1,0},{0,1,0},
  {0,0,1},{1,0,1},{1,1,1},{0,1,1}};
static const int ex_edges[12][2] = {
  {0,1},{1,2},{2,3},{3,0},{4,5},{5,6},
  {6,7},{7,4},{0,4},{1,5},{2,6},{3,7}};

/* vertex cache entry */
typedef struct {
  int64_t cellkey; int comp; double pos[3]; int used;
} VCache;

CAMLprim value caml_extract_gen(value v_bcoords, value v_bdata,
                                value v_scoords, value v_sdata,
                                value v_keep, value v_params,
                                value v_tris) {
  CAMLparam5(v_bcoords, v_bdata, v_scoords, v_sdata, v_keep);
  CAMLxparam2(v_params, v_tris);
  CAMLlocal5(v_ekeys, v_vkeys, v_pos, v_flips, v_tuple);
  Extract e;
  memset(&e, 0, sizeof e);
  e.bcoords = (const intnat *)v_bcoords;
  e.bdata = (const double *)v_bdata;
  e.nb = Wosize_val(v_bcoords) / 3;
  e.scoords = (const intnat *)v_scoords;
  e.sdata = (const unsigned char *)Bytes_val(v_sdata);
  e.ns = Wosize_val(v_scoords) / 3;
  const double *par = (const double *)v_params;
  e.ox = par[0]; e.oy = par[1]; e.oz = par[2];
  e.cell = par[3]; e.band = par[4];
  e.tris = (const double *)v_tris;
  e.ntri = Wosize_val(v_tris) / Double_wosize / 9;
  e.last_bkey = INT64_MIN; e.last_bi = -1;
  e.bhcap = 1; while (e.bhcap < e.nb * 4) e.bhcap <<= 1;
  e.bhkey = malloc(sizeof(int64_t) * (size_t)e.bhcap);
  e.bhval = malloc(sizeof(int) * (size_t)e.bhcap);
  for (long i = 0; i < e.bhcap; i++) e.bhval[i] = -1;
  for (long i = 0; i < e.nb; i++)
    hash_insert(e.bhkey, e.bhval, e.bhcap,
      pack3(Int_val(e.bcoords[i*3]), Int_val(e.bcoords[i*3+1]),
            Int_val(e.bcoords[i*3+2])), (int)i);
  e.shcap = 1; while (e.shcap < e.ns * 4) e.shcap <<= 1;
  e.shkey = malloc(sizeof(int64_t) * (size_t)e.shcap);
  e.shval = malloc(sizeof(int) * (size_t)e.shcap);
  for (long i = 0; i < e.shcap; i++) e.shval[i] = -1;
  for (long i = 0; i < e.ns; i++)
    hash_insert(e.shkey, e.shval, e.shcap,
      pack3(Int_val(e.scoords[i*3]), Int_val(e.scoords[i*3+1]),
            Int_val(e.scoords[i*3+2])), (int)i);
  const intnat *keep = (const intnat *)v_keep;
  long nkeep = Wosize_val(v_keep) / 3;
  /* mask cache + vertex cache */
  long mcap = 1; while (mcap < (e.nb + nkeep) * 512) mcap <<= 1;
  if (mcap > (1L << 22)) mcap = 1L << 22;
  int64_t *mkey = malloc(sizeof(int64_t) * (size_t)mcap);
  signed char *mval = malloc((size_t)mcap);
  for (long i = 0; i < mcap; i++) mval[i] = -1;
  long vcap = mcap;
  VCache *vcache = calloc((size_t)vcap, sizeof(VCache));
  /* entries */
  long cap = 65536, ne = 0;
  int64_t *ekeys = malloc(sizeof(int64_t) * (size_t)cap);
  int64_t *vkeys = malloc(sizeof(int64_t) * 8 * (size_t)cap);
  double *pos = malloc(sizeof(double) * 12 * (size_t)cap);
  int *flips = malloc(sizeof(int) * (size_t)cap);
  for (long ki = 0; ki < nkeep; ki++) {
    long bx = Int_val(keep[ki*3]), by = Int_val(keep[ki*3+1]),
         bz = Int_val(keep[ki*3+2]);
    long bi = hash_lookup(e.bhkey, e.bhval, e.bhcap,
                          pack3(bx, by, bz));
    if (bi < 0) continue;
    const double *blk = e.bdata + bi * 512;
    int miss_x = hash_lookup(e.bhkey, e.bhval, e.bhcap,
                             pack3(bx-1, by, bz)) < 0;
    int miss_y = hash_lookup(e.bhkey, e.bhval, e.bhcap,
                             pack3(bx, by-1, bz)) < 0;
    int miss_z = hash_lookup(e.bhkey, e.bhval, e.bhcap,
                             pack3(bx, by, bz-1)) < 0;
    for (int lz = 0; lz < 8; lz++)
    for (int ly = 0; ly < 8; ly++)
    for (int lx = 0; lx < 8; lx++) {
      int idx = (lz * 8 + ly) * 8 + lx;
      double a = blk[idx];
      long x = bx * 8 + lx, y = by * 8 + ly, z = bz * 8 + lz;
      double vx = lx < 7 ? blk[idx+1] : extract_get(&e, x+1, y, z);
      double vy = ly < 7 ? blk[idx+8] : extract_get(&e, x, y+1, z);
      double vz = lz < 7 ? blk[idx+64] : extract_get(&e, x, y, z+1);
      struct { int axis; long ex, ey, ez; double ev; } cand[6];
      int ncand = 0;
      if ((a < 0) != (vx < 0))
        cand[ncand++] = (typeof(cand[0])){0, x, y, z, a};
      if ((a < 0) != (vy < 0))
        cand[ncand++] = (typeof(cand[0])){1, x, y, z, a};
      if ((a < 0) != (vz < 0))
        cand[ncand++] = (typeof(cand[0])){2, x, y, z, a};
      if (lx == 0 && miss_x) {
        double v = extract_get(&e, x-1, y, z);
        if ((v < 0) != (a < 0))
          cand[ncand++] = (typeof(cand[0])){0, x-1, y, z, v};
      }
      if (ly == 0 && miss_y) {
        double v = extract_get(&e, x, y-1, z);
        if ((v < 0) != (a < 0))
          cand[ncand++] = (typeof(cand[0])){1, x, y-1, z, v};
      }
      if (lz == 0 && miss_z) {
        double v = extract_get(&e, x, y, z-1);
        if ((v < 0) != (a < 0))
          cand[ncand++] = (typeof(cand[0])){2, x, y, z-1, v};
      }
      for (int ci = 0; ci < ncand; ci++) {
        int axis = cand[ci].axis;
        long ex = cand[ci].ex, ey = cand[ci].ey, ez = cand[ci].ez;
        double ev = cand[ci].ev;
        int inside = ev < 0 ? 0 : 1;
        long cells[4][3]; int corner[4];
        if (axis == 0) {
          long c_[4][3] = {{ex,ey-1,ez-1},{ex,ey,ez-1},
                           {ex,ey,ez},{ex,ey-1,ez}};
          int co[12] = {inside,1,1, inside,0,1, inside,0,0,
                       inside,1,0};
          memcpy(cells, c_, sizeof cells);
          for (int k = 0; k < 4; k++)
            corner[k] = co[k*3+2]*4
              + (co[k*3+1] == 0 ? co[k*3] : 3 - co[k*3]);
        } else if (axis == 1) {
          long c_[4][3] = {{ex-1,ey,ez-1},{ex,ey,ez-1},
                           {ex,ey,ez},{ex-1,ey,ez}};
          int co[12] = {1,inside,1, 0,inside,1, 0,inside,0,
                       1,inside,0};
          memcpy(cells, c_, sizeof cells);
          for (int k = 0; k < 4; k++)
            corner[k] = co[k*3+2]*4
              + (co[k*3+1] == 0 ? co[k*3] : 3 - co[k*3]);
        } else {
          long c_[4][3] = {{ex-1,ey-1,ez},{ex,ey-1,ez},
                           {ex,ey,ez},{ex-1,ey,ez}};
          int co[12] = {1,1,inside, 0,1,inside, 0,0,inside,
                       1,0,inside};
          memcpy(cells, c_, sizeof cells);
          for (int k = 0; k < 4; k++)
            corner[k] = co[k*3+2]*4
              + (co[k*3+1] == 0 ? co[k*3] : 3 - co[k*3]);
        }
        int64_t qkey[4]; int qcomp[4]; double qpos[4][3];
        int ok = 1;
        for (int k = 0; k < 4 && ok; k++) {
          long cx = cells[k][0], cy = cells[k][1], cz = cells[k][2];
          int64_t cellkey = pack3(cx, cy, cz);
          /* mask cache */
          unsigned long mh = (unsigned long)((uint64_t)cellkey
            * 11400714819323198485ull) >> 32;
          long mslot = mh & (mcap - 1);
          while (mval[mslot] >= 0 && mkey[mslot] != cellkey)
            mslot = (mslot + 1) & (mcap - 1);
          int mask;
          double vals[8];
          int have_vals = 0;
          if (mval[mslot] >= 0) mask = mval[mslot];
          else {
            mask = 0;
            for (int i = 0; i < 8; i++) {
              vals[i] = extract_get(&e, cx + ex_corners[i][0],
                                    cy + ex_corners[i][1],
                                    cz + ex_corners[i][2]);
              if (vals[i] < 0) mask |= 1 << i;
            }
            have_vals = 1;
            mkey[mslot] = cellkey;
            mval[mslot] = (signed char)mask;
          }
          if (mask == 0 || mask == 255) { ok = 0; break; }
          /* inside component label */
          int parent[8];
          for (int i = 0; i < 8; i++) parent[i] = i;
          for (int i = 0; i < 12; i++) {
            int a2 = ex_edges[i][0], b2 = ex_edges[i][1];
            if ((mask >> a2 & 1) && (mask >> b2 & 1)) {
              int ra = a2, rb = b2;
              while (parent[ra] != ra) ra = parent[ra];
              while (parent[rb] != rb) rb = parent[rb];
              if (ra != rb)
                parent[ra > rb ? ra : rb] = ra < rb ? ra : rb;
            }
          }
          int comp = corner[k];
          while (parent[comp] != comp) comp = parent[comp];
          /* vertex cache */
          unsigned long vh = (unsigned long)(
            (uint64_t)cellkey * 11400714819323198485ull
            ^ (uint64_t)(comp + 0x9e3779b97f4a7c15ull)) >> 32;
          long vslot = vh & (vcap - 1);
          while (vcache[vslot].used
                 && (vcache[vslot].cellkey != cellkey
                     || vcache[vslot].comp != comp))
            vslot = (vslot + 1) & (vcap - 1);
          if (!vcache[vslot].used) {
            if (!have_vals)
              for (int i = 0; i < 8; i++)
                vals[i] = extract_get(&e, cx + ex_corners[i][0],
                                      cy + ex_corners[i][1],
                                      cz + ex_corners[i][2]);
            double sx = 0, sy = 0, sz = 0; int cnt = 0;
            for (int i = 0; i < 12; i++) {
              int a2 = ex_edges[i][0], b2 = ex_edges[i][1];
              double va = vals[a2], vb = vals[b2];
              int ca = a2; while (parent[ca] != ca) ca = parent[ca];
              int cb = b2; while (parent[cb] != cb) cb = parent[cb];
              if ((va < 0) != (vb < 0)
                  && (ca == comp || cb == comp)) {
                double t = va / (va - vb);
                sx += cx + ex_corners[a2][0]
                      + t * (ex_corners[b2][0] - ex_corners[a2][0]);
                sy += cy + ex_corners[a2][1]
                      + t * (ex_corners[b2][1] - ex_corners[a2][1]);
                sz += cz + ex_corners[a2][2]
                      + t * (ex_corners[b2][2] - ex_corners[a2][2]);
                cnt++;
              }
            }
            vcache[vslot].used = 1;
            vcache[vslot].cellkey = cellkey;
            vcache[vslot].comp = comp;
            if (cnt == 0) {
              vcache[vslot].pos[0] = e.ox + (cx + 0.5) * e.cell;
              vcache[vslot].pos[1] = e.oy + (cy + 0.5) * e.cell;
              vcache[vslot].pos[2] = e.oz + (cz + 0.5) * e.cell;
            } else {
              vcache[vslot].pos[0] = e.ox + sx / cnt * e.cell;
              vcache[vslot].pos[1] = e.oy + sy / cnt * e.cell;
              vcache[vslot].pos[2] = e.oz + sz / cnt * e.cell;
            }
          }
          qkey[k] = cellkey; qcomp[k] = comp;
          qpos[k][0] = vcache[vslot].pos[0];
          qpos[k][1] = vcache[vslot].pos[1];
          qpos[k][2] = vcache[vslot].pos[2];
        }
        if (!ok) continue;
        if (ne == cap) {
          cap *= 2;
          ekeys = realloc(ekeys, sizeof(int64_t) * (size_t)cap);
          vkeys = realloc(vkeys, sizeof(int64_t) * 8 * (size_t)cap);
          pos = realloc(pos, sizeof(double) * 12 * (size_t)cap);
          flips = realloc(flips, sizeof(int) * (size_t)cap);
        }
        ekeys[ne] = pack3(ex * 3 + axis, ey, ez);
        for (int k = 0; k < 4; k++) {
          vkeys[ne*8+k*2] = qkey[k];
          vkeys[ne*8+k*2+1] = qcomp[k];
          pos[ne*12+k*3] = qpos[k][0];
          pos[ne*12+k*3+1] = qpos[k][1];
          pos[ne*12+k*3+2] = qpos[k][2];
        }
        flips[ne] = axis == 1 ? (ev < 0) : (ev >= 0);
        ne++;
      }
    }
  }
  free(mkey); free(mval); free(vcache);
  free(e.bhkey); free(e.bhval); free(e.shkey); free(e.shval);
  if (e.pf_ready) {
    free(e.pf.tbbox); free(e.pf.bstart); free(e.pf.border);
    free(e.pf.seen);
    if (e.pf.rows) {
      for (int i = 0; i < 8192; i++) free(e.pf.rows[i].cross);
      free(e.pf.rows);
    }
  }
  v_ekeys = caml_alloc(ne, 0);
  for (long i = 0; i < ne; i++) Field(v_ekeys, i) = Val_long(ekeys[i]);
  v_vkeys = caml_alloc(ne * 8, 0);
  for (long i = 0; i < ne * 8; i++)
    Field(v_vkeys, i) = Val_long(vkeys[i]);
  v_pos = caml_alloc_float_array(ne * 12);
  memcpy((double *)v_pos, pos, sizeof(double) * 12 * ne);
  v_flips = caml_alloc(ne, 0);
  for (long i = 0; i < ne; i++) Field(v_flips, i) = Val_int(flips[i]);
  free(ekeys); free(vkeys); free(pos); free(flips);
  v_tuple = caml_alloc_tuple(4);
  Field(v_tuple, 0) = v_ekeys;
  Field(v_tuple, 1) = v_vkeys;
  Field(v_tuple, 2) = v_pos;
  Field(v_tuple, 3) = v_flips;
  CAMLreturn(v_tuple);
}
CAMLprim value caml_extract_gen_bc(value *argv, int argn) {
  (void)argn;
  return caml_extract_gen(argv[0], argv[1], argv[2], argv[3],
                          argv[4], argv[5], argv[6]);
}

/* caml_weld_corners : tris -> lo(3) -> qscale ->
   (corner_id int array * nvid int) */
CAMLprim value caml_weld_corners(value v_tris, value v_lo,
                                 value v_qscale) {
  CAMLparam3(v_tris, v_lo, v_qscale);
  CAMLlocal2(v_ids, v_pair);
  const double *tris = (const double *)v_tris;
  const double *lo = (const double *)v_lo;
  double qscale = Double_val(v_qscale);
  long nc = Wosize_val(v_tris) / Double_wosize / 3;
  long cap = 1;
  while (cap < nc * 2) cap <<= 1;
  int64_t *hkey = malloc(sizeof(int64_t) * 3 * (size_t)cap);
  int *hval = malloc(sizeof(int) * (size_t)cap);
  for (long i = 0; i < cap; i++) hval[i] = -1;
  int *ids = malloc(sizeof(int) * (size_t)(nc ? nc : 1));
  long nv = 0;
  for (long i = 0; i < nc; i++) {
    int64_t q[3];
    for (int a = 0; a < 3; a++)
      q[a] = (int64_t)floor((tris[i*3+a] - lo[a]) * qscale);
    unsigned long h = (unsigned long)(
      (uint64_t)q[0] * 11400714819323198485ull
      ^ (uint64_t)q[1] * 14029467366897019727ull
      ^ (uint64_t)q[2] * 1609587929392839161ull) >> 32;
    long slot = h & (cap - 1);
    while (hval[slot] >= 0
           && (hkey[slot*3] != q[0] || hkey[slot*3+1] != q[1]
               || hkey[slot*3+2] != q[2]))
      slot = (slot + 1) & (cap - 1);
    if (hval[slot] < 0) {
      hkey[slot*3] = q[0]; hkey[slot*3+1] = q[1];
      hkey[slot*3+2] = q[2];
      hval[slot] = (int)nv++;
    }
    ids[i] = hval[slot];
  }
  free(hkey); free(hval);
  v_ids = caml_alloc(nc, 0);
  for (long i = 0; i < nc; i++) Field(v_ids, i) = Val_int(ids[i]);
  free(ids);
  v_pair = caml_alloc_tuple(2);
  Field(v_pair, 0) = v_ids;
  Field(v_pair, 1) = Val_long(nv);
  CAMLreturn(v_pair);
}

/* caml_candidate_blocks : tri_bbox -> params(ox,oy,oz,cell) ->
   coords int array (touched blocks dilated by two) */
CAMLprim value caml_candidate_blocks(value v_tbbox, value v_params) {
  CAMLparam2(v_tbbox, v_params);
  CAMLlocal1(v_coords);
  const double *tb = (const double *)v_tbbox;
  const double *par = (const double *)v_params;
  double ox = par[0], oy = par[1], oz = par[2], cell = par[3];
  long n = Wosize_val(v_tbbox) / Double_wosize / 6;
  long cap = 1 << 16;
  int64_t *hkey = malloc(sizeof(int64_t) * (size_t)cap);
  int *hval = malloc(sizeof(int) * (size_t)cap);
  for (long i = 0; i < cap; i++) hval[i] = -1;
  long nset = 0;
  /* touched set, then dilate into candidate set (same table
     with value 1 = touched, 2 = candidate) */
  for (int pass = 0; pass < 2; pass++) {
    if (pass == 1) {
      /* collect touched keys first */
      int64_t *touched = malloc(sizeof(int64_t)
                                * (size_t)(nset ? nset : 1));
      long nt = 0;
      for (long i = 0; i < cap; i++)
        if (hval[i] == 1) touched[nt++] = hkey[i];
      for (long i = 0; i < nt; i++) {
        int64_t k = touched[i];
        long bx = (long)(k >> 42) - 1048576;
        long by = (long)((k >> 21) & 2097151) - 1048576;
        long bz = (long)(k & 2097151) - 1048576;
        for (long dz = -2; dz <= 2; dz++)
        for (long dy = -2; dy <= 2; dy++)
        for (long dx = -2; dx <= 2; dx++) {
          int64_t kk = pack3(bx+dx, by+dy, bz+dz);
          unsigned long h = (unsigned long)((uint64_t)kk
            * 11400714819323198485ull) >> 32;
          long slot = h & (cap - 1);
          while (hval[slot] >= 0 && hkey[slot] != kk)
            slot = (slot + 1) & (cap - 1);
          if (hval[slot] < 0) {
            if (nset * 2 > cap) { /* grow: rebuild */
              long ncap = cap * 2;
              int64_t *nk = malloc(sizeof(int64_t) * (size_t)ncap);
              int *nvl = malloc(sizeof(int) * (size_t)ncap);
              for (long j = 0; j < ncap; j++) nvl[j] = -1;
              for (long j = 0; j < cap; j++)
                if (hval[j] >= 0)
                  hash_insert(nk, nvl, ncap, hkey[j], hval[j]);
              free(hkey); free(hval);
              hkey = nk; hval = nvl; cap = ncap;
              h = (unsigned long)((uint64_t)kk
                * 11400714819323198485ull) >> 32;
              slot = h & (cap - 1);
              while (hval[slot] >= 0 && hkey[slot] != kk)
                slot = (slot + 1) & (cap - 1);
            }
            hkey[slot] = kk; hval[slot] = 2; nset++;
          }
        }
      }
      free(touched);
      break;
    }
    for (long t = 0; t < n; t++) {
      long bx0, bx1, by0, by1, bz0, bz1;
      long gx0 = (long)floor((tb[t*6] - ox) / cell);
      long gx1 = (long)floor((tb[t*6+3] - ox) / cell);
      long gy0 = (long)floor((tb[t*6+1] - oy) / cell);
      long gy1 = (long)floor((tb[t*6+4] - oy) / cell);
      long gz0 = (long)floor((tb[t*6+2] - oz) / cell);
      long gz1 = (long)floor((tb[t*6+5] - oz) / cell);
      bx0 = gx0 >= 0 ? gx0 / 8 : -((-gx0 + 7) / 8);
      bx1 = gx1 >= 0 ? gx1 / 8 : -((-gx1 + 7) / 8);
      by0 = gy0 >= 0 ? gy0 / 8 : -((-gy0 + 7) / 8);
      by1 = gy1 >= 0 ? gy1 / 8 : -((-gy1 + 7) / 8);
      bz0 = gz0 >= 0 ? gz0 / 8 : -((-gz0 + 7) / 8);
      bz1 = gz1 >= 0 ? gz1 / 8 : -((-gz1 + 7) / 8);
      for (long bz = bz0; bz <= bz1; bz++)
      for (long by = by0; by <= by1; by++)
      for (long bx = bx0; bx <= bx1; bx++) {
        int64_t kk = pack3(bx, by, bz);
        unsigned long h = (unsigned long)((uint64_t)kk
          * 11400714819323198485ull) >> 32;
        long slot = h & (cap - 1);
        while (hval[slot] >= 0 && hkey[slot] != kk)
          slot = (slot + 1) & (cap - 1);
        if (hval[slot] < 0) {
          if (nset * 2 > cap) {
            long ncap = cap * 2;
            int64_t *nk = malloc(sizeof(int64_t) * (size_t)ncap);
            int *nvl = malloc(sizeof(int) * (size_t)ncap);
            for (long j = 0; j < ncap; j++) nvl[j] = -1;
            for (long j = 0; j < cap; j++)
              if (hval[j] >= 0)
                hash_insert(nk, nvl, ncap, hkey[j], hval[j]);
            free(hkey); free(hval);
            hkey = nk; hval = nvl; cap = ncap;
            h = (unsigned long)((uint64_t)kk
              * 11400714819323198485ull) >> 32;
            slot = h & (cap - 1);
            while (hval[slot] >= 0 && hkey[slot] != kk)
              slot = (slot + 1) & (cap - 1);
          }
          hkey[slot] = kk; hval[slot] = 1; nset++;
        }
      }
    }
  }
  v_coords = caml_alloc(nset * 3, 0);
  long dst = 0;
  for (long i = 0; i < cap; i++) {
    if (hval[i] < 0) continue;
    int64_t k = hkey[i];
    Field(v_coords, dst++) = Val_long((long)(k >> 42) - 1048576);
    Field(v_coords, dst++) =
      Val_long((long)((k >> 21) & 2097151) - 1048576);
    Field(v_coords, dst++) = Val_long((long)(k & 2097151) - 1048576);
  }
  free(hkey); free(hval);
  CAMLreturn(v_coords);
}

/* caml_build_bvh : tris -> tri_bbox ->
   (bbox float array * left * right * count * order) */
typedef struct {
  const double *cent; const double *tbbox;
  double *bbox; int *left, *right, *count, *order;
  int nnodes;
} BvhBuild;
static void bvh_nth(BvhBuild *b, int start, int count, int axis,
                    int k) {
  int lo = start, hi = start + count - 1;
  while (lo < hi) {
    double pivot = b->cent[b->order[(lo + hi) / 2] * 3 + axis];
    int i = lo, j = hi;
    while (i <= j) {
      while (b->cent[b->order[i] * 3 + axis] < pivot) i++;
      while (b->cent[b->order[j] * 3 + axis] > pivot) j--;
      if (i <= j) {
        int tmp = b->order[i]; b->order[i] = b->order[j];
        b->order[j] = tmp; i++; j--;
      }
    }
    if (k <= j) hi = j;
    else if (k >= i) lo = i;
    else lo = hi;
  }
}
static int bvh_build_rec(BvhBuild *b, int start, int count) {
  int idx = b->nnodes++;
  int o = idx * 6;
  for (int ax = 0; ax < 3; ax++) {
    b->bbox[o+ax] = 1e30; b->bbox[o+ax+3] = -1e30;
  }
  for (int i = start; i < start + count; i++) {
    int tb = b->order[i] * 6;
    for (int ax = 0; ax < 3; ax++) {
      if (b->tbbox[tb+ax] < b->bbox[o+ax])
        b->bbox[o+ax] = b->tbbox[tb+ax];
      if (b->tbbox[tb+ax+3] > b->bbox[o+ax+3])
        b->bbox[o+ax+3] = b->tbbox[tb+ax+3];
    }
  }
  if (count <= 32) {
    b->left[idx] = -1;
    b->right[idx] = start; b->count[idx] = count;
  } else {
    double ex = b->bbox[o+3] - b->bbox[o];
    double ey = b->bbox[o+4] - b->bbox[o+1];
    double ez = b->bbox[o+5] - b->bbox[o+2];
    int axis = ex >= ey && ex >= ez ? 0 : ey >= ez ? 1 : 2;
    int half = count / 2;
    bvh_nth(b, start, count, axis, start + half);
    int left = bvh_build_rec(b, start, half);
    int right = bvh_build_rec(b, start + half, count - half);
    b->left[idx] = left; b->right[idx] = right; b->count[idx] = 0;
  }
  return idx;
}
CAMLprim value caml_build_bvh(value v_tris, value v_tbbox) {
  CAMLparam2(v_tris, v_tbbox);
  CAMLlocal5(v_bbox, v_left, v_right, v_count, v_order);
  CAMLlocal1(v_tuple);
  const double *tris = (const double *)v_tris;
  long n = Wosize_val(v_tris) / Double_wosize / 9;
  double *cent = malloc(sizeof(double) * 3 * (size_t)(n ? n : 1));
  for (long t = 0; t < n; t++)
    for (int a = 0; a < 3; a++)
      cent[t*3+a] = (tris[t*9+a] + tris[t*9+3+a]
                     + tris[t*9+6+a]) / 3;
  long cap = n / 8 + 16;
  BvhBuild b;
  b.cent = cent;
  b.tbbox = (const double *)v_tbbox;
  b.bbox = malloc(sizeof(double) * 6 * (size_t)cap);
  b.left = malloc(sizeof(int) * (size_t)cap);
  b.right = malloc(sizeof(int) * (size_t)cap);
  b.count = malloc(sizeof(int) * (size_t)cap);
  b.order = malloc(sizeof(int) * (size_t)(n ? n : 1));
  for (long i = 0; i < n; i++) b.order[i] = (int)i;
  b.nnodes = 0;
  if (n > 0) bvh_build_rec(&b, 0, (int)n);
  v_bbox = caml_alloc_float_array(cap * 6);
  memcpy((double *)v_bbox, b.bbox, sizeof(double) * 6 * cap);
  v_left = caml_alloc(cap, 0);
  v_right = caml_alloc(cap, 0);
  v_count = caml_alloc(cap, 0);
  for (long i = 0; i < cap; i++) {
    Field(v_left, i) = Val_int(b.left[i]);
    Field(v_right, i) = Val_int(b.right[i]);
    Field(v_count, i) = Val_int(b.count[i]);
  }
  v_order = caml_alloc(n, 0);
  for (long i = 0; i < n; i++) Field(v_order, i) = Val_int(b.order[i]);
  free(cent); free(b.bbox); free(b.left); free(b.right);
  free(b.count); free(b.order);
  v_tuple = caml_alloc_tuple(5);
  Field(v_tuple, 0) = v_bbox;
  Field(v_tuple, 1) = v_left;
  Field(v_tuple, 2) = v_right;
  Field(v_tuple, 3) = v_count;
  Field(v_tuple, 4) = v_order;
  CAMLreturn(v_tuple);
}
