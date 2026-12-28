/* csgfit_kernel.c -- C hot loops for Implicit.csg_fit and
   prim-tree meshing.  The OCaml versions scanned the whole
   voxel grid / occupied set per sphere in interpreted-style
   loops (900 spheres ~93s); here: visual hull (parallel z
   slabs), chamfer, candidate evaluation (parallel over
   candidates, one pass for all 4 radii), apply add/sub,
   subtractive-box scans, silhouette score (parallel over
   views), and surface-nets meshing of a union-minus-prims
   tree (BVH-pruned SDF grid, parallel).  Arithmetic mirrors
   the OCaml formulas so greedy choices are unchanged. */
#include <math.h>
#include <string.h>
#include <stdlib.h>
#include <pthread.h>
#include <unistd.h>
#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>

static int nthreads(void) {
  long n = sysconf(_SC_NPROCESSORS_ONLN);
  if (n < 1) n = 1;
  if (n > 8) n = 8;
  return (int)n;
}

/* ---------- visual hull ---------- */
/* params: n cell half cx cy cz nv
   coefs per view: ca sa sb cb k ox oy ; dims per view w h
   masks concatenated bytes; hull bytes out; hull_list out */
typedef struct {
  int n, nv, z0, z1;
  double cell, half, cx, cy, cz;
  const double *coefs;
  const long *dims;
  const unsigned char *masks;
  const long *moff;
  unsigned char *hull;
} HullJob;

static void *hull_worker(void *vp) {
  HullJob *j = vp;
  int n = j->n;
  for (int z = j->z0; z < j->z1; z++) {
    double qz = j->cz - j->half + (z + 0.5) * j->cell - j->cz;
    for (int y = 0; y < n; y++) {
      double qy = j->cy - j->half + (y + 0.5) * j->cell - j->cy;
      for (int x = 0; x < n; x++) {
        double qx = j->cx - j->half + (x + 0.5) * j->cell - j->cx;
        int inside = 1;
        for (int vi = 0; vi < j->nv && inside; vi++) {
          const double *c = j->coefs + vi * 7;
          double ca = c[0], sa = c[1], sb = c[2], cb = c[3];
          double k = c[4], ox = c[5], oy = c[6];
          long w = j->dims[vi * 2], h = j->dims[vi * 2 + 1];
          int px = (int)floor((ca * qx - sa * qy) * k + ox);
          int py = (int)floor(oy - (sb * (sa * qx + ca * qy) + cb * qz) * k);
          if (px < 0 || px >= w || py < 0 || py >= h ||
              !j->masks[j->moff[vi] + py * w + px])
            inside = 0;
        }
        if (inside) j->hull[((long)z * n + y) * n + x] = 1;
      }
    }
  }
  return NULL;
}

CAMLprim value caml_csg_hull(value params, value coefs, value dims,
                             value masks, value hull, value hull_list) {
  CAMLparam5(params, coefs, dims, masks, hull);
  CAMLxparam1(hull_list);
  int n = (int)Double_field(params, 0);
  int nv = (int)Double_field(params, 6);
  long *moff = malloc(sizeof(long) * (nv > 0 ? nv : 1));
  long off = 0;
  for (int i = 0; i < nv; i++) {
    moff[i] = off;
    off += Long_val(Field(dims, i * 2)) * Long_val(Field(dims, i * 2 + 1));
  }
  long *dims_c = malloc(sizeof(long) * (nv > 0 ? nv * 2 : 1));
  for (int i = 0; i < nv * 2; i++) dims_c[i] = Long_val(Field(dims, i));
  int nt = nthreads();
  if (nt > n) nt = n;
  HullJob *jobs = malloc(sizeof(HullJob) * nt);
  pthread_t *th = malloc(sizeof(pthread_t) * nt);
  for (int t = 0; t < nt; t++) {
    HullJob *j = &jobs[t];
    j->n = n; j->nv = nv;
    j->z0 = n * t / nt; j->z1 = n * (t + 1) / nt;
    j->cell = Double_field(params, 1);
    j->half = Double_field(params, 2);
    j->cx = Double_field(params, 3);
    j->cy = Double_field(params, 4);
    j->cz = Double_field(params, 5);
    j->coefs = (const double *)coefs;
    j->dims = dims_c;
    j->masks = (const unsigned char *)String_val(masks);
    j->moff = moff;
    j->hull = (unsigned char *)String_val(hull);
    pthread_create(&th[t], NULL, hull_worker, j);
  }
  for (int t = 0; t < nt; t++) pthread_join(th[t], NULL);
  unsigned char *hb = (unsigned char *)String_val(hull);
  long total = (long)n * n * n, cnt = 0;
  for (long i = 0; i < total; i++)
    if (hb[i]) Store_field(hull_list, cnt++, Val_long(i));
  free(moff); free(dims_c); free(jobs); free(th);
  CAMLreturn(Val_long(cnt));
}
CAMLprim value caml_csg_hull_bc(value *argv, int argc) {
  (void)argc;
  return caml_csg_hull(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

/* ---------- chamfer distance ---------- */
/* params int array: n hull_count forward */
CAMLprim value caml_csg_chamfer(value hull_list, value dist, value params) {
  CAMLparam3(hull_list, dist, params);
  long n = Long_val(Field(params, 0));
  long hc = Long_val(Field(params, 1));
  int forward = (int)Long_val(Field(params, 2));
  double *d = (double *)dist;
  double dmax = 1.0;
  for (long jj = 0; jj < hc; jj++) {
    long i = Long_val(Field(hull_list, forward ? jj : hc - 1 - jj));
    long x = i % n, y = (i / n) % n, z = i / (n * n);
    double m = d[i];
    double v;
    v = (x == 0) ? 1.0 : d[i - 1] + 1.0; if (v < m) m = v;
    v = (x == n - 1) ? 1.0 : d[i + 1] + 1.0; if (v < m) m = v;
    v = (y == 0) ? 1.0 : d[i - n] + 1.0; if (v < m) m = v;
    v = (y == n - 1) ? 1.0 : d[i + n] + 1.0; if (v < m) m = v;
    v = (z == 0) ? 1.0 : d[i - n * n] + 1.0; if (v < m) m = v;
    v = (z == n - 1) ? 1.0 : d[i + n * n] + 1.0; if (v < m) m = v;
    d[i] = m;
    if (m > dmax && m < 1e5) dmax = m;
  }
  CAMLreturn(caml_copy_double(dmax));
}

/* ---------- candidate evaluation ---------- */
/* params: n cell half cx cy cz mode ncand, then per cand
   px py pz r0 r1 r2 r3.  out int array ncand*8: di0 do0...
   mode 0 = add (count unoccupied), 1 = sub (count occupied) */
typedef struct {
  int n, mode, c0, c1;
  double cell, half, cx, cy, cz;
  const double *params;
  const unsigned char *occ, *hull;
  long *out;
} EvalJob;

static int to_cell(double v, double half, double cell) {
  return (int)floor((v + half) / cell);
}

static void eval_one(EvalJob *j, int ci) {
  const double *p = j->params + 8 + ci * 7;
  double px = p[0], py = p[1], pz = p[2];
  double r2[4];
  for (int q = 0; q < 4; q++) r2[q] = p[3 + q] * p[3 + q];
  double rmax = p[6];
  int n = j->n;
  int x0 = to_cell(px - rmax - j->cx, j->half, j->cell);
  int x1 = to_cell(px + rmax - j->cx, j->half, j->cell);
  int y0 = to_cell(py - rmax - j->cy, j->half, j->cell);
  int y1 = to_cell(py + rmax - j->cy, j->half, j->cell);
  int z0 = to_cell(pz - rmax - j->cz, j->half, j->cell);
  int z1 = to_cell(pz + rmax - j->cz, j->half, j->cell);
  if (x0 < 0) x0 = 0; if (x1 > n - 1) x1 = n - 1;
  if (y0 < 0) y0 = 0; if (y1 > n - 1) y1 = n - 1;
  if (z0 < 0) z0 = 0; if (z1 > n - 1) z1 = n - 1;
  long di[4] = {0, 0, 0, 0}, do_[4] = {0, 0, 0, 0};
  for (int z = z0; z <= z1; z++) {
    double dz = j->cz - j->half + (z + 0.5) * j->cell - pz;
    for (int y = y0; y <= y1; y++) {
      double dy = j->cy - j->half + (y + 0.5) * j->cell - py;
      double dyz = dy * dy + dz * dz;
      if (dyz > r2[3]) continue;
      long base = ((long)z * n + y) * n;
      for (int x = x0; x <= x1; x++) {
        double dx = j->cx - j->half + (x + 0.5) * j->cell - px;
        double d2 = dx * dx + dyz;
        if (d2 > r2[3]) continue;
        long i = base + x;
        int occ = j->occ[i] != 0;
        if (j->mode == 0 ? occ : !occ) continue;
        int hull = j->hull[i] != 0;
        for (int q = 0; q < 4; q++) {
          if (d2 <= r2[q]) {
            do_[q]++;
            if (hull) di[q]++;
          }
        }
      }
    }
  }
  for (int q = 0; q < 4; q++) {
    j->out[ci * 8 + q * 2] = di[q];
    j->out[ci * 8 + q * 2 + 1] = do_[q];
  }
}

static void *eval_worker(void *vp) {
  EvalJob *j = vp;
  for (int ci = j->c0; ci < j->c1; ci++) eval_one(j, ci);
  return NULL;
}

CAMLprim value caml_csg_eval(value occ, value hull, value params, value out) {
  CAMLparam4(occ, hull, params, out);
  int ncand = (int)Double_field(params, 7);
  long *out_c = malloc(sizeof(long) * (ncand > 0 ? ncand * 8 : 1));
  int nt = nthreads();
  if (nt > ncand) nt = ncand > 0 ? ncand : 1;
  EvalJob *jobs = malloc(sizeof(EvalJob) * nt);
  pthread_t *th = malloc(sizeof(pthread_t) * nt);
  for (int t = 0; t < nt; t++) {
    EvalJob *j = &jobs[t];
    j->n = (int)Double_field(params, 0);
    j->cell = Double_field(params, 1);
    j->half = Double_field(params, 2);
    j->cx = Double_field(params, 3);
    j->cy = Double_field(params, 4);
    j->cz = Double_field(params, 5);
    j->mode = (int)Double_field(params, 6);
    j->c0 = ncand * t / nt; j->c1 = ncand * (t + 1) / nt;
    j->params = (const double *)params;
    j->occ = (const unsigned char *)String_val(occ);
    j->hull = (const unsigned char *)String_val(hull);
    j->out = out_c;
    pthread_create(&th[t], NULL, eval_worker, j);
  }
  for (int t = 0; t < nt; t++) pthread_join(th[t], NULL);
  for (int i = 0; i < ncand * 8; i++)
    Store_field(out, i, Val_long(out_c[i]));
  free(out_c); free(jobs); free(th);
  CAMLreturn(Val_unit);
}

/* ---------- apply add/sub sphere, apply victim list ---------- */
/* counts int array: unc_n occ_n inter occ_count (mutated)
   params: n cell half cx cy cz mode px py pz r
   mode 0 add sphere, 1 sub sphere, 2 sub victim list
   (victims int array, count = (long)params[10]) */
#define IGET(a, i) Long_val(((value *)(a))[(i)])
#define ISET(a, i, v) (((value *)(a))[(i)] = Val_long(v))

typedef struct {
  unsigned char *occ;
  const unsigned char *hull;
  value unc, unc_pos, occ_list, occ_pos;
  long unc_n, occ_n, inter, occ_count;
} Sets;

static void sets_remove(value arr, value pos, long *count, long i) {
  long p = IGET(pos, i);
  if (p >= 0) {
    (*count)--;
    long last = IGET(arr, *count);
    ISET(arr, p, last); ISET(pos, last, p); ISET(pos, i, -1);
  }
}
static void sets_add(value arr, value pos, long *count, long i) {
  ISET(arr, *count, i); ISET(pos, i, *count); (*count)++;
}
static void apply_sub_voxel(Sets *s, long i) {
  if (s->occ[i]) {
    s->occ[i] = 0;
    s->occ_count--;
    sets_remove(s->occ_list, s->occ_pos, &s->occ_n, i);
    if (s->hull[i]) {
      s->inter--;
      sets_add(s->unc, s->unc_pos, &s->unc_n, i);
    }
  }
}

CAMLprim value caml_csg_apply(value occ, value hull, value unc,
                              value unc_pos, value occ_list, value occ_pos,
                              value counts, value params, value victims) {
  CAMLparam5(occ, hull, unc, unc_pos, occ_list);
  CAMLxparam4(occ_pos, counts, params, victims);
  int n = (int)Double_field(params, 0);
  double cell = Double_field(params, 1), half = Double_field(params, 2);
  double cx = Double_field(params, 3), cy = Double_field(params, 4);
  double cz = Double_field(params, 5);
  int mode = (int)Double_field(params, 6);
  Sets s;
  s.occ = (unsigned char *)String_val(occ);
  s.hull = (const unsigned char *)String_val(hull);
  s.unc = unc; s.unc_pos = unc_pos;
  s.occ_list = occ_list; s.occ_pos = occ_pos;
  s.unc_n = IGET(counts, 0); s.occ_n = IGET(counts, 1);
  s.inter = IGET(counts, 2); s.occ_count = IGET(counts, 3);
  if (mode == 2) {
    long nv = (long)Double_field(params, 10);
    if (Double_field(params, 7) > 0) {
      for (long j = nv - 1; j >= 0; j--)
        apply_sub_voxel(&s, IGET(victims, j));
    } else {
      for (long j = 0; j < nv; j++)
        apply_sub_voxel(&s, IGET(victims, j));
    }
  } else {
    double px = Double_field(params, 7), py = Double_field(params, 8);
    double pz = Double_field(params, 9), r = Double_field(params, 10);
    double r2 = r * r;
    int x0 = to_cell(px - r - cx, half, cell);
    int x1 = to_cell(px + r - cx, half, cell);
    int y0 = to_cell(py - r - cy, half, cell);
    int y1 = to_cell(py + r - cy, half, cell);
    int z0 = to_cell(pz - r - cz, half, cell);
    int z1 = to_cell(pz + r - cz, half, cell);
    if (x0 < 0) x0 = 0; if (x1 > n - 1) x1 = n - 1;
    if (y0 < 0) y0 = 0; if (y1 > n - 1) y1 = n - 1;
    if (z0 < 0) z0 = 0; if (z1 > n - 1) z1 = n - 1;
    for (int z = z0; z <= z1; z++) {
      double dz = cz - half + (z + 0.5) * cell - pz;
      for (int y = y0; y <= y1; y++) {
        double dy = cy - half + (y + 0.5) * cell - py;
        double dyz = dy * dy + dz * dz;
        if (dyz > r2) continue;
        long base = ((long)z * n + y) * n;
        for (int x = x0; x <= x1; x++) {
          double dx = cx - half + (x + 0.5) * cell - px;
          if (dx * dx + dyz > r2) continue;
          long i = base + x;
          if (mode == 0) {
            if (!s.occ[i]) {
              s.occ[i] = 1;
              s.occ_count++;
              sets_add(s.occ_list, s.occ_pos, &s.occ_n, i);
              if (s.hull[i]) {
                s.inter++;
                sets_remove(s.unc, s.unc_pos, &s.unc_n, i);
              }
            }
          } else {
            apply_sub_voxel(&s, i);
          }
        }
      }
    }
  }
  ISET(counts, 0, s.unc_n); ISET(counts, 1, s.occ_n);
  ISET(counts, 2, s.inter); ISET(counts, 3, s.occ_count);
  CAMLreturn(Val_unit);
}
CAMLprim value caml_csg_apply_bc(value *argv, int argc) {
  (void)argc;
  return caml_csg_apply(argv[0], argv[1], argv[2], argv[3], argv[4],
                        argv[5], argv[6], argv[7], argv[8]);
}

/* ---------- subtractive box scans ---------- */
/* params: n cell half cx cy cz occ_n mode
   mode 0: excess bbox -> out_f[0..6] lo hi cnt
   mode 1: params[8..13] centre hext -> victims, out_i di do nv */
CAMLprim value caml_csg_box(value occ_list, value hull, value params,
                            value out_f, value victims, value out_i) {
  CAMLparam5(occ_list, hull, params, out_f, victims);
  CAMLxparam1(out_i);
  long n = (long)Double_field(params, 0);
  double cell = Double_field(params, 1), half = Double_field(params, 2);
  double cx = Double_field(params, 3), cy = Double_field(params, 4);
  double cz = Double_field(params, 5);
  long occ_n = (long)Double_field(params, 6);
  int mode = (int)Double_field(params, 7);
  const unsigned char *hb = (const unsigned char *)String_val(hull);
  if (mode == 0) {
    double lo[3] = {1e30, 1e30, 1e30}, hi[3] = {-1e30, -1e30, -1e30};
    long cnt = 0;
    for (long j = 0; j < occ_n; j++) {
      long i = IGET(occ_list, j);
      if (!hb[i]) {
        long x = i % n, y = (i / n) % n, z = i / (n * n);
        double q[3] = {cx - half + (x + 0.5) * cell,
                       cy - half + (y + 0.5) * cell,
                       cz - half + (z + 0.5) * cell};
        for (int a = 0; a < 3; a++) {
          if (q[a] < lo[a]) lo[a] = q[a];
          if (q[a] > hi[a]) hi[a] = q[a];
        }
        cnt++;
      }
    }
    double *of = (double *)out_f;
    of[0] = lo[0]; of[1] = lo[1]; of[2] = lo[2];
    of[3] = hi[0]; of[4] = hi[1]; of[5] = hi[2];
    of[6] = (double)cnt;
  } else {
    double cen[3], hex[3];
    for (int a = 0; a < 3; a++) {
      cen[a] = Double_field(params, 8 + a);
      hex[a] = Double_field(params, 11 + a);
    }
    long di = 0, do_ = 0, nv = 0;
    for (long j = 0; j < occ_n; j++) {
      long i = IGET(occ_list, j);
      long x = i % n, y = (i / n) % n, z = i / (n * n);
      double q[3] = {cx - half + (x + 0.5) * cell,
                     cy - half + (y + 0.5) * cell,
                     cz - half + (z + 0.5) * cell};
      if (fabs(q[0] - cen[0]) <= hex[0] &&
          fabs(q[1] - cen[1]) <= hex[1] &&
          fabs(q[2] - cen[2]) <= hex[2]) {
        do_++;
        if (hb[i]) di++;
        ISET(victims, nv++, i);
      }
    }
    ISET(out_i, 0, di); ISET(out_i, 1, do_); ISET(out_i, 2, nv);
  }
  CAMLreturn(Val_unit);
}
CAMLprim value caml_csg_box_bc(value *argv, int argc) {
  (void)argc;
  return caml_csg_box(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

/* ---------- silhouette score ---------- */
/* params: n cell half cx cy cz occ_n nviews ortho_h
   per view (10): ca sa sb cb scale tx ty w h rad
   masks concatenated; out int array nviews*2 inter union */
typedef struct {
  long n, occ_n;
  double cell, half, cx, cy, cz, ortho_h;
  const double *params;
  const unsigned char *masks;
  const long *moff;
  value occ_list;
  long *out;
  int v0, v1;
} ScoreJob;

static void *score_worker(void *vp) {
  ScoreJob *j = vp;
  long n = j->n;
  for (int vi = j->v0; vi < j->v1; vi++) {
    const double *p = j->params + 9 + vi * 10;
    double ca = p[0], sa = p[1], sb = p[2], cb = p[3];
    double oh = j->ortho_h * p[4], tx = p[5], ty = p[6];
    int w = (int)p[7], h = (int)p[8], rad = (int)p[9];
    unsigned char *rend = calloc((long)w * h, 1);
    for (long jj = 0; jj < j->occ_n; jj++) {
      long i = IGET(j->occ_list, jj);
      long x = i % n, y = (i / n) % n, z = i / (n * n);
      double qx = j->cx - j->half + (x + 0.5) * j->cell - j->cx;
      double qy = j->cy - j->half + (y + 0.5) * j->cell - j->cy;
      double qz = j->cz - j->half + (z + 0.5) * j->cell - j->cz;
      double x1 = ca * qx - sa * qy;
      double y1 = sa * qx + ca * qy;
      double z2 = sb * y1 + cb * qz;
      double px = (x1 + tx) / oh * h + w * 0.5;
      double py = h * 0.5 - (z2 + ty) / oh * h;
      int cxx = (int)px, cyy = (int)py;
      for (int dy = -rad; dy <= rad; dy++)
        for (int dx = -rad; dx <= rad; dx++) {
          int xx = cxx + dx, yy = cyy + dy;
          if (xx >= 0 && xx < w && yy >= 0 && yy < h)
            rend[yy * w + xx] = 1;
        }
    }
    long inter = 0, uni = 0;
    const unsigned char *mask = j->masks + j->moff[vi];
    for (long i = 0; i < (long)w * h; i++) {
      if (rend[i] && mask[i]) inter++;
      if (rend[i] || mask[i]) uni++;
    }
    free(rend);
    j->out[vi * 2] = inter;
    j->out[vi * 2 + 1] = uni;
  }
  return NULL;
}

CAMLprim value caml_csg_score(value occ_list, value masks,
                              value params, value out) {
  CAMLparam4(occ_list, masks, params, out);
  int nv = (int)Double_field(params, 7);
  long *moff = malloc(sizeof(long) * (nv > 0 ? nv : 1));
  long off = 0;
  for (int i = 0; i < nv; i++) {
    const double *p = (const double *)params + 9 + i * 10;
    moff[i] = off;
    off += (long)p[7] * (long)p[8];
  }
  long *out_c = malloc(sizeof(long) * (nv > 0 ? nv * 2 : 1));
  int nt = nthreads();
  if (nt > nv) nt = nv > 0 ? nv : 1;
  ScoreJob *jobs = malloc(sizeof(ScoreJob) * nt);
  pthread_t *th = malloc(sizeof(pthread_t) * nt);
  for (int t = 0; t < nt; t++) {
    ScoreJob *j = &jobs[t];
    j->n = (long)Double_field(params, 0);
    j->cell = Double_field(params, 1);
    j->half = Double_field(params, 2);
    j->cx = Double_field(params, 3);
    j->cy = Double_field(params, 4);
    j->cz = Double_field(params, 5);
    j->occ_n = (long)Double_field(params, 6);
    j->ortho_h = Double_field(params, 8);
    j->params = (const double *)params;
    j->masks = (const unsigned char *)String_val(masks);
    j->moff = moff;
    j->occ_list = occ_list;
    j->out = out_c;
    j->v0 = nv * t / nt; j->v1 = nv * (t + 1) / nt;
    pthread_create(&th[t], NULL, score_worker, j);
  }
  for (int t = 0; t < nt; t++) pthread_join(th[t], NULL);
  for (int i = 0; i < nv * 2; i++) ISET(out, i, out_c[i]);
  free(moff); free(out_c); free(jobs); free(th);
  CAMLreturn(Val_unit);
}

/* ---------- prim-tree meshing (surface nets) ---------- */
/* prim stride 8: type a b c d e f g
   0 sphere cxyz r | 1 box cxyz hxyz | 2 capsule axyz bxyz r
   3 ellipsoid cxyz rxyz
   params: nx ny nz ox oy oz cell nu ns
   returns (verts float array, faces int array) */
typedef struct {
  double lo[3], hi[3];
  int left, right, count; /* count>0 leaf: right=start */
} BNode;

static const double *g_prims;
static int g_axis;
static void prim_bbox(const double *p, double *lo, double *hi) {
  int t = (int)p[0];
  if (t == 0) {
    for (int a = 0; a < 3; a++) { lo[a] = p[1 + a] - p[4]; hi[a] = p[1 + a] + p[4]; }
  } else if (t == 1 || t == 3) {
    for (int a = 0; a < 3; a++) { lo[a] = p[1 + a] - p[4 + a]; hi[a] = p[1 + a] + p[4 + a]; }
  } else {
    for (int a = 0; a < 3; a++) {
      double mn = p[1 + a] < p[4 + a] ? p[1 + a] : p[4 + a];
      double mx = p[1 + a] > p[4 + a] ? p[1 + a] : p[4 + a];
      lo[a] = mn - p[7]; hi[a] = mx + p[7];
    }
  }
}
static int cmp_prim(const void *a, const void *b) {
  int ia = *(const int *)a, ib = *(const int *)b;
  double lo1[3], hi1[3], lo2[3], hi2[3];
  prim_bbox(g_prims + ia * 8, lo1, hi1);
  prim_bbox(g_prims + ib * 8, lo2, hi2);
  double ca = (lo1[g_axis] + hi1[g_axis]) * 0.5;
  double cb = (lo2[g_axis] + hi2[g_axis]) * 0.5;
  return ca < cb ? -1 : ca > cb ? 1 : 0;
}
static BNode *g_nodes;
static int g_nnodes;
static int bvh_build(int *order, int start, int count) {
  double lo[3] = {1e30, 1e30, 1e30}, hi[3] = {-1e30, -1e30, -1e30};
  for (int i = start; i < start + count; i++) {
    double l[3], h[3];
    prim_bbox(g_prims + order[i] * 8, l, h);
    for (int a = 0; a < 3; a++) {
      if (l[a] < lo[a]) lo[a] = l[a];
      if (h[a] > hi[a]) hi[a] = h[a];
    }
  }
  int idx = g_nnodes++;
  BNode *nd = &g_nodes[idx];
  for (int a = 0; a < 3; a++) { nd->lo[a] = lo[a]; nd->hi[a] = hi[a]; }
  nd->left = -1; nd->right = start; nd->count = count;
  if (count > 8) {
    double span[3] = {hi[0] - lo[0], hi[1] - lo[1], hi[2] - lo[2]};
    g_axis = span[0] >= span[1] && span[0] >= span[2] ? 0
             : span[1] >= span[2] ? 1 : 2;
    qsort(order + start, count, sizeof(int), cmp_prim);
    int half = count / 2;
    int left = bvh_build(order, start, half);
    int right = bvh_build(order, start + half, count - half);
    nd = &g_nodes[idx];
    nd->left = left; nd->right = right; nd->count = 0;
  }
  return idx;
}
static double prim_sdf(const double *p, double x, double y, double z) {
  int t = (int)p[0];
  if (t == 0) {
    double dx = x - p[1], dy = y - p[2], dz = z - p[3];
    return sqrt(dx * dx + dy * dy + dz * dz) - p[4];
  } else if (t == 1) {
    double dx = fabs(x - p[1]) - p[4];
    double dy = fabs(y - p[2]) - p[5];
    double dz = fabs(z - p[3]) - p[6];
    double ox = dx > 0 ? dx : 0, oy = dy > 0 ? dy : 0, oz = dz > 0 ? dz : 0;
    double m = dx > dy ? dx : dy; if (dz > m) m = dz;
    return sqrt(ox * ox + oy * oy + oz * oz) + (m < 0 ? m : 0);
  } else if (t == 2) {
    double abx = p[4] - p[1], aby = p[5] - p[2], abz = p[6] - p[3];
    double apx = x - p[1], apy = y - p[2], apz = z - p[3];
    double den = abx * abx + aby * aby + abz * abz;
    if (den < 1e-30) den = 1e-30;
    double tt = (apx * abx + apy * aby + apz * abz) / den;
    if (tt < 0) tt = 0; if (tt > 1) tt = 1;
    double dx = apx - tt * abx, dy = apy - tt * aby, dz = apz - tt * abz;
    return sqrt(dx * dx + dy * dy + dz * dz) - p[7];
  } else {
    double qx = (x - p[1]) / p[4], qy = (y - p[2]) / p[5], qz = (z - p[3]) / p[6];
    double k0 = sqrt(qx * qx + qy * qy + qz * qz);
    if (k0 < 1e-12) {
      double m = p[4] < p[5] ? p[4] : p[5];
      return -(m < p[6] ? m : p[6]);
    }
    double px = (x - p[1]) / (p[4] * p[4]);
    double py = (y - p[2]) / (p[5] * p[5]);
    double pz = (z - p[3]) / (p[6] * p[6]);
    double k1 = sqrt(px * px + py * py + pz * pz);
    return k0 * (k0 - 1) / k1;
  }
}
static double bbox_lb(const BNode *nd, double x, double y, double z) {
  double q[3] = {x, y, z}, s = 0;
  for (int a = 0; a < 3; a++) {
    double d = nd->lo[a] - q[a];
    double d2 = q[a] - nd->hi[a];
    if (d2 > d) d = d2;
    if (d < 0) d = 0;
    s += d * d;
  }
  return sqrt(s);
}

typedef struct {
  int nx, ny, nz, z0, z1, nu, ns;
  double ox, oy, oz, cell;
  const double *prims_u, *prims_s;
  const BNode *nodes;
  const int *order;
  double *grid;
} MeshJob;

static double mesh_sdf(MeshJob *j, double x, double y, double z) {
  double best = 1e30;
  if (j->nu > 0) {
    int stack[256], sp = 1;
    stack[0] = 0;
    while (sp > 0) {
      const BNode *nd = &j->nodes[stack[--sp]];
      if (bbox_lb(nd, x, y, z) < best) {
        if (nd->count > 0) {
          for (int i = nd->right; i < nd->right + nd->count; i++) {
            const double *p = j->prims_u + j->order[i] * 8;
            double lo[3], hi[3];
            prim_bbox(p, lo, hi);
            BNode tmp;
            for (int a = 0; a < 3; a++) { tmp.lo[a] = lo[a]; tmp.hi[a] = hi[a]; }
            if (bbox_lb(&tmp, x, y, z) < best) {
              double d = prim_sdf(p, x, y, z);
              if (d < best) best = d;
            }
          }
        } else {
          stack[sp++] = nd->left;
          stack[sp++] = nd->right;
        }
      }
    }
  }
  for (int i = 0; i < j->ns; i++) {
    double d = -prim_sdf(j->prims_s + i * 8, x, y, z);
    if (d > best) best = d;
  }
  return best;
}
static void *mesh_worker(void *vp) {
  MeshJob *j = vp;
  for (int z = j->z0; z < j->z1; z++)
    for (int y = 0; y < j->ny; y++)
      for (int x = 0; x < j->nx; x++)
        j->grid[((long)z * j->ny + y) * j->nx + x] =
          mesh_sdf(j, j->ox + x * j->cell, j->oy + y * j->cell,
                   j->oz + z * j->cell);
  return NULL;
}

CAMLprim value caml_csg_mesh(value prims_u, value prims_s, value params) {
  CAMLparam3(prims_u, prims_s, params);
  CAMLlocal3(verts_v, faces_v, pair);
  int nx = (int)Double_field(params, 0);
  int ny = (int)Double_field(params, 1);
  int nz = (int)Double_field(params, 2);
  double ox = Double_field(params, 3), oy = Double_field(params, 4);
  double oz = Double_field(params, 5), cell = Double_field(params, 6);
  int nu = (int)Double_field(params, 7);
  int ns = (int)Double_field(params, 8);
  long total = (long)nx * ny * nz;
  double *grid = malloc(sizeof(double) * (total > 0 ? total : 1));
  int *order = malloc(sizeof(int) * (nu > 0 ? nu : 1));
  for (int i = 0; i < nu; i++) order[i] = i;
  g_nodes = malloc(sizeof(BNode) * (2 * nu + 2));
  g_nnodes = 0;
  g_prims = (const double *)prims_u;
  if (nu > 0) bvh_build(order, 0, nu);
  int nt = nthreads();
  if (nt > nz) nt = nz > 0 ? nz : 1;
  MeshJob *jobs = malloc(sizeof(MeshJob) * nt);
  pthread_t *th = malloc(sizeof(pthread_t) * nt);
  for (int t = 0; t < nt; t++) {
    MeshJob *j = &jobs[t];
    j->nx = nx; j->ny = ny; j->nz = nz;
    j->z0 = nz * t / nt; j->z1 = nz * (t + 1) / nt;
    j->ox = ox; j->oy = oy; j->oz = oz; j->cell = cell;
    j->nu = nu; j->ns = ns;
    j->prims_u = (const double *)prims_u;
    j->prims_s = (const double *)prims_s;
    j->nodes = g_nodes;
    j->order = order;
    j->grid = grid;
    pthread_create(&th[t], NULL, mesh_worker, j);
  }
  for (int t = 0; t < nt; t++) pthread_join(th[t], NULL);
  /* surface nets, mirroring Sculpt.extract_mesh order */
  int cx = nx - 1, cy = ny - 1, cz = nz - 1;
  long nv = 0, nf = 0;
  double *verts = NULL;
  int *faces = NULL;
  if (cx >= 1 && cy >= 1 && cz >= 1) {
    long ncells = (long)cx * cy * cz;
    int *vid = malloc(sizeof(int) * ncells);
    for (long i = 0; i < ncells; i++) vid[i] = -1;
    long vcap = 1 << 16;
    verts = malloc(sizeof(double) * vcap * 3);
    static const int corners[8][3] = {{0,0,0},{1,0,0},{1,1,0},{0,1,0},
                                      {0,0,1},{1,0,1},{1,1,1},{0,1,1}};
    static const int edges[12][2] = {{0,1},{1,2},{2,3},{3,0},{4,5},{5,6},
                                     {6,7},{7,4},{0,4},{1,5},{2,6},{3,7}};
    for (int z = 0; z < cz; z++)
      for (int y = 0; y < cy; y++)
        for (int x = 0; x < cx; x++) {
          double vals[8];
          int inside = 0, outside = 0;
          for (int c = 0; c < 8; c++) {
            vals[c] = grid[((long)(z + corners[c][2]) * ny +
                            (y + corners[c][1])) * nx + (x + corners[c][0])];
            if (vals[c] < 0) inside = 1; else outside = 1;
          }
          if (inside && outside) {
            double sx = 0, sy = 0, sz = 0;
            int cnt = 0;
            for (int e = 0; e < 12; e++) {
              int a = edges[e][0], b = edges[e][1];
              double va = vals[a], vb = vals[b];
              if ((va < 0) != (vb < 0)) {
                double t = va / (va - vb);
                sx += (x + corners[a][0]) + t * (corners[b][0] - corners[a][0]);
                sy += (y + corners[a][1]) + t * (corners[b][1] - corners[a][1]);
                sz += (z + corners[a][2]) + t * (corners[b][2] - corners[a][2]);
                cnt++;
              }
            }
            if (nv >= vcap) {
              vcap *= 2;
              verts = realloc(verts, sizeof(double) * vcap * 3);
            }
            verts[nv * 3] = ox + (sx / cnt) * cell;
            verts[nv * 3 + 1] = oy + (sy / cnt) * cell;
            verts[nv * 3 + 2] = oz + (sz / cnt) * cell;
            vid[((long)z * cy + y) * cx + x] = (int)nv;
            nv++;
          }
        }
    long fcap = 1 << 16;
    faces = malloc(sizeof(int) * fcap * 3);
    /* quad macro via local function-like block */
    #define VID(xx, yy, zz) \
      (((xx) < 0 || (xx) >= cx || (yy) < 0 || (yy) >= cy || \
        (zz) < 0 || (zz) >= cz) ? -1 \
       : vid[((long)(zz) * cy + (yy)) * cx + (xx)])
    #define QUAD(a, b, c, d, flip) do { \
      int qa = (a), qb = (b), qc = (c), qd = (d); \
      if (qa >= 0 && qb >= 0 && qc >= 0 && qd >= 0) { \
        if (nf + 2 > fcap) { fcap *= 2; \
          faces = realloc(faces, sizeof(int) * fcap * 3); } \
        /* OCaml extract conses each tri then List.rev, which \
           reverses winding vs the quad call: match that. */ \
        if (flip) { \
          faces[nf*3] = qb; faces[nf*3+1] = qc; faces[nf*3+2] = qa; nf++; \
          faces[nf*3] = qc; faces[nf*3+1] = qd; faces[nf*3+2] = qa; nf++; \
        } else { \
          faces[nf*3] = qc; faces[nf*3+1] = qb; faces[nf*3+2] = qa; nf++; \
          faces[nf*3] = qd; faces[nf*3+1] = qc; faces[nf*3+2] = qa; nf++; \
        } \
      } \
    } while (0)
    #define G(xx, yy, zz) grid[((long)(zz) * ny + (yy)) * nx + (xx)]
    for (int z = 0; z < nz; z++)
      for (int y = 0; y < ny; y++)
        for (int x = 0; x < nx - 1; x++) {
          double a = G(x, y, z), b = G(x + 1, y, z);
          if ((a < 0) != (b < 0))
            QUAD(VID(x, y-1, z-1), VID(x, y, z-1), VID(x, y, z),
                 VID(x, y-1, z), a < 0);
        }
    for (int z = 0; z < nz; z++)
      for (int y = 0; y < ny - 1; y++)
        for (int x = 0; x < nx; x++) {
          double a = G(x, y, z), b = G(x, y + 1, z);
          if ((a < 0) != (b < 0))
            QUAD(VID(x-1, y, z-1), VID(x, y, z-1), VID(x, y, z),
                 VID(x-1, y, z), a >= 0);
        }
    for (int z = 0; z < nz - 1; z++)
      for (int y = 0; y < ny; y++)
        for (int x = 0; x < nx; x++) {
          double a = G(x, y, z), b = G(x, y, z + 1);
          if ((a < 0) != (b < 0))
            QUAD(VID(x-1, y-1, z), VID(x, y-1, z), VID(x, y, z),
                 VID(x-1, y, z), a < 0);
        }
    #undef VID
    #undef QUAD
    #undef G
    free(vid);
  }
  verts_v = caml_alloc_float_array(nv * 3);
  for (long i = 0; i < nv * 3; i++)
    Store_double_field(verts_v, i, verts[i]);
  faces_v = caml_alloc(nf * 3, 0);
  for (long i = 0; i < nf * 3; i++)
    ISET(faces_v, i, faces[i]);
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, verts_v);
  Store_field(pair, 1, faces_v);
  free(grid); free(order); free(g_nodes); free(jobs); free(th);
  free(verts); free(faces);
  CAMLreturn(pair);
}
