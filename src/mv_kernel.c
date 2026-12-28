/* mv_kernel.c -- multi-view rasteriser for ocbl.
   Silhouette + depth + interpolated normals for a triangle
   soup or indexed mesh, orthographic yaw/pitch camera matching
   Implicit.project/pixel_of.  One C pass replaces the OCaml
   per-triangle barycentric loop (441k tris x 16 views). */
#include <math.h>
#include <string.h>
#include <pthread.h>
#include <stdlib.h>
#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>

/* params: cx cy cz ca sa cb sb oh tx ty w h
   q = p - c; x1 = ca x - sa y; y1 = sa x + ca y;
   y2 = cb y1 - sb z; z2 = sb y1 + cb z;
   px = (x1+tx)/oh*h + w/2; py = h/2 - (z2+ty)/oh*h;
   depth = y2 (smaller is nearer the camera). */
typedef struct {
  double cx, cy, cz, ca, sa, cb, sb, oh, tx, ty;
  int w, h;
} Cam;

static void cam_init(Cam *c, value params) {
  c->cx = Double_field(params, 0); c->cy = Double_field(params, 1);
  c->cz = Double_field(params, 2); c->ca = Double_field(params, 3);
  c->sa = Double_field(params, 4); c->cb = Double_field(params, 5);
  c->sb = Double_field(params, 6); c->oh = Double_field(params, 7);
  c->tx = Double_field(params, 8); c->ty = Double_field(params, 9);
  c->w = (int)Double_field(params, 10);
  c->h = (int)Double_field(params, 11);
}

static void project(const Cam *c, double x, double y, double z,
                    double *px, double *py, double *dep) {
  double qx = x - c->cx, qy = y - c->cy, qz = z - c->cz;
  double x1 = c->ca * qx - c->sa * qy;
  double y1 = c->sa * qx + c->ca * qy;
  double y2 = c->cb * y1 - c->sb * qz;
  double z2 = c->sb * y1 + c->cb * qz;
  *px = (x1 + c->tx) / c->oh * c->h + c->w * 0.5;
  *py = c->h * 0.5 - (z2 + c->ty) / c->oh * c->h;
  *dep = y2;
}

/* rotate a direction into camera frame: x right, y up,
   z toward camera */
static void rot_dir(const Cam *c, double x, double y, double z,
                    double *ox, double *oy, double *oz) {
  double x1 = c->ca * x - c->sa * y;
  double y1 = c->sa * x + c->ca * y;
  double y2 = c->cb * y1 - c->sb * z;
  double z2 = c->sb * y1 + c->cb * z;
  *ox = x1; *oy = z2; *oz = -y2;
}

static void raster_tri(const Cam *c,
                       const double *P, const double *N,
                       unsigned char *mask, double *depth,
                       double *nrm) {
  double px[3], py[3], dep[3];
  for (int j = 0; j < 3; j++)
    project(c, P[j*3], P[j*3+1], P[j*3+2], &px[j], &py[j], &dep[j]);
  double minx = fmin(px[0], fmin(px[1], px[2]));
  double maxx = fmax(px[0], fmax(px[1], px[2]));
  double miny = fmin(py[0], fmin(py[1], py[2]));
  double maxy = fmax(py[0], fmax(py[1], py[2]));
  int x0 = (int)floor(minx), x1 = (int)ceil(maxx);
  int y0 = (int)floor(miny), y1 = (int)ceil(maxy);
  if (x0 < 0) x0 = 0; if (y0 < 0) y0 = 0;
  if (x1 > c->w - 1) x1 = c->w - 1;
  if (y1 > c->h - 1) y1 = c->h - 1;
  if (x0 > x1 || y0 > y1) return;
  double den = (py[1] - py[2]) * (px[0] - px[2])
             + (px[2] - px[1]) * (py[0] - py[2]);
  if (fabs(den) <= 1e-12) return;
  double iden = 1.0 / den;
  /* edge-function coefficients for barycentric a, b */
  double da_dx = (py[1] - py[2]) * iden, da_dy = (px[2] - px[1]) * iden;
  double db_dx = (py[2] - py[0]) * iden, db_dy = (px[0] - px[2]) * iden;
  double cn[9];
  if (N) for (int j = 0; j < 3; j++)
    rot_dir(c, N[j*3], N[j*3+1], N[j*3+2],
            &cn[j*3], &cn[j*3+1], &cn[j*3+2]);
  for (int y = y0; y <= y1; y++) {
    double fy = y + 0.5;
    double a = da_dx * (x0 + 0.5 - px[2]) + da_dy * (fy - py[2]);
    double b = db_dx * (x0 + 0.5 - px[2]) + db_dy * (fy - py[2]);
    unsigned char *mrow = mask + (size_t)y * c->w;
    double *drow = depth ? depth + (size_t)y * c->w : NULL;
    for (int x = x0; x <= x1; x++, a += da_dx, b += db_dx) {
      double cc = 1.0 - a - b;
      if (a < 0 || b < 0 || cc < 0) continue;
      if (!depth) { mrow[x] = 1; continue; }
      double d = a * dep[0] + b * dep[1] + cc * dep[2];
      if (d < drow[x]) {
        drow[x] = d;
        mrow[x] = 1;
        if (nrm && N) {
          double *o = nrm + ((size_t)y * c->w + x) * 3;
          for (int k = 0; k < 3; k++)
            o[k] = a * cn[k] + b * cn[3+k] + cc * cn[6+k];
        }
      }
    }
  }
}

/* caml_mv_raster_soup : float array -> float array -> bytes -> unit
   tris soup xyz, params, mask bytes (zeroed by caller) */
typedef struct {
  const Cam *c; const double *tris; unsigned char *mask;
  long t0, t1;
} SoupJob;
static void *soup_worker(void *arg) {
  SoupJob *j = arg;
  for (long t = j->t0; t < j->t1; t++)
    raster_tri(j->c, j->tris + t * 9, NULL, j->mask, NULL, NULL);
  return NULL;
}
CAMLprim value caml_mv_raster_soup(value tris, value params, value mask) {
  CAMLparam3(tris, params, mask);
  Cam c; cam_init(&c, params);
  long n = Wosize_val(tris) / Double_wosize / 9;
  unsigned char *m = (unsigned char *)Bytes_val(mask);
  const double *tp = (const double *)tris;
  int nth = 1;
  if (n >= 50000) {
    const char *e = getenv("OCBL_THREADS");
    nth = e ? atoi(e) : 4;
    if (nth < 1) nth = 1; if (nth > 16) nth = 16;
  }
  if (nth == 1) {
    SoupJob j = { &c, tp, m, 0, n };
    soup_worker(&j);
  } else {
    /* mask byte writes are idempotent (always 1) */
    pthread_t th[16]; SoupJob jobs[16]; int spawned[16] = {0};
    for (int i = 0; i < nth; i++) {
      jobs[i] = (SoupJob){ &c, tp, m, n * i / nth, n * (i + 1) / nth };
      if (pthread_create(&th[i], NULL, soup_worker, &jobs[i]) == 0)
        spawned[i] = 1;
      else soup_worker(&jobs[i]);
    }
    for (int i = 0; i < nth; i++)
      if (spawned[i]) pthread_join(th[i], NULL);
  }
  CAMLreturn(Val_unit);
}

/* caml_mv_raster_indexed : verts -> normals -> fidx -> foff ->
   params -> mask bytes -> depth float array -> nrm float array
   -> unit.  normals/nrm may be empty arrays. */
CAMLprim value caml_mv_raster_indexed(value verts, value normals,
                                      value fidx, value foff,
                                      value params, value mask,
                                      value depth, value nrm) {
  CAMLparam5(verts, normals, fidx, foff, params);
  CAMLxparam3(mask, depth, nrm);
  Cam c; cam_init(&c, params);
  long nf = Wosize_val(foff) - 1;
  int have_n = Wosize_val(normals) > 0 && Wosize_val(nrm) > 0;
  unsigned char *m = (unsigned char *)Bytes_val(mask);
  double *dep = (double *)depth;
  double *no = have_n ? (double *)nrm : NULL;
  for (long f = 0; f < nf; f++) {
    long s = Long_val(Field(foff, f));
    long e = Long_val(Field(foff, f + 1));
    if (e - s < 3) continue;
    long i0 = Long_val(Field(fidx, s));
    for (long j = s + 1; j + 1 < e; j++) {
      long idx[3] = { i0, Long_val(Field(fidx, j)),
                      Long_val(Field(fidx, j + 1)) };
      double P[9], N[9];
      for (int k = 0; k < 3; k++) {
        for (int a = 0; a < 3; a++) {
          P[k*3+a] = Double_field(verts, idx[k] * 3 + a);
          if (have_n) N[k*3+a] = Double_field(normals, idx[k] * 3 + a);
        }
      }
      raster_tri(&c, P, have_n ? N : NULL, m, dep, no);
    }
  }
  CAMLreturn(Val_unit);
}

/* caml_mv_normals : verts -> fidx -> foff -> normals (filled)
   angle-weighted vertex normals */
CAMLprim value caml_mv_normals(value verts, value fidx, value foff,
                               value normals) {
  CAMLparam4(verts, fidx, foff, normals);
  long nf = Wosize_val(foff) - 1;
  double *no = (double *)normals;
  long nv = Wosize_val(normals) / Double_wosize / 3;
  memset(no, 0, nv * 3 * sizeof(double));
  for (long f = 0; f < nf; f++) {
    long s = Long_val(Field(foff, f));
    long e = Long_val(Field(foff, f + 1));
    if (e - s < 3) continue;
    long i0 = Long_val(Field(fidx, s));
    for (long j = s + 1; j + 1 < e; j++) {
      long idx[3] = { i0, Long_val(Field(fidx, j)),
                      Long_val(Field(fidx, j + 1)) };
      double P[9];
      for (int k = 0; k < 3; k++)
        for (int a = 0; a < 3; a++)
          P[k*3+a] = Double_field(verts, idx[k] * 3 + a);
      double ux = P[3]-P[0], uy = P[4]-P[1], uz = P[5]-P[2];
      double vx = P[6]-P[0], vy = P[7]-P[1], vz = P[8]-P[2];
      double nx = uy*vz-uz*vy, ny = uz*vx-ux*vz, nz = ux*vy-uy*vx;
      double nl = sqrt(nx*nx+ny*ny+nz*nz);
      if (nl <= 0) continue;
      nx/=nl; ny/=nl; nz/=nl;
      for (int k = 0; k < 3; k++) {
        int a = k, b = (k+1)%3, d = (k+2)%3;
        double e1[3], e2[3];
        for (int q = 0; q < 3; q++) {
          e1[q] = P[b*3+q]-P[a*3+q];
          e2[q] = P[d*3+q]-P[a*3+q];
        }
        double l1 = sqrt(e1[0]*e1[0]+e1[1]*e1[1]+e1[2]*e1[2]);
        double l2 = sqrt(e2[0]*e2[0]+e2[1]*e2[1]+e2[2]*e2[2]);
        if (l1 <= 0 || l2 <= 0) continue;
        double cs = (e1[0]*e2[0]+e1[1]*e2[1]+e1[2]*e2[2])/(l1*l2);
        if (cs > 1) cs = 1; if (cs < -1) cs = -1;
        double ang = acos(cs);
        double *o = no + idx[k]*3;
        o[0] += nx*ang; o[1] += ny*ang; o[2] += nz*ang;
      }
    }
  }
  for (long i = 0; i < nv; i++) {
    double *o = no + i*3;
    double l = sqrt(o[0]*o[0]+o[1]*o[1]+o[2]*o[2]);
    if (l > 0) { o[0]/=l; o[1]/=l; o[2]/=l; }
  }
  CAMLreturn(Val_unit);
}

CAMLprim value caml_mv_raster_indexed_bc(value *argv, int argn) {
  (void)argn;
  return caml_mv_raster_indexed(argv[0], argv[1], argv[2], argv[3],
                                argv[4], argv[5], argv[6], argv[7]);
}

/* caml_mv_splat : points xyz -> params -> radius px -> mask */
CAMLprim value caml_mv_splat(value pts, value params, value radius,
                             value mask) {
  CAMLparam4(pts, params, radius, mask);
  Cam c; cam_init(&c, params);
  long n = Wosize_val(pts) / Double_wosize / 3;
  int r = (int)Double_val(radius);
  unsigned char *m = (unsigned char *)Bytes_val(mask);
  const double *pp = (const double *)pts;
  for (long i = 0; i < n; i++) {
    double px, py, dep;
    project(&c, pp[i*3], pp[i*3+1], pp[i*3+2], &px, &py, &dep);
    int cx = (int)floor(px), cy = (int)floor(py);
    for (int y = cy - r; y <= cy + r; y++) {
      if (y < 0 || y >= c.h) continue;
      unsigned char *row = m + (size_t)y * c.w;
      for (int x = cx - r; x <= cx + r; x++)
        if (x >= 0 && x < c.w) row[x] = 1;
    }
  }
  CAMLreturn(Val_unit);
}
