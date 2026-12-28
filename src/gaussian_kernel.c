/* gaussian_kernel.c -- CPU 3D Gaussian splat preview kernel.
   16x16 tiles, per-tile depth sort, front-to-back alpha
   compositing, transmittance early-out.  Tiles are
   independent, so the picture is identical for any thread
   count.  Workers never call the OCaml runtime: all inputs
   are flat arrays prepared by gaussian.ml.

   data stride 14 per gaussian:
     cx cy cz  sx sy sz (exp scale)  qw qx qy qz
     opacity (sigmoid)  r g b (linear)
   params:
     0..2 camera pos, 3..5 right, 6..8 up, 9..11 forward,
     12 focal px (perspective), 13 ortho height (0 = persp),
     14..16 background rgb, 17 thread count,
     18 hybrid depth tolerance
   img: RGBA bytes, w*h*4, prefilled with background/alpha 0
        (hybrid: mesh raster already written, alpha 255)
   depth: w*h forward depths, 1e30 = no mesh; length 0 = pure */
#include <math.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/bigarray.h>

typedef struct {
  float sx, sy, depth, a, b, c; /* screen centre, conic a b c */
  float opacity, r, g, bl;
  int x0, y0, x1, y1;
} Splat;

static const double *g_data;
static int g_n, g_w, g_h, g_tiles_x, g_tiles_y;
static double g_par[19];
static unsigned char *g_img;
static double *g_depth; /* NULL = pure */
static Splat *g_splats;
static int *g_tile_counts;   /* per tile, after binning */
static int *g_tile_starts;
static int *g_tile_items;    /* splat indices grouped by tile */
static volatile int g_next_tile;

static int cmp_depth(const void *pa, const void *pb) {
  int ia = *(const int *)pa, ib = *(const int *)pb;
  float da = g_splats[ia].depth;
  float db = g_splats[ib].depth;
  if (da != db) return (da > db) - (da < db);
  return (ia > ib) - (ia < ib);
}
static int *g_counts_by_thread;
static int g_threads;

static void render_tile(int tile) {
  int tx = tile % g_tiles_x, ty = tile / g_tiles_x;
  int px0 = tx * 16, py0 = ty * 16;
  int px1 = px0 + 16 < g_w ? px0 + 16 : g_w;
  int py1 = py0 + 16 < g_h ? py0 + 16 : g_h;
  int start = g_tile_starts[tile];
  int count = g_tile_counts[tile];
  int *items = g_tile_items + start;
  /* items arrive depth-sorted from the global sort */
  double tol = g_par[18];
  /* forward-splat into tile buffers: cost is sum of splat
     areas, not pixels x tile list length */
  float cr[256] = {0}, cg[256] = {0}, cb[256] = {0};
  float T[256];
  for (int i = 0; i < 256; i++) T[i] = 1.0f;
  int alive = (px1 - px0) * (py1 - py0);
  for (int i = 0; i < count && alive > 0; i++) {
    const Splat *s = &g_splats[items[i]];
    int x0 = s->x0 > px0 ? s->x0 : px0;
    int x1 = s->x1 < px1 ? s->x1 : px1;
    int y0 = s->y0 > py0 ? s->y0 : py0;
    int y1 = s->y1 < py1 ? s->y1 : py1;
    for (int y = y0; y < y1; y++) {
      float dy = (float)(y + 0.5 - s->sy);
      int row = (y - py0) * 16;
      int pixrow = y * g_w;
      /* q(dx) = a dx^2 + 2b dx dy + c dy^2, stepped in x */
      float dx0 = (float)(x0 + 0.5 - s->sx);
      float q = s->a * dx0 * dx0 + 2.0f * s->b * dx0 * dy
              + s->c * dy * dy;
      float dq = s->a * (2.0f * dx0 + 1.0f) + 2.0f * s->b * dy;
      for (int x = x0; x < x1; x++, q += dq, dq += 2.0f * s->a) {
        if (q > 16.0f) continue; /* alpha below 1/255 */
        int li = row + (x - px0);
        if (T[li] < 0.003f) continue;
        if (g_depth && s->depth > g_depth[pixrow + x] + tol)
          continue;
        float alpha = s->opacity * expf(-0.5f * q);
        if (alpha < 1.0f / 255.0f) continue;
        if (alpha > 0.99f) alpha = 0.99f;
        float wgt = alpha * T[li];
        cr[li] += wgt * s->r;
        cg[li] += wgt * s->g;
        cb[li] += wgt * s->bl;
        T[li] *= 1.0f - alpha;
        if (T[li] < 0.003f) alive--;
      }
    }
  }
  for (int y = py0; y < py1; y++) {
    for (int x = px0; x < px1; x++) {
      int li = (y - py0) * 16 + (x - px0);
      int pix = y * g_w + x;
      unsigned char *o = g_img + pix * 4;
      double r = cr[li], g = cg[li], b = cb[li], t = T[li];
      if (g_depth) {
        r += t * (o[0] / 255.0);
        g += t * (o[1] / 255.0);
        b += t * (o[2] / 255.0);
        o[0] = (unsigned char)(fmin(1.0, fmax(0.0, r)) * 255.0 + 0.5);
        o[1] = (unsigned char)(fmin(1.0, fmax(0.0, g)) * 255.0 + 0.5);
        o[2] = (unsigned char)(fmin(1.0, fmax(0.0, b)) * 255.0 + 0.5);
        if (o[3] < 255)
          o[3] = (unsigned char)(fmin(1.0, 1.0 - t) * 255.0 + 0.5);
      } else {
        r += t * g_par[14]; g += t * g_par[15]; b += t * g_par[16];
        o[0] = (unsigned char)(fmin(1.0, fmax(0.0, r)) * 255.0 + 0.5);
        o[1] = (unsigned char)(fmin(1.0, fmax(0.0, g)) * 255.0 + 0.5);
        o[2] = (unsigned char)(fmin(1.0, fmax(0.0, b)) * 255.0 + 0.5);
        o[3] = (unsigned char)(fmin(1.0, 1.0 - t) * 255.0 + 0.5);
      }
    }
  }
}

static void *worker(void *arg) {
  (void)arg;
  int total = g_tiles_x * g_tiles_y;
  for (;;) {
    int tile = __sync_fetch_and_add(&g_next_tile, 1);
    if (tile >= total) break;
    render_tile(tile);
  }
  return NULL;
}

static void *project_worker(void *arg) {
  int tid = (int)(long)arg;
  int ntiles = g_tiles_x * g_tiles_y;
  int *counts = g_counts_by_thread + tid * ntiles;
  double right[3] = {g_par[3], g_par[4], g_par[5]};
  double up[3] = {g_par[6], g_par[7], g_par[8]};
  double fwd[3] = {g_par[9], g_par[10], g_par[11]};
  int ortho = g_par[13] > 0;
  double ppu = ortho ? g_h / g_par[13] : 0;
  int i0 = (int)((long)g_n * tid / g_threads);
  int i1 = (int)((long)g_n * (tid + 1) / g_threads);
  for (int i = i0; i < i1; i++) {
    g_splats[i].x0 = 0; g_splats[i].x1 = 0;
    const double *d = g_data + i * 14;
    double rel[3] = {d[0] - g_par[0], d[1] - g_par[1], d[2] - g_par[2]};
    double xv = rel[0]*right[0] + rel[1]*right[1] + rel[2]*right[2];
    double yv = rel[0]*up[0] + rel[1]*up[1] + rel[2]*up[2];
    double zv = rel[0]*fwd[0] + rel[1]*fwd[1] + rel[2]*fwd[2];
    if (!ortho && zv < 1e-6) continue;
    double sx, sy, j00, j02, j11, j12;
    if (ortho) {
      sx = g_w * 0.5 + xv * ppu;
      sy = g_h * 0.5 - yv * ppu;
      j00 = ppu; j02 = 0; j11 = -ppu; j12 = 0;
    } else {
      double f = g_par[12];
      sx = g_w * 0.5 + f * xv / zv;
      sy = g_h * 0.5 - f * yv / zv;
      j00 = f / zv; j02 = -f * xv / (zv * zv);
      j11 = -f / zv; j12 = f * yv / (zv * zv);
    }
    /* rotation matrix from quaternion (w,x,y,z), columns are
       the local axes in world space */
    double qw = d[6], qx = d[7], qy = d[8], qz = d[9];
    double qn = sqrt(qw*qw + qx*qx + qy*qy + qz*qz);
    if (qn < 1e-12) continue;
    qw /= qn; qx /= qn; qy /= qn; qz /= qn;
    double R[3][3] = {
      {1-2*(qy*qy+qz*qz), 2*(qx*qy-qw*qz),   2*(qx*qz+qw*qy)},
      {2*(qx*qy+qw*qz),   1-2*(qx*qx+qz*qz), 2*(qy*qz-qw*qx)},
      {2*(qx*qz-qw*qy),   2*(qy*qz+qw*qx),   1-2*(qx*qx+qy*qy)}};
    /* Sigma = R diag(s^2) R^T, then view cov W Sigma W^T with
       W rows right/up/fwd: first M = W R, cov_view = M diag M^T */
    double W[3][3] = {{right[0], right[1], right[2]},
                      {up[0], up[1], up[2]},
                      {fwd[0], fwd[1], fwd[2]}};
    double M[3][3];
    for (int r = 0; r < 3; r++)
      for (int c = 0; c < 3; c++)
        M[r][c] = W[r][0]*R[0][c] + W[r][1]*R[1][c] + W[r][2]*R[2][c];
    double s2[3] = {d[3]*d[3], d[4]*d[4], d[5]*d[5]};
    double cv[3][3];
    for (int r = 0; r < 3; r++)
      for (int c = 0; c < 3; c++)
        cv[r][c] = M[r][0]*M[c][0]*s2[0] + M[r][1]*M[c][1]*s2[1]
                 + M[r][2]*M[c][2]*s2[2];
    /* screen cov = J cv J^T, J = [[j00,0,j02],[0,j11,j12]] */
    double a00 = j00*j00*cv[0][0] + 2*j00*j02*cv[0][2] + j02*j02*cv[2][2];
    double a01 = j00*j11*cv[0][1] + j00*j12*cv[0][2]
               + j02*j11*cv[1][2] + j02*j12*cv[2][2];
    double a11 = j11*j11*cv[1][1] + 2*j11*j12*cv[1][2] + j12*j12*cv[2][2];
    a00 += 0.3; a11 += 0.3; /* sub-pixel EWA filter */
    double det = a00 * a11 - a01 * a01;
    if (det <= 0) continue;
    double mid = 0.5 * (a00 + a11);
    double disc = sqrt(fmax(0.0, mid*mid - det));
    double radius = 3.0 * sqrt(mid + disc);
    if (radius < 0.5) radius = 0.5;
    Splat *s = &g_splats[i];
    s->sx = (float)sx; s->sy = (float)sy; s->depth = (float)zv;
    s->a = (float)(a11 / det); s->b = (float)(-a01 / det);
    s->c = (float)(a00 / det);
    s->opacity = (float)d[10];
    s->r = (float)d[11]; s->g = (float)d[12]; s->bl = (float)d[13];
    s->x0 = (int)floor(sx - radius); s->x1 = (int)ceil(sx + radius);
    s->y0 = (int)floor(sy - radius); s->y1 = (int)ceil(sy + radius);
    if (s->x1 <= 0 || s->y1 <= 0 || s->x0 >= g_w || s->y0 >= g_h)
      continue;
    if (s->x0 < 0) s->x0 = 0;
    if (s->y0 < 0) s->y0 = 0;
    if (s->x1 > g_w) s->x1 = g_w;
    if (s->y1 > g_h) s->y1 = g_h;
    for (int ty = s->y0 / 16; ty <= (s->y1 - 1) / 16; ty++)
      for (int tx = s->x0 / 16; tx <= (s->x1 - 1) / 16; tx++)
        counts[ty * g_tiles_x + tx]++;
  }
  return NULL;
}

CAMLprim value caml_gaussian_render(value vdata, value vpar,
                                    value vimg, value vdepth,
                                    value vw, value vh) {
  CAMLparam5(vdata, vpar, vimg, vdepth, vw);
  CAMLxparam1(vh);
  g_w = Int_val(vw); g_h = Int_val(vh);
  g_n = (int)(Wosize_val(vdata) / Double_wosize) / 14;
  g_data = (const double *)vdata;
  for (int i = 0; i < 19; i++) g_par[i] = Double_field(vpar, i);
  g_img = (unsigned char *)Bytes_val(vimg);
  int nd = (int)(Wosize_val(vdepth) / Double_wosize);
  g_depth = nd >= g_w * g_h ? (double *)vdepth : NULL;
  g_tiles_x = (g_w + 15) / 16;
  g_tiles_y = (g_h + 15) / 16;
  int ntiles = g_tiles_x * g_tiles_y;
  g_splats = malloc(sizeof(Splat) * (size_t)(g_n > 0 ? g_n : 1));
  g_tile_counts = calloc((size_t)ntiles, sizeof(int));
  g_threads = (int)g_par[17];
  if (g_threads < 1) g_threads = 1;
  if (g_threads > 64) g_threads = 64;
  g_counts_by_thread =
    calloc((size_t)g_threads * (size_t)ntiles, sizeof(int));
  /* project in parallel over static ranges; splat slot i
     stays gaussian i (x1 <= x0 marks culled), tile counts
     are per-thread and merged after, so the result is
     identical for any thread count */
  {
    pthread_t th[64];
    int made = 0;
    if (g_threads > 1) {
      for (int t = 0; t < g_threads; t++)
        if (pthread_create(&th[t], NULL, project_worker,
                           (void *)(long)t) == 0) made++;
        else break;
    }
    if (made < g_threads) {
      /* cover the ranges whose threads failed to start */
      for (int t = made; t < g_threads; t++)
        project_worker((void *)(long)t);
    }
    for (int t = 0; t < made; t++) pthread_join(th[t], NULL);
  }
  for (int t = 0; t < g_threads; t++)
    for (int tile = 0; tile < ntiles; tile++)
      g_tile_counts[tile] +=
        g_counts_by_thread[t * ntiles + tile];
  free(g_counts_by_thread);
  /* global depth sort once; tile lists filled in this
     order arrive sorted, no per-tile qsort */
  int *order = malloc(sizeof(int) * (size_t)(g_n > 0 ? g_n : 1));
  int kept = 0;
  for (int i = 0; i < g_n; i++)
    if (g_splats[i].x1 > g_splats[i].x0) order[kept++] = i;
  qsort(order, (size_t)kept, sizeof(int), cmp_depth);
  g_tile_starts = malloc(sizeof(int) * (size_t)ntiles);
  int total_items = 0;
  for (int t = 0; t < ntiles; t++) {
    g_tile_starts[t] = total_items;
    total_items += g_tile_counts[t];
  }
  g_tile_items = malloc(sizeof(int) * (size_t)(total_items > 0 ? total_items : 1));
  int *fill = calloc((size_t)ntiles, sizeof(int));
  for (int oi = 0; oi < kept; oi++) {
    int i = order[oi];
    Splat *s = &g_splats[i];
    for (int ty = s->y0 / 16; ty <= (s->y1 - 1) / 16; ty++)
      for (int tx = s->x0 / 16; tx <= (s->x1 - 1) / 16; tx++) {
        int t = ty * g_tiles_x + tx;
        g_tile_items[g_tile_starts[t] + fill[t]++] = i;
      }
  }
  free(fill); free(order);
  g_next_tile = 0;
  int threads = g_threads;
  if (threads == 1) {
    worker(NULL);
  } else {
    pthread_t th[64];
    int made = 0;
    for (int i = 0; i < threads; i++)
      if (pthread_create(&th[i], NULL, worker, NULL) == 0) made++;
      else break;
    if (made == 0) worker(NULL);
    for (int i = 0; i < made; i++) pthread_join(th[i], NULL);
  }
  free(g_splats); free(g_tile_counts);
  free(g_tile_starts); free(g_tile_items);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_gaussian_render_bc(value *argv, int argc) {
  (void)argc;
  return caml_gaussian_render(argv[0], argv[1], argv[2], argv[3],
                              argv[4], argv[5]);
}

/* linear bytes -> sRGB bytes in place (RGB only), LUT.
   Phase 1 did this as an OCaml per-pixel loop. */
CAMLprim value caml_gaussian_srgb(value vimg) {
  CAMLparam1(vimg);
  static unsigned char lut[256];
  static int ready = 0;
  if (!ready) {
    for (int i = 0; i < 256; i++) {
      double x = i / 255.0;
      double s = x <= 0.0031308 ? 12.92 * x
                 : 1.055 * pow(x, 1.0 / 2.4) - 0.055;
      lut[i] = (unsigned char)(s * 255.0 + 0.5);
    }
    ready = 1;
  }
  unsigned char *img = (unsigned char *)Bytes_val(vimg);
  size_t n = caml_string_length(vimg);
  for (size_t i = 0; i + 3 < n; i += 4) {
    img[i] = lut[img[i]];
    img[i + 1] = lut[img[i + 1]];
    img[i + 2] = lut[img[i + 2]];
  }
  CAMLreturn(Val_unit);
}

/* flat-shaded mesh raster with depth (mesh/hybrid preview
   baseline).  Same projection, lambert shade and
   barycentric arithmetic as the phase-1 OCaml loop. */
CAMLprim value caml_gaussian_raster(value vverts, value vfaces,
                                    value vcolours, value vpar,
                                    value vimg, value vdepth,
                                    value vw, value vh) {
  CAMLparam5(vverts, vfaces, vcolours, vpar, vimg);
  CAMLxparam3(vdepth, vw, vh);
  const double *verts = (const double *)vverts;
  /* No colours requests a triangle ID + forward-depth pass.
     The OCaml caller supplies a zeroed image in both modes. */
  const int ids = Wosize_val(vcolours) == 0;
  const double *colours = (const double *)vcolours;
  double par[19];
  for (int i = 0; i < 19; i++) par[i] = Double_field(vpar, i);
  unsigned char *img = (unsigned char *)Bytes_val(vimg);
  double *depth = (double *)vdepth;
  int w = Int_val(vw), h = Int_val(vh);
  int nt = (int)(Wosize_val(vfaces) / 3);
  unsigned char bg_r = (unsigned char)
    (fmin(1.0, fmax(0.0, par[14])) * 255.0 + 0.5);
  unsigned char bg_g = (unsigned char)
    (fmin(1.0, fmax(0.0, par[15])) * 255.0 + 0.5);
  unsigned char bg_b = (unsigned char)
    (fmin(1.0, fmax(0.0, par[16])) * 255.0 + 0.5);
  if (!ids) for (int p = 0; p < w * h; p++) {
    img[p * 4] = bg_r; img[p * 4 + 1] = bg_g;
    img[p * 4 + 2] = bg_b; img[p * 4 + 3] = 0;
  }
  int ortho = par[13] > 0;
  double ppu = ortho ? h / par[13] : 0;
  for (int ti = 0; ti < nt; ti++) {
    double sx[3], sy[3], sz[3], wp[3][3];
    for (int k = 0; k < 3; k++) {
      int vi = (int)Long_val(Field(vfaces, ti * 3 + k));
      double rel[3] = {verts[vi * 3] - par[0],
                       verts[vi * 3 + 1] - par[1],
                       verts[vi * 3 + 2] - par[2]};
      wp[k][0] = verts[vi * 3]; wp[k][1] = verts[vi * 3 + 1];
      wp[k][2] = verts[vi * 3 + 2];
      double xv = rel[0]*par[3] + rel[1]*par[4] + rel[2]*par[5];
      double yv = rel[0]*par[6] + rel[1]*par[7] + rel[2]*par[8];
      double zv = rel[0]*par[9] + rel[1]*par[10] + rel[2]*par[11];
      sz[k] = zv;
      if (ortho) {
        sx[k] = w * 0.5 + xv * ppu;
        sy[k] = h * 0.5 - yv * ppu;
      } else {
        sx[k] = w * 0.5 + par[12] * xv / zv;
        sy[k] = h * 0.5 - par[12] * yv / zv;
      }
    }
    if (!ortho && (sz[0] <= 1e-6 || sz[1] <= 1e-6 || sz[2] <= 1e-6))
      continue;
    unsigned char r = 0, g = 0, b = 0;
    if (!ids) {
      double e1[3] = {wp[1][0]-wp[0][0], wp[1][1]-wp[0][1],
                      wp[1][2]-wp[0][2]};
      double e2[3] = {wp[2][0]-wp[0][0], wp[2][1]-wp[0][1],
                      wp[2][2]-wp[0][2]};
      double nrm[3] = {e1[1]*e2[2]-e1[2]*e2[1],
                       e1[2]*e2[0]-e1[0]*e2[2],
                       e1[0]*e2[1]-e1[1]*e2[0]};
      double nl = sqrt(nrm[0]*nrm[0] + nrm[1]*nrm[1] + nrm[2]*nrm[2]);
      double ndot = nl > 0
        ? fabs((nrm[0]*par[9] + nrm[1]*par[10] + nrm[2]*par[11]) / nl)
        : 0;
      double shade = 0.35 + 0.65 * ndot;
      r = (unsigned char)
        (fmin(1.0, fmax(0.0, colours[ti*3] * shade)) * 255.0 + 0.5);
      g = (unsigned char)
        (fmin(1.0, fmax(0.0, colours[ti*3+1] * shade)) * 255.0 + 0.5);
      b = (unsigned char)
        (fmin(1.0, fmax(0.0, colours[ti*3+2] * shade)) * 255.0 + 0.5);
    }
    double mnx = fmin(sx[0], fmin(sx[1], sx[2]));
    double mxx = fmax(sx[0], fmax(sx[1], sx[2]));
    double mny = fmin(sy[0], fmin(sy[1], sy[2]));
    double mxy = fmax(sy[0], fmax(sy[1], sy[2]));
    if (mxx < 0 || mxy < 0 || mnx >= w || mny >= h) continue;
    int x0 = (int)floor(fmax(0.0, mnx));
    int x1 = (int)ceil(fmin(w - 1.0, mxx));
    int y0 = (int)floor(fmax(0.0, mny));
    int y1 = (int)ceil(fmin(h - 1.0, mxy));
    double den = (sy[1]-sy[2]) * (sx[0]-sx[2])
               + (sx[2]-sx[1]) * (sy[0]-sy[2]);
    if (fabs(den) <= 1e-12) continue;
    for (int y = y0; y <= y1; y++) {
      for (int x = x0; x <= x1; x++) {
        double px = x + 0.5, py = y + 0.5;
        double w0 = ((sy[1]-sy[2]) * (px-sx[2])
                     + (sx[2]-sx[1]) * (py-sy[2])) / den;
        double w1 = ((sy[2]-sy[0]) * (px-sx[2])
                     + (sx[0]-sx[2]) * (py-sy[2])) / den;
        double w2 = 1.0 - w0 - w1;
        if (w0 >= 0 && w1 >= 0 && w2 >= 0) {
          double z = (ids && !ortho)
                   ? 1.0 / (w0/sz[0] + w1/sz[1] + w2/sz[2])
                   : w0*sz[0] + w1*sz[1] + w2*sz[2];
          int pix = y * w + x;
          if (z < depth[pix]) {
            depth[pix] = z;
            if (ids) {
              uint32_t id = (uint32_t)ti + 1;
              memcpy(img + pix*4, &id, sizeof(id));
            } else {
              img[pix*4] = r; img[pix*4+1] = g;
              img[pix*4+2] = b; img[pix*4+3] = 255;
            }
          }
        }
      }
    }
  }
  CAMLreturn(Val_unit);
}

CAMLprim value caml_gaussian_raster_bc(value *argv, int argc) {
  (void)argc;
  return caml_gaussian_raster(argv[0], argv[1], argv[2], argv[3],
                              argv[4], argv[5], argv[6], argv[7]);
}

/* ---- multi-view colour optimisation (phase 3) ----
   Rendering is linear in the SH coefficients:
     pixel = sum_i w_i * colour_i(dir) + T_final * bg,
     w_i = alpha_i * T_before_i,
     colour_i = max(0, 0.5 + sum_j basis_j(dir) * coef_ij)
   Geometry/opacity are fixed (known-geometry colour fit),
   so one forward tile pass plus a second pass replaying
   the same transmittance evolution gives the exact
   gradient of MSE wrt every coefficient.  Gradients land
   in per-thread slices (no atomics, deterministic sum in
   OCaml).  coef layout: n * 3 * P, channel-major per
   gaussian, P = (degree+1)^2, coef[..0] = f_dc.
   par as render, par[18] = 1 for eval-only (loss, no grad).
   Returns MSE over w*h*3 in linear RGB. */
static const double *g_coef;
static double *g_grad;      /* threads * n * 3 * P */
static const double *g_ref; /* w*h*3 linear */
static int g_P;
static float *g_opt_colour; /* n*3, clamped */
static float *g_opt_basis;  /* n*P */
static char *g_opt_live;    /* n*3, raw colour > 0 */
static double *g_opt_loss;  /* per tile */
/* projected-splat cache: geometry/cameras are fixed across
   optimisation rounds, only coefficients change, so the
   projection + tile binning per view is built once.
   Keyed by data pointer + geometry checksum + camera +
   size; 16 entries LRU (one per view in practice). */
typedef struct {
  const double *data; double sum1, sum2;
  double par[14]; int w, h, n;
  Splat *splats; int *tile_counts, *tile_starts, *tile_items;
  long last_use;
} OptCache;
static OptCache g_opt_cache[16];
static long g_opt_clock;

static void opt_tile(int tile, int tid) {
  int tx = tile % g_tiles_x, ty = tile / g_tiles_x;
  int px0 = tx * 16, py0 = ty * 16;
  int px1 = px0 + 16 < g_w ? px0 + 16 : g_w;
  int py1 = py0 + 16 < g_h ? py0 + 16 : g_h;
  int start = g_tile_starts[tile];
  int count = g_tile_counts[tile];
  int *items = g_tile_items + start;
  float cr[256] = {0}, cg[256] = {0}, cb[256] = {0};
  float T[256];
  for (int i = 0; i < 256; i++) T[i] = 1.0f;
  int alive = (px1 - px0) * (py1 - py0);
  for (int i = 0; i < count && alive > 0; i++) {
    const Splat *s = &g_splats[items[i]];
    int x0 = s->x0 > px0 ? s->x0 : px0;
    int x1 = s->x1 < px1 ? s->x1 : px1;
    int y0 = s->y0 > py0 ? s->y0 : py0;
    int y1 = s->y1 < py1 ? s->y1 : py1;
    const float *col = g_opt_colour + items[i] * 3;
    for (int y = y0; y < y1; y++) {
      float dy = (float)(y + 0.5 - s->sy);
      int row = (y - py0) * 16;
      float dx0 = (float)(x0 + 0.5 - s->sx);
      float q = s->a * dx0 * dx0 + 2.0f * s->b * dx0 * dy
              + s->c * dy * dy;
      float dq = s->a * (2.0f * dx0 + 1.0f) + 2.0f * s->b * dy;
      for (int x = x0; x < x1; x++, q += dq, dq += 2.0f * s->a) {
        if (q > 16.0f) continue;
        int li = row + (x - px0);
        if (T[li] < 0.003f) continue;
        float alpha = s->opacity * expf(-0.5f * q);
        if (alpha < 1.0f / 255.0f) continue;
        if (alpha > 0.99f) alpha = 0.99f;
        float wgt = alpha * T[li];
        cr[li] += wgt * col[0];
        cg[li] += wgt * col[1];
        cb[li] += wgt * col[2];
        T[li] *= 1.0f - alpha;
        if (T[li] < 0.003f) alive--;
      }
    }
  }
  float dr[256], dg[256], db[256];
  double loss = 0;
  double scale = 2.0 / ((double)g_w * g_h * 3.0);
  for (int y = py0; y < py1; y++) {
    for (int x = px0; x < px1; x++) {
      int li = (y - py0) * 16 + (x - px0);
      int pix = y * g_w + x;
      double pr = cr[li] + T[li] * g_par[14];
      double pg = cg[li] + T[li] * g_par[15];
      double pb = cb[li] + T[li] * g_par[16];
      double er = pr - g_ref[pix * 3];
      double eg = pg - g_ref[pix * 3 + 1];
      double eb = pb - g_ref[pix * 3 + 2];
      loss += er * er + eg * eg + eb * eb;
      dr[li] = (float)(er * scale);
      dg[li] = (float)(eg * scale);
      db[li] = (float)(eb * scale);
    }
  }
  g_opt_loss[tile] = loss / ((double)g_w * g_h * 3.0);
  if (g_par[18] > 0.5) return; /* eval only */
  /* backward: replay transmittance in the same order */
  for (int i = 0; i < 256; i++) T[i] = 1.0f;
  alive = (px1 - px0) * (py1 - py0);
  double *grad = g_grad + (size_t)tid * g_n * 3 * g_P;
  for (int i = 0; i < count && alive > 0; i++) {
    int gi = items[i];
    const Splat *s = &g_splats[gi];
    int x0 = s->x0 > px0 ? s->x0 : px0;
    int x1 = s->x1 < px1 ? s->x1 : px1;
    int y0 = s->y0 > py0 ? s->y0 : py0;
    int y1 = s->y1 < py1 ? s->y1 : py1;
    double acc[3] = {0, 0, 0};
    for (int y = y0; y < y1; y++) {
      float dy = (float)(y + 0.5 - s->sy);
      int row = (y - py0) * 16;
      float dx0 = (float)(x0 + 0.5 - s->sx);
      float q = s->a * dx0 * dx0 + 2.0f * s->b * dx0 * dy
              + s->c * dy * dy;
      float dq = s->a * (2.0f * dx0 + 1.0f) + 2.0f * s->b * dy;
      for (int x = x0; x < x1; x++, q += dq, dq += 2.0f * s->a) {
        if (q > 16.0f) continue;
        int li = row + (x - px0);
        if (T[li] < 0.003f) continue;
        float alpha = s->opacity * expf(-0.5f * q);
        if (alpha < 1.0f / 255.0f) continue;
        if (alpha > 0.99f) alpha = 0.99f;
        float wgt = alpha * T[li];
        acc[0] += wgt * dr[li];
        acc[1] += wgt * dg[li];
        acc[2] += wgt * db[li];
        T[li] *= 1.0f - alpha;
        if (T[li] < 0.003f) alive--;
      }
    }
    const float *basis = g_opt_basis + gi * g_P;
    for (int k = 0; k < 3; k++) {
      if (!g_opt_live[gi * 3 + k] || acc[k] == 0) continue;
      double *gr = grad + ((size_t)gi * 3 + k) * g_P;
      for (int j = 0; j < g_P; j++) gr[j] += acc[k] * basis[j];
    }
  }
}

static void *opt_worker(void *arg) {
  int tid = (int)(long)arg;
  int total = g_tiles_x * g_tiles_y;
  for (;;) {
    int tile = __sync_fetch_and_add(&g_next_tile, 1);
    if (tile >= total) break;
    opt_tile(tile, tid);
  }
  return NULL;
}

/* SH basis for view direction (centre - camera), same
   constants as gaussian.ml colour_sh; basis[0] = sh0. */
static void sh_basis(double x, double y, double z, int P,
                     float *basis) {
  basis[0] = 0.28209479177387814f;
  if (P >= 4) {
    basis[1] = (float)(-0.4886025119029199 * y);
    basis[2] = (float)(0.4886025119029199 * z);
    basis[3] = (float)(-0.4886025119029199 * x);
  }
  if (P >= 9) {
    basis[4] = (float)(1.0925484305920792 * x * y);
    basis[5] = (float)(-1.0925484305920792 * y * z);
    basis[6] = (float)(0.31539156525252005
                       * (2.0 * z * z - x * x - y * y));
    basis[7] = (float)(-1.0925484305920792 * x * z);
    basis[8] = (float)(0.5462742152960396 * (x * x - y * y));
  }
  if (P >= 16) {
    basis[9] = (float)(-0.5900435899266435 * y
                       * (3.0 * x * x - y * y));
    basis[10] = (float)(2.890611442640554 * x * y * z);
    basis[11] = (float)(-0.4570457994644658 * y
                        * (4.0 * z * z - x * x - y * y));
    basis[12] = (float)(0.3731763325901154 * z
                        * (2.0 * z * z - 3.0 * x * x - 3.0 * y * y));
    basis[13] = (float)(-0.4570457994644658 * x
                        * (4.0 * z * z - x * x - y * y));
    basis[14] = (float)(1.445305721320277 * z * (x * x - y * y));
    basis[15] = (float)(-0.5900435899266435 * x
                        * (x * x - 3.0 * y * y));
  }
}

CAMLprim value caml_gaussian_optimize(value vdata, value vcoef,
                                      value vgrad, value vref,
                                      value vpar, value vw,
                                      value vh) {
  CAMLparam5(vdata, vcoef, vgrad, vref, vpar);
  CAMLxparam2(vw, vh);
  g_w = Int_val(vw); g_h = Int_val(vh);
  g_n = (int)(Wosize_val(vdata) / Double_wosize) / 14;
  g_data = (const double *)vdata;
  g_coef = (const double *)vcoef;
  g_grad = (double *)vgrad;
  g_ref = (const double *)vref;
  g_P = g_n > 0
    ? (int)(Wosize_val(vcoef) / Double_wosize) / (g_n * 3) : 1;
  for (int i = 0; i < 19; i++) g_par[i] = Double_field(vpar, i);
  g_depth = NULL;
  g_tiles_x = (g_w + 15) / 16;
  g_tiles_y = (g_h + 15) / 16;
  int ntiles = g_tiles_x * g_tiles_y;
  g_threads = (int)g_par[17];
  if (g_threads < 1) g_threads = 1;
  if (g_threads > 64) g_threads = 64;
  double sum1 = 0, sum2 = 0;
  for (int i = 0; i < g_n; i++) {
    const double *d = g_data + i * 14;
    sum1 += d[0] * 1.1 + d[1] * 2.3 + d[2] * 3.7 + d[10];
    sum2 += d[3] * 0.7 + d[4] * 1.9 + d[5] * 2.9
          + d[6] + d[7] * 3.1 + d[8] * 5.3 + d[9] * 7.7;
  }
  OptCache *slot = NULL;
  for (int i = 0; i < 16; i++) {
    OptCache *c = &g_opt_cache[i];
    if (c->splats && c->data == g_data && c->sum1 == sum1
        && c->sum2 == sum2 && c->w == g_w && c->h == g_h
        && c->n == g_n
        && memcmp(c->par, g_par, sizeof(double) * 14) == 0) {
      slot = c; break;
    }
  }
  if (!slot) {
    slot = &g_opt_cache[0];
    for (int i = 0; i < 16; i++)
      if (!g_opt_cache[i].splats
          || g_opt_cache[i].last_use < slot->last_use)
        slot = &g_opt_cache[i];
    free(slot->splats); free(slot->tile_counts);
    free(slot->tile_starts); free(slot->tile_items);
    memset(slot, 0, sizeof(*slot));
    g_splats = malloc(sizeof(Splat) * (size_t)(g_n > 0 ? g_n : 1));
    g_tile_counts = calloc((size_t)ntiles, sizeof(int));
    g_counts_by_thread =
      calloc((size_t)g_threads * (size_t)ntiles, sizeof(int));
    {
      pthread_t th[64];
      int made = 0;
      if (g_threads > 1) {
        for (int t = 0; t < g_threads; t++)
          if (pthread_create(&th[t], NULL, project_worker,
                             (void *)(long)t) == 0) made++;
          else break;
      }
      if (made < g_threads)
        for (int t = made; t < g_threads; t++)
          project_worker((void *)(long)t);
      for (int t = 0; t < made; t++) pthread_join(th[t], NULL);
    }
    for (int t = 0; t < g_threads; t++)
      for (int tile = 0; tile < ntiles; tile++)
        g_tile_counts[tile] += g_counts_by_thread[t * ntiles + tile];
    free(g_counts_by_thread);
    int *order = malloc(sizeof(int) * (size_t)(g_n > 0 ? g_n : 1));
    int kept = 0;
    for (int i = 0; i < g_n; i++)
      if (g_splats[i].x1 > g_splats[i].x0) order[kept++] = i;
    qsort(order, (size_t)kept, sizeof(int), cmp_depth);
    g_tile_starts = malloc(sizeof(int) * (size_t)ntiles);
    int total_items = 0;
    for (int t = 0; t < ntiles; t++) {
      g_tile_starts[t] = total_items;
      total_items += g_tile_counts[t];
    }
    g_tile_items = malloc(sizeof(int)
                          * (size_t)(total_items > 0 ? total_items : 1));
    int *fill = calloc((size_t)ntiles, sizeof(int));
    for (int oi = 0; oi < kept; oi++) {
      int i = order[oi];
      Splat *sp = &g_splats[i];
      for (int ty = sp->y0 / 16; ty <= (sp->y1 - 1) / 16; ty++)
        for (int tx = sp->x0 / 16; tx <= (sp->x1 - 1) / 16; tx++) {
          int t = ty * g_tiles_x + tx;
          g_tile_items[g_tile_starts[t] + fill[t]++] = i;
        }
    }
    free(fill); free(order);
    slot->data = g_data; slot->sum1 = sum1; slot->sum2 = sum2;
    memcpy(slot->par, g_par, sizeof(double) * 14);
    slot->w = g_w; slot->h = g_h; slot->n = g_n;
    slot->splats = g_splats; slot->tile_counts = g_tile_counts;
    slot->tile_starts = g_tile_starts;
    slot->tile_items = g_tile_items;
  }
  slot->last_use = ++g_opt_clock;
  g_splats = slot->splats; g_tile_counts = slot->tile_counts;
  g_tile_starts = slot->tile_starts;
  g_tile_items = slot->tile_items;
  /* per-gaussian colour + basis for this camera */
  g_opt_colour = malloc(sizeof(float) * (size_t)(g_n > 0 ? g_n * 3 : 1));
  g_opt_basis = malloc(sizeof(float) * (size_t)(g_n > 0 ? g_n * g_P : 1));
  g_opt_live = malloc((size_t)(g_n > 0 ? g_n * 3 : 1));
  for (int i = 0; i < g_n; i++) {
    const double *d = g_data + i * 14;
    double dx = d[0] - g_par[0], dy = d[1] - g_par[1],
           dz = d[2] - g_par[2];
    double n = sqrt(dx*dx + dy*dy + dz*dz);
    if (n < 1e-12) { dx = 0; dy = 0; dz = 1; n = 1; }
    float *basis = g_opt_basis + i * g_P;
    sh_basis(dx / n, dy / n, dz / n, g_P, basis);
    for (int k = 0; k < 3; k++) {
      const double *cf = g_coef + ((size_t)i * 3 + k) * g_P;
      double acc = 0;
      for (int j = 0; j < g_P; j++) acc += basis[j] * cf[j];
      double raw = 0.5 + acc;
      g_opt_live[i * 3 + k] = raw > 0;
      g_opt_colour[i * 3 + k] = (float)(raw > 0 ? raw : 0);
    }
  }
  g_opt_loss = calloc((size_t)ntiles, sizeof(double));
  g_next_tile = 0;
  if (g_threads == 1) {
    opt_worker(NULL);
  } else {
    pthread_t th[64];
    int made = 0;
    for (int i = 0; i < g_threads; i++)
      if (pthread_create(&th[i], NULL, opt_worker,
                         (void *)(long)i) == 0) made++;
      else break;
    if (made == 0) opt_worker(NULL);
    /* ranges of unstarted threads: their tiles still get
       picked up by the shared counter, but gradient slice
       indices stay within the allocated thread count */
    for (int i = 0; i < made; i++) pthread_join(th[i], NULL);
    if (made < g_threads && made > 0) {
      /* counter exhausted by started workers; nothing left */
    }
  }
  double loss = 0;
  for (int t = 0; t < ntiles; t++) loss += g_opt_loss[t];
  /* splats/tiles belong to the cache, not freed here */
  free(g_opt_colour); free(g_opt_basis); free(g_opt_live);
  free(g_opt_loss);
  CAMLreturn(caml_copy_double(loss));
}

CAMLprim value caml_gaussian_optimize_bc(value *argv, int argc) {
  (void)argc;
  return caml_gaussian_optimize(argv[0], argv[1], argv[2], argv[3],
                                argv[4], argv[5], argv[6]);
}
