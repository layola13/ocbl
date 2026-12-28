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
  float da = g_splats[*(const int *)pa].depth;
  float db = g_splats[*(const int *)pb].depth;
  return (da > db) - (da < db);
}

static void render_tile(int tile) {
  int tx = tile % g_tiles_x, ty = tile / g_tiles_x;
  int px0 = tx * 16, py0 = ty * 16;
  int px1 = px0 + 16 < g_w ? px0 + 16 : g_w;
  int py1 = py0 + 16 < g_h ? py0 + 16 : g_h;
  int start = g_tile_starts[tile];
  int count = g_tile_counts[tile];
  int *items = g_tile_items + start;
  qsort(items, (size_t)count, sizeof(int), cmp_depth);
  double tol = g_par[18];
  /* forward-splat into tile buffers: cost is sum of splat
     areas, not pixels x tile list length */
  float cr[256] = {0}, cg[256] = {0}, cb[256] = {0};
  float T[256];
  for (int i = 0; i < 256; i++) T[i] = 1.0f;
  for (int i = 0; i < count; i++) {
    const Splat *s = &g_splats[items[i]];
    int x0 = s->x0 > px0 ? s->x0 : px0;
    int x1 = s->x1 < px1 ? s->x1 : px1;
    int y0 = s->y0 > py0 ? s->y0 : py0;
    int y1 = s->y1 < py1 ? s->y1 : py1;
    for (int y = y0; y < y1; y++) {
      double dy = y + 0.5 - s->sy;
      int row = (y - py0) * 16;
      int pixrow = y * g_w;
      for (int x = x0; x < x1; x++) {
        int li = row + (x - px0);
        if (T[li] < 0.003f) continue;
        if (g_depth && s->depth > g_depth[pixrow + x] + tol)
          continue;
        double dx = x + 0.5 - s->sx;
        double power = -0.5 * (s->a * dx * dx + 2.0 * s->b * dx * dy
                               + s->c * dy * dy);
        if (power > 0) continue;
        double alpha = s->opacity * exp(power);
        if (alpha < 1.0 / 255.0) continue;
        if (alpha > 0.99) alpha = 0.99;
        double wgt = alpha * T[li];
        cr[li] += (float)(wgt * s->r);
        cg[li] += (float)(wgt * s->g);
        cb[li] += (float)(wgt * s->bl);
        T[li] *= (float)(1.0 - alpha);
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
  /* project */
  double right[3] = {g_par[3], g_par[4], g_par[5]};
  double up[3] = {g_par[6], g_par[7], g_par[8]};
  double fwd[3] = {g_par[9], g_par[10], g_par[11]};
  int ortho = g_par[13] > 0;
  double ppu = ortho ? g_h / g_par[13] : 0;
  int kept = 0;
  for (int i = 0; i < g_n; i++) {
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
    Splat *s = &g_splats[kept];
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
    kept++;
    for (int ty = s->y0 / 16; ty <= (s->y1 - 1) / 16; ty++)
      for (int tx = s->x0 / 16; tx <= (s->x1 - 1) / 16; tx++)
        g_tile_counts[ty * g_tiles_x + tx]++;
  }
  g_tile_starts = malloc(sizeof(int) * (size_t)ntiles);
  int total_items = 0;
  for (int t = 0; t < ntiles; t++) {
    g_tile_starts[t] = total_items;
    total_items += g_tile_counts[t];
  }
  g_tile_items = malloc(sizeof(int) * (size_t)(total_items > 0 ? total_items : 1));
  int *fill = calloc((size_t)ntiles, sizeof(int));
  for (int i = 0; i < kept; i++) {
    Splat *s = &g_splats[i];
    for (int ty = s->y0 / 16; ty <= (s->y1 - 1) / 16; ty++)
      for (int tx = s->x0 / 16; tx <= (s->x1 - 1) / 16; tx++) {
        int t = ty * g_tiles_x + tx;
        g_tile_items[g_tile_starts[t] + fill[t]++] = i;
      }
  }
  free(fill);
  g_next_tile = 0;
  int threads = (int)g_par[17];
  if (threads < 1) threads = 1;
  if (threads > 64) threads = 64;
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
