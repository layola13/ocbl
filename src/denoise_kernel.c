/* denoise_kernel.c -- SIMD hot kernel for the denoiser in
 * src/render.ml (upstream denoise_prep/denoise_pass).
 *
 * Why: the OCaml scalar NLM pass is the fixed cost of a render
 * (measured 640x480, spp1: ~11-13s of denoise vs 0.58s oracle).
 * This kernel: 0.67s single-threaded for the full denoise()
 * (synthetic 640x480 buffers, loaded 1.5-CPU-quota VM; scalar C
 * 2.5s, OCaml scalar 13.6s, same buffers), bit-identical output;
 * fork row workers still apply on top.
 * Six passes x 25 taps x 3 apart() evaluations (colour dmap +
 * albedo/normal guides), each apart carrying a double division,
 * over v3-record arrays with per-tap-pixel ref allocation. This
 * stub does the same arithmetic in C over flat planar buffers:
 * AVX-512/AVX double lanes (8/4 pixels) for tap interiors,
 * scalar C
 * for the borders and as the no-AVX fallback. Algorithm,
 * tap order, patch order and accumulation order are unchanged.
 *
 * ------------------------------------------------------------------
 * OCaml interface (declared in render.ml)
 *
 *   external denoise_prep_c :
 *     float array -> float array -> float array -> int array -> unit
 *     = "caml_denoise_prep"
 *   (* col var more params; col planar 3 planes (x,y,z each w*h),
 *      var/more w*h, params = [|w; h|]. Firefly prep, in place on
 *      col/var exactly like the OCaml loop (neighbours above/left
 *      are already-updated values -- sequential on purpose). *)
 *   external denoise_pp_c :
 *     float array -> float array -> int -> unit = "caml_denoise_pp"
 *   (* planar p, pp out, n: pp.(i) = |p_i|^2, exact apart() term;
 *      guides are constant across passes, so render.ml computes
 *      pp_alb/pp_nrm once and passes them to every pass *)
 *   external denoise_pass_c :
 *     float array -> float array -> float array -> float array ->
 *     float array -> float array -> float array -> float array ->
 *     float array -> int array -> unit
 *     = "caml_denoise_pass_bc" "caml_denoise_pass"
 *   (* cur var alb nrm avar nvar pp_alb pp_nrm out params;
 *      cur/alb/nrm planar
 *      3 planes, var/avar/nvar one plane, out 4 planes of
 *      nrows*w (x,y,z,ovar for rows y0..y0+nrows-1),
 *      params = [|w; h; step; y0; nrows|]. One NLM pass over a
 *      contiguous row block, so render.ml's fork_rows Blocks
 *      workers each call it on their block (buffers are inherited
 *      copy-on-write; only out/accumulators are written). *)
 *
 * Build wiring (build.sh, next to bvh_kernel.c -- both places):
 *   cp src/*.ml src/bvh_kernel.c src/denoise_kernel.c "$stage/"
 *   ... render.ml ... bvh_kernel.c denoise_kernel.c -cclib -lm
 * Keep -ccopt -ffp-contract=off (already in build.sh): the scalar
 * path must not contract mul+add into FMA. The AVX path uses
 * explicit mul/add intrinsics only, never FMA, for the same
 * reason. No -mavx flag needed: AVX code is in target-attributed
 * functions behind a runtime CPUID check (AVX+OSXSAVE+XCR0 ymm),
 * like bvh_kernel.c. DENOISE_KERNEL_FORCE=scalar forces the
 * scalar C path (differential debugging).
 *
 * ------------------------------------------------------------------
 * Exactness: bit-identical to the OCaml implementation for all
 * finite inputs. Every expression below mirrors the OCaml
 * operation order (apart_s, patch sum, guide scaling, f^4*ky,
 * accumulation over taps in ty/tx order, final 1/max(wsum,1e-30)
 * normalisation); divisions are IEEE divsd/divpd; min/max use
 * compare+blend so they match OCaml's polymorphic min/max
 * (a<=b ? a : b / a>=b ? a : b) including NaN and signed zero.
 * The one deliberate non-identity: none in the pass. In prep,
 * sqrt/exp-free arithmetic is identical; clamp/max/min as above.
 * NaN/Inf inputs propagate through the same formulas but lane
 * min/max were still matched, so results should agree there too;
 * only finite inputs are claimed.
 *
 * Guide apart (alb/nrm) is constant across the six passes:
 * steps 1 and 2 run twice, so render.ml passes a 25-tap guide
 * cache (raw max(sa,sn) per tap/pixel, 61MB per step at
 * 640x480) filled on the albedo pass and reused on the colour
 * pass; values are bit-identical.  apart() symmetry (opposite
 * taps share a shifted dmap) remains unexploited.
 * Remaining per-tap cost is dominated by the 3 apart divisions;
 * a reciprocal approximation would break bit-identity. The m>=4
 * early-out already skips the guide divisions where the weight
 * is exactly zero. Fork workers marshal each pass chunk back
 * (unchanged from the OCaml version); on a CPU-quota VM that can
 * make nw>1 slower than nw=1.
 */

#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <pthread.h>

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>

#if defined(__x86_64__) || defined(__i386__)
#define DENOISE_X86 1
#include <immintrin.h>
#include <cpuid.h>
#else
#define DENOISE_X86 0
#endif

/* ------------------------------------------------------------- dispatch */

static int level_cached = -1;

/* 0 = scalar C, 1 = AVX (4 double lanes), 2 = AVX-512F (8 lanes).
 * DENOISE_KERNEL_FORCE=scalar|avx caps the level (debugging). */
static int simd_level(void) {
  if (level_cached >= 0) return level_cached;
  int level = 0;
#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
  unsigned int eax, ebx, ecx, edx;
  if (__get_cpuid(1, &eax, &ebx, &ecx, &edx)) {
    int osxsave = (ecx >> 27) & 1;
    int avx = (ecx >> 28) & 1;
    unsigned int xcr0_lo = 0;
    if (osxsave) {
      unsigned int xcr0_hi;
      __asm__ volatile("xgetbv" : "=a"(xcr0_lo), "=d"(xcr0_hi) : "c"(0));
    }
    if (avx && (xcr0_lo & 0x6) == 0x6) {
      level = 1;
      unsigned int b7, a7, c7, d7;
      if (__get_cpuid_max(0, NULL) >= 7
          && (xcr0_lo & 0xe6) == 0xe6) {
        __cpuid_count(7, 0, a7, b7, c7, d7);
        if ((b7 >> 16) & 1) level = 2; /* AVX512F */
      }
    }
  }
#endif
  const char *force = getenv("DENOISE_KERNEL_FORCE");
  if (force && strcmp(force, "scalar") == 0) level = 0;
  else if (force && strcmp(force, "avx") == 0 && level > 1) level = 1;
  level_cached = level;
  return level;
}

/* ------------------------------------------------------------- scalar core */

/* OCaml apart_s, identical arithmetic/order. */
static inline double apart_s(double px, double py, double pz,
                             double qx, double qy, double qz,
                             double vp, double vq,
                             double k, double rel, double least) {
  double ex = px - qx, ey = py - qy, ez = pz - qz;
  double mn = vp <= vq ? vp : vq;
  return (ex * ex + ey * ey + ez * ez - vp - mn)
       / (k * (vp + vq)
          + rel * ((px * px + py * py + pz * pz)
                   + (qx * qx + qy * qy + qz * qz))
          + least);
}

typedef struct {
  const double *cur, *var, *alb, *nrm, *avar, *nvar;
  const double *pp_cur, *pp_alb, *pp_nrm; /* |p|^2 per pixel, exact */
  double *sums;   /* 3 planes, nrows*w */
  double *wsums, *vsums;
  double *dmap;   /* (yhi-ylo+1)*w for the current row band */
  int w, h, step, y0, nrows, ylo, yhi;
  int by0, bnrows; /* current band (subset of rows), for cache */
  double *guide;   /* 24 tap planes of raw max(sa,sn), or NULL */
  int guide_mode;  /* 0 none, 1 fill, 2 use */
  int tap;         /* current tap index ty*5+tx */
} pass_ctx;

/* apart with |p|^2,|q|^2 supplied: identical value, fewer muls. */
static inline double apart_pp(double px, double py, double pz,
                              double qx, double qy, double qz,
                              double pp, double qq,
                              double vp, double vq,
                              double k, double rel, double least) {
  double ex = px - qx, ey = py - qy, ez = pz - qz;
  double mn = vp <= vq ? vp : vq;
  return (ex * ex + ey * ey + ez * ez - vp - mn)
       / (k * (vp + vq) + rel * (pp + qq) + least);
}

/* One tap (ox,oy,ky) at pixel (x,y), scalar; centre tap included.
 * Mirrors the OCaml inner body exactly. */
static inline void tap_pixel_scalar(const pass_ctx *c, int x, int y,
                                    int ox, int oy, double ky, int centre) {
  int w = c->w, h = c->h;
  int nx = x + ox, ny = y + oy;
  if (nx < 0 || nx >= w || ny < 0 || ny >= h) return;
  int n = w * h;
  int i = y * w + x, j = ny * w + nx;
  int li = (y - c->y0) * w + x;
  double g;
  if (centre) {
    g = ky;
  } else {
    double m = 0.0;
    int cnt = 0;
    for (int py = -1; py <= 1; py++) {
      for (int px = -1; px <= 1; px++) {
        int ax = x + px, ay = y + py;
        int bx = nx + px, by = ny + py;
        if (ax >= 0 && ax < w && ay >= 0 && ay < h
            && bx >= 0 && bx < w && by >= 0 && by < h) {
          m += c->dmap[(ay - c->ylo) * w + ax];
          cnt++;
        }
      }
    }
    m = m / (double)(cnt > 1 ? cnt : 1);
    if (m >= 4.0 && c->guide_mode != 1) return;
    /* f = max(1-0.25*max(sg,m),0) = 0 when m>=4, g = 0:
     * accumulators unchanged (finite inputs).  Fill mode still
     * computes+stores the guide: the skip pattern depends on
     * cur/var, which differ between the fill and use passes. */
    double sg;
    if (c->guide_mode == 2) {
      sg = c->guide[(size_t)c->tap * n + i];
    } else {
      double sa = apart_pp(c->alb[i], c->alb[n + i], c->alb[2 * n + i],
                           c->alb[j], c->alb[n + j], c->alb[2 * n + j],
                           c->pp_alb[i], c->pp_alb[j],
                           c->avar[i], c->avar[j], 1.2, 0.0, 0.006);
      double sn = apart_pp(c->nrm[i], c->nrm[n + i], c->nrm[2 * n + i],
                           c->nrm[j], c->nrm[n + j], c->nrm[2 * n + j],
                           c->pp_nrm[i], c->pp_nrm[j],
                           c->nvar[i], c->nvar[j], 1.2, 0.0, 0.036);
      sg = sa >= sn ? sa : sn;
      if (c->guide_mode == 1)
        c->guide[(size_t)c->tap * n + i] = sg;
    }
    if (m >= 4.0) return;
    double cx = c->cur[i], cy = c->cur[n + i], cz = c->cur[2 * n + i];
    double l = 1e-4 + (cx * cx + cy * cy + cz * cz);
    sg = sg * (l / (l + 5.0 * c->var[i]));
    double mx = sg >= m ? sg : m;
    double f = 1.0 - 0.25 * mx;
    f = f >= 0.0 ? f : 0.0;
    f = f * f;
    g = f * f * ky;
  }
  int rn = c->nrows * w;
  c->sums[li] += c->cur[j] * g;
  c->sums[rn + li] += c->cur[n + j] * g;
  c->sums[2 * rn + li] += c->cur[2 * n + j] * g;
  c->wsums[li] += g;
  c->vsums[li] += c->var[j] * g * g;
}

static void dmap_scalar(const pass_ctx *c, int ox, int oy) {
  int w = c->w, h = c->h, n = w * h;
  for (int y = c->ylo; y <= c->yhi; y++) {
    int ny = y + oy;
    double *row = c->dmap + (y - c->ylo) * w;
    if (ny < 0 || ny >= h) continue; /* row stays 0 */
    for (int x = 0; x < w; x++) {
      int nx = x + ox;
      if (nx < 0 || nx >= w) continue;
      int i = y * w + x, j = ny * w + nx;
      row[x] = apart_pp(c->cur[i], c->cur[n + i], c->cur[2 * n + i],
                        c->cur[j], c->cur[n + j], c->cur[2 * n + j],
                        c->pp_cur[i], c->pp_cur[j],
                        c->var[i], c->var[j], 0.5, 2e-4, 3e-6);
    }
  }
}

#define BAND_ROWS 16
static const double kernel5[5] = {0.0625, 0.25, 0.375, 0.25, 0.0625};

static void pass_scalar(pass_ctx *c) {
  for (int ty = 0; ty < 5; ty++) {
    for (int tx = 0; tx < 5; tx++) {
      c->tap = ty * 5 + tx;
      int ox = (tx - 2) * c->step, oy = (ty - 2) * c->step;
      double ky = kernel5[tx] * kernel5[ty];
      int centre = (tx == 2 && ty == 2);
      if (!centre) {
        memset(c->dmap, 0,
               (size_t)(c->yhi - c->ylo + 1) * (size_t)c->w * sizeof(double));
        dmap_scalar(c, ox, oy);
      }
      for (int ri = 0; ri < c->bnrows; ri++) {
        int y = c->by0 + ri;
        for (int x = 0; x < c->w; x++)
          tap_pixel_scalar(c, x, y, ox, oy, ky, centre);
      }
    }
  }
}

/* out planes have stride orn, this block starts at ooff;
 * sums planes have stride rn = nrows*w (thread-local) */
static void finish_scalar(const pass_ctx *c, double *out,
                          int orn, int ooff, double *ovar) {
  int rn = c->nrows * c->w;
  for (int i = 0; i < rn; i++) {
    double ws = c->wsums[i];
    double r = 1.0 / (ws >= 1e-30 ? ws : 1e-30);
    out[ooff + i] = c->sums[i] * r;
    out[orn + ooff + i] = c->sums[rn + i] * r;
    out[2 * orn + ooff + i] = c->sums[2 * rn + i] * r;
    (ovar ? ovar : out + 3 * orn)[ooff + i] = c->vsums[i] * r * r;
  }
}

/* ------------------------------------------------------------- AVX core */

#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
#define TARGET_AVX __attribute__((target("avx")))

/* OCaml min/max semantics: a<=b?a:b / a>=b?a:b, lane-wise. */
TARGET_AVX static inline __m256d vmin_ocaml(__m256d a, __m256d b) {
  __m256d mask = _mm256_cmp_pd(a, b, _CMP_LE_OQ);
  return _mm256_blendv_pd(b, a, mask);
}
TARGET_AVX static inline __m256d vmax_ocaml(__m256d a, __m256d b) {
  __m256d mask = _mm256_cmp_pd(a, b, _CMP_GE_OQ);
  return _mm256_blendv_pd(b, a, mask);
}

TARGET_AVX static inline __m256d apart_v(
    __m256d px, __m256d py, __m256d pz,
    __m256d qx, __m256d qy, __m256d qz,
    __m256d pp, __m256d qq,
    __m256d vp, __m256d vq,
    __m256d k, __m256d rel, __m256d least) {
  __m256d ex = _mm256_sub_pd(px, qx);
  __m256d ey = _mm256_sub_pd(py, qy);
  __m256d ez = _mm256_sub_pd(pz, qz);
  __m256d num = _mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(ex, ex), _mm256_mul_pd(ey, ey)),
      _mm256_mul_pd(ez, ez));
  num = _mm256_sub_pd(_mm256_sub_pd(num, vp), vmin_ocaml(vp, vq));
  __m256d den = _mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(k, _mm256_add_pd(vp, vq)),
                    _mm256_mul_pd(rel, _mm256_add_pd(pp, qq))),
      least);
  return _mm256_div_pd(num, den);
}

/* |p|^2 planes for cur/alb/nrm, once per pass (exact same sums). */
TARGET_AVX static void pp_avx(const double *p, double *pp, int n) {
  int i = 0;
  for (; i + 3 < n; i += 4) {
    __m256d x = _mm256_loadu_pd(p + i);
    __m256d y = _mm256_loadu_pd(p + n + i);
    __m256d z = _mm256_loadu_pd(p + 2 * n + i);
    _mm256_storeu_pd(pp + i, _mm256_add_pd(
        _mm256_add_pd(_mm256_mul_pd(x, x), _mm256_mul_pd(y, y)),
        _mm256_mul_pd(z, z)));
  }
  for (; i < n; i++)
    pp[i] = p[i] * p[i] + p[n + i] * p[n + i] + p[2 * n + i] * p[2 * n + i];
}

TARGET_AVX static void dmap_avx(const pass_ctx *c, int ox, int oy) {
  int w = c->w, h = c->h, n = w * h;
  int xlo = ox < 0 ? -ox : 0;
  int xhi = ox > 0 ? w - 1 - ox : w - 1;
  __m256d k = _mm256_set1_pd(0.5);
  __m256d rel = _mm256_set1_pd(2e-4);
  __m256d least = _mm256_set1_pd(3e-6);
  for (int y = c->ylo; y <= c->yhi; y++) {
    int ny = y + oy;
    if (ny < 0 || ny >= h) continue;
    double *row = c->dmap + (y - c->ylo) * w;
    int i0 = y * w, j0 = ny * w + ox;
    int x = xlo;
    for (; x + 3 <= xhi; x += 4) {
      __m256d v = apart_v(
          _mm256_loadu_pd(c->cur + i0 + x),
          _mm256_loadu_pd(c->cur + n + i0 + x),
          _mm256_loadu_pd(c->cur + 2 * n + i0 + x),
          _mm256_loadu_pd(c->cur + j0 + x),
          _mm256_loadu_pd(c->cur + n + j0 + x),
          _mm256_loadu_pd(c->cur + 2 * n + j0 + x),
          _mm256_loadu_pd(c->pp_cur + i0 + x),
          _mm256_loadu_pd(c->pp_cur + j0 + x),
          _mm256_loadu_pd(c->var + i0 + x),
          _mm256_loadu_pd(c->var + j0 + x),
          k, rel, least);
      _mm256_storeu_pd(row + x, v);
    }
    for (; x <= xhi; x++) {
      int i = i0 + x, j = j0 + x;
      row[x] = apart_pp(c->cur[i], c->cur[n + i], c->cur[2 * n + i],
                        c->cur[j], c->cur[n + j], c->cur[2 * n + j],
                        c->pp_cur[i], c->pp_cur[j],
                        c->var[i], c->var[j], 0.5, 2e-4, 3e-6);
    }
  }
}

/* Interior columns for a tap: pixel, neighbour and the whole 3x3
 * patch inside, so cnt = 9 and no bounds checks. */
TARGET_AVX static void tap_row_avx(const pass_ctx *c, int y,
                                   int ox, int oy, double ky,
                                   int xlo, int xhi) {
  int w = c->w, n = w * c->h, rn = c->nrows * w;
  int i0 = y * w, j0 = (y + oy) * w + ox;
  int li0 = (y - c->y0) * w;
  const double *dm = c->dmap + (y - c->ylo) * w;
  __m256d k12 = _mm256_set1_pd(1.2);
  __m256d zero = _mm256_setzero_pd();
  __m256d least_a = _mm256_set1_pd(0.006);
  __m256d least_n = _mm256_set1_pd(0.036);
  __m256d nine = _mm256_set1_pd(9.0);
  __m256d kyv = _mm256_set1_pd(ky);
  for (int x = xlo; x + 3 <= xhi; x += 4) {
    /* 3x3 patch sum, OCaml order py=-1..1, px=-1..1, from 0. */
    __m256d m = zero;
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm - w + x - 1));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm - w + x));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm - w + x + 1));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm + x - 1));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm + x));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm + x + 1));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm + w + x - 1));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm + w + x));
    m = _mm256_add_pd(m, _mm256_loadu_pd(dm + w + x + 1));
    m = _mm256_div_pd(m, nine);
    /* whole vector m>=4 => g=0 for every lane, skip guide
     * divisions (fill mode must still store the guide) */
    if (c->guide_mode != 1
        && _mm256_movemask_pd(_mm256_cmp_pd(
            m, _mm256_set1_pd(4.0), _CMP_GE_OQ)) == 0xf)
      continue;
    __m256d sg;
    if (c->guide_mode == 2) {
      sg = _mm256_loadu_pd(c->guide + (size_t)c->tap * n + i0 + x);
    } else {
    __m256d sa = apart_v(
        _mm256_loadu_pd(c->alb + i0 + x),
        _mm256_loadu_pd(c->alb + n + i0 + x),
        _mm256_loadu_pd(c->alb + 2 * n + i0 + x),
        _mm256_loadu_pd(c->alb + j0 + x),
        _mm256_loadu_pd(c->alb + n + j0 + x),
        _mm256_loadu_pd(c->alb + 2 * n + j0 + x),
        _mm256_loadu_pd(c->pp_alb + i0 + x),
        _mm256_loadu_pd(c->pp_alb + j0 + x),
        _mm256_loadu_pd(c->avar + i0 + x),
        _mm256_loadu_pd(c->avar + j0 + x),
        k12, zero, least_a);
    __m256d sn = apart_v(
        _mm256_loadu_pd(c->nrm + i0 + x),
        _mm256_loadu_pd(c->nrm + n + i0 + x),
        _mm256_loadu_pd(c->nrm + 2 * n + i0 + x),
        _mm256_loadu_pd(c->nrm + j0 + x),
        _mm256_loadu_pd(c->nrm + n + j0 + x),
        _mm256_loadu_pd(c->nrm + 2 * n + j0 + x),
        _mm256_loadu_pd(c->pp_nrm + i0 + x),
        _mm256_loadu_pd(c->pp_nrm + j0 + x),
        _mm256_loadu_pd(c->nvar + i0 + x),
        _mm256_loadu_pd(c->nvar + j0 + x),
        k12, zero, least_n);
    sg = vmax_ocaml(sa, sn);
    if (c->guide_mode == 1)
      _mm256_storeu_pd(c->guide + (size_t)c->tap * n + i0 + x, sg);
    }
    __m256d cx = _mm256_loadu_pd(c->cur + i0 + x);
    __m256d cy = _mm256_loadu_pd(c->cur + n + i0 + x);
    __m256d cz = _mm256_loadu_pd(c->cur + 2 * n + i0 + x);
    __m256d l = _mm256_add_pd(
        _mm256_set1_pd(1e-4),
        _mm256_add_pd(
            _mm256_add_pd(_mm256_mul_pd(cx, cx), _mm256_mul_pd(cy, cy)),
            _mm256_mul_pd(cz, cz)));
    sg = _mm256_mul_pd(sg, _mm256_div_pd(
        l, _mm256_add_pd(l, _mm256_mul_pd(_mm256_set1_pd(5.0),
                                          _mm256_loadu_pd(c->var + i0 + x)))));
    __m256d f = _mm256_sub_pd(
        _mm256_set1_pd(1.0),
        _mm256_mul_pd(_mm256_set1_pd(0.25), vmax_ocaml(sg, m)));
    f = vmax_ocaml(f, zero);
    f = _mm256_mul_pd(f, f);
    __m256d g = _mm256_mul_pd(_mm256_mul_pd(f, f), kyv);
    int li = li0 + x;
    _mm256_storeu_pd(c->sums + li, _mm256_add_pd(
        _mm256_loadu_pd(c->sums + li),
        _mm256_mul_pd(_mm256_loadu_pd(c->cur + j0 + x), g)));
    _mm256_storeu_pd(c->sums + rn + li, _mm256_add_pd(
        _mm256_loadu_pd(c->sums + rn + li),
        _mm256_mul_pd(_mm256_loadu_pd(c->cur + n + j0 + x), g)));
    _mm256_storeu_pd(c->sums + 2 * rn + li, _mm256_add_pd(
        _mm256_loadu_pd(c->sums + 2 * rn + li),
        _mm256_mul_pd(_mm256_loadu_pd(c->cur + 2 * n + j0 + x), g)));
    _mm256_storeu_pd(c->wsums + li, _mm256_add_pd(
        _mm256_loadu_pd(c->wsums + li), g));
    _mm256_storeu_pd(c->vsums + li, _mm256_add_pd(
        _mm256_loadu_pd(c->vsums + li),
        _mm256_mul_pd(_mm256_mul_pd(_mm256_loadu_pd(c->var + j0 + x), g), g)));
  }
}

TARGET_AVX static void centre_row_avx(const pass_ctx *c, int y, double ky,
                                      int xlo, int xhi) {
  int w = c->w, n = w * c->h, rn = c->nrows * w;
  int i0 = y * w, li0 = (y - c->y0) * w;
  __m256d g = _mm256_set1_pd(ky);
  for (int x = xlo; x + 3 <= xhi; x += 4) {
    int li = li0 + x;
    _mm256_storeu_pd(c->sums + li, _mm256_add_pd(
        _mm256_loadu_pd(c->sums + li),
        _mm256_mul_pd(_mm256_loadu_pd(c->cur + i0 + x), g)));
    _mm256_storeu_pd(c->sums + rn + li, _mm256_add_pd(
        _mm256_loadu_pd(c->sums + rn + li),
        _mm256_mul_pd(_mm256_loadu_pd(c->cur + n + i0 + x), g)));
    _mm256_storeu_pd(c->sums + 2 * rn + li, _mm256_add_pd(
        _mm256_loadu_pd(c->sums + 2 * rn + li),
        _mm256_mul_pd(_mm256_loadu_pd(c->cur + 2 * n + i0 + x), g)));
    _mm256_storeu_pd(c->wsums + li, _mm256_add_pd(
        _mm256_loadu_pd(c->wsums + li), g));
    _mm256_storeu_pd(c->vsums + li, _mm256_add_pd(
        _mm256_loadu_pd(c->vsums + li),
        _mm256_mul_pd(_mm256_mul_pd(_mm256_loadu_pd(c->var + i0 + x), g), g)));
  }
}

TARGET_AVX static void pass_avx(pass_ctx *c) {
  int w = c->w, h = c->h;
  for (int ty = 0; ty < 5; ty++) {
    for (int tx = 0; tx < 5; tx++) {
      c->tap = ty * 5 + tx;
      int ox = (tx - 2) * c->step, oy = (ty - 2) * c->step;
      double ky = kernel5[tx] * kernel5[ty];
      int centre = (tx == 2 && ty == 2);
      if (!centre) {
        memset(c->dmap, 0,
               (size_t)(c->yhi - c->ylo + 1) * (size_t)w * sizeof(double));
        dmap_avx(c, ox, oy);
      }
      /* interior x: x and x+ox both in [1, w-2] (patch inside) */
      int xlo = 1, xhi = w - 2;
      if (1 - ox > xlo) xlo = 1 - ox;
      if (w - 2 - ox < xhi) xhi = w - 2 - ox;
      if (centre) { xlo = 0; xhi = w - 1; }
      for (int ri = 0; ri < c->bnrows; ri++) {
        int y = c->by0 + ri;
        int ny = y + oy;
        int row_interior = centre
            || (y >= 1 && y <= h - 2 && ny >= 1 && ny <= h - 2);
        if (!row_interior || xhi - xlo < 3) {
          for (int x = 0; x < w; x++)
            tap_pixel_scalar(c, x, y, ox, oy, ky, centre);
          continue;
        }
        for (int x = 0; x < xlo; x++)
          tap_pixel_scalar(c, x, y, ox, oy, ky, centre);
        if (centre) centre_row_avx(c, y, ky, xlo, xhi);
        else tap_row_avx(c, y, ox, oy, ky, xlo, xhi);
        int xvec_end = xlo + ((xhi - xlo + 1) / 4) * 4;
        for (int x = xvec_end; x < w; x++)
          tap_pixel_scalar(c, x, y, ox, oy, ky, centre);
      }
    }
  }
}

TARGET_AVX static void finish_avx(const pass_ctx *c, double *out, int orn, int ooff,
                          double *ovar) {
  int rn = c->nrows * c->w;
  __m256d floorv = _mm256_set1_pd(1e-30);
  __m256d one = _mm256_set1_pd(1.0);
  int i = 0;
  for (; i + 3 < rn; i += 4) {
    __m256d r = _mm256_div_pd(
        one, vmax_ocaml(_mm256_loadu_pd(c->wsums + i), floorv));
    _mm256_storeu_pd(out + ooff + i,
        _mm256_mul_pd(_mm256_loadu_pd(c->sums + i), r));
    _mm256_storeu_pd(out + orn + ooff + i,
        _mm256_mul_pd(_mm256_loadu_pd(c->sums + rn + i), r));
    _mm256_storeu_pd(out + 2 * orn + ooff + i,
        _mm256_mul_pd(_mm256_loadu_pd(c->sums + 2 * rn + i), r));
    _mm256_storeu_pd((ovar ? ovar : out + 3 * orn) + ooff + i,
        _mm256_mul_pd(_mm256_mul_pd(_mm256_loadu_pd(c->vsums + i), r), r));
  }
  for (; i < rn; i++) {
    double ws = c->wsums[i];
    double r = 1.0 / (ws >= 1e-30 ? ws : 1e-30);
    out[ooff + i] = c->sums[i] * r;
    out[orn + ooff + i] = c->sums[rn + i] * r;
    out[2 * orn + ooff + i] = c->sums[2 * rn + i] * r;
    (ovar ? ovar : out + 3 * orn)[ooff + i] = c->vsums[i] * r * r;
  }
}
/* ------------------------------------------------------------- AVX-512 core (8 double lanes, same arithmetic) */

#define TARGET_AVX512 __attribute__((target("avx512f")))

/* OCaml min/max semantics: a<=b?a:b / a>=b?a:b, lane-wise. */
TARGET_AVX512 static inline __m512d vmin_ocaml512(__m512d a, __m512d b) {
  return _mm512_mask_blend_pd(_mm512_cmp_pd_mask(a, b, _CMP_LE_OQ), b, a);
}
TARGET_AVX512 static inline __m512d vmax_ocaml512(__m512d a, __m512d b) {
  return _mm512_mask_blend_pd(_mm512_cmp_pd_mask(a, b, _CMP_GE_OQ), b, a);
}

TARGET_AVX512 static inline __m512d apart_v512(
    __m512d px, __m512d py, __m512d pz,
    __m512d qx, __m512d qy, __m512d qz,
    __m512d pp, __m512d qq,
    __m512d vp, __m512d vq,
    __m512d k, __m512d rel, __m512d least) {
  __m512d ex = _mm512_sub_pd(px, qx);
  __m512d ey = _mm512_sub_pd(py, qy);
  __m512d ez = _mm512_sub_pd(pz, qz);
  __m512d num = _mm512_add_pd(
      _mm512_add_pd(_mm512_mul_pd(ex, ex), _mm512_mul_pd(ey, ey)),
      _mm512_mul_pd(ez, ez));
  num = _mm512_sub_pd(_mm512_sub_pd(num, vp), vmin_ocaml512(vp, vq));
  __m512d den = _mm512_add_pd(
      _mm512_add_pd(_mm512_mul_pd(k, _mm512_add_pd(vp, vq)),
                    _mm512_mul_pd(rel, _mm512_add_pd(pp, qq))),
      least);
  return _mm512_div_pd(num, den);
}

/* |p|^2 planes for cur/alb/nrm, once per pass (exact same sums). */
TARGET_AVX512 static void pp_avx512(const double *p, double *pp, int n) {
  int i = 0;
  for (; i + 7 < n; i += 8) {
    __m512d x = _mm512_loadu_pd(p + i);
    __m512d y = _mm512_loadu_pd(p + n + i);
    __m512d z = _mm512_loadu_pd(p + 2 * n + i);
    _mm512_storeu_pd(pp + i, _mm512_add_pd(
        _mm512_add_pd(_mm512_mul_pd(x, x), _mm512_mul_pd(y, y)),
        _mm512_mul_pd(z, z)));
  }
  for (; i < n; i++)
    pp[i] = p[i] * p[i] + p[n + i] * p[n + i] + p[2 * n + i] * p[2 * n + i];
}

TARGET_AVX512 static void dmap_avx512(const pass_ctx *c, int ox, int oy) {
  int w = c->w, h = c->h, n = w * h;
  int xlo = ox < 0 ? -ox : 0;
  int xhi = ox > 0 ? w - 1 - ox : w - 1;
  __m512d k = _mm512_set1_pd(0.5);
  __m512d rel = _mm512_set1_pd(2e-4);
  __m512d least = _mm512_set1_pd(3e-6);
  for (int y = c->ylo; y <= c->yhi; y++) {
    int ny = y + oy;
    if (ny < 0 || ny >= h) continue;
    double *row = c->dmap + (y - c->ylo) * w;
    int i0 = y * w, j0 = ny * w + ox;
    int x = xlo;
    for (; x + 7 <= xhi; x += 8) {
      __m512d v = apart_v512(
          _mm512_loadu_pd(c->cur + i0 + x),
          _mm512_loadu_pd(c->cur + n + i0 + x),
          _mm512_loadu_pd(c->cur + 2 * n + i0 + x),
          _mm512_loadu_pd(c->cur + j0 + x),
          _mm512_loadu_pd(c->cur + n + j0 + x),
          _mm512_loadu_pd(c->cur + 2 * n + j0 + x),
          _mm512_loadu_pd(c->pp_cur + i0 + x),
          _mm512_loadu_pd(c->pp_cur + j0 + x),
          _mm512_loadu_pd(c->var + i0 + x),
          _mm512_loadu_pd(c->var + j0 + x),
          k, rel, least);
      _mm512_storeu_pd(row + x, v);
    }
    for (; x <= xhi; x++) {
      int i = i0 + x, j = j0 + x;
      row[x] = apart_pp(c->cur[i], c->cur[n + i], c->cur[2 * n + i],
                        c->cur[j], c->cur[n + j], c->cur[2 * n + j],
                        c->pp_cur[i], c->pp_cur[j],
                        c->var[i], c->var[j], 0.5, 2e-4, 3e-6);
    }
  }
}

/* Interior columns for a tap: pixel, neighbour and the whole 3x3
 * patch inside, so cnt = 9 and no bounds checks. */
TARGET_AVX512 static void tap_row_avx512(const pass_ctx *c, int y,
                                   int ox, int oy, double ky,
                                   int xlo, int xhi) {
  int w = c->w, n = w * c->h, rn = c->nrows * w;
  int i0 = y * w, j0 = (y + oy) * w + ox;
  int li0 = (y - c->y0) * w;
  const double *dm = c->dmap + (y - c->ylo) * w;
  __m512d k12 = _mm512_set1_pd(1.2);
  __m512d zero = _mm512_setzero_pd();
  __m512d least_a = _mm512_set1_pd(0.006);
  __m512d least_n = _mm512_set1_pd(0.036);
  __m512d nine = _mm512_set1_pd(9.0);
  __m512d kyv = _mm512_set1_pd(ky);
  for (int x = xlo; x + 7 <= xhi; x += 8) {
    /* 3x3 patch sum, OCaml order py=-1..1, px=-1..1, from 0. */
    __m512d m = zero;
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm - w + x - 1));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm - w + x));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm - w + x + 1));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm + x - 1));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm + x));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm + x + 1));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm + w + x - 1));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm + w + x));
    m = _mm512_add_pd(m, _mm512_loadu_pd(dm + w + x + 1));
    m = _mm512_div_pd(m, nine);
    if (c->guide_mode != 1
        && _mm512_cmp_pd_mask(m, _mm512_set1_pd(4.0),
                              _CMP_GE_OQ) == 0xff)
      continue;
    __m512d sg;
    if (c->guide_mode == 2) {
      sg = _mm512_loadu_pd(c->guide + (size_t)c->tap * n + i0 + x);
    } else {
    __m512d sa = apart_v512(
        _mm512_loadu_pd(c->alb + i0 + x),
        _mm512_loadu_pd(c->alb + n + i0 + x),
        _mm512_loadu_pd(c->alb + 2 * n + i0 + x),
        _mm512_loadu_pd(c->alb + j0 + x),
        _mm512_loadu_pd(c->alb + n + j0 + x),
        _mm512_loadu_pd(c->alb + 2 * n + j0 + x),
        _mm512_loadu_pd(c->pp_alb + i0 + x),
        _mm512_loadu_pd(c->pp_alb + j0 + x),
        _mm512_loadu_pd(c->avar + i0 + x),
        _mm512_loadu_pd(c->avar + j0 + x),
        k12, zero, least_a);
    __m512d sn = apart_v512(
        _mm512_loadu_pd(c->nrm + i0 + x),
        _mm512_loadu_pd(c->nrm + n + i0 + x),
        _mm512_loadu_pd(c->nrm + 2 * n + i0 + x),
        _mm512_loadu_pd(c->nrm + j0 + x),
        _mm512_loadu_pd(c->nrm + n + j0 + x),
        _mm512_loadu_pd(c->nrm + 2 * n + j0 + x),
        _mm512_loadu_pd(c->pp_nrm + i0 + x),
        _mm512_loadu_pd(c->pp_nrm + j0 + x),
        _mm512_loadu_pd(c->nvar + i0 + x),
        _mm512_loadu_pd(c->nvar + j0 + x),
        k12, zero, least_n);
    sg = vmax_ocaml512(sa, sn);
    if (c->guide_mode == 1)
      _mm512_storeu_pd(c->guide + (size_t)c->tap * n + i0 + x, sg);
    }
    __m512d cx = _mm512_loadu_pd(c->cur + i0 + x);
    __m512d cy = _mm512_loadu_pd(c->cur + n + i0 + x);
    __m512d cz = _mm512_loadu_pd(c->cur + 2 * n + i0 + x);
    __m512d l = _mm512_add_pd(
        _mm512_set1_pd(1e-4),
        _mm512_add_pd(
            _mm512_add_pd(_mm512_mul_pd(cx, cx), _mm512_mul_pd(cy, cy)),
            _mm512_mul_pd(cz, cz)));
    sg = _mm512_mul_pd(sg, _mm512_div_pd(
        l, _mm512_add_pd(l, _mm512_mul_pd(_mm512_set1_pd(5.0),
                                          _mm512_loadu_pd(c->var + i0 + x)))));
    __m512d f = _mm512_sub_pd(
        _mm512_set1_pd(1.0),
        _mm512_mul_pd(_mm512_set1_pd(0.25), vmax_ocaml512(sg, m)));
    f = vmax_ocaml512(f, zero);
    f = _mm512_mul_pd(f, f);
    __m512d g = _mm512_mul_pd(_mm512_mul_pd(f, f), kyv);
    int li = li0 + x;
    _mm512_storeu_pd(c->sums + li, _mm512_add_pd(
        _mm512_loadu_pd(c->sums + li),
        _mm512_mul_pd(_mm512_loadu_pd(c->cur + j0 + x), g)));
    _mm512_storeu_pd(c->sums + rn + li, _mm512_add_pd(
        _mm512_loadu_pd(c->sums + rn + li),
        _mm512_mul_pd(_mm512_loadu_pd(c->cur + n + j0 + x), g)));
    _mm512_storeu_pd(c->sums + 2 * rn + li, _mm512_add_pd(
        _mm512_loadu_pd(c->sums + 2 * rn + li),
        _mm512_mul_pd(_mm512_loadu_pd(c->cur + 2 * n + j0 + x), g)));
    _mm512_storeu_pd(c->wsums + li, _mm512_add_pd(
        _mm512_loadu_pd(c->wsums + li), g));
    _mm512_storeu_pd(c->vsums + li, _mm512_add_pd(
        _mm512_loadu_pd(c->vsums + li),
        _mm512_mul_pd(_mm512_mul_pd(_mm512_loadu_pd(c->var + j0 + x), g), g)));
  }
}

TARGET_AVX512 static void centre_row_avx512(const pass_ctx *c, int y, double ky,
                                      int xlo, int xhi) {
  int w = c->w, n = w * c->h, rn = c->nrows * w;
  int i0 = y * w, li0 = (y - c->y0) * w;
  __m512d g = _mm512_set1_pd(ky);
  for (int x = xlo; x + 7 <= xhi; x += 8) {
    int li = li0 + x;
    _mm512_storeu_pd(c->sums + li, _mm512_add_pd(
        _mm512_loadu_pd(c->sums + li),
        _mm512_mul_pd(_mm512_loadu_pd(c->cur + i0 + x), g)));
    _mm512_storeu_pd(c->sums + rn + li, _mm512_add_pd(
        _mm512_loadu_pd(c->sums + rn + li),
        _mm512_mul_pd(_mm512_loadu_pd(c->cur + n + i0 + x), g)));
    _mm512_storeu_pd(c->sums + 2 * rn + li, _mm512_add_pd(
        _mm512_loadu_pd(c->sums + 2 * rn + li),
        _mm512_mul_pd(_mm512_loadu_pd(c->cur + 2 * n + i0 + x), g)));
    _mm512_storeu_pd(c->wsums + li, _mm512_add_pd(
        _mm512_loadu_pd(c->wsums + li), g));
    _mm512_storeu_pd(c->vsums + li, _mm512_add_pd(
        _mm512_loadu_pd(c->vsums + li),
        _mm512_mul_pd(_mm512_mul_pd(_mm512_loadu_pd(c->var + i0 + x), g), g)));
  }
}

TARGET_AVX512 static void pass_avx512(pass_ctx *c) {
  int w = c->w, h = c->h;
  for (int ty = 0; ty < 5; ty++) {
    for (int tx = 0; tx < 5; tx++) {
      c->tap = ty * 5 + tx;
      int ox = (tx - 2) * c->step, oy = (ty - 2) * c->step;
      double ky = kernel5[tx] * kernel5[ty];
      int centre = (tx == 2 && ty == 2);
      if (!centre) {
        memset(c->dmap, 0,
               (size_t)(c->yhi - c->ylo + 1) * (size_t)w * sizeof(double));
        dmap_avx512(c, ox, oy);
      }
      /* interior x: x and x+ox both in [1, w-2] (patch inside) */
      int xlo = 1, xhi = w - 2;
      if (1 - ox > xlo) xlo = 1 - ox;
      if (w - 2 - ox < xhi) xhi = w - 2 - ox;
      if (centre) { xlo = 0; xhi = w - 1; }
      for (int ri = 0; ri < c->bnrows; ri++) {
        int y = c->by0 + ri;
        int ny = y + oy;
        int row_interior = centre
            || (y >= 1 && y <= h - 2 && ny >= 1 && ny <= h - 2);
        if (!row_interior || xhi - xlo < 7) {
          for (int x = 0; x < w; x++)
            tap_pixel_scalar(c, x, y, ox, oy, ky, centre);
          continue;
        }
        for (int x = 0; x < xlo; x++)
          tap_pixel_scalar(c, x, y, ox, oy, ky, centre);
        if (centre) centre_row_avx512(c, y, ky, xlo, xhi);
        else tap_row_avx512(c, y, ox, oy, ky, xlo, xhi);
        int xvec_end = xlo + ((xhi - xlo + 1) / 8) * 8;
        for (int x = xvec_end; x < w; x++)
          tap_pixel_scalar(c, x, y, ox, oy, ky, centre);
      }
    }
  }
}

TARGET_AVX512 static void finish_avx512(const pass_ctx *c, double *out, int orn, int ooff,
                          double *ovar) {
  int rn = c->nrows * c->w;
  __m512d floorv = _mm512_set1_pd(1e-30);
  __m512d one = _mm512_set1_pd(1.0);
  int i = 0;
  for (; i + 7 < rn; i += 8) {
    __m512d r = _mm512_div_pd(
        one, vmax_ocaml512(_mm512_loadu_pd(c->wsums + i), floorv));
    _mm512_storeu_pd(out + ooff + i,
        _mm512_mul_pd(_mm512_loadu_pd(c->sums + i), r));
    _mm512_storeu_pd(out + orn + ooff + i,
        _mm512_mul_pd(_mm512_loadu_pd(c->sums + rn + i), r));
    _mm512_storeu_pd(out + 2 * orn + ooff + i,
        _mm512_mul_pd(_mm512_loadu_pd(c->sums + 2 * rn + i), r));
    _mm512_storeu_pd((ovar ? ovar : out + 3 * orn) + ooff + i,
        _mm512_mul_pd(_mm512_mul_pd(_mm512_loadu_pd(c->vsums + i), r), r));
  }
  for (; i < rn; i++) {
    double ws = c->wsums[i];
    double r = 1.0 / (ws >= 1e-30 ? ws : 1e-30);
    out[ooff + i] = c->sums[i] * r;
    out[orn + ooff + i] = c->sums[rn + i] * r;
    out[2 * orn + ooff + i] = c->sums[2 * rn + i] * r;
    (ovar ? ovar : out + 3 * orn)[ooff + i] = c->vsums[i] * r * r;
  }
}
#endif /* DENOISE_X86 */

/* Grow-only buffer cache: the six passes of a denoise reuse the
 * same accumulator/dmap/pp blocks instead of calloc/mmap churn
 * per pass (page faults + munmap TLB shootdowns showed up as
 * ~0.15s sys). Slots are checked out under a mutex; a concurrent
 * denoise that finds its slot busy falls back to malloc/free.
 * Cached blocks are returned dirty; sums/wsums/vsums are memset
 * by the caller exactly as calloc would zero them. */
#define DN_CACHE_SLOTS 19 /* 16 job slots + pp + 2 prep */
static void *dn_cache[DN_CACHE_SLOTS];
static size_t dn_cache_sz[DN_CACHE_SLOTS];
static int dn_cache_busy[DN_CACHE_SLOTS];
static pthread_mutex_t dn_cache_mu = PTHREAD_MUTEX_INITIALIZER;
static void *dn_alloc(int slot, size_t bytes, int *cached) {
  pthread_mutex_lock(&dn_cache_mu);
  if (!dn_cache_busy[slot] && dn_cache_sz[slot] >= bytes) {
    dn_cache_busy[slot] = 1;
    void *p = dn_cache[slot];
    pthread_mutex_unlock(&dn_cache_mu);
    *cached = 1;
    return p;
  }
  pthread_mutex_unlock(&dn_cache_mu);
  *cached = 0;
  return malloc(bytes ? bytes : 1);
}
static void dn_free(int slot, void *p, size_t bytes, int cached) {
  if (!cached) {
    /* adopt into an empty/smaller idle slot for next time */
    pthread_mutex_lock(&dn_cache_mu);
    if (!dn_cache_busy[slot] && bytes > dn_cache_sz[slot]) {
      free(dn_cache[slot]);
      dn_cache[slot] = p;
      dn_cache_sz[slot] = bytes;
      p = NULL;
    }
    pthread_mutex_unlock(&dn_cache_mu);
    free(p);
    return;
  }
  pthread_mutex_lock(&dn_cache_mu);
  dn_cache_busy[slot] = 0;
  pthread_mutex_unlock(&dn_cache_mu);
}

/* ------------------------------------------------------------- prep */

/* Firefly prep, upstream denoise_prep: reads the original
 * colour/variances (snapshotted here) and writes fresh values.
 * vars holds three planes (colour, albedo, normal variance);
 * each is raised to its 3x3 mean, colour variance also scaled
 * by the firefly cut; more uses the raised albedo+normal
 * variances. */
typedef struct {
  void (*fn)(void *, int, int);
  void *ctx;
  int lo, hi;
} dn_row_job;
static void *dn_row_worker(void *arg) {
  dn_row_job *j = (dn_row_job *)arg;
  j->fn(j->ctx, j->lo, j->hi);
  return NULL;
}
/* Row-parallel map: fn(ctx, ylo, yhi) over disjoint row bands.
 * Per-pixel arithmetic is unchanged, so output is bit-identical
 * to the serial loop for any worker count. */
static void dn_parallel_rows(int h, int nworkers,
                             void (*fn)(void *, int, int),
                             void *ctx) {
  if (nworkers > 16) nworkers = 16;
  if (nworkers <= 1 || h < 32) { fn(ctx, 0, h); return; }
  dn_row_job jobs[16];
  pthread_t tids[16];
  int spawned[16] = {0};
  for (int t = 0; t < nworkers; t++) {
    jobs[t].fn = fn; jobs[t].ctx = ctx;
    jobs[t].lo = (int)((long)h * t / nworkers);
    jobs[t].hi = (int)((long)h * (t + 1) / nworkers);
  }
  for (int t = 1; t < nworkers; t++)
    spawned[t] = pthread_create(&tids[t], NULL, dn_row_worker,
                                &jobs[t]) == 0;
  dn_row_worker(&jobs[0]);
  for (int t = 1; t < nworkers; t++) {
    if (spawned[t]) pthread_join(tids[t], NULL);
    else dn_row_worker(&jobs[t]);
  }
}

typedef struct {
  double *col, *vars, *more, *col0, *vars0;
  int w, h, n;
} prep_ctx;
static void prep_copy_rows(void *ctxv, int ylo, int yhi) {
  prep_ctx *c = (prep_ctx *)ctxv;
  size_t off = (size_t)ylo * c->w;
  size_t len = (size_t)(yhi - ylo) * c->w * sizeof(double);
  for (int p = 0; p < 3; p++) {
    memcpy(c->col0 + p * c->n + off, c->col + p * c->n + off, len);
    memcpy(c->vars0 + p * c->n + off, c->vars + p * c->n + off, len);
  }
}
static void prep_rows(void *ctxv, int ylo, int yhi) {
  prep_ctx *c = (prep_ctx *)ctxv;
  double *col = c->col, *vars = c->vars, *more = c->more;
  double *col0 = c->col0, *vars0 = c->vars0;
  int w = c->w, h = c->h, n = c->n;
  for (int y = ylo; y < yhi; y++) {
    for (int x = 0; x < w; x++) {
      int i = y * w + x;
      double cix = col0[i], ciy = col0[n + i], ciz = col0[2 * n + i];
      double nmx = 0.0, nmy = 0.0, nmz = 0.0;
      double vsx = 0.0, vsy = 0.0, vsz = 0.0;
      double csx = 0.0, csy = 0.0, csz = 0.0;
      for (int ky = -1; ky <= 1; ky++) {
        for (int kx = -1; kx <= 1; kx++) {
          int xx = x + kx, yy = y + ky;
          if (xx >= 0 && xx < w && yy >= 0 && yy < h) {
            int j = yy * w + xx;
            vsx += vars0[j];
            vsy += vars0[n + j];
            vsz += vars0[2 * n + j];
            csx += col0[j];
            csy += col0[n + j];
            csz += col0[2 * n + j];
            if (kx != 0 || ky != 0) {
              double a = col0[j], b = col0[n + j], d = col0[2 * n + j];
              nmx = nmx >= a ? nmx : a;
              nmy = nmy >= b ? nmy : b;
              nmz = nmz >= d ? nmz : d;
            }
          }
        }
      }
      double se = sqrt(vars0[i]) * 2.0;
      double qx = (cix > nmx * 2.0 + 0.02 && se > cix) ? nmx * 2.0 + 0.02 : cix;
      double qy = (ciy > nmy * 2.0 + 0.02 && se > ciy) ? nmy * 2.0 + 0.02 : ciy;
      double qz = (ciz > nmz * 2.0 + 0.02 && se > ciz) ? nmz * 2.0 + 0.02 : ciz;
      double lum_q = 0.2126 * qx + 0.7152 * qy + 0.0722 * qz;
      double lum_c = 0.2126 * cix + 0.7152 * ciy + 0.0722 * ciz;
      double sc = lum_q / (lum_c >= 1e-30 ? lum_c : 1e-30);
      double vs9x = vsx / 9.0, vs9y = vsy / 9.0, vs9z = vsz / 9.0;
      double vi = vars0[i];
      vars[i] = (vi >= vs9x ? vi : vs9x) * sc * sc;
      double ai = vars0[n + i], ni = vars0[2 * n + i];
      vars[n + i] = ai >= vs9y ? ai : vs9y;
      vars[2 * n + i] = ni >= vs9z ? ni : vs9z;
      col[i] = qx;
      col[n + i] = qy;
      col[2 * n + i] = qz;
      double cs2 = csx * csx + csy * csy + csz * csz;
      double share = vs9x / (vs9x + cs2 / 81.0 + 1e-4);
      double cl = (share - 0.07) * 20.0;
      cl = cl <= 1.0 ? cl : 1.0;
      cl = 0.0 >= cl ? 0.0 : cl;
      more[i] = 1.0 + 2.5 * cl
                / (1.0 + 20000.0 * (vars[n + i] + vars[2 * n + i]));
    }
  }
}
static void prep(double *col, double *vars, double *more,
                 int w, int h, int nworkers) {
  int n = w * h;
  int c0_cached = 0, v0_cached = 0;
  double *col0 = (double *)dn_alloc(17,
      sizeof(double) * 3 * (n ? n : 1), &c0_cached);
  double *vars0 = (double *)dn_alloc(18,
      sizeof(double) * 3 * (n ? n : 1), &v0_cached);
  if (!col0 || !vars0) {
    if (col0) dn_free(17, col0, sizeof(double) * 3 * n, c0_cached);
    if (vars0) dn_free(18, vars0, sizeof(double) * 3 * n, v0_cached);
    return;
  }
  prep_ctx c = { col, vars, more, col0, vars0, w, h, n };
  /* snapshot first (all bands), then compute: prep reads the
   * original colour/variances, writes disjoint pixels */
  dn_parallel_rows(h, nworkers, prep_copy_rows, &c);
  dn_parallel_rows(h, nworkers, prep_rows, &c);
  dn_free(17, col0, sizeof(double) * 3 * n, c0_cached);
  dn_free(18, vars0, sizeof(double) * 3 * n, v0_cached);
}

/* ------------------------------------------------------------- stubs */

/* Float arrays are unboxed: &Double_field(a,0) is the data pointer.
 * The stubs allocate nothing in OCaml and never call back, so the
 * arrays cannot move while we hold pointers (runtime lock held). */

CAMLprim value caml_denoise_prep(value col, value var, value more,
                                 value params) {
  int w = Int_val(Field(params, 0));
  int h = Int_val(Field(params, 1));
  if (w < 0 || h < 0) caml_invalid_argument("denoise_prep: bad size");
  int nworkers = Wosize_val(params) >= 3
                 ? Int_val(Field(params, 2)) : 1;
  prep(&Double_field(col, 0), &Double_field(var, 0),
       &Double_field(more, 0), w, h, nworkers);
  return Val_unit;
}

CAMLprim value caml_denoise_pp(value p, value pp, value n_v) {
  int n = Int_val(n_v);
  const double *src = &Double_field(p, 0);
  double *dst = &Double_field(pp, 0);
#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
  int level = simd_level();
  if (level == 2) { pp_avx512(src, dst, n); return Val_unit; }
  if (level == 1) { pp_avx(src, dst, n); return Val_unit; }
#endif
  for (int i = 0; i < n; i++)
    dst[i] = src[i] * src[i] + src[n + i] * src[n + i]
           + src[2 * n + i] * src[2 * n + i];
  return Val_unit;
}


/* One thread's row block of a pass: own accumulators/dmap,
 * shared read-only inputs; writes its rows of out (plane
 * stride orn, row offset ooff/w). Per-pixel tap order is the
 * serial one, so threaded output is bit-identical. */
typedef struct {
  pass_ctx c;
  double *out;
  double *ovar; /* NULL: write ovar as out plane 3 */
  double *blk;
  size_t blk_bytes;
  int cached;
  int orn, ooff, level;
} pass_job;
static void *pass_worker(void *arg) {
  pass_job *j = (pass_job *)arg;
  pass_ctx *c = &j->c;
  /* Row bands keep the 12 input planes' touched rows in L2
   * across the 25 taps; accumulation order unchanged. */
  for (int b = 0; b < c->nrows; b += BAND_ROWS) {
    c->by0 = c->y0 + b;
    c->bnrows = c->nrows - b < BAND_ROWS ? c->nrows - b : BAND_ROWS;
    c->ylo = c->by0 - 1 > 0 ? c->by0 - 1 : 0;
    c->yhi = c->by0 + c->bnrows < c->h ? c->by0 + c->bnrows
                                       : c->h - 1;
#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
    if (j->level == 2) pass_avx512(c);
    else if (j->level == 1) pass_avx(c);
    else
#endif
    pass_scalar(c);
  }
#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
  if (j->level == 2)
    finish_avx512(c, j->out, j->orn, j->ooff, j->ovar);
  else if (j->level == 1)
    finish_avx(c, j->out, j->orn, j->ooff, j->ovar);
  else
#endif
  finish_scalar(c, j->out, j->orn, j->ooff, j->ovar);
  return NULL;
}


CAMLprim value caml_denoise_pass(value cur, value var, value alb,
                                 value nrm, value avar, value nvar,
                                 value pp_alb, value pp_nrm,
                                 value out, value ovar_v,
                                 value guide_v, value params) {
  pass_ctx c;
  c.cur = &Double_field(cur, 0);
  c.var = &Double_field(var, 0);
  c.alb = &Double_field(alb, 0);
  c.nrm = &Double_field(nrm, 0);
  c.avar = &Double_field(avar, 0);
  c.nvar = &Double_field(nvar, 0);
  double *outp = &Double_field(out, 0);
  double *ovarp = Wosize_val(ovar_v) > 0
                  ? &Double_field(ovar_v, 0) : NULL;
  c.w = Int_val(Field(params, 0));
  c.h = Int_val(Field(params, 1));
  c.step = Int_val(Field(params, 2));
  c.y0 = Int_val(Field(params, 3));
  c.nrows = Int_val(Field(params, 4));
  if (c.w <= 0 || c.h <= 0 || c.y0 < 0 || c.nrows < 0
      || c.y0 + c.nrows > c.h)
    caml_invalid_argument("denoise_pass: bad geometry");
  size_t rn = (size_t)c.nrows * (size_t)c.w;
  int n = c.w * c.h;
  /* optional params[5]: pthread row-block count (default 1) */
  int nthreads = Wosize_val(params) >= 6
                 ? Int_val(Field(params, 5)) : 1;
  if (nthreads < 1) nthreads = 1;
  if (nthreads > 16) nthreads = 16;
  while (nthreads > 1 && c.nrows < nthreads * 8) nthreads--;
  c.guide_mode = Wosize_val(params) >= 7
                 ? Int_val(Field(params, 6)) : 0;
  c.guide = NULL;
  c.tap = 0;
  if (c.guide_mode != 0) {
    if (Wosize_val(guide_v) >= (size_t)25 * (size_t)n)
      c.guide = &Double_field(guide_v, 0);
    else
      c.guide_mode = 0;
  }
  int pp_cached = 0;
  double *pp = (double *)dn_alloc(16,
      (size_t)(n ? n : 1) * sizeof(double), &pp_cached);
  if (!pp) caml_raise_out_of_memory();
  c.pp_cur = pp;
  c.pp_alb = &Double_field(pp_alb, 0);
  c.pp_nrm = &Double_field(pp_nrm, 0);
  int level = 0;
#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
  level = simd_level();
  if (level == 2) pp_avx512(c.cur, pp, n);
  else if (level == 1) pp_avx(c.cur, pp, n);
  else
#endif
  {
    for (int i = 0; i < n; i++)
      pp[i] = c.cur[i] * c.cur[i] + c.cur[n + i] * c.cur[n + i]
            + c.cur[2 * n + i] * c.cur[2 * n + i];
  }
  /* dmap band: BAND rows + patch row each side */
  size_t dm = (size_t)(BAND_ROWS + 2) * (size_t)c.w;
  pass_job jobs[16];
  pthread_t tids[16];
  int spawned[16] = {0};
  for (int t = 0; t < nthreads; t++) {
    int r0 = (int)((long)c.nrows * t / nthreads);
    int r1 = (int)((long)c.nrows * (t + 1) / nthreads);
    pass_job *j = &jobs[t];
    j->c = c;
    j->c.y0 = c.y0 + r0;
    j->c.nrows = r1 - r0;
    size_t trn = (size_t)j->c.nrows * (size_t)c.w;
    j->blk_bytes = (5 * trn + dm) * sizeof(double);
    if (j->blk_bytes == 0) j->blk_bytes = sizeof(double);
    double *blk = (double *)dn_alloc(t, j->blk_bytes, &j->cached);
    j->blk = blk;
    if (blk) {
      memset(blk, 0, 5 * trn * sizeof(double));
      j->c.sums = blk;
      j->c.wsums = blk + 3 * trn;
      j->c.vsums = blk + 4 * trn;
      j->c.dmap = blk + 5 * trn;
    }
    j->out = outp;
    j->ovar = ovarp;
    j->orn = (int)rn;
    j->ooff = r0 * c.w;
    j->level = level;
    if (!blk) {
      for (int u = 0; u < t; u++)
        dn_free(u, jobs[u].blk, jobs[u].blk_bytes, jobs[u].cached);
      dn_free(16, pp, (size_t)(n ? n : 1) * sizeof(double),
              pp_cached);
      caml_raise_out_of_memory();
    }
  }
  if (nthreads == 1) {
    pass_worker(&jobs[0]);
  } else {
    for (int t = 1; t < nthreads; t++)
      spawned[t] = pthread_create(&tids[t], NULL, pass_worker,
                                  &jobs[t]) == 0;
    pass_worker(&jobs[0]);
    for (int t = 1; t < nthreads; t++) {
      if (spawned[t]) pthread_join(tids[t], NULL);
      else pass_worker(&jobs[t]); /* spawn failed: run inline */
    }
  }
  for (int t = 0; t < nthreads; t++)
    dn_free(t, jobs[t].blk, jobs[t].blk_bytes, jobs[t].cached);
  dn_free(16, pp, (size_t)(n ? n : 1) * sizeof(double), pp_cached);
  return Val_unit;
}

CAMLprim value caml_denoise_pass_bc(value *argv, int argn) {
  (void)argn;
  return caml_denoise_pass(argv[0], argv[1], argv[2], argv[3],
                           argv[4], argv[5], argv[6], argv[7],
                           argv[8], argv[9], argv[10], argv[11]);
}

/* Planar combine steps of denoise_planar (render.ml), same
 * per-element arithmetic as the OCaml loops they replace. */
CAMLprim value caml_denoise_light(value col_v, value alb_v,
                                  value var_v, value light_v,
                                  value lvar_v, value n_v) {
  int n = Int_val(n_v);
  const double *col = &Double_field(col_v, 0);
  const double *alb = &Double_field(alb_v, 0);
  const double *var = &Double_field(var_v, 0);
  double *light = &Double_field(light_v, 0);
  double *lvar = &Double_field(lvar_v, 0);
  for (int i = 0; i < n; i++) {
    double dx = alb[i] + 0.2, dy = alb[n + i] + 0.2;
    double dz = alb[2 * n + i] + 0.2;
    light[i] = col[i] / dx;
    light[n + i] = col[n + i] / dy;
    light[2 * n + i] = col[2 * n + i] / dz;
    lvar[i] = var[i] * ((1.0 / (dx * dx) + 1.0 / (dy * dy)
                         + 1.0 / (dz * dz)) / 3.0);
  }
  return Val_unit;
}
CAMLprim value caml_denoise_allow(value v_v, value more_v,
                                  value n_v, value undo_v) {
  int n = Int_val(n_v);
  double *v = &Double_field(v_v, 0);
  const double *more = &Double_field(more_v, 0);
  if (Bool_val(undo_v))
    for (int i = 0; i < n; i++) v[i] = v[i] * (1.0 / more[i]);
  else
    for (int i = 0; i < n; i++) v[i] = v[i] * more[i];
  return Val_unit;
}
CAMLprim value caml_denoise_final(value c_v, value alb_v,
                                  value n_v) {
  int n = Int_val(n_v);
  double *c = &Double_field(c_v, 0);
  const double *alb = &Double_field(alb_v, 0);
  for (int i = 0; i < n; i++) {
    c[i] = c[i] * (alb[i] + 0.2);
    c[n + i] = c[n + i] * (alb[n + i] + 0.2);
    c[2 * n + i] = c[2 * n + i] * (alb[2 * n + i] + 0.2);
  }
  return Val_unit;
}

CAMLprim value caml_denoise_light_bc(value *argv, int argn) {
  (void)argn;
  return caml_denoise_light(argv[0], argv[1], argv[2], argv[3],
                            argv[4], argv[5]);
}

/* ------------------------------------------------------------- f32 denoise
 * Upstream denoise verbatim (render.rt denoise_prep/denoise/
 * denoise_pass/denoise_band/apart): the image planes are f32
 * (set_pixel clamps min(x,1e15) then rounds to f32), prep /
 * light / allow / final are f64 math stored back to f32, and
 * the six NLM passes are f32x8.  Guide apart is upstream rel=0
 * form (len2-min-0.5v)/(2.5v+least), far=max(0,alb,nrm) scaled
 * (size+2noise)/(size+5noise); patch means replicate frame
 * edges and divide by 9; corner taps skipped (upstream i+j>3);
 * and the output
 * variance is sqrt(v*sqrt(v*var_in)) after v=wsum-normalised
 * vsum*r*r.  Guide cache (steps 1/2 run twice) stores raw
 * s=max(0,sa,sn) per tap/pixel, bit-identical reuse.
 * Layout: sections of 4 planes, each plane h rows of stride
 * w+16 f32 so 8-lane loads/stores past a row end stay in
 * padding, like upstream wide rows. */
typedef struct {
  float *col, *alb, *nrm; /* sections, 4 planes each */
  float *more;            /* 1 plane */
  int w, h, S;
  size_t P;               /* plane size h*S */
} dn32;
static float dn32_set(double x) {
  return (float)(x < 1e15 ? x : 1e15);
}
typedef struct {
  dn32 *d;
  const double *col, *var, *alb, *nrm, *avar, *nvar;
} dn32_fill_ctx;
static void dn32_fill_rows(void *ctxv, int ylo, int yhi) {
  dn32_fill_ctx *c = (dn32_fill_ctx *)ctxv;
  dn32 *d = c->d;
  int w = d->w, n = w * d->h;
  for (int y = ylo; y < yhi; y++) {
    for (int x = 0; x < w; x++) {
      int i = y * w + x;
      size_t o = (size_t)y * d->S + x;
      d->col[o] = dn32_set(c->col[i]);
      d->col[d->P + o] = dn32_set(c->col[n + i]);
      d->col[2 * d->P + o] = dn32_set(c->col[2 * n + i]);
      d->col[3 * d->P + o] = dn32_set(c->var[i]);
      d->alb[o] = dn32_set(c->alb[i]);
      d->alb[d->P + o] = dn32_set(c->alb[n + i]);
      d->alb[2 * d->P + o] = dn32_set(c->alb[2 * n + i]);
      d->alb[3 * d->P + o] = dn32_set(c->avar[i]);
      d->nrm[o] = dn32_set(c->nrm[i]);
      d->nrm[d->P + o] = dn32_set(c->nrm[n + i]);
      d->nrm[2 * d->P + o] = dn32_set(c->nrm[2 * n + i]);
      d->nrm[3 * d->P + o] = dn32_set(c->nvar[i]);
    }
  }
}
typedef struct {
  dn32 *d;
  float *out_col; /* 4 planes: q + var */
  float *out_avar, *out_nvar;
} dn32_prep_ctx;
static void dn32_prep_rows(void *ctxv, int ylo, int yhi) {
  dn32_prep_ctx *c = (dn32_prep_ctx *)ctxv;
  dn32 *d = c->d;
  int w = d->w, h = d->h;
  size_t P = d->P;
  for (int y = ylo; y < yhi; y++) {
    for (int x = 0; x < w; x++) {
      size_t o = (size_t)y * d->S + x;
      double cix = d->col[o], ciy = d->col[P + o], ciz = d->col[2 * P + o];
      double vx = d->col[3 * P + o], vy = d->alb[3 * P + o],
             vz = d->nrm[3 * P + o];
      double nmx = 0, nmy = 0, nmz = 0;
      double vsx = 0, vsy = 0, vsz = 0;
      double csx = 0, csy = 0, csz = 0;
      for (int k = 0; k < 9; k++) {
        int xx = x + (k % 3), yy = y + (k / 3);
        if (xx >= 1 && yy >= 1 && xx <= w && yy <= h) {
          size_t j = (size_t)(yy - 1) * d->S + (xx - 1);
          vsx += d->col[3 * P + j];
          vsy += d->alb[3 * P + j];
          vsz += d->nrm[3 * P + j];
          double ax = d->col[j], ay = d->col[P + j], az = d->col[2 * P + j];
          csx += ax; csy += ay; csz += az;
          if (k != 4) {
            nmx = nmx > ax ? nmx : ax;
            nmy = nmy > ay ? nmy : ay;
            nmz = nmz > az ? nmz : az;
          }
        }
      }
      double se = sqrt(vx) * 2.0;
      double qx = (cix > nmx * 2.0 + 0.02 && se > cix)
                      ? nmx * 2.0 + 0.02 : cix;
      double qy = (ciy > nmy * 2.0 + 0.02 && se > ciy)
                      ? nmy * 2.0 + 0.02 : ciy;
      double qz = (ciz > nmz * 2.0 + 0.02 && se > ciz)
                      ? nmz * 2.0 + 0.02 : ciz;
      double lum_q = 0.2126 * qx + 0.7152 * qy + 0.0722 * qz;
      double lum_c = 0.2126 * cix + 0.7152 * ciy + 0.0722 * ciz;
      double s = lum_q / (lum_c > 1e-30 ? lum_c : 1e-30);
      vsx *= 1.0 / 9.0; vsy *= 1.0 / 9.0; vsz *= 1.0 / 9.0;
      double mvx = vx > vsx ? vx : vsx;
      double mvy = vy > vsy ? vy : vsy;
      double mvz = vz > vsz ? vz : vsz;
      double share = vsx / (vsx + (csx * csx + csy * csy + csz * csz)
                                      / 81.0 + 1e-4);
      double cl = (share - 0.07) * 20.0;
      cl = cl > 0.0 ? cl : 0.0;
      cl = cl < 1.0 ? cl : 1.0;
      double more = 1.0 + 2.5 * cl / (1.0 + 20000.0 * (mvy + mvz));
      c->out_col[o] = dn32_set(qx);
      c->out_col[P + o] = dn32_set(qy);
      c->out_col[2 * P + o] = dn32_set(qz);
      c->out_col[3 * P + o] = dn32_set(mvx * s * s);
      c->out_avar[o] = (float)mvy;
      c->out_nvar[o] = (float)mvz;
      d->more[o] = (float)more;
    }
  }
}
static float dn32_apart_s(const float *p, const float *q, size_t P,
                          int i, int j, float vp, float vq,
                          float k, float rel, float least) {
  float ex = p[i] - q[j], ey = p[P + i] - q[P + j],
        ez = p[2 * P + i] - q[2 * P + j];
  float dot_e = ex * ex + ey * ey + ez * ez;
  float dot_p = p[i] * p[i] + p[P + i] * p[P + i]
              + p[2 * P + i] * p[2 * P + i];
  float dot_q = q[j] * q[j] + q[P + j] * q[P + j]
              + q[2 * P + j] * q[2 * P + j];
  float v = vp + vq;
  return (dot_e - vp - (vp < vq ? vp : vq))
       / (k * v + rel * (dot_p + dot_q) + least);
}
/* upstream apart() with rel=0 (guide): (len2-min-0.5v)/(2.5v+least) */
static float dn32_guide_s(const float *p, const float *q, size_t P,
                          int i, int j, float vp, float vq,
                          float least) {
  float ex = p[i] - q[j], ey = p[P + i] - q[P + j],
        ez = p[2 * P + i] - q[2 * P + j];
  float v = vp + vq;
  return (ex * ex + ey * ey + ez * ez - (vp < vq ? vp : vq)
          - 0.5f * v)
       / (2.5f * v + least);
}
typedef struct {
  dn32 *d;
  const float *cur;
  float *out;
  float *guide;
  int guide_mode; /* 0 none 1 fill 2 use */
  int step, y0, y1, level;
  float *blk;
  size_t blk_bytes;
  int cached, slot;
} dn32_job;
/* One tap pixel, scalar f32: shared by the scalar band and the
 * AVX band's tail (vector chunks only run where all 8 lanes are
 * inside [lo,hi), so no overshoot lane pollutes sums at the
 * right edge -- upstream's wide-row stores do pollute there,
 * with padding-dependent values; excluding the pollution is
 * the deterministic form and matches the scalar band). */
static void dn32_main_pixel(dn32_job *jb, int tap, int ox, int oy,
                            float ky, int own, int y, int z, int x,
                            float mean, const float *col,
                            float *sums, int rb) {
  dn32 *d = jb->d;
  int S = d->S;
  size_t P = d->P;
  int back = jb->step * 2;
  int j = x + ox - back;
  const float *p = jb->cur + (size_t)y * S;
  const float *q = jb->cur + (size_t)z * S;
  float m = (col[x] + col[x + 1] + col[x + 2]) * mean;
  float g = ky;
  if (!own) {
    float s;
    if (jb->guide_mode == 2) {
      s = jb->guide[(size_t)tap * P + (size_t)y * S + x];
    } else {
      const float *ta = d->alb + (size_t)y * S;
      const float *tqa = d->alb + (size_t)z * S;
      const float *tn = d->nrm + (size_t)y * S;
      const float *tqn = d->nrm + (size_t)z * S;
      s = 0;
      float sa = dn32_guide_s(ta, tqa, P, x, j,
                              ta[3 * P + x], tqa[3 * P + j],
                              0.006f);
      s = s > sa ? s : sa;
      float sn = dn32_guide_s(tn, tqn, P, x, j,
                              tn[3 * P + x], tqn[3 * P + j],
                              0.036f);
      s = s > sn ? s : sn;
      if (jb->guide_mode == 1)
        jb->guide[(size_t)tap * P + (size_t)y * S + x] = s;
    }
    float cx = p[x], cy = p[P + x], cz = p[2 * P + x];
    float l = 1e-4f + cx * cx + cy * cy + cz * cz;
    s = s * ((l + 2.0f * p[3 * P + x]) / (l + 5.0f * p[3 * P + x]));
    float mx = s > m ? s : m;
    float f = 1.0f - 0.25f * mx;
    f = f > 0.0f ? f : 0.0f;
    f = f * f;
    g = f * f * ky;
  }
  size_t o = (size_t)(y - jb->y0) * S + x;
  sums[o] += q[j] * g;
  sums[(size_t)rb * S + o] += q[P + j] * g;
  sums[(size_t)2 * rb * S + o] += q[2 * P + j] * g;
  sums[(size_t)3 * rb * S + o] += q[3 * P + j] * g * g;
  sums[(size_t)4 * rb * S + o] += g;
}
static void dn32_finish_pixel(dn32_job *jb, int y, int x,
                              const float *sums, int rb) {
  dn32 *d = jb->d;
  int S = d->S;
  size_t P = d->P;
  size_t row = (size_t)(y - jb->y0) * S;
  float ws = sums[(size_t)4 * rb * S + row + x];
  float r = 1.0f / (ws > 1e-30f ? ws : 1e-30f);
  size_t o = (size_t)y * S + x;
  jb->out[o] = sums[row + x] * r;
  jb->out[P + o] = sums[(size_t)rb * S + row + x] * r;
  jb->out[2 * P + o] = sums[(size_t)2 * rb * S + row + x] * r;
  float v = sums[(size_t)3 * rb * S + row + x] * r;
  v = v * r;
  v = sqrtf(v * sqrtf(v * jb->cur[3 * P + o]));
  jb->out[3 * P + o] = v;
}
static void dn32_band_scalar(dn32_job *jb) {
  dn32 *d = jb->d;
  int w = d->w, h = d->h, S = d->S, step = jb->step;
  size_t P = d->P;
  int rb = jb->y1 - jb->y0;
  float *sums = jb->blk;                 /* 5*rb*S */
  float *dist = sums + (size_t)5 * rb * S; /* (rb+2)*S */
  float *col = dist + (size_t)(rb + 2) * S; /* S */
  static const float kernel[5] = {0.0625f, 0.25f, 0.375f, 0.25f, 0.0625f};
  int back = step * 2;
  for (int tap = 0; tap < 25; tap++) {
    if (tap == 0 || tap == 4 || tap == 20 || tap == 24) continue;
    int ox = (tap % 5) * step, oy = (tap / 5) * step;
    float ky = kernel[tap % 5] * kernel[tap / 5];
    int own = tap == 12;
    int lo = (back > ox ? back : ox) - ox;
    int hi = w + back > ox ? w + back - ox : 0;
    if (hi > w) hi = w;
    int top = (back > oy ? back : oy) - oy;
    int end = h + back > oy ? h + back - oy : 0;
    if (end > h) end = h;
    if (lo >= hi) continue;
    int first = jb->y0 > 1 ? jb->y0 - 1 : 0;
    if (first < top) first = top;
    int last = jb->y1 + 1 < end ? jb->y1 + 1 : end;
    if (!own) {
      for (int y = first; y < last; y++) {
        const float *p = jb->cur + (size_t)y * S;
        const float *q = jb->cur + (size_t)(y + oy - back) * S;
        float *drow = dist + (size_t)(y - jb->y0 + 1) * S;
        for (int x = lo; x < hi; x++) {
          int j = x + ox - back;
          drow[x] = dn32_apart_s(p, q, P, x, j,
                                 p[3 * P + x], q[3 * P + j],
                                 0.5f, 2e-4f, 3e-6f);
        }
      }
    }
    int ystart = jb->y0 > top ? jb->y0 : top;
    int yend = jb->y1 < end ? jb->y1 : end;
    for (int y = ystart; y < yend; y++) {
      int r0 = y - 1 < top ? top : y - 1;
      int r2 = y + 1 > end - 1 ? end - 1 : y + 1;
      for (int x = lo; x < hi; x++) {
        col[x + 1] = dist[(size_t)(r0 - jb->y0 + 1) * S + x]
                   + dist[(size_t)(y - jb->y0 + 1) * S + x]
                   + dist[(size_t)(r2 - jb->y0 + 1) * S + x];
      }
      col[lo] = col[lo + 1];
      col[hi + 1] = col[hi];
      int z = y + oy - back;
      float mean = 1.0f / 9.0f;
      for (int x = lo; x < hi; x++)
        dn32_main_pixel(jb, tap, ox, oy, ky, own, y, z, x,
                        mean, col, sums, rb);
    }
  }
  for (int y = jb->y0; y < jb->y1; y++)
    for (int x = 0; x < w; x++)
      dn32_finish_pixel(jb, y, x, sums, rb);
}
#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
#define TARGET_AVX2 __attribute__((target("avx2")))
TARGET_AVX2 static inline __m256 dn32_most(__m256 a, __m256 b) {
  return _mm256_blendv_ps(b, a, _mm256_cmp_ps(a, b, _CMP_GT_OQ));
}
TARGET_AVX2 static inline __m256 dn32_apart_v(
    const float *p, const float *q, size_t P, int i, int j,
    __m256 vp, __m256 vq, float k, float rel, float least) {
  __m256 ex = _mm256_sub_ps(_mm256_loadu_ps(p + i),
                            _mm256_loadu_ps(q + j));
  __m256 ey = _mm256_sub_ps(_mm256_loadu_ps(p + P + i),
                            _mm256_loadu_ps(q + P + j));
  __m256 ez = _mm256_sub_ps(_mm256_loadu_ps(p + 2 * P + i),
                            _mm256_loadu_ps(q + 2 * P + j));
  __m256 dot_e = _mm256_add_ps(
      _mm256_add_ps(_mm256_mul_ps(ex, ex), _mm256_mul_ps(ey, ey)),
      _mm256_mul_ps(ez, ez));
  __m256 px = _mm256_loadu_ps(p + i), py = _mm256_loadu_ps(p + P + i),
         pz = _mm256_loadu_ps(p + 2 * P + i);
  __m256 qx = _mm256_loadu_ps(q + j), qy = _mm256_loadu_ps(q + P + j),
         qz = _mm256_loadu_ps(q + 2 * P + j);
  __m256 dot_p = _mm256_add_ps(
      _mm256_add_ps(_mm256_mul_ps(px, px), _mm256_mul_ps(py, py)),
      _mm256_mul_ps(pz, pz));
  __m256 dot_q = _mm256_add_ps(
      _mm256_add_ps(_mm256_mul_ps(qx, qx), _mm256_mul_ps(qy, qy)),
      _mm256_mul_ps(qz, qz));
  __m256 v = _mm256_add_ps(vp, vq);
  __m256 mn = _mm256_blendv_ps(vq, vp, _mm256_cmp_ps(vp, vq, _CMP_LT_OQ));
  __m256 num = _mm256_sub_ps(_mm256_sub_ps(dot_e, vp), mn);
  __m256 den = _mm256_add_ps(
      _mm256_add_ps(_mm256_mul_ps(_mm256_set1_ps(k), v),
                    _mm256_mul_ps(_mm256_set1_ps(rel),
                                  _mm256_add_ps(dot_p, dot_q))),
      _mm256_set1_ps(least));
  return _mm256_div_ps(num, den);
}
TARGET_AVX2 static inline __m256 dn32_guide_v(
    const float *p, const float *q, size_t P, int i, int j,
    __m256 vp, __m256 vq, float least) {
  __m256 ex = _mm256_sub_ps(_mm256_loadu_ps(p + i),
                            _mm256_loadu_ps(q + j));
  __m256 ey = _mm256_sub_ps(_mm256_loadu_ps(p + P + i),
                            _mm256_loadu_ps(q + P + j));
  __m256 ez = _mm256_sub_ps(_mm256_loadu_ps(p + 2 * P + i),
                            _mm256_loadu_ps(q + 2 * P + j));
  __m256 dot_e = _mm256_add_ps(
      _mm256_add_ps(_mm256_mul_ps(ex, ex), _mm256_mul_ps(ey, ey)),
      _mm256_mul_ps(ez, ez));
  __m256 v = _mm256_add_ps(vp, vq);
  __m256 mn = _mm256_blendv_ps(vq, vp, _mm256_cmp_ps(vp, vq, _CMP_LT_OQ));
  __m256 num = _mm256_sub_ps(
      _mm256_sub_ps(dot_e, mn),
      _mm256_mul_ps(_mm256_set1_ps(0.5f), v));
  __m256 den = _mm256_add_ps(
      _mm256_mul_ps(_mm256_set1_ps(2.5f), v),
      _mm256_set1_ps(least));
  return _mm256_div_ps(num, den);
}
TARGET_AVX2 static void dn32_band_avx2(dn32_job *jb) {
  dn32 *d = jb->d;
  int w = d->w, h = d->h, S = d->S, step = jb->step;
  size_t P = d->P;
  int rb = jb->y1 - jb->y0;
  float *sums = jb->blk;
  float *dist = sums + (size_t)5 * rb * S;
  float *col = dist + (size_t)(rb + 2) * S;
  static const float kernel[5] = {0.0625f, 0.25f, 0.375f, 0.25f, 0.0625f};
  int back = step * 2;
  __m256 zero = _mm256_setzero_ps(), one = _mm256_set1_ps(1.0f);
  for (int tap = 0; tap < 25; tap++) {
    if (tap == 0 || tap == 4 || tap == 20 || tap == 24) continue;
    int ox = (tap % 5) * step, oy = (tap / 5) * step;
    float kyf = kernel[tap % 5] * kernel[tap / 5];
    __m256 ky = _mm256_set1_ps(kyf);
    int own = tap == 12;
    int lo = (back > ox ? back : ox) - ox;
    int hi = w + back > ox ? w + back - ox : 0;
    if (hi > w) hi = w;
    int top = (back > oy ? back : oy) - oy;
    int end = h + back > oy ? h + back - oy : 0;
    if (end > h) end = h;
    if (lo >= hi) continue;
    int first = jb->y0 > 1 ? jb->y0 - 1 : 0;
    if (first < top) first = top;
    int last = jb->y1 + 1 < end ? jb->y1 + 1 : end;
    if (!own) {
      for (int y = first; y < last; y++) {
        const float *p = jb->cur + (size_t)y * S;
        const float *q = jb->cur + (size_t)(y + oy - back) * S;
        float *drow = dist + (size_t)(y - jb->y0 + 1) * S;
        int x = lo;
        for (; x + 8 <= hi; x += 8) {
          int j = x + ox - back;
          __m256 dv = dn32_apart_v(
              p, q, P, x, j,
              _mm256_loadu_ps(p + 3 * P + x),
              _mm256_loadu_ps(q + 3 * P + j),
              0.5f, 2e-4f, 3e-6f);
          _mm256_storeu_ps(drow + x, dv);
        }
        for (; x < hi; x++) {
          int j = x + ox - back;
          drow[x] = dn32_apart_s(p, q, P, x, j,
                                 p[3 * P + x], q[3 * P + j],
                                 0.5f, 2e-4f, 3e-6f);
        }
      }
    }
    int ystart = jb->y0 > top ? jb->y0 : top;
    int yend = jb->y1 < end ? jb->y1 : end;
    for (int y = ystart; y < yend; y++) {
      int r0 = y - 1 < top ? top : y - 1;
      int r2 = y + 1 > end - 1 ? end - 1 : y + 1;
      int cx8 = lo;
      for (; cx8 + 8 <= hi; cx8 += 8) {
        __m256 ssum = _mm256_add_ps(
            _mm256_add_ps(_mm256_loadu_ps(
                dist + (size_t)(r0 - jb->y0 + 1) * S + cx8),
              _mm256_loadu_ps(
                dist + (size_t)(y - jb->y0 + 1) * S + cx8)),
            _mm256_loadu_ps(
                dist + (size_t)(r2 - jb->y0 + 1) * S + cx8));
        _mm256_storeu_ps(col + cx8 + 1, ssum);
      }
      for (; cx8 < hi; cx8++) {
        col[cx8 + 1] = dist[(size_t)(r0 - jb->y0 + 1) * S + cx8]
                     + dist[(size_t)(y - jb->y0 + 1) * S + cx8]
                     + dist[(size_t)(r2 - jb->y0 + 1) * S + cx8];
      }
      col[lo] = col[lo + 1];
      col[hi + 1] = col[hi];
      int z = y + oy - back;
      const float *p = jb->cur + (size_t)y * S;
      const float *q = jb->cur + (size_t)z * S;
      const float *ta = d->alb + (size_t)y * S;
      const float *tqa = d->alb + (size_t)z * S;
      const float *tn = d->nrm + (size_t)y * S;
      const float *tqn = d->nrm + (size_t)z * S;
      size_t row = (size_t)(y - jb->y0) * S;
      float meanf = 1.0f / 9.0f;
      __m256 mean = _mm256_set1_ps(meanf);
      int x = lo;
      for (; x + 8 <= hi; x += 8) {
        int j = x + ox - back;
        __m256 m = _mm256_mul_ps(
            _mm256_add_ps(
                _mm256_add_ps(_mm256_loadu_ps(col + x),
                              _mm256_loadu_ps(col + x + 1)),
                _mm256_loadu_ps(col + x + 2)),
            mean);
        __m256 g = ky;
        if (!own) {
          __m256 s;
          if (jb->guide_mode == 2) {
            s = _mm256_loadu_ps(jb->guide + (size_t)tap * P
                                + (size_t)y * S + x);
          } else {
            s = zero;
            s = dn32_most(s, dn32_guide_v(
                ta, tqa, P, x, j,
                _mm256_loadu_ps(ta + 3 * P + x),
                _mm256_loadu_ps(tqa + 3 * P + j),
                0.006f));
            s = dn32_most(s, dn32_guide_v(
                tn, tqn, P, x, j,
                _mm256_loadu_ps(tn + 3 * P + x),
                _mm256_loadu_ps(tqn + 3 * P + j),
                0.036f));
            if (jb->guide_mode == 1)
              _mm256_storeu_ps(jb->guide + (size_t)tap * P
                               + (size_t)y * S + x, s);
          }
          __m256 cx = _mm256_loadu_ps(p + x);
          __m256 cy = _mm256_loadu_ps(p + P + x);
          __m256 cz = _mm256_loadu_ps(p + 2 * P + x);
          __m256 l = _mm256_add_ps(
              _mm256_add_ps(
                  _mm256_add_ps(_mm256_set1_ps(1e-4f),
                                _mm256_mul_ps(cx, cx)),
                  _mm256_mul_ps(cy, cy)),
              _mm256_mul_ps(cz, cz));
          __m256 noise = _mm256_loadu_ps(p + 3 * P + x);
          s = _mm256_mul_ps(s, _mm256_div_ps(
              _mm256_add_ps(l, _mm256_mul_ps(
                  _mm256_set1_ps(2.0f), noise)),
              _mm256_add_ps(l, _mm256_mul_ps(
                  _mm256_set1_ps(5.0f), noise))));
          __m256 f = _mm256_sub_ps(
              one, _mm256_mul_ps(_mm256_set1_ps(0.25f),
                                 dn32_most(s, m)));
          f = dn32_most(f, zero);
          f = _mm256_mul_ps(f, f);
          g = _mm256_mul_ps(_mm256_mul_ps(f, f), ky);
        }
        size_t o = row + x;
        _mm256_storeu_ps(sums + o, _mm256_add_ps(
            _mm256_loadu_ps(sums + o),
            _mm256_mul_ps(_mm256_loadu_ps(q + j), g)));
        _mm256_storeu_ps(sums + (size_t)rb * S + o, _mm256_add_ps(
            _mm256_loadu_ps(sums + (size_t)rb * S + o),
            _mm256_mul_ps(_mm256_loadu_ps(q + P + j), g)));
        _mm256_storeu_ps(sums + (size_t)2 * rb * S + o, _mm256_add_ps(
            _mm256_loadu_ps(sums + (size_t)2 * rb * S + o),
            _mm256_mul_ps(_mm256_loadu_ps(q + 2 * P + j), g)));
        _mm256_storeu_ps(sums + (size_t)3 * rb * S + o, _mm256_add_ps(
            _mm256_loadu_ps(sums + (size_t)3 * rb * S + o),
            _mm256_mul_ps(_mm256_mul_ps(
                _mm256_loadu_ps(q + 3 * P + j), g), g)));
        _mm256_storeu_ps(sums + (size_t)4 * rb * S + o, _mm256_add_ps(
            _mm256_loadu_ps(sums + (size_t)4 * rb * S + o), g));
      }
      for (; x < hi; x++)
        dn32_main_pixel(jb, tap, ox, oy, kyf, own, y, z, x,
                        meanf, col, sums, rb);
    }
  }
  for (int y = jb->y0; y < jb->y1; y++) {
    size_t row = (size_t)(y - jb->y0) * S;
    const float *var_in = jb->cur + 3 * P + (size_t)y * S;
    int x = 0;
    for (; x + 8 <= w; x += 8) {
      __m256 ws = _mm256_loadu_ps(sums + (size_t)4 * rb * S + row + x);
      __m256 r = _mm256_div_ps(one, dn32_most(
          ws, _mm256_set1_ps(1e-30f)));
      size_t o = (size_t)y * S + x;
      _mm256_storeu_ps(jb->out + o, _mm256_mul_ps(
          _mm256_loadu_ps(sums + row + x), r));
      _mm256_storeu_ps(jb->out + P + o, _mm256_mul_ps(
          _mm256_loadu_ps(sums + (size_t)rb * S + row + x), r));
      _mm256_storeu_ps(jb->out + 2 * P + o, _mm256_mul_ps(
          _mm256_loadu_ps(sums + (size_t)2 * rb * S + row + x), r));
      __m256 v = _mm256_mul_ps(
          _mm256_loadu_ps(sums + (size_t)3 * rb * S + row + x), r);
      v = _mm256_mul_ps(v, r);
      v = _mm256_sqrt_ps(_mm256_mul_ps(
          v, _mm256_sqrt_ps(_mm256_mul_ps(
              v, _mm256_loadu_ps(var_in + x)))));
      _mm256_storeu_ps(jb->out + 3 * P + o, v);
    }
    for (; x < w; x++)
      dn32_finish_pixel(jb, y, x, sums, rb);
  }
}
#endif
static void *dn32_worker(void *arg) {
  dn32_job *jb = (dn32_job *)arg;
#if DENOISE_X86 && (defined(__GNUC__) || defined(__clang__))
  if (jb->level >= 1) { dn32_band_avx2(jb); return NULL; }
#endif
  dn32_band_scalar(jb);
  return NULL;
}
static int dn32_pass(dn32 *d, const float *cur, float *out, int step,
                     int nworkers, float *guide, int guide_mode) {
  if (nworkers > 16) nworkers = 16;
  if (nworkers < 1) nworkers = 1;
  while (nworkers > 1 && d->h < nworkers * 4) nworkers--;
  dn32_job jobs[16];
  pthread_t tids[16];
  int spawned[16] = {0};
  int level = simd_level();
  for (int t = 0; t < nworkers; t++) {
    dn32_job *jb = &jobs[t];
    jb->d = d; jb->cur = cur; jb->out = out;
    jb->guide = guide; jb->guide_mode = guide ? guide_mode : 0;
    jb->step = step; jb->level = level; jb->slot = t;
    jb->y0 = (int)((long)d->h * t / nworkers);
    jb->y1 = (int)((long)d->h * (t + 1) / nworkers);
    int rb = jb->y1 - jb->y0;
    jb->blk_bytes = ((size_t)5 * rb * d->S
                     + (size_t)(rb + 2) * d->S + d->S) * sizeof(float);
    jb->blk = (float *)dn_alloc(t, jb->blk_bytes, &jb->cached);
    if (!jb->blk) {
      for (int u = 0; u < t; u++)
        dn_free(u, jobs[u].blk, jobs[u].blk_bytes, jobs[u].cached);
      return 0;
    }
    memset(jb->blk, 0, jb->blk_bytes);
  }
  if (nworkers == 1) dn32_worker(&jobs[0]);
  else {
    for (int t = 1; t < nworkers; t++)
      spawned[t] = pthread_create(&tids[t], NULL, dn32_worker,
                                  &jobs[t]) == 0;
    dn32_worker(&jobs[0]);
    for (int t = 1; t < nworkers; t++) {
      if (spawned[t]) pthread_join(tids[t], NULL);
      else dn32_worker(&jobs[t]);
    }
  }
  for (int t = 0; t < nworkers; t++)
    dn_free(t, jobs[t].blk, jobs[t].blk_bytes, jobs[t].cached);
  return 1;
}
typedef struct {
  dn32 *d;
  float *a; /* filtered albedo section */
} dn32_light_ctx;
static void dn32_light_rows(void *ctxv, int ylo, int yhi) {
  dn32_light_ctx *c = (dn32_light_ctx *)ctxv;
  dn32 *d = c->d;
  size_t P = d->P;
  for (int y = ylo; y < yhi; y++) {
    for (int x = 0; x < d->w; x++) {
      size_t o = (size_t)y * d->S + x;
      double dx = (double)c->a[o] + 0.2;
      double dy = (double)c->a[P + o] + 0.2;
      double dz = (double)c->a[2 * P + o] + 0.2;
      double ix = 1.0 / dx, iy = 1.0 / dy, iz = 1.0 / dz;
      double v = (double)d->col[3 * P + o]
               * ((ix * ix + iy * iy + iz * iz) / 3.0);
      d->col[o] = dn32_set((double)d->col[o] * ix);
      d->col[P + o] = dn32_set((double)d->col[P + o] * iy);
      d->col[2 * P + o] = dn32_set((double)d->col[2 * P + o] * iz);
      d->col[3 * P + o] = dn32_set(v);
    }
  }
}
typedef struct {
  dn32 *d;
  float *c;
  int undo;
} dn32_allow_ctx;
static void dn32_allow_rows(void *ctxv, int ylo, int yhi) {
  dn32_allow_ctx *c = (dn32_allow_ctx *)ctxv;
  dn32 *d = c->d;
  size_t P = d->P;
  for (int y = ylo; y < yhi; y++) {
    for (int x = 0; x < d->w; x++) {
      size_t o = (size_t)y * d->S + x;
      double m = d->more[o];
      float *v = c->c + 3 * P + o;
      *v = (float)((double)*v * (c->undo ? 1.0 / m : m));
    }
  }
}
typedef struct {
  dn32 *d;
  float *c, *a;
  double *out;
} dn32_final_ctx;
static void dn32_final_rows(void *ctxv, int ylo, int yhi) {
  dn32_final_ctx *c = (dn32_final_ctx *)ctxv;
  dn32 *d = c->d;
  size_t P = d->P;
  int n = d->w * d->h;
  for (int y = ylo; y < yhi; y++) {
    for (int x = 0; x < d->w; x++) {
      size_t o = (size_t)y * d->S + x;
      int i = y * d->w + x;
      c->out[i] = dn32_set((double)c->c[o]
                           * ((double)c->a[o] + 0.2));
      c->out[n + i] = dn32_set((double)c->c[P + o]
                               * ((double)c->a[P + o] + 0.2));
      c->out[2 * n + i] = dn32_set((double)c->c[2 * P + o]
                                   * ((double)c->a[2 * P + o] + 0.2));
    }
  }
}
/* col var alb nrm avar nvar out params[w h nworkers guide] */
CAMLprim value caml_denoise_f32(value col_v, value var_v, value alb_v,
                               value nrm_v, value avar_v, value nvar_v,
                               value out_v, value params) {
  int w = Int_val(Field(params, 0));
  int h = Int_val(Field(params, 1));
  int nworkers = Wosize_val(params) >= 3
                 ? Int_val(Field(params, 2)) : 1;
  int use_guide = Wosize_val(params) >= 4
                  ? Int_val(Field(params, 3)) : 1;
  if (w <= 0 || h <= 0)
    caml_invalid_argument("denoise_f32: bad size");
  dn32 d;
  d.w = w; d.h = h; d.S = w + 16;
  d.P = (size_t)h * d.S;
  size_t sec = 4 * d.P * sizeof(float);
  d.col = calloc(1, sec);
  d.alb = calloc(1, sec);
  d.nrm = calloc(1, sec);
  d.more = calloc(1, d.P * sizeof(float));
  float *a = calloc(1, sec);
  float *csec = calloc(1, sec);
  float *prep_col = calloc(1, sec);
  float *prep_avar = calloc(1, d.P * sizeof(float));
  float *prep_nvar = calloc(1, d.P * sizeof(float));
  float *guide1 = NULL, *guide2 = NULL;
  if (use_guide && (long)w * h <= 524288) {
    guide1 = malloc(25 * d.P * sizeof(float));
    guide2 = malloc(25 * d.P * sizeof(float));
    if (!guide1 || !guide2) {
      free(guide1); free(guide2);
      guide1 = guide2 = NULL;
    }
  }
  if (!d.col || !d.alb || !d.nrm || !d.more || !a || !csec
      || !prep_col || !prep_avar || !prep_nvar) {
    free(d.col); free(d.alb); free(d.nrm); free(d.more);
    free(a); free(csec); free(prep_col);
    free(prep_avar); free(prep_nvar);
    free(guide1); free(guide2);
    caml_raise_out_of_memory();
  }
  dn32_fill_ctx fc = { &d,
    &Double_field(col_v, 0), &Double_field(var_v, 0),
    &Double_field(alb_v, 0), &Double_field(nrm_v, 0),
    &Double_field(avar_v, 0), &Double_field(nvar_v, 0) };
  dn_parallel_rows(h, nworkers, dn32_fill_rows, &fc);
  dn32_prep_ctx pc = { &d, prep_col, prep_avar, prep_nvar };
  dn_parallel_rows(h, nworkers, dn32_prep_rows, &pc);
  free(d.col);
  d.col = prep_col;
  memcpy(d.alb + 3 * d.P, prep_avar, d.P * sizeof(float));
  memcpy(d.nrm + 3 * d.P, prep_nvar, d.P * sizeof(float));
  free(prep_avar); free(prep_nvar);
  int ok = dn32_pass(&d, d.alb, a, 1, nworkers, guide1, 1)
        && dn32_pass(&d, a, csec, 2, nworkers, guide2, 1);
  /* csec holds filtered albedo; swap roles: a <-> csec */
  float *tmp = a; a = csec; csec = tmp;
  dn32_light_ctx lc = { &d, a };
  dn_parallel_rows(h, nworkers, dn32_light_rows, &lc);
  ok = ok && dn32_pass(&d, d.col, csec, 1, nworkers, guide1, 2);
  dn32_allow_ctx ac = { &d, csec, 0 };
  dn_parallel_rows(h, nworkers, dn32_allow_rows, &ac);
  ok = ok && dn32_pass(&d, csec, d.col, 2, nworkers, guide2, 2);
  tmp = csec; csec = d.col; d.col = tmp;
  ac.c = csec; ac.undo = 1;
  dn_parallel_rows(h, nworkers, dn32_allow_rows, &ac);
  ok = ok && dn32_pass(&d, csec, d.col, 4, nworkers, NULL, 0);
  tmp = csec; csec = d.col; d.col = tmp;
  ac.c = csec; ac.undo = 0;
  dn_parallel_rows(h, nworkers, dn32_allow_rows, &ac);
  ok = ok && dn32_pass(&d, csec, d.col, 8, nworkers, NULL, 0);
  tmp = csec; csec = d.col; d.col = tmp;
  dn32_final_ctx xc = { &d, csec, a, &Double_field(out_v, 0) };
  dn_parallel_rows(h, nworkers, dn32_final_rows, &xc);
  free(d.col); free(d.alb); free(d.nrm); free(d.more);
  free(a); free(csec); free(guide1); free(guide2);
  if (!ok) caml_raise_out_of_memory();
  return Val_unit;
}
CAMLprim value caml_denoise_f32_bc(value *argv, int argn) {
  (void)argn;
  return caml_denoise_f32(argv[0], argv[1], argv[2], argv[3],
                          argv[4], argv[5], argv[6], argv[7]);
}
