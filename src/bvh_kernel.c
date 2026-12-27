/* bvh_kernel.c -- SIMD ray/BVH hot kernel for src/render.ml.
 *
 * Why: OCaml has no SIMD. The scalar wide-BVH traversal in render.ml
 * (8 child boxes + <=4 triangles per leaf, all scalar double lanes)
 * is the render hot path; upstream bob (src/render.rt) does the same
 * traversal as f32x8 box tests + f64x4 triangle quads. This stub
 * copies that shape in C with AVX2 intrinsics and is called from
 * OCaml per ray. spp/quality are untouched: same tree, same leaves,
 * same hit semantics as render.ml intersect/occluded (see below).
 *
 * ------------------------------------------------------------------
 * OCaml interface (declare in render.ml; nothing else changes shape)
 *
 *   external bvh_register :
 *     float array -> float array -> int array -> int array ->
 *     int array -> int -> int
 *     = "caml_bvh_register_bc" "caml_bvh_register"
 *   (* tri_flat box_flat kid_code kid_count order mode -> handle.
 *      The handle is a plain int into a C table (slot + generation,
 *      so a stale handle after release misses safely instead of
 *      aliasing a new scene). Wrap it so the scene is freed with
 *      the bvh record:
 *        type bvh_kernel = { k : int }
 *        let kernel_of bvh mode =
 *          let h = { k = bvh_register bvh.tri_flat bvh.box_flat
 *                          bvh.kid_code bvh.kid_count bvh.order mode } in
 *          Gc.finalise (fun h -> bvh_release h.k) h; h
 *      ([@@unboxed] cannot be used here: it requires every argument
 *      and the result to be float/int32/int64/nativeint, which
 *      excludes the handle and the out array; boxed float arguments
 *      would allocate seven boxes per ray. A caller-owned ray
 *      scratch array is the allocation-free shape.) *)
 *   external bvh_release : int -> unit = "caml_bvh_release"
 *   external bvh_caps : unit -> int = "caml_bvh_caps"
 *   (* bit0: AVX2 path usable, bit1: FMA, bit2: x86 *)
 *   external bvh_intersect : int -> float array -> float array -> int
 *     = "caml_bvh_intersect" [@@noalloc]
 *   (* handle ray out -> prim index or -1; ray.(0..6) =
 *      ox oy oz dx dy dz tmax, on hit out.(0)=t out.(1)=u out.(2)=v.
 *      prim is the original triangle index (render.ml order
 *      mapping), so shading code indexing bvh.tris.(prim) is
 *      unchanged. ray/out are caller-owned scratch (reuse module
 *      arrays, like trav_f; intersect is already non-reentrant);
 *      no allocation. *)
 *   external bvh_occluded : int -> float array -> bool
 *     = "caml_bvh_occluded" [@@noalloc]
 *   external bvh_batch :
 *     int -> float array -> float array -> int -> unit
 *     = "caml_bvh_batch"
 *   (* rays: 7 doubles/ray (ox oy oz dx dy dz tmax);
 *      hits: 4 doubles/ray (t u v prim-as-float, prim -1 = miss).
 *      Holds the OCaml runtime lock for the whole batch (the arrays
 *      must not move under us); chunk to <=64k rays if other OCaml
 *      threads must stay responsive. Row workers are forked
 *      processes, so this does not serialise rendering. *)
 *
 * Registration takes the flat tables build_bvh already builds
 * (tri_flat AoS 9 doubles/tri in leaf order, box_flat AoS 48
 * doubles/wide node, kid_code/kid_count/order with their existing
 * encoding) and repacks once, in C, into the SoA layout below in
 * 32-byte-aligned C-owned memory. Per-scene O(n) copy; afterwards
 * the OCaml tables may be GC'd (render.ml keeps tris/order for
 * shading anyway). Wiring is therefore: add a kernel field to the
 * bvh record, register at the end of build_bvh, and swap the bodies
 * of intersect/occluded for kernel calls (keep the scalar bodies
 * behind an env flag for differential debugging). blender_common
 * needs no change. Forked row workers inherit the registered scene
 * copy-on-write; registering per worker also works.
 *
 * mode: 0 = exact (default), 1 = f32x8 approximate (see below).
 *
 * ------------------------------------------------------------------
 * Internal SoA layout (blocked SoA / AoSoA, all 32B aligned)
 *
 * Wide node (224B): float b[6][8] = lox loy loz hix hiy hiz, each
 *   row the 8 child lanes (one __m256 load per row); int32 kid[8]
 *   with render.ml encoding (0 empty, >0 wide kid-1, <0 leaf table
 *   index -kid-1); uint8 kidmask of non-empty lanes. Box bounds are
 *   cast double->float rounded outward one ulp (lo down, hi up,
 *   upstream below()), empty lanes lo=+inf hi=-inf.
 * Leaf table entry: {int32 quad0, nquad, count} -- a leaf of count
 *   triangles (normally <=4; the degenerate-centroid leaf in
 *   build_bvh can be larger) is nquad consecutive quads/octets.
 * Exact quad (320B): double p[9][4] = p0x p0y p0z e1x e1y e1z
 *   e2x e2y e2z, each row 4 triangle lanes (one __m256d load);
 *   int32 was[4] = original triangle indices, -1 padding lanes
 *   (zero triangle, det=0, never accepted).
 * Approx octet (320B): float p[9][8] likewise, int32 was[8].
 *
 * ------------------------------------------------------------------
 * Semantics
 *
 * Exact mode is bit-identical per triangle to render.ml: Moller-
 * Trumbore in double, same operation order, mul/add intrinsics only
 * (no FMA contraction; build with -ffp-contract=off), accepted iff
 * |det| >= 1e-14, 0<=u<=1, v>=0, u+v<=1, 1e-9 < t < best. Box
 * culling is the upstream f32 scheme (origin offset outward for
 * near/far planes, accept tn <= tf*1.000001) over outward-rounded
 * boxes, so it may visit boxes the scalar test culled but never
 * culls a box containing an acceptable hit. Consequences: closest
 * t/u/v match the scalar traversal exactly; on an exact t tie
 * between triangles the winning prim can differ (visit order
 * differs) -- same class of tie behaviour as today vs upstream,
 * whose coplanar above() rule neither implementation copies.
 * Note render.ml thresholds already differ from upstream
 * (|det|>=1e-14, t>1e-9 here; >1e-14, t>1e-7 upstream); the kernel
 * matches render.ml, not upstream.
 * occluded (exact) returns the same boolean as render.ml.
 *
 * Approx mode (mode=1) is the literal 8-wide f32 ray-tri test with
 * FMA: leaves are <=4 triangles, so half the lanes are padding; t/
 * u/v are float-accurate, epsilon thresholds are nominal in float,
 * small/large-coordinate scenes can miss or invent hits near edges.
 * It exists to be measured, not as the default; only enable it if
 * the differential render accepts it.
 *
 * Dispatch: runtime CPUID (AVX+OSXSAVE+XCR0 ymm, AVX2 leaf7, FMA).
 * No AVX2 (or non-x86): scalar C traversal over the same SoA data,
 * same semantics, still allocation-free. Approx mode without FMA
 * falls back to scalar float. BVH_KERNEL_FORCE=scalar forces the
 * scalar path (differential testing). The TU itself needs no
 * -mavx2: AVX code is in target-attributed functions, so one binary
 * runs on any x86-64 (and scalar-only on aarch64).
 *
 * ------------------------------------------------------------------
 * build.sh wiring (mainline; not done in this segment)
 *
 *   cp src/bvh_kernel.c "$stage/"        # next to the cp of src ml files
 *   ocamlopt ... -ccopt -O3 -ccopt -ffp-contract=off \
 *     -ccopt -fno-math-errno bvh_kernel.c -cclib -lm ...
 *   (add to both server and bob lines; do NOT add -ffast-math --
 *   NaN slab semantics and the det threshold depend on IEEE rules,
 *   and do NOT add -march=*: runtime dispatch covers it and the
 *   glibc/machine floor stays x86-64 baseline.)
 *
 * Residuals: hair/strand BVH (intersect_hair) is not covered;
 * shadow pass-through still loops in OCaml per pass; the tree is
 * render.ml's median-split tree, not upstream's binned-SAH tree
 * (a C-side SAH rebuild is the next lever if node visits dominate);
 * batch is a per-ray loop, not packet traversal (bounce rays are
 * incoherent and generated sequentially, so packet gains are
 * doubtful); overall render speed still depends on the OCaml
 * shading share -- this kernel only removes the intersect share.
 */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <pthread.h>
#include <caml/fail.h>

#if defined(__x86_64__) || defined(__i386__)
#define BVH_X86 1
#include <immintrin.h>
#if defined(__GNUC__) || defined(__clang__)
#include <cpuid.h>
#endif
#else
#define BVH_X86 0
#endif

/* ------------------------------------------------------------------ scene */

typedef struct {
  _Alignas(32) float b[6][8]; /* lox loy loz hix hiy hiz, 8 child lanes each */
  int32_t kid[8];
  uint8_t kidmask;
  uint8_t pad[3];
} wide_node; /* 224 bytes */

typedef struct {
  int32_t quad0;
  int32_t nquad;
  int32_t count;
  int32_t pad;
} leaf_rec;

typedef struct {
  _Alignas(32) double p[9][4];
  int32_t was[4];
  int32_t pad[4];
} quad; /* 320 bytes, 32-aligned rows for _mm256_load_pd */

typedef struct {
  _Alignas(32) float p[9][8];
  int32_t was[8];
} octet; /* 320 bytes */

typedef struct {
  wide_node *wides;
  leaf_rec *leaves;
  quad *quads;    /* mode 0 */
  octet *octets;  /* mode 1 */
  int32_t nw, nleaf, ntri, mode;
} scene;

static void scene_free(scene *s) {
  if (!s) return;
  free(s->wides);
  free(s->leaves);
  free(s->quads);
  free(s->octets);
  free(s);
}

static void *xaligned(size_t bytes) {
  if (bytes == 0) bytes = 32;
  size_t rounded = (bytes + 31) & ~(size_t)31;
  void *p = aligned_alloc(32, rounded);
  if (!p) caml_raise_out_of_memory();
  memset(p, 0, rounded);
  return p;
}

/* ------------------------------------------------------------------ caps */

#define CAP_AVX2 1
#define CAP_FMA 2
#define CAP_X86 4

static int caps_cached = -1;

static int detect_caps(void) {
  if (caps_cached >= 0) return caps_cached;
  int caps = 0;
#if BVH_X86 && (defined(__GNUC__) || defined(__clang__))
  caps |= CAP_X86;
  unsigned int eax, ebx, ecx, edx;
  if (__get_cpuid(1, &eax, &ebx, &ecx, &edx)) {
    int osxsave = (ecx >> 27) & 1;
    int avx = (ecx >> 28) & 1;
    int fma = (ecx >> 12) & 1;
    int ymm_os = 0;
    if (osxsave) {
      unsigned int xcr0_lo, xcr0_hi;
      __asm__ volatile("xgetbv" : "=a"(xcr0_lo), "=d"(xcr0_hi) : "c"(0));
      ymm_os = (xcr0_lo & 0x6) == 0x6; /* xmm + ymm state */
    }
    if (avx && ymm_os && __get_cpuid_max(0, NULL) >= 7) {
      unsigned int b7, a7, c7, d7;
      __cpuid_count(7, 0, a7, b7, c7, d7);
      if ((b7 >> 5) & 1) caps |= CAP_AVX2;
    }
    if (fma && (caps & CAP_AVX2)) caps |= CAP_FMA;
  }
#endif
  const char *force = getenv("BVH_KERNEL_FORCE");
  if (force && strcmp(force, "scalar") == 0) caps &= ~(CAP_AVX2 | CAP_FMA);
  caps_cached = caps;
  return caps;
}

CAMLprim value caml_bvh_caps(value unit) {
  (void)unit;
  return Val_int(detect_caps());
}

/* ------------------------------------------------------------- ray setup */

/* Upstream Ray::new: f32 inverse direction, origin pushed outward
 * along each axis for the near planes (o) and inward for the far
 * planes (f), so f32 slab rounding cannot cull a true box. */
typedef struct {
  double ox, oy, oz, dx, dy, dz;
  float o[3], f[3], i[3];
  int nx, ny, nz; /* near-plane row index per axis: 0 lo, 3 hi */
} ray;

static void ray_init(ray *r, double ox, double oy, double oz,
                     double dx, double dy, double dz) {
  r->ox = ox; r->oy = oy; r->oz = oz;
  r->dx = dx; r->dy = dy; r->dz = dz;
  double o[3] = {ox, oy, oz};
  double d[3] = {dx, dy, dz};
  for (int a = 0; a < 3; a++) {
    double inv = 1.0 / d[a];
    double off = (fabs(o[a]) * 1.5e-7 + 1e-40) * (inv < 0.0 ? -1.0 : 1.0);
    r->o[a] = (float)(o[a] + off);
    r->f[a] = (float)(o[a] - off);
    r->i[a] = (float)inv;
  }
  r->nx = r->i[0] < 0.0f ? 3 : 0;
  r->ny = r->i[1] < 0.0f ? 3 : 0;
  r->nz = r->i[2] < 0.0f ? 3 : 0;
}

/* -------------------------------------------------------- leaf tests */

/* Exact quad, scalar. Returns bitmask of lanes with a hit before
 * best; fills u/v/t lanes when nonzero. Arithmetic order matches
 * render.ml exactly (left-associated mul/add, no contraction). */
static int quad_test_scalar(const quad *q, const ray *r, double best,
                            double *ua, double *va, double *ta) {
  int bits = 0;
  for (int j = 0; j < 4; j++) {
    double e2x = q->p[6][j], e2y = q->p[7][j], e2z = q->p[8][j];
    double px = r->dy * e2z - r->dz * e2y;
    double py = r->dz * e2x - r->dx * e2z;
    double pz = r->dx * e2y - r->dy * e2x;
    double det = q->p[3][j] * px + q->p[4][j] * py + q->p[5][j] * pz;
    if (fabs(det) >= 1e-14) {
      double inv = 1.0 / det;
      double tvx = r->ox - q->p[0][j];
      double tvy = r->oy - q->p[1][j];
      double tvz = r->oz - q->p[2][j];
      double u = (tvx * px + tvy * py + tvz * pz) * inv;
      if (u >= 0.0 && u <= 1.0) {
        double qx = tvy * q->p[5][j] - tvz * q->p[4][j];
        double qy = tvz * q->p[3][j] - tvx * q->p[5][j];
        double qz = tvx * q->p[4][j] - tvy * q->p[3][j];
        double v = (r->dx * qx + r->dy * qy + r->dz * qz) * inv;
        if (v >= 0.0 && u + v <= 1.0) {
          double tt = (e2x * qx + e2y * qy + e2z * qz) * inv;
          if (tt > 1e-9 && tt < best) {
            ua[j] = u; va[j] = v; ta[j] = tt;
            bits |= 1 << j;
          }
        }
      }
    }
  }
  return bits;
}

static int octet_test_scalar(const octet *q, const ray *r, double best,
                             double *ua, double *va, double *ta) {
  float ox = (float)r->ox, oy = (float)r->oy, oz = (float)r->oz;
  float dx = (float)r->dx, dy = (float)r->dy, dz = (float)r->dz;
  float bf = (float)best;
  int bits = 0;
  for (int j = 0; j < 8; j++) {
    float e2x = q->p[6][j], e2y = q->p[7][j], e2z = q->p[8][j];
    float px = dy * e2z - dz * e2y;
    float py = dz * e2x - dx * e2z;
    float pz = dx * e2y - dy * e2x;
    float det = q->p[3][j] * px + q->p[4][j] * py + q->p[5][j] * pz;
    if (fabsf(det) >= 1e-14f) {
      float inv = 1.0f / det;
      float tvx = ox - q->p[0][j];
      float tvy = oy - q->p[1][j];
      float tvz = oz - q->p[2][j];
      float u = (tvx * px + tvy * py + tvz * pz) * inv;
      if (u >= 0.0f && u <= 1.0f) {
        float qx = tvy * q->p[5][j] - tvz * q->p[4][j];
        float qy = tvz * q->p[3][j] - tvx * q->p[5][j];
        float qz = tvx * q->p[4][j] - tvy * q->p[3][j];
        float v = (dx * qx + dy * qy + dz * qz) * inv;
        if (v >= 0.0f && u + v <= 1.0f) {
          float tt = (e2x * qx + e2y * qy + e2z * qz) * inv;
          if (tt > 1e-9f && tt < bf) {
            ua[j] = u; va[j] = v; ta[j] = tt;
            bits |= 1 << j;
          }
        }
      }
    }
  }
  return bits;
}

#if BVH_X86 && (defined(__GNUC__) || defined(__clang__))
#define TARGET_AVX2 __attribute__((target("avx2")))
#define TARGET_AVX2_FMA __attribute__((target("avx2,fma")))

typedef struct {
  __m256 o[3], f[3], i[3];   /* f32 slab broadcasts */
  __m256d od[3], dd[3];      /* f64 origin/direction broadcasts */
  __m256 of[3], df[3];       /* f32 origin/direction broadcasts */
} ray_vec;

TARGET_AVX2
static void ray_vec_init(ray_vec *v, const ray *r) {
  for (int a = 0; a < 3; a++) {
    v->o[a] = _mm256_set1_ps(r->o[a]);
    v->f[a] = _mm256_set1_ps(r->f[a]);
    v->i[a] = _mm256_set1_ps(r->i[a]);
  }
  v->od[0] = _mm256_set1_pd(r->ox);
  v->od[1] = _mm256_set1_pd(r->oy);
  v->od[2] = _mm256_set1_pd(r->oz);
  v->dd[0] = _mm256_set1_pd(r->dx);
  v->dd[1] = _mm256_set1_pd(r->dy);
  v->dd[2] = _mm256_set1_pd(r->dz);
  v->of[0] = _mm256_set1_ps((float)r->ox);
  v->of[1] = _mm256_set1_ps((float)r->oy);
  v->of[2] = _mm256_set1_ps((float)r->oz);
  v->df[0] = _mm256_set1_ps((float)r->dx);
  v->df[1] = _mm256_set1_ps((float)r->dy);
  v->df[2] = _mm256_set1_ps((float)r->dz);
}

TARGET_AVX2
static int quad_test_avx2(const quad *q, const ray_vec *v, double best,
                          double *ua, double *va, double *ta) {
  __m256d dx = v->dd[0];
  __m256d dy = v->dd[1];
  __m256d dz = v->dd[2];
  __m256d e2x = _mm256_load_pd(q->p[6]);
  __m256d e2y = _mm256_load_pd(q->p[7]);
  __m256d e2z = _mm256_load_pd(q->p[8]);
  __m256d px = _mm256_sub_pd(_mm256_mul_pd(dy, e2z), _mm256_mul_pd(dz, e2y));
  __m256d py = _mm256_sub_pd(_mm256_mul_pd(dz, e2x), _mm256_mul_pd(dx, e2z));
  __m256d pz = _mm256_sub_pd(_mm256_mul_pd(dx, e2y), _mm256_mul_pd(dy, e2x));
  __m256d e1x = _mm256_load_pd(q->p[3]);
  __m256d e1y = _mm256_load_pd(q->p[4]);
  __m256d e1z = _mm256_load_pd(q->p[5]);
  __m256d det = _mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(e1x, px), _mm256_mul_pd(e1y, py)),
      _mm256_mul_pd(e1z, pz));
  __m256d inv = _mm256_div_pd(_mm256_set1_pd(1.0), det);
  __m256d tvx = _mm256_sub_pd(v->od[0], _mm256_load_pd(q->p[0]));
  __m256d tvy = _mm256_sub_pd(v->od[1], _mm256_load_pd(q->p[1]));
  __m256d tvz = _mm256_sub_pd(v->od[2], _mm256_load_pd(q->p[2]));
  __m256d u = _mm256_mul_pd(
      _mm256_add_pd(_mm256_add_pd(_mm256_mul_pd(tvx, px),
                                  _mm256_mul_pd(tvy, py)),
                    _mm256_mul_pd(tvz, pz)),
      inv);
  __m256d qx = _mm256_sub_pd(_mm256_mul_pd(tvy, e1z), _mm256_mul_pd(tvz, e1y));
  __m256d qy = _mm256_sub_pd(_mm256_mul_pd(tvz, e1x), _mm256_mul_pd(tvx, e1z));
  __m256d qz = _mm256_sub_pd(_mm256_mul_pd(tvx, e1y), _mm256_mul_pd(tvy, e1x));
  __m256d vv = _mm256_mul_pd(
      _mm256_add_pd(_mm256_add_pd(_mm256_mul_pd(dx, qx),
                                  _mm256_mul_pd(dy, qy)),
                    _mm256_mul_pd(dz, qz)),
      inv);
  __m256d tt = _mm256_mul_pd(
      _mm256_add_pd(_mm256_add_pd(_mm256_mul_pd(e2x, qx),
                                  _mm256_mul_pd(e2y, qy)),
                    _mm256_mul_pd(e2z, qz)),
      inv);
  __m256d zero = _mm256_setzero_pd();
  __m256d one = _mm256_set1_pd(1.0);
  __m256d adet = _mm256_andnot_pd(_mm256_set1_pd(-0.0), det);
  __m256d ok = _mm256_cmp_pd(adet, _mm256_set1_pd(1e-14), _CMP_GE_OQ);
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(u, zero, _CMP_GE_OQ));
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(u, one, _CMP_LE_OQ));
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(vv, zero, _CMP_GE_OQ));
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(_mm256_add_pd(u, vv), one, _CMP_LE_OQ));
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(tt, _mm256_set1_pd(1e-9), _CMP_GT_OQ));
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(tt, _mm256_set1_pd(best), _CMP_LT_OQ));
  int bits = _mm256_movemask_pd(ok);
  if (bits) {
    _mm256_storeu_pd(ua, u);
    _mm256_storeu_pd(va, vv);
    _mm256_storeu_pd(ta, tt);
  }
  return bits;
}

TARGET_AVX2_FMA
static int octet_test_avx2fma(const octet *q, const ray_vec *v, double best,
                              double *ua, double *va, double *ta) {
  __m256 dx = v->df[0];
  __m256 dy = v->df[1];
  __m256 dz = v->df[2];
  __m256 e2x = _mm256_load_ps(q->p[6]);
  __m256 e2y = _mm256_load_ps(q->p[7]);
  __m256 e2z = _mm256_load_ps(q->p[8]);
  __m256 px = _mm256_fmsub_ps(dy, e2z, _mm256_mul_ps(dz, e2y));
  __m256 py = _mm256_fmsub_ps(dz, e2x, _mm256_mul_ps(dx, e2z));
  __m256 pz = _mm256_fmsub_ps(dx, e2y, _mm256_mul_ps(dy, e2x));
  __m256 e1x = _mm256_load_ps(q->p[3]);
  __m256 e1y = _mm256_load_ps(q->p[4]);
  __m256 e1z = _mm256_load_ps(q->p[5]);
  __m256 det = _mm256_fmadd_ps(
      e1x, px, _mm256_fmadd_ps(e1y, py, _mm256_mul_ps(e1z, pz)));
  __m256 inv = _mm256_div_ps(_mm256_set1_ps(1.0f), det);
  __m256 tvx = _mm256_sub_ps(v->of[0], _mm256_load_ps(q->p[0]));
  __m256 tvy = _mm256_sub_ps(v->of[1], _mm256_load_ps(q->p[1]));
  __m256 tvz = _mm256_sub_ps(v->of[2], _mm256_load_ps(q->p[2]));
  __m256 u = _mm256_mul_ps(
      _mm256_fmadd_ps(tvx, px,
                      _mm256_fmadd_ps(tvy, py, _mm256_mul_ps(tvz, pz))),
      inv);
  __m256 qx = _mm256_fmsub_ps(tvy, e1z, _mm256_mul_ps(tvz, e1y));
  __m256 qy = _mm256_fmsub_ps(tvz, e1x, _mm256_mul_ps(tvx, e1z));
  __m256 qz = _mm256_fmsub_ps(tvx, e1y, _mm256_mul_ps(tvy, e1x));
  __m256 vv = _mm256_mul_ps(
      _mm256_fmadd_ps(dx, qx, _mm256_fmadd_ps(dy, qy, _mm256_mul_ps(dz, qz))),
      inv);
  __m256 tt = _mm256_mul_ps(
      _mm256_fmadd_ps(e2x, qx,
                      _mm256_fmadd_ps(e2y, qy, _mm256_mul_ps(e2z, qz))),
      inv);
  __m256 zero = _mm256_setzero_ps();
  __m256 one = _mm256_set1_ps(1.0f);
  __m256 adet = _mm256_andnot_ps(_mm256_set1_ps(-0.0f), det);
  __m256 ok = _mm256_cmp_ps(adet, _mm256_set1_ps(1e-14f), _CMP_GE_OQ);
  ok = _mm256_and_ps(ok, _mm256_cmp_ps(u, zero, _CMP_GE_OQ));
  ok = _mm256_and_ps(ok, _mm256_cmp_ps(u, one, _CMP_LE_OQ));
  ok = _mm256_and_ps(ok, _mm256_cmp_ps(vv, zero, _CMP_GE_OQ));
  ok = _mm256_and_ps(ok, _mm256_cmp_ps(_mm256_add_ps(u, vv), one, _CMP_LE_OQ));
  ok = _mm256_and_ps(ok, _mm256_cmp_ps(tt, _mm256_set1_ps(1e-9f), _CMP_GT_OQ));
  ok = _mm256_and_ps(ok, _mm256_cmp_ps(tt, _mm256_set1_ps((float)best), _CMP_LT_OQ));
  int bits = _mm256_movemask_ps(ok);
  if (bits) {
    float uf[8], vf[8], tf[8];
    _mm256_storeu_ps(uf, u);
    _mm256_storeu_ps(vf, vv);
    _mm256_storeu_ps(tf, tt);
    for (int j = 0; j < 8; j++) {
      ua[j] = uf[j]; va[j] = vf[j]; ta[j] = tf[j];
    }
  }
  return bits;
}
#endif /* BVH_X86 */

/* ------------------------------------------------------------- traversal */

#define STACK_MAX 512

typedef struct {
  int32_t code; /* >0 wide code-1, <0 leaf -code-1 */
  float tn;
} stack_ent;

/* Box test, scalar: fills tn[8], returns lane mask of children the
 * ray may meet before best. NaN handling mirrors upstream: a NaN
 * slab term (0 * inf for a parallel ray through a plane) leaves the
 * other operand, via the a>b?a:b / a<b?a:b select shape. */
static int box_test_scalar(const wide_node *w, const ray *r, double best,
                           float *tn_out) {
  float bestf = (float)best;
  int mask = 0;
  for (int j = 0; j < 8; j++) {
    float tx = (w->b[r->nx][j] - r->o[0]) * r->i[0];
    float ty = (w->b[1 + r->ny][j] - r->o[1]) * r->i[1];
    float tz = (w->b[2 + r->nz][j] - r->o[2]) * r->i[2];
    float tn = tx > (ty > (tz > 0.0f ? tz : 0.0f)
                         ? ty
                         : (tz > 0.0f ? tz : 0.0f))
                   ? tx
                   : (ty > (tz > 0.0f ? tz : 0.0f)
                          ? ty
                          : (tz > 0.0f ? tz : 0.0f));
    float fx = (w->b[3 - r->nx][j] - r->f[0]) * r->i[0];
    float fy = (w->b[4 - r->ny][j] - r->f[1]) * r->i[1];
    float fz = (w->b[5 - r->nz][j] - r->f[2]) * r->i[2];
    float tf = fx < (fy < (fz < bestf ? fz : bestf)
                         ? fy
                         : (fz < bestf ? fz : bestf))
                   ? fx
                   : (fy < (fz < bestf ? fz : bestf)
                          ? fy
                          : (fz < bestf ? fz : bestf));
    tn_out[j] = tn;
    if (tn <= tf * 1.000001f) mask |= 1 << j;
  }
  return mask & w->kidmask;
}

#if BVH_X86 && (defined(__GNUC__) || defined(__clang__))
TARGET_AVX2
static int box_test_avx2(const wide_node *w, const ray *r, const ray_vec *v,
                         double best, float *tn_out) {
  /* maxps/minps return the second operand on NaN, matching the
   * scalar select chain (NaN slab term leaves the accumulator). */
  __m256 tn = _mm256_max_ps(
      _mm256_mul_ps(_mm256_sub_ps(_mm256_load_ps(w->b[r->nx]), v->o[0]), v->i[0]),
      _mm256_max_ps(
          _mm256_mul_ps(_mm256_sub_ps(_mm256_load_ps(w->b[1 + r->ny]), v->o[1]), v->i[1]),
          _mm256_max_ps(
              _mm256_mul_ps(_mm256_sub_ps(_mm256_load_ps(w->b[2 + r->nz]), v->o[2]), v->i[2]),
              _mm256_setzero_ps())));
  __m256 tf = _mm256_min_ps(
      _mm256_mul_ps(_mm256_sub_ps(_mm256_load_ps(w->b[3 - r->nx]), v->f[0]), v->i[0]),
      _mm256_min_ps(
          _mm256_mul_ps(_mm256_sub_ps(_mm256_load_ps(w->b[4 - r->ny]), v->f[1]), v->i[1]),
          _mm256_min_ps(
              _mm256_mul_ps(_mm256_sub_ps(_mm256_load_ps(w->b[5 - r->nz]), v->f[2]), v->i[2]),
              _mm256_set1_ps((float)best))));
  __m256 ok = _mm256_cmp_ps(
      tn, _mm256_mul_ps(tf, _mm256_set1_ps(1.000001f)), _CMP_LE_OQ);
  _mm256_storeu_ps(tn_out, tn);
  return _mm256_movemask_ps(ok) & w->kidmask;
}
#endif

/* Core traversal. anyhit != 0: return 1 on first acceptable hit
 * before tmax (out untouched). Else nearest hit: return prim or -1,
 * out[0..2] = t,u,v. Scalar version; AVX versions are generated
 * from the same body shape by TRAVERSE_AVX below. */
static int traverse(const scene *s, const ray *r, double tmax, int anyhit,
                    double *out) {
  if (!s || s->nw == 0) return anyhit ? 0 : -1;
  double best = tmax;
  double hit_u = 0.0, hit_v = 0.0;
  int hit_prim = -1;
  stack_ent stack[STACK_MAX];
  int sp = 0;
  int32_t code = 1; /* root wide node 0 */
  float code_tn = -1.0f;
  double ua[8], va[8], ta[8];

  for (;;) {
    /* Descend / process `code`, then pop deferred nodes. */
    while (code != 0) {
      if (code_tn > (float)(best * 1.000001)) break; /* pruned */
      if (code < 0) {
        const leaf_rec *leaf = &s->leaves[-code - 1];
        for (int q = 0; q < leaf->nquad; q++) {
          int bits;
          const int32_t *was;
          int lanes;
          if (s->mode == 0) {
            const quad *qd = &s->quads[leaf->quad0 + q];
            was = qd->was;
            lanes = 4;
            bits = quad_test_scalar(qd, r, best, ua, va, ta);
          } else {
            const octet *qd = &s->octets[leaf->quad0 + q];
            was = qd->was;
            lanes = 8;
            bits = octet_test_scalar(qd, r, best, ua, va, ta);
          }
          (void)lanes;
          while (bits) {
            int j = __builtin_ctz((unsigned)bits);
            bits &= bits - 1;
            if (ta[j] < best) {
              if (anyhit) return 1;
              best = ta[j];
              hit_u = ua[j];
              hit_v = va[j];
              hit_prim = was[j];
            }
          }
        }
        break; /* leaf done: pop */
      }
      const wide_node *w = &s->wides[code - 1];
      float tn[8];
      int mask = box_test_scalar(w, r, best, tn);
      if (mask == 0) break; /* pop */
      if (anyhit) {
        /* No nearest-first needed: push all, descend into one. */
        int first = __builtin_ctz((unsigned)mask);
        mask &= mask - 1;
        while (mask) {
          int j = __builtin_ctz((unsigned)mask);
          mask &= mask - 1;
          if (sp < STACK_MAX) {
            stack[sp].code = w->kid[j];
            stack[sp].tn = tn[j];
            sp++;
          }
        }
        code = w->kid[first];
        code_tn = tn[first];
        continue;
      }
      /* Nearest lane descends now; the rest are deferred far-first
       * (insertion into the new stack segment, upstream shape). */
      int near_j = __builtin_ctz((unsigned)mask);
      mask &= mask - 1;
      float near_tn = tn[near_j];
      int base = sp;
      while (mask) {
        int j = __builtin_ctz((unsigned)mask);
        mask &= mask - 1;
        int32_t fc = w->kid[j];
        float ft = tn[j];
        if (ft < near_tn) {
          int32_t tc = w->kid[near_j];
          float tt = near_tn;
          near_j = j;
          near_tn = ft;
          fc = tc;
          ft = tt;
        }
        if (sp < STACK_MAX) {
          int at = sp;
          while (at > base && stack[at - 1].tn < ft) {
            stack[at] = stack[at - 1];
            at--;
          }
          stack[at].code = fc;
          stack[at].tn = ft;
          sp++;
        }
      }
      code = w->kid[near_j];
      code_tn = near_tn;
    }
    if (sp == 0) break;
    sp--;
    code = stack[sp].code;
    code_tn = stack[sp].tn;
  }
  if (anyhit) return 0;
  if (hit_prim >= 0 && out) {
    out[0] = best;
    out[1] = hit_u;
    out[2] = hit_v;
  }
  return hit_prim;
}


#if BVH_X86 && (defined(__GNUC__) || defined(__clang__))
/* Same traversal body as traverse(), with ray broadcasts hoisted
 * into ray_vec once per ray. MODE 0 = exact quads (target avx2,
 * no FMA anywhere, bit-identical); MODE 1 = f32 octets (target
 * avx2+fma). Generated twice so neither target leaks into the
 * other path. */
#define TRAVERSE_AVX(NAME, TARGET, MODE)                                     \
  TARGET static int NAME(const scene *s, const ray *r, double tmax,          \
                         int anyhit, double *out) {                          \
    if (!s || s->nw == 0) return anyhit ? 0 : -1;                            \
    ray_vec v;                                                               \
    ray_vec_init(&v, r);                                                     \
    double best = tmax;                                                      \
    double hit_u = 0.0, hit_v = 0.0;                                         \
    int hit_prim = -1;                                                       \
    stack_ent stack[STACK_MAX];                                              \
    int sp = 0;                                                              \
    int32_t code = 1;                                                        \
    float code_tn = -1.0f;                                                   \
    double ua[8], va[8], ta[8];                                              \
    for (;;) {                                                               \
      while (code != 0) {                                                    \
        if (code_tn > (float)(best * 1.000001)) break;                       \
        if (code < 0) {                                                      \
          const leaf_rec *leaf = &s->leaves[-code - 1];                      \
          for (int q = 0; q < leaf->nquad; q++) {                            \
            int bits;                                                        \
            const int32_t *was;                                              \
            if (MODE == 0) {                                                 \
              const quad *qd = &s->quads[leaf->quad0 + q];                   \
              was = qd->was;                                                 \
              bits = quad_test_avx2(qd, &v, best, ua, va, ta);               \
            } else {                                                         \
              const octet *qd = &s->octets[leaf->quad0 + q];                 \
              was = qd->was;                                               \
              bits = octet_test_avx2fma(qd, &v, best, ua, va, ta);           \
            }                                                                \
            while (bits) {                                                   \
              int j = __builtin_ctz((unsigned)bits);                         \
              bits &= bits - 1;                                              \
              if (ta[j] < best) {                                            \
                if (anyhit) return 1;                                        \
                best = ta[j];                                                \
                hit_u = ua[j];                                               \
                hit_v = va[j];                                               \
                hit_prim = was[j];                                           \
              }                                                              \
            }                                                                \
          }                                                                  \
          break;                                                             \
        }                                                                    \
        const wide_node *w = &s->wides[code - 1];                            \
        float tn[8];                                                         \
        int mask = box_test_avx2(w, r, &v, best, tn);                        \
        if (mask == 0) break;                                                \
        if (anyhit) {                                                        \
          int first = __builtin_ctz((unsigned)mask);                         \
          mask &= mask - 1;                                                  \
          while (mask) {                                                     \
            int j = __builtin_ctz((unsigned)mask);                           \
            mask &= mask - 1;                                                \
            if (sp < STACK_MAX) {                                            \
              stack[sp].code = w->kid[j];                                    \
              stack[sp].tn = tn[j];                                          \
              sp++;                                                          \
            }                                                                \
          }                                                                  \
          code = w->kid[first];                                              \
          code_tn = tn[first];                                               \
          continue;                                                          \
        }                                                                    \
        int near_j = __builtin_ctz((unsigned)mask);                          \
        mask &= mask - 1;                                                    \
        float near_tn = tn[near_j];                                          \
        int base = sp;                                                       \
        while (mask) {                                                       \
          int j = __builtin_ctz((unsigned)mask);                             \
          mask &= mask - 1;                                                  \
          int32_t fc = w->kid[j];                                            \
          float ft = tn[j];                                                  \
          if (ft < near_tn) {                                                \
            int32_t tc = w->kid[near_j];                                     \
            float tt = near_tn;                                              \
            near_j = j;                                                      \
            near_tn = ft;                                                    \
            fc = tc;                                                         \
            ft = tt;                                                         \
          }                                                                  \
          if (sp < STACK_MAX) {                                              \
            int at = sp;                                                     \
            while (at > base && stack[at - 1].tn < ft) {                     \
              stack[at] = stack[at - 1];                                     \
              at--;                                                          \
            }                                                                \
            stack[at].code = fc;                                             \
            stack[at].tn = ft;                                               \
            sp++;                                                            \
          }                                                                  \
        }                                                                    \
        code = w->kid[near_j];                                               \
        code_tn = near_tn;                                                   \
      }                                                                      \
      if (sp == 0) break;                                                    \
      sp--;                                                                  \
      code = stack[sp].code;                                                 \
      code_tn = stack[sp].tn;                                                \
    }                                                                        \
    if (anyhit) return 0;                                                    \
    if (hit_prim >= 0 && out) {                                              \
      out[0] = best;                                                         \
      out[1] = hit_u;                                                        \
      out[2] = hit_v;                                                        \
    }                                                                        \
    return hit_prim;                                                         \
  }

TRAVERSE_AVX(traverse_avx2, TARGET_AVX2, 0)
TRAVERSE_AVX(traverse_avx2_fma, TARGET_AVX2_FMA, 1)
#undef TRAVERSE_AVX
#endif

static int scene_use_avx(const scene *s) {
  int caps = detect_caps();
  if (!(caps & CAP_AVX2)) return 0;
  if (s->mode == 1 && !(caps & CAP_FMA)) return 0;
  return 1;
}

static int kernel_intersect(const scene *s, double ox, double oy, double oz,
                            double dx, double dy, double dz, double tmax,
                            double *out) {
  if (!s) return -1;
  ray r;
  ray_init(&r, ox, oy, oz, dx, dy, dz);
#if BVH_X86 && (defined(__GNUC__) || defined(__clang__))
  if (scene_use_avx(s))
    return s->mode == 0 ? traverse_avx2(s, &r, tmax, 0, out)
                        : traverse_avx2_fma(s, &r, tmax, 0, out);
#endif
  return traverse(s, &r, tmax, 0, out);
}

static int kernel_occluded(const scene *s, double ox, double oy, double oz,
                           double dx, double dy, double dz, double tmax) {
  if (!s) return 0;
  ray r;
  ray_init(&r, ox, oy, oz, dx, dy, dz);
#if BVH_X86 && (defined(__GNUC__) || defined(__clang__))
  if (scene_use_avx(s))
    return s->mode == 0 ? traverse_avx2(s, &r, tmax, 1, NULL)
                        : traverse_avx2_fma(s, &r, tmax, 1, NULL);
#endif
  return traverse(s, &r, tmax, 1, NULL);
}

/* ------------------------------------------------------------ registration */

/* Handle table: handle = (generation << 20) | (slot + 1).
 * register/release take the mutex; intersect lookup is lock-free,
 * so register/release must not run concurrently with tracing on
 * other threads (rendering registers before forking workers). */
typedef struct {
  scene *s;
  uint32_t gen;
} slot;

static slot *slots = NULL;
static int32_t slots_cap = 0;
static pthread_mutex_t slots_mu = PTHREAD_MUTEX_INITIALIZER;

static scene *scene_of_handle(long h) {
  long low = h & 0xFFFFF;
  if (low == 0 || low - 1 >= slots_cap) return NULL;
  slot *sl = &slots[low - 1];
  if (sl->gen != (uint32_t)(h >> 20)) return NULL;
  return sl->s;
}

static long handle_install(scene *s) {
  pthread_mutex_lock(&slots_mu);
  int32_t i;
  for (i = 0; i < slots_cap; i++)
    if (!slots[i].s) break;
  if (i == slots_cap) {
    int32_t ncap = slots_cap ? slots_cap * 2 : 16;
    slot *ns = realloc(slots, sizeof(slot) * ncap);
    if (!ns) {
      pthread_mutex_unlock(&slots_mu);
      scene_free(s);
      caml_raise_out_of_memory();
    }
    for (int32_t j = slots_cap; j < ncap; j++) {
      ns[j].s = NULL;
      ns[j].gen = 1;
    }
    slots = ns;
    slots_cap = ncap;
  }
  slots[i].s = s;
  long h = ((long)slots[i].gen << 20) | (long)(i + 1);
  pthread_mutex_unlock(&slots_mu);
  return h;
}

static float lo_f32(double x) { return nextafterf((float)x, -INFINITY); }
static float hi_f32(double x) { return nextafterf((float)x, INFINITY); }

CAMLprim value caml_bvh_register(value tri_flat, value box_flat,
                                 value kid_code, value kid_count,
                                 value order, value mode_v) {
  CAMLparam5(tri_flat, box_flat, kid_code, kid_count, order);
  CAMLxparam1(mode_v);
  mlsize_t ntri = Wosize_val(order);
  mlsize_t nw = Wosize_val(kid_code) / 8;
  int mode = Int_val(mode_v);
  if (mode != 0 && mode != 1)
    caml_invalid_argument("bvh_register: mode must be 0 or 1");
  if (Wosize_val(tri_flat) != ntri * 9 ||
      Wosize_val(box_flat) != nw * 48 ||
      Wosize_val(kid_code) != nw * 8 ||
      Wosize_val(kid_count) != nw * 8)
    caml_invalid_argument("bvh_register: inconsistent flat table sizes");

  scene *s = calloc(1, sizeof(scene));
  if (!s) caml_raise_out_of_memory();
  s->nw = (int32_t)nw;
  s->ntri = (int32_t)ntri;
  s->mode = mode;
  s->wides = xaligned(sizeof(wide_node) * (nw ? nw : 1));

  /* First pass: count leaves and quads/octets. */
  int lanes = mode == 0 ? 4 : 8;
  int32_t nleaf = 0;
  int32_t nquad = 0;
  for (mlsize_t i = 0; i < nw * 8; i++) {
    long code = Long_val(Field(kid_code, i));
    if (code < 0) {
      long count = Long_val(Field(kid_count, i));
      if (count < 0) count = 0;
      nleaf++;
      nquad += (int32_t)((count + lanes - 1) / lanes);
    }
  }
  s->nleaf = nleaf;
  s->leaves = xaligned(sizeof(leaf_rec) * (nleaf ? nleaf : 1));
  if (mode == 0)
    s->quads = xaligned(sizeof(quad) * (nquad ? nquad : 1));
  else
    s->octets = xaligned(sizeof(octet) * (nquad ? nquad : 1));

  int32_t leaf_i = 0, quad_i = 0;
  for (mlsize_t wi = 0; wi < nw; wi++) {
    wide_node *w = &s->wides[wi];
    for (int j = 0; j < 8; j++) {
      long code = Long_val(Field(kid_code, wi * 8 + j));
      if (code == 0) {
        for (int a = 0; a < 3; a++) {
          w->b[a][j] = INFINITY;
          w->b[a + 3][j] = -INFINITY;
        }
        w->kid[j] = 0;
        continue;
      }
      w->kidmask |= (uint8_t)(1u << j);
      mlsize_t b = wi * 48 + (mlsize_t)j * 6;
      for (int a = 0; a < 3; a++) {
        w->b[a][j] = lo_f32(Double_field(box_flat, b + a));
        w->b[a + 3][j] = hi_f32(Double_field(box_flat, b + a + 3));
      }
      if (code > 0) {
        if (code - 1 >= (long)nw) {
          scene_free(s);
          caml_invalid_argument("bvh_register: kid_code out of range");
        }
        w->kid[j] = (int32_t)code;
      } else {
        long start = -code - 1;
        long count = Long_val(Field(kid_count, wi * 8 + j));
        if (start < 0 || count < 0 || start + count > (long)ntri) {
          scene_free(s);
          caml_invalid_argument("bvh_register: leaf out of range");
        }
        leaf_rec *leaf = &s->leaves[leaf_i];
        leaf->quad0 = quad_i;
        leaf->count = (int32_t)count;
        leaf->nquad = (int32_t)((count + lanes - 1) / lanes);
        for (long k0 = 0; k0 < count; k0 += lanes, quad_i++) {
          for (int j2 = 0; j2 < lanes; j2++) {
            long k = start + k0 + j2;
            int32_t was = -1;
            double comp[9] = {0};
            if (k0 + j2 < count) {
              was = (int32_t)Long_val(Field(order, k));
              for (int c = 0; c < 9; c++)
                comp[c] = Double_field(tri_flat, (mlsize_t)k * 9 + c);
            }
            if (mode == 0) {
              quad *q = &s->quads[quad_i];
              for (int c = 0; c < 9; c++) q->p[c][j2] = comp[c];
              q->was[j2] = was;
            } else {
              octet *q = &s->octets[quad_i];
              for (int c = 0; c < 9; c++) q->p[c][j2] = (float)comp[c];
              q->was[j2] = was;
            }
          }
        }
        w->kid[j] = -(leaf_i + 1);
        leaf_i++;
      }
    }
  }

  CAMLreturn(Val_long(handle_install(s)));
}

CAMLprim value caml_bvh_register_bc(value *argv, int argn) {
  (void)argn;
  return caml_bvh_register(argv[0], argv[1], argv[2], argv[3], argv[4],
                           argv[5]);
}

CAMLprim value caml_bvh_release(value handle) {
  long h = Long_val(handle);
  long low = h & 0xFFFFF;
  pthread_mutex_lock(&slots_mu);
  if (low != 0 && low - 1 < slots_cap &&
      slots[low - 1].gen == (uint32_t)(h >> 20)) {
    scene_free(slots[low - 1].s);
    slots[low - 1].s = NULL;
    slots[low - 1].gen++;
    if (slots[low - 1].gen == 0) slots[low - 1].gen = 1;
  }
  pthread_mutex_unlock(&slots_mu);
  return Val_unit;
}

/* ------------------------------------------------------- per-ray externals */
/* [@@noalloc]: neither stub allocates, raises, or calls back into
 * OCaml. ray/out are caller scratch; sizes are the caller's
 * contract (ray >= 7, out >= 3 doubles), as with trav_* scratch. */

CAMLprim value caml_bvh_intersect(value handle, value ray_v, value out) {
  double res[3] = {0, 0, 0};
  int prim = kernel_intersect(
      scene_of_handle(Long_val(handle)), Double_field(ray_v, 0),
      Double_field(ray_v, 1), Double_field(ray_v, 2),
      Double_field(ray_v, 3), Double_field(ray_v, 4),
      Double_field(ray_v, 5), Double_field(ray_v, 6), res);
  if (prim >= 0) {
    Store_double_field(out, 0, res[0]);
    Store_double_field(out, 1, res[1]);
    Store_double_field(out, 2, res[2]);
  }
  return Val_int(prim);
}

CAMLprim value caml_bvh_occluded(value handle, value ray_v) {
  return Val_bool(kernel_occluded(
      scene_of_handle(Long_val(handle)), Double_field(ray_v, 0),
      Double_field(ray_v, 1), Double_field(ray_v, 2),
      Double_field(ray_v, 3), Double_field(ray_v, 4),
      Double_field(ray_v, 5), Double_field(ray_v, 6)));
}

CAMLprim value caml_bvh_batch(value handle, value rays, value hits,
                              value n_v) {
  CAMLparam3(handle, rays, hits);
  long n = Long_val(n_v);
  if (n < 0 || Wosize_val(rays) < (mlsize_t)(7 * n) ||
      Wosize_val(hits) < (mlsize_t)(4 * n))
    caml_invalid_argument("bvh_batch: arrays too small");
  const scene *s = scene_of_handle(Long_val(handle));
  for (long i = 0; i < n; i++) {
    double res[3] = {0, 0, 0};
    int prim = kernel_intersect(
        s, Double_field(rays, 7 * i), Double_field(rays, 7 * i + 1),
        Double_field(rays, 7 * i + 2), Double_field(rays, 7 * i + 3),
        Double_field(rays, 7 * i + 4), Double_field(rays, 7 * i + 5),
        Double_field(rays, 7 * i + 6), res);
    Store_double_field(hits, 4 * i, prim >= 0 ? res[0] : 0.0);
    Store_double_field(hits, 4 * i + 1, prim >= 0 ? res[1] : 0.0);
    Store_double_field(hits, 4 * i + 2, prim >= 0 ? res[2] : 0.0);
    Store_double_field(hits, 4 * i + 3, (double)prim);
  }
  CAMLreturn(Val_unit);
}

/* ------------------------------------------------------------- build
 * Mesh BVH build + widen in C: exact replica of render.ml
 * build_bvh (binned SAH 12 bins/axis over box middles, leaf
 * count<=4 or no split beating 1.2x leaf cost at count<=16,
 * depth cap 40 then median; widen frontier expands the
 * largest-area internal child).  Same order/tree/tables, so
 * traversal and pixels are unchanged; the OCaml build stays
 * behind BOB_BVH_BUILD_OCAML=1 for differential checks.
 * Input tri_in: n*9 doubles p0/e1/e2 in original order.
 * Returns (order, tri_flat, box_flat, kid_code, kid_count). */
typedef struct {
  double lo[3], hi[3];
  int left, right;   /* node indices, -1 for leaf */
  int start, count;  /* leaf range into order */
} bnode;
typedef struct {
  const double *bnd; /* n*6 */
  int *order;
  bnode *nodes;
  int nnodes, cap;
} bctx;
static double barea6(double mnx, double mny, double mnz,
                     double mxx, double mxy, double mxz) {
  double dx = mxx - mnx, dy = mxy - mny, dz = mxz - mnz;
  if (dx < 0.) return 0.;
  return 2. * (dx * dy + dy * dz + dz * dx);
}
static int bnew(bctx *c) {
  if (c->nnodes >= c->cap) return -1;
  int i = c->nnodes++;
  c->nodes[i].left = c->nodes[i].right = -1;
  c->nodes[i].start = c->nodes[i].count = 0;
  return i;
}
static int bbuild(bctx *c, int lo, int hi, int deep) {
  int count = hi - lo;
  int self = bnew(c);
  if (self < 0) return -1;
  if (count <= 4) {
    c->nodes[self].start = lo;
    c->nodes[self].count = count;
    return self;
  }
  double mn[3] = {1e30, 1e30, 1e30}, mx[3] = {-1e30, -1e30, -1e30};
  double cmn[3] = {1e30, 1e30, 1e30}, cmx[3] = {-1e30, -1e30, -1e30};
  for (int k = lo; k < hi; k++) {
    const double *b = c->bnd + (size_t)c->order[k] * 6;
    for (int a = 0; a < 3; a++) {
      if (b[a] < mn[a]) mn[a] = b[a];
      if (b[3 + a] > mx[a]) mx[a] = b[3 + a];
      double cen = (b[a] + b[3 + a]) * 0.5;
      if (cen < cmn[a]) cmn[a] = cen;
      if (cen > cmx[a]) cmx[a] = cen;
    }
  }
  enum { NB = 12 };
  double bins[NB * 3 * 6];
  int counts[NB * 3];
  for (int i = 0; i < NB * 3; i++) {
    counts[i] = 0;
    for (int a = 0; a < 3; a++) {
      bins[i * 6 + a] = 1e30;
      bins[i * 6 + 3 + a] = -1e30;
    }
  }
  double scales[3];
  for (int a = 0; a < 3; a++) {
    double ext = cmx[a] - cmn[a];
    scales[a] = ext > 1e-12 ? (double)NB / ext : 0.;
  }
  for (int k = lo; k < hi; k++) {
    const double *b = c->bnd + (size_t)c->order[k] * 6;
    for (int a = 0; a < 3; a++) {
      double cen = (b[a] + b[3 + a]) * 0.5;
      int v = (int)((cen - cmn[a]) * scales[a]);
      if (v < 0) v = 0;
      if (v > NB - 1) v = NB - 1;
      int bi = a * NB + v;
      counts[bi]++;
      double *bb = bins + bi * 6;
      for (int a2 = 0; a2 < 3; a2++) {
        if (b[a2] < bb[a2]) bb[a2] = b[a2];
        if (b[3 + a2] > bb[3 + a2]) bb[3 + a2] = b[3 + a2];
      }
    }
  }
  double best_cost = 1e300;
  int best_axis = 0, best_split = 0;
  for (int axis = 0; axis < 3; axis++) {
    int first = axis * NB;
    double tail[(NB + 1) * 6];
    for (int a = 0; a < 3; a++) {
      tail[NB * 6 + a] = 1e30;
      tail[NB * 6 + 3 + a] = -1e30;
    }
    for (int i = NB - 1; i >= 0; i--) {
      const double *bb = bins + (first + i) * 6;
      double *tb = tail + i * 6, *tn = tail + (i + 1) * 6;
      for (int a = 0; a < 3; a++) {
        tb[a] = bb[a] <= tn[a] ? bb[a] : tn[a];
        tb[3 + a] = bb[3 + a] >= tn[3 + a] ? bb[3 + a] : tn[3 + a];
      }
    }
    double pmn[3] = {1e30, 1e30, 1e30}, pmx[3] = {-1e30, -1e30, -1e30};
    int some = 0;
    for (int split = 1; split < NB; split++) {
      int bi = first + split - 1;
      some += counts[bi];
      if (counts[bi] > 0 && some < count) {
        const double *bb = bins + bi * 6;
        for (int a = 0; a < 3; a++) {
          if (bb[a] < pmn[a]) pmn[a] = bb[a];
          if (bb[3 + a] > pmx[a]) pmx[a] = bb[3 + a];
        }
        const double *tb = tail + split * 6;
        double cost =
            barea6(pmn[0], pmn[1], pmn[2], pmx[0], pmx[1], pmx[2])
                * (double)some
            + barea6(tb[0], tb[1], tb[2], tb[3], tb[4], tb[5])
                * (double)(count - some);
        if (cost < best_cost) {
          best_cost = cost;
          best_axis = axis;
          best_split = split;
        }
      }
    }
  }
  double leaf_cost =
      barea6(mn[0], mn[1], mn[2], mx[0], mx[1], mx[2]) * (double)count;
  int same = best_cost >= 1e299;
  if ((same || best_cost >= leaf_cost * 1.2) && count <= 16) {
    c->nodes[self].start = lo;
    c->nodes[self].count = count;
    return self;
  }
  int mid;
  if (same || deep >= 40) {
    mid = (lo + hi) / 2;
  } else {
    int i = lo, j = hi;
    while (i < j) {
      const double *b = c->bnd + (size_t)c->order[i] * 6;
      double cen = (b[best_axis] + b[3 + best_axis]) * 0.5;
      if ((cen - cmn[best_axis]) * scales[best_axis]
          < (double)best_split) {
        i++;
      } else {
        j--;
        int tmp = c->order[i];
        c->order[i] = c->order[j];
        c->order[j] = tmp;
      }
    }
    mid = i;
    if (mid <= lo || mid >= hi) mid = (lo + hi) / 2;
  }
  for (int a = 0; a < 3; a++) {
    c->nodes[self].lo[a] = mn[a];
    c->nodes[self].hi[a] = mx[a];
  }
  int l = bbuild(c, lo, mid, deep + 1);
  int r = bbuild(c, mid, hi, deep + 1);
  if (l < 0 || r < 0) return -1;
  c->nodes[self].left = l;
  c->nodes[self].right = r;
  return self;
}
typedef struct {
  bctx *c;
  double *box_flat; /* nw*48, grown by caller cap */
  int *kid_code, *kid_count;
  int nw, cap;
} wctx;
static void bbounds(bctx *c, int nd, double lo[3], double hi[3]) {
  if (c->nodes[nd].left >= 0) {
    for (int a = 0; a < 3; a++) {
      lo[a] = c->nodes[nd].lo[a];
      hi[a] = c->nodes[nd].hi[a];
    }
    return;
  }
  for (int a = 0; a < 3; a++) { lo[a] = 1e30; hi[a] = -1e30; }
  int start = c->nodes[nd].start, count = c->nodes[nd].count;
  for (int k = start; k < start + count; k++) {
    const double *b = c->bnd + (size_t)c->order[k] * 6;
    for (int a = 0; a < 3; a++) {
      if (b[a] < lo[a]) lo[a] = b[a];
      if (b[3 + a] > hi[a]) hi[a] = b[3 + a];
    }
  }
}
static int bwiden(wctx *w, int node) {
  int frontier[8];
  frontier[0] = node;
  int fn = 1;
  int expanding = 1;
  while (expanding && fn < 8) {
    int k = -1;
    double most = -1.;
    for (int j = 0; j < fn; j++) {
      int nd = frontier[j];
      if (w->c->nodes[nd].left >= 0) {
        double area = barea6(w->c->nodes[nd].lo[0],
                             w->c->nodes[nd].lo[1],
                             w->c->nodes[nd].lo[2],
                             w->c->nodes[nd].hi[0],
                             w->c->nodes[nd].hi[1],
                             w->c->nodes[nd].hi[2]);
        if (area > most) { most = area; k = j; }
      }
    }
    if (k < 0) expanding = 0;
    else {
      int nd = frontier[k];
      frontier[k] = w->c->nodes[nd].left;
      frontier[fn] = w->c->nodes[nd].right;
      fn++;
    }
  }
  if (w->nw >= w->cap) return -1;
  int idx = w->nw++;
  for (int i = 0; i < 8; i++) {
    double *bf = w->box_flat + (size_t)idx * 48 + i * 6;
    w->kid_code[idx * 8 + i] = 0;
    w->kid_count[idx * 8 + i] = 0;
    if (i < fn) {
      double lo[3], hi[3];
      bbounds(w->c, frontier[i], lo, hi);
      for (int a = 0; a < 3; a++) {
        bf[a] = lo[a];
        bf[3 + a] = hi[a];
      }
    } else {
      for (int a = 0; a < 3; a++) {
        bf[a] = 1e30;
        bf[3 + a] = -1e30;
      }
    }
  }
  for (int i = 0; i < fn; i++) {
    int nd = frontier[i];
    if (w->c->nodes[nd].left < 0) {
      w->kid_code[idx * 8 + i] = -(w->c->nodes[nd].start + 1);
      w->kid_count[idx * 8 + i] = w->c->nodes[nd].count;
    } else {
      int child = bwiden(w, nd);
      if (child < 0) return -1;
      w->kid_code[idx * 8 + i] = child + 1;
    }
  }
  return idx;
}
CAMLprim value caml_bvh_build(value tri_in, value n_v) {
  CAMLparam2(tri_in, n_v);
  CAMLlocal5(order_v, tri_flat_v, box_flat_v, kid_code_v, kid_count_v);
  CAMLlocal1(res);
  int n = Int_val(n_v);
  if (n < 0 || Wosize_val(tri_in) < (size_t)n * 9)
    caml_invalid_argument("bvh_build: bad size");
  const double *tin = n ? &Double_field(tri_in, 0) : NULL;
  double *bnd = malloc(sizeof(double) * 6 * (n ? n : 1));
  int *order = malloc(sizeof(int) * (n ? n : 1));
  bnode *nodes = malloc(sizeof(bnode) * (2 * (n ? n : 1) + 1));
  if (!bnd || !order || !nodes) {
    free(bnd); free(order); free(nodes);
    caml_raise_out_of_memory();
  }
  for (int i = 0; i < n; i++) {
    order[i] = i;
    const double *t = tin + (size_t)i * 9;
    double *b = bnd + (size_t)i * 6;
    for (int a = 0; a < 3; a++) {
      double bx = t[a] + t[3 + a], cx = t[a] + t[6 + a];
      double lo = bx <= cx ? bx : cx;
      double hi = bx >= cx ? bx : cx;
      b[a] = t[a] <= lo ? t[a] : lo;
      b[3 + a] = t[a] >= hi ? t[a] : hi;
    }
  }
  bctx c = { bnd, order, nodes, 0, 2 * n + 1 };
  int nw = 0;
  double *box_flat = NULL;
  int *kid_code = NULL, *kid_count = NULL;
  if (n > 0) {
    int root = bbuild(&c, 0, n, 0);
    int wcap = c.nnodes + 1;
    box_flat = malloc(sizeof(double) * 48 * wcap);
    kid_code = malloc(sizeof(int) * 8 * wcap);
    kid_count = malloc(sizeof(int) * 8 * wcap);
    if (root < 0 || !box_flat || !kid_code || !kid_count) {
      free(bnd); free(order); free(nodes);
      free(box_flat); free(kid_code); free(kid_count);
      caml_raise_out_of_memory();
    }
    wctx w = { &c, box_flat, kid_code, kid_count, 0, wcap };
    if (bwiden(&w, root) < 0) {
      free(bnd); free(order); free(nodes);
      free(box_flat); free(kid_code); free(kid_count);
      caml_raise_out_of_memory();
    }
    nw = w.nw;
  }
  order_v = caml_alloc_tuple(n);
  for (int i = 0; i < n; i++)
    Store_field(order_v, i, Val_long(order[i]));
  tri_flat_v = caml_alloc_float_array(n * 9);
  for (int k = 0; k < n; k++) {
    const double *t = tin + (size_t)order[k] * 9;
    for (int a = 0; a < 9; a++)
      Store_double_field(tri_flat_v, (size_t)k * 9 + a, t[a]);
  }
  box_flat_v = caml_alloc_float_array(nw * 48);
  for (int i = 0; i < nw * 48; i++)
    Store_double_field(box_flat_v, i, box_flat[i]);
  kid_code_v = caml_alloc_tuple(nw * 8);
  kid_count_v = caml_alloc_tuple(nw * 8);
  for (int i = 0; i < nw * 8; i++) {
    Store_field(kid_code_v, i, Val_long(kid_code[i]));
    Store_field(kid_count_v, i, Val_long(kid_count[i]));
  }
  free(bnd); free(order); free(nodes);
  free(box_flat); free(kid_code); free(kid_count);
  res = caml_alloc_tuple(5);
  Store_field(res, 0, order_v);
  Store_field(res, 1, tri_flat_v);
  Store_field(res, 2, box_flat_v);
  Store_field(res, 3, kid_code_v);
  Store_field(res, 4, kid_count_v);
  CAMLreturn(res);
}
