/* trace_kernel.c -- C+AVX2 whole-path kernel for the common opaque
 * case of src/render.ml trace()/render() rows.
 *
 * Why: OCaml has no SIMD and its per-op allocation (v3 records,
 * boxed Int64 in rng_f/hash3) makes trace ~3.5x slower than the
 * upstream native oracle at equal spp/bounces. This stub ports the
 * opaque path of render.ml trace() to C verbatim -- same spp,
 * bounces, sample counts, RNG stream and draw order, same float
 * arithmetic order (build -ffp-contract=off) -- so output is
 * pixel-identical to the OCaml path for eligible scenes, while the
 * BVH walk uses AVX2 f32x8 box lanes + f64x4 triangle quads and
 * value_noise hashes its 8 corners as two AVX2 4-wide 64-bit
 * hashes. Eligibility (checked in render.ml, whole scene or not at
 * all): no flake/photo,
 * wet=0 (finish/wear/rough_var, SSS, transmission and emissive
 * ported below:
 * named presets set fin=2/3). Anything else
 * keeps the existing OCaml trace bit for bit. No AVX2 at runtime:
 * batch/one return false and render.ml falls back the same way.
 * BOB_TRACE_KERNEL=0 forces the OCaml path (differential checks).
 *
 * Build wiring (build.sh): add src/trace_kernel.c next to
 * bvh_kernel.c/denoise_kernel.c in the cp line and in both
 * ocamlopt lines (server and bob), before -cclib -lm. No extra
 * compiler flags: AVX2 code is behind target attributes + CPUID.
 *
 * OCaml interface (render.ml):
 *   external trace_caps : unit -> int = "caml_trace_caps"
 *   external trace_register : float array -> int array ->
 *     float array -> int = "caml_trace_register"
 *   external trace_release : int -> unit = "caml_trace_release"
 *   external trace_batch : int -> float array -> float array ->
 *     int array -> int array -> bool = "caml_trace_batch"
 *   external trace_one : int -> float array -> int array -> bool
 *     = "caml_trace_one"
 * Blob/meta layouts are documented at caml_trace_register below.
 * Row workers are forked processes inheriting the registered
 * scene copy-on-write; the batch stub holds the runtime lock for
 * one row chunk (arrays must not move), like bvh_batch.
 */
#define _GNU_SOURCE
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <pthread.h>
#include <stdio.h>
#include <alloca.h>
#include <time.h>
#include <unistd.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/alloc.h>
#include <caml/threads.h>

#if defined(__x86_64__) || defined(__i386__)
#define TK_X86 1
#include <immintrin.h>
#if defined(__GNUC__) || defined(__clang__)
#include <cpuid.h>
#endif
#else
#define TK_X86 0
#endif

#if TK_X86 && (defined(__GNUC__) || defined(__clang__))
#define TK_TARGET __attribute__((target("avx2,fma,bmi,bmi2")))
#else
#define TK_TARGET
#endif

static const double TK_PI = 3.14159265358979323846; /* Math.pi=4*atan(1) */

/* upstream math.rt fmax/fmin verbatim (a>b?a:b / a<b?a:b): one
 * vmaxsd/vminsd, no libm PLT call. NaN in b propagates and NaN
 * in a yields b, exactly as upstream; libm fmax differed. */
static __attribute__((always_inline)) double tk_fmax(double a, double b) {
  return a > b ? a : b;
}
static __attribute__((always_inline)) double tk_fmin(double a, double b) {
  return a < b ? a : b;
}
/* __builtin_floor: vroundsd under TK_TARGET, inline sequence in
 * baseline wrappers; identical result to tk_floor() incl NaN/inf/-0 */
static __attribute__((always_inline)) double tk_floor(double x) {
  return __builtin_floor(x);
}

/* ------------------------------------------------------------- caps */
static int tk_caps_cached = -1;
#if TK_X86
/* AVX512DQ corner hash, reached through a pointer so the
 * AVX2-target value_noise_impl stays always_inline-able */
static void hash3_corners_dq(int64_t, int64_t, int64_t, float *);
static void (*tk_hash_corners)(int64_t, int64_t, int64_t, float *)
  = NULL;
#endif
static int tk_caps(void) {
  if (tk_caps_cached >= 0) return tk_caps_cached;
  int caps = 0;
#if TK_X86 && (defined(__GNUC__) || defined(__clang__))
  unsigned int eax, ebx, ecx, edx;
  if (__get_cpuid(1, &eax, &ebx, &ecx, &edx)) {
    int osxsave = (ecx >> 27) & 1, avx = (ecx >> 28) & 1;
    int ymm_os = 0;
    if (osxsave) {
      unsigned int lo, hi;
      __asm__ volatile("xgetbv" : "=a"(lo), "=d"(hi) : "c"(0));
      ymm_os = (lo & 0x6) == 0x6;
    }
    if (avx && ymm_os && __get_cpuid_max(0, NULL) >= 7) {
      unsigned int a7, b7, c7, d7;
      __cpuid_count(7, 0, a7, b7, c7, d7);
      if ((b7 >> 5) & 1) caps |= 1; /* AVX2 */
      if ((caps & 1) && (b7 & 1)) { /* AVX512F + OS zmm state */
        unsigned int lo, hi;
        __asm__ volatile("xgetbv" : "=a"(lo), "=d"(hi) : "c"(0));
        if ((lo & 0xE6) == 0xE6) {
          caps |= 2;
          if ((b7 >> 17) & 1) caps |= 4; /* AVX512DQ: vpmullq */
        }
      }
    }
  }
#endif
  const char *e = getenv("BOB_TRACE_KERNEL");
  if (e && strcmp(e, "0") == 0) caps = 0;
#if TK_X86
  if (caps & 4) tk_hash_corners = hash3_corners_dq;
#endif
  tk_caps_cached = caps;
  return caps;
}
CAMLprim value caml_trace_caps(value unit) {
  (void)unit;
  return Val_int(tk_caps());
}

/* ------------------------------------------------------------- scene */
/* strides (doubles) in the registration blob */
#define TRI_STRIDE 24   /* p0 e1 e2 n0 n1 n2 mat ng0 pad2 */
#define MAT_STRIDE 16   /* base3 metallic rough transmission ior
                           clearcoat sheen emit3 alpha depth pad */
#define EXTRA_STRIDE 48 /* shader color2_3 scale bump center3 half
                           snow lit grain_x3 grain_up3 emissive3
                           emission_strength, pad22..34 (C-side),
                           fin fin_k wear rough_var pad */
#define LIGHT_STRIDE 32 /* kind pos3 dir3 color3 power radius size
                           size2 angle blend camera t3 b3 cos_out
                           cos_in cos_max le3 pad2 */
#define WORLD_N 30      /* top3 horizon3 bottom3 strength glow3
                           glow_height physical sun_dir3
                           sun_strength fog fog_color3 fog_height
                           sweep3 room3 */

typedef struct {
  _Alignas(32) float b[6][8];
  int32_t kid[8]; /* render.ml encoding; leaf = -(start+1) */
  int32_t cnt[8];
  int32_t valid; /* kid[j] != 0 mask, filled at register */
  int32_t pad;
} tk_wide;
typedef struct {
  _Alignas(32) double p[9][4]; /* tri_flat quad, leaf order */
  int32_t was[4];
  int32_t pad[4];
} tk_quad;
typedef struct {
  _Alignas(32) double p[9][4]; /* hair quad: p0 e1 r0 dr dot(e1,e1) */
  int32_t was[4];
  int32_t pad[4];
} tk_hquad;

typedef struct tk_scene_s {
  double *tri;    /* ntri*TRI_STRIDE, original index order */
  double *mats;   /* nmat*MAT_STRIDE */
  double *extras; /* nmat*EXTRA_STRIDE */
  double *lights; /* nlight*LIGHT_STRIDE */
  double world[WORLD_N];
  tk_wide *wides;
  tk_quad *quads; /* ceil(ntri/4), leaf order */
  int32_t ntri, nw, nmat, nlight, bounces, ground_mi;
  double clamp_indirect, ground_z;
  double air[14]; /* wet low lit atime aunit wind3 rain much
                     size gust fps pad */
  int all_opaque; /* every mat alpha>=1, no transmission tint:
                     shadow is any-hit */
  double *fast_mats; /* 16 doubles/mat: base3 metallic rough ior
                        clearcoat sheen alpha (shader=0 clamped) */
  /* emissive triangles (render.ml emit_table): per entry
   * tri, le3, ng3, lum, cdf in emit_data (9 doubles), near[] */
  double *emit_data; int32_t *emit_near;
  int32_t nemit; double emit_total;
  /* HDRI env (render.ml env_image): px3 + cdf per pixel */
  double *env_px, *env_cdf;
  int32_t ew, eh; double estrength, erot;
  /* hair segments (24 doubles each) + median-split BVH */
  double *hair;
  int32_t nhair, *hair_order, *hair_nodes; /* node: lo3 hi3 as
    doubles in hair_node_box; ints: left right start count */
  float *hair_node_box;
  float *hair_f32; /* leaf order, 12 floats/seg */
  int32_t nhair_nodes;
  tk_wide *hair_wides; /* binary tree collapsed to 8-wide */
  tk_hquad *hair_quads; /* per-leaf quads, leaf kid = -(base+1) */
  int32_t nhair_wides;
  double *edges; /* ntri*9 rounded-edge neighbour normals */
  double *rest; /* ntri*9 rest corners (a,b,c per tri, original
                   index order; zero triple = no record), or NULL
                   when the blob carried no rest extension */
  double *rest_flags; /* nmat, 1 = material extra.rest */
  double *edge; /* nmat*3 metal edge tint (material_extra.edge,
                   round 20), or NULL when the blob carried no
                   edge extension */
  double *aniso; /* nmat*2 (aniso, brush) per material
                    (round 21), or NULL when absent */
} tk_scene;

static void tk_scene_free(tk_scene *s) {
  if (!s) return;
  free(s->tri); free(s->mats); free(s->extras); free(s->lights);
  free(s->wides); free(s->quads);
  free(s->fast_mats); free(s->emit_data); free(s->emit_near);
  free(s->env_px); free(s->env_cdf);
  free(s->hair); free(s->hair_order); free(s->hair_nodes);
  free(s->hair_node_box); free(s->hair_f32);
  free(s->hair_wides); free(s->hair_quads); free(s->edges);
  free(s->rest); free(s->rest_flags); free(s->edge);
  free(s->aniso);
  free(s);
}
static void *tk_xalloc(size_t bytes) {
  if (bytes == 0) bytes = 32;
  size_t r = (bytes + 31) & ~(size_t)31;
  void *p = aligned_alloc(32, r);
  if (!p) caml_raise_out_of_memory();
  memset(p, 0, r);
  return p;
}
/* uninitialized variant for buffers the caller fully writes */

static double tk_now_ms(void) {
  struct timespec ts; clock_gettime(CLOCK_MONOTONIC, &ts);
  return ts.tv_sec * 1000.0 + ts.tv_nsec / 1e6;
}
static int tk_timing(void) {
  static int v = -1;
  if (v < 0) v = getenv("BOB_TIMING") ? 1 : 0;
  return v;
}
static void *tk_xalloc_raw(size_t bytes) {
  if (bytes == 0) bytes = 32;
  size_t r = (bytes + 31) & ~(size_t)31;
  void *p = aligned_alloc(32, r);
  if (!p) caml_raise_out_of_memory();
  return p;
}
static double *tk_xdup(const double *src, size_t n) {
  double *p = tk_xalloc_raw(sizeof(double) * (n ? n : 1));
  if (n) memcpy(p, src, sizeof(double) * n);
  return p;
}

/* handle table: (generation << 20) | (slot + 1), as bvh_kernel */
typedef struct { tk_scene *s; uint32_t gen; } tk_slot;
static tk_slot *tk_slots = NULL;
static int32_t tk_slots_cap = 0;
static pthread_mutex_t tk_mu = PTHREAD_MUTEX_INITIALIZER;
static tk_scene *tk_scene_of(long h) {
  long low = h & 0xFFFFF;
  if (low == 0 || low - 1 >= tk_slots_cap) return NULL;
  tk_slot *sl = &tk_slots[low - 1];
  if (sl->gen != (uint32_t)(h >> 20)) return NULL;
  return sl->s;
}
static long tk_install(tk_scene *s) {
  pthread_mutex_lock(&tk_mu);
  int32_t i;
  for (i = 0; i < tk_slots_cap; i++) if (!tk_slots[i].s) break;
  if (i == tk_slots_cap) {
    int32_t ncap = tk_slots_cap ? tk_slots_cap * 2 : 16;
    tk_slot *ns = realloc(tk_slots, sizeof(tk_slot) * ncap);
    if (!ns) {
      pthread_mutex_unlock(&tk_mu);
      tk_scene_free(s);
      caml_raise_out_of_memory();
    }
    for (int32_t j = tk_slots_cap; j < ncap; j++) {
      ns[j].s = NULL; ns[j].gen = 1;
    }
    tk_slots = ns; tk_slots_cap = ncap;
  }
  tk_slots[i].s = s;
  long h = ((long)tk_slots[i].gen << 20) | (long)(i + 1);
  pthread_mutex_unlock(&tk_mu);
  return h;
}
CAMLprim value caml_trace_release(value handle) {
  long h = Long_val(handle), low = h & 0xFFFFF;
  pthread_mutex_lock(&tk_mu);
  if (low != 0 && low - 1 < tk_slots_cap &&
      tk_slots[low - 1].gen == (uint32_t)(h >> 20)) {
    tk_scene_free(tk_slots[low - 1].s);
    tk_slots[low - 1].s = NULL;
    if (++tk_slots[low - 1].gen == 0) tk_slots[low - 1].gen = 1;
  }
  pthread_mutex_unlock(&tk_mu);
  return Val_unit;
}

/* blob sections, in order: tri(ntri*24) tri_flat(ntri*9)
 * box_flat(nw*48) mats(nmat*16) extras(nmat*48) lights(nlight*32)
 * world(30) params(16: clamp_indirect ground_z air14), then
 * env px(ew*eh*3) cdf(ew*eh) strength rot (ew=0: just the two
 * zeros), then edges(ntri*9).  Hair (nhair*32) is a separate
 * array argument.  meta: [ntri nw nmat nlight bounces
 * ground_mi, kid_code(nw*8), kid_count(nw*8), order(ntri),
 * ew, eh, nhair] */

typedef struct { long lo, hi, node; } htask;
typedef struct {
  tk_scene *s; double *hb; htask *stack; long sp; int active;
  pthread_mutex_t mu; pthread_cond_t cv;
} hbuild;
/* Hair BVH build workers: only large subtrees go through the
 * shared queue (mutex + cond broadcast per node was the fixed
 * cost at fur scale); small subtrees are finished on a local
 * stack, and node ids are claimed in blocks. Tree shape is
 * unchanged: same SAH, same partition, same leaves. */
static TK_TARGET void *tk_hbuild_worker(void *arg) {
  hbuild *hbld = (hbuild *)arg;
  tk_scene *s = hbld->s;
  double *hb = hbld->hb;
  htask local[128];
  int lsp = 0, holding = 0;
  long node_block = 0, node_left = 0;
  for (;;) {
    if (lsp == 0) {
      pthread_mutex_lock(&hbld->mu);
      if (holding) {
        hbld->active--;
        holding = 0;
        pthread_cond_broadcast(&hbld->cv);
      }
      while (hbld->sp == 0 && hbld->active > 0)
        pthread_cond_wait(&hbld->cv, &hbld->mu);
      if (hbld->sp == 0) {
        pthread_mutex_unlock(&hbld->mu);
        return NULL;
      }
      local[lsp++] = hbld->stack[--hbld->sp];
      hbld->active++;
      holding = 1;
      pthread_mutex_unlock(&hbld->mu);
    }
    htask cur = local[--lsp];
  long lo = cur.lo, hi = cur.hi, node = cur.node;
  int32_t *nd = s->hair_nodes + node * 4;
  float *box = s->hair_node_box + node * 6;
  double mn[3] = {1e30,1e30,1e30}, mx[3] = {-1e30,-1e30,-1e30};
  double cmn[3] = {1e30,1e30,1e30}, cmx[3] = {-1e30,-1e30,-1e30};
  for (long k = lo; k < hi; k++) {
    const double *b = hb + k * 6;
    for (int a = 0; a < 3; a++) {
      if (b[a] < mn[a]) mn[a] = b[a];
      if (b[3 + a] > mx[a]) mx[a] = b[3 + a];
      double c = (b[a] + b[3 + a]) * 0.5;
      if (c < cmn[a]) cmn[a] = c;
      if (c > cmx[a]) cmx[a] = c;
    }
  }
  for (int a = 0; a < 3; a++) {
    box[a] = nextafterf((float)mn[a], -INFINITY);
    box[3 + a] = nextafterf((float)mx[a], INFINITY);
  }
  if (hi - lo <= 8) { /* leaf 8 measured best on fur bench (4: node-bound, 16: quad-bound) */
    nd[0] = -1; nd[1] = -1;
    nd[2] = (int32_t)lo; nd[3] = (int32_t)(hi - lo);
    goto hleaf;
  }
  double ext[3] = {cmx[0]-cmn[0], cmx[1]-cmn[1], cmx[2]-cmn[2]};
  double bx = mx[0]-mn[0], by = mx[1]-mn[1], bz = mx[2]-mn[2];
  double parent_area = 2 * (bx*by + by*bz + bz*bx);
  int best_axis = -1, best_bin = -1;
  double best_cost = (double)(hi - lo); /* leaf cost */
  if (parent_area > 0) {
    /* bins[axis][bin]: bounds + count, one pass */
    double bmn[3][16][3], bmx[3][16][3];
    long bcnt[3][16];
    for (int axis = 0; axis < 3; axis++)
      for (int i = 0; i < 16; i++) {
        bcnt[axis][i] = 0;
        for (int a = 0; a < 3; a++) {
          bmn[axis][i][a] = 1e30; bmx[axis][i][a] = -1e30;
        }
      }
    double scale[3];
    for (int axis = 0; axis < 3; axis++)
      scale[axis] = ext[axis] > 1e-12 ? 16.0 / ext[axis] : 0;
    if (scale[0] == 0 || scale[1] == 0 || scale[2] == 0)
      goto hleaf;
    for (long k = lo; k < hi; k++) {
      const double *b = hb + k * 6;
      for (int axis = 0; axis < 3; axis++) {
        double c = (b[axis] + b[3 + axis]) * 0.5;
        int bin = (int)((c - cmn[axis]) * scale[axis]);
        if (bin > 15) bin = 15;
        if (bin < 0) bin = 0;
        bcnt[axis][bin]++;
        for (int a = 0; a < 3; a++) {
          if (b[a] < bmn[axis][bin][a]) bmn[axis][bin][a] = b[a];
          if (b[3 + a] > bmx[axis][bin][a])
            bmx[axis][bin][a] = b[3 + a];
        }
      }
    }
    for (int axis = 0; axis < 3; axis++) {
      if (scale[axis] == 0) goto hleaf;
      double smn[17][3], smx[17][3];
      long scnt[17];
      scnt[16] = 0;
      for (int a = 0; a < 3; a++) {
        smn[16][a] = 1e30; smx[16][a] = -1e30;
      }
      for (int i = 15; i >= 0; i--) {
        scnt[i] = scnt[i + 1] + bcnt[axis][i];
        for (int a = 0; a < 3; a++) {
          smn[i][a] = bmn[axis][i][a] < smn[i+1][a]
                      ? bmn[axis][i][a] : smn[i+1][a];
          smx[i][a] = bmx[axis][i][a] > smx[i+1][a]
                      ? bmx[axis][i][a] : smx[i+1][a];
        }
      }
      double pmn[3] = {1e30,1e30,1e30};
      double pmx[3] = {-1e30,-1e30,-1e30};
      long pcnt = 0;
      for (int i = 0; i < 15; i++) {
        pcnt += bcnt[axis][i];
        for (int a = 0; a < 3; a++) {
          if (bmn[axis][i][a] < pmn[a]) pmn[a] = bmn[axis][i][a];
          if (bmx[axis][i][a] > pmx[a]) pmx[a] = bmx[axis][i][a];
        }
        long rcnt = scnt[i + 1];
        if (pcnt == 0 || rcnt == 0) goto hleaf;
        double px = pmx[0]-pmn[0], py = pmx[1]-pmn[1];
        double pz = pmx[2]-pmn[2];
        double rx = smx[i+1][0]-smn[i+1][0];
        double ry = smx[i+1][1]-smn[i+1][1];
        double rz = smx[i+1][2]-smn[i+1][2];
        double cost = 0.125
          + (2*(px*py+py*pz+pz*px) * pcnt
             + 2*(rx*ry+ry*rz+rz*rx) * rcnt) / parent_area;
        if (cost < best_cost) {
          best_cost = cost; best_axis = axis; best_bin = i;
        }
      }
    }
  }
  if (best_axis < 0) {
    nd[0] = -1; nd[1] = -1;
    nd[2] = (int32_t)lo; nd[3] = (int32_t)(hi - lo);
    goto hleaf;
  }
  long mid;
  {
    double scale = 16.0 / ext[best_axis];
    long i = lo, j = hi - 1;
    while (i <= j) {
      const double *b = hb + i * 6;
      double c = (b[best_axis] + b[3 + best_axis]) * 0.5;
      int bin = (int)((c - cmn[best_axis]) * scale);
      if (bin > 15) bin = 15;
      if (bin <= best_bin) i++;
      else {
        int32_t tmp = s->hair_order[i];
        s->hair_order[i] = s->hair_order[j];
        s->hair_order[j] = tmp;
        for (int a = 0; a < 6; a++) {
          double t = hb[i * 6 + a];
          hb[i * 6 + a] = hb[j * 6 + a];
          hb[j * 6 + a] = t;
        }
        j--;
      }
    }
    mid = i;
    if (mid == lo || mid == hi) mid = (lo + hi) / 2;
  }
  long left, right;
  if (node_left < 2) {
    node_block = __atomic_fetch_add(&s->nhair_nodes, 32,
                                    __ATOMIC_RELAXED);
    node_left = 32;
  }
  left = node_block; right = node_block + 1;
  node_block += 2; node_left -= 2;
  nd[0] = (int32_t)left; nd[1] = (int32_t)right;
  nd[2] = 0; nd[3] = 0;
  {
    htask kids[2] = {{lo, mid, left}, {mid, hi, right}};
    for (int q = 0; q < 2; q++) {
      if (kids[q].hi - kids[q].lo > 2048 || lsp >= 128) {
        pthread_mutex_lock(&hbld->mu);
        hbld->stack[hbld->sp++] = kids[q];
        pthread_cond_broadcast(&hbld->cv);
        pthread_mutex_unlock(&hbld->mu);
      } else {
        local[lsp++] = kids[q];
      }
    }
  }
  continue;
  hleaf:
  nd[0] = -1; nd[1] = -1;
  nd[2] = (int32_t)lo; nd[3] = (int32_t)(hi - lo);
  }
}
static int tk_thread_count(void) {
  const char *e = getenv("BOB_THREADS");
  if (e) { long v = atol(e); if (v >= 1) return v > 256 ? 256 : (int)v; }
  long n = sysconf(_SC_NPROCESSORS_ONLN);
  return n < 1 ? 1 : (n > 256 ? 256 : (int)n);
}

typedef struct { int32_t start, count, base; } tk_leaf_task;
typedef struct {
  tk_scene *s; const tk_leaf_task *tasks; long lo, hi;
} tk_quad_job;
static TK_TARGET void *tk_quad_worker(void *arg) {
  tk_quad_job *job = (tk_quad_job *)arg;
  tk_scene *s = job->s;
  for (long ti = job->lo; ti < job->hi; ti++) {
    long start = job->tasks[ti].start;
    long count = job->tasks[ti].count;
    long nquad = job->tasks[ti].base;
    for (long q0 = 0; q0 < count; q0 += 4) {
      tk_hquad *q = &s->hair_quads[nquad++];
      for (int lane = 0; lane < 4; lane++) {
        if (q0 + lane < count) {
          int idx = s->hair_order[start + q0 + lane];
          const double *sg = s->hair + (size_t)idx * 32;
          q->p[0][lane] = sg[0];
          q->p[1][lane] = sg[1];
          q->p[2][lane] = sg[2];
          q->p[3][lane] = sg[24];
          q->p[4][lane] = sg[25];
          q->p[5][lane] = sg[26];
          q->p[6][lane] = sg[7];
          q->p[7][lane] = sg[8] - sg[7];
          q->p[8][lane] = sg[27];
          q->was[lane] = idx;
        } else {
          q->was[lane] = -1;
          for (int c = 0; c < 9; c++) q->p[c][lane] = 0;
        }
      }
    }
  }
  return NULL;
}
/* hair prep: e1=haxis*hlen (24..26), c=|e1|^2 (27), BVH boxes
 * + identity order -- one parallel pass over the 256B-strided
 * records. Per-seg writes are disjoint. */
typedef struct {
  tk_scene *s; double *hb; long lo, hi;
} tk_hprep_job;
static TK_TARGET void *tk_hprep_worker(void *arg) {
  tk_hprep_job *job = (tk_hprep_job *)arg;
  for (long i = job->lo; i < job->hi; i++) {
    job->s->hair_order[i] = (int32_t)i;
    double *sg = job->s->hair + (size_t)i * 32;
    sg[24] = sg[3] * sg[6]; sg[25] = sg[4] * sg[6];
    sg[26] = sg[5] * sg[6];
    sg[27] = sg[24]*sg[24] + sg[25]*sg[25] + sg[26]*sg[26];
    double r = sg[7] > sg[8] ? sg[7] : sg[8];
    double *b = job->hb + i * 6;
    for (int a = 0; a < 3; a++) {
      double e = sg[a] + sg[24 + a];
      b[a] = (sg[a] < e ? sg[a] : e) - r;
      b[3 + a] = (sg[a] > e ? sg[a] : e) + r;
    }
  }
  return NULL;
}
CAMLprim value caml_trace_register(value blob_v, value meta_v,
                                   value hair_v) {
  CAMLparam3(blob_v, meta_v, hair_v);
  if (Wosize_val(meta_v) < 6)
    caml_invalid_argument("trace_register: meta too small");
  long ntri = Long_val(Field(meta_v, 0)), nw = Long_val(Field(meta_v, 1));
  long nmat = Long_val(Field(meta_v, 2)), nlight = Long_val(Field(meta_v, 3));
  if (ntri < 0 || nw < 0 || nmat < 0 || nlight < 0 ||
      Wosize_val(meta_v) != (mlsize_t)(6 + nw * 16 + ntri + 3))
    caml_invalid_argument("trace_register: inconsistent meta");
  long ew = Long_val(Field(meta_v, 6 + nw * 16 + ntri));
  long eh = Long_val(Field(meta_v, 7 + nw * 16 + ntri));
  long nhair = Long_val(Field(meta_v, 8 + nw * 16 + ntri));
  if (ew < 0 || eh < 0 || nhair < 0)
    caml_invalid_argument("trace_register: bad env dims");
  size_t need = (size_t)ntri * TRI_STRIDE + (size_t)ntri * 9 +
                (size_t)nw * 48 + (size_t)nmat * MAT_STRIDE +
                (size_t)nmat * EXTRA_STRIDE +
                (size_t)nlight * LIGHT_STRIDE + WORLD_N + 16 +
                (size_t)ew * eh * 4 + 2 + (size_t)ntri * 9;
  /* rest extension (round 19): after the base blob, rest
   * corners ntri*9 then per-material rest flags nmat, packed
   * by render.ml trace_kernel_register. Absent = no rest. */
  size_t rest_ext = (size_t)ntri * 9 + (size_t)nmat;
  /* edge extension (round 20): after the rest extension (or
   * the base blob), per-material edge tint nmat*3, packed by
   * render.ml trace_kernel_register. Absent = no edge. */
  size_t edge_ext = (size_t)nmat * 3;
  /* aniso extension (round 21): after edge, per-material
   * (aniso, brush) nmat*2. The packer always appends
   * edge+aniso, so produced sizes are need+edge+aniso and
   * need+rest+edge+aniso (distinct unless rest_ext=0);
   * legacy sizes without aniso still parse. */
  size_t aniso_ext = (size_t)nmat * 2;
  size_t blob_n = Wosize_val(blob_v);
  int has_aniso = blob_n == need + edge_ext + aniso_ext
                  || blob_n == need + rest_ext + edge_ext
                                   + aniso_ext;
  int has_edge = has_aniso || blob_n == need + edge_ext
                 || blob_n == need + rest_ext + edge_ext;
  int has_rest = blob_n == need + rest_ext + edge_ext + aniso_ext
                 || blob_n == need + rest_ext + edge_ext
                 || (blob_n == need + rest_ext
                     && rest_ext != edge_ext);
  if ((blob_n != need && !has_rest && !has_edge)
      || Wosize_val(hair_v) != (size_t)nhair * 32)
    caml_invalid_argument("trace_register: inconsistent blob");
  /* read the blob through Double_field into a C copy first: the
   * OCaml array may move on allocation below */
  double tk_t0 = tk_now_ms();
  /* read sections straight from the OCaml float array: no OCaml
   * allocation happens below (only C malloc), so it cannot move;
   * each section is memcpy'd out by tk_xdup before any raise */
  const double *blob = need ? &Double_field(blob_v, 0) : NULL;
  long *meta = tk_xalloc_raw(sizeof(long) * Wosize_val(meta_v));
  for (mlsize_t i = 0; i < Wosize_val(meta_v); i++)
    meta[i] = Long_val(Field(meta_v, i));

  tk_scene *s = calloc(1, sizeof(tk_scene));
  if (!s) { free(meta); caml_raise_out_of_memory(); }
  s->ntri = (int32_t)ntri; s->nw = (int32_t)nw;
  s->nmat = (int32_t)nmat; s->nlight = (int32_t)nlight;
  s->bounces = (int32_t)meta[4]; s->ground_mi = (int32_t)meta[5];
  const double *p = blob;
  s->tri = tk_xdup(p, (size_t)ntri * TRI_STRIDE);
  for (long i = 0; i < ntri; i++) {
    double *tri = s->tri + (size_t)i * TRI_STRIDE;
    double cx = tri[4]*tri[8] - tri[5]*tri[7];
    double cy = tri[5]*tri[6] - tri[3]*tri[8];
    double cz = tri[3]*tri[7] - tri[4]*tri[6];
    double cl = sqrt(cx*cx + cy*cy + cz*cz);
    double il = cl < 1e-300 ? 0 : 1.0 / cl;
    tri[19] = cx * il; tri[20] = cy * il; tri[21] = cz * il;
  }
  p += (size_t)ntri * TRI_STRIDE;
  const double *tri_flat = p; p += (size_t)ntri * 9;
  const double *box_flat = p; p += (size_t)nw * 48;
  s->mats = tk_xdup(p, (size_t)nmat * MAT_STRIDE);
  p += (size_t)nmat * MAT_STRIDE;
  s->extras = tk_xdup(p, (size_t)nmat * EXTRA_STRIDE);
  p += (size_t)nmat * EXTRA_STRIDE;
  s->lights = tk_xdup(p, (size_t)nlight * LIGHT_STRIDE);
  p += (size_t)nlight * LIGHT_STRIDE;
  memcpy(s->world, p, sizeof(double) * WORLD_N); p += WORLD_N;
  s->clamp_indirect = p[0]; s->ground_z = p[1];
  memcpy(s->air, p + 2, sizeof(double) * 14);
  p += 16;
  s->ew = (int32_t)ew; s->eh = (int32_t)eh;
  if (ew > 0 && eh > 0) {
    s->env_px = tk_xdup(p, (size_t)ew * eh * 3);
    s->env_cdf = tk_xdup(p + (size_t)ew * eh * 3,
                         (size_t)ew * eh);
  }
  s->estrength = p[(size_t)ew * eh * 4];
  s->erot = p[(size_t)ew * eh * 4 + 1];
  s->nhair = (int32_t)nhair;
  if (nhair > 0)
    s->hair = tk_xdup(&Double_field(hair_v, 0),
                      (size_t)nhair * 32);
  /* e1/c precompute + factor range run in the parallel
   * hair-prep pass below, fused with the BVH box fill */
  if (ntri > 0)
    s->edges = tk_xdup(p + (size_t)ew * eh * 4 + 2,
                       (size_t)ntri * 9);
  if (has_rest) {
    s->rest = tk_xdup(blob + need, (size_t)ntri * 9);
    s->rest_flags = tk_xdup(blob + need + (size_t)ntri * 9,
                            (size_t)nmat);
  }
  if (has_edge)
    s->edge = tk_xdup(blob + need + (has_rest ? rest_ext : 0),
                      edge_ext);
  if (has_aniso)
    s->aniso = tk_xdup(blob + need + (has_rest ? rest_ext : 0)
                       + edge_ext, aniso_ext);
  s->wides = tk_xalloc_raw(sizeof(tk_wide) * (nw ? nw : 1));
  for (long wi = 0; wi < nw; wi++) {
    tk_wide *w = &s->wides[wi];
    w->valid = 0;
    for (int j = 0; j < 8; j++) {
      long code = meta[6 + wi * 8 + j];
      long cnt = meta[6 + nw * 8 + wi * 8 + j];
      w->kid[j] = (int32_t)code;
      w->cnt[j] = (int32_t)cnt;
      if (code != 0) w->valid |= 1 << j;
      if (code == 0) {
        for (int a = 0; a < 3; a++) {
          w->b[a][j] = INFINITY; w->b[a + 3][j] = -INFINITY;
        }
      } else {
        const double *b = box_flat + wi * 48 + j * 6;
        for (int a = 0; a < 3; a++) {
          w->b[a][j] = nextafterf((float)b[a], -INFINITY);
          w->b[a + 3][j] = nextafterf((float)b[a + 3], INFINITY);
        }
      }
    }
  }
  /* f64 quad table (leaf order): upstream meet() serves
   * closest, any-hit and shadow alike, so no f32 octet table
   * is built (round 18) */
  long nquad = (ntri + 3) / 4;
  s->quads = tk_xalloc_raw(sizeof(tk_quad) * (nquad ? nquad : 1));
  for (long q = 0; q < nquad; q++) {
    tk_quad *qd = &s->quads[q];
    for (int j = 0; j < 4; j++) {
      long k = q * 4 + j;
      if (k < ntri) {
        qd->was[j] = (int32_t)meta[6 + nw * 16 + k];
        for (int c = 0; c < 9; c++)
          qd->p[c][j] = tri_flat[k * 9 + c];
      } else { qd->was[j] = -1;
        for (int c = 0; c < 9; c++) qd->p[c][j] = 0; }
    }
  }
  /* precompute grain axes (wood/marble) into extra pad slots
   * 22..30 and the shader=0 clamped material per mat */
  for (long mi = 0; mi < nmat; mi++) {
    double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
    double gx = ex[12], gy = ex[13], gz = ex[14];
    double ux = ex[15], uy = ex[16], uz = ex[17];
    double cx = uy*gz - uz*gy, cy = uz*gx - ux*gz, cz = ux*gy - uy*gx;
    double cl = sqrt(cx*cx + cy*cy + cz*cz);
    double yx = 0, yy = 0, yz = 0;
    if (cl >= 1e-300) { double il = 1.0/cl; yx = cx*il; yy = cy*il; yz = cz*il; }
    ex[22] = gx; ex[23] = gy; ex[24] = gz;
    ex[25] = yx; ex[26] = yy; ex[27] = yz;
    ex[28] = gy*yz - gz*yy; ex[29] = gz*yx - gx*yz;
    ex[30] = gx*yy - gy*yx;
    /* planks constants for snow (wood): inv_w, len, inv_len */
    double pw_ = fabs(ex[10]);
    if (pw_ > 0) {
      double len_ = pw_ * (ex[10] < 0 ? 1e4 : 7.0);
      ex[31] = 1.0 / pw_; ex[32] = len_; ex[33] = 1.0 / len_;
    } else { ex[31] = 0; ex[32] = 0; ex[33] = 0; }
  }
  /* upstream opaque[]: alpha >= 1 and (transmission <= 0 or
   * metallic >= 1); all_opaque = every mat opaque, so shadow
   * is any-hit */
  s->all_opaque = 1;
  for (long mi = 0; mi < nmat; mi++) {
    const double *m = s->mats + (size_t)mi * MAT_STRIDE;
    if (!(m[12] >= 1 && (m[5] <= 0 || m[3] >= 1)))
      s->all_opaque = 0;
  }
  s->fast_mats = tk_xalloc_raw(sizeof(double) * 16 * (nmat ? nmat : 1));
  for (long mi = 0; mi < nmat; mi++) {
    const double *m = s->mats + (size_t)mi * MAT_STRIDE;
    double *f = s->fast_mats + mi * 16;
    f[0]=m[0]; f[1]=m[1]; f[2]=m[2];
    { double ii = m[6] < 1 ? 1 : m[6];
      double rr = (ii - 1) / (ii + 1);
      double hd = 1.186 * rr * rr;
      if (hd > 0.04) hd = 0.04;
      if (hd < rr * rr) hd = rr * rr;
      f[9] = hd;
      s->extras[(size_t)mi * EXTRA_STRIDE + 34] = hd; }
    f[3]= m[3]<0?0:(m[3]>1?1:m[3]);
    f[4]= m[4]<0.02?0.02:(m[4]>1?1:m[4]);
    f[5]= m[6]<1.0001?1.0001:m[6];
    f[6]= m[7]<0?0:(m[7]>1?1:m[7]);
    f[7]= m[8]<0?0:(m[8]>1?1:m[8]);
    f[8]=m[12];
    f[10]= m[5]<0?0:(m[5]>1?1:m[5]);
    f[11]=m[13];
    { const double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
      if (tk_fmax(ex[18], tk_fmax(ex[19], ex[20])) > 0) {
        f[12]=ex[18]*ex[21]; f[13]=ex[19]*ex[21];
        f[14]=ex[20]*ex[21];
      } else { f[12]=m[9]; f[13]=m[10]; f[14]=m[11]; } }
  }
  /* emissive table: tris whose raw emission glows, weighted
   * lum(le)*area (render.ml ensure_emitters verbatim) */
  {
    long cap = 0;
    for (long k = 0; k < ntri; k++) {
      const double *tri = s->tri + (size_t)k * TRI_STRIDE;
      long mi = (long)tri[18];
      if (mi < 0 || mi >= nmat) continue;
      const double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
      const double *m = s->mats + (size_t)mi * MAT_STRIDE;
      double le[3];
      if (tk_fmax(ex[18], tk_fmax(ex[19], ex[20])) > 0) {
        le[0] = ex[18] * ex[21]; le[1] = ex[19] * ex[21];
        le[2] = ex[20] * ex[21];
      } else { le[0] = m[9]; le[1] = m[10]; le[2] = m[11]; }
      if (tk_fmax(le[0], tk_fmax(le[1], le[2])) <= 0) continue;
      double crx = tri[4]*tri[8] - tri[5]*tri[7];
      double cry = tri[5]*tri[6] - tri[3]*tri[8];
      double crz = tri[3]*tri[7] - tri[4]*tri[6];
      double cl = sqrt(crx*crx + cry*cry + crz*crz);
      double ll = 0.2126*le[0] + 0.7152*le[1] + 0.0722*le[2];
      double pw = ll * cl * 0.5;
      if (pw <= 0) continue;
      if (s->nemit == cap) {
        cap = cap ? cap * 2 : 64;
        s->emit_data = realloc(s->emit_data,
                               sizeof(double) * 9 * cap);
        if (!s->emit_data) caml_raise_out_of_memory();
      }
      double *e = s->emit_data + (size_t)s->nemit * 9;
      s->emit_total += pw;
      e[0] = (double)k;
      e[1] = le[0]; e[2] = le[1]; e[3] = le[2];
      if (cl > 1e-300) {
        double il = 1.0 / cl;
        e[4] = crx * il; e[5] = cry * il; e[6] = crz * il;
      } else { e[4] = 0; e[5] = 0; e[6] = 1; }
      e[7] = ll; e[8] = s->emit_total;
      s->nemit++;
    }
    s->emit_near = tk_xalloc_raw(sizeof(int32_t)
                             * (s->nemit ? s->nemit : 1));
    long kk = 0, ii = 0;
    while (kk < s->nemit) {
      if (ii < s->nemit
          && s->emit_data[(size_t)kk * 9 + 8] * (double)s->nemit
             >= (double)ii * s->emit_total) {
        s->emit_near[ii] = (int32_t)kk; ii++;
      } else kk++;
    }
  }
  for (long li = 0; li < nlight; li++) {
    double *L = s->lights + (size_t)li * LIGHT_STRIDE;
    L[29] = 1.0 / (L[12] * 0.5); /* inv half size */
    L[30] = 1.0 / (L[13] * 0.5);
    L[31] = L[12] * L[13];       /* area */
  }

  if (tk_timing()) fprintf(stderr, "register pre-hair %.1fms nhair=%ld need=%zu\n", tk_now_ms()-tk_t0, nhair, need); fflush(stderr);
  double tk_t1 = tk_now_ms();
  /* hair BVH: binned SAH over segment bounds, upstream
     Bvh::build shape -- boxes in a flat array permuted with
     the order, all three axes binned in one pass per node
     (was four passes over the 256B-strided segment records) */
  if (nhair > 0) {
    s->hair_order = tk_xalloc_raw(sizeof(int32_t) * nhair);
    double *hb = tk_xalloc_raw(sizeof(double) * 6 * nhair);
    {
      int pthreads = nhair >= 4096 ? tk_thread_count() : 1;
      tk_hprep_job *pjobs =
        tk_xalloc_raw(sizeof(tk_hprep_job) * pthreads);
      for (int j = 0; j < pthreads; j++) {
        pjobs[j].s = s; pjobs[j].hb = hb;
        pjobs[j].lo = nhair * j / pthreads;
        pjobs[j].hi = nhair * (j + 1) / pthreads;
      }
      if (pthreads <= 1) tk_hprep_worker(&pjobs[0]);
      else {
        pthread_t *th = tk_xalloc_raw(sizeof(pthread_t) * pthreads);
        for (int j = 0; j < pthreads; j++)
          if (pthread_create(&th[j], NULL, tk_hprep_worker,
                             &pjobs[j]))
            th[j] = 0;
        for (int j = 0; j < pthreads; j++)
          if (!th[j]) tk_hprep_worker(&pjobs[j]);
        for (int j = 0; j < pthreads; j++)
          if (th[j]) pthread_join(th[j], NULL);
        free(th);
      }
      free(pjobs);
    }
    long cap_nodes = 2 * nhair + 1 + 8192; /* node-id blocks */
    s->hair_nodes = tk_xalloc_raw(sizeof(int32_t) * 4 * cap_nodes);
    s->hair_node_box = tk_xalloc_raw(sizeof(float) * 6 * cap_nodes);
    htask *stack = tk_xalloc_raw(sizeof(htask) * (nhair + 2));
    s->nhair_nodes = 1;
    stack[0] = (htask){0, nhair, 0};
    hbuild hbld = { s, hb, stack, 1, 0,
                    PTHREAD_MUTEX_INITIALIZER,
                    PTHREAD_COND_INITIALIZER };
    int hthreads = nhair >= 4096 ? tk_thread_count() : 1;
    if (hthreads <= 1) tk_hbuild_worker(&hbld);
    else {
      pthread_t *th = tk_xalloc_raw(sizeof(pthread_t) * hthreads);
      for (int j = 0; j < hthreads; j++)
        if (pthread_create(&th[j], NULL, tk_hbuild_worker, &hbld))
          th[j] = 0;
      int any = 0;
      for (int j = 0; j < hthreads; j++) if (th[j]) any = 1;
      if (!any) tk_hbuild_worker(&hbld);
      for (int j = 0; j < hthreads; j++)
        if (th[j]) pthread_join(th[j], NULL);
      free(th);
    }
    free(stack);
    free(hb);
    if (tk_timing()) fprintf(stderr,"hair bvh-build %.1fms nodes=%d\n", tk_now_ms()-tk_t1, s->nhair_nodes); fflush(stderr);
    /* collapse binary tree to 8-wide nodes (upstream widen:
     * largest-area internal child gives way to its two children
     * until 8 frontier nodes or only leaves) + per-leaf quads */
    s->hair_wides = tk_xalloc_raw(sizeof(tk_wide)
                                  * (s->nhair_nodes + 1));
    s->hair_quads = tk_xalloc_raw(sizeof(tk_hquad) * (nhair + 1));
    {
      int32_t *todo = tk_xalloc_raw(sizeof(int32_t)
                                * (s->nhair_nodes + 1));
      long todo_n = 0, todo_i = 0;
      long nquad = 0;
      tk_leaf_task *leaf_tasks = tk_xalloc_raw(
        sizeof(tk_leaf_task) * (s->nhair_nodes + 1));
      long nleaf_tasks = 0;
      todo[todo_n++] = 0;
      while (todo_i < todo_n) {
        int32_t on[8];
        int n = 1;
        on[0] = todo[todo_i];
        for (;;) {
          if (n >= 8) break;
          int k = -1;
          double most = -1;
          for (int j = 0; j < n; j++) {
            const int32_t *nd = s->hair_nodes + (size_t)on[j] * 4;
            if (nd[0] < 0) continue;
            const float *bx = s->hair_node_box + (size_t)on[j] * 6;
            double dx = bx[3] - bx[0], dy = bx[4] - bx[1];
            double dz = bx[5] - bx[2];
            double area = 2 * (dx*dy + dy*dz + dz*dx);
            if (area > most) { most = area; k = j; }
          }
          if (k < 0) break;
          const int32_t *nd = s->hair_nodes + (size_t)on[k] * 4;
          on[k] = nd[0];
          on[n++] = nd[1];
        }
        tk_wide *w = &s->hair_wides[todo_i];
        w->valid = (1 << n) - 1;
        for (int j = 0; j < 8; j++) {
          for (int a = 0; a < 3; a++) {
            w->b[a][j] = INFINITY;
            w->b[3 + a][j] = -INFINITY;
          }
          w->kid[j] = 0; w->cnt[j] = 0;
        }
        for (int j = 0; j < n; j++) {
          const int32_t *nd = s->hair_nodes + (size_t)on[j] * 4;
          const float *bx = s->hair_node_box + (size_t)on[j] * 6;
          for (int a = 0; a < 6; a++) w->b[a][j] = bx[a];
          if (nd[0] < 0) {
            long start = nd[2], count = nd[3];
            w->kid[j] = -(int32_t)(nquad + 1);
            w->cnt[j] = (int32_t)count;
            leaf_tasks[nleaf_tasks++] =
              (tk_leaf_task){(int32_t)start, (int32_t)count,
                             (int32_t)nquad};
            nquad += (count + 3) / 4;
          } else {
            w->kid[j] = (int32_t)(todo_n + 1);
            todo[todo_n++] = on[j];
          }
        }
        todo_i++;
      }
      {
        int qthreads = nhair >= 4096 ? tk_thread_count() : 1;
        if (qthreads <= 1 || nleaf_tasks < 8) {
          tk_quad_job job = { s, leaf_tasks, 0, nleaf_tasks };
          tk_quad_worker(&job);
        } else {
          pthread_t *th = tk_xalloc_raw(sizeof(pthread_t)
                                        * qthreads);
          tk_quad_job *jobs = tk_xalloc_raw(sizeof(tk_quad_job)
                                            * qthreads);
          for (int j = 0; j < qthreads; j++) {
            jobs[j].s = s; jobs[j].tasks = leaf_tasks;
            jobs[j].lo = nleaf_tasks * j / qthreads;
            jobs[j].hi = nleaf_tasks * (j + 1) / qthreads;
            if (pthread_create(&th[j], NULL, tk_quad_worker,
                               &jobs[j]))
              th[j] = 0;
          }
          int any = 0;
          for (int j = 0; j < qthreads; j++) if (th[j]) any = 1;
          if (!any) {
            tk_quad_job job = { s, leaf_tasks, 0, nleaf_tasks };
            tk_quad_worker(&job);
          }
          for (int j = 0; j < qthreads; j++)
            if (th[j]) pthread_join(th[j], NULL);
          free(th); free(jobs);
        }
      }
      free(leaf_tasks);
      s->nhair_wides = (int32_t)todo_n;
      free(todo);
      free(s->hair_order); s->hair_order = NULL;
      free(s->hair_nodes); s->hair_nodes = NULL;
      free(s->hair_node_box); s->hair_node_box = NULL;
    }
  }
  if (tk_timing()) fprintf(stderr, "register hair-bvh %.1fms total %.1fms\n", tk_now_ms()-tk_t1, tk_now_ms()-tk_t0); fflush(stderr);
  free(meta);
  CAMLreturn(Val_long(tk_install(s)));
}

/* ------------------------------------------------- scalar helpers */
/* All arithmetic below mirrors render.ml expression order. */
typedef struct { double x, y, z; } v3;
static __attribute__((always_inline)) v3 v3_(double x, double y, double z) {
  v3 r = {x, y, z}; return r;
}
static __attribute__((always_inline)) v3 vadd(v3 a, v3 b) { return v3_(a.x+b.x, a.y+b.y, a.z+b.z); }
static __attribute__((always_inline)) v3 vsub(v3 a, v3 b) { return v3_(a.x-b.x, a.y-b.y, a.z-b.z); }
static __attribute__((always_inline)) v3 vmul(v3 a, double s) { return v3_(a.x*s, a.y*s, a.z*s); }
static __attribute__((always_inline)) v3 vhad(v3 a, v3 b) { return v3_(a.x*b.x, a.y*b.y, a.z*b.z); }
static __attribute__((always_inline)) double vdot(v3 a, v3 b) { return a.x*b.x + a.y*b.y + a.z*b.z; }
static __attribute__((always_inline)) v3 vcross(v3 a, v3 b) {
  return v3_(a.y*b.z - a.z*b.y, a.z*b.x - a.x*b.z, a.x*b.y - a.y*b.x);
}
static __attribute__((always_inline)) double vlen2(v3 a) { return vdot(a, a); }
static __attribute__((always_inline)) double vlen(v3 a) { return sqrt(vlen2(a)); }
static __attribute__((always_inline)) v3 vnorm(v3 a) {
  double l = vlen(a);
  if (l <= 1e-300) return v3_(0, 0, 1); /* norm_in */
  return vmul(a, 1.0 / l);
}
static __attribute__((always_inline)) double dclamp(double x, double lo, double hi) {
  return tk_fmin(tk_fmax(x, lo), hi); /* upstream clamp order */
}
static __attribute__((always_inline)) double max_comp(v3 a) { return tk_fmax(a.x, tk_fmax(a.y, a.z)); }
static TK_TARGET __attribute__((always_inline)) double lum3(v3 a) {
  return 0.2126*a.x + 0.7152*a.y + 0.0722*a.z;
}
static TK_TARGET __attribute__((always_inline)) double pow5(double x) { double x2 = x*x; return x2*x2*x; }
static TK_TARGET __attribute__((always_inline)) double smooth_t(double t) { return t*t*(3.0 - 2.0*t); }
static TK_TARGET __attribute__((always_inline)) double smooth_step(double a, double b, double x) {
  return smooth_t(dclamp((x - a) / (b - a), 0, 1));
}
static TK_TARGET __attribute__((always_inline)) double power_heuristic(double a, double b) {
  double a2 = a*a, b2 = b*b;
  if (a2 + b2 <= 0) return 1;
  return a2 / (a2 + b2);
}

/* Upstream Rng (math.rt): PCG32 + Owen-scrambled Sobol pairs
 * for the first 24 dimensions of each sample after rng_start.
 * Identical stream to render.ml. */
typedef struct {
  uint64_t state, inc;
  uint32_t key, idx;
  int dim;
  uint32_t seeds[48]; /* 2 rounds x 3 x 8 pairs, transposed */
  uint32_t now[16];
} tk_rng;
static TK_TARGET __attribute__((always_inline)) uint32_t hash32(uint32_t x) {
  x ^= x >> 16; x *= 0x7feb352dU;
  x ^= x >> 15; x *= 0x846ca68bU;
  return x ^ (x >> 16);
}
static TK_TARGET __attribute__((always_inline)) uint32_t rng_next_u32(tk_rng *r) {
  uint64_t old = r->state;
  r->state = old * 6364136223846793005ULL + r->inc;
  uint32_t xorshifted = (uint32_t)(((old >> 18) ^ old) >> 27);
  uint32_t rot = (uint32_t)(old >> 59);
  return rot ? (xorshifted >> rot) | (xorshifted << (32 - rot))
             : xorshifted;
}
#if TK_X86
static TK_TARGET __attribute__((always_inline)) __m256i
hash32_8(__m256i x) {
  x = _mm256_xor_si256(x, _mm256_srli_epi32(x, 16));
  x = _mm256_mullo_epi32(x, _mm256_set1_epi32(0x7feb352d));
  x = _mm256_xor_si256(x, _mm256_srli_epi32(x, 15));
  x = _mm256_mullo_epi32(x, _mm256_set1_epi32((int)0x846ca68bU));
  return _mm256_xor_si256(x, _mm256_srli_epi32(x, 16));
}
#endif
static TK_TARGET void rng_seeds_from_key(tk_rng *r) {
#if TK_X86
  for (int q = 0; q < 2; q++) {
    __m256i inner = hash32_8(_mm256_setr_epi32(
        q*16, q*16+2, q*16+4, q*16+6,
        q*16+8, q*16+10, q*16+12, q*16+14));
    __m256i ps = hash32_8(_mm256_xor_si256(
        _mm256_set1_epi32((int)r->key), inner));
    _mm256_storeu_si256((__m256i *)(r->seeds + q * 24), ps);
    _mm256_storeu_si256((__m256i *)(r->seeds + q * 24 + 8),
                        hash32_8(ps));
    _mm256_storeu_si256((__m256i *)(r->seeds + q * 24 + 16),
        hash32_8(_mm256_xor_si256(ps,
            _mm256_set1_epi32(0x5bd1e995))));
  }
#else
  for (int q = 0; q < 2; q++)
    for (int i = 0; i < 8; i++) {
      uint32_t ps = hash32(r->key ^ hash32((uint32_t)(q * 16 + i * 2)));
      r->seeds[q * 24 + i] = ps;
      r->seeds[q * 24 + 8 + i] = hash32(ps);
      r->seeds[q * 24 + 16 + i] = hash32(ps ^ 0x5bd1e995U);
    }
#endif
}
static TK_TARGET void rng_init(tk_rng *r, uint64_t seed,
                               uint64_t stream) {
  r->state = 0;
  r->inc = (stream << 1) | 1;
  r->key = (uint32_t)(seed ^ (seed >> 32));
  r->idx = 0; r->dim = 24;
  rng_seeds_from_key(r);
  rng_next_u32(r);
  r->state += seed;
  rng_next_u32(r);
}
static TK_TARGET __attribute__((always_inline)) uint32_t rev32(uint32_t x) {
  x = (x << 16) | (x >> 16);
  x = ((x & 0x00ff00ffU) << 8) | ((x & 0xff00ff00U) >> 8);
  x = ((x & 0x0f0f0f0fU) << 4) | ((x & 0xf0f0f0f0U) >> 4);
  x = ((x & 0x33333333U) << 2) | ((x & 0xccccccccU) >> 2);
  return ((x & 0x55555555U) << 1) | ((x & 0xaaaaaaaaU) >> 1);
}
static TK_TARGET __attribute__((always_inline)) void rng_start(tk_rng *r, int i) {
  r->idx = rev32((uint32_t)i);
  r->dim = 0;
}
static TK_TARGET __attribute__((always_inline)) uint32_t lk(uint32_t v, uint32_t seed) {
  v += seed;
  v ^= v * 0x6c50b47cU;
  v ^= v * 0xb82f1e52U;
  v ^= v * 0xc7afe638U;
  v ^= v * 0x8d22f6e6U;
  v = ((v & 0x55555555U) << 1) | ((v >> 1) & 0x55555555U);
  v = ((v & 0x33333333U) << 2) | ((v >> 2) & 0x33333333U);
  v = ((v & 0x0f0f0f0fU) << 4) | ((v >> 4) & 0x0f0f0f0fU);
  return v;
}
static TK_TARGET __attribute__((always_inline)) uint32_t swap_bytes32(uint32_t x) {
  return (x << 24) | ((x & 0x0000ff00U) << 8)
         | ((x & 0x00ff0000U) >> 8) | (x >> 24);
}
#if TK_X86
/* lk() on 8 lanes: integer ops only, bit-identical to scalar */
static TK_TARGET __attribute__((always_inline)) __m256i
lk8(__m256i v, __m256i seed) {
  v = _mm256_add_epi32(v, seed);
  v = _mm256_xor_si256(v, _mm256_mullo_epi32(
      v, _mm256_set1_epi32(0x6c50b47c)));
  v = _mm256_xor_si256(v, _mm256_mullo_epi32(
      v, _mm256_set1_epi32((int)0xb82f1e52U)));
  v = _mm256_xor_si256(v, _mm256_mullo_epi32(
      v, _mm256_set1_epi32((int)0xc7afe638U)));
  v = _mm256_xor_si256(v, _mm256_mullo_epi32(
      v, _mm256_set1_epi32((int)0x8d22f6e6U)));
  __m256i m5 = _mm256_set1_epi32(0x55555555);
  v = _mm256_or_si256(_mm256_slli_epi32(
        _mm256_and_si256(v, m5), 1),
        _mm256_and_si256(_mm256_srli_epi32(v, 1), m5));
  __m256i m3 = _mm256_set1_epi32(0x33333333);
  v = _mm256_or_si256(_mm256_slli_epi32(
        _mm256_and_si256(v, m3), 2),
        _mm256_and_si256(_mm256_srli_epi32(v, 2), m3));
  __m256i mf = _mm256_set1_epi32(0x0f0f0f0f);
  v = _mm256_or_si256(_mm256_slli_epi32(
        _mm256_and_si256(v, mf), 4),
        _mm256_and_si256(_mm256_srli_epi32(v, 4), mf));
  return v;
}
#endif
static TK_TARGET void rng_round(tk_rng *r, int k) {
#if TK_X86
  const uint32_t *sd = r->seeds + (k & 1) * 24;
  __m256i z = lk8(_mm256_set1_epi32((int)r->idx),
                  _mm256_loadu_si256((const __m256i *)sd));
  z = _mm256_shuffle_epi8(z, _mm256_setr_epi8(
      3,2,1,0, 7,6,5,4, 11,10,9,8, 15,14,13,12,
      3,2,1,0, 7,6,5,4, 11,10,9,8, 15,14,13,12));
  __m256i y = z;
  y = _mm256_xor_si256(y, _mm256_and_si256(
      _mm256_srli_epi32(y, 1), _mm256_set1_epi32(0x55555555)));
  y = _mm256_xor_si256(y, _mm256_and_si256(
      _mm256_srli_epi32(y, 2), _mm256_set1_epi32(0x33333333)));
  y = _mm256_xor_si256(y, _mm256_and_si256(
      _mm256_srli_epi32(y, 4), _mm256_set1_epi32(0x0f0f0f0f)));
  y = _mm256_xor_si256(y, _mm256_and_si256(
      _mm256_srli_epi32(y, 8), _mm256_set1_epi32(0x00ff00ff)));
  y = _mm256_xor_si256(y, _mm256_srli_epi32(y, 16));
  __m256i bswap = _mm256_setr_epi8(
      3,2,1,0, 7,6,5,4, 11,10,9,8, 15,14,13,12,
      3,2,1,0, 7,6,5,4, 11,10,9,8, 15,14,13,12);
  _mm256_storeu_si256((__m256i *)r->now, _mm256_shuffle_epi8(
      lk8(z, _mm256_loadu_si256((const __m256i *)(sd + 8))),
      bswap));
  _mm256_storeu_si256((__m256i *)(r->now + 8),
      _mm256_shuffle_epi8(
      lk8(y, _mm256_loadu_si256((const __m256i *)(sd + 16))),
      bswap));
#else
  for (int i = 0; i < 8; i++) {
    int b = (k & 1) * 24 + i;
    uint32_t z = swap_bytes32(lk(r->idx, r->seeds[b]));
    uint32_t y = z;
    y ^= (y >> 1) & 0x55555555U;
    y ^= (y >> 2) & 0x33333333U;
    y ^= (y >> 4) & 0x0f0f0f0fU;
    y ^= (y >> 8) & 0x00ff00ffU;
    y ^= y >> 16;
    r->now[i] = swap_bytes32(lk(z, r->seeds[b + 8]));
    r->now[8 + i] = swap_bytes32(lk(y, r->seeds[b + 16]));
  }
#endif
}
static TK_TARGET __attribute__((always_inline)) double rng_f(tk_rng *r) {
  int d = r->dim;
  uint32_t u;
  if (d < 24) {
    if (d % 16 == 0) rng_round(r, d / 16);
    r->dim = d + 1;
    u = r->now[(d & 1) * 8 + (d / 2 & 7)]; /* pre-swapped */
  } else {
    u = rng_next_u32(r);
  }
  return (double)u * 2.3283064365386963e-10;
}

/* hash3: OCaml Int64 wrapping arithmetic = uint64 here */
static TK_TARGET __attribute__((always_inline)) double hash3(int64_t x, int64_t y, int64_t z) {
  uint64_t h = ((uint64_t)x * 73856093ULL) ^
               (((uint64_t)y * 19349663ULL) ^
                ((uint64_t)z * 83492791ULL));
  h ^= h >> 33; h *= 0xff51afd7ed558ccdULL;
  h ^= h >> 33; h *= 0xc4ceb9fe1a85ec53ULL;
  h ^= h >> 33;
  return (double)(h & 0xFFFFFFULL) / 16777216.0;
}
#if TK_X86
/* 4-wide hash3 (AVX2) */
/* low 64 bits of a*C for 32-bit C: alo*C (32x32->64) plus
 * (ahi*C low32)<<32 */
static TK_TARGET __m256i mul64_c32(__m256i a, uint32_t c) {
  __m256i cv = _mm256_set1_epi64x((int64_t)c);
  __m256i lo = _mm256_mul_epu32(a, cv);
  __m256i hi = _mm256_mullo_epi32(_mm256_srli_epi64(a, 32),
                                  _mm256_set1_epi32((int)c));
  return _mm256_add_epi64(lo, _mm256_slli_epi64(hi, 32));
}
/* low 64 bits of a*C for 64-bit C = clo + chi<<32:
 * alo*clo + ((alo*chi + ahi*clo) low32)<<32 */
static TK_TARGET __m256i mul64_c64(__m256i a, uint64_t c) {
  uint32_t clo = (uint32_t)c, chi = (uint32_t)(c >> 32);
  __m256i lo = _mm256_mul_epu32(a, _mm256_set1_epi64x((int64_t)clo));
  __m256i cross = _mm256_add_epi32(
      _mm256_mullo_epi32(a, _mm256_set1_epi32((int)chi)),
      _mm256_mullo_epi32(_mm256_srli_epi64(a, 32),
                         _mm256_set1_epi32((int)clo)));
  return _mm256_add_epi64(lo, _mm256_slli_epi64(cross, 32));
}
static TK_TARGET void hash3_4(const int64_t xs[4], const int64_t ys[4],
                              const int64_t zs[4], float out[4]) {
  __m256i x = _mm256_loadu_si256((const __m256i *)xs);
  __m256i y = _mm256_loadu_si256((const __m256i *)ys);
  __m256i z = _mm256_loadu_si256((const __m256i *)zs);
  __m256i h = _mm256_xor_si256(
      mul64_c32(x, 73856093u),
      _mm256_xor_si256(mul64_c32(y, 19349663u),
                       mul64_c32(z, 83492791u)));
  h = _mm256_xor_si256(h, _mm256_srli_epi64(h, 33));
  h = mul64_c64(h, 0xff51afd7ed558ccdULL);
  h = _mm256_xor_si256(h, _mm256_srli_epi64(h, 33));
  h = mul64_c64(h, 0xc4ceb9fe1a85ec53ULL);
  h = _mm256_xor_si256(h, _mm256_srli_epi64(h, 33));
  h = _mm256_and_si256(h, _mm256_set1_epi64x(0xFFFFFFLL));
  int64_t lanes[4];
  _mm256_storeu_si256((__m256i *)lanes, h);
  for (int i = 0; i < 4; i++) out[i] = (float)lanes[i] * (1.0f/16777216.0f);
}

#if defined(__GNUC__) || defined(__clang__)
#define TK_TARGET512 __attribute__((target("avx512f,avx2,fma,bmi,bmi2")))
#else
#define TK_TARGET512
#endif
/* 8-wide hash3 (AVX-512): same decomposition as hash3_4 */
static TK_TARGET512 __m512i mul64_c32_8(__m512i a, uint32_t c) {
  __m512i lo = _mm512_mul_epu32(a, _mm512_set1_epi64((int64_t)c));
  __m512i hi = _mm512_mullo_epi32(_mm512_srli_epi64(a, 32),
                                  _mm512_set1_epi32((int)c));
  return _mm512_add_epi64(lo, _mm512_slli_epi64(hi, 32));
}
static TK_TARGET512 __m512i mul64_c64_8(__m512i a, uint64_t c) {
  uint32_t clo = (uint32_t)c, chi = (uint32_t)(c >> 32);
  __m512i lo = _mm512_mul_epu32(a, _mm512_set1_epi64((int64_t)clo));
  __m512i cross = _mm512_add_epi32(
      _mm512_mullo_epi32(a, _mm512_set1_epi32((int)chi)),
      _mm512_mullo_epi32(_mm512_srli_epi64(a, 32),
                         _mm512_set1_epi32((int)clo)));
  return _mm512_add_epi64(lo, _mm512_slli_epi64(cross, 32));
}
static TK_TARGET512 void hash3_8(const int64_t xs[8],
                                 const int64_t ys[8],
                                 const int64_t zs[8], float out[8]) {
  __m512i x = _mm512_loadu_si512(xs);
  __m512i y = _mm512_loadu_si512(ys);
  __m512i z = _mm512_loadu_si512(zs);
  __m512i h = _mm512_xor_si512(
      mul64_c32_8(x, 73856093u),
      _mm512_xor_si512(mul64_c32_8(y, 19349663u),
                       mul64_c32_8(z, 83492791u)));
  h = _mm512_xor_si512(h, _mm512_srli_epi64(h, 33));
  h = mul64_c64_8(h, 0xff51afd7ed558ccdULL);
  h = _mm512_xor_si512(h, _mm512_srli_epi64(h, 33));
  h = mul64_c64_8(h, 0xc4ceb9fe1a85ec53ULL);
  h = _mm512_xor_si512(h, _mm512_srli_epi64(h, 33));
  h = _mm512_and_si512(h, _mm512_set1_epi64(0xFFFFFFLL));
  int64_t lanes[8];
  _mm512_storeu_si512(lanes, h);
  for (int i = 0; i < 8; i++) out[i] = (float)lanes[i] * (1.0f/16777216.0f);
}
#if defined(__GNUC__) || defined(__clang__)
#define TK_TARGET512DQ \
  __attribute__((target("avx512f,avx512dq,avx2,fma,bmi,bmi2")))
#else
#define TK_TARGET512DQ
#endif
/* AVX512DQ form: vpmullq replaces each 5-instruction 64-bit
 * multiply decomposition, corner vectors are built in registers
 * (no stack arrays), and the <2^24 results convert epi64->ps in
 * one instruction (exact, same values as the scalar loop). */
static TK_TARGET512DQ __attribute__((noinline)) void hash3_corners_dq(int64_t x, int64_t y,
                                            int64_t z, float out[8]) {
  __m512i vx = _mm512_add_epi64(
      _mm512_set1_epi64(x),
      _mm512_set_epi64(1, 0, 1, 0, 1, 0, 1, 0));
  __m512i vy = _mm512_add_epi64(
      _mm512_set1_epi64(y),
      _mm512_set_epi64(1, 1, 0, 0, 1, 1, 0, 0));
  __m512i vz = _mm512_add_epi64(
      _mm512_set1_epi64(z),
      _mm512_set_epi64(1, 1, 1, 1, 0, 0, 0, 0));
  __m512i h = _mm512_xor_si512(
      _mm512_mullo_epi64(vx, _mm512_set1_epi64(73856093LL)),
      _mm512_xor_si512(
          _mm512_mullo_epi64(vy, _mm512_set1_epi64(19349663LL)),
          _mm512_mullo_epi64(vz, _mm512_set1_epi64(83492791LL))));
  h = _mm512_xor_si512(h, _mm512_srli_epi64(h, 33));
  h = _mm512_mullo_epi64(
      h, _mm512_set1_epi64((int64_t)0xff51afd7ed558ccdULL));
  h = _mm512_xor_si512(h, _mm512_srli_epi64(h, 33));
  h = _mm512_mullo_epi64(
      h, _mm512_set1_epi64((int64_t)0xc4ceb9fe1a85ec53ULL));
  h = _mm512_xor_si512(h, _mm512_srli_epi64(h, 33));
  h = _mm512_and_si512(h, _mm512_set1_epi64(0xFFFFFFLL));
  __m256 f = _mm512_cvt_roundepi64_ps(
      h, _MM_FROUND_TO_NEAREST_INT | _MM_FROUND_NO_EXC);
  _mm256_storeu_ps(out, _mm256_mul_ps(f, _mm256_set1_ps(1.0f/16777216.0f)));
}
#endif

/* value_noise/fbm: upstream f64 verbatim (render.rt); hash
 * corners exact in f32, interpolation in f64 */
static TK_TARGET __attribute__((always_inline)) double
value_noise_impl(v3 p, v3 *grad, int want_grad) {
  double xi = tk_floor(p.x), yi = tk_floor(p.y), zi = tk_floor(p.z);
  double tx = p.x - xi, ty = p.y - yi, tz = p.z - zi;
  double fx = smooth_t(tx), fy = smooth_t(ty), fz = smooth_t(tz);
  int64_t x = (int64_t)xi, y = (int64_t)yi, z = (int64_t)zi;
  float c[8];
#if TK_X86
  if (((tk_caps_cached >= 0 ? tk_caps_cached : tk_caps()) & 4)) {
    tk_hash_corners(x, y, z, c);
  } else if (((tk_caps_cached >= 0 ? tk_caps_cached : tk_caps()) & 2)) {
    int64_t xs[8] = {x, x+1, x, x+1, x, x+1, x, x+1};
    int64_t ys[8] = {y, y, y+1, y+1, y, y, y+1, y+1};
    int64_t zs[8] = {z, z, z, z, z+1, z+1, z+1, z+1};
    hash3_8(xs, ys, zs, c);
  } else {
    int64_t xs[4] = {x, x+1, x, x+1}, ys[4] = {y, y, y+1, y+1};
    int64_t zs[4] = {z, z, z, z};
    hash3_4(xs, ys, zs, c);
    int64_t zs2[4] = {z+1, z+1, z+1, z+1};
    hash3_4(xs, ys, zs2, c + 4);
  }
#else
  c[0]=(float)hash3(x,y,z);     c[1]=(float)hash3(x+1,y,z);
  c[2]=(float)hash3(x,y+1,z);   c[3]=(float)hash3(x+1,y+1,z);
  c[4]=(float)hash3(x,y,z+1);   c[5]=(float)hash3(x+1,y,z+1);
  c[6]=(float)hash3(x,y+1,z+1); c[7]=(float)hash3(x+1,y+1,z+1);
#endif
  double c000=c[0],c100=c[1],c010=c[2],c110=c[3];
  double c001=c[4],c101=c[5],c011=c[6],c111=c[7];
  double k1 = c100 - c000, k2 = c010 - c000, k3 = c001 - c000;
  double k4 = c110 - c010 - k1, k5 = c011 - c001 - k2;
  double k6 = c101 - c001 - k1;
  double k7 = c111 - c011 - c101 + c001 - k4;
  double v = c000 + k1*fx + k2*fy + k3*fz + k4*fx*fy
            + k5*fy*fz + k6*fz*fx + k7*fx*fy*fz;
  if (want_grad)
    *grad = v3_(6*tx*(1-tx)*(k1 + k4*fy + k6*fz + k7*fy*fz),
                6*ty*(1-ty)*(k2 + k4*fx + k5*fz + k7*fx*fz),
                6*tz*(1-tz)*(k3 + k5*fy + k6*fx + k7*fx*fy));
  return v;
}
static TK_TARGET __attribute__((always_inline)) double value_noise(v3 p, v3 *grad) {
  return value_noise_impl(p, grad, 1);
}
static TK_TARGET __attribute__((always_inline)) double fbm_d(v3 p, int oct, v3 *grad) {
  double s = 0, a = 0.5, f = 1;
  v3 g = v3_(0, 0, 0);
  v3 q = p;
  for (int i = 0; i < oct; i++) {
    v3 dv;
    double v = value_noise(q, &dv);
    s += a * v;
    g = vadd(g, vmul(dv, a * f));
    q = vadd(vmul(q, 2.03), v3_(1.7, 9.2, 3.1));
    a *= 0.5; f *= 2.03;
  }
  double k = 1.0 / (1.0 - 2.0 * a);
  *grad = vmul(g, k);
  return s * k;
}
static TK_TARGET __attribute__((always_inline)) double value_noise_v(v3 p) {
  return value_noise_impl(p, NULL, 0);
}
static TK_TARGET __attribute__((always_inline)) double fbm(v3 p, int oct) {
  double s = 0, a = 0.5;
  v3 q = p;
  for (int i = 0; i < oct; i++) {
    s += a * value_noise_v(q);
    q = vadd(vmul(q, 2.03), v3_(1.7, 9.2, 3.1));
    a *= 0.5;
  }
  return s * (1.0 / (1.0 - 2.0 * a));
}
static TK_TARGET __attribute__((always_inline)) double voronoi(v3 p) {
  int64_t xi = (int64_t)tk_floor(p.x), yi = (int64_t)tk_floor(p.y);
  int64_t zi = (int64_t)tk_floor(p.z);
  double best = 1e9;
  for (int i = 0; i < 27; i++) {
    int64_t cx = xi + i/9 - 1, cy = yi + i/3 % 3 - 1, cz = zi + i % 3 - 1;
    v3 fp = v3_((double)cx + hash3(cx, cy, cz),
                (double)cy + hash3(cy, cz, cx + 7),
                (double)cz + hash3(cz, cx, cy + 13));
    best = tk_fmin(best, vlen2(vsub(fp, p)));
  }
  return tk_fmin(sqrt(best), 1);
}
static TK_TARGET __attribute__((always_inline)) int mortar(v3 q) {
  double row = tk_floor(q.z);
  double off = ((int64_t)row % 2 == 0) ? 0 : 0.5;
  double bx = q.x * 0.5 + off, by = q.y * 0.5 + off;
  double m = 0.06;
  return bx - tk_floor(bx) < m || q.z - row < m * 2.0 ||
         (by - tk_floor(by) < m && fabs(q.y) > 1e-9);
}
static TK_TARGET __attribute__((always_inline)) v3 pattern_at(v3 p, double scale, v3 n, int brick) {
  v3 q = vadd(vmul(p, scale), v3_(1.234e-4, 1.234e-4, 1.234e-4));
  if (brick) q.z *= 1.6;
  double fx = q.x, fy = q.y, fz = q.z;
  if (brick) {
    if (fabs(n.x) > 0.99999 && fx - tk_floor(fx) < 2.5e-4) fx += 0.5;
    if (fabs(n.y) > 0.99999 && fy - tk_floor(fy) < 2.5e-4) fy += 0.5;
    if (fabs(n.z) > 0.99999 && fz - tk_floor(fz) < 2.5e-4) fz += 0.5;
  }
  return v3_(fx, fy, fz);
}
enum { SH_CHECKER=1, SH_NOISE=2, SH_MARBLE=3, SH_WOOD=4, SH_GRADIENT=5,
       SH_BRICK=6, SH_VORONOI=7, SH_WAVE=8, SH_STRIPES=9, SH_ALPINE=10, SH_WINDOWS=11, SH_RIPPLE=12 };
static TK_TARGET __attribute__((always_inline)) double pattern(int kind, v3 p, double scale, int far_) {
  /* upstream pattern() f64 verbatim */
  v3 q = vadd(vmul(p, scale), v3_(1.234e-4, 1.234e-4, 1.234e-4));
  if (kind == SH_CHECKER) {
    int64_t s = (int64_t)(tk_floor(q.x) + tk_floor(q.y) + tk_floor(q.z));
    return (((s % 2) + 2) % 2 == 0) ? 0 : 1;
  } else if (kind == SH_NOISE) {
    return fbm(q, 5);
  } else if (kind == SH_MARBLE) {
    double t = q.x * 0.6 + q.z * 0.4 + 6.0 * fbm(vmul(q, 0.8), 6);
    double sn = 1.0 - fabs(sin(t));
    double sn2 = sn * sn;
    return sn2 * sn2 * sn2 * 0.85 + 0.15 * fbm(vmul(q, 3.0), 3);
  } else if (kind == SH_WOOD) {
    double wy = q.y + 3.7, wz = q.z * 1.6 + 2.3;
    double r = sqrt(wy * wy + wz * wz)
              + 0.8 * fbm(vhad(q, v3_(0.35, 0.7, 0.7)), 3);
    double f = r * 8.0;
    double ring = f - tk_floor(f);
    double late = ring * ring * ring * smooth_step(1, 0.9, ring)
                 * (0.4 + 0.6 * hash3((int64_t)tk_floor(f), 5, 9));
    if (far_) return 0.75 * late + 0.16;
    double fibre = value_noise_v(vhad(q, v3_(0.8, 24, 24))) * 0.6
                  + value_noise_v(vhad(q, v3_(2, 80, 80))) * 0.4;
    double pore = smooth_step(0.7, 0.85,
                      value_noise_v(vhad(q, v3_(7, 130, 130))));
    return dclamp(0.75 * late + 0.55 * (fibre - 0.25)
                  + 0.3 * pore, 0, 1);
  } else if (kind == SH_BRICK) {
    return mortar(q) ? 1 : 0.15 * fbm(vmul(q, 3.0), 3);
  } else if (kind == SH_VORONOI) {
    return voronoi(q);
  } else if (kind == SH_WAVE) {
    return 0.5 + 0.5 * sin(q.x * 2.0 + 2.0 * fbm(vmul(q, 0.5), 3));
  } else if (kind == SH_STRIPES) {
    int64_t s = (int64_t)tk_floor(q.z);
    return (((s % 2) + 2) % 2 == 0) ? 0 : 1;
  }
  return 0;
}
static TK_TARGET __attribute__((always_inline)) double fract_(double x) { return x - tk_floor(x); }
static TK_TARGET __attribute__((always_inline)) double again(double x) { return fract_(x * 61.0); }
static TK_TARGET __attribute__((always_inline)) double chance(double x, double y, double z) {
  return hash3((int64_t)x, (int64_t)y, (int64_t)z);
}
/* planks(): upstream f64 verbatim; returns shifted p, tone
 * pt, gap */
static TK_TARGET __attribute__((always_inline)) v3 planks(v3 p, double w, const double *ex,
                           double fp, double *pt, double *gap) {
  (void)ex;
  int glued = w < 0;
  w = fabs(w);
  double len = w * (glued ? 1e4 : 7.0);
  double j = tk_floor(p.y / w);
  double u = p.x / len + hash3((int64_t)j, 3, 11);
  double h = hash3((int64_t)tk_floor(u), (int64_t)j, 5);
  double fy = (p.y / w - j) * w;
  double fx = (u - tk_floor(u)) * len;
  double e = tk_fmin(tk_fmin(fy, w - fy), tk_fmin(fx, len - fx));
  double h7 = h * 7.0;
  double gp = 1.0 - smooth_step(0.0008, 0.0008 + fp + 1e-4, e);
  v3 q = vadd(p, v3_(h * 40.0, (h7 - tk_floor(h7)) * 4.0, h));
  if (glued) { *pt = 0.88 + 0.24 * h; *gap = gp * 0.25; }
  else { *pt = 0.8 + 0.35 * h; *gap = gp; }
  return q;
}
static TK_TARGET __attribute__((always_inline)) double grime(v3 p, double up, double down, v3 n,
                              double k) {
  v3 g;
  double v = value_noise(vmul(p, 0.4), &g) - 0.5;
  double t = -v * 0.6;
  if (fabs(n.z) < 0.5) {
    double s = smooth_step(0.45, 0.9,
        value_noise(v3_(p.x * 3, p.y * 3, p.z * 0.15), &g));
    t += 0.55 * s * (0.25 + 1.0 / (1.0 + down * down))
         + 0.4 * smooth_step(1.5, 0, up + 2.0 * v);
  }
  return 1.0 - k * t;
}

/* upstream windows() + open() + inside() (render.ml verbatim).
 * ex slots: color2 1..3 scale 4 bump(bay) 5 center 6..8 half 9
 * lit 11 emissive 18..20 emission_strength 21. */
static TK_TARGET __attribute__((always_inline)) int win_open(v3 o, double fl, double half) {
  double up = o.y - fl;
  return fabs(o.x * 2.0 - half - 0.5) < 0.47 && up < 1.0
         && up > (fl > 0 ? 0.3 : 0.05);
}
static TK_TARGET __attribute__((always_inline)) void win_inside(v3 o, v3 e, double wide, double bay,
                                 double r, double *c_out,
                                 double *light_out) {
  int up = e.y > 0;
  double tu = ((e.x > 0 ? wide : 0) - o.x) / e.x;
  double tv = ((up ? 0.96 : 0.1) - o.y) / e.y;
  double t = tk_fmin(tk_fmin(tu, tv), 1.0 + 1.5 * r);
  double shade = 0.45 + 0.35 * r;
  if (t == tv) {
    shade = up ? 0.75 : 0.2;
    if (up && tk_fmax(fabs(fract_((o.x + e.x * t) * bay * 2.0) - 0.5) * 3.0,
                   fabs(fract_(t * 1.6) - 0.5)) < 0.36)
      shade = 5.0;
  }
  double deep = 0.25 + 0.4 * again(r);
  double k = again(tk_floor((o.x + e.x * deep) * bay * 5.0) * 0.0137 + r);
  if (t > deep && o.y + e.y * deep < 0.13 + 0.25 * k * k) {
    t = deep; shade = 0.1 + 0.4 * again(k);
  }
  *c_out = tk_fmin(shade, 1.0) * 0.4 / (1.0 + 4.0 * t * t);
  *light_out = shade * (0.4 + 0.8 * tk_fmax(o.y + e.y * t, 0));
}
static TK_TARGET __attribute__((always_inline)) void windows_mat(const double *ex, v3 p, v3 n, v3 d,
                                  double fp, v3 wall, v3 *base_out,
                                  v3 *emit_out, v3 *lean_out,
                                  double *gloss_out) {
  int side = fabs(n.x) > fabs(n.y);
  double x = side ? p.y : p.x;
  double ex_ = side ? d.y : d.x;
  double nx = side ? n.x : n.y * 2.0;
  double bay = ex[5] > 0 ? ex[5] : 1.0;
  double deep = tk_fmax(-vdot(d, n), 0.05);
  v3 o = v3_(x / bay * ex[4], (p.z + ex[9]) * ex[4], 0);
  v3 e = v3_(ex_ / bay / deep + 1e-9, d.z / deep + 1e-9, 1.0);
  double fl = tk_floor(o.y);
  double half = tk_floor(o.x * 2.0);
  int hole = win_open(o, fl, half);
  o = vadd(o, vmul(e, 0.03));
  double gl = (hole && win_open(o, fl, half)) ? 1.0 : 0;
  double f = (double)(int64_t)(ex[6] * 7.3 + ex[7] * 3.1
             + (nx > 0 ? 1.0 : (nx < 0 ? -1.0 : 0)) * 5.0);
  double lit = ex[11] > 0 ? ex[11] : 0.5;
  double all = chance(fl, f, 7.0);
  double wide = tk_floor(1.0 + 5.0 * all);
  double g = tk_floor(o.x / wide);
  double on = chance(g, fl, f);
  double r = again(on);
  double bright = (on < lit || again(all) < lit * 0.3)
                  ? 0.2 + 0.8 * r * r : 0;
  double h = chance(half, fl, f);
  double xh = (h - 0.5) * 0.016 + (o.x * 2.0 - half - 0.5) * 0.006;
  o.x = o.x - g * wide; o.y = o.y - fl;
  double c, light;
  if (fl > 0 && 1.0 - o.y < 0.68 * r + 0.45 * h - 0.54) {
    c = 0.45; light = 0.35;
  } else win_inside(o, e, wide, bay, r, &c, &light);
  double a = smooth_step(0.05, 0.7, fp);
  gl = gl * (1.0 - a);
  light = bright * (light * gl + 0.37 * a);
  c = c * gl + 0.05 * a;
  gl = gl + 0.64 * a;
  double t = 0.4 * again(f * 0.017) + 0.5 * again(r);
  v3 tint = vmul(v3_(1.0 - 0.18 * t, 0.72 + 0.2 * t,
                     0.45 + 0.55 * t), light * ex[21]);
  wall = vmul(wall, (1.0 - gl) * (hole ? 0.5 : 1.0));
  *base_out = vadd(wall, vmul(v3_(ex[1], ex[2], ex[3]), c * 5.0));
  *emit_out = vhad(v3_(ex[18], ex[19], ex[20]), tint);
  *lean_out = vmul(v3_(xh, xh, (again(h) - 0.5) * 0.016), gl);
  *gloss_out = gl;
}

/* ------------------------------------------------------- material */
typedef struct {
  v3 base; double metallic, rough, ior, clearcoat, sheen, alpha;
  double transmission, depth; v3 emit;
  double cc_a; /* clearcoat GGX alpha, upstream Mat.cc_a */
  double hd; /* head_on(ior), precomputed */
  v3 edge; /* metal edge tint, zero = Schlick (upstream Mat) */
  double asp; /* anisotropy (upstream Mat.asp, round 21):
                 1 = isotropic */
  v3 bt; /* brush rough direction before projection,
            zero = default frame (upstream Mat.bt) */
} tk_mat;
/* upstream eval_material Mat.asp/bt from (aniso, brush) and
 * the hit point around the part centre */
static TK_TARGET __attribute__((always_inline)) void asp_bt_of(const tk_scene *s, int mi,
                                      v3 pw, v3 center,
                                      double *asp, v3 *bt) {
  double aniso = 0, brush = 0;
  if (s->aniso && mi >= 0 && mi < s->nmat) {
    aniso = s->aniso[(size_t)mi * 2];
    brush = s->aniso[(size_t)mi * 2 + 1];
  }
  *asp = aniso <= 0 ? 1
         : sqrt(1 - 0.9 * dclamp(aniso, 0, 1));
  v3 r = v3_(pw.x - center.x, pw.y - center.y, 0);
  *bt = brush == 1 ? r
        : brush == 2 ? v3_(-r.y, r.x, 0) : v3_(0, 0, 0);
}
/* Metal preset edge tints (upstream lang.rt preset(), round
 * 20): blender_common.ml mat_preset sets colour/metallic/
 * roughness but does not carry the preset edge (or an explicit
 * edge= kwarg) into Render.material_extra, so until that
 * transport is wired the edge is recovered here from the exact
 * preset signature (base, metallic, roughness) of the raw
 * material. A nonzero material_extra.edge in the blob always
 * wins. Known shim limits: an explicit material that happens
 * to match a preset signature gains its edge, and a preset
 * whose colour/roughness/metallic was overridden (or scaled
 * by differ()) loses it. */
static TK_TARGET __attribute__((always_inline)) v3 preset_edge(v3 base, double metallic,
                                             double rough) {
  if (metallic != 1) return v3_(0, 0, 0);
  if (base.x == 0.91 && base.y == 0.92 && base.z == 0.92
      && (rough == 0.2 || rough == 0.05 || rough == 0.35))
    return v3_(0.97, 0.979, 0.988); /* aluminum */
  if (base.x == 0.75 && base.y == 0.76 && base.z == 0.78) {
    if (rough == 0.05) return v3_(0.571, 0.556, 0.688);
    if (rough == 0.2 || rough == 0.35)
      return v3_(0.577, 0.54, 0.579); /* steel/brushed/metal */
  }
  if (rough == 0.2 && base.x == 1.0 && base.y == 0.78
      && base.z == 0.34)
    return v3_(0.998, 0.981, 0.751); /* gold */
  if (rough == 0.2 && base.x == 0.89 && base.y == 0.72
      && base.z == 0.42)
    return v3_(0.988, 0.976, 0.843); /* brass */
  if (rough == 0.25 && base.x == 0.95 && base.y == 0.64
      && base.z == 0.54)
    return v3_(0.996, 0.957, 0.823); /* copper */
  return v3_(0, 0, 0);
}
static TK_TARGET __attribute__((always_inline)) v3 edge_of(const tk_scene *s, int mi,
                                        v3 base, double metallic,
                                        double rough) {
  if (s->edge && mi >= 0 && mi < s->nmat) {
    const double *e = s->edge + (size_t)mi * 3;
    if (tk_fmax(e[0], tk_fmax(e[1], e[2])) > 0)
      return v3_(e[0], e[1], e[2]);
  }
  return preset_edge(base, metallic, rough);
}
static TK_TARGET __attribute__((always_inline)) tk_mat mat_of(const tk_scene *s, int mi) {
  const double *m = s->mats + (size_t)mi * MAT_STRIDE;
  tk_mat r;
  r.base = v3_(m[0], m[1], m[2]);
  r.metallic = m[3]; r.rough = m[4]; r.transmission = m[5];
  r.ior = m[6]; r.clearcoat = m[7]; r.sheen = m[8];
  r.alpha = m[12]; r.depth = m[13]; r.cc_a = 0.0025;
  r.emit = v3_(m[9], m[10], m[11]);
  r.edge = edge_of(s, mi, r.base, r.metallic, r.rough);
  r.asp = 1; r.bt = v3_(0, 0, 0);
  return r;
}

static TK_TARGET __attribute__((always_inline)) v3 turn_q(v3 q) {
  return v3_(0.8 * q.y + 0.6 * q.z,
             0.36 * q.y - 0.8 * q.x - 0.48 * q.z,
             0.64 * q.z - 0.6 * q.x - 0.48 * q.y);
}
static TK_TARGET __attribute__((always_inline)) v3 unturn(v3 g) {
  return v3_(-0.8 * g.y - 0.6 * g.z,
             0.8 * g.x + 0.36 * g.y - 0.48 * g.z,
             0.6 * g.x - 0.48 * g.y + 0.64 * g.z);
}
/* render.ml finish(): solid lumps (fin=2) / cloth threads (fin=3).
 * p is pw-center; grain axes are the raw extra slots 12..17. */
static TK_TARGET __attribute__((always_inline)) void finish_mat(const double *ex, v3 p, double fp,
                                 v3 *base, double *rough, v3 *nn) {
  double fin_k = ex[36];
  v3 g;
  double v = fbm_d(vmul(turn_q(p), fin_k), 3, &g) - 0.5;
  if ((int)ex[35] == 2) {
    *base = vmul(*base, 1.0 + 0.4 * v);
    *rough = *rough + (0.2 + *rough) * tk_fmax(v, -0.1);
    *nn = vnorm(vsub(*nn, vmul(unturn(g), 0.02)));
  } else {
    double tone = 1.0 + 0.5 * v;
    double k = fin_k * 40.0;
    double near_ = dclamp(1.5 - fp * k * 6.0, 0, 1);
    v3 sv = v3_(ex[12], ex[13], ex[14]);
    v3 tv = vcross(v3_(ex[15], ex[16], ex[17]), sv);
    v3 up = vcross(sv, tv);
    if (fabs(vdot(*nn, sv)) > 0.7) sv = up;
    else if (fabs(vdot(*nn, tv)) > 0.7) tv = up;
    double x = vdot(p, sv) * k, y = vdot(p, tv) * k;
    double i = tk_floor(x), j = tk_floor(y);
    double c = x - i - 0.5, d = y - j - 0.5, id = i;
    if ((i + j) * 0.5 != tk_floor((i + j) * 0.5)) {
      double tmp = c; c = d; d = tmp; id = j + 0.5;
      v3 tv2 = sv; sv = tv; tv = tv2;
    }
    double cc = 1.0 - 4.0 * c * c, dd = 1.0 - 1.6 * d * d;
    v3 gg = vsub(vmul(unturn(g), 0.02),
                 vmul(vadd(vmul(sv, 4.0 * c * dd),
                           vmul(tv, 1.6 * d * cc)), near_));
    tone += near_ * (0.5 * cc * dd - 0.3
             + 0.3 * (hash3((int64_t)(id * 2.0), 1, 23) - 0.5));
    *base = vmul(*base, tone);
    *nn = vnorm(vsub(*nn, vsub(gg, vmul(*nn, vdot(gg, *nn)))));
  }
}
/* render.ml wear(): smudges + fine ripple */
static TK_TARGET __attribute__((always_inline)) void wear_mat(double w, v3 q, double fp,
                               v3 *base, double *rough, v3 *nn) {
  double sm = fbm(vadd(vmul(q, 25.0), v3_(3.1, 7.7, 1.3)), 4);
  v3 g;
  fbm_d(vmul(turn_q(q), 250.0), 3, &g);
  g = unturn(g);
  v3 gt = vsub(g, vmul(*nn, vdot(g, *nn)));
  *base = vmul(*base, 1.0 - 0.12 * w * sm);
  *rough = *rough + w * 0.25 * smooth_step(0.4, 0.8, sm);
  *nn = vnorm(vsub(*nn, vmul(gt, w * 0.02
                                 * dclamp(1.0 - fp * 500.0, 0, 1))));
}
/* eval_pattern_fp restricted to eligible extras (see header):
 * no photo; windows/ripple/lit, finish/wear/rough_var ported.
 * Returns adjusted material; *nn is the (possibly bumped) normal. */
static TK_TARGET __attribute__((always_inline)) tk_mat eval_pattern(const tk_scene *s, int mi, v3 pw,
                                     v3 n, v3 d, double fp, v3 *nn) {
  const double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
  int kind = (int)ex[0];
  *nn = n;
  if (kind == 0 && ex[37] <= 0 && ex[38] <= 0
      && (ex[35] <= 1 || fp * ex[36] >= 0.3)) {
    /* fast path, clamped form precomputed (render.ml fast path) */
    const double *f = s->fast_mats + (size_t)mi * 16;
    tk_mat m;
    m.base = v3_(f[0], f[1], f[2]);
    m.metallic = f[3]; m.rough = f[4]; m.ior = f[5];
    m.clearcoat = f[6]; m.sheen = f[7]; m.alpha = f[8];
    m.hd = f[9]; m.transmission = f[10]; m.depth = f[11];
    m.emit = v3_(f[12], f[13], f[14]);
    m.cc_a = 0.0025;
    m.edge = edge_of(s, mi, m.base, m.metallic, m.rough);
    asp_bt_of(s, mi, pw, v3_(ex[6], ex[7], ex[8]),
              &m.asp, &m.bt);
    return m;
  }
  tk_mat m = mat_of(s, mi);
  m.hd = ex[34];
  v3 color2 = v3_(ex[1], ex[2], ex[3]);
  double scale = ex[4], bump = ex[5];
  v3 center = v3_(ex[6], ex[7], ex[8]);
  double half_height = ex[9], snow = ex[10];
  v3 base = m.base;
  double rough = m.rough, metallic = m.metallic, coat = m.clearcoat;
  v3 emit = tk_fmax(ex[18], tk_fmax(ex[19], ex[20])) > 0
            ? v3_(ex[18] * ex[21], ex[19] * ex[21], ex[20] * ex[21])
            : m.emit;
  v3 lean = v3_(0, 0, 0);
  double far_ = 0;
  v3 p = vsub(pw, center);
  v3 ax0 = v3_(1,0,0), ax1 = v3_(0,1,0), ax2 = v3_(0,0,1);
  if (kind == SH_WOOD || kind == SH_MARBLE) {
    /* grain axes precomputed at registration (pad slots) */
    ax0 = v3_(ex[22], ex[23], ex[24]);
    ax1 = v3_(ex[25], ex[26], ex[27]);
    ax2 = v3_(ex[28], ex[29], ex[30]);
    p = v3_(vdot(p, ax0), vdot(p, ax1), vdot(p, ax2));
  }
  double pt = 1, gap = 0;
  if (kind != 0) {
  if (snow != 0 && kind == SH_WOOD)
    p = planks(p, snow, ex, fp, &pt, &gap);
  v3 q = pattern_at(p, scale, n, kind == SH_BRICK);
  double iv = 0, sv;
  v3 gn = v3_(0, 0, 0);
  if (kind == SH_GRADIENT) {
    sv = dclamp(0.5 + 0.5 * p.z / tk_fmax(half_height, 1e-9), 0, 1);
  } else if (kind == SH_NOISE || kind == SH_ALPINE) {
    sv = fbm_d(q, 5, &gn);
  } else if (kind == SH_RIPPLE) {
    if (bump > 0) {
      v3 f = vnorm(v3_(d.x, d.y + 1e-9, 0));
      v3 sd = v3_(-f.y, f.x, 0);
      v3 g;
      fbm_d(v3_(vdot(q, f), vdot(q, sd) * 0.25, q.z), 4, &g);
      sv = 0;
      gn = vmul(vadd(vmul(f, g.x), vmul(sd, g.y * 0.25)),
                fabs(n.z));
    } else sv = 0;
  } else if (kind == SH_BRICK) {
    v3 g;
    double v = fbm_d(vmul(q, 3.0), 3, &g);
    iv = 0.15 * v;
    sv = mortar(q) ? 1 : iv;
    gn = vmul(g, 0.45);
  } else {
    sv = pattern(kind, p, scale, fp * scale > 0.08);
  }
  base = vmul(vadd(m.base, vmul(vsub(color2, m.base), sv)),
              pt * (1.0 - 0.8 * gap));
  rough = rough + (0.9 - rough) * gap;
  if (kind == SH_ALPINE) {
    double line = snow != 0 ? snow : center.z + half_height * 0.35;
    double rock = smooth_step(0.8, 0.62, n.z + (sv - 0.5) * 0.3);
    double sn = smooth_step(-0.03, 0.03,
                    (pw.z - line) / tk_fmax(half_height, 1e-9)
                    + (sv - 0.5) * 0.2)
                * smooth_step(0.45, 0.65, n.z + (sv - 0.5) * 0.2);
    double grain = fbm(vmul(q, 5.0), 3);
    v3 a = vadd(vmul(m.base, 0.7 + 0.6 * sv),
                vmul(vsub(vmul(color2, 0.6 + 0.8 * grain),
                          vmul(m.base, 0.7 + 0.6 * sv)), rock));
    base = vadd(a, vmul(vsub(v3_(0.9, 0.92, 0.96), a), sn));
    rough = 0.9 - 0.45 * sn;
  }
  if (ex[11] > 0) emit = vmul(emit, sv);
  double sm = scale / (kind == SH_BRICK ? 9.0
                       : kind == SH_WINDOWS ? 0.3 : 4.0);
  if (kind == SH_BRICK) {
    /* brick_tone */
    far_ = smooth_step(0.3, 1.5, fp * scale);
    double row = tk_floor(q.z);
    double a_ = chance(tk_floor((q.x + row) * 0.5),
                       tk_floor((q.y + row) * 0.5), row);
    double b_ = again(a_);
    double kk = sv >= 1 ? 0.5 + iv * 3.0
                : (b_ > 0.95 ? 0.7 : 0.86 + 0.24 * a_);
    double s2 = tk_fmin(sv + 0.12 * b_, 1);
    double near_ = 1.0 - far_;
    v3 lerped = vadd(m.base, vmul(vsub(color2, m.base),
                                  s2 * near_ + 0.2 * far_));
    base = vmul(lerped, kk * near_ + far_);
    lean = vmul(v3_(a_ - 0.5, b_ - 0.5, a_ - b_), near_ * 0.05);
  }
  if (snow > 0 && (kind == SH_BRICK || kind == SH_WINDOWS
                   || kind == SH_NOISE)) {
    base = vmul(base, grime(vmul(pw, sm), (p.z + half_height) * sm,
                            (half_height - p.z) * sm, n, snow));
  }
  if (kind == SH_WINDOWS && fabs(n.z) < 0.5) {
    double gloss;
    windows_mat(ex, p, n, d, fp * scale, base, &base, &emit,
                &lean, &gloss);
    metallic = metallic * (1.0 - gloss);
    rough = rough + (0.03 - rough) * gloss;
    m.hd += gloss * 0.6 * lum3(color2); /* upstream f0 */
  }
  if (lean.x != 0 || lean.y != 0 || lean.z != 0)
    *nn = vnorm(vadd(n, lean));
  if (kind == SH_MARBLE || kind == SH_WOOD)
    rough = dclamp(rough + (sv - 0.5) * 0.1, 0.02, 1);
  if (bump > 0 && kind != SH_WINDOWS
      && (kind != SH_WOOD || fp * scale < 0.2)) {
    double e = 0.5 / tk_fmax(scale, 1e-3) * 0.05;
    v3 g;
    if (kind == SH_NOISE || kind == SH_ALPINE
        || kind == SH_RIPPLE) {
      g = vmul(gn, scale);
    } else if (kind == SH_BRICK) {
      double dd = e * scale;
      v3 qq;
      qq = vadd(q, v3_(dd, 0, 0));
      double gx = ((mortar(qq) ? 1 : iv + gn.x * dd) - sv) / e;
      qq = vadd(q, v3_(0, dd, 0));
      double gy = ((mortar(qq) ? 1 : iv + gn.y * dd) - sv) / e;
      qq = vadd(q, v3_(0, 0, dd));
      double gz = ((mortar(qq) ? 1 : iv + gn.z * dd) - sv) / e;
      g = v3_(gx, gy, gz);
    } else {
      g = v3_((pattern(kind, vadd(p, v3_(e,0,0)), scale, 0) - sv) / e,
              (pattern(kind, vadd(p, v3_(0,e,0)), scale, 0) - sv) / e,
              (pattern(kind, vadd(p, v3_(0,0,e)), scale, 0) - sv) / e);
    }
    g = vadd(vadd(vmul(ax0, g.x), vmul(ax1, g.y)), vmul(ax2, g.z));
    v3 gt = vsub(g, vmul(n, vdot(g, n)));
    *nn = vnorm(vsub(*nn, vmul(gt, (1.0 - far_) * bump * 0.02
                                   / tk_fmax(scale, 1e-3) * scale)));
  }
  } /* kind != 0 */
  /* finish/wear/rough_var, render.ml order, on pw-center */
  {
    v3 pc = vsub(pw, center);
    if (ex[35] > 1 && fp * ex[36] < 0.3)
      finish_mat(ex, pc, fp, &base, &rough, nn);
    if (ex[37] > 0)
      wear_mat(ex[37], pc, fp, &base, &rough, nn);
    if (ex[38] > 0)
      rough += ex[38] * 0.3 * smooth_step(0.3, 0.85,
                   fbm(vmul(turn_q(pc), 30.0), 5));
  }
  m.emit = emit;
  m.base = base;
  m.rough = dclamp(rough, 0.02, 1);
  m.metallic = dclamp(metallic, 0, 1);
  m.clearcoat = dclamp(coat, 0, 1);
  /* upstream Mat clamps (eval_material) */
  m.transmission = dclamp(m.transmission, 0, 1);
  m.sheen = dclamp(m.sheen, 0, 1);
  m.ior = tk_fmax(m.ior, 1.0001);
  asp_bt_of(s, mi, pw, center, &m.asp, &m.bt);
  return m;
}

/* render.ml rest_frame_of/turned/material_at verbatim (round 19
 * rest transport): a part bind() bent or rot() turned is
 * looked up on its rest triangle at the same barycentrics,
 * n/d turn into the rest frame, the shading normal turns
 * back. Photo/UV sheet is eligibility-excluded (ti), brush
 * bt has no field on either side. Ground hits (no tri) and
 * the emitter-sample site stay unrested, as render.ml.
 * Mat.bt turns back with the shading normal (round 21). */
typedef struct { v3 x, y, z; } tk_rframe;
static TK_TARGET __attribute__((always_inline)) tk_rframe rest_frame_of(v3 e1, v3 e2) {
  tk_rframe f;
  f.x = vnorm(e1);
  f.z = vnorm(vcross(e1, e2));
  f.y = vcross(f.z, f.x);
  return f;
}
static TK_TARGET __attribute__((always_inline)) v3 rest_turned(v3 v, tk_rframe from, tk_rframe to) {
  return vadd(vadd(vmul(to.x, vdot(v, from.x)),
                   vmul(to.y, vdot(v, from.y))),
              vmul(to.z, vdot(v, from.z)));
}
static TK_TARGET __attribute__((always_inline)) tk_mat material_at(const tk_scene *s, int mi,
                                        int prim, v3 p, v3 n, v3 d,
                                        double fp, double hu, double hv,
                                        v3 *nn) {
  if (prim < 0 || !s->rest || mi < 0 || mi >= s->nmat
      || s->rest_flags[mi] == 0)
    return eval_pattern(s, mi, p, n, d, fp, nn);
  const double *rc = s->rest + (size_t)prim * 9;
  v3 a = v3_(rc[0], rc[1], rc[2]);
  v3 b = v3_(rc[3], rc[4], rc[5]);
  v3 c = v3_(rc[6], rc[7], rc[8]);
  if (a.x == 0 && a.y == 0 && a.z == 0
      && b.x == 0 && b.y == 0 && b.z == 0
      && c.x == 0 && c.y == 0 && c.z == 0)
    return eval_pattern(s, mi, p, n, d, fp, nn);
  const double *tri = s->tri + (size_t)prim * TRI_STRIDE;
  v3 e1 = vsub(b, a), e2 = vsub(c, a);
  tk_rframe from = rest_frame_of(v3_(tri[3], tri[4], tri[5]),
                           v3_(tri[6], tri[7], tri[8]));
  tk_rframe to = rest_frame_of(e1, e2);
  v3 pw = vadd(vadd(a, vmul(e1, hu)), vmul(e2, hv));
  v3 nn2;
  tk_mat raw = eval_pattern(s, mi, pw, rest_turned(n, from, to),
                            rest_turned(d, from, to), fp, &nn2);
  *nn = rest_turned(nn2, to, from);
  raw.bt = rest_turned(raw.bt, to, from);
  return raw;
}

/* ----------------------------------------------------------- BSDF */
static TK_TARGET __attribute__((always_inline)) double head_on(double ior) {
  double i = tk_fmax(ior, 1);
  double r = (i - 1) / (i + 1);
  return tk_fmax(tk_fmin(1.186 * r * r, 0.04), r * r);
}
static TK_TARGET __attribute__((always_inline)) double ggx_d(double nh, double a) {
  double a2 = a * a;
  double d = nh * nh * (a2 - 1) + 1;
  return a2 / (TK_PI * d * d);
}
static TK_TARGET __attribute__((always_inline)) double smith_g1(double nv, double a) {
  double a2 = a * a;
  return 2 * nv / (nv + sqrt(a2 + (1 - a2) * nv * nv));
}
/* per-vertex BSDF prep: derived values eval_opaque/lobe_probs
 * share across the vertex's light samples + BSDF sample
 * (render.ml mat_derived cache). Shading math in double:
 * upstream Real is f64 (eval_opaque/lobe_probs/pdf_opaque/
 * cosine_sample/ggx_sample_vndf/sample_light all f64); the
 * previous f32 forms were a spatial-redistribution residual
 * against the oracle (round15). */
typedef struct {
  tk_mat m;
  double f0x, f0y, f0z, cap, a, nv, go;
  double basex, basey, basez, metallic, rough, clearcoat, sheen;
  double f0_lum, base_lum;
  /* anisotropic GGX frame (round 21), valid when m.asp<1:
   * brush t/b and alphas ax=min(a/asp,1), ay=a*asp */
  v3 bt_t, bt_b;
  double ax, ay;
} tk_bsdf;
/* upstream brush_frame verbatim */
static TK_TARGET __attribute__((always_inline)) void brush_frame(v3 n, v3 bt,
                                      v3 *t_out, v3 *b_out) {
  v3 c = vcross(v3_(0, 0, 1), n);
  v3 t = vadd(c, vmul(v3_(0.3, 0, 0),
                      tk_fmax(1 - vlen(c) * 5, 0)));
  v3 bp = vsub(bt, vmul(n, vdot(bt, n)));
  if (vlen(bp) > 1e-9) t = bp;
  t = vnorm(vsub(t, vmul(n, vdot(t, n))));
  *t_out = t;
  *b_out = vcross(n, t);
}
/* upstream aniso_dg G1 part for direction v */
static TK_TARGET __attribute__((always_inline)) double aniso_g1(v3 n, v3 t, v3 b,
                                     double ax, double ay, v3 v) {
  double vz = vdot(n, v);
  double vx = vdot(v, t) * ax, vy = vdot(v, b) * ay;
  return 2 * vz / (vz + sqrt(vx*vx + vy*vy + vz*vz));
}
static TK_TARGET __attribute__((always_inline)) void bsdf_prepare(tk_bsdf *bs, const tk_mat *m,
                                   v3 n, v3 wo) {
  bs->m = *m;
  double hd = m->hd;
  bs->basex = m->base.x; bs->basey = m->base.y;
  bs->basez = m->base.z;
  bs->metallic = m->metallic; bs->rough = m->rough;
  bs->clearcoat = m->clearcoat; bs->sheen = m->sheen;
  bs->f0x = hd + (bs->basex - hd) * bs->metallic;
  bs->f0y = hd + (bs->basey - hd) * bs->metallic;
  bs->f0z = hd + (bs->basez - hd) * bs->metallic;
  bs->cap = tk_fmin(50 * tk_fmax(bs->f0x, tk_fmax(bs->f0y, bs->f0z))
                 + bs->metallic, 1);
  bs->f0_lum = 0.2126*bs->f0x + 0.7152*bs->f0y + 0.0722*bs->f0z;
  bs->base_lum = 0.2126*bs->basex + 0.7152*bs->basey
               + 0.0722*bs->basez;
  bs->a = bs->rough * bs->rough;
  bs->nv = vdot(n, wo);
  if (m->asp < 1) {
    brush_frame(n, m->bt, &bs->bt_t, &bs->bt_b);
    bs->ax = tk_fmin(bs->a / m->asp, 1);
    bs->ay = bs->a * m->asp;
    bs->go = bs->nv > 0
             ? aniso_g1(n, bs->bt_t, bs->bt_b,
                        bs->ax, bs->ay, wo) : 0;
  } else {
    bs->go = bs->nv > 0 ? smith_g1(bs->nv, bs->a) : 0;
  }
}
/* Conductor Fresnel from reflectivity r and edge tint g
 * (Gulbrandsen 2014), upstream fresnel_metal verbatim. */
static TK_TARGET __attribute__((always_inline)) double fresnel_metal(double c, double r,
                                                   double g) {
  r = dclamp(r, 0, 0.99);
  double sr = sqrt(r);
  double n = g * (1.0 - r) / (1.0 + r)
             + (1.0 - g) * (1.0 + sr) / (1.0 - sr);
  double k2 = tk_fmax(((n + 1.0) * (n + 1.0) * r
                        - (n - 1.0) * (n - 1.0)) / (1.0 - r), 0);
  double c2 = c * c;
  double s2 = 1.0 - c2;
  double t0 = n * n - k2 - s2;
  double ab = sqrt(t0 * t0 + 4.0 * n * n * k2);
  double a = sqrt(tk_fmax(0.5 * (ab + t0), 0));
  double t1 = ab + c2;
  double t2 = 2.0 * a * c;
  double rs = (t1 - t2) / (t1 + t2);
  double t3 = c2 * ab + s2 * s2;
  double t4 = t2 * s2;
  return 0.5 * rs * (1.0 + (t3 - t4) / (t3 + t4));
}
/* eval_opaque: f = BSDF*cos, h, spec_pdf (upstream verbatim) */
static TK_TARGET __attribute__((always_inline)) void eval_opaque(const tk_bsdf *bs, v3 n, v3 wo, v3 wi,
                                  v3 *f_out, v3 *h_out,
                                  double *spec_pdf, double *nl_out) {
  double nl = vdot(n, wi), nv = bs->nv;
  *nl_out = nl;
  if (nl <= 0 || nv <= 0) {
    *f_out = v3_(0,0,0); *h_out = n; *spec_pdf = 0;
    return;
  }
  v3 h = vnorm(vadd(wo, wi));
  *h_out = h;
  double nh = tk_fmax(vdot(n, h), 0);
  double vh = tk_fmax(vdot(wo, h), 0);
  double f0x = bs->f0x, f0y = bs->f0y, f0z = bs->f0z;
  double cap = bs->cap, a = bs->a;
  double sk = pow5(1 - dclamp(vh, 0, 1));
  double fx = f0x + (cap - f0x) * sk;
  double fy = f0y + (cap - f0y) * sk;
  double fz = f0z + (cap - f0z) * sk;
  if (bs->metallic > 0
      && max_comp(bs->m.edge) > 0) {
    /* upstream: schlick(splat(f0), vh, metallic) lerped by
     * metallic toward fresnel_metal(vh, base, edge) */
    double hd = bs->m.hd;
    double cap0 = tk_fmin(50 * hd + bs->metallic, 1);
    double gx = hd + (cap0 - hd) * sk;
    double me = bs->metallic;
    fx = gx + (fresnel_metal(vh, bs->basex, bs->m.edge.x)
               - gx) * me;
    fy = gx + (fresnel_metal(vh, bs->basey, bs->m.edge.y)
               - gx) * me;
    fz = gx + (fresnel_metal(vh, bs->basez, bs->m.edge.z)
               - gx) * me;
  }
  double d, gi, go = bs->go;
  if (bs->m.asp < 1) {
    /* upstream aniso_dg: D(h) with alphas ax/ay */
    double hx = vdot(h, bs->bt_t) / bs->ax;
    double hy = vdot(h, bs->bt_b) / bs->ay;
    double hz = vdot(n, h);
    double k = hx*hx + hy*hy + hz*hz;
    d = 1.0 / (TK_PI * bs->ax * bs->ay * k * k + 1e-30);
    gi = aniso_g1(n, bs->bt_t, bs->bt_b, bs->ax, bs->ay, wi);
  } else {
    d = ggx_d(nh, a);
    gi = smith_g1(nl, a);
  }
  double sk2 = d * (gi * go) / (4 * nv * nl + 1e-12);
  double spx = fx * sk2, spy = fy * sk2, spz = fz * sk2;
  if (bs->metallic > 0) {
    double r = bs->rough;
#define QQ(c0,c1,c2) ((c0) + nv * ((c1) + nv * (c2)))
    double e = dclamp(1 - r * r * (QQ(2.297,-5.805,2.597)
                      + r * (QQ(-4.639,16.53,-8.45)
                      + r * QQ(2.77,-10.374,5.775))), 0.25, 1);
#undef QQ
    double ke = 1.0 / e - 1;
    spx *= (1 + f0x * ke); spy *= (1 + f0y * ke); spz *= (1 + f0z * ke);
  }
  double km = 1 - bs->metallic, ipi = 1.0 / TK_PI;
  double dfx = bs->basex * ((1 - fx) * km) * ipi;
  double dfy = bs->basey * ((1 - fy) * km) * ipi;
  double dfz = bs->basez * ((1 - fz) * km) * ipi;
  if (bs->sheen > 0) {
    double sh = (1 - nh * nh) / (TK_PI * (nl + nv - nl * nv));
    double ks = sh * bs->sheen * 0.45;
    dfx += (bs->basex + (1 - bs->basex) * 0.1) * ks;
    dfy += (bs->basey + (1 - bs->basey) * 0.1) * ks;
    dfz += (bs->basez + (1 - bs->basez) * 0.1) * ks;
  }
  double ox = (dfx + spx) * nl, oy = (dfy + spy) * nl;
  double oz = (dfz + spz) * nl;
  if (bs->clearcoat > 0) {
    double ac = bs->m.cc_a;
    double fc = 0.04 + 0.96 * pow5(1 - vh);
    double dc = ggx_d(nh, ac);
    double gc = smith_g1(nl, ac) * smith_g1(nv, ac);
    double kk = 1 - fc * bs->clearcoat;
    double cc = bs->clearcoat * fc * dc * gc
                / (4 * nv * nl + 1e-12) * nl;
    ox = ox * kk + cc; oy = oy * kk + cc; oz = oz * kk + cc;
  }
  *f_out = v3_(ox, oy, oz);
  *spec_pdf = d * go / (4 * tk_fmax(nv, 1e-6));
}
static TK_TARGET __attribute__((always_inline)) void lobe_probs(const tk_bsdf *bs,
                                 double *pd, double *ps, double *pc) {
  double nv = bs->nv;
  double f0 = bs->f0_lum;
  double fw = pow5(1 - dclamp(nv, 0, 1));
  double ws = f0 + (1 - f0) * fw;
  double wd = (1 - bs->metallic) * bs->base_lum;
  double wc = bs->clearcoat * (0.04 + 0.96 * fw);
  double inv_sum = 1.0 / (ws + wd + wc + 1e-6);
  double p_s = dclamp(ws * inv_sum, 0.1, 0.95);
  double p_c = bs->clearcoat > 0
               ? dclamp(wc * inv_sum, 0.05, 0.5) : 0;
  *pd = tk_fmax(1 - p_s - p_c, 0); *ps = p_s; *pc = p_c;
}
static TK_TARGET __attribute__((always_inline)) double ggx_pdf(v3 n, v3 wo, v3 h, double a) {
  double nv = tk_fmax(vdot(n, wo), 1e-6);
  return ggx_d(tk_fmax(vdot(n, h), 0), a) * smith_g1(nv, a) / (4 * nv);
}
static TK_TARGET __attribute__((always_inline)) double pdf_opaque(double nl, v3 n, v3 wo, double pd,
                                   double ps, double pc, v3 h,
                                   double spec_pdf, double cc_a) {
  if (nl <= 0) return 0;
  double p = pd * nl / TK_PI + ps * spec_pdf;
  if (pc > 0) p += pc * ggx_pdf(n, wo, h, cc_a);
  return p;
}
/* onb (Duff et al.), upstream f64 */
static TK_TARGET __attribute__((always_inline)) void onb_lanes(v3 n, v3 *t, v3 *b) {
  double sign = n.z >= 0 ? 1 : -1;
  double a = -1.0 / (sign + n.z);
  double bb = n.x * n.y * a;
  *t = v3_(1 + sign * n.x * n.x * a, sign * bb, -sign * n.x);
  *b = v3_(bb, sign + n.y * n.y * a, -n.y);
}
static TK_TARGET __attribute__((always_inline)) v3 cosine_sample(v3 n, double r1, double r2) {
  double phi = 2 * TK_PI * r1;
  double r = sqrt(r2);
  v3 t, b;
  onb_lanes(n, &t, &b);
  double sn, cs;
  sincos(phi, &sn, &cs);
  return vnorm(v3_(t.x * (r * cs) + b.x * (r * sn)
                     + n.x * sqrt(1 - r2),
                   t.y * (r * cs) + b.y * (r * sn)
                     + n.y * sqrt(1 - r2),
                   t.z * (r * cs) + b.z * (r * sn)
                     + n.z * sqrt(1 - r2)));
}
static TK_TARGET __attribute__((always_inline)) v3 ggx_sample_vndf_tb(v3 n, v3 t, v3 b,
                                       v3 wo, double a, double ay,
                                       double u1, double u2) {
  v3 vh = vnorm(v3_(a * vdot(wo, t), ay * vdot(wo, b),
                    tk_fmax(vdot(wo, n), 1e-6)));
  double l2 = vh.x * vh.x + vh.y * vh.y;
  v3 t1 = l2 > 0 ? v3_(-vh.y, vh.x, 0) : v3_(1, 0, 0);
  if (l2 > 0) t1 = vmul(t1, 1.0 / sqrt(l2));
  v3 t2 = vcross(vh, t1);
  double r = sqrt(u1);
  double phi = 2 * TK_PI * u2;
  double sn, cs;
  sincos(phi, &sn, &cs);
  double p1 = r * cs;
  double ss = 0.5 * (1 + vh.z);
  double p2 = (1 - ss) * sqrt(tk_fmax(1 - p1*p1, 0)) + ss * r * sn;
  v3 nh = vadd(vadd(vmul(t1, p1), vmul(t2, p2)),
               vmul(vh, sqrt(tk_fmax(1 - p1*p1 - p2*p2, 0))));
  v3 ne = vnorm(v3_(a * nh.x, ay * nh.y, tk_fmax(nh.z, 0)));
  return vnorm(v3_(t.x*ne.x + b.x*ne.y + n.x*ne.z,
                   t.y*ne.x + b.y*ne.y + n.y*ne.z,
                   t.z*ne.x + b.z*ne.y + n.z*ne.z));
}

static TK_TARGET __attribute__((always_inline)) v3 ggx_sample_vndf(v3 n, v3 wo, double a, double ay,
                                    double u1, double u2) {
  v3 t, b;
  onb_lanes(n, &t, &b);
  return ggx_sample_vndf_tb(n, t, b, wo, a, ay, u1, u2);
}

/* ---------------------------------------------------------- lights */
/* kind: 0 Sun 1 Area 2 Point 3 Spot (render.ml light_kind order is
 * Sun|Area|Point|Spot; the OCaml side encodes in that order) */
typedef struct { v3 wi; double dist; v3 radiance; double pdf;
                 double inv_pdf; } tk_ls;
/* upstream glare; soft packed in L[16] as camera + 2*soft */
static TK_TARGET __attribute__((always_inline)) double glare(const double *L, double u, double v) {
  int soft = (int)(L[16] * 0.5);
  if (soft == 0) return 1;
  double fu = 1 - u*u*u*u, fv = 1 - v*v*v*v;
  double k = fu * fv * 1.5625;
  if (soft == 1) return k;
  return tk_fmin(fabs(u), fabs(v)) < 0.05 ? 0.05 * k : 1.13 * k;
}
static TK_TARGET __attribute__((always_inline)) int sample_light(const double *L, v3 p, tk_rng *rng,
                                  tk_ls *out) {
  int kind = (int)L[0];
  v3 pos = v3_(L[1], L[2], L[3]), dir = v3_(L[4], L[5], L[6]);
  v3 color = v3_(L[7], L[8], L[9]);
  double power = L[10], radius = L[11], size = L[12], size2 = L[13];
  v3 t = v3_(L[17], L[18], L[19]), b = v3_(L[20], L[21], L[22]);
  double cos_out = L[23], cos_in = L[24], cos_max = L[25];
  v3 le = v3_(L[26], L[27], L[28]);
  if (kind == 0) { /* Sun */
    double z = 1 - rng_f(rng) * (1 - cos_max);
    double st = sqrt(tk_fmax(1 - z*z, 0));
    double phi = 2 * TK_PI * rng_f(rng);
    double sn, cs;
    sincos(phi, &sn, &cs);
    double a = st * cs, bb = st * sn;
    v3 wi = vnorm(v3_(t.x*a + b.x*bb - dir.x*z,
                      t.y*a + b.y*bb - dir.y*z,
                      t.z*a + b.z*bb - dir.z*z));
    double omega = 2 * TK_PI * (1 - cos_max);
    out->wi = wi; out->dist = 1e30;
    out->radiance = vmul(color, power);
    out->pdf = omega > 1e-9 ? 1.0 / omega : 0;
    out->inv_pdf = omega;
    return 1;
  } else if (kind == 1) { /* Area */
    double u = rng_f(rng) - 0.5, v = rng_f(rng) - 0.5;
    v3 qpos = vadd(pos, vadd(vmul(t, u * size),
                             vmul(b, v * size2)));
    v3 dv = vsub(qpos, p);
    double dist2 = vlen2(dv);
    double dist = sqrt(dist2);
    if (dist < 1e-9) return 0;
    v3 wi = vmul(dv, 1.0 / dist);
    double cos_l = -vdot(wi, dir);
    if (cos_l <= 1e-6) return 0;
    /* upstream: pdf = dist2/(cos_l*area), radiance =
     * le*glare/pdf; inv_pdf is 1/pdf WITHOUT glare (the MIS
     * power heuristic uses the bare light pdf) */
    double inv_pdf = cos_l * L[31] / dist2;
    out->wi = wi;
    out->dist = dist * (1 - 1e-6) - 1e-6;
    out->radiance = vmul(le, glare(L, u * 2, v * 2) * inv_pdf);
    out->pdf = 1; /* >0 marker; inv_pdf carries 1/pdf */
    out->inv_pdf = inv_pdf;
    return 1;
  } else { /* Point | Spot */
    v3 c;
    if (radius <= 0) {
      c = pos;
    } else {
      double u = rng_f(rng) * 2 - 1;
      double phi = 2 * TK_PI * rng_f(rng);
      double st = sqrt(tk_fmax(1 - u*u, 0));
      double sn, cs;
      sincos(phi, &sn, &cs);
      c = v3_(pos.x + st * cs * radius,
              pos.y + st * sn * radius,
              pos.z + u * radius);
    }
    v3 dv = vsub(c, p);
    double dist2 = tk_fmax(vlen2(dv), 1e-8);
    double dist = sqrt(dist2);
    v3 wi = vmul(dv, 1.0 / dist);
    double i0 = power / (4 * TK_PI * dist2);
    double inten = i0;
    if (kind == 3) {
      double ca = -wi.x*dir.x + -wi.y*dir.y + -wi.z*dir.z;
      if (ca <= cos_out) return 0;
      double s = dclamp((ca - cos_out) / tk_fmax(cos_in - cos_out, 1e-6),
                        0, 1);
      inten = i0 * smooth_t(s);
    }
    out->wi = wi; out->dist = dist - 1e-4;
    out->radiance = vmul(color, inten);
    out->pdf = 0; out->inv_pdf = 0;
    return 1;
  }
}

/* upstream share()/picks(): light subset selection (render.ml
 * light_share/light_picks verbatim) */
static TK_TARGET __attribute__((always_inline)) double light_share(const double *L,
                                    const tk_mat *m,
                                    const tk_bsdf *bs, int lam,
                                    v3 p, v3 n, v3 wo) {
  /* render.ml light_share verbatim */
  int kind = (int)L[0];
  v3 pos = v3_(L[1], L[2], L[3]), dir = v3_(L[4], L[5], L[6]);
  v3 color = v3_(L[7], L[8], L[9]);
  double power = L[10], radius = L[11], size = L[12], size2 = L[13];
  double cos_out = L[23], cos_in = L[24], cos_max = L[25];
  v3 le = v3_(L[26], L[27], L[28]);
  int round_ = lam > 1;
  v3 d = kind == 0 ? vmul(dir, -1) : vsub(pos, p);
  double guess;
  if (kind == 0) {
    guess = (color.x + color.y + color.z) * power
      * (round_ ? 1
         : dclamp(sqrt(2 * (1 - cos_max)) + vdot(n, d), 0, 1));
  } else {
    double reach = radius;
    double pw = power * (color.x + color.y + color.z)
                / (4 * TK_PI);
    int dead = 0;
    if (kind == 1) {
      double cos_ = -vdot(d, dir);
      if (cos_ <= 0) dead = 1;
      else {
        reach = 0.5 * sqrt(size * size + size2 * size2);
        pw = (le.x + le.y + le.z) * size * size2
             * (cos_ + 0.1 * reach)
             / sqrt(vlen2(d) + reach * reach);
      }
    }
    if (dead) guess = 0;
    else {
      double dist2 = tk_fmax(vlen2(d), 1e-8) + reach * reach;
      double dist = sqrt(dist2);
      if (kind == 3)
        pw *= 0.02 + dclamp((-vdot(d, dir) / dist - cos_out)
                            / tk_fmax(cos_in - cos_out, 1e-6), 0, 1);
      guess = pw / dist2
        * (round_ ? 1 : dclamp((vdot(n, d) + reach) / dist, 0, 1));
    }
  }
  if (lam > 0 || m->rough > 0.4 || guess <= 0 || !bs)
    return guess;
  v3 wi = vnorm(d);
  v3 f, h; double sp;
  { double nl_; eval_opaque(bs, n, wo, wi, &f, &h, &sp, &nl_); }
  double fmax_ = tk_fmax(f.x, tk_fmax(f.y, f.z));
  return guess * (1 + 3 * fmax_ / tk_fmax(vdot(n, wi), 0.05));
}
typedef struct {
  int all, picks, i, from, few, subset;
  double mark, sum, past;
  const double *shares;
} tk_picks;
static TK_TARGET __attribute__((always_inline)) void light_picks_init(const tk_scene *s,
                                       const tk_mat *m,
                                       const tk_bsdf *bs, int lam,
                                       int bounce, v3 p, v3 n,
                                       v3 wo, tk_rng *rng,
                                       double *shares,
                                       tk_picks *st) {
  int all = s->nlight;
  st->all = all; st->i = 0; st->from = 0; st->past = 0;
  st->few = lam > 1 && bounce > 0 && all <= 4;
  st->picks = all <= 4 ? all
              : bounce == 0 ? (all < 6 ? all : 6) : 1;
  st->subset = st->picks < all;
  st->shares = shares;
  st->sum = 0;
  if (st->subset)
    for (int i = 0; i < all; i++) {
      shares[i] = light_share(s->lights + (size_t)i * LIGHT_STRIDE,
                              m, bs, lam, p, n, wo);
      st->sum += shares[i];
    }
  st->mark = (st->few || st->subset) ? rng_f(rng) : 0;
}
/* render.ml light_picks verbatim: from does not advance past a
 * picked light, so a dominant light can be picked repeatedly */
static TK_TARGET __attribute__((always_inline)) int light_picks_next(tk_picks *st,
                                      double *many_out) {
  while (st->i < st->picks) {
    int i = st->i++;
    if (st->few) {
      if (i != (int)(st->mark * st->all)) continue;
      *many_out = (double)st->all;
      return i;
    }
    if (!st->subset) { *many_out = 1; return i; }
    double want = (i + st->mark) / st->picks * st->sum;
    while (st->from < st->all
           && st->past + st->shares[st->from] <= want) {
      st->past += st->shares[st->from];
      st->from++;
    }
    if (st->from >= st->all) continue;
    *many_out = st->sum / (st->shares[st->from] * st->picks);
    return st->from;
  }
  return -1;
}
static TK_TARGET __attribute__((always_inline)) int hit_light(const double *L, v3 o, v3 d, double tmax,
                               double seg_t,
                               double *t_out, double *pdf_out,
                               double *glare_out) {
  int kind = (int)L[0];
  v3 pos = v3_(L[1], L[2], L[3]), dir = v3_(L[4], L[5], L[6]);
  double size = L[12], size2 = L[13];
  v3 t = v3_(L[17], L[18], L[19]), b = v3_(L[20], L[21], L[22]);
  double cos_max = L[25];
  if (kind == 1) {
    double dn = vdot(d, dir);
    if (dn >= -1e-9) return 0;
    double num = vdot(vsub(pos, o), dir);
    /* tt=num/dn in (1e-6,tmax) with dn<0, tested without div */
    if (num >= 1e-6 * dn || num <= tmax * dn) return 0;
    double tt = num / dn;
    v3 q = vsub(vadd(o, vmul(d, tt)), pos);
    double u = vdot(q, t) * L[29];
    double v = vdot(q, b) * L[30];
    if (fabs(u) > 1 || fabs(v) > 1) return 0;
    *t_out = tt;
    { double dt = tt + seg_t; /* upstream hit_light dt */
      *pdf_out = dt * dt / (-dn * size * size2); }
    *glare_out = glare(L, u, v);
    return 1;
  } else if (kind == 0 && cos_max < 1 && tmax >= 1e29) {
    if (vdot(d, vmul(dir, -1)) > cos_max) {
      *t_out = 1e30;
      *pdf_out = 1.0 / (2 * TK_PI * (1 - cos_max));
      *glare_out = 1;
      return 1;
    }
    return 0;
  }
  return 0;
}

/* ------------------------------------------------------------- sky */
static TK_TARGET __attribute__((always_inline)) v3 sky_tr(const double *w, double z, double k) {
  /* upstream: vexp(((ray + splat(0.023*physical)) * k
   *                + (0.03,0.035,0.002)) * -am) */
  z = tk_fmax(z, 0) * 800;
  double am = sqrt(z*z + 1601) - z;
  double g = 0.023 * w[14];
  v3 e = v3_(((0.046 + g) * k + 0.03) * -am,
             ((0.108 + g) * k + 0.035) * -am,
             ((0.265 + g) * k + 0.002) * -am);
  return v3_(exp(e.x), exp(e.y), exp(e.z));
}
static TK_TARGET __attribute__((always_inline)) v3 sky(const double *w, v3 d) {
  double z = d.z;
  v3 glow = v3_(w[10], w[11], w[12]);
  /* exp skipped only when glow is exactly zero (product is 0) */
  double glow_k = (glow.x == 0 && glow.y == 0 && glow.z == 0)
                  ? 0 : exp(-tk_fmax(z, 0) / tk_fmax(w[13], 1e-3));
  v3 glowv = vmul(glow, glow_k);
  double physical = w[14];
  if (physical > 0) {
    v3 s = v3_(w[15], w[16], w[17]);
    double cg = vdot(d, s);
    double mie = 0.021 * physical;
    double hg = 1.5776 - 1.52 * cg;
    double pm = mie * 0.0337 / (hg * sqrt(hg));
    v3 ray = v3_(0.046, 0.108, 0.265);
    v3 sc = vadd(vmul(ray, 0.0597 * (1 + cg*cg)),
                 v3_(pm, pm, pm));
    v3 bt = vadd(ray, v3_(mie * 1.1, mie * 1.1, mie * 1.1));
    v3 tv = sky_tr(w, z, 1);
    double k = 1 - dclamp(z, 0, 1);
    v3 ts = vadd(sky_tr(w, s.z, k*k*k*k),
                 vmul(sky_tr(w, s.z, 0.15), 0.2));
    v3 ratio = v3_(sc.x / bt.x, sc.y / bt.y, sc.z / bt.z);
    v3 c = vmul(vhad(vhad(ratio, vsub(v3_(1,1,1), tv)), ts),
                4 * w[18] * w[9] * smooth_step(-0.12, 0, s.z));
    v3 bottom = v3_(w[6], w[7], w[8]);
    v3 lerped = vadd(c, vmul(vsub(vmul(bottom, lum3(c)), c),
                             sqrt(tk_fmax(-z, 0))));
    return vadd(lerped, glowv);
  } else {
    /* upstream f64: horizon.lerp(top, z^0.6) / .lerp(bottom,
     * (-z)^0.4), times strength, plus glow */
    v3 hor = v3_(w[3], w[4], w[5]);
    v3 c;
    if (z >= 0) {
      double t = pow(z, 0.6);
      c = vadd(hor, vmul(vsub(v3_(w[0], w[1], w[2]), hor), t));
    } else {
      double t = pow(-z, 0.4);
      c = vadd(hor, vmul(vsub(v3_(w[6], w[7], w[8]), hor), t));
    }
    c = vadd(vmul(c, w[9]), glowv);
    /* photo-studio room (w[27..29]), upstream sky tail */
    v3 room = v3_(w[27], w[28], w[29]);
    if (room.x == 0 && room.y == 0 && room.z == 0) return c;
    double tt = 0.5 + 0.5 * vdot(d, room);
    double v = value_noise_v(vadd(vhad(d, v3_(2.5, 2.5, 5.0)),
                                  v3_(7.3, 7.3, 7.3)));
    double k = tt * tt * tt;
    v3 tint = v3_(0.12 + (2.2 - 0.12) * k,
                  0.09 + (2.15 - 0.09) * k,
                  0.07 + (2.1 - 0.07) * k);
    return vmul(vhad(c, tint), 0.2 + 1.6 * v * v);
  }
}

/* ------------------------------------------------------------- BVH */
/* Upstream Bvh::traverse/leaf/meet shape (render.rt): f32x8
 * child-box slab lanes, nearest child descended in hand and the
 * others deferred sorted by near distance, f64x4 Moller-Trumbore
 * quads. Closest hit carries the coplanar tie rule verbatim:
 * far = t*(1-1e-9) front / t*(1+1e-9) back, cell = bits(far)>>19,
 * a later part (higher material index, then lower original tri
 * number) wins an equal cell, and the search bound widens to
 * min(tmax, far*(1+2e-9)) so the other surface of a coplanar
 * pair is still tested. Shadow is the same walk with the
 * upstream any-hit/see-through lane rule (opaque returns at
 * once, else transmittance multiplies pass_through() and blocks
 * under 1e-3) -- no f32 octet approximation. */
static TK_TARGET __attribute__((always_inline)) v3 bright3(v3 e);
static TK_TARGET __attribute__((always_inline)) double fresnel_dielectric(double, double);
#if TK_X86
typedef struct {
  __m256 v_o[3], v_f[3], v_i[3];
  int near_row[3];
  int32_t code[512], cnt[512];
  float tn[512];
  int sp;
} tk_walk;
/* upstream Ray::new: inverse and outward origin push in f64,
 * then cast to f32 lanes */
static TK_TARGET __attribute__((always_inline)) void tk_walk_init(tk_walk *wk, v3 o, v3 d) {
  double ov[3] = {o.x, o.y, o.z}, dv[3] = {d.x, d.y, d.z};
  for (int a = 0; a < 3; a++) {
    double inv = 1.0 / dv[a];
    double off = (fabs(ov[a]) * 1.5e-7 + 1e-40)
                 * (inv < 0 ? -1.0 : 1.0);
    wk->v_o[a] = _mm256_set1_ps((float)(ov[a] + off));
    wk->v_f[a] = _mm256_set1_ps((float)(ov[a] - off));
    wk->v_i[a] = _mm256_set1_ps((float)inv);
    wk->near_row[a] = inv < 0 ? 3 : 0;
  }
  wk->sp = 1;
  wk->code[0] = 1; wk->cnt[0] = 0; wk->tn[0] = -1.0f;
}
/* upstream leaf(): the next leaf the ray meets, nearer ones
 * first, 0 when there are no more. bound is ray.best (tmax for
 * shadow, the widened tie bound for closest). The slab max/min
 * operand order makes a NaN lane (0*inf on a box plane) leave
 * the other operand, as upstream's gt/lt selects do. */
static TK_TARGET __attribute__((always_inline)) int tk_walk_leaf(tk_walk *wk,
                                  const tk_wide *wides,
                                  double bound,
                                  int32_t *leaf_code,
                                  int32_t *leaf_cnt) {
  float most = (float)(bound * 1.000001);
  __m256 vbest = _mm256_set1_ps((float)bound);
  while (wk->sp > 0) {
    wk->sp--;
    int32_t c = wk->code[wk->sp], cc = wk->cnt[wk->sp];
    int on = wk->tn[wk->sp] <= most;
    while (on) {
      if (c < 0) { *leaf_code = c; *leaf_cnt = cc; return 1; }
      if (c == 0) break;
      const tk_wide *w = &wides[c - 1];
      __m256 t0 = _mm256_setzero_ps();
      __m256 t1 = vbest;
      for (int a = 0; a < 3; a++) {
        int nr = a + wk->near_row[a], fr = a + (3 - wk->near_row[a]);
        __m256 ta = _mm256_mul_ps(
            _mm256_sub_ps(_mm256_load_ps(w->b[nr]), wk->v_o[a]),
            wk->v_i[a]);
        __m256 tb = _mm256_mul_ps(
            _mm256_sub_ps(_mm256_load_ps(w->b[fr]), wk->v_f[a]),
            wk->v_i[a]);
        t0 = _mm256_max_ps(ta, t0);
        t1 = _mm256_min_ps(tb, t1);
      }
      __m256 hit = _mm256_cmp_ps(t0, _mm256_mul_ps(
          t1, _mm256_set1_ps(1.000001f)), _CMP_LE_OQ);
      int mask = _mm256_movemask_ps(hit) & w->valid;
      if (!mask) break;
      if ((mask & (mask - 1)) == 0) {
        int k = __builtin_ctz((unsigned)mask);
        c = w->kid[k]; cc = w->cnt[k];
        continue; /* in-hand child: tn only sorts deferred */
      }
      float tn_lane[8];
      _mm256_storeu_ps(tn_lane, t0);
      int k = __builtin_ctz((unsigned)mask);
      mask &= mask - 1;
      c = w->kid[k]; cc = w->cnt[k];
      float t = tn_lane[k];
      if (mask) {
        int base = wk->sp;
        while (mask) {
          k = __builtin_ctz((unsigned)mask);
          mask &= mask - 1;
          int32_t fc = w->kid[k], fcc = w->cnt[k];
          float ft = tn_lane[k];
          if (ft < t) {
            int32_t tc = c, tcc = cc; float tt = t;
            c = fc; cc = fcc; t = ft;
            fc = tc; fcc = tcc; ft = tt;
          }
          int at = wk->sp;
          while (at > base && wk->tn[at - 1] < ft) {
            wk->code[at] = wk->code[at - 1];
            wk->cnt[at] = wk->cnt[at - 1];
            wk->tn[at] = wk->tn[at - 1];
            at--;
          }
          if (at < 509 && wk->sp < 508) {
            wk->code[at] = fc; wk->cnt[at] = fcc; wk->tn[at] = ft;
            wk->sp++;
          }
        }
      }
    }
  }
  return 0;
}
/* upstream meet(): f64x4 Moller-Trumbore, |det| > 1e-14,
 * u,v >= 0, u+v <= 1, 1e-7 < t < tbest. Lane mask returned;
 * t/u/v lanes stored when the mask is nonzero. */
static TK_TARGET __attribute__((always_inline)) int tk_meet(const tk_quad *q,
                             __m256d v_dx, __m256d v_dy,
                             __m256d v_dz, __m256d v_ox,
                             __m256d v_oy, __m256d v_oz,
                             double tbest, double t_lane[4],
                             double u_lane[4], double v_lane[4]) {
  __m256d e2x = _mm256_load_pd(q->p[6]);
  __m256d e2y = _mm256_load_pd(q->p[7]);
  __m256d e2z = _mm256_load_pd(q->p[8]);
  __m256d px = _mm256_sub_pd(_mm256_mul_pd(v_dy, e2z),
                             _mm256_mul_pd(v_dz, e2y));
  __m256d py = _mm256_sub_pd(_mm256_mul_pd(v_dz, e2x),
                             _mm256_mul_pd(v_dx, e2z));
  __m256d pz = _mm256_sub_pd(_mm256_mul_pd(v_dx, e2y),
                             _mm256_mul_pd(v_dy, e2x));
  __m256d det = _mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(_mm256_load_pd(q->p[3]), px),
                    _mm256_mul_pd(_mm256_load_pd(q->p[4]), py)),
      _mm256_mul_pd(_mm256_load_pd(q->p[5]), pz));
  __m256d adet = _mm256_and_pd(det, _mm256_castsi256_pd(
      _mm256_set1_epi64x(0x7fffffffffffffffLL)));
  __m256d ok = _mm256_cmp_pd(adet, _mm256_set1_pd(1e-14),
                             _CMP_GT_OQ);
  if (_mm256_movemask_pd(ok) == 0) return 0;
  __m256d inv = _mm256_div_pd(_mm256_set1_pd(1), det);
  __m256d tvx = _mm256_sub_pd(v_ox, _mm256_load_pd(q->p[0]));
  __m256d tvy = _mm256_sub_pd(v_oy, _mm256_load_pd(q->p[1]));
  __m256d tvz = _mm256_sub_pd(v_oz, _mm256_load_pd(q->p[2]));
  __m256d u = _mm256_mul_pd(_mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(tvx, px),
                    _mm256_mul_pd(tvy, py)),
      _mm256_mul_pd(tvz, pz)), inv);
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(u, _mm256_setzero_pd(),
                                       _CMP_GE_OQ));
  if (_mm256_movemask_pd(ok) == 0) return 0;
  __m256d e1x = _mm256_load_pd(q->p[3]);
  __m256d e1y = _mm256_load_pd(q->p[4]);
  __m256d e1z = _mm256_load_pd(q->p[5]);
  __m256d qx = _mm256_sub_pd(_mm256_mul_pd(tvy, e1z),
                             _mm256_mul_pd(tvz, e1y));
  __m256d qy = _mm256_sub_pd(_mm256_mul_pd(tvz, e1x),
                             _mm256_mul_pd(tvx, e1z));
  __m256d qz = _mm256_sub_pd(_mm256_mul_pd(tvx, e1y),
                             _mm256_mul_pd(tvy, e1x));
  __m256d v = _mm256_mul_pd(_mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(v_dx, qx),
                    _mm256_mul_pd(v_dy, qy)),
      _mm256_mul_pd(v_dz, qz)), inv);
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(v, _mm256_setzero_pd(),
                                       _CMP_GE_OQ));
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(
      _mm256_add_pd(u, v), _mm256_set1_pd(1), _CMP_LE_OQ));
  if (_mm256_movemask_pd(ok) == 0) return 0;
  __m256d tt = _mm256_mul_pd(_mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(e2x, qx),
                    _mm256_mul_pd(e2y, qy)),
      _mm256_mul_pd(e2z, qz)), inv);
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(tt, _mm256_set1_pd(1e-7),
                                       _CMP_GT_OQ));
  ok = _mm256_and_pd(ok, _mm256_cmp_pd(tt, _mm256_set1_pd(tbest),
                                       _CMP_LT_OQ));
  int mask = _mm256_movemask_pd(ok);
  if (mask) {
    _mm256_storeu_pd(t_lane, tt);
    _mm256_storeu_pd(u_lane, u);
    _mm256_storeu_pd(v_lane, v);
  }
  return mask;
}
typedef struct {
  double tbest, bt, bu, bv;
  int prim;
  uint64_t cell;
  int32_t was;
} tk_closest;
/* one quad's lanes into the closest-hit state (upstream
 * traverse None arm, above() tie rule included) */
static TK_TARGET __attribute__((always_inline)) void tk_closest_quad(const tk_scene *s,
                                      const tk_quad *q, int mask,
                                      const double t_lane[4],
                                      const double u_lane[4],
                                      const double v_lane[4],
                                      v3 d, double tmax,
                                      tk_closest *st) {
  while (mask) {
    int j = __builtin_ctz((unsigned)mask);
    mask &= mask - 1;
    int prim = q->was[j];
    if (prim < 0) continue;
    double tt = t_lane[j];
    double e1x = q->p[3][j], e1y = q->p[4][j], e1z = q->p[5][j];
    double e2x = q->p[6][j], e2y = q->p[7][j], e2z = q->p[8][j];
    double cx = e1y * e2z - e1z * e2y;
    double cy = e1z * e2x - e1x * e2z;
    double cz = e1x * e2y - e1y * e2x;
    double far = tt * (cx * d.x + cy * d.y + cz * d.z < 0
                       ? 1.0 - 1e-9 : 1.0 + 1e-9);
    uint64_t bits;
    memcpy(&bits, &far, sizeof bits);
    uint64_t cell = bits >> 19;
    int take = cell < st->cell;
    if (!take && cell == st->cell && st->prim >= 0) {
      int ma = (int)s->tri[(size_t)prim * TRI_STRIDE + 18];
      int mb = (int)s->tri[(size_t)st->prim * TRI_STRIDE + 18];
      take = ma > mb || (ma == mb && q->was[j] < st->was);
    }
    if (take) {
      double widened = far * (1.0 + 2e-9);
      st->cell = cell;
      st->was = q->was[j];
      st->tbest = tmax < widened ? tmax : widened;
      st->bt = tt; st->bu = u_lane[j]; st->bv = v_lane[j];
      st->prim = prim;
    }
  }
}
/* upstream pass_through(): fraction of light a shadow ray
 * carries through a see-through surface */
static TK_TARGET __attribute__((always_inline)) v3 tk_pass_through(const double *m, v3 ng,
                                    v3 d, double t) {
  double alpha = dclamp(m[12], 0, 1);
  double tm = alpha * dclamp(m[5], 0, 1)
              * (1 - dclamp(m[3], 0, 1));
  double cos_ = vdot(ng, d);
  int front = cos_ < 0;
  double ior = tk_fmax(m[6], 1.0001);
  double fr = fresnel_dielectric(fabs(cos_),
      (front || m[13] > 0) ? ior : 1.0 / ior);
  v3 tint;
  if (m[13] > 0) {
    if (front) tint = v3_(1, 1, 1);
    else if (m[5] > 0) {
      double e = (1.0 / m[13]) * t;
      tint = v3_(pow(tk_fmax(m[0], 1e-4), e),
                 pow(tk_fmax(m[1], 1e-4), e),
                 pow(tk_fmax(m[2], 1e-4), e));
    } else tint = v3_(1, 1, 1); /* medium k=0: absorb = c^0 */
  } else if (front) tint = v3_(m[0], m[1], m[2]);
  else tint = v3_(1, 1, 1);
  double kt = tm * (1 - fr);
  return v3_((1 - alpha) + tint.x * kt,
             (1 - alpha) + tint.y * kt,
             (1 - alpha) + tint.z * kt);
}
/* one quad's lanes into a shadow transmittance (upstream
 * traverse Some arm): 1 when the ray is blocked outright */
static TK_TARGET __attribute__((always_inline)) int tk_shadow_quad(const tk_scene *s,
                                    const tk_quad *q, int mask,
                                    const double t_lane[4],
                                    v3 d, v3 *tr) {
  while (mask) {
    int j = __builtin_ctz((unsigned)mask);
    mask &= mask - 1;
    int prim = q->was[j];
    if (prim < 0) continue;
    int mi = (int)s->tri[(size_t)prim * TRI_STRIDE + 18];
    const double *m = s->mats + (size_t)mi * MAT_STRIDE;
    if (m[12] >= 1 && (m[5] <= 0 || m[3] >= 1)) return 1;
    double e1x = q->p[3][j], e1y = q->p[4][j], e1z = q->p[5][j];
    double e2x = q->p[6][j], e2y = q->p[7][j], e2z = q->p[8][j];
    v3 ng = vnorm(v3_(e1y * e2z - e1z * e2y,
                      e1z * e2x - e1x * e2z,
                      e1x * e2y - e1y * e2x));
    *tr = vhad(*tr, tk_pass_through(m, ng, d, t_lane[j]));
    if (max_comp(*tr) < 1e-3) return 1;
  }
  return 0;
}
/* mesh walk, three modes: 0 closest (res = t,u,v, returns prim
 * or -1), 1 any-hit existence (returns prim or -1), 2 shadow
 * (returns 1 blocked, *tr updated). Small scenes test every
 * quad directly: closest is tie-deterministic at any order and
 * any-hit/all-opaque shadow is order-free; a see-through small
 * scene walks the tree so lane order matches upstream.
 * (Round 19: an f32 octet prescreen with magnitude-sum error
 * margins + f64 confirm was measured 30% slower on box1/
 * redfloor CPU time -- the margin arithmetic costs more than
 * the f64 meet early exits it saves -- and reverted.) */
static TK_TARGET __attribute__((always_inline)) int tk_walk_mesh(const tk_scene *s, v3 o, v3 d,
                                  double tmax, int mode,
                                  double res[3], v3 *tr) {
  if (s->ntri == 0) return mode == 2 ? 0 : -1;
  __m256d v_dx = _mm256_set1_pd(d.x), v_dy = _mm256_set1_pd(d.y);
  __m256d v_dz = _mm256_set1_pd(d.z);
  __m256d v_ox = _mm256_set1_pd(o.x), v_oy = _mm256_set1_pd(o.y);
  __m256d v_oz = _mm256_set1_pd(o.z);
  tk_closest st;
  st.tbest = tmax; st.bt = st.bu = st.bv = 0;
  st.prim = -1; st.cell = UINT64_MAX; st.was = INT32_MAX;
  if (s->ntri <= 32 && (mode != 2 || s->all_opaque)) {
    long nquad = (s->ntri + 3) / 4;
    for (long qi = 0; qi < nquad; qi++) {
      const tk_quad *q = &s->quads[qi];
      double t_lane[4], u_lane[4], v_lane[4];
      int mask = tk_meet(q, v_dx, v_dy, v_dz, v_ox, v_oy, v_oz,
                         mode == 0 ? st.tbest : tmax,
                         t_lane, u_lane, v_lane);
      if (!mask) continue;
      if (mode == 1) {
        while (mask) {
          int j = __builtin_ctz((unsigned)mask);
          mask &= mask - 1;
          if (q->was[j] >= 0) return q->was[j];
        }
      } else if (mode == 2) {
        if (tk_shadow_quad(s, q, mask, t_lane, d, tr)) return 1;
      } else {
        tk_closest_quad(s, q, mask, t_lane, u_lane, v_lane,
                        d, tmax, &st);
      }
    }
    if (mode == 2) return 0;
    if (st.prim >= 0) {
      res[0] = st.bt; res[1] = st.bu; res[2] = st.bv;
    }
    return st.prim;
  }
  if (s->nw == 0) return mode == 2 ? 0 : -1;
  tk_walk wk;
  tk_walk_init(&wk, o, d);
  int32_t code, cnt;
  while (tk_walk_leaf(&wk, s->wides,
                      mode == 0 ? st.tbest : tmax,
                      &code, &cnt)) {
    int32_t start = -code - 1;
    int32_t q0 = start / 4, q1 = (start + cnt - 1) / 4;
    for (int32_t qi = q0; qi <= q1; qi++) {
      const tk_quad *q = &s->quads[qi];
      double t_lane[4], u_lane[4], v_lane[4];
      int mask = tk_meet(q, v_dx, v_dy, v_dz, v_ox, v_oy, v_oz,
                         mode == 0 ? st.tbest : tmax,
                         t_lane, u_lane, v_lane);
      if (!mask) continue;
      /* lanes of a quad shared with the neighbouring leaf */
      for (int j = 0; j < 4; j++) {
        int32_t k = qi * 4 + j;
        if (k < start || k >= start + cnt) mask &= ~(1 << j);
      }
      if (!mask) continue;
      if (mode == 1) {
        while (mask) {
          int j = __builtin_ctz((unsigned)mask);
          mask &= mask - 1;
          if (q->was[j] >= 0) return q->was[j];
        }
      } else if (mode == 2) {
        if (tk_shadow_quad(s, q, mask, t_lane, d, tr)) return 1;
      } else {
        tk_closest_quad(s, q, mask, t_lane, u_lane, v_lane,
                        d, tmax, &st);
      }
    }
  }
  if (mode == 2) return 0;
  if (st.prim >= 0) {
    res[0] = st.bt; res[1] = st.bu; res[2] = st.bv;
  }
  return st.prim;
}
static TK_TARGET __attribute__((always_inline)) int tk_intersect(const tk_scene *s, v3 o, v3 d,
                                  double tmax, double res[3],
                                  int any_hit) {
  return tk_walk_mesh(s, o, d, tmax, any_hit ? 1 : 0, res, NULL);
}
#else
static int tk_intersect(const tk_scene *s, v3 o, v3 d, double tmax,
                        double res[3], int any_hit) {
  (void)s; (void)o; (void)d; (void)tmax; (void)res; (void)any_hit;
  return -1; /* never called: caps gate requires AVX2 */
}
#endif

/* shadow transmittance: upstream shadow() (see tk_shadow) */

static TK_TARGET v3 tk_shadow(const tk_scene *s, v3 o, v3 d,
                              double tmax);
static TK_TARGET int ray_hair(const double *sg, v3 o, v3 d,
                              double *t_out, double *u_out,
                              double *h_out);
#if TK_X86
/* hair quad lanes: upstream touch() verbatim in f64x4 (d unit):
 * s = clamp((e-b*f)/(c-b*b),0,1), tt = s*b-f, q = w+d*tt-e1*s,
 * ok = q2<r*r && tt>2r && tt<bound, h = -sign((d x e1).q)*|q|/r.
 * Returns lane mask; ts/us/hs filled for masked lanes. */
static TK_TARGET __attribute__((always_inline)) int hair_quad_hits(const tk_hquad *q, v3 o, v3 d,
                                    double bound, double ts[4],
                                    double us[4], double hs[4]) {
  __m256d dx = _mm256_set1_pd(d.x), dy = _mm256_set1_pd(d.y);
  __m256d dz = _mm256_set1_pd(d.z);
  __m256d e1x = _mm256_load_pd(q->p[3]);
  __m256d e1y = _mm256_load_pd(q->p[4]);
  __m256d e1z = _mm256_load_pd(q->p[5]);
  __m256d wx = _mm256_sub_pd(_mm256_set1_pd(o.x),
                             _mm256_load_pd(q->p[0]));
  __m256d wy = _mm256_sub_pd(_mm256_set1_pd(o.y),
                             _mm256_load_pd(q->p[1]));
  __m256d wz = _mm256_sub_pd(_mm256_set1_pd(o.z),
                             _mm256_load_pd(q->p[2]));
  __m256d b = _mm256_add_pd(_mm256_add_pd(_mm256_mul_pd(dx, e1x),
                                          _mm256_mul_pd(dy, e1y)),
                            _mm256_mul_pd(dz, e1z));
  __m256d c = _mm256_load_pd(q->p[8]);
  __m256d f = _mm256_add_pd(_mm256_add_pd(_mm256_mul_pd(dx, wx),
                                           _mm256_mul_pd(dy, wy)),
                             _mm256_mul_pd(dz, wz));
  __m256d e = _mm256_add_pd(_mm256_add_pd(_mm256_mul_pd(e1x, wx),
                                          _mm256_mul_pd(e1y, wy)),
                            _mm256_mul_pd(e1z, wz));
  __m256d den = _mm256_sub_pd(c, _mm256_mul_pd(b, b));
  __m256d u = _mm256_div_pd(
      _mm256_sub_pd(e, _mm256_mul_pd(b, f)), den);
  u = _mm256_min_pd(_mm256_max_pd(u, _mm256_setzero_pd()),
                    _mm256_set1_pd(1));
  __m256d t = _mm256_sub_pd(_mm256_mul_pd(u, b), f);
  __m256d cx = _mm256_sub_pd(
      _mm256_add_pd(wx, _mm256_mul_pd(dx, t)),
      _mm256_mul_pd(e1x, u));
  __m256d cy = _mm256_sub_pd(
      _mm256_add_pd(wy, _mm256_mul_pd(dy, t)),
      _mm256_mul_pd(e1y, u));
  __m256d cz = _mm256_sub_pd(
      _mm256_add_pd(wz, _mm256_mul_pd(dz, t)),
      _mm256_mul_pd(e1z, u));
  __m256d q2 = _mm256_add_pd(
      _mm256_add_pd(_mm256_mul_pd(cx, cx), _mm256_mul_pd(cy, cy)),
      _mm256_mul_pd(cz, cz));
  __m256d r = _mm256_add_pd(_mm256_load_pd(q->p[6]),
                            _mm256_mul_pd(_mm256_load_pd(q->p[7]), u));
  __m256d ok = _mm256_and_pd(
      _mm256_cmp_pd(q2, _mm256_mul_pd(r, r), _CMP_LT_OQ),
      _mm256_and_pd(
        _mm256_cmp_pd(t, _mm256_add_pd(r, r), _CMP_GT_OQ),
        _mm256_cmp_pd(t, _mm256_set1_pd(bound), _CMP_LT_OQ)));
  int mask = _mm256_movemask_pd(ok);
  if (mask) {
    __m256d side = _mm256_add_pd(_mm256_add_pd(
        _mm256_mul_pd(_mm256_sub_pd(_mm256_mul_pd(dy, e1z),
                                    _mm256_mul_pd(dz, e1y)), cx),
        _mm256_mul_pd(_mm256_sub_pd(_mm256_mul_pd(dz, e1x),
                                    _mm256_mul_pd(dx, e1z)), cy)),
        _mm256_mul_pd(_mm256_sub_pd(_mm256_mul_pd(dx, e1y),
                                    _mm256_mul_pd(dy, e1x)), cz));
    __m256d h = _mm256_div_pd(_mm256_sqrt_pd(q2), r);
    h = _mm256_blendv_pd(h, _mm256_sub_pd(_mm256_setzero_pd(), h),
        _mm256_cmp_pd(side, _mm256_setzero_pd(), _CMP_GT_OQ));
    _mm256_storeu_pd(ts, t);
    _mm256_storeu_pd(us, u);
    _mm256_storeu_pd(hs, h);
    for (int j = 0; j < 4; j++)
      if (q->was[j] < 0) mask &= ~(1 << j);
  }
  return mask;
}
/* Hair closest hit: upstream hair traverse with the same
 * coplanar tie rule as the mesh (far/cell/widened bound):
 * above() at equal cell -- the strand of the later part
 * (higher hmat, hair flat slot 23) wins, of the same part
 * the lower original segment number (round 19). */
static TK_TARGET __attribute__((always_inline)) int intersect_hair(const tk_scene *s, v3 o, v3 d,
                                    double tmax, double *t_out,
                                    int *idx_out, double *u_out,
                                    double *h_out) {
  if (s->nhair == 0) return 0;
  tk_walk wk;
  tk_walk_init(&wk, o, d);
  double tbest = tmax, bt = 0, bu = 0, bh = 0;
  int bidx = -1;
  uint64_t cell_best = UINT64_MAX;
  int32_t was_best = INT32_MAX;
  int32_t mat_best = -1;
  int32_t code, cnt;
  while (tk_walk_leaf(&wk, s->hair_wides, tbest, &code, &cnt)) {
    int32_t qbase = -code - 1;
    int32_t nq = (cnt + 3) / 4;
    for (int32_t qi = 0; qi < nq; qi++) {
      const tk_hquad *q = &s->hair_quads[qbase + qi];
      double ts[4], us[4], hs[4];
      int mask = hair_quad_hits(q, o, d, tbest, ts, us, hs);
      while (mask) {
        int j = __builtin_ctz((unsigned)mask);
        mask &= mask - 1;
        double tt = ts[j];
        /* upstream Tri e2 = (r0, dr, 0): cross(e1, e2).d */
        double e1x = q->p[3][j], e1y = q->p[4][j];
        double e1z = q->p[5][j];
        double r0 = q->p[6][j], dr = q->p[7][j];
        double cx = -e1z * dr;
        double cy = e1z * r0;
        double cz = e1x * dr - e1y * r0;
        double far = tt * (cx * d.x + cy * d.y + cz * d.z < 0
                           ? 1.0 - 1e-9 : 1.0 + 1e-9);
        uint64_t bits;
        memcpy(&bits, &far, sizeof bits);
        uint64_t cell = bits >> 19;
        int32_t mat_a = (int32_t)s->hair[(size_t)q->was[j] * 32 + 23];
        if (cell < cell_best
            || (cell == cell_best && bidx >= 0
                && (mat_a > mat_best
                    || (mat_a == mat_best
                        && q->was[j] < was_best)))) {
          double widened = far * (1.0 + 2e-9);
          cell_best = cell;
          was_best = q->was[j];
          mat_best = mat_a;
          tbest = tmax < widened ? tmax : widened;
          bt = tt; bu = us[j]; bh = hs[j]; bidx = q->was[j];
        }
      }
    }
  }
  if (bidx < 0) return 0;
  *t_out = bt; *idx_out = bidx; *u_out = bu; *h_out = bh;
  return 1;
}
/* Hair shadow: upstream hair traverse Some arm -- light goes
 * on through a strand and takes on its colour (bright(unpack
 * (edge)) * THROUGH 0.5), blocking under 1e-2, in traversal
 * lane order. Returns 1 when blocked. */
static TK_TARGET __attribute__((always_inline)) int tk_shadow_hair(const tk_scene *s, v3 o, v3 d,
                                    double tmax, v3 *tr) {
  tk_walk wk;
  tk_walk_init(&wk, o, d);
  int32_t code, cnt;
  while (tk_walk_leaf(&wk, s->hair_wides, tmax, &code, &cnt)) {
    int32_t qbase = -code - 1;
    int32_t nq = (cnt + 3) / 4;
    for (int32_t qi = 0; qi < nq; qi++) {
      const tk_hquad *q = &s->hair_quads[qbase + qi];
      double ts[4], us[4], hs[4];
      int mask = hair_quad_hits(q, o, d, tmax, ts, us, hs);
      while (mask) {
        int j = __builtin_ctz((unsigned)mask);
        mask &= mask - 1;
        const double *sg = s->hair + (size_t)q->was[j] * 32;
        v3 tint = sg[15] != 0
                  ? bright3(v3_(sg[12], sg[13], sg[14]))
                  : v3_(sg[12], sg[13], sg[14]);
        *tr = vhad(*tr, vmul(tint, 0.5));
        if (max_comp(*tr) < 1e-2) return 1;
      }
    }
  }
  return 0;
}
#else
/* P2-9: scalar stubs so aarch64 builds without the AVX2
   hair intersection; caps gate keeps the kernel off there,
   the OCaml renderer handles hair. */
static int intersect_hair(const tk_scene *s, v3 o, v3 d,
                          double tmax, double *t_out,
                          int *idx_out, double *u_out,
                          double *h_out) {
  (void)s; (void)o; (void)d; (void)tmax;
  (void)t_out; (void)idx_out; (void)u_out; (void)h_out;
  return 0;
}
static int tk_shadow_hair(const tk_scene *s, v3 o, v3 d,
                          double tmax, v3 *tr) {
  (void)s; (void)o; (void)d; (void)tmax; (void)tr;
  return 0;
}
#endif
/* upstream shadow(): opaque ground blocks outright; then the
 * mesh walk and the hair walk multiply one transmittance, and
 * either blocking returns zero */
static TK_TARGET __attribute__((always_inline)) v3 tk_shadow(const tk_scene *s, v3 o, v3 d,
                              double tmax) {
  if (s->ground_mi >= 0 && fabs(d.z) > 1e-12) {
    double t = (s->ground_z - o.z) / d.z;
    const double *gm = s->mats + (size_t)s->ground_mi * MAT_STRIDE;
    if (t > 1e-7 && t < tmax
        && gm[12] >= 1 && (gm[5] <= 0 || gm[3] >= 1))
      return v3_(0, 0, 0);
  }
  v3 tr = v3_(1, 1, 1);
  if (tk_walk_mesh(s, o, d, tmax, 2, NULL, &tr)) return v3_(0,0,0);
  if (s->nhair > 0 && tk_shadow_hair(s, o, d, tmax, &tr))
    return v3_(0, 0, 0);
  return tr;
}

/* upstream sample_emitter (render.ml verbatim; eligibility
 * excludes windows/lit/photo extras, so le is the raw emission):
 * pick by emitted power, uniform point, front side only.
 * Returns 0 = None (draws still consumed, as render.ml). */
static TK_TARGET __attribute__((always_inline)) int sample_emitter(const tk_scene *s, v3 p,
                                    tk_rng *rng, v3 *wi_out,
                                    double *dist_out, v3 *le_out,
                                    double *pdf_out) {
  if (s->emit_total <= 0) return 0;
  double u = rng_f(rng) * s->emit_total;
  long n = s->nemit;
  long idx = (long)(u / s->emit_total * (double)n);
  if (idx > n - 1) idx = n - 1;
  long lo = s->emit_near[idx];
  while (lo > 0 && s->emit_data[(size_t)(lo - 1) * 9 + 8] >= u) lo--;
  while (lo + 1 < n && s->emit_data[(size_t)lo * 9 + 8] < u) lo++;
  const double *e = s->emit_data + (size_t)lo * 9;
  const double *tri = s->tri + (size_t)(long)e[0] * TRI_STRIDE;
  double r1 = sqrt(rng_f(rng));
  double r2 = rng_f(rng);
  double bu = r1 * (1 - r2), bv = r1 * r2;
  v3 q = v3_(tri[0] + tri[3] * bu + tri[6] * bv,
             tri[1] + tri[4] * bu + tri[7] * bv,
             tri[2] + tri[5] * bu + tri[8] * bv);
  v3 ng = v3_(e[4], e[5], e[6]);
  v3 dv = vsub(q, p);
  double dist2 = vlen2(dv);
  if (dist2 < 1e-12) return 0;
  double dist = sqrt(dist2);
  v3 wi = vmul(dv, 1.0 / dist);
  double cos_l = -vdot(ng, wi);
  if (cos_l <= 1e-6) return 0;
  *pdf_out = e[7] * dist2 / (s->emit_total * cos_l);
  *wi_out = wi;
  *dist_out = dist * (1 - 1e-5);
  *le_out = v3_(e[1], e[2], e[3]);
  {
    int mi = (int)tri[18];
    const double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
    if ((int)ex[0] != 0 && ((int)ex[0] == SH_WINDOWS || ex[11] > 0)) {
      v3 nn;
      *le_out = eval_pattern(s, mi, q, ng, wi, 1e3, &nn).emit;
    }
  }
  return 1;
}
/* raw emission of a material (render.ml raw_emit) */
static TK_TARGET __attribute__((always_inline)) v3 raw_emit(const tk_scene *s, int mi) {
  if (mi < 0 || mi >= s->nmat) return v3_(0, 0, 0);
  const double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
  if (tk_fmax(ex[18], tk_fmax(ex[19], ex[20])) > 0)
    return v3_(ex[18] * ex[21], ex[19] * ex[21], ex[20] * ex[21]);
  const double *m = s->mats + (size_t)mi * MAT_STRIDE;
  return v3_(m[9], m[10], m[11]);
}



/* ---- HDRI env (render.ml env_dir/pix/le/pdf/sample verbatim) ---- */
static TK_TARGET __attribute__((always_inline)) v3 env_dir(const tk_scene *s, double fx, double fy) {
  double th = TK_PI * fy / (double)s->eh;
  double ph = (0.5 - fx / (double)s->ew) * 2 * TK_PI + s->erot;
  return v3_(sin(th) * cos(ph), sin(th) * sin(ph), cos(th));
}
static TK_TARGET __attribute__((always_inline)) void env_pix(const tk_scene *s, v3 d,
                              double *fx, double *fy) {
  double u = 0.5 - (atan2(d.y, d.x) - s->erot) / (2 * TK_PI);
  *fx = (u - tk_floor(u)) * (double)s->ew;
  *fy = acos(dclamp(d.z, -1, 1)) / TK_PI * (double)s->eh;
}
static TK_TARGET __attribute__((always_inline)) v3 env_le(const tk_scene *s, double fx, double fy) {
  double x0 = tk_floor(fx - 0.5);
  double y0 = dclamp(tk_floor(fy - 0.5), 0, (double)(s->eh - 1));
  double tx = fx - 0.5 - x0;
  double ty = dclamp(fy - 0.5 - y0, 0, 1);
  int64_t xi = (int64_t)x0;
  v3 c[4];
  for (int j = 0; j < 2; j++)
    for (int i = 0; i < 2; i++) {
      int64_t xx = ((xi + i) % s->ew + s->ew) % s->ew;
      int64_t yy = (int64_t)(y0 + j);
      if (yy > s->eh - 1) yy = s->eh - 1;
      const double *px = s->env_px + (size_t)(yy * s->ew + xx) * 3;
      c[j * 2 + i] = v3_(px[0], px[1], px[2]);
    }
  v3 a = vadd(c[0], vmul(vsub(c[1], c[0]), tx));
  v3 b = vadd(c[2], vmul(vsub(c[3], c[2]), tx));
  return vmul(vadd(a, vmul(vsub(b, a), ty)), s->estrength);
}
static TK_TARGET __attribute__((always_inline)) double env_pdf(const tk_scene *s, v3 d,
                                double fx, double fy) {
  int64_t iy = (int64_t)fy; if (iy > s->eh - 1) iy = s->eh - 1;
  int64_t ix = (int64_t)fx; if (ix > s->ew - 1) ix = s->ew - 1;
  int64_t i = iy * s->ew + ix;
  double f = s->env_cdf[i] - (i > 0 ? s->env_cdf[i - 1] : 0);
  int64_t n = (int64_t)s->ew * s->eh;
  return f / s->env_cdf[n - 1] * (double)n
         / (2 * TK_PI * TK_PI
            * tk_fmax(sqrt(1 - d.z * d.z), 1e-6));
}
static TK_TARGET __attribute__((always_inline)) v3 env_sample(const tk_scene *s, tk_rng *rng) {
  int64_t n = (int64_t)s->ew * s->eh;
  double total = s->env_cdf[n - 1];
  double u = rng_f(rng) * total;
  int64_t lo = 0, hi = n - 1;
  while (lo < hi) {
    int64_t mid = (lo + hi) / 2;
    if (s->env_cdf[mid] < u) lo = mid + 1; else hi = mid;
  }
  return env_dir(s, rng_f(rng) + (double)(lo % s->ew),
                    rng_f(rng) + (double)(lo / s->ew));
}

/* ---- weather (render.ml murk/streaks/sweep/wet/halo verbatim;
 * air slots: 0 wet 1 low 2 lit 3 atime 4 aunit 5..7 wind) ---- */
/* upstream murk verbatim; the a >= -700 clamp keeps
 * fog = 0 (halo low term) from 0 * inf = NaN on long
 * downward rays (no-ground snow/fog, round 23) */
static TK_TARGET __attribute__((always_inline)) double murk(double fog, double high, v3 o, v3 d,
                             double t) {
  if (high <= 0) return fog * t;
  double a = tk_fmax(d.z * t / high, -700);
  return fog * t * exp(-o.z / high)
         * (fabs(a) < 1e-6 ? 1 : (1 - exp(-a)) / a);
}
static TK_TARGET __attribute__((always_inline)) v3 norm_in(v3 a) {
  double l = vlen(a);
  return l > 1e-300 ? vmul(a, 1.0 / l) : v3_(0, 0, 1);
}
static TK_TARGET __attribute__((always_inline)) double streaks(const tk_scene *s, v3 p) {
  v3 wind = v3_(s->air[5], s->air[6], s->air[7]);
  v3 q = vsub(vmul(p, s->air[4]), vmul(wind, s->air[3]));
  v3 way = norm_in(wind);
  v3 base = v3_(vdot(q, way) * 0.5,
                (q.y * way.x - q.x * way.y) * 2.2,
                q.z * 3.0 - s->air[3]);
  double n = value_noise_v(vmul(base, 0.6))
             + 0.5 * value_noise_v(vmul(base, 1.9));
  return n * n * n * 2.0;
}
static TK_TARGET __attribute__((always_inline)) double sweep_od(const tk_scene *s, v3 o, v3 d,
                                double t) {
  double high = 0.22 / s->air[4];
  t = tk_fmin(t, 100.0 / s->air[4]);
  double at = d.z < -1e-6
              ? dclamp((high * 0.7 - o.z) / d.z, 0, t) : t;
  return murk(s->air[1], high, o, d, t)
         * streaks(s, vadd(o, vmul(d, at)));
}
static TK_TARGET __attribute__((always_inline)) double ahead_hg(double c, double k) {
  double hg = 0.8;
  double q = 1 + hg * hg - 2 * hg * c;
  return (1 - k + k * (1 - hg * hg) / (q * sqrt(q)))
         / (4 * TK_PI);
}
/* upstream wet: returns water normal, adjusts base/rough */
static TK_TARGET __attribute__((always_inline)) v3 wet_mat(const tk_scene *s, tk_mat *m, v3 p,
                            v3 n) {
  double wet = s->air[0], aunit = s->air[4], atime = s->air[3];
  v3 q = vmul(p, aunit);
  double k = wet * smooth_step(-0.2, 0.5, n.z);
  double pool = smooth_step(0.62, 0.50,
                  fbm(vmul(q, 1.3), 3) + 0.25 * (1 - wet))
                * smooth_step(0.95, 0.99, n.z) * k;
  m->base = vmul(m->base, 1 - 0.45 * k * (1 - m->metallic));
  m->rough = (m->rough * (1 - 0.6 * k)) * (1 - pool)
             + 0.02 * pool;
  if (pool <= 0) return n;
  q = vmul(q, 11.0);
  double x = tk_floor(q.x), y = tk_floor(q.y);
  int64_t xi = (int64_t)x, yi = (int64_t)y;
  double age = atime * 2.2 + hash3(xi, yi, 0);
  double drops = tk_floor(age);
  age = age - drops;
  int64_t di = (int64_t)drops;
  v3 v = v3_(q.x - x - 0.3 - 0.4 * hash3(xi, yi, di * 2 + 1),
             q.y - y - 0.3 - 0.4 * hash3(xi, yi, di * 2 + 2), 0);
  double r = vlen(v);
  double ring = (r - age * 0.45) * 14.0;
  double up = 0.25 * (1 - age) * exp(-ring * ring)
              * sin(ring * 2.0);
  v3 target = vadd(v3_(0, 0, 1), vmul(norm_in(v), up));
  return norm_in(vadd(n, vmul(vsub(target, n), pool)));
}
/* upstream halo: lit fog along the ray (render.ml verbatim) */
static TK_TARGET __attribute__((always_inline)) v3 halo(const tk_scene *s, v3 o, v3 d, double tmax,
                         tk_rng *rng) {
  const double *wd = s->world;
  v3 l = v3_(0, 0, 0);
  double end_ = tk_fmin(tmax, 6.0 / wd[19]);
  int extra = s->emit_total > 0 ? 1 : 0;
  for (int i = 0; i < s->nlight + extra; i++) {
    double lamp_buf[LIGHT_STRIDE];
    const double *L;
    int kind;
    if (i < s->nlight) {
      L = s->lights + (size_t)i * LIGHT_STRIDE;
      kind = (int)L[0];
    } else {
      v3 wi, le; double r, pdf;
      if (!sample_emitter(s, o, rng, &wi, &r, &le, &pdf)) break;
      memset(lamp_buf, 0, sizeof lamp_buf);
      lamp_buf[0] = 2; /* Point */
      v3 pos = vadd(o, vmul(wi, r));
      lamp_buf[1] = pos.x; lamp_buf[2] = pos.y; lamp_buf[3] = pos.z;
      lamp_buf[7] = le.x; lamp_buf[8] = le.y; lamp_buf[9] = le.z;
      lamp_buf[10] = 4 * TK_PI * r * r / tk_fmax(pdf, 1e-9);
      L = lamp_buf; kind = 2;
    }
    v3 v = vsub(v3_(L[1], L[2], L[3]), o);
    double mid = vdot(v, d);
    double h = tk_fmax(sqrt(fabs(vlen2(v) - mid * mid)),
                    0.02 / s->air[4]);
    double a0 = atan(-mid / h), a1 = atan((end_ - mid) / h);
    double u = rng_f(rng);
    double y = h * tan(a0 + (a1 - a0) * u * u);
    double t, w;
    if (kind == 0) { t = end_ * u; w = end_; }
    else {
      t = mid + y;
      w = 2 * u * (a1 - a0) * (h * h + y * y) / h;
    }
    v3 p = vadd(o, vmul(d, t));
    tk_ls ls;
    if (sample_light(L, p, rng, &ls)) {
      v3 wind = v3_(s->air[5], s->air[6], s->air[7]);
      v3 q = vsub(vmul(p, s->air[4]), vmul(wind, s->air[3]));
      double k = wd[19]
                 * (wd[23] > 0 ? exp(-p.z / wd[23]) : 1.0)
                 * (0.4 + 1.2 * value_noise_v(
                        vhad(q, v3_(0.7, 0.7, 1.2))));
      if (s->air[1] > 0)
        k += 2.5 * s->air[1]
             * exp(-p.z * s->air[4] / 0.22) * streaks(s, p);
      k = k * w
          * exp(-murk(wd[19], wd[23], o, d, t)
                - murk(s->air[1], 0.22 / s->air[4], o, d, t))
          * ahead_hg(vdot(ls.wi, d), 0.5);
      l = vadd(l, vhad(vmul(ls.radiance, k),
                       tk_shadow(s, p, ls.wi, ls.dist)));
    }
  }
  return l;
}

/* ------------------------------------------------------------ trace */
/* Opaque path of render.ml trace(): flake
 * excluded by eligibility, so those
 * branches (and their RNG draws, all short-circuited off) are
 * absent; every remaining draw and accumulation is in the same
 * order. guide_want/pix_angle mirror the render.ml globals. */
typedef struct {
  v3 l, guide_albedo, guide_normal;
  double trace_far;
  int guide_fur;
} tk_result;
static TK_TARGET __attribute__((always_inline)) v3 acc3(v3 l, double vx, double vy, double vz,
                          int indirect, double clampv) {
  double m = tk_fmax(vx, tk_fmax(vy, vz));
  if (indirect && clampv > 0 && m > clampv) {
    double k = clampv / m;
    return v3_(l.x + vx*k, l.y + vy*k, l.z + vz*k);
  }
  return v3_(l.x + vx, l.y + vy, l.z + vz);
}
static TK_TARGET double fresnel_dielectric(double cos_i, double eta) {
  double c = dclamp(cos_i, 0, 1);
  double st2 = (1 - c*c) / (eta * eta);
  if (st2 >= 1) return 1;
  double ct = sqrt(1 - st2);
  double rs = (c - eta * ct) / (c + eta * ct);
  double rp = (eta * c - ct) / (eta * c + ct);
  return 0.5 * (rs*rs + rp*rp);
}

/* ---- hair strands (render.ml ray_hair/intersect_hair/strand) ---- */
static TK_TARGET __attribute__((always_inline)) int ray_hair(const double *sg, v3 o, v3 d,
                              double *t_out, double *u_out,
                              double *h_out) {
  /* upstream touch(), scalar (d unit) */
  v3 hp0 = v3_(sg[0], sg[1], sg[2]);
  v3 e1 = v3_(sg[24], sg[25], sg[26]);
  v3 w = vsub(o, hp0);
  double b = vdot(d, e1), c = sg[27];
  double f = vdot(d, w), e = vdot(e1, w);
  double u = dclamp((e - b * f) / (c - b * b), 0, 1);
  double t = u * b - f;
  v3 q = vsub(vadd(w, vmul(d, t)), vmul(e1, u));
  double q2 = vlen2(q);
  double r = sg[7] + (sg[8] - sg[7]) * u;
  if (!(q2 < r * r && t > 2 * r)) return 0;
  double side = vdot(vcross(d, e1), q);
  double h = sqrt(q2) / r;
  *t_out = t; *u_out = u; *h_out = side > 0 ? -h : h;
  return 1;
}
static TK_TARGET v3 bright3(v3 e) {
  return v3_(1 - e.x * e.x, 1 - e.y * e.y, 1 - e.z * e.z);
}
/* strand BSDF: rng=NULL eval (value), else sample (tint, wi) */
static TK_TARGET __attribute__((always_inline)) v3 strand_bsdf(v3 base, double rough, v3 axis,
                                double h, double asp, v3 wo, v3 wi,
                                tk_rng *rng, v3 *wi_out) {
  v3 ax = vnorm(axis);
  v3 az = vnorm(vcross(axis, wo));
  v3 ay = vcross(az, ax);
  double so = vdot(wo, ax), co = vdot(wo, ay);
  h = dclamp(h, -0.999, 0.999);
  double go = asin(h);
  double fr = fresnel_dielectric(co * cos(go), 1.55);
  double go_in = 1 - fr;
  double dull = 0.6;
  double much[4] = {fr, go_in * go_in * (1 - dull), go_in * fr,
                    go_in * go_in * dull};
  v3 tint[4] = {v3_(1,1,1), base, vhad(base, base), base};
  if (rng) {
    double u = rng_f(rng);
    int pp = 0;
    while (pp < 3 && u > much[pp % 4]) { u -= much[pp % 4]; pp++; }
    double uu = rng_f(rng), v = rng_f(rng);
    double si, phi;
    if (pp > 2) {
      si = sqrt(uu) * cos(2 * TK_PI * rng_f(rng));
      phi = 2 * asin(2 * v - 1) - go;
    } else {
      double k = (double)pp;
      double ss = so + co * (k * 0.105 - 0.07);
      double w = rough * 0.12 * (k + 1);
      double turn = (1.2 * go + TK_PI) * k - 2 * go;
      si = dclamp(w * log(uu / (1 - uu) + 1e-9) - ss, -1, 1);
      phi = turn + 0.12 * log(v / (1 - v) + 1e-9);
    }
    double ci = sqrt(1 - si * si);
    v3 local = v3_(si, ci * cos(phi), ci * sin(phi));
    *wi_out = vadd(vadd(vmul(ax, local.x), vmul(ay, local.y)),
                   vmul(az, local.z));
    return tint[pp % 4];
  } else {
    v3 tov = v3_(vdot(wi, ax), vdot(wi, ay), vdot(wi, az));
    double si = tov.x, phi = atan2(tov.z, tov.y);
    v3 out = v3_(0, 0, 0);
    for (int pp = 0; pp < 4; pp++) {
      double k;
      if (pp > 2) {
        k = sqrt(tk_fmax(1 - si * si, 0))
            * fabs(cos((phi + go) * 0.5)) / (TK_PI * 2);
      } else {
        double kk = (double)pp;
        double ss = so + co * (kk * 0.105 - 0.07);
        double w = rough * 0.12 * (kk + 1);
        double turn = (1.2 * go + TK_PI) * kk - 2 * go;
        double e1 = exp(-fabs(si + ss) / w);
        double bell1 = e1 / (w * (1 + e1) * (1 + e1));
        double x = (phi - turn) / (2 * TK_PI);
        double arg = (x - tk_floor(x + 0.5)) * 2 * TK_PI;
        double e2 = exp(-fabs(arg) / 0.12);
        double bell2 = e2 / (0.12 * (1 + e2) * (1 + e2));
        k = bell1 * bell2;
        if (pp == 1) k *= asp;
      }
      out = vadd(out, vmul(tint[pp], much[pp] * k));
    }
    *wi_out = wi;
    return out;
  }
}

/* upstream intersect_scene rounded-edge blend: within fx.x of a
 * hard edge, normal turns toward neighbour face normal. */
static TK_TARGET __attribute__((always_inline)) v3 round_normal(const tk_scene *s, int prim,
                                 double hu, double hv, v3 n) {
  const double *tri = s->tri + (size_t)prim * TRI_STRIDE;
  long mi = (long)tri[18];
  if (mi < 0 || mi >= s->nmat || !s->edges) return n;
  double r = s->extras[(size_t)mi * EXTRA_STRIDE + 46];
  if (r <= 0) return n;
  double cx = tri[4]*tri[8] - tri[5]*tri[7];
  double cy = tri[5]*tri[6] - tri[3]*tri[8];
  double cz = tri[3]*tri[7] - tri[4]*tri[6];
  double a2 = sqrt(cx*cx + cy*cy + cz*cz);
  double bs[3] = {1 - hu - hv, hu, hv};
  double e21x = tri[6]-tri[3], e21y = tri[7]-tri[4],
         e21z = tri[8]-tri[5];
  double ls[3] = {sqrt(e21x*e21x + e21y*e21y + e21z*e21z),
                  sqrt(tri[6]*tri[6] + tri[7]*tri[7]
                       + tri[8]*tri[8]),
                  sqrt(tri[3]*tri[3] + tri[4]*tri[4]
                       + tri[5]*tri[5])};
  for (int k = 0; k < 3; k++) {
    const double *nb = s->edges + (size_t)prim * 9 + k * 3;
    double dd = bs[k] * a2 / tk_fmax(ls[k], 1e-30);
    if (dd < r && nb[0]*nb[0] + nb[1]*nb[1] + nb[2]*nb[2] > 0) {
      double ss = 0.5 - 0.5 * dd / r;
      n = vadd(vmul(n, 1 - ss), vmul(v3_(nb[0], nb[1], nb[2]), ss));
    }
  }
  return vnorm(n);
}
/* upstream walk(): random walk inside the material, exit point
 * and outward normal and weight; 0 = absorbed (render.ml
 * sss_walk verbatim; intersect_scene: mesh/hair/ground) */
static TK_TARGET __attribute__((always_inline)) int sss_walk(const tk_scene *s, const double *ex,
                              v3 alb, v3 p, v3 ng, v3 n, v3 wo,
                              double ior, tk_rng *rng,
                              v3 *xp, v3 *xng, v3 *xn, v3 *wgt) {
  double sig_t[3], sig_s[3];
  double alb_a[3] = {alb.x, alb.y, alb.z};
  for (int k = 0; k < 3; k++) {
    double a = dclamp(alb_a[k], 0, 0.999);
    double t = 1.0 / tk_fmax(ex[43 + k], 1e-7);
    sig_t[k] = t;
    sig_s[k] = t * (1 - exp(a * (-5.09406
                                 + a * (2.61188 - a * 4.31805))));
  }
  /* upstream: splat(1-fresnel).hadamard(1/(0.8+0.2*clamp(alb))) */
  double fr = 1 - fresnel_dielectric(vdot(n, wo), ior);
  v3 w = v3_(fr * (1.0 / (0.8 + 0.2 * dclamp(alb.x, 0, 1))),
             fr * (1.0 / (0.8 + 0.2 * dclamp(alb.y, 0, 1))),
             fr * (1.0 / (0.8 + 0.2 * dclamp(alb.z, 0, 1))));
  double du = rng_f(rng), dv = rng_f(rng) / (ior * ior);
  v3 d = cosine_sample(vmul(ng, -1), du, dv);
  v3 o = vsub(p, vmul(ng, 1e-5 * (1 + vlen(p))));
  for (int i = 0; i < 256; i++) {
    int k = (int)(rng_f(rng) * 3);
    if (k > 2) k = 2;
    double t = -log(1 - rng_f(rng)) / sig_t[k];
    double hit_res[3] = {0,0,0};
    int prim = tk_intersect(s, o, d, t, hit_res, 0);
    double best = prim >= 0 ? hit_res[0] : t;
    int front = 0;
    if (prim >= 0) {
      const double *tri0 = s->tri + (size_t)prim * TRI_STRIDE;
      front = vdot(v3_(tri0[19], tri0[20], tri0[21]), d) < 0;
    }
    double ht = 0, hu = 0, hh = 0; int hi = -1;
    int has_hair = s->nhair > 0
      && intersect_hair(s, o, d, best, &ht, &hi, &hu, &hh);
    if (has_hair) { best = ht; front = 0; }
    double gt = 0; int has_ground = 0;
    if (s->ground_mi >= 0 && fabs(d.z) > 1e-12) {
      gt = (s->ground_z - o.z) / d.z;
      if (gt > 1e-7 && gt < best * (front ? 1 - 1e-7 : 1 + 1e-7))
        has_ground = 1;
    }
    double th = has_ground ? gt
                : (has_hair || prim >= 0) ? best : t;
    v3 tr = v3_(exp(-sig_t[0] * th), exp(-sig_t[1] * th),
                exp(-sig_t[2] * th));
    if (has_ground) {
      v3 nn = d.z < 0 ? v3_(0,0,1) : v3_(0,0,-1);
      *xp = vadd(o, vmul(d, gt));
      *xng = vmul(nn, -1); *xn = *xng;
      *wgt = vmul(vhad(w, tr), 3.0 / (tr.x + tr.y + tr.z));
      return 1;
    }
    if (has_hair) {
      const double *sg = s->hair + (size_t)hi * 32;
      *xp = vadd(v3_(sg[0], sg[1], sg[2]),
                 vmul(v3_(sg[3], sg[4], sg[5]), hu * sg[6]));
      v3 w0 = v3_(sg[17], sg[18], sg[19]);
      v3 w1 = v3_(sg[20], sg[21], sg[22]);
      v3 hng = vnorm(vadd(w0, vmul(vsub(w1, w0), hu)));
      v3 hn = vnorm(vsub(vmul(hng, vdot(hng, d)), d));
      *xng = vmul(hng, -1); *xn = vmul(hn, -1);
      *wgt = vmul(vhad(w, tr), 3.0 / (tr.x + tr.y + tr.z));
      return 1;
    }
    if (prim >= 0) {
      const double *tri = s->tri + (size_t)prim * TRI_STRIDE;
      v3 ng0 = v3_(tri[19], tri[20], tri[21]);
      *xp = vadd(o, vmul(d, hit_res[0]));
      *xng = vdot(ng0, d) > 0 ? ng0 : vmul(ng0, -1);
      /* upstream exit shading normal s.n.neg() */
      {
        double w0 = 1 - hit_res[1] - hit_res[2];
        v3 xn0 = vnorm(v3_(tri[9]*w0 + tri[12]*hit_res[1]
                           + tri[15]*hit_res[2],
                           tri[10]*w0 + tri[13]*hit_res[1]
                           + tri[16]*hit_res[2],
                           tri[11]*w0 + tri[14]*hit_res[1]
                           + tri[17]*hit_res[2]));
        xn0 = round_normal(s, prim, hit_res[1], hit_res[2], xn0);
        *xn = vdot(xn0, *xng) < 0 ? vmul(xn0, -1) : xn0;
        /* upstream silhouette tilt on s.n, negated for exit */
        double cv = vdot(*xn, d);
        if (cv < 0.02) *xn = vnorm(vadd(*xn, vmul(d, 0.02 - cv)));
      }
      *wgt = vmul(vhad(w, tr), 3.0 / (tr.x + tr.y + tr.z));
      return 1;
    }
    v3 pd = v3_(sig_t[0] * tr.x, sig_t[1] * tr.y, sig_t[2] * tr.z);
    w = vmul(vhad(w, v3_(sig_s[0] * tr.x, sig_s[1] * tr.y,
                         sig_s[2] * tr.z)),
             3.0 / (pd.x + pd.y + pd.z + 1e-300));
    o = vadd(o, vmul(d, t));
    double z = 1 - 2 * rng_f(rng);
    double r = sqrt(tk_fmax(1 - z*z, 0));
    double phi = 2 * TK_PI * rng_f(rng);
    d = v3_(r * cos(phi), r * sin(phi), z);
  }
  return 0;
}
/* upstream dirt fx.z occlusion distance (render.ml
 * dirt_occlusion_t verbatim): nearest mesh/hair hit within r,
 * then the ground contact rule. Returns 1 + *t_out on hit. */
static TK_TARGET __attribute__((always_inline)) int tk_dirt_t(const tk_scene *s, v3 o, v3 d,
                               double r, double *t_out) {
  double best = r;
  int hit = 0, on_front = 0;
  double res[3] = {0, 0, 0};
  int prim = tk_intersect(s, o, d, r, res, 0);
  if (prim >= 0) {
    const double *tri = s->tri + (size_t)prim * TRI_STRIDE;
    double cx = tri[4]*tri[8] - tri[5]*tri[7];
    double cy = tri[5]*tri[6] - tri[3]*tri[8];
    double cz = tri[3]*tri[7] - tri[4]*tri[6];
    best = res[0]; hit = 1;
    on_front = cx*d.x + cy*d.y + cz*d.z < 0;
  }
  if (s->nhair > 0) {
    double ht, hu, hh; int hi;
    if (intersect_hair(s, o, d, best, &ht, &hi, &hu, &hh)) {
      best = ht; hit = 1; on_front = 0;
    }
  }
  if (s->ground_mi >= 0 && fabs(d.z) > 1e-12) {
    double t = (s->ground_z - o.z) / d.z;
    if (t > 1e-7
        && t < best * ((hit && on_front) ? 1 - 1e-7 : 1 + 1e-7)) {
      best = t; hit = 1;
    }
  }
  *t_out = best;
  return hit;
}
/* upstream 1.3.2 stored light (render.rt Ctx::spots) + worth():
 * first pass fills spots, second-pass diffuse paths end there.
 * Words: low 40 bits light sum, high bits count / place marks;
 * atomic adds make the sums order-independent. tk_exp is the
 * denoise exposure (Ctx::exp), set by the batch/meter wrappers. */
static _Atomic unsigned long long *tk_spots = NULL;
static int tk_spot_known = 0;
static double tk_spot_exp = 0;
static double tk_exp = 0;
#define TK_SPOT_N 131072
#define TK_SUMS ((1ULL << 40) - 1)
static TK_TARGET double tk_worth(v3 v, int bounce, int fur,
                                 tk_rng *rng) {
  double much = max_comp(v) * tk_exp * (fur ? 10.0 : 20.0);
  if ((bounce == 0 && !fur) || much >= 1.0 || tk_exp <= 0)
    return 1.0;
  return rng_f(rng) < much ? 1.0 / much : 0.0;
}
static TK_TARGET void tk_spot_at(v3 p, v3 ng, double far,
                                 long *idx, unsigned long long *mark) {
  double f = tk_fmax(far * 0.05, 1e-9);
  unsigned long long bits;
  memcpy(&bits, &f, 8);
  long e = (long)((bits >> 52) & 2047);
  unsigned long long kbits =
    (unsigned long long)(2046 - (e < 2045 ? e : 2045)) << 52;
  double k;
  memcpy(&k, &kbits, 8);
  unsigned long long h = (unsigned long long)e;
  double at[6] = { p.x * k + 0.371, ng.x * 1.4 + 0.5,
                   p.y * k + 0.371, ng.y * 1.4 + 0.5,
                   p.z * k + 0.371, ng.z * 1.4 + 0.5 };
  for (int i = 0; i < 6; i++) {
    h = (h ^ (unsigned long long)(long long)floor(at[i]))
        * 0x9E3779B97F4A7C15ULL;
    h ^= h >> 29;
  }
  *idx = (long)(h % TK_SPOT_N) * 3;
  *mark = h;
}
static TK_TARGET int tk_spot_light(long idx,
                                   unsigned long long mark, v3 *out) {
  unsigned long long a = tk_spots[idx], b = tk_spots[idx + 1],
                     c = tk_spots[idx + 2];
  unsigned long long n = a >> 40;
  if (n < (unsigned long long)tk_spot_known
      || (b & ~TK_SUMS) != (mark & ~TK_SUMS) * n
      || (c & ~TK_SUMS) != ((mark << 24) & ~TK_SUMS) * n)
    return 0;
  double f = 1.0 / ((double)n * 4096.0 * tk_spot_exp);
  *out = v3_((double)(a & TK_SUMS) * f, (double)(b & TK_SUMS) * f,
             (double)(c & TK_SUMS) * f);
  return 1;
}
static TK_TARGET void tk_spot_deposit(long idx,
                                      unsigned long long mark,
                                      v3 was, v3 by, v3 l) {
  double v[3] = { l.x - was.x, l.y - was.y, l.z - was.z };
  double bb[3] = { by.x, by.y, by.z };
  unsigned long long mk[3] = { 1ULL << 40, mark & ~TK_SUMS,
                               (mark << 24) & ~TK_SUMS };
  for (int i = 0; i < 3; i++) {
    double q = bb[i] == 0 ? 0
               : dclamp(v[i] / bb[i] * tk_spot_exp, 0, 4000);
    if (!isfinite(q)) q = 0;
    tk_spots[idx + i] += mk[i]
      + (unsigned long long)(q * 4096.0 + 0.5);
  }
}
static TK_TARGET void tk_trace(const tk_scene *s, v3 o, v3 d,
                               tk_rng *rng, double pix_angle,
                               int guide_want, double clamp_over,
                               double flake_t, tk_result *res) {
  double clampv = clamp_over >= 0 ? clamp_over
                                  : s->clamp_indirect;
  (void)guide_want; /* guide always traced, as upstream */
  int most = flake_t >= 0 && s->bounces > 1 ? 1 : s->bounces;
  v3 l = v3_(0,0,0), beta = v3_(1,1,1);
  double prev_pdf = 0;
  int after_opaque = 0;
  double blur = 0, travel = 0, seg_t = 0;
  int bounce = 0;
  res->guide_albedo = v3_(0,0,0);
  res->guide_normal = v3_(0,0,0);
  res->trace_far = -1;
  res->guide_fur = 0;
  int guide_open = 1, prev_fur = 0;
  v3 guide_tint = v3_(1, 1, 1); /* upstream guide tint */
  int passes = 0; /* upstream alpha pass-through cap */
  v3 sig_c = v3_(0, 0, 0); /* upstream sig medium */
  double sig_k = 0;
  /* upstream pend[4]/np/splits (round 19): reflection branches
   * split off at smooth dielectric surfaces along the camera's
   * specular chain, traced after the current path ends, LIFO.
   * Path-end sites below set alive=0 and continue; the outer
   * loop pops. Split test/weights at the transmission branch. */
  struct { v3 o, d, beta, sig_c; double sig_k; int bounce; }
    pend[4];
  int np = 0, splits = 0;
  int alive = 1;
  long note_idx = -1;
  unsigned long long note_mark = 0;
  v3 note_was = v3_(0, 0, 0), note_by = v3_(0, 0, 0);
  while (alive || np > 0) {
    if (!alive) {
      np--;
      o = pend[np].o; d = pend[np].d; beta = pend[np].beta;
      sig_c = pend[np].sig_c; sig_k = pend[np].sig_k;
      bounce = pend[np].bounce;
      prev_fur = 0; prev_pdf = 0; after_opaque = 0;
      blur = 0; guide_open = 0; alive = 1;
      passes = 0; seg_t = 0;
    }
    /* ground plane */
    double gt = 0; int has_ground = 0;
    if (s->ground_mi >= 0 && fabs(d.z) > 1e-12) {
      gt = (s->ground_z - o.z) / d.z;
      if (gt > 1e-9) has_ground = 1;
    }
    double hit_res[3] = {0,0,0};
    int prim = (flake_t >= 0 && bounce == 0) ? -1
               : tk_intersect(s, o, d, 1e30, hit_res, 0);
    double th;
    int surf = 0; /* 0 miss, 1 ground, 2 tri */
    v3 p, n, ng;
    int front = 1, mi = -1;
    double hu = 0, hv = 0;
    if (prim >= 0) {
      th = hit_res[0]; hu = hit_res[1]; hv = hit_res[2];
      surf = 2;
      const double *tri = s->tri + (size_t)prim * TRI_STRIDE;
      mi = (int)tri[18];
      p = v3_(o.x + d.x*th, o.y + d.y*th, o.z + d.z*th);
      v3 ng0 = v3_(tri[19], tri[20], tri[21]); /* precomputed */
      front = vdot(ng0, d) < 0;
      ng = front ? ng0 : vmul(ng0, -1);
      /* upstream intersect_scene interpolates in f64
         (n0*(1-u-v) + n1*u + n2*v, norm_in) */
      double w0 = 1 - hu - hv;
      v3 n0 = vnorm(v3_(tri[9]*w0 + tri[12]*hu + tri[15]*hv,
                        tri[10]*w0 + tri[13]*hu + tri[16]*hv,
                        tri[11]*w0 + tri[14]*hu + tri[17]*hv));
      n0 = round_normal(s, prim, hu, hv, n0);
      n = vdot(n0, ng) < 0 ? vmul(n0, -1) : n0;
      { double cv = -vdot(n, d);
        if (cv < 0.02) n = vnorm(vsub(n, vmul(d, 0.02 - cv))); }
    } else {
      th = 1e30;
      p = n = ng = v3_(0,0,0);
    }
    int hair_idx = -1;
    double hair_u = 0, hair_h = 0;
    if (s->nhair > 0 && !(flake_t >= 0 && bounce == 0)) {
      double ht, hu2, hh2; int hi;
      if (intersect_hair(s, o, d, th, &ht, &hi, &hu2, &hh2)) {
        const double *sg = s->hair + (size_t)hi * 32;
        th = ht; surf = 3; mi = -1; front = 0;
        hair_idx = hi; hair_u = hu2; hair_h = hh2;
        p = vadd(v3_(sg[0], sg[1], sg[2]),
                 vmul(v3_(sg[3], sg[4], sg[5]), hu2 * sg[6]));
        v3 w0 = v3_(sg[17], sg[18], sg[19]);
        v3 w1 = v3_(sg[20], sg[21], sg[22]);
        ng = vnorm(vadd(w0, vmul(vsub(w1, w0), hu2)));
        n = vnorm(vsub(vmul(ng, vdot(ng, d)), d));
      }
    }
    /* upstream ground contact: a part lying on the ground hides
     * it (front hit: ground must be nearer by 1e-7 relative);
     * a ray inside a standing part reaches the ground instead
     * of leaving below it (back hit: ground wins ties) */
    if (has_ground && gt > 1e-7
        && gt < th * ((surf != 0 && front) ? 1 - 1e-7
                                           : 1 + 1e-7)) {
      th = gt; surf = 1; mi = s->ground_mi;
      p = vadd(o, vmul(d, gt));
      front = d.z < 0;
      n = ng = v3_(0, 0, front ? 1 : -1);
    }
    if (flake_t >= 0 && bounce == 0) {
      th = flake_t; surf = 4; mi = -2; front = 0;
      p = vadd(o, vmul(d, th));
      n = ng = vmul(d, -1);
    }
    if (surf != 0) travel += th; /* upstream: miss adds 0 */
    if (sig_k > 0) {
      double e = sig_k * th;
      beta = vhad(beta, v3_(pow(sig_c.x, e), pow(sig_c.y, e),
                            pow(sig_c.z, e)));
    }
    /* fog, ground-blown snow and lit-fog halo (upstream) */
    if (s->world[19] > 0) {
      double od = murk(s->world[19], s->world[23], o, d,
                       tk_fmin(th, 1e6));
      if (s->air[1] > 0) od += sweep_od(s, o, d, th);
      double tr = exp(-od);
      if (s->air[2] != 0 && bounce == 0)
        l = vadd(l, vhad(beta, halo(s, o, d, th, rng)));
      v3 fc = (s->world[14] > 0 || s->air[2] != 0)
              ? sky(s->world,
                    vnorm(v3_(d.x, d.y, tk_fmax(d.z, 0.03))))
              : vmul(v3_(s->world[20], s->world[21],
                         s->world[22]), s->world[9]);
      l = vadd(l, vhad(beta, vmul(fc, 1 - tr)));
      beta = vmul(beta, tr);
      if (tr < 1e-4) { alive = 0; continue; }
    }
    /* studio sweep backdrop (upstream): soft glow behind the
       part on the ground, less of it seen after a diffuse
       bounce (blur > 0) than by the camera */
    /* surf == 1 is the ground itself (upstream
     * ground.is_some_and(mat == ground mat)); testing
     * mi == ground_mi alone also matched strand hits
     * (mi = -1) when there is no ground (ground_mi = -1),
     * adding the backdrop glow to every strand */
    if (surf == 1 && s->world[26] > 0) {
      double px = p.x - s->world[24], py = p.y - s->world[25];
      double r = sqrt(px*px + py*py) / s->world[26];
      double k = smooth_step(0.5, 3.25, r);
      double far = smooth_step(2.5, 12.0, r);
      v3 glow;
      if (s->world[27] == 0 && s->world[28] == 0
          && s->world[29] == 0)
        glow = v3_(0.55 + (s->world[3] - 0.55) * far,
                   0.55 + (s->world[4] - 0.55) * far,
                   0.55 + (s->world[5] - 0.55) * far);
      else
        glow = sky(s->world, vnorm(v3_(px, py, 0)));
      double k2 = blur > 0 ? 0.5 * k : k;
      double kk = k2 * s->world[9];
      l = vadd(l, vmul(vhad(beta, glow), kk));
      beta = vmul(beta, 1 - k);
    }
    /* area/sun lights hit by ray, MIS */
    for (int li = 0; li < s->nlight; li++) {
      const double *L = s->lights + (size_t)li * LIGHT_STRIDE;
      int kind = (int)L[0];
      if ((kind == 1 || kind == 0)
          && (bounce > 0 || ((int)L[16] & 1) != 0)
          && !(prev_pdf == 0 && after_opaque)) {
        double lt, lpdf, lglare;
        if (hit_light(L, o, d, th, seg_t, &lt, &lpdf, &lglare)) {
          double w = prev_pdf > 0
                     ? power_heuristic(prev_pdf, lpdf) : 1;
          l = acc3(l, beta.x * L[26] * lglare * w,
                   beta.y * L[27] * lglare * w,
                   beta.z * L[28] * lglare * w, bounce >= 2, clampv);
        }
      }
    }
    if (surf == 0) {
      /* upstream miss: guide albedo is tint * sky (unweighted),
       * guide normal -d; env light seen through glass after an
       * opaque vertex was counted by its shadow ray */
      v3 sk;
      if (s->ew > 0) {
        double fx, fy;
        env_pix(s, d, &fx, &fy);
        sk = env_le(s, fx, fy);
        int counted = prev_pdf == 0 && after_opaque;
        if (!counted) {
          double w = prev_pdf > 0
                     ? power_heuristic(prev_pdf,
                                       env_pdf(s, d, fx, fy))
                     : 1;
          l = acc3(l, beta.x*sk.x*w, beta.y*sk.y*w,
                   beta.z*sk.z*w, bounce >= 2, clampv);
        }
      } else {
        sk = vmul(sky(s->world, d),
                  s->world[26] > 0 && blur > 0 ? 0.5 : 1.0);
        l = acc3(l, beta.x*sk.x, beta.y*sk.y, beta.z*sk.z,
                 bounce >= 2, clampv);
      }
      if (guide_open) {
        res->guide_albedo = vhad(guide_tint, sk);
        res->guide_normal = vmul(d, -1);
        guide_open = 0;
      }
      if (bounce == 0) res->trace_far = 1e30;
      alive = 0;
      continue;
    }
    double fp = travel * pix_angle * (1 + 300 * blur);
    v3 surf_n = n; /* upstream s.n, for the n.ng fallback */
    v3 nn;
    tk_mat raw;
    if (surf == 4) {
      memset(&raw, 0, sizeof raw);
      double b0 = s->ew > 0 ? 1.0 : 2.5;
      raw.base = v3_(b0, b0, b0);
      raw.rough = s->air[8] != 0 ? 0.85 : 0.45;
      raw.ior = 1.55; raw.alpha = 1; raw.hd = 0; /* f0 */
      raw.cc_a = 0.0025; raw.asp = 1;
    } else if (surf == 3) {
      const double *sg = s->hair + (size_t)hair_idx * 32;
      v3 c0 = v3_(sg[9], sg[10], sg[11]);
      v3 c1 = v3_(sg[12], sg[13], sg[14]);
      v3 col = vadd(c0, vmul(vsub(c1, c0), hair_u));
      memset(&raw, 0, sizeof raw);
      raw.base = sg[15] != 0 ? bright3(col) : col;
      raw.rough = sg[16]; raw.ior = 1.55;
      raw.alpha = 1; /* upstream 1.3.2: no strand alpha cutout */
      raw.hd = 0; raw.cc_a = hair_h; raw.asp = 1; /* f0, cc_a = h */
    } else {
      raw = material_at(s, mi, surf == 2 ? prim : -1, p, n, d,
                        fp, hu, hv, &nn);
      n = nn;
      if (s->air[0] > 0) n = wet_mat(s, &raw, p, n);
    }
    double eps = 1e-5 * (1 + vlen(p));
    double alpha = dclamp(raw.alpha, 0, 1);
    if (alpha < 1 && (alpha <= 0 || rng_f(rng) >= alpha)) {
      if (passes >= 64) { alive = 0; continue; }
      passes++;
      seg_t += th + eps;
      o = vadd(p, vmul(d, eps)); /* pass through, not a bounce */
      continue;
    }
    if (bounce == 0 && res->trace_far < 0) res->trace_far = travel;
    /* upstream fur/most (round 20): a strand/flake hit grows
     * the bounce budget by one and marks fur for the next
     * vertex (its through lobe is already counted); any other
     * accepted hit clears fur. Alpha passes above do neither. */
    double strand_asp = prev_fur ? 0 : 1;
    if (surf == 3 || surf == 4) { most++; prev_fur = 1; }
    else prev_fur = 0;
    tk_mat m = raw;
    if (blur > 0 && raw.transmission <= 0) {
      /* upstream path regularisation: rough and (lam<2) cc_a
       * widen by blur; strand (surf 3) / flake (surf 4) cc_a
       * does not widen */
      m.rough = tk_fmax(raw.rough, blur);
      if (surf != 3 && surf != 4)
        m.cc_a = tk_fmax(raw.cc_a, blur * blur);
    }
    if (vdot(n, ng) < 0) n = surf_n; /* upstream n.ng fix */
    /* upstream dirt fx.z (render.rt:2525, render.ml verbatim):
     * one short cosine occlusion ray darkens/dulls hemmed-in
     * surface, bounces 0..1; both RNG draws whenever dirt>0.
     * Strand hits read their part's extra via hair slot 23. */
    {
      double dirt = 0, hh = 1;
      if (mi >= 0) {
        const double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
        dirt = ex[47]; hh = ex[9];
      } else if (surf == 3) {
        int hm = (int)s->hair[(size_t)hair_idx * 32 + 23];
        if (hm >= 0 && hm < s->nmat) {
          const double *ex = s->extras + (size_t)hm * EXTRA_STRIDE;
          dirt = ex[47]; hh = ex[9];
        }
      }
      if (dirt > 0 && bounce < 2) {
        double r = dclamp(hh * 0.5, 0.005, 0.2);
        double u1 = rng_f(rng), u2 = rng_f(rng);
        double t;
        if (tk_dirt_t(s, vadd(p, vmul(ng, eps)),
                      cosine_sample(n, u1, u2), r, &t)) {
          double k = tk_fmin(dirt * 2 * (1 - t / r), 1);
          m.base = v3_(m.base.x + (m.base.x * 0.3 - m.base.x) * k,
                       m.base.y + (m.base.y * 0.26 - m.base.y) * k,
                       m.base.z + (m.base.z * 0.2 - m.base.z) * k);
          m.rough = m.rough + (1 - m.rough) * k;
        }
      }
    }
    /* upstream guide: follow mirror-like bounces, tinted;
     * close at the first non-mirror hit (or bounce >= 3) */
    if (guide_open) {
      int mirror = (m.transmission > 0.5 || m.metallic > 0.5
                    || max_comp(m.base) < 0.03)
                   && m.rough < 0.15;
      if (!mirror || bounce >= 3) {
        res->guide_albedo = vhad(guide_tint, m.base);
        res->guide_normal = n;
        res->guide_fur = surf == 3 || surf == 4;
        guide_open = 0;
      }
    }
    /* emission, front only, MIS vs emitter sampling */
    if (max_comp(raw.emit) > 0 && front
        && !(prev_pdf == 0 && after_opaque)) {
      double w = 1;
      if (prev_pdf > 0 && s->emit_total > 0) {
        double dt = seg_t + th;
        double lpdf = lum3(raw_emit(s, mi)) * dt * dt
                      / (s->emit_total * tk_fmax(-vdot(ng, d), 1e-9));
        w = power_heuristic(prev_pdf, lpdf);
      }
      l = acc3(l, beta.x * raw.emit.x * w,
                  beta.y * raw.emit.y * w,
                  beta.z * raw.emit.z * w, bounce >= 2, clampv);
    }
    if (bounce >= most) { alive = 0; continue; }
    passes = 0;
    seg_t = 0;
    v3 wo = vmul(d, -1);
    if (surf == 4) {
      /* flake/drop: HG phase eval + mixture sample (render.ml) */
      if (guide_open)
        guide_tint = vhad(guide_tint,
          v3_(m.hd + (m.base.x - m.hd) * m.metallic,
              m.hd + (m.base.y - m.hd) * m.metallic,
              m.hd + (m.base.z - m.hd) * m.metallic));
      blur = 0.6;
      v3 po = vadd(p, vmul(ng, eps));
      { double *shares = alloca(sizeof(double)
                                 * (s->nlight ? s->nlight : 1));
        tk_picks pk; double many; int li;
        light_picks_init(s, &raw, NULL, 3, bounce, p, ng, wo,
                         rng, shares, &pk);
        while ((li = light_picks_next(&pk, &many)) >= 0) {
        const double *L = s->lights + (size_t)li * LIGHT_STRIDE;
        tk_ls ls;
        if (sample_light(L, p, rng, &ls)) {
          v3 f = vmul(m.base,
                      ahead_hg(-vdot(ls.wi, wo), m.rough));
          if (pk.few) f = vmul(f, many);
          if (max_comp(f) > 0) {
            v3 v0 = v3_(beta.x * f.x * ls.radiance.x,
                        beta.y * f.y * ls.radiance.y,
                        beta.z * f.z * ls.radiance.z);
            double more = tk_worth(
              pk.few ? v0 : vmul(v0, many), bounce, 1, rng);
            v3 tr = more > 0 ? tk_shadow(s, po, ls.wi, ls.dist)
                             : v3_(0, 0, 0);
            if (max_comp(tr) > 0) {
              v3 before = l;
              l = acc3(l, v0.x * tr.x * more,
                          v0.y * tr.y * more,
                          v0.z * tr.z * more,
                       bounce >= 1, clampv);
              if (pk.subset)
                l = v3_(before.x + (l.x - before.x) * many,
                        before.y + (l.y - before.y) * many,
                        before.z + (l.z - before.z) * many);
            }
          }
        }
        } }
      if (s->ew > 0) {
        v3 wi = env_sample(s, rng);
        v3 f = vmul(m.base,
                    ahead_hg(-vdot(wi, wo), m.rough));
        if (max_comp(f) > 0) {
          double fx, fy;
          env_pix(s, wi, &fx, &fy);
          double epdf = env_pdf(s, wi, fx, fy);
          v3 le = env_le(s, fx, fy);
          double w = epdf > 0 ? 1.0 / epdf : 0;
          v3 v0 = v3_(beta.x * f.x * le.x * w,
                      beta.y * f.y * le.y * w,
                      beta.z * f.z * le.z * w);
          double more = tk_worth(v0, bounce, 1, rng);
          v3 tr = more > 0 ? tk_shadow(s, po, wi, 1e30)
                           : v3_(0, 0, 0);
          if (max_comp(tr) > 0) {
            l = acc3(l, v0.x * tr.x * more,
                        v0.y * tr.y * more,
                        v0.z * tr.z * more,
                     bounce >= 1, clampv);
          }
        }
      }
      if (s->emit_total > 0) {
        v3 ewi, ele; double edist, epdf;
        if (sample_emitter(s, p, rng, &ewi, &edist, &ele,
                           &epdf)) {
          v3 f = vmul(m.base,
                      ahead_hg(-vdot(ewi, wo), m.rough));
          if (max_comp(f) > 0) {
            double w = 1.0 / epdf; /* pdf_opaque lam>1 = 0 */
            v3 v0 = v3_(beta.x * f.x * ele.x * w,
                        beta.y * f.y * ele.y * w,
                        beta.z * f.z * ele.z * w);
            double more = tk_worth(v0, bounce, 1, rng);
            v3 tr = more > 0 ? tk_shadow(s, po, ewi, edist)
                             : v3_(0, 0, 0);
            if (max_comp(tr) > 0) {
              l = acc3(l, v0.x * tr.x * more,
                          v0.y * tr.y * more,
                          v0.z * tr.z * more,
                       bounce >= 1, clampv);
            }
          }
        }
      }
      (void)rng_f(rng); /* upstream generic sample r draw */
      double u = rng_f(rng), v = rng_f(rng);
      double turn = 2 * TK_PI * rng_f(rng);
      double hg = 0.8, c;
      if (u < m.rough) {
        double ss = (1 - hg * hg) / (1 - hg + 2 * hg * v);
        c = (1 + hg * hg - ss * ss) / (2 * hg);
      } else c = 2 * v - 1;
      v3 t, b;
      onb_lanes(wo, &t, &b);
      double r = sqrt(tk_fmax(1 - c * c, 0));
      double ct = cos(turn), st = sin(turn);
      v3 wi = v3_(t.x * r * ct + b.x * r * st - wo.x * c,
                  t.y * r * ct + b.y * r * st - wo.y * c,
                  t.z * r * ct + b.z * r * st - wo.z * c);
      prev_pdf = 0;
      after_opaque = 1;
      o = po;
      d = wi;
      bounce++;
      if (bounce > 3) {
        double qq = dclamp(max_comp(beta), 0.05, 0.95);
        if (rng_f(rng) > qq) { alive = 0; continue; }
        beta = vmul(beta, 1.0 / qq);
      }
      { double bm = max_comp(beta);
        if (bm > 20) beta = vmul(beta, 20.0 / bm); }
      continue;
    }
    if (surf == 3) {
      if (guide_open)
        guide_tint = vhad(guide_tint,
          v3_(m.hd + (m.base.x - m.hd) * m.metallic,
              m.hd + (m.base.y - m.hd) * m.metallic,
              m.hd + (m.base.z - m.hd) * m.metallic));
      double asp = strand_asp;
      v3 po = vadd(p, vmul(ng, eps));
      { double *shares = alloca(sizeof(double)
                                 * (s->nlight ? s->nlight : 1));
        tk_picks pk; double many; int li;
        light_picks_init(s, &raw, NULL, 2, bounce, p, ng, wo,
                         rng, shares, &pk);
        while ((li = light_picks_next(&pk, &many)) >= 0) {
        const double *L = s->lights + (size_t)li * LIGHT_STRIDE;
        tk_ls ls;
        if (sample_light(L, p, rng, &ls)) {
          v3 dummy;
          v3 f = strand_bsdf(m.base, m.rough, ng, hair_h, asp,
                             wo, ls.wi, NULL, &dummy);
          if (pk.few) f = vmul(f, many);
          if (max_comp(f) > 0) {
            v3 v0 = v3_(beta.x * f.x * ls.radiance.x,
                        beta.y * f.y * ls.radiance.y,
                        beta.z * f.z * ls.radiance.z);
            double more = tk_worth(
              pk.few ? v0 : vmul(v0, many), bounce, 1, rng);
            v3 tr = more > 0 ? tk_shadow(s, po, ls.wi, ls.dist)
                             : v3_(0, 0, 0);
            if (max_comp(tr) > 0) {
              v3 before = l;
              l = acc3(l, v0.x * tr.x * more,
                          v0.y * tr.y * more,
                          v0.z * tr.z * more,
                       bounce >= 1, clampv);
              if (pk.subset)
                l = v3_(before.x + (l.x - before.x) * many,
                        before.y + (l.y - before.y) * many,
                        before.z + (l.z - before.z) * many);
            }
          }
        }
        } }
      if (s->ew > 0) {
        v3 wi = env_sample(s, rng);
        v3 dummy;
        v3 f = strand_bsdf(m.base, m.rough, ng, hair_h, asp,
                           wo, wi, NULL, &dummy);
        if (max_comp(f) > 0) {
          double fx, fy;
          env_pix(s, wi, &fx, &fy);
          double epdf = env_pdf(s, wi, fx, fy);
          v3 le = env_le(s, fx, fy);
          double w = epdf > 0 ? 1.0 / epdf : 0;
          v3 v0 = v3_(beta.x * f.x * le.x * w,
                      beta.y * f.y * le.y * w,
                      beta.z * f.z * le.z * w);
          double more = tk_worth(v0, bounce, 1, rng);
          v3 tr = more > 0 ? tk_shadow(s, po, wi, 1e30)
                           : v3_(0, 0, 0);
          if (max_comp(tr) > 0) {
            l = acc3(l, v0.x * tr.x * more,
                        v0.y * tr.y * more,
                        v0.z * tr.z * more,
                     bounce >= 1, clampv);
          }
        }
      }
      if (s->emit_total > 0) {
        v3 ewi, ele; double edist, epdf;
        if (sample_emitter(s, p, rng, &ewi, &edist, &ele,
                           &epdf)) {
          v3 dummy;
          v3 f = strand_bsdf(m.base, m.rough, ng, hair_h, asp,
                             wo, ewi, NULL, &dummy);
          if (max_comp(f) > 0) {
            double w = 1.0 / epdf; /* pdf_opaque lam>1 = 0 */
            v3 v0 = v3_(beta.x * f.x * ele.x * w,
                        beta.y * f.y * ele.y * w,
                        beta.z * f.z * ele.z * w);
            double more = tk_worth(v0, bounce, 1, rng);
            v3 tr = more > 0 ? tk_shadow(s, po, ewi, edist)
                             : v3_(0, 0, 0);
            if (max_comp(tr) > 0) {
              l = acc3(l, v0.x * tr.x * more,
                          v0.y * tr.y * more,
                          v0.z * tr.z * more,
                       bounce >= 1, clampv);
            }
          }
        }
      }
      (void)rng_f(rng); /* upstream generic sample r draw */
      blur = 0.6;
      v3 wi;
      v3 tint = strand_bsdf(m.base, m.rough, ng, hair_h, asp,
                            wo, wo, rng, &wi);
      beta = vhad(beta, tint);
      prev_pdf = 0;
      after_opaque = 1;
      o = po;
      d = wi;
      bounce++;
      if (bounce > 3) {
        double qq = dclamp(max_comp(beta), 0.05, 0.95);
        if (rng_f(rng) > qq) { alive = 0; continue; }
        beta = vmul(beta, 1.0 / qq);
      }
      { double bm = max_comp(beta);
        if (bm > 20) beta = vmul(beta, 20.0 / bm); }
      continue;
    }
    /* transmission: rough dielectric (render.ml verbatim,
       incl. RNG draw short-circuits) */
    if (m.transmission > 0
        && rng_f(rng) < m.transmission * (1 - m.metallic)) {
      /* rough/base are the dirtied m (blur never widens a
       * transmissive hit), render.ml verbatim */
      double a = m.rough * m.rough;
      int smooth = m.rough <= 0.03;
      double eta = front ? m.ior : 1.0 / m.ior;
      double tu1 = smooth ? 0 : rng_f(rng);
      v3 h = smooth ? n
                    : ggx_sample_vndf(n, wo, a, a,
                                      tu1, rng_f(rng));
      double cos_i = vdot(wo, h);
      /* upstream pend split: seen straight from the camera
       * through smooth glass, trace reflection and refraction
       * both, each Fresnel-weighted; the reflection branch
       * waits in pend, this path refracts. No RNG draws beyond
       * the transmission draw above (h is n when smooth). */
      if (!after_opaque && m.rough <= 0.03
          && splits < 3 && np < 4) {
        double f = fresnel_dielectric(tk_fmax(cos_i, 0), eta);
        if (f > 0 && f < 1) {
          v3 rd = vnorm(vsub(vmul(h, 2 * cos_i), wo));
          double k = 1.0 / eta;
          double c2 = 1 - k * k * (1 - cos_i * cos_i);
          if (vdot(rd, ng) > 0 && c2 >= 0) {
            v3 td = vnorm(vadd(vmul(wo, -k),
                               vmul(h, k * cos_i - sqrt(c2))));
            if (vdot(td, ng) < 0) {
              pend[np].o = vadd(p, vmul(rd, eps));
              pend[np].d = rd;
              pend[np].beta = vmul(beta, f);
              pend[np].sig_c = sig_c;
              pend[np].sig_k = sig_k;
              pend[np].bounce = bounce + 1;
              np++; splits++;
              beta = vmul(beta, (1 - f) / (eta * eta));
              tk_mat raw0 = mat_of(s, mi);
              if (front && !(raw0.depth > 0
                             && raw0.transmission > 0))
                beta = vhad(beta, m.base);
              if (front && raw0.depth > 0
                  && raw0.transmission > 0) {
                sig_c = v3_(tk_fmax(raw0.base.x, 1e-4),
                            tk_fmax(raw0.base.y, 1e-4),
                            tk_fmax(raw0.base.z, 1e-4));
                sig_k = 1.0 / raw0.depth;
              } else { sig_c = v3_(0, 0, 0); sig_k = 0; }
              if (front) guide_tint = vhad(guide_tint, m.base); /* upstream tint */
              d = td;
              o = vadd(p, vmul(d, eps));
              prev_pdf = 0;
              bounce++;
              continue;
            }
          }
        }
      }
      int refl = 0, ok = 0;
      v3 nd = d;
      for (int tries = 0; tries < 8 && !ok; tries++) {
        double k = 1.0 / eta;
        double c2 = 1 - k * k * (1 - cos_i * cos_i);
        refl = c2 < 0
               || rng_f(rng) < fresnel_dielectric(tk_fmax(cos_i, 0), eta);
        nd = refl ? vnorm(vsub(vmul(h, 2 * cos_i), wo))
                  : vnorm(vadd(vmul(wo, -k),
                               vmul(h, k * cos_i
                                       - sqrt(tk_fmax(c2, 0)))));
        if (refl == (vdot(nd, ng) > 0)
            && (smooth
                || rng_f(rng) < smith_g1(fabs(vdot(nd, n)), a)))
          ok = 1;
        else {
          double tu2 = smooth ? 0 : rng_f(rng);
          h = smooth ? n
                     : ggx_sample_vndf(n, wo, a, a,
                                       tu2, rng_f(rng));
          cos_i = vdot(wo, h);
        }
      }
      if (refl != (vdot(nd, ng) > 0)) { alive = 0; continue; }
      if (!refl) {
        beta = vmul(beta, 1.0 / (eta * eta));
        tk_mat raw0 = mat_of(s, mi);
        if (front && raw0.depth <= 0) beta = vhad(beta, m.base);
        if (front && raw0.depth > 0 && raw0.transmission > 0) {
          sig_c = v3_(tk_fmax(raw0.base.x, 1e-4),
                      tk_fmax(raw0.base.y, 1e-4),
                      tk_fmax(raw0.base.z, 1e-4));
          sig_k = 1.0 / raw0.depth;
        } else { sig_c = v3_(0, 0, 0); sig_k = 0; }
        if (front) guide_tint = vhad(guide_tint, m.base); /* upstream tint */
      }
      d = nd;
      o = vadd(p, vmul(d, eps));
      prev_pdf = 0;
      bounce++;
      continue;
    }
    /* upstream: a mirror hit still open for the guide tints
     * what lies behind it by lerp(f0, base, metallic) */
    if (guide_open)
      guide_tint = vhad(guide_tint,
        v3_(m.hd + (m.base.x - m.hd) * m.metallic,
          m.hd + (m.base.y - m.hd) * m.metallic,
          m.hd + (m.base.z - m.hd) * m.metallic));
    tk_bsdf bs;
    bsdf_prepare(&bs, &m, n, wo);
    double pd, ps, pc;
    lobe_probs(&bs, &pd, &ps, &pc);
    v3 po = vadd(p, vmul(ng, eps));
    /* SSS (upstream gate + walk + Lambert exit) */
    {
      const double *ex = s->extras + (size_t)mi * EXTRA_STRIDE;
      double sss = ex[39];
      double sss_rmax = tk_fmax(ex[43], tk_fmax(ex[44], ex[45]));
      if (sss > 0 && front && sss_rmax > travel * pix_angle * 4) {
        double sw = dclamp(sss, 0, 1) * (1 - m.metallic);
        if (rng_f(rng) < 0.5 * sw) {
          v3 alb = (ex[40] > 0 || ex[41] > 0 || ex[42] > 0)
                   ? v3_(ex[40], ex[41], ex[42]) : m.base;
          v3 xp, xng, xn, wgt;
          if (!sss_walk(s, ex, alb, p, ng, n, wo, m.ior, rng,
                        &xp, &xng, &xn, &wgt)) { alive = 0; continue; }
          beta = vmul(vhad(beta, wgt), 2);
          v3 xpo = vadd(xp, vmul(xng, 1e-5 * (1 + vlen(xp))));
          { double *shares = alloca(sizeof(double)
                                     * (s->nlight ? s->nlight : 1));
            tk_picks pk; double many; int li;
            light_picks_init(s, &m, NULL, 1, bounce, xp, xn, xn,
                             rng, shares, &pk);
            while ((li = light_picks_next(&pk, &many)) >= 0) {
            const double *L = s->lights + (size_t)li * LIGHT_STRIDE;
            tk_ls ls;
            if (sample_light(L, xp, rng, &ls)) {
              double nl = vdot(xn, ls.wi);
              if (nl > 0 && vdot(ls.wi, xng) > 0) {
                v3 v0 = vmul(vhad(beta, ls.radiance), nl / TK_PI);
                double more = tk_worth(vmul(v0, many), bounce, 0,
                                       rng);
                v3 tr = more > 0
                        ? tk_shadow(s, xpo, ls.wi, ls.dist)
                        : v3_(0, 0, 0);
                if (max_comp(tr) > 0) {
                  /* ls.pdf is a >0 marker for area lights;
                     inv_pdf carries 1/pdf (x glare), as generic */
                  double ratio = (nl / TK_PI) * ls.inv_pdf;
                  double f = more
                    * (ls.pdf > 0 ? 1.0 / (1.0 + ratio * ratio) : 1);
                  v3 before = l;
                  l = acc3(l, v0.x * tr.x * f,
                              v0.y * tr.y * f,
                              v0.z * tr.z * f,
                           bounce >= 1, clampv);
                  if (pk.subset)
                    l = v3_(before.x + (l.x - before.x) * many,
                            before.y + (l.y - before.y) * many,
                            before.z + (l.z - before.z) * many);
                }
              }
            }
            } }
          if (s->ew > 0) {
            v3 wi = env_sample(s, rng);
            double nl = vdot(xn, wi);
            if (nl > 0 && vdot(wi, xng) > 0) {
              double fx, fy;
              env_pix(s, wi, &fx, &fy);
              double epdf = env_pdf(s, wi, fx, fy);
              v3 le = env_le(s, fx, fy);
              v3 v0 = epdf > 0
                      ? vmul(vhad(beta, le), nl / TK_PI / epdf)
                      : v3_(0, 0, 0);
              double more = tk_worth(v0, bounce, 0, rng);
              v3 tr = more > 0 ? tk_shadow(s, xpo, wi, 1e30)
                               : v3_(0, 0, 0);
              if (max_comp(tr) > 0) {
                double f = more
                           * power_heuristic(epdf, nl / TK_PI);
                l = acc3(l, v0.x * tr.x * f,
                            v0.y * tr.y * f,
                            v0.z * tr.z * f,
                         bounce >= 1, clampv);
              }
            }
          }
          if (s->emit_total > 0) {
            v3 ewi, ele; double edist, epdf;
            if (sample_emitter(s, xp, rng, &ewi, &edist, &ele,
                               &epdf)) {
              double nl = vdot(xn, ewi);
              if (nl > 0 && vdot(ewi, xng) > 0) {
                v3 v0 = vmul(vhad(beta, ele), nl / TK_PI / epdf);
                double more = tk_worth(v0, bounce, 0, rng);
                v3 tr = more > 0 ? tk_shadow(s, xpo, ewi, edist)
                                 : v3_(0, 0, 0);
                if (max_comp(tr) > 0) {
                  double f = more
                             * power_heuristic(epdf, nl / TK_PI);
                  l = acc3(l, v0.x * tr.x * f,
                              v0.y * tr.y * f,
                              v0.z * tr.z * f,
                           bounce >= 1, clampv);
                }
              }
            }
          }
          /* upstream generic BSDF sample at lam=1 vertex */
          (void)rng_f(rng);
          blur = 0.6;
          double cu = rng_f(rng), cv = rng_f(rng);
          v3 wi = cosine_sample(xn, cu, cv);
          if (vdot(wi, xng) <= 0) { alive = 0; continue; }
          prev_pdf = vdot(xn, wi) / TK_PI;
          after_opaque = 1;
          o = xpo; d = wi; bounce++;
          if (bounce > 3) {
            double q = dclamp(max_comp(beta), 0.05, 0.95);
            if (rng_f(rng) > q) { alive = 0; continue; }
            beta = vmul(beta, 1.0 / q);
          }
          {
            double bm = max_comp(beta);
            if (bm > 20) beta = vmul(beta, 20.0 / bm);
          }
          continue;
        } else {
          m.base = vmul(m.base, 1 - sw);
          beta = vmul(beta, 1.0 / (1 - 0.5 * sw));
          bsdf_prepare(&bs, &m, n, wo);
          lobe_probs(&bs, &pd, &ps, &pc);
        }
      }
    }
    /* upstream 1.3.2 stored light */
    if (blur > 0 && th > res->trace_far * 0.15 && tk_spots) {
      long idx; unsigned long long mark;
      tk_spot_at(p, ng, th, &idx, &mark);
      v3 by = vhad(beta, vadd(m.base, v3_(0.04, 0.04, 0.04)));
      if (tk_spot_known == 0) {
        if (bounce == 1 && np == 0) {
          note_idx = idx; note_mark = mark;
          note_was = l; note_by = by;
        }
      } else {
        v3 v;
        if (tk_spot_light(idx, mark, &v)) {
          l = vadd(l, vhad(by, v));
          alive = 0; np = 0; continue;
        }
      }
    }
    /* direct lighting NEE + MIS */
    { double *shares = alloca(sizeof(double)
                               * (s->nlight ? s->nlight : 1));
      tk_picks pk; double many; int li;
      light_picks_init(s, &m, &bs, 0, bounce, p, n, wo,
                       rng, shares, &pk);
      while ((li = light_picks_next(&pk, &many)) >= 0) {
      const double *L = s->lights + (size_t)li * LIGHT_STRIDE;
      tk_ls ls;
      if (sample_light(L, p, rng, &ls) && vdot(ls.wi, ng) > 0) {
        v3 f, h; double spec_pdf, nl_;
        eval_opaque(&bs, n, wo, ls.wi, &f, &h, &spec_pdf, &nl_);
        if (max_comp(f) > 0) {
          v3 v0 = v3_((beta.x * f.x) * ls.radiance.x,
                      (beta.y * f.y) * ls.radiance.y,
                      (beta.z * f.z) * ls.radiance.z);
          double more = tk_worth(vmul(v0, many), bounce, 0, rng);
          v3 tr = more > 0 ? tk_shadow(s, po, ls.wi, ls.dist)
                           : v3_(0, 0, 0);
          if (max_comp(tr) > 0) {
            double w = more;
            if (ls.pdf > 0) {
              double ratio = pdf_opaque(nl_, n, wo, pd, ps, pc,
                                         h, spec_pdf, m.cc_a) * ls.inv_pdf;
              w = more / (1.0 + ratio * ratio);
            }
            v3 before = l;
            l = acc3(l, v0.x * tr.x * w,
                        v0.y * tr.y * w,
                        v0.z * tr.z * w,
                     bounce >= 1, clampv);
            if (pk.subset)
              l = v3_(before.x + (l.x - before.x) * many,
                      before.y + (l.y - before.y) * many,
                      before.z + (l.z - before.z) * many);
          }
        }
      }
      } }
    /* one env sample, MIS (upstream) */
    if (s->ew > 0) {
      v3 wi = env_sample(s, rng);
      if (vdot(wi, ng) > 0) {
        v3 f, h; double spec_pdf, nl_;
        eval_opaque(&bs, n, wo, wi, &f, &h, &spec_pdf, &nl_);
        if (max_comp(f) > 0) {
          double fx, fy;
          env_pix(s, wi, &fx, &fy);
          double epdf = env_pdf(s, wi, fx, fy);
          v3 le = env_le(s, fx, fy);
          v3 v0 = epdf > 0
                  ? v3_(((beta.x * f.x) * le.x) / epdf,
                        ((beta.y * f.y) * le.y) / epdf,
                        ((beta.z * f.z) * le.z) / epdf)
                  : v3_(0, 0, 0);
          double more = tk_worth(v0, bounce, 0, rng);
          v3 tr = more > 0 ? tk_shadow(s, po, wi, 1e30)
                           : v3_(0, 0, 0);
          if (max_comp(tr) > 0) {
            double w = more * power_heuristic(epdf,
                       pdf_opaque(nl_, n, wo, pd, ps, pc, h,
                                  spec_pdf, m.cc_a));
            l = acc3(l, v0.x * tr.x * w,
                        v0.y * tr.y * w,
                        v0.z * tr.z * w,
                     bounce >= 1, clampv);
          }
        }
      }
    }
    /* one emissive-triangle sample, MIS vs BSDF sampling */
    if (s->emit_total > 0) {
      v3 ewi, ele; double edist, epdf;
      if (sample_emitter(s, p, rng, &ewi, &edist, &ele, &epdf)
          && vdot(ewi, ng) > 0) {
        v3 f, h; double spec_pdf, nl_;
        eval_opaque(&bs, n, wo, ewi, &f, &h, &spec_pdf, &nl_);
        if (max_comp(f) > 0) {
          v3 v0 = v3_(((beta.x * f.x) * ele.x) / epdf,
                      ((beta.y * f.y) * ele.y) / epdf,
                      ((beta.z * f.z) * ele.z) / epdf);
          double more = tk_worth(v0, bounce, 0, rng);
          v3 tr = more > 0 ? tk_shadow(s, po, ewi, edist)
                           : v3_(0, 0, 0);
          if (max_comp(tr) > 0) {
            double w = more * power_heuristic(epdf,
                       pdf_opaque(nl_, n, wo, pd, ps, pc, h,
                                  spec_pdf, m.cc_a));
            l = acc3(l, v0.x * tr.x * w,
                        v0.y * tr.y * w,
                        v0.z * tr.z * w,
                     bounce >= 1, clampv);
          }
        }
      }
    }
    /* sample BSDF */
    double r = rng_f(rng);
    v3 wi;
    if (r < pd) {
      blur = 0.6;
      double cu1 = rng_f(rng);
      wi = cosine_sample(n, cu1, rng_f(rng));
    } else {
      double a = m.rough * m.rough;
      double gu1 = rng_f(rng);
      v3 h;
      if (r >= pd + ps) {
        h = ggx_sample_vndf(n, wo, m.cc_a, m.cc_a,
                            gu1, rng_f(rng));
      } else if (m.asp < 1) {
        /* upstream: brush frame, ax=a/asp clamped, ay=a*asp */
        v3 t, b;
        brush_frame(n, m.bt, &t, &b);
        h = ggx_sample_vndf_tb(n, t, b, wo,
                               tk_fmin(a / m.asp, 1), a * m.asp,
                               gu1, rng_f(rng));
      } else {
        h = ggx_sample_vndf(n, wo, a, a, gu1, rng_f(rng));
      }
      wi = vsub(vmul(h, 2 * vdot(wo, h)), wo); /* unit */
    }
    if (vdot(wi, ng) <= 0) { alive = 0; continue; }
    v3 f, h; double spec_pdf, nl_;
    eval_opaque(&bs, n, wo, wi, &f, &h, &spec_pdf, &nl_);
    double pdf = pdf_opaque(nl_, n, wo, pd, ps, pc, h, spec_pdf,
                            m.cc_a);
    if (pdf <= 1e-12) { alive = 0; continue; }
    double ipdf = 1.0 / pdf;
    beta = v3_(beta.x * (f.x * ipdf), beta.y * (f.y * ipdf),
               beta.z * (f.z * ipdf));
    prev_pdf = pdf;
    after_opaque = 1;
    o = po; d = wi;
    bounce++;
    if (bounce > 3) {
      double qq = dclamp(max_comp(beta), 0.05, 0.95);
      if (rng_f(rng) > qq) { alive = 0; continue; }
      beta = vmul(beta, 1.0 / qq);
    }
    double bm = max_comp(beta);
    if (bm > 20) beta = vmul(beta, 20.0 / bm);
  }
  if (note_idx >= 0 && tk_spots)
    tk_spot_deposit(note_idx, note_mark, note_was, note_by, l);
  res->l = l;
}

/* ------------------------------------------------------------ batch */
/* job floats: eye3 fwd3 right3 up3 tan_half aspect pix_angle
 * guide_flag. dims: [w h spp seed]. ys: row indices. out:
 * render.ml rd_data layout, 12 floats/pixel for rows ys.
 * Per-pixel seeds/jitter/accumulation mirror render() exactly. */
static TK_TARGET void tk_batch_rows(const tk_scene *s,
                                    const double job[23],
                                    const long *ys, long nrows,
                                    long w, long h, long spp,
                                    uint64_t seed, int want_fall,
                                    int guide_want, double *out,
                                    float *far, int pass,
                                    long some, const long *counts);
CAMLprim value caml_trace_batch(value handle_v, value job_v,
                                value out_v, value dims_v,
                                value ys_v, value far_v) {
  CAMLparam5(handle_v, job_v, out_v, dims_v, ys_v);
  CAMLxparam1(far_v);
  if (!tk_caps()) CAMLreturn(Val_bool(0));
  const tk_scene *s = tk_scene_of(Long_val(handle_v));
  if (!s) CAMLreturn(Val_bool(0));
  long w = Long_val(Field(dims_v, 0)), h = Long_val(Field(dims_v, 1));
  long spp = Long_val(Field(dims_v, 2)), seed = Long_val(Field(dims_v, 3));
  long moment = Wosize_val(dims_v) > 4 ? Long_val(Field(dims_v, 4)) : 0;
  uint64_t seed64 = (uint64_t)(int64_t)seed
    + (uint64_t)moment * 0x5851F42D4C957F2DULL;
  long nrows = Wosize_val(ys_v);
  if (Wosize_val(job_v) < 23)
    caml_invalid_argument("trace_batch: arrays too small");
  double job[23];
  for (int i = 0; i < 23; i++) job[i] = Double_field(job_v, i);
  /* job[20] ortho_h (0 = perspective), job[21] clear
   * (transparent), job[22] part (moment colour weighting);
   * clear rows carry a 13th coverage float per pixel */
  long stride = job[21] != 0 ? 13 : 12;
  if (Wosize_val(out_v) < (mlsize_t)(nrows * w * stride))
    caml_invalid_argument("trace_batch: arrays too small");
  int want_fall = job[19] != 0;
  if (want_fall &&
      caml_string_length(far_v) < (size_t)(nrows * w * spp * 4))
    caml_invalid_argument("trace_batch: far too small");
  int guide_want = job[15] != 0;
  long *ys = tk_xalloc(sizeof(long) * (nrows ? nrows : 1));
  for (long i = 0; i < nrows; i++) ys[i] = Long_val(Field(ys_v, i));
  /* thread-local grow-only out buffer: row threads reuse it
   * across renders instead of malloc/munmap per chunk */
  static __thread double *out_cache = NULL;
  static __thread size_t out_cache_n = 0;
  size_t out_need = (size_t)(nrows * w * stride + 1);
  if (out_cache_n < out_need) {
    free(out_cache);
    out_cache = tk_xalloc_raw(sizeof(double) * out_need);
    out_cache_n = out_need;
  }
  double *out = out_cache;
  /* compute on C copies with the runtime lock released, so
   * render.ml row threads run truly in parallel (scene is
   * read-only; out/job/ys are C-owned here) */
  static __thread float *far_cache = NULL;
  static __thread size_t far_cache_n = 0;
  size_t far_need = want_fall ? (size_t)(nrows * w * spp + 1) : 1;
  if (far_cache_n < far_need) {
    free(far_cache);
    far_cache = tk_xalloc_raw(sizeof(float) * far_need);
    far_cache_n = far_need;
  }
  float *far = far_cache;
  caml_release_runtime_system();
  tk_batch_rows(s, job, ys, nrows, w, h, spp, seed64, want_fall,
                guide_want, out, far, 0, 0, NULL);
  caml_acquire_runtime_system();
  if (want_fall)
    memcpy(Bytes_val(far_v), far,
           sizeof(float) * (size_t)(nrows * w * spp));
  memcpy(&Double_field(out_v, 0), out,
         sizeof(double) * (size_t)(nrows * w * stride));
  free(ys); /* out stays in the thread-local cache */
  CAMLreturn(Val_bool(1));
}
/* AVX2-target row loop (caps checked by the wrapper): previously
 * baseline x86-64, so per-sample helper calls could not inline. */
static TK_TARGET void tk_batch_rows(const tk_scene *s,
                                    const double job[23],
                                    const long *ys, long nrows,
                                    long w, long h, long spp,
                                    uint64_t seed, int want_fall,
                                    int guide_want, double *out,
                                    float *far, int pass,
                                    long some, const long *counts) {
  /* pass 1/2 = upstream 1.3.2 two-pass: raw 14-float sums out
   * (ac3 l2 aa3 l2 an3 l2 hits furry), pass 2 continues the
   * prefilled sums with per-pixel extra counts */
  tk_exp = job[18];
  v3 eye = v3_(job[0], job[1], job[2]);
  v3 fwd = v3_(job[3], job[4], job[5]);
  v3 right = v3_(job[6], job[7], job[8]);
  v3 up = v3_(job[9], job[10], job[11]);
  double tan_half = job[12], aspect = job[13], pix_angle = job[14];
  double inv_w = 1.0 / (double)w, inv_h = 1.0 / (double)h;
  double aperture = job[16], focus = job[17], expv = job[18];
  double ortho_h = job[20];
  int clear = job[21] != 0, part_flag = job[22] != 0;
  long stride = pass > 0 ? 14 : clear ? 13 : 12;
  for (long ri = 0; ri < nrows; ri++) {
    long y = ys[ri];
    /* upstream render_row: blocks of 8 pixels share a sample
       goal -- spp/4, then spp/2, then spp -- stopping when the
       block roughness is under the least threshold */
    for (long from = 0; from < w; from += 8) {
      long to = from + 8 < w ? from + 8 : w;
      long bw = to - from;
      double ac[8][3] = {{0}}, aa[8][3] = {{0}}, an[8][3] = {{0}};
      double l2[8][3] = {{0}};
      long furry[8] = {0};
      long hits[8] = {0};
      tk_rng rngs[8];
      for (long i = 0; i < bw; i++)
        rng_init(&rngs[i],
                 (seed * 0x9E3779B97F4A7C15ULL)
                   ^ (uint64_t)(y * w + from + i),
                 (uint64_t)(y * w + from + i + 1));
      long n = pass == 2 ? some : 0;
      if (pass == 2)
        for (long i = 0; i < bw; i++) {
          const double *src = out + (ri * w + from + i) * 14;
          ac[i][0] = src[0]; ac[i][1] = src[1]; ac[i][2] = src[2];
          l2[i][0] = src[3];
          aa[i][0] = src[4]; aa[i][1] = src[5]; aa[i][2] = src[6];
          l2[i][1] = src[7];
          an[i][0] = src[8]; an[i][1] = src[9]; an[i][2] = src[10];
          l2[i][2] = src[11];
          hits[i] = (long)src[12]; furry[i] = (long)src[13];
        }
      long goal = pass == 1 ? some
                  : pass == 2 ? some
                  : (want_fall || spp < 16 || expv <= 0)
                    ? spp : spp / 4;
      double least = 0.003;
      for (;;) {
        double k = expv / (double)goal;
        double rough = 0;
        for (long i = 0; i < bw; i++) {
          long x = from + i;
          tk_rng *rng = &rngs[i];
          long pgoal = pass == 2
                       ? some + counts[y * w + x] : goal;
          for (long si = n; si < pgoal; si++) {
            rng_start(rng, (int)si);
            double jx = rng_f(rng), jy = rng_f(rng);
            v3 d, o;
            if (ortho_h > 0) {
              /* upstream Cam::ray ortho: origin across the
               * frame, direction fwd; no lens disc */
              double px = ((double)x + jx) / (double)w * 2 - 1;
              double py = 1 - ((double)y + jy) / (double)h * 2;
              o = vadd(vadd(eye, vmul(right, px * ortho_h * aspect)),
                       vmul(up, py * ortho_h));
              d = fwd;
            } else {
            double u = (2 * ((double)x + jx) * inv_w - 1)
                       * aspect * tan_half;
            double v = (1 - 2 * ((double)y + jy) * inv_h) * tan_half;
            /* upstream cam.ray is f64; the f32 cast moved
             * silhouettes/shadow edges sub-pixel */
            double dx = fwd.x + right.x*u + up.x*v;
            double dy = fwd.y + right.y*u + up.y*v;
            double dz = fwd.z + right.z*u + up.z*v;
            double il = 1.0 / sqrt(dx*dx + dy*dy + dz*dz);
            d = v3_(dx * il, dy * il, dz * il);
            o = eye;
            if (aperture > 0) {
              v3 fp = vadd(eye, vmul(d, focus / vdot(d, fwd)));
              double r = aperture * 0.5 * sqrt(rng_f(rng));
              double phi = 2 * TK_PI * rng_f(rng);
              o = vadd(vadd(eye, vmul(right, r * cos(phi))),
                       vmul(up, r * sin(phi)));
              d = vnorm(vsub(fp, o));
            }
            }
            tk_result res;
            tk_trace(s, o, d, rng, pix_angle, guide_want, -1, -1, &res);
            if (res.guide_fur) furry[i]++;
            if (want_fall)
              far[(ri * w + x) * spp + si] = (float)(
                res.trace_far < 0 ? 1e30
                                  : res.trace_far * vdot(d, fwd));
            /* upstream sample(): transparent camera rays that
             * miss count for alpha only (straight alpha: the
             * colour is the mean of the rays that hit);
             * non-finite samples count as black */
            if (!(clear && res.trace_far > 1e29)) {
              v3 ll = (isfinite(res.l.x) && isfinite(res.l.y)
                       && isfinite(res.l.z)) ? res.l : v3_(0,0,0);
              v3 ga = guide_want ? res.guide_albedo : v3_(0,0,0);
              v3 gn = guide_want ? res.guide_normal : v3_(0,0,0);
              if (!(isfinite(ga.x) && isfinite(ga.y)
                    && isfinite(ga.z))) ga = v3_(0,0,0);
              if (!(isfinite(gn.x) && isfinite(gn.y)
                    && isfinite(gn.z))) gn = v3_(0,0,0);
              ac[i][0] += ll.x; ac[i][1] += ll.y;
              ac[i][2] += ll.z;
              l2[i][0] += ll.x*ll.x + ll.y*ll.y + ll.z*ll.z;
              aa[i][0] += ga.x; aa[i][1] += ga.y; aa[i][2] += ga.z;
              an[i][0] += gn.x; an[i][1] += gn.y; an[i][2] += gn.z;
              l2[i][1] += ga.x*ga.x + ga.y*ga.y + ga.z*ga.z;
              l2[i][2] += gn.x*gn.x + gn.y*gn.y + gn.z*gn.z;
              hits[i]++;
            }
          }
          double mx = ac[i][0] * k, my = ac[i][1] * k,
                 mz = ac[i][2] * k;
          double m = mx*mx + my*my + mz*mz;
          double part = (double)hits[i] / (double)goal;
          rough += part * (1 - part)
                   + (l2[i][0] * k * expv - m) / (sqrt(m) + 0.05);
        }
        n = goal;
        if (pass > 0) break;
        if (n >= spp || rough < least * (double)bw) break;
        goal = least > 0.01 ? spp : spp / 2;
        least = 0.015;
      }
      for (long i = 0; i < bw; i++) {
        if (pass > 0) {
          double *dst = out + (ri * w + from + i) * 14;
          dst[0] = ac[i][0]; dst[1] = ac[i][1]; dst[2] = ac[i][2];
          dst[3] = l2[i][0];
          dst[4] = aa[i][0]; dst[5] = aa[i][1]; dst[6] = aa[i][2];
          dst[7] = l2[i][1];
          dst[8] = an[i][0]; dst[9] = an[i][1]; dst[10] = an[i][2];
          dst[11] = l2[i][2];
          dst[12] = (double)hits[i]; dst[13] = (double)furry[i];
          continue;
        }
        /* upstream render_row: inv over hits, coverage part,
         * moment colours weighed by part (Ctx::part) */
        double inv = 1.0 / (double)(hits[i] > 1 ? hits[i] : 1);
        double part = (double)hits[i] / (double)n;
        double cf = part_flag ? part : 1;
        v3 col = v3_(ac[i][0]*inv, ac[i][1]*inv, ac[i][2]*inv);
        v3 alb = v3_(aa[i][0]*inv, aa[i][1]*inv, aa[i][2]*inv);
        v3 nrm = v3_(an[i][0]*inv, an[i][1]*inv, an[i][2]*inv);
        double *dst = out + (ri * w + from + i) * stride;
        dst[0] = col.x * cf; dst[1] = col.y * cf;
        dst[2] = col.z * cf;
        dst[3] = tk_fmax(l2[i][0] * inv - vlen2(col), 0) * inv
                 * (1 - 0.7 * inv * (double)furry[i]) * cf * cf;
        dst[4] = alb.x * cf; dst[5] = alb.y * cf;
        dst[6] = alb.z * cf;
        dst[7] = nrm.x * cf; dst[8] = nrm.y * cf;
        dst[9] = nrm.z * cf;
        dst[10] = tk_fmax(l2[i][1] * inv - vlen2(alb), 0) * inv
                  * cf * cf;
        dst[11] = tk_fmax(l2[i][2] * inv - vlen2(nrm), 0) * inv
                  * cf * cf;
        if (clear) dst[12] = part;
      }
    }
  }
}

CAMLprim value caml_trace_batch_bc(value *argv, int argn) {
  (void)argn;
  return caml_trace_batch(argv[0], argv[1], argv[2], argv[3],
                          argv[4], argv[5]);
}

/* upstream 1.3.2 stored light: shared atomic table across the
 * row threads of one render (render.ml drives the two passes) */
CAMLprim value caml_trace_spots_init(value exp_v) {
  CAMLparam1(exp_v);
  if (!tk_spots)
    tk_spots = calloc((size_t)TK_SPOT_N * 3,
                      sizeof(unsigned long long));
  else
    memset(tk_spots, 0,
           (size_t)TK_SPOT_N * 3 * sizeof(unsigned long long));
  tk_spot_exp = Double_val(exp_v);
  tk_spot_known = 0;
  CAMLreturn(Val_unit);
}
CAMLprim value caml_trace_spots_use(value known_v) {
  CAMLparam1(known_v);
  tk_spot_known = Int_val(known_v);
  long hits = 0;
  if (tk_spots)
    for (long i = 0; i < TK_SPOT_N; i++) {
      unsigned long long n = tk_spots[i * 3] >> 40;
      if (n >= (unsigned long long)tk_spot_known) hits += (long)n;
    }
  CAMLreturn(Val_long(hits));
}
CAMLprim value caml_trace_set_exp(value exp_v) {
  CAMLparam1(exp_v);
  tk_exp = Double_val(exp_v);
  CAMLreturn(Val_unit);
}
CAMLprim value caml_trace_spots_clear(value unit) {
  CAMLparam1(unit);
  free(tk_spots);
  tk_spots = NULL;
  tk_spot_known = 0;
  CAMLreturn(Val_unit);
}

/* two-pass rows: ints [w h spp seed moment pass some], counts
 * full-image extra samples, data raw 14-float rows in/out */
CAMLprim value caml_trace_batch_ex(value handle_v, value job_v,
                                   value out_v, value ints_v,
                                   value ys_v, value counts_v) {
  CAMLparam5(handle_v, job_v, out_v, ints_v, ys_v);
  CAMLxparam1(counts_v);
  if (!tk_caps()) CAMLreturn(Val_bool(0));
  const tk_scene *s = tk_scene_of(Long_val(handle_v));
  if (!s) CAMLreturn(Val_bool(0));
  long w = Long_val(Field(ints_v, 0));
  long h = Long_val(Field(ints_v, 1));
  long spp = Long_val(Field(ints_v, 2));
  long seed = Long_val(Field(ints_v, 3));
  long moment = Long_val(Field(ints_v, 4));
  long pass = Long_val(Field(ints_v, 5));
  long some = Long_val(Field(ints_v, 6));
  uint64_t seed64 = (uint64_t)(int64_t)seed
    + (uint64_t)moment * 0x5851F42D4C957F2DULL;
  long nrows = Wosize_val(ys_v);
  if (Wosize_val(job_v) < 23
      || Wosize_val(out_v) < (mlsize_t)(nrows * w * 14)
      || Wosize_val(counts_v) < (mlsize_t)(w * h))
    caml_invalid_argument("trace_batch_ex: arrays too small");
  double job[23];
  for (int i = 0; i < 23; i++) job[i] = Double_field(job_v, i);
  int guide_want = job[15] != 0;
  long *ys = tk_xalloc(sizeof(long) * (nrows ? nrows : 1));
  for (long i = 0; i < nrows; i++) ys[i] = Long_val(Field(ys_v, i));
  long *counts = tk_xalloc(sizeof(long) * (size_t)(w * h));
  for (long i = 0; i < w * h; i++)
    counts[i] = Long_val(Field(counts_v, i));
  double *out = tk_xalloc(sizeof(double)
                          * (size_t)(nrows * w * 14 + 1));
  if (pass == 2)
    memcpy(out, &Double_field(out_v, 0),
           sizeof(double) * (size_t)(nrows * w * 14));
  caml_release_runtime_system();
  tk_batch_rows(s, job, ys, nrows, w, h, spp, seed64, 0,
                guide_want, out, NULL, (int)pass, some, counts);
  caml_acquire_runtime_system();
  memcpy(&Double_field(out_v, 0), out,
         sizeof(double) * (size_t)(nrows * w * 14));
  free(ys); free(counts); free(out);
  CAMLreturn(Val_bool(1));
}
CAMLprim value caml_trace_batch_ex_bc(value *argv, int argn) {
  (void)argn;
  return caml_trace_batch_ex(argv[0], argv[1], argv[2], argv[3],
                             argv[4], argv[5]);
}

/* io floats in: o3 d3 pix_angle guide_flag; out: l3 guide_alb3
 * guide_nrm3 trace_far (indices 8..17). rng int array [lo31 hi]
 * in/out, split of the Int64 state. */

/* Exposure metering rows (render.ml meter_level): 30-row quick
 * render, spp=4, per-pixel min(mean luminance, 4).  Arithmetic
 * replicates the OCaml loop expression for expression (f64 ray
 * direction via Math.norm, u/v with division, lum weights), so
 * the metered level -- and therefore exposure gain and every
 * pixel -- is bit-identical; only the per-sample OCaml<->C
 * crossing and OCaml thread fan-out go away (~27 ms on snow).
 * params: eye3 fwd3 right3 up3 tan_half aspect pix_angle
 * ortho_h aperture focus clear (upstream sample() through
 * the lens; transparent meters hit rays only)
 * dims: mw mh nworkers seed; vals: mw*mh out. */
typedef struct {
  const tk_scene *s;
  v3 eye, fwd, right, up;
  double tan_half, aspect, pix, ortho_h, aperture, focus;
  int clear;
  long mw, mh, nt, seed;
  double *vals;
  long tid;
} meter_args;
static TK_TARGET void meter_rows(meter_args *a) {
  for (long y = a->tid; y < a->mh; y += a->nt) {
    for (long x = 0; x < a->mw; x++) {
      long at = y * a->mw + x;
      tk_rng rng;
      rng_init(&rng,
               ((uint64_t)(int64_t)a->seed
                * 0x9E3779B97F4A7C15ULL) ^ (uint64_t)at,
               (uint64_t)(at + 1));
      double psum = 0;
      long hits = 0;
      for (int si = 0; si < 4; si++) {
        rng_start(&rng, si);
        double jx = rng_f(&rng), jy = rng_f(&rng);
        v3 o = a->eye, d;
        if (a->ortho_h > 0) {
          double px = ((double)x + jx) / (double)a->mw * 2 - 1;
          double py = 1 - ((double)y + jy) / (double)a->mh * 2;
          o = vadd(vadd(a->eye,
                        vmul(a->right, px * a->ortho_h * a->aspect)),
                   vmul(a->up, py * a->ortho_h));
          d = a->fwd;
        } else {
          double u = (2.0 * (((double)x + jx) / (double)a->mw)
                      - 1.0) * a->aspect * a->tan_half;
          double v = (1.0 - 2.0 * (((double)y + jy)
                                   / (double)a->mh)) * a->tan_half;
          v3 d0 = vadd(vadd(a->fwd, vmul(a->right, u)),
                       vmul(a->up, v));
          double l = vlen(d0);
          d = l > 1e-300 ? vmul(d0, 1.0 / l) : v3_(0, 0, 1);
          if (a->aperture > 0) {
            v3 fp = vadd(a->eye,
                         vmul(d, a->focus / vdot(d, a->fwd)));
            double r = a->aperture * 0.5 * sqrt(rng_f(&rng));
            double phi = 2 * TK_PI * rng_f(&rng);
            o = vadd(vadd(a->eye, vmul(a->right, r * cos(phi))),
                     vmul(a->up, r * sin(phi)));
            d = vnorm(vsub(fp, o));
          }
        }
        tk_result res;
        tk_trace(a->s, o, d, &rng, a->pix, 0, -1, -1, &res);
        if (!(a->clear && res.trace_far > 1e29)) {
          v3 ll = (isfinite(res.l.x) && isfinite(res.l.y)
                   && isfinite(res.l.z)) ? res.l : v3_(0,0,0);
          psum += 0.2126 * ll.x + 0.7152 * ll.y
                + 0.0722 * ll.z;
          hits++;
        }
      }
      double m = psum / (double)(hits > 1 ? hits : 1);
      a->vals[at] = m < 4.0 ? m : 4.0;
    }
  }
}
static void *meter_worker(void *p) {
  meter_rows((meter_args *)p);
  return NULL;
}
CAMLprim value caml_trace_meter(value handle_v, value params_v,
                                value dims_v, value vals_v) {
  CAMLparam4(handle_v, params_v, dims_v, vals_v);
  if (!tk_caps()) CAMLreturn(Val_bool(0));
  const tk_scene *s = tk_scene_of(Long_val(handle_v));
  if (!s) CAMLreturn(Val_bool(0));
  long mw = Long_val(Field(dims_v, 0));
  long mh = Long_val(Field(dims_v, 1));
  long nt = Long_val(Field(dims_v, 2));
  if (nt < 1) nt = 1;
  if (nt > 64) nt = 64;
  if (Wosize_val(params_v) < 19
      || Wosize_val(vals_v) < (mlsize_t)(mw * mh))
    caml_invalid_argument("trace_meter: arrays too small");
  meter_args base;
  base.s = s;
  base.eye = v3_(Double_field(params_v,0), Double_field(params_v,1),
                 Double_field(params_v,2));
  base.fwd = v3_(Double_field(params_v,3), Double_field(params_v,4),
                 Double_field(params_v,5));
  base.right = v3_(Double_field(params_v,6),
                   Double_field(params_v,7),
                   Double_field(params_v,8));
  base.up = v3_(Double_field(params_v,9), Double_field(params_v,10),
                Double_field(params_v,11));
  base.tan_half = Double_field(params_v, 12);
  base.aspect = Double_field(params_v, 13);
  base.pix = Double_field(params_v, 14);
  base.ortho_h = Double_field(params_v, 15);
  base.aperture = Double_field(params_v, 16);
  base.focus = Double_field(params_v, 17);
  base.clear = Double_field(params_v, 18) != 0;
  base.mw = mw; base.mh = mh; base.nt = nt;
  base.seed = Long_val(Field(dims_v, 3));
  base.vals = &Double_field(vals_v, 0);
  base.tid = 0;
  tk_exp = 1.0; /* upstream meter Ctx exp */
  caml_release_runtime_system();
  if (nt <= 1) {
    meter_rows(&base);
  } else {
    pthread_t th[64]; meter_args args[64]; int spawned[64] = {0};
    for (long t = 0; t < nt; t++) {
      args[t] = base; args[t].tid = t;
      if (pthread_create(&th[t], NULL, meter_worker, &args[t]) == 0)
        spawned[t] = 1;
      else meter_rows(&args[t]);
    }
    for (long t = 0; t < nt; t++)
      if (spawned[t]) pthread_join(th[t], NULL);
  }
  caml_acquire_runtime_system();
  CAMLreturn(Val_bool(1));
}
CAMLprim value caml_trace_one(value handle_v, value io_v,
                              value rng_v) {
  CAMLparam3(handle_v, io_v, rng_v);
  if (!tk_caps()) CAMLreturn(Val_bool(0));
  const tk_scene *s = tk_scene_of(Long_val(handle_v));
  if (!s) CAMLreturn(Val_bool(0));
  if (Wosize_val(io_v) < 21 || Wosize_val(rng_v) < 23)
    caml_invalid_argument("trace_one: arrays too small");
  v3 o = v3_(Double_field(io_v,0), Double_field(io_v,1),
             Double_field(io_v,2));
  v3 d = v3_(Double_field(io_v,3), Double_field(io_v,4),
             Double_field(io_v,5));
  double pix_angle = Double_field(io_v, 6);
  int guide_want = Double_field(io_v, 7) != 0;
  tk_rng rng;
  rng.state = (uint64_t)(uint32_t)Long_val(Field(rng_v, 0))
              | ((uint64_t)(uint32_t)Long_val(Field(rng_v, 1)) << 32);
  rng.inc = (uint64_t)(uint32_t)Long_val(Field(rng_v, 2))
            | ((uint64_t)(uint32_t)Long_val(Field(rng_v, 3)) << 32);
  rng.key = (uint32_t)Long_val(Field(rng_v, 4));
  rng.idx = (uint32_t)Long_val(Field(rng_v, 5));
  rng.dim = (int)Long_val(Field(rng_v, 6));
  rng_seeds_from_key(&rng);
  for (int i = 0; i < 16; i++)
    rng.now[i] = (uint32_t)Long_val(Field(rng_v, 7 + i));
  double clampv = Double_field(io_v, 19);
  double flakev = Double_field(io_v, 20);
  tk_result res;
  /* scene is read-only; release so metering threads run parallel
   * (caller owns io/rng arrays, copied above) */
  caml_release_runtime_system();
  tk_trace(s, o, d, &rng, pix_angle, guide_want,
           clampv, flakev, &res);
  caml_acquire_runtime_system();
  Store_double_field(io_v, 8, res.l.x);
  Store_double_field(io_v, 9, res.l.y);
  Store_double_field(io_v, 10, res.l.z);
  Store_double_field(io_v, 11, res.guide_albedo.x);
  Store_double_field(io_v, 12, res.guide_albedo.y);
  Store_double_field(io_v, 13, res.guide_albedo.z);
  Store_double_field(io_v, 14, res.guide_normal.x);
  Store_double_field(io_v, 15, res.guide_normal.y);
  Store_double_field(io_v, 16, res.guide_normal.z);
  Store_double_field(io_v, 17, res.trace_far);
  Store_double_field(io_v, 18, res.guide_fur ? 1 : 0);
  Store_field(rng_v, 0, Val_long((long)(uint32_t)rng.state));
  Store_field(rng_v, 1, Val_long((long)(uint32_t)(rng.state >> 32)));
  Store_field(rng_v, 6, Val_long(rng.dim));
  for (int i = 0; i < 16; i++)
    Store_field(rng_v, 7 + i, Val_long((long)rng.now[i]));
  CAMLreturn(Val_bool(1));
}

/* ------------------------------------------- assemble + tonemap */
/* rd_data (12 floats/pixel, rows ys) -> planar 12n buffer:
 * col xyz planes, var, alb xyz, nrm xyz, avar, nvar.
 * Same values as render.ml assembly loop, no v3 records. */
CAMLprim value caml_trace_assemble(value data_v, value ys_v,
                                   value col_v, value var_v,
                                   value alb_v, value nrm_v,
                                   value avar_v, value nvar_v,
                                   value w_v, value alpha_v) {
  CAMLparam5(data_v, ys_v, col_v, var_v, alb_v);
  CAMLxparam5(nrm_v, avar_v, nvar_v, w_v, alpha_v);
  long w = Long_val(w_v);
  long nrows = Wosize_val(ys_v);
  long npix = Wosize_val(var_v);
  /* alpha plane present (transparent): 13 floats/pixel rows */
  long stride = Wosize_val(alpha_v) >= (mlsize_t)npix ? 13 : 12;
  if (Wosize_val(data_v) < (mlsize_t)(nrows * w * stride)
      || Wosize_val(col_v) < (mlsize_t)(3 * npix)
      || Wosize_val(alb_v) < (mlsize_t)(3 * npix)
      || Wosize_val(nrm_v) < (mlsize_t)(3 * npix)
      || Wosize_val(avar_v) < (mlsize_t)npix
      || Wosize_val(nvar_v) < (mlsize_t)npix)
    caml_invalid_argument("trace_assemble: arrays too small");
  double *col = &Double_field(col_v, 0);
  double *var = &Double_field(var_v, 0);
  double *alb = &Double_field(alb_v, 0);
  double *nrm = &Double_field(nrm_v, 0);
  double *avar = &Double_field(avar_v, 0);
  double *nvar = &Double_field(nvar_v, 0);
  const double *data = &Double_field(data_v, 0);
  double *alpha = stride == 13 ? &Double_field(alpha_v, 0) : NULL;
  for (long ri = 0; ri < nrows; ri++) {
    long y = Long_val(Field(ys_v, ri));
    for (long x = 0; x < w; x++) {
      long src = (ri * w + x) * stride, dst = y * w + x;
      col[dst] = data[src];
      col[npix + dst] = data[src + 1];
      col[2 * npix + dst] = data[src + 2];
      var[dst] = data[src + 3];
      alb[dst] = data[src + 4];
      alb[npix + dst] = data[src + 5];
      alb[2 * npix + dst] = data[src + 6];
      nrm[dst] = data[src + 7];
      nrm[npix + dst] = data[src + 8];
      nrm[2 * npix + dst] = data[src + 9];
      avar[dst] = data[src + 10];
      nvar[dst] = data[src + 11];
      if (alpha) alpha[dst] = data[src + 12];
    }
  }
  CAMLreturn(Val_unit);
}
CAMLprim value caml_trace_assemble_bc(value *argv, int argn) {
  (void)argn;
  return caml_trace_assemble(argv[0], argv[1], argv[2], argv[3],
                             argv[4], argv[5], argv[6], argv[7],
                             argv[8], argv[9]);
}
/* upstream strew/smear/cover (render.ml verbatim): fall colour
 * and transmittance per pixel, combined into planar dc in
 * place: dc = dc * trans + fcol. fall = 12 doubles/flake,
 * far = float32 per pixel-sample. Same accumulation order as
 * the OCaml strew (rows, flakes in order, x ascending), so
 * the result is bit-identical. */
static __attribute__((always_inline)) double tk_cover(double rad, double edge, double u,
                       double v, double lng) {
  double on = 0;
  for (int k = 0; k < 3; k++) {
    double kf = k;
    double r = tk_fmax(rad + edge * (0.8 * kf - 0.8),
                    edge * (0.3 + 0.3 * kf));
    double half = tk_fmax(r * r - v * v, 0);
    on += lng < 0 ? half
          : tk_fmax(tk_fmin(u + sqrt(half), lng)
                 - tk_fmax(u - sqrt(half), 0), 0);
  }
  return on;
}
/* upstream drift/flake candidate generation (render.ml verbatim):
 * candidates from+1..from+1024, kept flakes (12 doubles) written
 * to out (capacity 1024 flakes), returns kept count or -1 when
 * the kernel is unavailable. Shading uses tk_trace with the
 * flake slot + clamp override exactly as render.ml trace()
 * does through trace_one; occluded is the mesh any-hit walk.
 * job: eye3 fwd3 right3 up3 tan_half focus aperture open clamp
 * pix_angle. dims: from seed spp_f w h. Air params come from
 * the registered scene (same air_ref snapshot). */
static TK_TARGET double tk_dice(uint32_t *s) {
  *s = hash32(*s + 0x9E3779B9U);
  return (double)*s * 2.3283064365386963e-10;
}
static TK_TARGET v3 tk_toss(uint32_t *s) {
  /* upstream toss: dice in x, y, z order (round 20; the
   * OCaml right-to-left evaluation order permuted strands
   * and flakes against the oracle) */
  double x = tk_dice(s) - 0.5;
  double y = tk_dice(s) - 0.5;
  double z = tk_dice(s) - 0.5;
  return v3_(x, y, z);
}
/* blow() wave constants depend only on wind/gust: precompute
 * once per drift chunk with the identical expressions, so the
 * displacement is bit-identical to recomputing them per flake
 * (upstream swirl() recomputes; values are the same doubles). */
typedef struct { v3 way[4], argvec[4]; double coef[4], w[4],
                 kf[4]; } tk_blow;
static TK_TARGET void tk_blow_init(const tk_scene *s, tk_blow *b) {
  v3 wind = v3_(s->air[5], s->air[6], s->air[7]);
  double gust = s->air[11];
  double sp = vlen(wind);
  for (int k = 1; k <= 4; k++) {
    double kf = k;
    double c = cos(kf * 2.4), z = sin(kf * 2.4);
    v3 base = v3_(z, c, 0.5 * c * z);
    v3 m = vadd(base, vmul(wind, 0.8 / (sp + 0.5)));
    b->way[k - 1] = vmul(m, 1.0 / sqrt(vdot(m, m) + 1e-60));
    b->argvec[k - 1] = v3_(c, z, 0.6 * c);
    b->w[k - 1] = kf * (sp * 0.3 + 0.8);
    b->kf[k - 1] = kf;
    double much = gust * (0.35 + 0.45 * sp) / kf;
    b->coef[k - 1] = -much / b->w[k - 1];
  }
}
static TK_TARGET __attribute__((always_inline)) v3
tk_blow_disp(const tk_blow *b, v3 p, double t) {
  v3 disp = v3_(0, 0, 0);
  for (int k = 0; k < 4; k++) {
    double arg = vdot(b->argvec[k], p) * b->kf[k] * 0.5
                 - b->w[k] * t + b->kf[k] * 1.7;
    disp = vadd(disp, vmul(b->way[k], b->coef[k] * sin(arg)));
  }
  return disp;
}

/* ---- hair grow (render.ml make_strands_range verbatim, flat) ----
 * Inputs packed by render.ml: tris 19/tri (p0 e1 e2 n0 n1 n2 mat),
 * fur 25/mat (has num7 lie3 fcolor3 ftip3 mid3 first skin3 rough;
 * skin is the eval_pattern base, caller guarantees the fast path
 * or an explicit fur colour), params cam3 pix ortho_flag ortho_h
 * tan_half wind3 gust atime aunit. Output 32 doubles/seg in blob
 * hair-section layout. Per-tri seeds are chunking-independent, so
 * pthread ranges concatenated in tri order are bit-identical to
 * the serial OCaml grow. BOB_GROW_C=0 in render.ml falls back. */
static TK_TARGET double tk_dice32(uint32_t *s) {
  *s = hash32(*s + 0x9E3779B9U);
  return (double)*s * 2.3283064365386963e-10;
}
static TK_TARGET v3 tk_toss32(uint32_t *s) {
  /* upstream toss: dice in x, y, z order (round 20) */
  double x = tk_dice32(s) - 0.5;
  double y = tk_dice32(s) - 0.5;
  double z = tk_dice32(s) - 0.5;
  return v3_(x, y, z);
}
static TK_TARGET v3 tk_mad3(v3 p, v3 d, double k) {
  return vadd(p, vmul(d, k));
}
static TK_TARGET v3 tk_flat3(v3 x, v3 n) {
  return tk_mad3(x, n, -vdot(x, n));
}
static TK_TARGET v3 tk_unit3(v3 x) {
  return vmul(x, 1.0 / sqrt(vdot(x, x) + 1e-60));
}
static TK_TARGET v3 tk_norm(v3 a) {
  double l = vlen(a);
  return l > 1e-300 ? vmul(a, 1.0 / l) : v3_(0, 0, 1);
}
/* waves: value_noise gradient in f64 (render.ml value_noise) */
static TK_TARGET v3 tk_waves(v3 p) {
  double xi = tk_floor(p.x), yi = tk_floor(p.y), zi = tk_floor(p.z);
  double tx = p.x - xi, ty = p.y - yi, tz = p.z - zi;
  double fx = tx * tx * (3 - 2 * tx);
  double fy = ty * ty * (3 - 2 * ty);
  double fz = tz * tz * (3 - 2 * tz);
  int64_t x = (int64_t)xi, y = (int64_t)yi, z = (int64_t)zi;
  /* corner hashes as in value_noise_impl: the <2^24 / 2^24
   * values are exact in f32 and f64, so this is bit-identical
   * to eight scalar hash3 calls */
  float cf[8];
#if TK_X86
  if (((tk_caps_cached >= 0 ? tk_caps_cached : tk_caps()) & 4)) {
    tk_hash_corners(x, y, z, cf);
  } else if (((tk_caps_cached >= 0 ? tk_caps_cached : tk_caps())
              & 2)) {
    int64_t xs[8] = {x, x+1, x, x+1, x, x+1, x, x+1};
    int64_t ys[8] = {y, y, y+1, y+1, y, y, y+1, y+1};
    int64_t zs[8] = {z, z, z, z, z+1, z+1, z+1, z+1};
    hash3_8(xs, ys, zs, cf);
  } else {
    int64_t xs[4] = {x, x+1, x, x+1}, ys[4] = {y, y, y+1, y+1};
    int64_t zs[4] = {z, z, z, z};
    hash3_4(xs, ys, zs, cf);
    int64_t zs2[4] = {z+1, z+1, z+1, z+1};
    hash3_4(xs, ys, zs2, cf + 4);
  }
#else
  cf[0]=(float)hash3(x,y,z);     cf[1]=(float)hash3(x+1,y,z);
  cf[2]=(float)hash3(x,y+1,z);   cf[3]=(float)hash3(x+1,y+1,z);
  cf[4]=(float)hash3(x,y,z+1);   cf[5]=(float)hash3(x+1,y,z+1);
  cf[6]=(float)hash3(x,y+1,z+1); cf[7]=(float)hash3(x+1,y+1,z+1);
#endif
  double c000 = cf[0], c100 = cf[1], c010 = cf[2], c110 = cf[3];
  double c001 = cf[4], c101 = cf[5], c011 = cf[6], c111 = cf[7];
  double k1 = c100 - c000, k2 = c010 - c000, k3 = c001 - c000;
  double k4 = c110 - c010 - k1, k5 = c011 - c001 - k2;
  double k6 = c101 - c001 - k1;
  double k7 = c111 - c011 - c101 + c001 - k4;
  return v3_(6*tx*(1-tx)*(k1 + k4*fy + k6*fz + k7*fy*fz),
             6*ty*(1-ty)*(k2 + k4*fx + k5*fz + k7*fx*fz),
             6*tz*(1-tz)*(k3 + k5*fy + k6*fx + k7*fx*fy));
}
static TK_TARGET v3 tk_dark(v3 c, double k) {
  v3 cc = v3_(tk_fmin(c.x, 1), tk_fmin(c.y, 1), tk_fmin(c.z, 1));
  v3 y = v3_((1-cc.x)/(1+cc.x), (1-cc.y)/(1+cc.y),
             (1-cc.z)/(1+cc.z));
  v3 r = vmul(vhad(y, vadd(v3_(0.87,0.87,0.87),
                           vmul(vhad(y, y), 0.13))), k);
  return v3_(tk_fmin(r.x, 1), tk_fmin(r.y, 1), tk_fmin(r.z, 1));
}
typedef struct { v3 x, y, z; } tk_frame;
static TK_TARGET tk_frame tk_frame3(v3 e1, v3 e2) {
  tk_frame fr;
  fr.x = tk_norm(e1);
  fr.z = tk_norm(vcross(e1, e2));
  fr.y = vcross(fr.z, fr.x);
  return fr;
}
static TK_TARGET v3 tk_turned3(v3 v, tk_frame from, tk_frame to) {
  return vadd(vadd(vmul(to.x, vdot(v, from.x)),
                   vmul(to.y, vdot(v, from.y))),
              vmul(to.z, vdot(v, from.z)));
}
static TK_TARGET v3 tk_on_tri(v3 a, v3 b, v3 c, double u, double v) {
  return vadd(vadd(vmul(a, 1 - u - v), vmul(b, u)), vmul(c, v));
}
/* blow() velocity (render.ml blow, snd) */
static TK_TARGET v3 tk_blow_vel(v3 wind, double gust, double atime,
                                v3 p) {
  v3 vel = wind;
  for (int k = 1; k <= 4; k++) {
    double kf = k;
    double s = vlen(wind);
    double c = cos(kf * 2.4), z = sin(kf * 2.4);
    v3 way = tk_unit3(tk_mad3(v3_(z, c, 0.5 * c * z), wind,
                              0.8 / (s + 0.5)));
    double w = kf * (s * 0.3 + 0.8);
    double arg = vdot(v3_(c, z, 0.6 * c), p) * kf * 0.5
                 - w * atime + kf * 1.7;
    double much = gust * (0.35 + 0.45 * s) / kf;
    vel = tk_mad3(vel, way, much * cos(arg));
  }
  return vel;
}
typedef struct {
  const double *tris, *fur, *params;
  long lo, hi;
  double *out;
  long n, cap;
} tk_grow_job;
static TK_TARGET void tk_grow_range(tk_grow_job *job) {
  const double *par = job->params;
  v3 cam = v3_(par[0], par[1], par[2]);
  double pix_angle = par[3];
  int ortho = par[4] != 0;
  double ortho_far = ortho ? par[5] / par[6] : 0;
  v3 wind = v3_(par[7], par[8], par[9]);
  double gust = par[10], atime = par[11], aunit = par[12];
  int air_on = !(wind.x == 0 && wind.y == 0 && wind.z == 0);
  for (long i = job->lo; i < job->hi; i++) {
    const double *t = job->tris + (size_t)i * 19;
    int mi = (int)t[18];
    const double *fu = job->fur + (size_t)mi * 25;
    if (fu[0] == 0) continue;
    double length = fu[1], density = fu[2], thick = fu[3];
    double lift = fu[4], clump = fu[5], curl = fu[6];
    double jitter = fu[7];
    v3 lie = v3_(fu[8], fu[9], fu[10]);
    v3 fcolor = v3_(fu[11], fu[12], fu[13]);
    v3 ftip = v3_(fu[14], fu[15], fu[16]);
    v3 mid = v3_(fu[17], fu[18], fu[19]);
    long first = (long)fu[20];
    v3 skin_base = v3_(fu[21], fu[22], fu[23]);
    double rough = fu[24];
    v3 p0 = v3_(t[0], t[1], t[2]);
    v3 e1 = v3_(t[3], t[4], t[5]), e2 = v3_(t[6], t[7], t[8]);
    v3 now0 = p0, now1 = vadd(p0, e1), now2 = vadd(p0, e2);
    v3 r1 = e1, r2 = e2; /* rest = now (caller: rest None) */
    tk_frame from = tk_frame3(r1, r2);
    tk_frame to = tk_frame3(e1, e2);
    uint32_t s = hash32((uint32_t)(i - first));
    long n = (long)(vlen(vcross(r1, r2)) * 0.5 * density
                    + tk_dice32(&s));
    v3 start = tk_toss32(&s);
    for (long k = 0; k < n; k++) {
      double qx = start.x + 0.7548776662 * (double)k;
      double qy = start.y + 0.5698402910 * (double)k;
      qx = qx - tk_floor(qx); qy = qy - tk_floor(qy);
      double u, v;
      if (qx + qy > 1) { u = 1 - qx; v = 1 - qy; }
      else { u = qx; v = qy; }
      uint32_t sk = s ^ hash32((uint32_t)(k + 1));
      double last = tk_dice32(&sk);
      v3 root = tk_on_tri(now0, now1, now2, u, v);
      double far = ortho ? ortho_far : vlen(vsub(root, cam));
      v3 nrm = tk_norm(tk_on_tri(v3_(t[9], t[10], t[11]),
                                 v3_(t[12], t[13], t[14]),
                                 v3_(t[15], t[16], t[17]), u, v));
      double pixel = pix_angle * far
        * dclamp(5 * vdot(nrm, vsub(root, cam)) / far, 1, 4);
      double some = tk_fmin(thick / (0.5 * pixel), 1);
      if (!(last <= some)) continue;
      v3 skin = fcolor.x < 0 ? skin_base : fcolor;
      v3 tip = ftip.x < 0 ? skin : ftip;
      double r = 0.5 * thick / some
        * (some < 1 ? tk_fmin(5.5 * (1 - last / some), 1.1) : 1);
      v3 p = vsub(tk_on_tri(now0, now1, now2, u, v), mid);
      v3 n_rest = tk_turned3(nrm, to, from);
      v3 lean = vmul(tk_mad3(tk_waves(vmul(p, 0.4 / length)),
                             tk_toss32(&sk), 0.8), jitter);
      v3 vary = vmul(tk_toss32(&sk), jitter * 0.7);
      v3 pull = v3_(0, 0, 0);
      double size = length * 0.22;
      while (size < length) {
        v3 q = vadd(vmul(p, 1.0 / size), v3_(0.31, 0.31, 0.31));
        q = tk_mad3(q, tk_waves(vmul(q, 0.6)), 0.8);
        q = v3_(tk_floor(q.x), tk_floor(q.y), tk_floor(q.z));
        v3 z = tk_waves(vmul(q, 7.37));
        pull = tk_mad3(pull,
          vsub(vsub(vmul(tk_mad3(vadd(q, v3_(0.19,0.19,0.19)),
                                 z, 0.4), size), p), pull),
          clump * (1 - 0.6 * size / length));
        lean = tk_mad3(lean, z, clump * 0.4);
        vary = tk_mad3(vary, z, clump * 0.2);
        size = size * 3.2;
      }
      pull = tk_flat3(pull, n_rest);
      v3 d = tk_unit3(tk_mad3(
        tk_flat3(tk_mad3(vmul(lie, 1 - lift), lean, 0.4), n_rest),
        n_rest, 0.05 + lift));
      v3 base = tk_dark(skin, 1 + vary.y);
      v3 tipd = vsub(tk_dark(tip, 1 + vary.y), base);
      /* onb d (render.ml onb) */
      double sign = d.z >= 0 ? 1 : -1;
      double oa = -1.0 / (sign + d.z);
      double ob = d.x * d.y * oa;
      v3 b1 = v3_(1 + sign * d.x * d.x * oa, sign * ob, -sign * d.x);
      v3 b2 = v3_(ob, sign + d.y * d.y * oa, -d.y);
      v3 bend = d;
      if (air_on) {
        v3 sv = tk_blow_vel(wind, gust, atime, vmul(root, aunit));
        double kk = 0.2 * vlen(sv);
        kk = kk * (1 + 0.25 * sin(atime * (18 + 14 * vary.x)
                                  + vary.z * 30));
        v3 x = tk_turned3(tk_norm(sv), to, from);
        bend = vmul(tk_mad3(x, n_rest,
                            0.15 - tk_fmin(vdot(x, n_rest), 0)),
                    1.4 * kk / (1 + kk));
      }
      double lng = length * (1 + vary.x);
      long nsegs = (long)tk_fmin(2 + length / (6 * pixel),
                              4 + curl * 10);
      v3 pp0 = root;
      v3 way = tk_turned3(d, from, to);
      double x = 0;
      for (long j = 1; j <= nsegs; j++) {
        double y = (double)j / (double)nsegs;
        double ang = vary.z * 20 + y * 2 * TK_PI * (1 + 2 * curl);
        double sang, cang;
        sincos(ang, &sang, &cang);
        v3 coil = vadd(vmul(b1, cang), vmul(b2, sang));
        v3 pp = tk_mad3(
          tk_mad3(vmul(d, lng * y),
                  tk_mad3(pull, coil, lng * curl * 0.12),
                  y * (1.9 - y)),
          lie, lng * 0.25 * y * y);
        if (air_on)
          pp = vmul(tk_unit3(tk_mad3(pp, bend, lng * y * y)),
                    lng * y);
        v3 e = vsub(vadd(root, tk_turned3(pp, from, to)), pp0);
        double elen = vlen(e);
        if (elen > 1e-12) {
          v3 end = tk_unit3(tk_mad3(vmul(tk_unit3(e), 1.5),
                                    way, -0.5));
          double r0 = r * (1 - 0.8 * x * x);
          double r1v = r * (1 - 0.8 * y * y);
          v3 c0 = tk_mad3(base, tipd, x);
          v3 c1 = tk_mad3(base, tipd, y);
          double q10 = tk_fmin((double)(long)(c1.x * 1023), 1023) / 1023;
          double q11 = tk_fmin((double)(long)(c1.y * 1023), 1023) / 1023;
          double q12 = tk_fmin((double)(long)(c1.z * 1023), 1023) / 1023;
          if (job->n == job->cap) {
            job->cap = job->cap ? job->cap * 2 : 4096;
            job->out = realloc(job->out,
                               sizeof(double) * 32 * job->cap);
            if (!job->out) abort();
          }
          double *o = job->out + (size_t)job->n * 32;
          o[23] = mi; /* hmat: strand part material (dirt) */
          o[28] = 0; o[29] = 0; o[30] = 0; o[31] = 0;
          o[0] = pp0.x; o[1] = pp0.y; o[2] = pp0.z;
          v3 axis = vmul(e, 1.0 / elen);
          o[3] = axis.x; o[4] = axis.y; o[5] = axis.z;
          o[6] = elen; o[7] = r0; o[8] = r1v;
          o[9] = c0.x; o[10] = c0.y; o[11] = c0.z;
          o[12] = q10; o[13] = q11; o[14] = q12;
          o[15] = 1; o[16] = rough;
          o[17] = way.x; o[18] = way.y; o[19] = way.z;
          o[20] = end.x; o[21] = end.y; o[22] = end.z;
          job->n++;
          pp0 = vadd(pp0, e); way = end; x = y;
        }
      }
    }
  }
}
static void *tk_grow_worker(void *arg) {
  tk_grow_range((tk_grow_job *)arg);
  return NULL;
}
/* tris fur params dims=[ntri nmat threads] -> flat float array
 * (32/seg), empty when the kernel is unavailable */
CAMLprim value caml_trace_grow(value tris_v, value fur_v,
                               value params_v, value dims_v) {
  CAMLparam4(tris_v, fur_v, params_v, dims_v);
  CAMLlocal1(out_v);
  if (!tk_caps()) CAMLreturn(caml_alloc_float_array(0));
  long ntri = Long_val(Field(dims_v, 0));
  long nmat = Long_val(Field(dims_v, 1));
  long want = Long_val(Field(dims_v, 2));
  if (Wosize_val(tris_v) < (size_t)ntri * 19
      || Wosize_val(fur_v) < (size_t)nmat * 25
      || Wosize_val(params_v) < 13)
    caml_invalid_argument("trace_grow: arrays too small");
  double *tris = tk_xdup(&Double_field(tris_v, 0),
                         (size_t)ntri * 19);
  double *fur = tk_xdup(&Double_field(fur_v, 0),
                        (size_t)nmat * 25);
  double params[13];
  for (int i = 0; i < 13; i++) params[i] = Double_field(params_v, i);
  /* balance ranges by candidate weight area*density, as OCaml */
  double *weight = tk_xalloc_raw(sizeof(double) * (ntri ? ntri : 1));
  double total = 0;
  for (long i = 0; i < ntri; i++) {
    const double *t = tris + (size_t)i * 19;
    const double *fu = fur + (size_t)(int)t[18] * 25;
    double w = 0;
    if (fu[0] != 0) {
      v3 e1 = v3_(t[3], t[4], t[5]), e2 = v3_(t[6], t[7], t[8]);
      w = vlen(vcross(e1, e2)) * 0.5 * fu[2];
    }
    weight[i] = w; total += w;
  }
  long nworkers = 1;
  if (total >= 20000 && want > 1 && ntri >= 8) {
    nworkers = want < ntri ? want : ntri;
    if (nworkers > 256) nworkers = 256;
  }
  long *bounds = tk_xalloc_raw(sizeof(long) * (nworkers + 1));
  bounds[0] = 0;
  if (nworkers == 1) bounds[1] = ntri;
  else {
    double acc = 0; long k = 1;
    for (long i = 0; i < ntri; i++) {
      acc += weight[i];
      while (k < nworkers
             && acc >= total * (double)k / (double)nworkers) {
        bounds[k] = i + 1; k++;
      }
    }
    while (k <= nworkers) bounds[k++] = ntri;
  }
  tk_grow_job *jobs = tk_xalloc_raw(sizeof(tk_grow_job) * nworkers);
  for (long j = 0; j < nworkers; j++) {
    jobs[j].tris = tris; jobs[j].fur = fur; jobs[j].params = params;
    jobs[j].lo = bounds[j]; jobs[j].hi = bounds[j + 1];
    jobs[j].n = 0;
    /* presize from the candidate weight share (segs/strand is
     * small; realloc doubling copies were ~2x the output) */
    double wshare = total / nworkers;
    long cap0 = (long)wshare + 4096;
    if (cap0 > (1L << 22)) cap0 = 1L << 22;
    jobs[j].cap = cap0;
    jobs[j].out = malloc(sizeof(double) * 32 * cap0);
    if (!jobs[j].out) { jobs[j].cap = 0; }
  }
  double tk_g0 = tk_now_ms();
  caml_release_runtime_system();
  if (nworkers == 1) tk_grow_range(&jobs[0]);
  else {
    pthread_t *th = tk_xalloc_raw(sizeof(pthread_t) * nworkers);
    long spawned = 0;
    for (long j = 0; j < nworkers; j++) {
      if (pthread_create(&th[j], NULL, tk_grow_worker, &jobs[j]) == 0)
        spawned++;
      else { tk_grow_range(&jobs[j]); th[j] = 0; }
    }
    (void)spawned;
    for (long j = 0; j < nworkers; j++)
      if (th[j]) pthread_join(th[j], NULL);
    free(th);
  }
  caml_acquire_runtime_system();
  if (tk_timing()) fprintf(stderr, "grow %.1fms workers=%ld weight=%.0f\n", tk_now_ms()-tk_g0, nworkers, total); fflush(stderr);
  long nseg = 0;
  for (long j = 0; j < nworkers; j++) nseg += jobs[j].n;
  out_v = caml_alloc_float_array((size_t)nseg * 32);
  long off = 0;
  for (long j = 0; j < nworkers; j++) {
    if (jobs[j].n)
      memcpy(&Double_field(out_v, off), jobs[j].out,
             sizeof(double) * 32 * jobs[j].n);
    off += jobs[j].n * 32;
    free(jobs[j].out);
  }
  free(jobs); free(bounds); free(weight); free(tris); free(fur);
  CAMLreturn(out_v);
}

static TK_TARGET long tk_drift_core(const tk_scene *s,
                                    const double job[19],
                                    long from, long seed,
                                    long spp_f0, long w, long h,
                                    double *out);
CAMLprim value caml_trace_drift(value handle_v, value job_v,
                                value dims_v, value out_v) {
  CAMLparam4(handle_v, job_v, dims_v, out_v);
  if (!tk_caps()) CAMLreturn(Val_long(-1));
  const tk_scene *s = tk_scene_of(Long_val(handle_v));
  if (!s) CAMLreturn(Val_long(-1));
  if (Wosize_val(job_v) < 19 || Wosize_val(dims_v) < 5
      || Wosize_val(out_v) < 1024 * 12)
    caml_invalid_argument("trace_drift: arrays too small");
  double job[19];
  for (int i = 0; i < 19; i++) job[i] = Double_field(job_v, i);
  long from = Long_val(Field(dims_v, 0));
  long seed = Long_val(Field(dims_v, 1));
  long spp_f0 = Long_val(Field(dims_v, 2));
  long w = Long_val(Field(dims_v, 3)), h = Long_val(Field(dims_v, 4));
  double *out = tk_xalloc_raw(sizeof(double) * 1024 * 12);
  caml_release_runtime_system();
  long kept = tk_drift_core(s, job, from, seed, spp_f0, w, h, out);
  caml_acquire_runtime_system();
  memcpy(&Double_field(out_v, 0), out,
         sizeof(double) * (size_t)(kept * 12));
  free(out);
  CAMLreturn(Val_long(kept));
}
/* AVX2-target core (caps checked by the wrapper): the candidate
 * loop previously ran baseline x86-64 and could not inline the
 * TK_TARGET helpers it calls per candidate. */
static TK_TARGET long tk_drift_core(const tk_scene *s,
                                    const double job[19],
                                    long from, long seed,
                                    long spp_f0, long w, long h,
                                    double *out) {
  v3 eye = v3_(job[0], job[1], job[2]);
  v3 fwd = v3_(job[3], job[4], job[5]);
  v3 right = v3_(job[6], job[7], job[8]);
  v3 up = v3_(job[9], job[10], job[11]);
  double tan_half = job[12], focus = job[13], aperture = job[14];
  double open_ = job[15], clampv = job[16], pix_angle = job[17];
  double ortho_h = job[18]; /* 0 = perspective */
  /* air: wet low lit atime aunit wind3 rain much size gust fps */
  double atime = s->air[3], aunit = s->air[4];
  v3 wind = v3_(s->air[5], s->air[6], s->air[7]);
  int rain = s->air[8] != 0;
  double asize = s->air[10];
  double across = w * 0.5, high = h * 0.5;
  double few, most, room, clump, hides, swings;
  if (rain) { few = 0.00034; most = 0.003; room = 14000;
              clump = 1; hides = 0.8; swings = 0; }
  else { few = 0.0007; most = 0.007; room = 7000;
         clump = 2.5; hides = 0.9; swings = 1; }
  v3 eye_m = vmul(eye, aunit);
  tk_blow blow;
  tk_blow_init(s, &blow);
  double sqrt_asize = sqrt(asize);
  long kept = 0;
  for (long i = from + 1; i <= from + 1024; i++) {
    uint32_t st = hash32((uint32_t)i);
    /* upstream dice * dice * dice * dice, left to right */
    double d1 = tk_dice(&st), d2 = tk_dice(&st);
    double d3 = tk_dice(&st), d4 = tk_dice(&st);
    double u = d1 * d2 * d3 * d4;
    double r0 = tk_fmin(-log(u + 1e-12) * few, most) * asize;
    double block = r0 * room / sqrt_asize;
    double r = (i % 16 == 0) ? r0 * clump : r0;
    v3 at = vadd(tk_toss(&st), v3_(0.5, 0.5, 0.5));
    v3 own = vadd(tk_toss(&st), v3_(0.5, 0.5, 0.5));
    double mm = r * 1000;
    double fall_v = rain ? 9.7 - 9.5 * exp(-mm * 1.2)
                         : 0.55 + 0.35 * sqrt(mm) + 0.5 * own.x;
    v3 mid = vadd(eye_m, vmul(fwd, block * 0.42));
    v3 go = vsub(wind, v3_(0, 0, fall_v));
    v3 q = vmul(vsub(vadd(vmul(at, block), vmul(go, atime)), mid),
                1.0 / block);
    q = vsub(q, v3_(tk_floor(q.x + 0.5), tk_floor(q.y + 0.5),
                    tk_floor(q.z + 0.5)));
    double side = max_comp(v3_(fabs(q.x), fabs(q.y), fabs(q.z)));
    v3 base = vadd(mid, vmul(q, block));
    v3 rel = vsub(base, eye_m);
    /* upstream Cam::see: ortho k = unit/ortho_h */
    double kk = ortho_h > 0 ? aunit / ortho_h
                : 1.0 / (tk_fmax(vdot(rel, fwd), 1e-4) * tan_half);
    v3 at_mid = v3_(vdot(rel, right) * kk, vdot(rel, up) * kk, kk);
    double near_ = dclamp(vdot(rel, fwd) / (focus * aunit) * 6 - 0.5,
                          0, 1);
    double reach = 1.2 + at_mid.z * 0.5;
    if (side > 0.49 || near_ <= 0 || fabs(at_mid.y) > reach
        || fabs(at_mid.x) * high > reach * across)
      continue;
    double swing = tk_fmin(0.004 + 0.008 * mm, 0.03) * (0.4 + own.y)
                   * swings;
    double pace = 4 + 7 * own.z;
    double f[12] = {0};
    v3 p = base;
    double k = 0;
    static const double dts[3] = {-0.5, 0.5, 0};
    for (int j = 0; j < 3; j++) {
      double dt = open_ * dts[j];
      double t = atime + dt;
      v3 pp = vadd(base, vmul(go, dt));
      double c = cos(pace * t + own.x * 40);
      double sn = sin(pace * t + own.x * 40);
      pp = vadd(vadd(pp, tk_blow_disp(&blow, pp, t)),
                vmul(v3_(c, sn, 0.3 * c * sn), swing));
      v3 rel2 = vsub(pp, eye_m);
      double k2 = ortho_h > 0 ? aunit / ortho_h
                  : 1.0 / (tk_fmax(vdot(rel2, fwd), 1e-4) * tan_half);
      v3 qq = v3_(vdot(rel2, right) * k2, vdot(rel2, up) * k2, k2);
      k = qq.z * high;
      f[j * 2] = across + qq.x * high;
      f[j * 2 + 1] = high - qq.y * high;
      p = pp;
    }
    double z = vdot(vsub(p, eye_m), fwd);
    double size_px = r * k;
    double blur = ortho_h > 0 ? 0
                  : tk_fmax(aperture, 0) * 0.5 * aunit
                    * fabs(z / (focus * aunit) - 1) * k;
    double rad = tk_fmax(size_px, blur);
    double edge = tk_fmin(size_px, blur) + 0.55;
    double far_rad = rad + edge;
    double spread = tk_cover(rad, edge, 0, 0, -1) / 3;
    double thick = tk_fmin(size_px * size_px / spread, 1) * hides
                   * near_ * dclamp(5 - 10 * side, 0, 1);
    if (rad > 0) thick = tk_fmin(thick, high * 0.012 / rad);
    double off0 = fabs(f[0] + f[2] - across * 2) - fabs(f[0] - f[2]);
    double off1 = fabs(f[1] + f[3] - high * 2) - fabs(f[1] - f[3]);
    if (thick < 0.002 || off0 > (far_rad + across) * 2
        || off1 > (far_rad + high) * 2)
      continue;
    v3 at_scene = vmul(p, 1.0 / aunit);
    /* upstream flake ortho: origin pulled back along fwd */
    v3 o = eye, d;
    double far_off;
    if (ortho_h > 0) {
      far_off = z / aunit;
      o = vsub(at_scene, vmul(fwd, far_off));
      d = fwd;
    } else {
      v3 dv = vsub(at_scene, eye);
      double dl = vlen(dv);
      d = dl > 1e-300 ? vmul(dv, 1.0 / dl) : v3_(0, 0, 1);
      far_off = dl;
    }
    f[4] = rad; f[5] = edge; f[6] = thick;
    f[7] = z / aunit;
    f[11] = size_px / (size_px + blur + 1) * swings
            + tk_floor(own.x * 1000);
    double gleam = 1 + 0.5 * sin(pace * atime * 1.3 + own.y * 40);
    int small = far_rad < 3;
    if (small) {
      double res[3];
      if (tk_intersect(s, o, d, far_off, res, 1) >= 0)
        continue;
    }
    long spp_f = small ? 1 : spp_f0;
    v3 l = v3_(0, 0, 0);
    /* upstream flake(): Rng::new(seed ^ i, i), start(n) each */
    tk_rng rng;
    rng_init(&rng, (uint64_t)(seed ^ i), (uint64_t)i);
    for (long n = 0; n < spp_f; n++) {
      rng_start(&rng, (int)n);
      tk_result tres;
      tk_trace(s, o, d, &rng, pix_angle, 0, clampv, far_off,
               &tres);
      l = vadd(l, tres.l);
    }
    l = vmul(l, gleam / (double)spp_f);
    f[8] = l.x; f[9] = l.y; f[10] = l.z;
    memcpy(out + kept * 12, f, sizeof(double) * 12);
    kept++;
  }
  return kept;
}
typedef struct { const double *fall; const unsigned char *far;
  double *dc; long spp, w, h, n, nflakes, y0, y1;
  const long *row_off, *row_idx; } strew_args;
/* always_inline body so the AVX2 wrapper below compiles the same
 * code with the wide target; the baseline wrapper is the
 * no-AVX2 fallback. Per-row flake order is unchanged either way. */
static __attribute__((always_inline)) void *
strew_worker_impl(void *vp) {
  strew_args *a = vp;
  const double *fall = a->fall;
  const unsigned char *far = a->far;
  double *dc = a->dc;
  long spp = a->spp, w = a->w, n = a->n, nflakes = a->nflakes;
  double *sum = tk_xalloc_raw(sizeof(double) * (w * 5 > 0 ? w * 5 : 1));
  for (long y = a->y0; y < a->y1; y++) {
    memset(sum, 0, sizeof(double) * (size_t)(w * 5));
    double yc = y + 0.5;
    /* row bucket (stable, widened by a row) or full scan */
    long j0 = a->row_off ? a->row_off[y] : 0;
    long j1 = a->row_off ? a->row_off[y + 1] : nflakes;
    for (long j = j0; j < j1; j++) {
      long fi = a->row_idx ? a->row_idx[j] : j;
      const double *f = fall + fi * 12;
      double y0 = f[1], y1 = f[3];
      if (!(fabs(yc - (y0 + y1) * 0.5)
            <= fabs(y1 - y0) * 0.5 + f[4] + f[5]))
        continue;
      double x0 = f[0], x1 = f[2], rad = f[4], edge = f[5];
      double thick = f[6], depth = f[7];
      double wide = rad + edge;
      double dx = x1 - x0, dy = y1 - y0;
      double lng = tk_fmax(sqrt(dx * dx + dy * dy), 1e-3);
      double cx = dx / lng, cy = dy / lng;
      long x_start = (long)tk_floor(tk_fmin(x0, x1) - wide);
      if (x_start < 0) x_start = 0;
      long x_end = (long)tk_floor(tk_fmax(x0, x1) + wide + 1);
      if (x_end > w) x_end = w;
      double turn = tk_floor(f[11]);
      double odd = f[11] - turn;
      for (long x = x_start; x < x_end; x++) {
        double qx = x + 0.5 - x0, qy = y + 0.5 - y0;
        double u = qx * cx + qy * cy;
        double v = qy * cx - qx * cy;
        double big = 1;
        if (odd > 0.4) {
          double ang = atan2(v, u - dclamp(u, 0, lng));
          big = 1 - odd * (0.22 * sin(3 * ang + turn)
                           + 0.14 * sin(5 * ang + turn * 1.7));
        }
        double on = tk_cover(rad, edge, u * big, v * big,
                             lng * big)
                    / (3 * lng * big) * thick;
        if (on > 0) {
          double seen = 0;
          const unsigned char *fp = far + ((y * w + x) * spp) * 4;
          for (long s = 0; s < spp; s++) {
            float fv;
            memcpy(&fv, fp + s * 4, 4);
            if ((double)fv > depth) seen += 1;
          }
          on = on * seen / spp;
          for (int k = 0; k < 5; k++) {
            long idx = w * k + x;
            double old = sum[idx];
            sum[idx] = old + (k < 3 ? on * f[k + 8]
                              : k < 4 ? on : (1 - old) * on);
          }
        }
      }
    }
    for (long x = 0; x < w; x++) {
      long i = y * w + x;
      double hides = sum[w * 4 + x];
      double denom = tk_fmax(sum[w * 3 + x], 1e-9);
      double trans = 1 - hides;
      double k = hides / denom;
      dc[i] = dc[i] * trans + sum[x] * k;
      dc[n + i] = dc[n + i] * trans + sum[w + x] * k;
      dc[2 * n + i] = dc[2 * n + i] * trans + sum[2 * w + x] * k;
    }
  }
  free(sum);
  return NULL;
}
static void *strew_worker(void *vp) {
  return strew_worker_impl(vp);
}
static TK_TARGET void *strew_worker_avx(void *vp) {
  return strew_worker_impl(vp);
}
CAMLprim value caml_trace_strew(value fall_v, value far_v,
                                value dc_v, value dims_v) {
  CAMLparam4(fall_v, far_v, dc_v, dims_v);
  long spp = Long_val(Field(dims_v, 0));
  long w = Long_val(Field(dims_v, 1)), h = Long_val(Field(dims_v, 2));
  long n = w * h;
  long nflakes = Wosize_val(fall_v) / 12;
  if (Wosize_val(dc_v) < (mlsize_t)(3 * n)
      || caml_string_length(far_v) < (mlsize_t)(n * spp * 4))
    caml_invalid_argument("trace_strew: buffers too small");
  strew_args base = { nflakes ? &Double_field(fall_v, 0) : NULL,
    (const unsigned char *)Bytes_val(far_v),
    &Double_field(dc_v, 0), spp, w, h, n, nflakes, 0, h,
    NULL, NULL };
  /* Bucket flakes by the rows they can touch (stable counting
   * sort, range widened by one row; the worker still applies
   * the exact row test), so a row no longer scans every flake.
   * Per-row order is the original flake order: bit-identical. */
  long *row_off = NULL, *row_idx = NULL;
  if (nflakes >= 64 && h > 1) {
    row_off = tk_xalloc(sizeof(long) * (size_t)(h + 1));
    for (long fi = 0; fi < nflakes; fi++) {
      const double *f = base.fall + fi * 12;
      double mid = (f[1] + f[3]) * 0.5;
      double half = fabs(f[3] - f[1]) * 0.5 + f[4] + f[5];
      long lo = (long)tk_floor(mid - half - 0.5);
      long hi = (long)ceil(mid + half - 0.5);
      if (lo < 0) lo = 0;
      if (hi > h - 1) hi = h - 1;
      for (long y = lo; y <= hi; y++) row_off[y + 1]++;
    }
    for (long y = 0; y < h; y++) row_off[y + 1] += row_off[y];
    row_idx = tk_xalloc_raw(sizeof(long)
                            * (size_t)(row_off[h] ? row_off[h] : 1));
    long *next = tk_xalloc_raw(sizeof(long) * (size_t)h);
    memcpy(next, row_off, sizeof(long) * (size_t)h);
    for (long fi = 0; fi < nflakes; fi++) {
      const double *f = base.fall + fi * 12;
      double mid = (f[1] + f[3]) * 0.5;
      double half = fabs(f[3] - f[1]) * 0.5 + f[4] + f[5];
      long lo = (long)tk_floor(mid - half - 0.5);
      long hi = (long)ceil(mid + half - 0.5);
      if (lo < 0) lo = 0;
      if (hi > h - 1) hi = h - 1;
      for (long y = lo; y <= hi; y++) row_idx[next[y]++] = fi;
    }
    free(next);
    base.row_off = row_off;
    base.row_idx = row_idx;
  }
  void *(*worker)(void *) = (tk_caps() & 1) ? strew_worker_avx
                                            : strew_worker;
  /* rows independent, per-row flake order unchanged: parallel
   * over row blocks is pixel-identical */
  long nt = h < 4 ? h : 4;
  if (nt <= 1 || nflakes < 64) {
    worker(&base);
  } else {
    pthread_t th[4]; strew_args args[4]; int spawned[4] = {0};
    for (long t = 0; t < nt; t++) {
      args[t] = base;
      args[t].y0 = h * t / nt; args[t].y1 = h * (t + 1) / nt;
      if (pthread_create(&th[t], NULL, worker, &args[t]) == 0)
        spawned[t] = 1;
      else worker(&args[t]);
    }
    for (long t = 0; t < nt; t++)
      if (spawned[t]) pthread_join(th[t], NULL);
  }
  free(row_off);
  free(row_idx);
  CAMLreturn(Val_unit);
}
/* planar col (3n) -> RGB bytes: exposure, tonemap (0 Aces x0.8
 * 1 Agx 2 Linear 3 Filmic 4 Film), sRGB, byte rounding --
 * render.ml formulas verbatim */
static __attribute__((always_inline)) double tk_aces(double x) {
  return dclamp(x * (2.51*x + 0.03) / (x * (2.43*x + 0.59) + 0.14),
                0, 1);
}
static __attribute__((always_inline)) double tk_agx_curve(double x) {
  double v = dclamp((log(tk_fmax(x, 1e-10)) * 1.442695 + 12.47393)
                    / 16.5, 0, 1);
  double v2 = v * v, v4 = v2 * v2;
  return 15.5*v4*v2 - 40.14*v4*v + 31.96*v4 - 6.868*v2*v
         + 0.4298*v2 + 0.1191*v - 0.00232;
}
static __attribute__((always_inline)) void tk_agx(double c[3]) {
  double r = tk_agx_curve(0.8425*c[0] + 0.0784*c[1] + 0.0792*c[2]);
  double g = tk_agx_curve(0.0423*c[0] + 0.8785*c[1] + 0.0792*c[2]);
  double b = tk_agx_curve(0.0424*c[0] + 0.0784*c[1] + 0.8791*c[2]);
  double o[3] = {1.1969*r - 0.098*g - 0.099*b,
                 -0.0529*r + 1.1519*g - 0.099*b,
                 -0.053*r - 0.098*g + 1.1511*b};
  for (int i = 0; i < 3; i++) c[i] = pow(tk_fmax(o[i], 0), 2.2);
}
static __attribute__((always_inline)) double tk_srgb(double x) {
  x = dclamp(x, 0, 1);
  if (x <= 0.0031308) return 12.92 * x;
  return 1.055 * pow(x, 1.0 / 2.4) - 0.055;
}
static void tk_tonemap_rows(const double *, unsigned char *,
                            long, double, long);
static TK_TARGET void tk_tonemap_rows_avx(const double *,
                                          unsigned char *,
                                          long, double, long);
CAMLprim value caml_trace_tonemap(value col_v, value img_v,
                                  value alpha_v, value params_v,
                                  value dims_v) {
  CAMLparam5(col_v, img_v, alpha_v, params_v, dims_v);
  long w = Long_val(Field(dims_v, 0)), h = Long_val(Field(dims_v, 1));
  long kind = Long_val(Field(dims_v, 2));
  long ch = Wosize_val(dims_v) > 3 ? Long_val(Field(dims_v, 3)) : 3;
  double exposure = Double_field(params_v, 0);
  long n = w * h;
  if (Wosize_val(col_v) < (mlsize_t)(3 * n) ||
      caml_string_length(img_v) < (mlsize_t)(ch * n) ||
      (ch == 4 && caml_string_length(alpha_v) < (size_t)n))
    caml_invalid_argument("trace_tonemap: buffers too small");
  const double *col = &Double_field(col_v, 0);
  unsigned char *img = (unsigned char *)Bytes_val(img_v);
  if (tk_caps() & 1)
    tk_tonemap_rows_avx(col, img, n, exposure, kind);
  else
    tk_tonemap_rows(col, img, n, exposure, kind);
  if (ch == 4) {
    /* straight alpha byte per pixel (upstream cli write_frame) */
    const unsigned char *alpha =
      (const unsigned char *)Bytes_val(alpha_v);
    for (long i = n - 1; i >= 0; i--) {
      img[i * 4 + 3] = alpha[i];
      img[i * 4 + 2] = img[i * 3 + 2];
      img[i * 4 + 1] = img[i * 3 + 1];
      img[i * 4] = img[i * 3];
    }
  }
  CAMLreturn(Val_unit);
}
static __attribute__((always_inline)) void
tk_tonemap_rows_impl(const double *col, unsigned char *img,
                     long n, double exposure, long kind) {
  for (long i = 0; i < n; i++) {
    double c[3] = {col[i] * exposure, col[n + i] * exposure,
                   col[2 * n + i] * exposure};
    if (kind == 0) {
      c[0] = tk_aces(c[0] * 0.8); c[1] = tk_aces(c[1] * 0.8);
      c[2] = tk_aces(c[2] * 0.8);
    } else if (kind == 1) {
      tk_agx(c);
    } else if (kind == 3) {
      for (int r = 0; r < 3; r++)
        c[r] = dclamp(1 - exp(-c[r] * 1.2), 0, 1);
    } else if (kind == 4) {
      double ag[3];
      for (int r = 0; r < 3; r++)
        ag[r] = 0.18 * pow(tk_fmax(c[r], 0) * 6, 1.3);
      tk_agx(ag);
      for (int r = 0; r < 3; r++)
        c[r] = 0.5 * (ag[r] + tk_aces(c[r] * 0.8));
    }
    for (int r = 0; r < 3; r++)
      img[i * 3 + r] = (unsigned char)(int)
        (dclamp(tk_srgb(c[r]), 0, 1) * 255 + 0.5);
  }
}
static void tk_tonemap_rows(const double *col, unsigned char *img,
                            long n, double exposure, long kind) {
  tk_tonemap_rows_impl(col, img, n, exposure, kind);
}
static TK_TARGET void tk_tonemap_rows_avx(const double *col,
                                          unsigned char *img,
                                          long n, double exposure,
                                          long kind) {
  tk_tonemap_rows_impl(col, img, n, exposure, kind);
}
