/* eval_hot_kernel.c -- C backend of the eval hot-kernel abstraction
 * (src/eval_kernel.ml).  Interface/implementation are separate:
 * eval_kernel.ml declares module type KERNEL; this file is the C
 * implementation, an OCaml reference implementation sits beside
 * it for differential checks, and an SA backend can replace this
 * file behind the same signature (not implemented yet, labelled
 * in eval_kernel.ml -- selecting it fails loudly, no fallback).
 *
 * Semantics are bit-exact against the OCaml bodies these kernels
 * replace: same float operations in the same accumulation order
 * (build.sh compiles with -ffp-contract=off), same stable radix
 * order, same hash mixes.  No quality/semantics change.
 *
 * Ops: rand01 (Int64 mix), radix_ord / sort_keys (stable radix
 * over 63-bit OCaml int patterns), bbox, transform (move/scale/
 * rot/axis/affine vertex maps), report_faces / report_tris
 * (volume/area accumulation, directed-edge pairing counts,
 * union-find shells), twice_faces (vertex/face mix hash set).
 * Vertex input is the OCaml Math.v3 array (array of all-float
 * records); face input is flat index + offset arrays, the shape
 * an SA backend would consume after flattening.
 */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>

#if defined(__x86_64__) && defined(__AVX2__)
#include <immintrin.h>
#define EVAL_HAVE_AVX2 1
#else
#define EVAL_HAVE_AVX2 0
#endif

/* ---- rand01: exact Int64 mix of blender_common rand01 ---- */
static uint64_t mix64(uint64_t x) {
  x += 0x9E3779B97F4A7C15ULL;
  x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9ULL;
  x = (x ^ (x >> 27)) * 0x94D049BB133111EBULL;
  return x ^ (x >> 31);
}
CAMLprim double caml_eval_rand01(double i, double seed) {
  double a = i + 0.0, b = seed + 0.0;
  uint64_t ia, ib;
  memcpy(&ia, &a, 8); memcpy(&ib, &b, 8);
  uint64_t h = mix64(ia ^ mix64(ib));
  /* OCaml: float_of_int (Int64.to_int (h >> 11)) -- to_int keeps
     the low 63 bits as signed; h>>11 < 2^53 so it is exact. */
  return (double)(h >> 11) * (1.0 / 9007199254740992.0);
}

CAMLprim value caml_eval_rand01_bc(value i, value seed) {
  return caml_copy_double(caml_eval_rand01(Double_val(i), Double_val(seed)));
}

/* ---- stable radix sort over 63-bit OCaml int patterns ---- */
#define MASK63 0x7fffffffffffffffULL
static uint64_t key63(value v) { return (uint64_t)Long_val(v) & MASK63; }

/* grow-only scratch + radix helpers are defined below
   (report kernels); forward-declared for the sort ops.
   Slot map: 0 edges/fan/fh, 1 radix tmp, 2 parent, 3 used,
   4 ws, 5 fan_ok, 6 cent_ok, 7 twice hs, 8 twice set,
   9/10 sort_keys, 11/12 radix_ord, 13/14/15 open_at,
   16/17/18 faces_stats keyset.  No two live buffers share
   a slot (nested calls: faces_stats -> twice_faces). */
static void *scratch_bytes(int slot, size_t bytes);
static uint64_t *sort_u64(uint64_t *a, uint64_t *b, size_t n);

/* sort_keys: int array in place, ascending 63-bit pattern.
   Was malloc/free + 8 fixed 8-bit passes per call; now the
   shared scratch buffers and sort_u64 (digit width by size,
   high zero passes skipped -- same sorted result). */
CAMLprim value caml_eval_sort_keys(value arr) {
  CAMLparam1(arr);
  mlsize_t n = Wosize_val(arr);
  if (n > 1) {
    uint64_t *src = scratch_bytes(9, n * sizeof(uint64_t));
    uint64_t *dst = scratch_bytes(10, n * sizeof(uint64_t));
    for (mlsize_t i = 0; i < n; i++) src[i] = key63(Field(arr, i));
    uint64_t *sorted = sort_u64(src, dst, n);
    for (mlsize_t i = 0; i < n; i++)
      Field(arr, i) = Val_long((intnat)sorted[i]);
  }
  CAMLreturn(Val_unit);
}

/* radix_ord: stable sort of ord by keys.(ord.(i))
   (csg.ml radix_ord: n<=384 stable sort by signed compare,
    else 8-bit radix passes over the 63-bit pattern). */
CAMLprim value caml_eval_radix_ord(value keys, value ord,
                                   value n_v) {
  CAMLparam3(keys, ord, n_v);
  mlsize_t n = (mlsize_t)Long_val(n_v);
  if (n > 1) {
    intnat *o = scratch_bytes(11, n * sizeof(intnat));
    intnat *buf = scratch_bytes(12, n * sizeof(intnat));
    uint64_t maxk = 0;
    for (mlsize_t i = 0; i < n; i++) {
      o[i] = Long_val(Field(ord, i));
      uint64_t k = key63(Field(keys, o[i]));
      if (k > maxk) maxk = k;
    }
    if (n <= 384) {
      /* stable merge sort, signed key compare: same unique
         stable result as the old insertion sort / OCaml
         Array.stable_sort, O(n log n) instead of O(n^2) */
      intnat *src = o, *dst = buf;
      for (mlsize_t w = 1; w < n; w <<= 1) {
        for (mlsize_t lo = 0; lo < n; lo += 2 * w) {
          mlsize_t mid = lo + w < n ? lo + w : n;
          mlsize_t hi = lo + 2 * w < n ? lo + 2 * w : n;
          mlsize_t i = lo, j = mid, t = lo;
          while (i < mid && j < hi) {
            if (Long_val(Field(keys, src[j]))
                < Long_val(Field(keys, src[i])))
              dst[t++] = src[j++];
            else
              dst[t++] = src[i++];
          }
          while (i < mid) dst[t++] = src[i++];
          while (j < hi) dst[t++] = src[j++];
        }
        intnat *tmp = src; src = dst; dst = tmp;
      }
      if (src != o) memcpy(o, src, n * sizeof(intnat));
    } else {
      intnat *src = o, *dst = buf;
      int passes = 1;
      while (passes < 8 && (maxk >> (passes * 8)) != 0) passes++;
      for (int pass = 0; pass < passes; pass++) {
        size_t cnt[256] = {0};
        int shift = pass * 8;
        for (mlsize_t i = 0; i < n; i++)
          cnt[(key63(Field(keys, src[i])) >> shift) & 0xff]++;
        size_t sum = 0;
        for (int i = 0; i < 256; i++) { size_t c = cnt[i]; cnt[i] = sum; sum += c; }
        for (mlsize_t i = 0; i < n; i++) {
          intnat v = src[i];
          dst[cnt[(key63(Field(keys, v)) >> shift) & 0xff]++] = v;
        }
        intnat *t = src; src = dst; dst = t;
      }
      if (src != o) memcpy(o, src, n * sizeof(intnat));
    }
    for (mlsize_t i = 0; i < n; i++) Field(ord, i) = Val_long(o[i]);
  }
  CAMLreturn(Val_unit);
}

/* ---- bbox over v3 array -> out float array [lox loy loz hix hiy hiz] ---- */
CAMLprim value caml_eval_bbox(value verts, value out) {
  CAMLparam2(verts, out);
  mlsize_t n = Wosize_val(verts);
  double lo[3] = {0, 0, 0}, hi[3] = {0, 0, 0};
  if (n > 0) {
    value p = Field(verts, 0);
    for (int k = 0; k < 3; k++) lo[k] = hi[k] = Double_field(p, k);
    for (mlsize_t i = 1; i < n; i++) {
      value q = Field(verts, i);
      for (int k = 0; k < 3; k++) {
        double v = Double_field(q, k);
        if (v < lo[k]) lo[k] = v;
        if (v > hi[k]) hi[k] = v;
      }
    }
  }
  for (int k = 0; k < 3; k++) {
    Store_double_field(out, k, lo[k]);
    Store_double_field(out, k + 3, hi[k]);
  }
  CAMLreturn(Val_unit);
}

/* ---- transform: new v3 array, exact float op order ----
   mode 0 move   params dx dy dz
   mode 1 scale  params sx sy sz
   mode 2 rot    params cax sax cay say caz saz (x then y then z,
                 blender_common shape_transform rot body)
   mode 3 axis_y (x, z, -y)
   mode 4 axis_x (z, y, -x)
   mode 5 affine params 12 row-major [a b c d; e f g h; i j k l]
                 x' = ((a*x + b*y) + c*z) + d etc. */
CAMLprim value caml_eval_transform(value verts, value mode_v, value params) {
  CAMLparam3(verts, mode_v, params);
  CAMLlocal2(result, rec);
  mlsize_t n = Wosize_val(verts);
  int mode = Int_val(mode_v);
  double prm[12] = {0};
  mlsize_t np = Wosize_val(params);
  for (mlsize_t i = 0; i < np && i < 12; i++) prm[i] = Double_field(params, i);
  result = caml_alloc(n, 0);
  for (mlsize_t i = 0; i < n; i++) {
    value q = Field(verts, i);
    double x = Double_field(q, 0), y = Double_field(q, 1), z = Double_field(q, 2);
    double ox, oy, oz;
    switch (mode) {
      case 0: ox = x + prm[0]; oy = y + prm[1]; oz = z + prm[2]; break;
      case 1: ox = x * prm[0]; oy = y * prm[1]; oz = z * prm[2]; break;
      case 2: {
        double cax = prm[0], sax = prm[1], cay = prm[2],
               say = prm[3], caz = prm[4], saz = prm[5];
        double y1 = cax * y - sax * z, z1 = sax * y + cax * z;
        double x2 = cay * x + say * z1, z2 = -say * x + cay * z1;
        ox = caz * x2 - saz * y1; oy = saz * x2 + caz * y1; oz = z2;
        break;
      }
      case 3: ox = x; oy = z; oz = -y; break;
      case 4: ox = z; oy = y; oz = -x; break;
      default:
        ox = ((prm[0] * x + prm[1] * y) + prm[2] * z) + prm[3];
        oy = ((prm[4] * x + prm[5] * y) + prm[6] * z) + prm[7];
        oz = ((prm[8] * x + prm[9] * y) + prm[10] * z) + prm[11];
        break;
    }
    rec = caml_alloc_small(3, Double_array_tag);
    Store_double_field(rec, 0, ox);
    Store_double_field(rec, 1, oy);
    Store_double_field(rec, 2, oz);
    Store_field(result, i, rec);
  }
  CAMLreturn(result);
}


/* Fused pipe transform chain: per vertex, ops applied in chain
   order with the same formulas as caml_eval_transform modes
   0/1/2 and the rotz mesh_map lambda -- bit-exact vs the
   sequential calls it replaces. ops: [0 dx dy dz] move,
   [1 sx sy sz] scale, [2 c s] rotz,
   [3 cax sax cay say caz saz] rot euler. */
CAMLprim value caml_eval_transform_chain(value verts, value ops_v) {
  CAMLparam2(verts, ops_v);
  CAMLlocal2(result, rec);
  mlsize_t n = Wosize_val(verts);
  mlsize_t nops = Wosize_val(ops_v);
  double ops[256];
  if (nops > 256) nops = 256;
  for (mlsize_t i = 0; i < nops; i++) ops[i] = Double_field(ops_v, i);
  result = caml_alloc(n, 0);
  for (mlsize_t i = 0; i < n; i++) {
    value q = Field(verts, i);
    double x = Double_field(q, 0), y = Double_field(q, 1),
           z = Double_field(q, 2);
    mlsize_t k = 0;
    while (k < nops) {
      int code = (int)ops[k];
      if (code == 0) {
        x += ops[k+1]; y += ops[k+2]; z += ops[k+3]; k += 4;
      } else if (code == 1) {
        x *= ops[k+1]; y *= ops[k+2]; z *= ops[k+3]; k += 4;
      } else if (code == 2) {
        /* rot(deg) is rx */
        double c = ops[k+1], sn = ops[k+2];
        double ny = c * y - sn * z;
        z = sn * y + c * z; y = ny; k += 3;
      } else {
        double cax = ops[k+1], sax = ops[k+2], cay = ops[k+3],
               say = ops[k+4], caz = ops[k+5], saz = ops[k+6];
        double y1 = cax * y - sax * z, z1 = sax * y + cax * z;
        double x2 = cay * x + say * z1, z2 = -say * x + cay * z1;
        x = caz * x2 - saz * y1; y = saz * x2 + caz * y1; z = z2;
        k += 7;
      }
    }
    rec = caml_alloc_small(3, Double_array_tag);
    Store_double_field(rec, 0, x);
    Store_double_field(rec, 1, y);
    Store_double_field(rec, 2, z);
    Store_field(result, i, rec);
  }
  CAMLreturn(result);
}

/* ---- report kernels ---- */
static int uf_root(int *parent, int x) {
  int r = x;
  while (parent[r] != r) r = parent[r];
  while (parent[x] != r) { int nx = parent[x]; parent[x] = r; x = nx; }
  return r;
}
/* Grow-only scratch buffers for the report kernels: the
   eval loop calls them per part, and malloc/free of the
   multi-MB edge/tmp arrays paid mmap+munmap page faults
   every call (bf_allocate ~8% of tree_real).  Single
   threaded, no OCaml callback while a buffer is live;
   slots are per-purpose so nested kernel calls
   (faces_stats -> twice_faces) cannot clobber a live one. */
static void *scratch_buf[24];
static size_t scratch_cap[24];
static void *scratch_bytes(int slot, size_t bytes) {
  if (bytes > scratch_cap[slot]) {
    size_t cap = scratch_cap[slot] ? scratch_cap[slot] : 4096;
    while (cap < bytes) cap *= 2;
    void *nb = realloc(scratch_buf[slot], cap);
    if (!nb) caml_failwith("eval_kernel: oom");
    scratch_buf[slot] = nb; scratch_cap[slot] = cap;
  }
  return scratch_buf[slot];
}
#define SCRATCH_U64(slot, n) \
  ((uint64_t *)scratch_bytes(slot, ((n) ? (n) : 1) * 8))
#define SCRATCH_INT(slot, n) \
  ((int *)scratch_bytes(slot, ((n) ? (n) : 1) * sizeof(int)))
#define SCRATCH_CHAR(slot, n) \
  ((char *)scratch_bytes(slot, (n) ? (n) : 1))
/* radix digit width by size: 16-bit digits pay a 65536-wide
   memset+prefix per pass, which dwarfs the sort itself on
   the small/medium parts checks() meets most. */
static int radix_width(size_t n) {
  return n > 131072 ? 16 : n > 8192 ? 11 : 8;
}
static size_t radix_cnt[65536];
/* radix sort uint64 keys; b is scratch of the same size.
   Returns the buffer holding the sorted keys (a or b). */
static uint64_t *sort_u64(uint64_t *a, uint64_t *b, size_t n) {
  if (n < 2) return a;
  uint64_t maxk = 0;
  for (size_t i = 0; i < n; i++) if (a[i] > maxk) maxk = a[i];
  int width = radix_width(n);
  size_t buckets = (size_t)1 << width;
  uint64_t mask = buckets - 1;
  int passes = 1;
  while (passes * width < 64 && (maxk >> (passes * width)) != 0)
    passes++;
  for (int pass = 0; pass < passes; pass++) {
    memset(radix_cnt, 0, buckets * sizeof(size_t));
    int shift = pass * width;
    for (size_t i = 0; i < n; i++)
      radix_cnt[(a[i] >> shift) & mask]++;
    size_t sum = 0;
    for (size_t i = 0; i < buckets; i++) {
      size_t c = radix_cnt[i]; radix_cnt[i] = sum; sum += c;
    }
    for (size_t i = 0; i < n; i++) {
      uint64_t k = a[i];
      b[radix_cnt[(k >> shift) & mask]++] = k;
    }
    uint64_t *t = a; a = b; b = t;
  }
  return a;
}
/* Directed edges packed at push time: vertex ids are
   < 2^shift (shift from the vertex count, known before the
   face loop), so ((lo<<shift|hi)<<1|dir) fits 63 bits and
   radix-sorts in at most 4 passes of 16 bits (3 for the
   joined meshes here, ids < 2^21).  This replaces an
   edge_t array (16B/edge, 3x over-allocated in faces_stats)
   plus a repack pass in count_edges with one exact-size
   uint64 array.  Same grouping/counts; order within a key
   is irrelevant because only fw/bw totals are read. */
static int edge_shift(size_t maxid) {
  int shift = 1;
  while (shift < 31 && (maxid >> shift) != 0) shift++;
  return shift;
}
static void push_packed(uint64_t *a, size_t *at, int u, int v,
                        int shift) {
  uint64_t lo = (uint64_t)(uint32_t)(u < v ? u : v);
  uint64_t hi = (uint64_t)(uint32_t)(u < v ? v : u);
  a[(*at)++] = (((lo << shift) | hi) << 1) | (u < v ? 1 : 0);
}
/* count packed directed edges: boundary/nonman/unique */
static void count_packed(uint64_t *a, size_t ne,
                         long *boundary, long *nonman,
                         long *unique) {
  *boundary = *nonman = *unique = 0;
  if (ne == 0) return;
  uint64_t *b = SCRATCH_U64(1, ne);
  uint64_t maxk = 0;
  for (size_t i = 0; i < ne; i++) if (a[i] > maxk) maxk = a[i];
  int width = radix_width(ne);
  size_t buckets = (size_t)1 << width;
  uint64_t mask = buckets - 1;
  int passes = 1;
  while (passes * width < 64 && (maxk >> (passes * width)) != 0)
    passes++;
  uint64_t *src = a, *dst = b;
  for (int pass = 0; pass < passes; pass++) {
    memset(radix_cnt, 0, buckets * sizeof(size_t));
    int shift = pass * width;
    for (size_t i = 0; i < ne; i++)
      radix_cnt[(src[i] >> shift) & mask]++;
    size_t sum = 0;
    for (size_t i = 0; i < buckets; i++) {
      size_t c = radix_cnt[i]; radix_cnt[i] = sum; sum += c;
    }
    for (size_t i = 0; i < ne; i++) {
      uint64_t k = src[i];
      dst[radix_cnt[(k >> shift) & mask]++] = k;
    }
    uint64_t *t = src; src = dst; dst = t;
  }
  size_t i = 0;
  while (i < ne) {
    uint64_t key = src[i] >> 1;
    long fw = 0, bw = 0;
    while (i < ne && (src[i] >> 1) == key) {
      if (src[i] & 1) fw++; else bw++;
      i++;
    }
    (*unique)++;
    if (fw + bw == 1) (*boundary)++;
    else if (!(fw == 1 && bw == 1)) (*nonman)++;
  }
}
#define VERT(verts, idx, k) Double_field(Field(verts, idx), k)

/* report_faces: blender_common fast_report semantics.
   verts, face_idx, face_off (nf+1), out_f, out_i
   out_f = [volume]; out_i = [tris boundary nonman unique shells used] */
CAMLprim value caml_eval_report_faces(value verts, value fidx, value foff,
                                      value out_f, value out_i) {
  CAMLparam5(verts, fidx, foff, out_f, out_i);
  mlsize_t nv = Wosize_val(verts);
  mlsize_t nf = Wosize_val(foff) ? Wosize_val(foff) - 1 : 0;
  size_t ne = 0;
  for (mlsize_t f = 0; f < nf; f++)
    ne += (size_t)(Long_val(Field(foff, f + 1)) - Long_val(Field(foff, f)));
  uint64_t *edges = SCRATCH_U64(0, ne);
  int *parent = SCRATCH_INT(2, nv);
  char *used = SCRATCH_CHAR(3, nv);
  memset(used, 0, nv ? nv : 1);
  for (mlsize_t i = 0; i < nv; i++) parent[i] = (int)i;
  int eshift = edge_shift(nv ? nv - 1 : 0);
  size_t at = 0;
  double vol = 0.0;
  double ox = nv ? VERT(verts, 0, 0) : 0.0, oy = nv ? VERT(verts, 0, 1) : 0.0, oz = nv ? VERT(verts, 0, 2) : 0.0;
  long tris = 0;
  for (mlsize_t f = 0; f < nf; f++) {
    intnat s = Long_val(Field(foff, f));
    intnat e = Long_val(Field(foff, f + 1));
    if (e - s < 1) continue;
    int a = (int)Long_val(Field(fidx, s));
    used[a] = 1;
    for (intnat j = s + 1; j < e; j++) {
      int b = (int)Long_val(Field(fidx, j));
      int prev = (int)Long_val(Field(fidx, j - 1));
      used[b] = 1;
      push_packed(edges, &at, prev, b, eshift);
      int ra = uf_root(parent, a), rb = uf_root(parent, b);
      if (ra != rb) parent[ra] = rb;
    }
    push_packed(edges, &at, (int)Long_val(Field(fidx, e - 1)), a, eshift);
    /* fan volume, same order/formula as fast_report */
    if (e - s >= 2) {
      double pax = VERT(verts, a, 0), pay = VERT(verts, a, 1), paz = VERT(verts, a, 2);
      for (intnat j = s + 2; j < e; j++) {
        int prev = (int)Long_val(Field(fidx, j - 1));
        int c = (int)Long_val(Field(fidx, j));
        tris++;
        double pbx = VERT(verts, prev, 0), pby = VERT(verts, prev, 1), pbz = VERT(verts, prev, 2);
        double pcx = VERT(verts, c, 0), pcy = VERT(verts, c, 1), pcz = VERT(verts, c, 2);
        vol += ((pax-ox) * ((pby-pay)*(pcz-paz) - (pbz-paz)*(pcy-pay))
              + (pay-oy) * ((pbz-paz)*(pcx-pax) - (pbx-pax)*(pcz-paz))
              + (paz-oz) * ((pbx-pax)*(pcy-pay) - (pby-pay)*(pcx-pax)));
      }
    }
  }
  long boundary, nonman, unique;
  count_packed(edges, at, &boundary, &nonman, &unique);
  long shells = 0, nused = 0;
  for (mlsize_t i = 0; i < nv; i++)
    if (used[i]) { nused++; if (uf_root(parent, (int)i) == (int)i) shells++; }
  Store_double_field(out_f, 0, vol / 6.0);
  Field(out_i, 0) = Val_long(tris);
  Field(out_i, 1) = Val_long(boundary);
  Field(out_i, 2) = Val_long(nonman);
  Field(out_i, 3) = Val_long(unique);
  Field(out_i, 4) = Val_long(shells);
  Field(out_i, 5) = Val_long(nused);
  CAMLreturn(Val_unit);
}
CAMLprim value caml_eval_report_faces_bc(value *argv, int argn) {
  (void)argn;
  return caml_eval_report_faces(argv[0], argv[1], argv[2], argv[3], argv[4]);
}

/* report_tris: mesh.ml report semantics over a tri index list.
   verts, tri_idx (3*nt), out_f=[volume area],
   out_i=[boundary nonman edges shells used] */
CAMLprim value caml_eval_report_tris(value verts, value tidx,
                                     value out_f, value out_i) {
  CAMLparam4(verts, tidx, out_f, out_i);
  mlsize_t nv = Wosize_val(verts);
  size_t nt = Wosize_val(tidx) / 3;
  uint64_t *edges = SCRATCH_U64(0, 3 * nt);
  int eshift = edge_shift(nv ? nv - 1 : 0);
  int *parent = SCRATCH_INT(2, nv);
  char *used = SCRATCH_CHAR(3, nv);
  memset(used, 0, nv ? nv : 1);
  for (mlsize_t i = 0; i < nv; i++) parent[i] = (int)i;
  size_t at = 0;
  double vol = 0.0, ar = 0.0;
  double ox = nv ? VERT(verts, 0, 0) : 0.0, oy = nv ? VERT(verts, 0, 1) : 0.0, oz = nv ? VERT(verts, 0, 2) : 0.0;
  for (size_t t = 0; t < nt; t++) {
    int a = (int)Long_val(Field(tidx, 3 * t));
    int b = (int)Long_val(Field(tidx, 3 * t + 1));
    int c = (int)Long_val(Field(tidx, 3 * t + 2));
    push_packed(edges, &at, a, b, eshift);
    push_packed(edges, &at, b, c, eshift);
    push_packed(edges, &at, c, a, eshift);
    double pax = VERT(verts, a, 0), pay = VERT(verts, a, 1), paz = VERT(verts, a, 2);
    double pbx = VERT(verts, b, 0), pby = VERT(verts, b, 1), pbz = VERT(verts, b, 2);
    double pcx = VERT(verts, c, 0), pcy = VERT(verts, c, 1), pcz = VERT(verts, c, 2);
    vol += ((pax-ox) * ((pby-pay)*(pcz-paz) - (pbz-paz)*(pcy-pay))
          + (pay-oy) * ((pbz-paz)*(pcx-pax) - (pbx-pax)*(pcz-paz))
          + (paz-oz) * ((pbx-pax)*(pcy-pay) - (pby-pay)*(pcx-pax)));
    double ux = pbx - pax, uy = pby - pay, uz = pbz - paz;
    double vx = pcx - pax, vy = pcy - pay, vz = pcz - paz;
    double cx = uy * vz - uz * vy, cy = uz * vx - ux * vz, cz = ux * vy - uy * vx;
    ar += sqrt(cx * cx + cy * cy + cz * cz) * 0.5;
    used[a] = used[b] = used[c] = 1;
    parent[uf_root(parent, a)] = uf_root(parent, b);
    parent[uf_root(parent, b)] = uf_root(parent, c);
  }
  long boundary, nonman, unique;
  count_packed(edges, at, &boundary, &nonman, &unique);
  long shells = 0, nused = 0;
  for (mlsize_t i = 0; i < nv; i++)
    if (used[i]) { nused++; if (uf_root(parent, (int)i) == (int)i) shells++; }
  Store_double_field(out_f, 0, vol / 6.0);
  Store_double_field(out_f, 1, ar);
  Field(out_i, 0) = Val_long(boundary);
  Field(out_i, 1) = Val_long(nonman);
  Field(out_i, 2) = Val_long(unique);
  Field(out_i, 3) = Val_long(shells);
  Field(out_i, 4) = Val_long(nused);
  CAMLreturn(Val_unit);
}

/* twice_faces: blender_common twice_faces exact hash semantics.
   verts, face_idx, face_off -> bool (>=4 doubled faces) */
CAMLprim value caml_eval_twice_faces(value verts, value fidx, value foff) {
  CAMLparam3(verts, fidx, foff);
  mlsize_t nv = Wosize_val(verts);
  mlsize_t nf = Wosize_val(foff) ? Wosize_val(foff) - 1 : 0;
  const uint64_t gold = 0x9E3779B97F4A7C15ULL;
  uint64_t *hs = SCRATCH_U64(7, nv);
  for (mlsize_t i = 0; i < nv; i++) {
    uint64_t h = 0;
    for (int k = 0; k < 3; k++) {
      double d = VERT(verts, i, k);
      uint64_t bits; memcpy(&bits, &d, 8);
      h = (h ^ bits) * gold;
      h ^= h >> 29;
    }
    hs[i] = h;
  }
  /* Face hashes into an array + radix sort + run counting:
     same duplicate count as the open-addressed set (each
     repeat occurrence counts once), sequential access
     instead of 150k random hash inserts on joined meshes.
     A zero face hash is the set's empty sentinel and has
     quirky counting there, so that (vanishingly rare) case
     keeps the original set loop verbatim. */
  uint64_t *fh = SCRATCH_U64(0, nf);
  size_t nf2 = 0;
  int any_zero = 0;
  for (mlsize_t f = 0; f < nf; f++) {
    intnat s = Long_val(Field(foff, f));
    intnat e = Long_val(Field(foff, f + 1));
    if (e - s < 1) continue;
    uint64_t h = 1;
    uint64_t a = hs[Long_val(Field(fidx, e - 1))];
    for (intnat j = s; j < e; j++) {
      uint64_t b = hs[Long_val(Field(fidx, j))];
      uint64_t ee = (((a << 21) | (a >> 43)) ^ b) * gold;
      h += ee ^ (ee >> 32);
      a = b;
    }
    if (h == 0) any_zero = 1;
    fh[nf2++] = h;
  }
  long n = 0;
  if (any_zero) {
    size_t size = 16;
    while (size < nf * 2) size *= 2;
    uint64_t *set = SCRATCH_U64(8, size);
    memset(set, 0, size * sizeof(uint64_t));
    size_t mask = size - 1;
    for (size_t f = 0; f < nf2 && n < 4; f++) {
      uint64_t h = fh[f];
      size_t i = (size_t)((h * gold) & (uint64_t)mask);
      while (set[i] != 0 && set[i] != h) i = (i + 1) & mask;
      if (set[i] == h) n++;
      set[i] = h;
    }
  } else if (nf2 >= 2) {
    uint64_t *scratch = SCRATCH_U64(1, nf2);
    uint64_t *sorted = sort_u64(fh, scratch, nf2);
    for (size_t i = 1; i < nf2 && n < 4; i++)
      if (sorted[i] == sorted[i - 1]) n++;
  }
  CAMLreturn(Val_bool(n >= 4));
}

/* quad_splits: mesh.ml quad_split per quad face, exact formula.
   verts, face_idx, face_off, out_ws (nf ints; 0 non-quad,
   1/2 warped diagonal, 3 flat) */
static int quad_split_one(double p[4][3]) {
  double nx = ((p[0][1]-p[1][1])*(p[0][2]+p[1][2])
             + (p[1][1]-p[2][1])*(p[1][2]+p[2][2]))
            + (p[2][1]-p[3][1])*(p[2][2]+p[3][2])
            + (p[3][1]-p[0][1])*(p[3][2]+p[0][2]);
  double ny = ((p[0][2]-p[1][2])*(p[0][0]+p[1][0])
             + (p[1][2]-p[2][2])*(p[1][0]+p[2][0]))
            + (p[2][2]-p[3][2])*(p[2][0]+p[3][0])
            + (p[3][2]-p[0][2])*(p[3][0]+p[0][0]);
  double nz = ((p[0][0]-p[1][0])*(p[0][1]+p[1][1])
             + (p[1][0]-p[2][0])*(p[1][1]+p[2][1]))
            + (p[2][0]-p[3][0])*(p[2][1]+p[3][1])
            + (p[3][0]-p[0][0])*(p[3][1]+p[0][1]);
  /* Decision-identical sqrt avoidance: the original form
     normalised n (1 sqrt), took 4 edge lengths (4 sqrt) and
     e_sum (2 sqrt) per quad -- 500k quads on tree_real.
     Comparisons are done squared with a 1e-9 relative
     margin; inside the margin (or on over/underflow) the
     exact original sqrt form decides, so every return
     value is bit-identical to the OCaml reference. */
  double nl2 = nx*nx + ny*ny + nz*nz;
  /* nl < 1e-300 iff nl2 underflowed to 0 (smallest positive
     nl2 gives nl > 1e-162): then n = 0 and cr = 0 <= rhs */
  if (nl2 == 0.0) return 0;
  double e[4][3], l2[4];
  for (int i = 0; i < 4; i++) {
    int j = (i + 1) & 3;
    for (int k = 0; k < 3; k++) e[i][k] = p[j][k] - p[i][k];
    l2[i] = e[i][0]*e[i][0] + e[i][1]*e[i][1] + e[i][2]*e[i][2];
  }
  for (int i = 0; i < 4; i++) {
    int j = (i + 1) & 3;
    /* cr_unscaled = cr * nl; test cr <= 1e-9 * li * lj */
    double cru = (e[i][1]*e[j][2] - e[i][2]*e[j][1]) * nx
               + (e[i][2]*e[j][0] - e[i][0]*e[j][2]) * ny
               + (e[i][0]*e[j][1] - e[i][1]*e[j][0]) * nz;
    if (cru <= 0.0) return 0;
    double lhs = cru * cru;
    double rhs = 1e-18 * l2[i] * l2[j] * nl2;
    if (lhs < rhs * (1.0 - 1e-9)) return 0;
    if (!(lhs > rhs * (1.0 + 1e-9))) {
      /* margin / non-finite: exact original decision */
      double nl = sqrt(nl2);
      double inv = 1.0 / nl;
      double cr = (e[i][1]*e[j][2] - e[i][2]*e[j][1]) * (nx * inv)
                + (e[i][2]*e[j][0] - e[i][0]*e[j][2]) * (ny * inv)
                + (e[i][0]*e[j][1] - e[i][1]*e[j][0]) * (nz * inv);
      if (cr <= 1e-9 * (sqrt(l2[i]) * sqrt(l2[j]))) return 0;
    }
  }
  double d02[3], d13[3];
  for (int k = 0; k < 3; k++) {
    d02[k] = p[2][k] - p[0][k];
    d13[k] = p[3][k] - p[1][k];
  }
  double cx = d02[1]*(p[3][2]-p[0][2]) - d02[2]*(p[3][1]-p[0][1]);
  double cy = d02[2]*(p[3][0]-p[0][0]) - d02[0]*(p[3][2]-p[0][2]);
  double cz = d02[0]*(p[3][1]-p[0][1]) - d02[1]*(p[3][0]-p[0][0]);
  double dot = fabs(e[0][0]*cx + e[0][1]*cy + e[0][2]*cz);
  double l02 = d02[0]*d02[0] + d02[1]*d02[1] + d02[2]*d02[2];
  double l13 = d13[0]*d13[0] + d13[1]*d13[1] + d13[2]*d13[2];
  /* e_sum^2 = l02 + l13 + 2*sqrt(l02*l13): one sqrt, then
     compare dot^2 against 1e-12 * e_sum^6 with margin */
  double es2 = l02 + l13 + 2.0 * sqrt(l02 * l13);
  double lhs = dot * dot;
  double rhs = 1e-12 * es2 * es2 * es2;
  if (lhs < rhs * (1.0 - 1e-9)) return 3;
  if (!(lhs > rhs * (1.0 + 1e-9))) {
    double e_sum = sqrt(l02) + sqrt(l13);
    if (dot <= 1e-6 * e_sum * e_sum * e_sum) return 3;
  }
  return l13 < l02 ? 2 : 1;
}
CAMLprim value caml_eval_quad_splits(value verts, value fidx,
                                     value foff, value out) {
  CAMLparam4(verts, fidx, foff, out);
  mlsize_t nf = Wosize_val(foff) ? Wosize_val(foff) - 1 : 0;
  for (mlsize_t f = 0; f < nf; f++) {
    intnat s = Long_val(Field(foff, f));
    intnat e = Long_val(Field(foff, f + 1));
    int w = 0;
    if (e - s == 4) {
      double p[4][3];
      for (int i = 0; i < 4; i++) {
        int idx = (int)Long_val(Field(fidx, s + i));
        for (int k = 0; k < 3; k++) p[i][k] = VERT(verts, idx, k);
      }
      w = quad_split_one(p);
    }
    Field(out, f) = Val_int(w);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value caml_eval_caps(value unit) {
  (void)unit;
  return Val_int(EVAL_HAVE_AVX2);
}

/* open_at: first boundary/non-manifold edge in first-seen
   order (upstream report open_at); out=[mx my mz], bool.
   Packed-key open-addressing table + insertion-order array;
   replaces per-edge tuple-key Hashtbl in OCaml. */
CAMLprim value caml_eval_open_at(value verts, value fidx,
                                 value foff, value out) {
  CAMLparam4(verts, fidx, foff, out);
  mlsize_t nf = Wosize_val(foff) ? Wosize_val(foff) - 1 : 0;
  size_t ne = nf ? (size_t)Long_val(Field(foff, nf)) : 0;
  size_t cap = 16;
  while (cap < ne * 2 + 16) cap <<= 1;
  uint64_t *keys = SCRATCH_U64(13, cap);
  int *cnts = SCRATCH_INT(14, cap);
  uint64_t *order = SCRATCH_U64(15, ne);
  size_t norder = 0;
  memset(keys, 0xff, cap * sizeof(uint64_t));
  memset(cnts, 0, cap * sizeof(int));
  for (mlsize_t f = 0; f < nf; f++) {
    intnat s = Long_val(Field(foff, f));
    intnat e = Long_val(Field(foff, f + 1));
    intnat k = e - s;
    for (intnat i = 0; i < k; i++) {
      intnat a = Long_val(Field(fidx, s + i));
      intnat b = Long_val(Field(fidx, s + (i + 1) % k));
      uint64_t lo = (uint64_t)(a < b ? a : b);
      uint64_t hi = (uint64_t)(a < b ? b : a);
      uint64_t key = (lo << 32) | hi;
      size_t h = (size_t)((key * 0x9E3779B97F4A7C15ULL) >> 32)
                 & (cap - 1);
      while (keys[h] != UINT64_MAX && keys[h] != key)
        h = (h + 1) & (cap - 1);
      if (keys[h] == UINT64_MAX) {
        keys[h] = key; order[norder++] = key;
      }
      cnts[h]++;
    }
  }
  int found = 0;
  for (size_t i = 0; i < norder && !found; i++) {
    uint64_t key = order[i];
    size_t h = (size_t)((key * 0x9E3779B97F4A7C15ULL) >> 32)
               & (cap - 1);
    while (keys[h] != key) h = (h + 1) & (cap - 1);
    if (cnts[h] != 2) {
      int a = (int)(key >> 32), b = (int)(key & 0xffffffffULL);
      for (int k = 0; k < 3; k++)
        Store_double_field(out, k,
          (VERT(verts, a, k) + VERT(verts, b, k)) * 0.5);
      found = 1;
    }
  }
  CAMLreturn(Val_bool(found));
}

/* faces_stats: report_faces + twice_faces + bbox in one
   kernel call (checks/post_warnings share the result), plus
   exact Mesh.report tri volume/area when every face
   triangulates the direct way (tri_idx_uncached non-fallback
   path: tri / split quad with splits() diagonal-flip rule /
   convex non-collinear fan).  Then boundary/nonman/edges are
   the tri edge counts (poly edges + diagonals both ways =
   report_tris edge multiset), so checks() and scene_parts
   share one edge sort instead of stats + report_tris +
   quad_splits + splits hash tables.  tri_ok=0 (ear-clip
   fallback face or a <3-gon) keeps poly counts, and
   Mesh.report takes its old path.
   out_f=[fan_volume lox loy loz hix hiy hiz tri_volume area]
   out_i=[tris boundary nonman edges shells used twice tri_ok] */
typedef struct { uint64_t *keys; int *cnts; char *occ;
                 size_t cap; } keyset;
static void ks_init(keyset *ks, size_t want) {
  ks->cap = 16;
  while (ks->cap < want * 2 + 16) ks->cap <<= 1;
  ks->keys = SCRATCH_U64(16, ks->cap);
  ks->cnts = SCRATCH_INT(17, ks->cap);
  ks->occ = SCRATCH_CHAR(18, ks->cap);
  memset(ks->cnts, 0, ks->cap * sizeof(int));
  memset(ks->occ, 0, ks->cap);
}
static size_t ks_slot(keyset *ks, uint64_t key) {
  size_t h = (size_t)((key * 0x9E3779B97F4A7C15ULL) >> 32)
             & (ks->cap - 1);
  while (ks->occ[h] && ks->keys[h] != key)
    h = (h + 1) & (ks->cap - 1);
  return h;
}
static void ks_free(keyset *ks) {
  (void)ks; /* scratch slots 16/17/18, grow-only */
}
static uint64_t diag_key(int a, int b) {
  int lo = a < b ? a : b, hi = a < b ? b : a;
  return ((uint64_t)(uint32_t)lo << 32) | (uint32_t)hi;
}
/* mesh.ml face_normal + convexity_in, exact float order */
static int face_convex(value verts, value fidx, intnat s,
                       intnat k, int *collinear) {
  double nx = 0, ny = 0, nz = 0;
  for (intnat i = 0; i < k; i++) {
    int p = (int)Long_val(Field(fidx, s + i));
    int q = (int)Long_val(Field(fidx, s + (i + 1) % k));
    nx += (VERT(verts, p, 1) - VERT(verts, q, 1))
        * (VERT(verts, p, 2) + VERT(verts, q, 2));
    ny += (VERT(verts, p, 2) - VERT(verts, q, 2))
        * (VERT(verts, p, 0) + VERT(verts, q, 0));
    nz += (VERT(verts, p, 0) - VERT(verts, q, 0))
        * (VERT(verts, p, 1) + VERT(verts, q, 1));
  }
  double l = sqrt(nx * nx + ny * ny + nz * nz);
  if (l < 1e-300) { nx = ny = nz = 0; }
  else { double inv = 1.0 / l; nx *= inv; ny *= inv; nz *= inv; }
  *collinear = 0;
  if (k < 2) { *collinear = (k == 1); return 1; }
  int b = (int)Long_val(Field(fidx, s + 1));
  int a0 = (int)Long_val(Field(fidx, s));
  double e2x = VERT(verts, b, 0) - VERT(verts, a0, 0);
  double e2y = VERT(verts, b, 1) - VERT(verts, a0, 1);
  double e2z = VERT(verts, b, 2) - VERT(verts, a0, 2);
  double l2 = sqrt(e2x * e2x + e2y * e2y + e2z * e2z);
  for (intnat i = 0; i < k; i++) {
    double e1x = e2x, e1y = e2y, e1z = e2z, l1 = l2;
    int c = (int)Long_val(Field(fidx, s + (i + 2) % k));
    e2x = VERT(verts, c, 0) - VERT(verts, b, 0);
    e2y = VERT(verts, c, 1) - VERT(verts, b, 1);
    e2z = VERT(verts, c, 2) - VERT(verts, b, 2);
    l2 = sqrt(e2x * e2x + e2y * e2y + e2z * e2z);
    b = c;
    double cr = (e1y * e2z - e1z * e2y) * nx
              + (e1z * e2x - e1x * e2z) * ny
              + (e1x * e2y - e1y * e2x) * nz;
    double scale = l1 * l2;
    if (cr < -1e-9 * scale) return 0;
    if (cr <= 1e-9 * scale) *collinear = 1;
  }
  return 1;
}
CAMLprim value caml_eval_faces_stats(value verts, value fidx,
                                     value foff, value out_f,
                                     value out_i) {
  CAMLparam5(verts, fidx, foff, out_f, out_i);
  mlsize_t nv = Wosize_val(verts);
  mlsize_t nf = Wosize_val(foff) ? Wosize_val(foff) - 1 : 0;
  int *ws = SCRATCH_INT(4, nf);
  char *fan_ok = SCRATCH_CHAR(5, nf);
  char *cent_ok = SCRATCH_CHAR(6, nf);
  memset(ws, 0, (nf ? nf : 1) * sizeof(int));
  memset(fan_ok, 0, nf ? nf : 1);
  memset(cent_ok, 0, nf ? nf : 1);
  long ncent = 0;
  int tri_ok = 1, any_warped = 0;
  size_t nwarp = 0;
  for (mlsize_t f = 0; f < nf; f++) {
    intnat s = Long_val(Field(foff, f));
    intnat k = Long_val(Field(foff, f + 1)) - s;
    if (k < 3) { tri_ok = 0; continue; }
    if (k == 4) {
      double p[4][3];
      for (int i = 0; i < 4; i++) {
        int idx = (int)Long_val(Field(fidx, s + i));
        for (int j = 0; j < 3; j++) p[i][j] = VERT(verts, idx, j);
      }
      ws[f] = quad_split_one(p);
      if (ws[f] == 1 || ws[f] == 2) { any_warped = 1; nwarp++; }
    }
    if (ws[f] == 0 && k != 3) {
      int collinear;
      if (face_convex(verts, fidx, s, k, &collinear)) {
        if (!collinear) fan_ok[f] = 1;
        else { cent_ok[f] = 1; ncent++; }
      } else tri_ok = 0;
    }
  }
  if (any_warped) {
    /* splits(): flip a warped diagonal already taken by a
       fan diagonal or an earlier warped quad.  Equivalent
       form of the counts/fan/seen rule: every occurrence
       after the first flips (seen holds it, or fan does),
       the first flips iff its key is a fan diagonal.  Fan
       keys go in a radix-sorted array (binary search)
       instead of a hash set over all faces; seen stays a
       hash set sized by warped quads only. */
    size_t nfan = 0;
    for (mlsize_t f = 0; f < nf; f++) {
      intnat k = Long_val(Field(foff, f + 1))
               - Long_val(Field(foff, f));
      if (ws[f] == 3) nfan += 1;
      else if (k > 4 && fan_ok[f]) nfan += (size_t)(k - 3);
    }
    uint64_t *fan = SCRATCH_U64(0, nfan);
    uint64_t *scratch = SCRATCH_U64(1, nfan);
    size_t at_fan = 0;
    for (mlsize_t f = 0; f < nf; f++) {
      intnat s = Long_val(Field(foff, f));
      intnat k = Long_val(Field(foff, f + 1)) - s;
      if (ws[f] == 3 || (k > 4 && fan_ok[f])) {
        int a0 = (int)Long_val(Field(fidx, s));
        for (intnat j = 2; j <= k - 2; j++) {
          int aj = (int)Long_val(Field(fidx, s + j));
          fan[at_fan++] = diag_key(a0, aj);
        }
      }
    }
    uint64_t *fan_sorted = sort_u64(fan, scratch, nfan);
    keyset seen;
    ks_init(&seen, nwarp);
    for (mlsize_t f = 0; f < nf; f++) {
      if (ws[f] == 1 || ws[f] == 2) {
        intnat s = Long_val(Field(foff, f));
        int a = (int)Long_val(Field(fidx, s + ws[f] - 1));
        int b = (int)Long_val(Field(fidx, s + ws[f] + 1));
        uint64_t key = diag_key(a, b);
        size_t hs = ks_slot(&seen, key);
        int repeat = seen.occ[hs] && seen.keys[hs] == key;
        if (!repeat) {
          seen.occ[hs] = 1; seen.keys[hs] = key;
        }
        int in_fan = 0;
        if (!repeat && nfan > 0) {
          size_t lo = 0, hi = nfan;
          while (lo < hi) {
            size_t mid = lo + (hi - lo) / 2;
            if (fan_sorted[mid] < key) lo = mid + 1;
            else hi = mid;
          }
          in_fan = lo < nfan && fan_sorted[lo] == key;
        }
        if (repeat || in_fan)
          ws[f] = ws[f] == 1 ? 2 : 1;
      }
    }
    ks_free(&seen);
  }
  size_t ne = nf ? (size_t)Long_val(Field(foff, nf)) : 0;
  /* exact edge count: poly edges + diagonal pairs (centroid
     spokes 2k, quad diagonal 2, fan diagonals 2(k-3)) */
  size_t ne_tot = ne;
  if (tri_ok) {
    for (mlsize_t f = 0; f < nf; f++) {
      intnat k = Long_val(Field(foff, f + 1))
               - Long_val(Field(foff, f));
      if (k < 3) continue;
      if (cent_ok[f]) ne_tot += 2 * (size_t)k;
      else if (ws[f]) ne_tot += 2;
      else if (k > 3) ne_tot += 2 * (size_t)(k - 3);
    }
  }
  uint64_t *edges = SCRATCH_U64(0, ne_tot);
  int eshift = edge_shift(ncent ? nv + (size_t)ncent - 1
                                 : (nv ? nv - 1 : 0));
  int *parent = SCRATCH_INT(2, nv);
  char *used = SCRATCH_CHAR(3, nv);
  memset(used, 0, nv ? nv : 1);
  for (mlsize_t i = 0; i < nv; i++) parent[i] = (int)i;
  size_t at = 0;
  double vol = 0.0, tvol = 0.0, area = 0.0;
  double ox = nv ? VERT(verts, 0, 0) : 0.0, oy = nv ? VERT(verts, 0, 1) : 0.0, oz = nv ? VERT(verts, 0, 2) : 0.0;
  long tris = 0, cent_at = 0;
  for (mlsize_t f = 0; f < nf; f++) {
    intnat s = Long_val(Field(foff, f));
    intnat e = Long_val(Field(foff, f + 1));
    intnat k = e - s;
    if (k < 1) continue;
    int a = (int)Long_val(Field(fidx, s));
    used[a] = 1;
    for (intnat j = s + 1; j < e; j++) {
      int b = (int)Long_val(Field(fidx, j));
      int prev = (int)Long_val(Field(fidx, j - 1));
      used[b] = 1;
      push_packed(edges, &at, prev, b, eshift);
      int ra = uf_root(parent, a), rb = uf_root(parent, b);
      if (ra != rb) parent[ra] = rb;
    }
    push_packed(edges, &at, (int)Long_val(Field(fidx, e - 1)), a, eshift);
    if (k >= 3) {
      double pax = VERT(verts, a, 0), pay = VERT(verts, a, 1),
             paz = VERT(verts, a, 2);
      for (intnat j = s + 2; j < e; j++) {
        int prev = (int)Long_val(Field(fidx, j - 1));
        int c = (int)Long_val(Field(fidx, j));
        tris++;
        double pbx = VERT(verts, prev, 0), pby = VERT(verts, prev, 1),
               pbz = VERT(verts, prev, 2);
        double pcx = VERT(verts, c, 0), pcy = VERT(verts, c, 1),
               pcz = VERT(verts, c, 2);
        vol += ((pax-ox) * ((pby-pay)*(pcz-paz) - (pbz-paz)*(pcy-pay))
              + (pay-oy) * ((pbz-paz)*(pcx-pax) - (pbx-pax)*(pcz-paz))
              + (paz-oz) * ((pbx-pax)*(pcy-pay) - (pby-pay)*(pcx-pax)));
      }
    }
    if (tri_ok && k >= 3 && cent_ok[f]) {
      /* convex collinear: tri_mesh centroid fan (ci, ai, ai+1),
         centroid = average in face order; spokes pair up */
      double cx = 0, cy = 0, cz = 0;
      for (intnat j = s; j < e; j++) {
        int idx = (int)Long_val(Field(fidx, j));
        cx += VERT(verts, idx, 0); cy += VERT(verts, idx, 1);
        cz += VERT(verts, idx, 2);
      }
      double inv = 1.0 / (double)k;
      cx *= inv; cy *= inv; cz *= inv;
      int ci = (int)nv + (int)cent_at++;
      tris += 2; /* fan counted k-2, centroid fan is k */
      for (intnat t = 0; t < k; t++) {
        int ib = (int)Long_val(Field(fidx, s + t));
        int ic = (int)Long_val(Field(fidx, s + (t + 1) % k));
        push_packed(edges, &at, ci, ib, eshift);
        push_packed(edges, &at, ib, ci, eshift);
        double pbx = VERT(verts, ib, 0), pby = VERT(verts, ib, 1),
               pbz = VERT(verts, ib, 2);
        double pcx = VERT(verts, ic, 0), pcy = VERT(verts, ic, 1),
               pcz = VERT(verts, ic, 2);
        tvol += ((cx-ox) * ((pby-cy)*(pcz-cz) - (pbz-cz)*(pcy-cy))
               + (cy-oy) * ((pbz-cz)*(pcx-cx) - (pbx-cx)*(pcz-cz))
               + (cz-oz) * ((pbx-cx)*(pcy-cy) - (pby-cy)*(pcx-cx)));
        double ux = pbx - cx, uy = pby - cy, uz = pbz - cz;
        double vx = pcx - cx, vy = pcy - cy, vz = pcz - cz;
        double ax = uy * vz - uz * vy, ay = uz * vx - ux * vz,
               az = ux * vy - uy * vx;
        area += sqrt(ax * ax + ay * ay + az * az) * 0.5;
      }
    } else if (tri_ok && k >= 3) {
      /* tri volume/area in tri_idx order + diagonal edges */
      int idx[4];
      int w = ws[f] == 3 ? 1 : ws[f];
      int ntri = (k == 3) ? 1 : (w ? 2 : (int)k - 2);
      for (int t = 0; t < ntri; t++) {
        int ia, ib, ic;
        if (k == 3) {
          ia = (int)Long_val(Field(fidx, s));
          ib = (int)Long_val(Field(fidx, s + 1));
          ic = (int)Long_val(Field(fidx, s + 2));
        } else if (w) {
          ia = (int)Long_val(Field(fidx, s + (w - 1) % 4));
          ib = (int)Long_val(Field(fidx, s + (w + t) % 4));
          ic = (int)Long_val(Field(fidx, s + (w + 1 + t) % 4));
          if (t == 0) {
            push_packed(edges, &at, ic, ia, eshift);
            push_packed(edges, &at, ia, ic, eshift);
          }
        } else {
          ia = a;
          ib = (int)Long_val(Field(fidx, s + t + 1));
          ic = (int)Long_val(Field(fidx, s + t + 2));
          if (t > 0) {
            push_packed(edges, &at, ia, ib, eshift);
            push_packed(edges, &at, ib, ia, eshift);
          }
        }
        (void)idx;
        double pax = VERT(verts, ia, 0), pay = VERT(verts, ia, 1),
               paz = VERT(verts, ia, 2);
        double pbx = VERT(verts, ib, 0), pby = VERT(verts, ib, 1),
               pbz = VERT(verts, ib, 2);
        double pcx = VERT(verts, ic, 0), pcy = VERT(verts, ic, 1),
               pcz = VERT(verts, ic, 2);
        tvol += ((pax-ox) * ((pby-pay)*(pcz-paz) - (pbz-paz)*(pcy-pay))
               + (pay-oy) * ((pbz-paz)*(pcx-pax) - (pbx-pax)*(pcz-paz))
               + (paz-oz) * ((pbx-pax)*(pcy-pay) - (pby-pay)*(pcx-pax)));
        double ux = pbx - pax, uy = pby - pay, uz = pbz - paz;
        double vx = pcx - pax, vy = pcy - pay, vz = pcz - paz;
        double cx = uy * vz - uz * vy, cy = uz * vx - ux * vz,
               cz = ux * vy - uy * vx;
        area += sqrt(cx * cx + cy * cy + cz * cz) * 0.5;
      }
    }
  }
  long boundary, nonman, unique;
  count_packed(edges, at, &boundary, &nonman, &unique);
  long shells = 0, nused = 0;
  for (mlsize_t i = 0; i < nv; i++)
    if (used[i]) { nused++; if (uf_root(parent, (int)i) == (int)i) shells++; }
  Store_double_field(out_f, 0, vol / 6.0);
  Field(out_i, 0) = Val_long(tris);
  Field(out_i, 1) = Val_long(boundary);
  Field(out_i, 2) = Val_long(nonman);
  Field(out_i, 3) = Val_long(unique);
  Field(out_i, 4) = Val_long(shells);
  Field(out_i, 5) = Val_long(nused + (tri_ok ? ncent : 0));
  Store_double_field(out_f, 7, tvol / 6.0);
  Store_double_field(out_f, 8, area);
  Field(out_i, 7) = Val_int(tri_ok);
  /* bbox inline into out_f[1..6] (caml_eval_bbox semantics,
     same init/comparison order; no float-array alloc) */
  {
    double lo[3] = {0, 0, 0}, hi[3] = {0, 0, 0};
    if (nv > 0) {
      for (int k = 0; k < 3; k++)
        lo[k] = hi[k] = VERT(verts, 0, k);
      for (mlsize_t i = 1; i < nv; i++) {
        for (int k = 0; k < 3; k++) {
          double v = VERT(verts, i, k);
          if (v < lo[k]) lo[k] = v;
          if (v > hi[k]) hi[k] = v;
        }
      }
    }
    for (int k = 0; k < 3; k++) {
      Store_double_field(out_f, k + 1, lo[k]);
      Store_double_field(out_f, k + 4, hi[k]);
    }
  }
  value tw = caml_eval_twice_faces(verts, fidx, foff);
  Field(out_i, 6) = Val_int(Bool_val(tw) ? 1 : 0);
  CAMLreturn(Val_unit);
}
CAMLprim value caml_eval_faces_stats_bc(value *argv, int argn) {
  (void)argn;
  return caml_eval_faces_stats(argv[0], argv[1], argv[2],
                               argv[3], argv[4]);
}

/* ---- terrain_grid: blender_common terrain verbatim ----
   hash3/value_noise (render.ml) + terrain_h fbm + normalise/
   falloff/flat pass. Int64 ops wrap in uint64, same bits.
   params=[sx sy height f seed oct ridged falloff long
           fx fy fr dip zb]; out z per grid vertex, w=nx+3. */
static double hash3_c(int64_t x, int64_t y, int64_t z) {
  uint64_t h = ((uint64_t)x * 73856093ULL)
    ^ (((uint64_t)y * 19349663ULL) ^ ((uint64_t)z * 83492791ULL));
  h ^= h >> 33; h *= 0xff51afd7ed558ccdULL;
  h ^= h >> 33; h *= 0xc4ceb9fe1a85ec53ULL;
  h ^= h >> 33;
  return (double)(h & 0xFFFFFFULL) / 16777216.0;
}
static double smooth_t_c(double t) { return t * t * (3.0 - 2.0 * t); }
static void value_noise_c(double px, double py, double pz,
                          double *ov, double *ogx, double *ogy) {
  double xi = floor(px), yi = floor(py), zi = floor(pz);
  double tx = px - xi, ty = py - yi, tz = pz - zi;
  double fx = smooth_t_c(tx), fy = smooth_t_c(ty),
         fz = smooth_t_c(tz);
  int64_t x = (int64_t)xi, y = (int64_t)yi, z = (int64_t)zi;
  double c000 = hash3_c(x, y, z),     c100 = hash3_c(x+1, y, z);
  double c010 = hash3_c(x, y+1, z),   c110 = hash3_c(x+1, y+1, z);
  double c001 = hash3_c(x, y, z+1),   c101 = hash3_c(x+1, y, z+1);
  double c011 = hash3_c(x, y+1, z+1), c111 = hash3_c(x+1, y+1, z+1);
  double k1 = c100 - c000, k2 = c010 - c000, k3 = c001 - c000;
  double k4 = c110 - c010 - k1, k5 = c011 - c001 - k2;
  double k6 = c101 - c001 - k1;
  double k7 = c111 - c011 - c101 + c001 - k4;
  *ov = c000 + k1*fx + k2*fy + k3*fz + k4*fx*fy
        + k5*fy*fz + k6*fz*fx + k7*fx*fy*fz;
  *ogx = 6.0*tx*(1.0-tx)*(k1 + k4*fy + k6*fz + k7*fy*fz);
  *ogy = 6.0*ty*(1.0-ty)*(k2 + k4*fx + k5*fz + k7*fx*fz);
}
static double clamp_c(double x, double lo, double hi) {
  double m = hi < x ? hi : x;
  return lo > m ? lo : m;
}
CAMLprim value caml_eval_terrain_grid(value nx_v, value ny_v,
                                      value prm, value out) {
  CAMLparam4(nx_v, ny_v, prm, out);
  int nx = Int_val(nx_v), ny = Int_val(ny_v);
  double sx = Double_field(prm, 0), sy = Double_field(prm, 1),
         height = Double_field(prm, 2), f = Double_field(prm, 3),
         seed = Double_field(prm, 4);
  int oct = (int)Double_field(prm, 5);
  double ridged = Double_field(prm, 6),
         falloff = Double_field(prm, 7), lng = Double_field(prm, 8),
         fx0 = Double_field(prm, 9), fy0 = Double_field(prm, 10),
         fr = Double_field(prm, 11), dip = Double_field(prm, 12),
         zb = Double_field(prm, 13);
  int w = nx + 3;
  double lo = 1e300, hi = -1e300;
  for (int k = 0; k < w * (ny + 1); k++) {
    int i = k % w;
    int ix = i > nx ? (nx + 2 - i) * nx : i;
    double x = sx * ((double)ix / (double)nx - 0.5);
    double y = sy * ((double)(k / w) / (double)ny - 0.5);
    double h;
    if (i > nx) {
      h = zb;
    } else {
      double px = x / f + 0.37, py = y / f + 0.61;
      double z = seed * 3.71 + 0.5;
      double s = 0.0, a = 0.5, wt = 1.0, gx = 0.0, gy = 0.0;
      for (int o = 0; o < oct; o++) {
        double n, dnx, dny;
        value_noise_c(px, py, z, &n, &dnx, &dny);
        double r = 1.0 - fabs(2.0 * n - 1.0);
        r = r * r * wt;
        wt = clamp_c(r * 2.0, 0.0, 1.0);
        gx += dnx * a;
        gy += dny * a;
        s += a * (ridged * r
             + (1.0 - ridged) * (2.0 * n - 1.0)
               / (1.0 + gx * gx + gy * gy));
        double qx = px * 1.6 - py * 1.2 + 3.1;
        py = px * 1.2 + py * 1.6 + 7.7;
        px = qx;
        a *= 0.5;
      }
      h = s;
      if (h < lo) lo = h;
      if (h > hi) hi = h;
    }
    Store_double_field(out, k, h);
  }
  double span = hi - lo;
  if (span < 1e-9) span = 1e-9;
  double fden = falloff * lng;
  if (fden < 1e-12) fden = 1e-12;
  double frden = fr < 1e-12 ? 1e-12 : fr;
  for (int k = 0; k < w * (ny + 1); k++) {
    int i = k % w;
    if (i > nx) continue;
    double x = sx * ((double)i / (double)nx - 0.5);
    double y = sy * ((double)(k / w) / (double)ny - 0.5);
    double h = (Double_field(out, k) - lo) / span;
    h = h * sqrt(h) * height;
    double d1 = sx * 0.5 - fabs(x), d2 = sy * 0.5 - fabs(y);
    double d = (d1 < d2 ? d1 : d2) / fden;
    double t = clamp_c((d - 0.0) / (1.0 - 0.0), 0.0, 1.0);
    h = h * (t * t * (3.0 - 2.0 * t));
    double dx = x - fx0, dy = y - fy0;
    d = sqrt(pow(dx, 2.0) + pow(dy, 2.0)) / frden;
    double bb = 1.0 - d * d;
    if (bb < 0.0) bb = 0.0;
    double b = dip * bb;
    t = clamp_c((d - 1.0) / (2.0 - 1.0), 0.0, 1.0);
    Store_double_field(out, k,
      (h + b) * (t * t * (3.0 - 2.0 * t)) - b);
  }
  CAMLreturn(Val_unit);
}
CAMLprim value caml_eval_terrain_grid_bc(value *argv, int argn) {
  (void)argn;
  return caml_eval_terrain_grid(argv[0], argv[1], argv[2], argv[3]);
}

/* ---- heat_spread: rig.ml weights diffusion verbatim ----
   Flat link/share arrays; rounds alternate direction, hot
   flags, share_take/share_even(0) exactly as rig.ml spread. */
CAMLprim value caml_eval_heat_spread(value lidx, value loff,
    value lw, value own_b, value own_w, value sb, value sw,
    value hot) {
  CAMLparam5(lidx, loff, lw, own_b, own_w);
  CAMLxparam3(sb, sw, hot);
  int nv = (int)Wosize_val(own_b);
  double heat[128] = {0};
  for (int round = 0; round < 400; round++) {
    int calm_round = 1;
    for (int i = nv - 1; i >= 0; i--) {
      int k = (round % 2 == 0) ? i : nv - i - 1;
      if (Long_val(Field(hot, k)) == 0) continue;
      calm_round = 0;
      int ob = (int)Long_val(Field(own_b, k));
      heat[ob % 128] = Double_field(own_w, k);
      uint64_t some = 1ULL << (ob < 63 ? ob : 63);
      int e0 = (int)Long_val(Field(loff, k));
      int e1 = (int)Long_val(Field(loff, k + 1));
      for (int e = e0; e < e1; e++) {
        int j = (int)Long_val(Field(lidx, e));
        double a = Double_field(lw, e);
        for (int z = 0; z < 4; z++) {
          int b = (int)Long_val(Field(sb, 4 * j + z));
          heat[b % 128] += Double_field(sw, 4 * j + z) * a;
          some |= 1ULL << (b < 63 ? b : 63);
        }
      }
      int base = 4 * k;
      int old_b0 = (int)Long_val(Field(sb, base));
      double old_w0 = Double_field(sw, base);
      for (int z = 0; z < 4; z++) {
        Field(sb, base + z) = Val_long(0);
        Store_double_field(sw, base + z, 0.0);
      }
      while (some != 0) {
        int b0 = 0;
        while ((some & (1ULL << b0)) == 0) b0++;
        some &= some - 1;
        int last = b0 < 63 ? b0 : 120;
        for (int b = b0; b <= last; b++) {
          double h = heat[b % 128];
          if (h > 0.0) {
            int tb = b < 255 ? b : 255;
            int kk = 3;
            while (kk > 0 && h > Double_field(sw, base + kk - 1)) {
              Field(sb, base + kk) = Field(sb, base + kk - 1);
              Store_double_field(sw, base + kk,
                                 Double_field(sw, base + kk - 1));
              kk--;
            }
            if (h > Double_field(sw, base + kk) || kk < 3) {
              Field(sb, base + kk) = Val_long(tb);
              Store_double_field(sw, base + kk, h);
            }
            heat[b % 128] = 0.0;
          }
        }
      }
      double sum = 0.0;
      for (int z = 0; z < 4; z++) {
        double w = Double_field(sw, base + z) - 0.0;
        if (w < 0.0) w = 0.0;
        Store_double_field(sw, base + z, w);
        sum += w;
      }
      for (int z = 0; z < 4; z++)
        Store_double_field(sw, base + z,
                           Double_field(sw, base + z) / sum);
      int moved = fabs(Double_field(sw, base) - old_w0) > 0.001
                  || (int)Long_val(Field(sb, base)) != old_b0;
      Field(hot, k) = Val_long(0);
      if (moved)
        for (int e = e0; e < e1; e++)
          Field(hot, (int)Long_val(Field(lidx, e))) = Val_long(1);
    }
    if (calm_round) break;
  }
  CAMLreturn(Val_unit);
}
CAMLprim value caml_eval_heat_spread_bc(value *argv, int argn) {
  (void)argn;
  return caml_eval_heat_spread(argv[0], argv[1], argv[2], argv[3],
                               argv[4], argv[5], argv[6], argv[7]);
}


/* raise_stack: raise RLIMIT_STACK soft limit to 256MB
   in-process (main-thread stack VMA grows on fault up to
   the new limit), replacing the sh re-exec that cost
   ~5ms on every bob invocation.  Returns false if the
   hard limit forbids it; caller falls back to re-exec. */
#include <sys/resource.h>
CAMLprim value caml_blender_raise_stack(value unit) {
  (void)unit;
  struct rlimit rl;
  if (getrlimit(RLIMIT_STACK, &rl) != 0) return Val_bool(0);
  rlim_t want = (rlim_t)256 * 1024 * 1024;
  if (rl.rlim_cur >= want) return Val_bool(1);
  if (rl.rlim_max != RLIM_INFINITY && rl.rlim_max < want)
    want = rl.rlim_max;
  rl.rlim_cur = want;
  return Val_bool(setrlimit(RLIMIT_STACK, &rl) == 0);
}

/* ---- DEFLATE / PNG / CRC32: bit-exact port of export.ml ----
 * Same fixed-Huffman greedy LZ77: 15-bit hash of 3 bytes, chain
 * walk <= 32 candidates within 32768, longest match wins (first
 * longest kept), every covered position inserted into the chain.
 * Output bytes are identical to the OCaml reference (kept as
 * Export.deflate_ref / png_ref); only the speed changes.  The
 * OCaml loop cost ~35 ms on a 320x240 snow PNG, most of the
 * fixed overhead against the oracle. */
typedef struct { unsigned char *out; size_t len, cap;
                 unsigned acc; int n; } bitw;
static void bw_reserve(bitw *w, size_t extra) {
  if (w->len + extra > w->cap) {
    size_t nc = w->cap ? w->cap : 4096;
    while (nc < w->len + extra) nc *= 2;
    w->out = realloc(w->out, nc);
    if (!w->out) caml_failwith("export deflate: out of memory");
    w->cap = nc;
  }
}
static void bw_put(bitw *w, unsigned bits, int count) {
  w->acc |= bits << w->n;
  w->n += count;
  while (w->n >= 8) {
    bw_reserve(w, 1);
    w->out[w->len++] = (unsigned char)(w->acc & 255);
    w->acc >>= 8;
    w->n -= 8;
  }
}
static unsigned rev_bits(unsigned code, int len) {
  unsigned r = 0;
  for (int i = 0; i < len; i++)
    if (code & (1u << i)) r |= 1u << (len - 1 - i);
  return r;
}
static void bw_put_rev(bitw *w, unsigned code, int len) {
  bw_put(w, rev_bits(code, len), len);
}
static void bw_lit(bitw *w, int v) {
  if (v < 144) bw_put_rev(w, 0x30 + v, 8);
  else if (v < 256) bw_put_rev(w, 0x190 + v - 144, 9);
  else if (v < 280) bw_put_rev(w, v - 256, 7);
  else bw_put_rev(w, 0xC0 + v - 280, 8);
}
static const int lbase_t[29] = {3,4,5,6,7,8,9,10,11,13,15,17,19,23,
  27,31,35,43,51,59,67,83,99,115,131,163,195,227,258};
static const int dbase_t[30] = {1,2,3,4,5,7,9,13,17,25,33,49,65,97,
  129,193,257,385,513,769,1025,1537,2049,3073,4097,6145,8193,
  12289,16385,24577};
static int extra_bits(int i, int per) {
  if (per > 2 && i > 27) return 0;
  /* OCaml: max 1 (min 29 i / max 2 per) - 1, i.e. (max 1 x) - 1 */
  int v = (i < 29 ? i : 29) / (per > 2 ? per : 2);
  return (v > 1 ? v : 1) - 1;
}
static void deflate_into(bitw *w, const unsigned char *data, size_t n) {
  bw_put(w, 1, 1);
  bw_put(w, 1, 2);
  enum { HB = 15 };
  int *head = malloc(sizeof(int) * (1 << HB));
  int *prev = malloc(sizeof(int) * (n ? n : 1));
  if (!head || !prev) caml_failwith("export deflate: out of memory");
  for (int i = 0; i < (1 << HB); i++) head[i] = -1;
  for (size_t i = 0; i < n; i++) prev[i] = -1;
  size_t i = 0;
  while (i < n) {
    int best_len = 0, best_d = 0;
    if (i + 3 <= n) {
      unsigned h = ((unsigned)data[i] << 10)
                 ^ ((unsigned)data[i + 1] << 5) ^ data[i + 2];
      h &= (1 << HB) - 1;
      int cand = head[h], chain = 0;
      while (cand >= 0 && chain < 32 && i - (size_t)cand <= 32768) {
        size_t maxl = n - i < 258 ? n - i : 258, l = 0;
        while (l + 8 <= maxl) {
          uint64_t a, b;
          memcpy(&a, data + cand + l, 8);
          memcpy(&b, data + i + l, 8);
          uint64_t x = a ^ b;
          if (x) { l += __builtin_ctzll(x) / 8; goto matched; }
          l += 8;
        }
        while (l < maxl && data[cand + l] == data[i + l]) l++;
        matched:;
        if ((int)l > best_len) {
          best_len = (int)l;
          best_d = (int)(i - (size_t)cand);
        }
        cand = prev[cand];
        chain++;
      }
      prev[i] = head[h];
      head[h] = (int)i;
    }
    if (best_len >= 3) {
      int li = 0;
      while (li < 28 && lbase_t[li + 1] <= best_len) li++;
      bw_lit(w, 257 + li);
      int bits = extra_bits(li, 4);
      if (bits > 0) bw_put(w, best_len - lbase_t[li], bits);
      int di = 0;
      while (di < 29 && dbase_t[di + 1] <= best_d) di++;
      bw_put_rev(w, di, 5);
      bits = extra_bits(di, 2);
      if (bits > 0) bw_put(w, best_d - dbase_t[di], bits);
      for (size_t k = i + 1; k < i + (size_t)best_len; k++) {
        if (k + 3 <= n) {
          unsigned h = ((unsigned)data[k] << 10)
                     ^ ((unsigned)data[k + 1] << 5) ^ data[k + 2];
          h &= (1 << HB) - 1;
          prev[k] = head[h];
          head[h] = (int)k;
        }
      }
      i += best_len;
    } else {
      bw_lit(w, data[i]);
      i++;
    }
  }
  bw_lit(w, 256);
  if (w->n > 0) {
    bw_reserve(w, 1);
    w->out[w->len++] = (unsigned char)(w->acc & 255);
    w->acc = 0; w->n = 0;
  }
  free(head); free(prev);
}
CAMLprim value caml_export_deflate(value data_v) {
  CAMLparam1(data_v);
  size_t n = caml_string_length(data_v);
  bitw w = {0};
  deflate_into(&w, (const unsigned char *)String_val(data_v), n);
  value out = caml_alloc_string(w.len);
  memcpy(Bytes_val(out), w.out, w.len);
  free(w.out);
  CAMLreturn(out);
}
static uint32_t crc32_of(const unsigned char *data, size_t n) {
  static uint32_t table[256];
  static int ready = 0;
  if (!ready) {
    for (int i = 0; i < 256; i++) {
      uint32_t c = i;
      for (int k = 0; k < 8; k++)
        c = (c & 1) ? 0xEDB88320u ^ (c >> 1) : c >> 1;
      table[i] = c;
    }
    ready = 1;
  }
  uint32_t c = 0xFFFFFFFFu;
  for (size_t i = 0; i < n; i++)
    c = table[(c ^ data[i]) & 255] ^ (c >> 8);
  return c ^ 0xFFFFFFFFu;
}
CAMLprim value caml_export_crc32(value data_v) {
  CAMLparam1(data_v);
  uint32_t c = crc32_of((const unsigned char *)String_val(data_v),
                        caml_string_length(data_v));
  CAMLreturn(Val_long((long)c));
}
/* PNG: Sub filter + zlib(0x78 0x01, deflate, adler32 BE), chunks
 * IHDR/IDAT/IEND -- byte-identical to Export.png_ref. */
CAMLprim value caml_export_png(value w_v, value h_v, value ch_v,
                               value px_v) {
  CAMLparam4(w_v, h_v, ch_v, px_v);
  long w = Long_val(w_v), h = Long_val(h_v), ch = Long_val(ch_v);
  const unsigned char *px =
    (const unsigned char *)String_val(px_v);
  size_t stride = (size_t)(w * ch);
  size_t rawn = (stride + 1) * (size_t)h;
  unsigned char *raw = malloc(rawn ? rawn : 1);
  if (!raw) caml_failwith("export png: out of memory");
  for (long y = 0; y < h; y++) {
    unsigned char *row = raw + (size_t)y * (stride + 1);
    row[0] = 1;
    const unsigned char *src = px + (size_t)y * stride;
    for (size_t x = 0; x < stride; x++) {
      int left = x >= (size_t)ch ? src[x - ch] : 0;
      row[1 + x] = (unsigned char)((src[x] - left) & 255);
    }
  }
  uint32_t ad_a = 1, ad_b = 0;
  for (size_t i = 0; i < rawn; i++) {
    ad_a = (ad_a + raw[i]) % 65521;
    ad_b = (ad_b + ad_a) % 65521;
  }
  uint32_t adler = (ad_b << 16) | ad_a;
  bitw bw = {0};
  deflate_into(&bw, raw, rawn);
  free(raw);
  /* IDAT payload: "IDAT" + 78 01 + deflate + adler BE */
  size_t idat_len = 4 + 2 + bw.len + 4;
  size_t total = 8 + (4 + 17 + 4) + (4 + idat_len + 4)
               + (4 + 4 + 4);
  value out_v = caml_alloc_string(total);
  unsigned char *o = Bytes_val(out_v);
  size_t at = 0;
  memcpy(o + at, "\x89" "PNG\r\n\x1a\n", 8); at += 8;
  /* chunk helper inline: length BE, payload, crc BE */
  unsigned char ihdr[17];
  memcpy(ihdr, "IHDR", 4);
  ihdr[4] = w >> 24; ihdr[5] = w >> 16; ihdr[6] = w >> 8;
  ihdr[7] = w;
  ihdr[8] = h >> 24; ihdr[9] = h >> 16; ihdr[10] = h >> 8;
  ihdr[11] = h;
  ihdr[12] = 8; ihdr[13] = ch == 4 ? 6 : 2;
  ihdr[14] = ihdr[15] = ihdr[16] = 0;
  const unsigned char *parts[3];
  size_t plens[3];
  unsigned char *idat = malloc(idat_len);
  if (!idat) caml_failwith("export png: out of memory");
  memcpy(idat, "IDAT", 4);
  idat[4] = 0x78; idat[5] = 0x01;
  memcpy(idat + 6, bw.out, bw.len);
  idat[6 + bw.len] = adler >> 24;
  idat[7 + bw.len] = adler >> 16;
  idat[8 + bw.len] = adler >> 8;
  idat[9 + bw.len] = adler;
  free(bw.out);
  parts[0] = ihdr; plens[0] = 17;
  parts[1] = idat; plens[1] = idat_len;
  parts[2] = (const unsigned char *)"IEND"; plens[2] = 4;
  for (int i = 0; i < 3; i++) {
    size_t len = plens[i] - 4;
    o[at++] = len >> 24; o[at++] = len >> 16;
    o[at++] = len >> 8; o[at++] = len;
    memcpy(o + at, parts[i], plens[i]); at += plens[i];
    uint32_t crc = crc32_of(parts[i], plens[i]);
    o[at++] = crc >> 24; o[at++] = crc >> 16;
    o[at++] = crc >> 8; o[at++] = crc;
  }
  free(idat);
  CAMLreturn(out_v);
}

/* ---- weld_join: csg.ml weld_flat's PGrid::join pass ----
   verts eps remap -> joined verts.  remap.(i) is the joined
   id of verts.(i); the result holds the representative
   verts in join order (the OCaml form's newv).  Bit-exact
   against pgrid_join: same cell arithmetic, bucket chains
   (entry index = id, head insertion), near-cell scan order
   and nearest-cell-then-id tie break.  Scratch slots
   19/20/21 (head/e_next/order). */
static int64_t weld_hash(int64_t kx, int64_t ky, int64_t kz,
                         int64_t mask) {
  uint64_t h = (uint64_t)kx * 0x1E3779B97F4A7C15ULL;
  h ^= (uint64_t)ky * 0x02B2AE3D27D4EB4FULL;
  h ^= (uint64_t)kz * 0x165667B19E3779F9ULL;
  h ^= h >> 29;
  return (int64_t)(h & (uint64_t)mask);
}
CAMLprim value caml_eval_weld_join(value verts, value eps_v,
                                   value remap) {
  CAMLparam3(verts, eps_v, remap);
  CAMLlocal1(result);
  mlsize_t n = Wosize_val(verts);
  double eps = Double_val(eps_v);
  double h_in = eps * 64.0;
  double gh = h_in > 0.0 ? h_in : 1.0;
  int64_t cap = 16;
  while (cap < (int64_t)n * 2) cap *= 2;
  int64_t mask = cap - 1;
  int *head = SCRATCH_INT(19, (size_t)cap);
  int *e_next = SCRATCH_INT(20, n ? n : 1);
  int *order = SCRATCH_INT(21, n ? n : 1);
  for (int64_t i = 0; i < cap; i++) head[i] = -1;
  double eps2 = eps * eps;
  double o = eps * 24.0;
  double cell4 = eps * 4.0;
  mlsize_t nv = 0;
  for (mlsize_t i = 0; i < n; i++) {
    value pv = Field(verts, i);
    double px = Double_field(pv, 0), py = Double_field(pv, 1),
           pz = Double_field(pv, 2);
    double qx = (px + (o - eps)) / gh;
    double lox = floor(qx);
    int64_t kx0 = (int64_t)lox;
    int64_t kx1 = qx - lox < 0.9 ? kx0
      : (int64_t)floor((px + (o + eps)) / gh);
    double qy = (py + (o - eps)) / gh;
    double loy = floor(qy);
    int64_t ky0 = (int64_t)loy;
    int64_t ky1 = qy - loy < 0.9 ? ky0
      : (int64_t)floor((py + (o + eps)) / gh);
    double qz = (pz + (o - eps)) / gh;
    double loz = floor(qz);
    int64_t kz0 = (int64_t)loz;
    int64_t kz1 = qz - loz < 0.9 ? kz0
      : (int64_t)floor((pz + (o + eps)) / gh);
    int one = kx0 == kx1 && ky0 == ky1 && kz0 == kz1;
    int64_t found = -1, fcx = 0, fcy = 0, fcz = 0;
    for (int pass = 0; pass < 8; pass++) {
      int64_t kx, ky, kz;
      if (pass == 0) { kx = kx0; ky = ky0; kz = kz0; }
      else {
        if (one) break;
        int i7 = pass;
        kx = (i7 & 1) == 0 ? kx0 : kx1;
        ky = (i7 & 2) == 0 ? ky0 : ky1;
        kz = (i7 & 4) == 0 ? kz0 : kz1;
        if (!(((i7 & 1) == 0 || kx0 != kx1)
              && ((i7 & 2) == 0 || ky0 != ky1)
              && ((i7 & 4) == 0 || kz0 != kz1)))
          continue;
      }
      int e = head[weld_hash(kx, ky, kz, mask)];
      while (e >= 0) {
        int id = e;
        e = e_next[e];
        value qv = Field(verts, order[id]);
        double dx = Double_field(qv, 0) - px;
        double dy = Double_field(qv, 1) - py;
        double dz = Double_field(qv, 2) - pz;
        if (dx * dx + dy * dy + dz * dz <= eps2) {
          int64_t cx = (int64_t)floor(Double_field(qv, 0) / cell4);
          int64_t cy = (int64_t)floor(Double_field(qv, 1) / cell4);
          int64_t cz = (int64_t)floor(Double_field(qv, 2) / cell4);
          if (found < 0 || cx < fcx
              || (cx == fcx && (cy < fcy
                  || (cy == fcy && (cz < fcz
                      || (cz == fcz && id < found)))))) {
            found = id; fcx = cx; fcy = cy; fcz = cz;
          }
        }
      }
    }
    if (found < 0) {
      found = (int64_t)nv;
      order[nv] = (int)i;
      int64_t ikx, iky, ikz;
      if (one) { ikx = kx0; iky = ky0; ikz = kz0; }
      else {
        ikx = (int64_t)floor((px + o) / gh);
        iky = (int64_t)floor((py + o) / gh);
        ikz = (int64_t)floor((pz + o) / gh);
      }
      int64_t at = weld_hash(ikx, iky, ikz, mask);
      e_next[nv] = head[at];
      head[at] = (int)nv;
      nv++;
    }
    Field(remap, i) = Val_long(found);
  }
  result = caml_alloc(nv, 0);
  for (mlsize_t j = 0; j < nv; j++)
    Store_field(result, j, Field(verts, order[j]));
  CAMLreturn(result);
}

/* Flat-face triangulation: remove straight-edge and planar interior vertices,
 * then perform Lawson flips within the affected coplanar triangles. */
typedef struct { double x, y, z; } even_vec;

static even_vec even_sub(even_vec a, even_vec b) {
  return (even_vec){ a.x - b.x, a.y - b.y, a.z - b.z };
}

static double even_dot(even_vec a, even_vec b) {
  return a.x * b.x + a.y * b.y + a.z * b.z;
}

static even_vec even_cross(even_vec a, even_vec b) {
  return (even_vec){ a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z,
                     a.x * b.y - a.y * b.x };
}

static double even_len(even_vec a) { return sqrt(even_dot(a, a)); }

static even_vec even_norm(even_vec a) {
  double n = even_len(a);
  if (n <= 1e-300) return (even_vec){0, 0, 1};
  double scale = 1 / n;
  return (even_vec){a.x * scale, a.y * scale, a.z * scale};
}

static even_vec even_point(value verts, int i) {
  return (even_vec){VERT(verts, i, 0), VERT(verts, i, 1), VERT(verts, i, 2)};
}

static even_vec even_normal(even_vec a, even_vec b, even_vec c) {
  return even_cross(even_sub(b, a), even_sub(c, a));
}

static void even_angle(even_vec c, even_vec a, even_vec b, double *x, double *y) {
  a = even_sub(a, c);
  b = even_sub(b, c);
  *x = even_dot(a, b);
  *y = even_len(even_cross(a, b));
}

typedef struct {
  value verts;
  int *of, *twin;
  even_vec *up;
  int *todo;
  size_t pending, capacity;
} even_flats;

static int even_next(int h) { return h % 3 == 2 ? h - 2 : h + 1; }

static even_vec even_at(const even_flats *m, int h) {
  return even_point(m->verts, m->of[h]);
}

static int even_level(const even_flats *m, int h, int g) {
  return even_dot(m->up[h / 3], m->up[g / 3]) > 1.0 - 1e-11;
}

static void even_join(even_flats *m, int a, int b) {
  if (a >= 0) m->twin[a] = b;
  if (b >= 0) m->twin[b] = a;
}

static void even_push(even_flats *m, int h) {
  if (m->pending == m->capacity) {
    m->capacity *= 2;
    m->todo = SCRATCH_INT(22, m->capacity);
  }
  m->todo[m->pending++] = h;
}

static void even_link(even_flats *m, int n) {
  size_t capacity = 1;
  while (capacity < 2 * (size_t)n) capacity *= 2;
  int *table = SCRATCH_INT(23, capacity);
  memset(table, 0xff, capacity * sizeof(*table));
  size_t mask = capacity - 1;
  for (int h = 0; h < n; h++) {
    int a = m->of[h], b = m->of[even_next(h)];
    for (int back = 0; back < 2; back++) {
      uint64_t key = ((uint64_t)(uint32_t)a << 32) | (uint32_t)b;
      size_t i = ((key * UINT64_C(0x9E3779B97F4A7C15)) >> 32) & mask;
      int g = table[i];
      while (g >= 0 && (m->of[g] != a || m->of[even_next(g)] != b)) {
        i = (i + 1) & mask;
        g = table[i];
      }
      if (!back) table[i] = h;
      else if (g >= 0 && a != b && m->twin[g] < 0) even_join(m, g, h);
      int swap = a;
      a = b;
      b = swap;
    }
  }
}

static int even_fan(const even_flats *m, int h, int *fan, int *count, int n) {
  int g = h;
  *count = 0;
  do {
    fan[(*count)++] = h;
    h = m->twin[even_next(even_next(h))];
  } while (h >= 0 && h != g && *count < n);
  return h == g;
}

static void even_drop(even_flats *m, const int *fan, int count) {
  even_vec p = even_at(m, fan[0]), ends[2] = {p, p};
  int ridges = 0;
  for (int i = 0; i < count; i++) {
    int h = fan[i];
    if (!even_level(m, h, m->twin[h]))
      ends[ridges++ % 2] = even_at(m, even_next(h));
  }
  double x, y;
  even_angle(p, ends[0], ends[1], &x, &y);
  if (count < 3 || (ridges > 0 && (ridges != 2 || y > -1e-7 * x))) return;
  for (int i = 0; i < count; i++) {
    int h = fan[i], g = m->twin[h];
    if (ridges != 0 && even_level(m, h, g)) continue;
    even_vec w = even_at(m, even_next(h));
    int fits = 1;
    for (int j = 0; j < count && fits; j++) {
      int f = fan[j], a = even_next(f);
      if (f != h && f != even_next(g))
        fits = even_dot(even_norm(even_normal(w, even_at(m, a),
                        even_at(m, even_next(a)))), m->up[f / 3]) > 0.5;
    }
    if (fits) {
      int to = m->of[even_next(h)];
      for (int j = 0; j < count; j++) m->of[fan[j]] = to;
      int removed[2] = {h, g};
      for (int j = 0; j < 2; j++) {
        int f = removed[j], a = even_next(f), b = even_next(a);
        even_join(m, m->twin[a], m->twin[b]);
        m->of[f] = m->of[a] = m->of[b] = -1;
      }
      return;
    }
  }
}

static void even_turn(even_flats *m, int h) {
  int g = m->twin[h];
  if (g < 0 || m->of[h] < 0) return;
  even_vec p = m->up[h / 3], q = m->up[g / 3];
  int p_flat = even_dot(p, p) == 0, q_flat = even_dot(q, q) == 0;
  if (!even_level(m, h, g) && !p_flat && !q_flat) return;

  int h1 = even_next(h), g1 = even_next(g);
  int h2 = even_next(h1), g2 = even_next(g1);
  even_vec a = even_at(m, h), b = even_at(m, g);
  even_vec c = even_at(m, h2), d = even_at(m, g2);
  even_vec normal = p_flat ? q : p;
  double s, x, t, y;
  even_angle(c, a, b, &s, &x);
  even_angle(d, a, b, &t, &y);
  s *= y;
  t *= x;
  double tolerance = 1e-6 * (fabs(s) + fabs(t) + x * y);
  if (s + t > tolerance) return;

  double diagonal = even_len(even_sub(c, d));
  double first = even_dot(even_normal(d, even_at(m, h1), c), normal);
  double second = even_dot(even_normal(c, even_at(m, g1), d), normal);
  if ((s + t < -tolerance || diagonal < even_len(even_sub(a, b)) * (1.0 - 1e-6))
      && fmin(first, second) > 1e-9 * diagonal * diagonal) {
    m->up[h / 3] = m->up[g / 3] = normal;
    int x = m->twin[g1], y = m->twin[h1];
    m->of[h1] = m->of[g2];
    m->of[g1] = m->of[h2];
    even_join(m, h, x);
    even_join(m, g, y);
    even_join(m, h1, g1);
    even_push(m, h);
    even_push(m, h2);
    even_push(m, g);
    even_push(m, g2);
  }
}

static void even_settle(even_flats *m, int n) {
  size_t left = 16 * (size_t)n;
  while (m->pending > 0 && left > 0) {
    left--;
    even_turn(m, m->todo[--m->pending]);
  }
  m->pending = 0;
}

CAMLprim value caml_eval_even_triangles(value verts, value corners, value face_idx,
                                         value face_offsets) {
  CAMLparam4(verts, corners, face_idx, face_offsets);
  mlsize_t nv = Wosize_val(verts), count = Wosize_val(corners);
  if (count > INT32_MAX || nv > INT32_MAX)
    caml_invalid_argument("even triangulation exceeds the index range");
  int nf = Wosize_val(face_offsets) - 1;
  char *near = SCRATCH_CHAR(21, nv);
  memset(near, 0, nv);
  int at = 0, any = 0, fan = 0, before[3] = {-1, -1, -1};
  for (int f = 0; f < nf; f++) {
    int start = Int_val(Field(face_offsets, f));
    int end = Int_val(Field(face_offsets, f + 1));
    int size = end - start, good = 1;
    for (int i = 2; i < size && at + 2 < count; i++, at += 3) {
      int t[3] = {Int_val(Field(corners, at)), Int_val(Field(corners, at + 1)),
                  Int_val(Field(corners, at + 2))};
      if (good) {
        even_vec a = even_point(verts, t[0]), b = even_point(verts, t[1]);
        even_vec c = even_point(verts, t[2]);
        double x, y;
        even_angle(a, b, c, &x, &y);
        even_vec ab = even_sub(a, b), ca = even_sub(c, a);
        double far = fmax(even_dot(ab, ab), even_dot(ca, ca));
        double limit = size > 4 ? 0.015 : size == 4 ? 1e-6 : 0;
        if (size == 3) {
          if (before[0] == t[0] && before[2] == t[1] && y < far * 0.02) {
            even_vec u = even_normal(a, b, c);
            even_vec v = even_normal(a, even_point(verts, before[1]),
                                      even_point(verts, before[2]));
            if (even_dot(u, v) > (1.0 - 1e-11) * even_len(u) * even_len(v)) {
              fan++;
              if (fan > 1) limit = 1;
            }
          } else fan = 0;
        }
        if (y < far * limit) {
          good = 0;
          any = 1;
          for (int j = start; j < end; j++) near[Int_val(Field(face_idx, j))] = 1;
        }
      }
      memcpy(before, t, sizeof(t));
    }
  }
  if (!any) CAMLreturn(Val_long(count));

  int *work = SCRATCH_INT(19, 3 * count);
  even_flats m = { .verts = verts, .of = work, .twin = work + count,
                   .up = scratch_bytes(20, count / 3 * sizeof(even_vec)),
                   .todo = SCRATCH_INT(22, count), .capacity = count };
  int *around = work + 2 * count;
  int n = 0, out = 0;
  for (int i = 0; i < count; i += 3) {
    int a = Int_val(Field(corners, i)), b = Int_val(Field(corners, i + 1));
    int c = Int_val(Field(corners, i + 2));
    if (near[a] || near[b] || near[c]) {
      even_vec p = even_point(verts, a), q = even_point(verts, b);
      even_vec r = even_point(verts, c);
      double x, y;
      even_angle(p, q, r, &x, &y);
      int flat = y <= 1e-6 * (fabs(x) + y);
      m.up[n / 3] = flat ? (even_vec){0, 0, 0} : even_norm(even_normal(p, q, r));
      if (flat) {
        even_push(&m, n);
        even_push(&m, n + 1);
        even_push(&m, n + 2);
      }
      m.of[n++] = a;
      m.of[n++] = b;
      m.of[n++] = c;
    } else {
      Field(corners, out++) = Val_int(a);
      Field(corners, out++) = Val_int(b);
      Field(corners, out++) = Val_int(c);
    }
  }
  memset(m.twin, 0xff, n * sizeof(*m.twin));
  even_link(&m, n);
  even_settle(&m, n);
  for (int h = 0; h < n; h++) {
    int v = m.of[h];
    if (v >= 0 && near[v]) {
      near[v] = 0;
      int found;
      if (even_fan(&m, h, around, &found, n)) even_drop(&m, around, found);
    }
  }
  for (int h = 0; h < n; h++)
    if (m.twin[h] < 0 || h < m.twin[h]) even_push(&m, h);
  even_settle(&m, n);
  for (int i = 0; i < n; i += 3) {
    if (m.of[i] >= 0) {
      Field(corners, out++) = Val_int(m.of[i]);
      Field(corners, out++) = Val_int(m.of[i + 1]);
      Field(corners, out++) = Val_int(m.of[i + 2]);
    }
  }
  CAMLreturn(Val_int(out));
}
