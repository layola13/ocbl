/* morph_kernel.c -- C hot loop for Morph (MPFB/MakeHuman morph
   target evaluation).  The plan is vertex-major CSR: entries for
   one vertex are contiguous and ordered by target slot, so each
   vertex accumulates w*delta in exactly the OCaml reference
   order while vertices split across threads -- bit-exact with
   Morph.apply_ocaml under -ffp-contract=off (build.sh flags). */
#include <string.h>
#include <stdlib.h>
#include <pthread.h>
#include <unistd.h>
#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>

typedef struct {
  const double *base;
  double *out;
  const double *vtx_start; /* nv+1 CSR offsets, exact ints in doubles */
  const double *ent_tid;   /* target slot per entry, exact int */
  const double *ent_delta; /* 3 doubles per entry */
  const double *weights;   /* per target slot */
  long v0, v1;
} MorphJob;

static void *morph_worker(void *vp) {
  MorphJob *j = vp;
  for (long v = j->v0; v < j->v1; v++) {
    double x = j->base[3 * v], y = j->base[3 * v + 1],
           z = j->base[3 * v + 2];
    for (long e = (long)j->vtx_start[v]; e < (long)j->vtx_start[v + 1]; e++) {
      double w = j->weights[(long)j->ent_tid[e]];
      if (w != 0.0) {
        x += w * j->ent_delta[3 * e];
        y += w * j->ent_delta[3 * e + 1];
        z += w * j->ent_delta[3 * e + 2];
      }
    }
    j->out[3 * v] = x;
    j->out[3 * v + 1] = y;
    j->out[3 * v + 2] = z;
  }
  return NULL;
}

/* morph_apply base out vtx_start ent_tid ent_delta weights */
CAMLprim value caml_morph_apply(value base, value out,
                               value vtx_start, value ent_tid,
                               value ent_delta, value weights) {
  CAMLparam5(base, out, vtx_start, ent_tid, ent_delta);
  CAMLxparam1(weights);
  long nv = (long)Wosize_val(vtx_start) - 1;
  if (nv < 0) nv = 0;
  MorphJob job;
  job.base = (const double *)base;
  job.out = (double *)out;
  job.vtx_start = (const double *)vtx_start;
  job.ent_tid = (const double *)ent_tid;
  job.ent_delta = (const double *)ent_delta;
  job.weights = (const double *)weights;
  long entries = nv > 0 ? (long)job.vtx_start[nv] : 0;
  long nthreads = sysconf(_SC_NPROCESSORS_ONLN);
  if (nthreads < 1) nthreads = 1;
  if (nthreads > 8) nthreads = 8;
  /* thread spawn only pays off on large plans: ~131k entries
     per thread, single-thread below 256k entries (a face-sized
     plan streams a few MB; spawn+join would dominate) */
  if (entries < 262144 || nv < 4096) nthreads = 1;
  else if (nthreads > entries / 131072)
    nthreads = entries / 131072;
  if (nthreads == 1) {
    job.v0 = 0; job.v1 = nv;
    morph_worker(&job);
  } else {
    pthread_t th[8];
    MorphJob jobs[8];
    long chunk = (nv + nthreads - 1) / nthreads;
    int spawned = 0;
    for (long t = 0; t < nthreads; t++) {
      jobs[t] = job;
      jobs[t].v0 = t * chunk;
      jobs[t].v1 = jobs[t].v0 + chunk;
      if (jobs[t].v1 > nv) jobs[t].v1 = nv;
      if (jobs[t].v0 >= jobs[t].v1) break;
      if (pthread_create(&th[t], NULL, morph_worker, &jobs[t]) != 0) {
        morph_worker(&jobs[t]);
        th[t] = 0;
      }
      spawned++;
    }
    for (int t = 0; t < spawned; t++)
      if (th[t]) pthread_join(th[t], NULL);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value caml_morph_apply_bc(value *argv, int argc) {
  (void)argc;
  return caml_morph_apply(argv[0], argv[1], argv[2], argv[3],
                          argv[4], argv[5]);
}
