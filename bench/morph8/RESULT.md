# Thread 8/8 perf + integration (2026-12-28 23:07 CST)

## Astra perf/sculpt-bbox-float 0a94c95 audit
- Single commit on main 478906c, src/sculpt.ml only: bbox_lb2
  polymorphic boxed max -> ordered float comparisons.
- Semantics preserved: Stdlib.max is `if x >= y then x else y`;
  operand order and tie handling identical, NaN path identical.
- Working tree src/sculpt.ml already contains a superset
  (same comparisons + tuple deboxing bbox_lb2 b px py pz).
  Do NOT cherry-pick/merge the branch separately (conflict);
  committing sculpt.ml as-is closes the merge.
- Astra measured (their report): query 191.68s -> 45.39s (4.22x),
  20/20 OBJ byte-identical. Not re-measured here: load ~14,
  MemAvailable ~0.6GB, concurrent bob eval + build running.

## Compile dedup (build.sh)
- 10 C kernels compiled once in parallel, .o reused by server+bob
  (was: each kernel compiled twice, trace_kernel ~70% of build).
- Parallel cc failures now loud: pid list + wait || exit 1
  (bare `wait` always returns 0).
- morph.ml (after math.ml) + morph_kernel.c/.o wired into cp
  list, dedup compile loop, and both link lines.

## Morph C kernel
- Vertex-major CSR, per-vertex accumulation in target-slot order,
  bit-exact vs Morph.apply_ocaml under -ffp-contract=off.
- Thread threshold tuned: single-thread below 256k entries,
  else ~131k entries/thread, cap 8.
- tests/morph_test.ml standalone (OCaml 4.14.2): 17/17 ok,
  MORPH_TEST_OK, C bit-exact. Synthetic MakeHuman scale
  nv=19158, 200 targets, 400k entries: eval_c 3.87ms vs
  eval_ocaml 10.13ms in best run; absolute numbers polluted
  by load ~14 from concurrent threads, re-measure idle.

## Owed
- Full build.sh run (server+bob) once load/memory allow;
  not run here to avoid crushing concurrent build/eval.
- Idle-machine morph bench + sculpt query re-measure.
