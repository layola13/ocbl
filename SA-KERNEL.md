# SA kernel slot — interface, ABI, switching, acceptance

Status (user order 2026-12-26): **documentation only. The SA
backend is not implemented and must not be implemented until
the user orders it.** Selecting it fails loudly; it never
silently falls back to C or OCaml. This file is the contract a
future SA implementation must satisfy, so the swap is a
backend replacement, not a redesign.

## 1. Where the slot is

Two kernel families, both behind flat-array interfaces shaped
for an SA kernel (index/offset arrays in, out-arrays out, no
callbacks into OCaml, no allocation owned by the kernel):

1. **Eval hot kernel** — `src/eval_kernel.ml`, module type
   `KERNEL`. Backends today: `C` (`src/eval_hot_kernel.c`,
   default) and `Ocaml` (pure reference, differential checks).
   `Sa` is the unimplemented slot behind the same signature.
2. **Render kernels** — `src/trace_kernel.c` (trace/shading/
   sampling, assemble, tonemap), `src/denoise_kernel.c`,
   `src/bvh_kernel.c`. Each has an OCaml reference path in
   `src/render.ml` (`trace_ocaml`, `denoise_scalar`, scalar
   traversal) selected by `BOB_TRACE_KERNEL=0` /
   `BOB_DENOISE_SCALAR=1`. A future SA render backend replaces
   the C files behind the same OCaml `external` declarations;
   call sites do not change.

## 2. Switching

| Env var | Values | Default | Meaning |
|---|---|---|---|
| `BOB_EVAL_KERNEL` | `c` \| `ocaml` \| `sa` | `c` | eval backend |
| `BOB_TRACE_KERNEL` | `0` disables | on | C trace batch/single; off = OCaml trace |
| `BOB_DENOISE_SCALAR` | `1` | off | OCaml scalar denoiser |

Rules, today and after any SA landing:

- `BOB_EVAL_KERNEL=sa` currently raises at first use:
  `eval_kernel: SA backend not implemented yet (op ...); use
  BOB_EVAL_KERNEL=c or =ocaml`, process exit code 1. An
  unknown value likewise fails loudly naming the value.
- No silent fallback, ever: a backend that cannot run a scene
  (ineligible material/feature, missing capability) must say
  so and let the caller choose the reference path explicitly,
  exactly as the C trace kernel returns "ineligible" today and
  the OCaml path is taken by the dispatcher's decision, not by
  the kernel quietly substituting different semantics.
- Backend choice is per-process, read once. Results must not
  depend on the choice (see §4).

## 3. ABI contract for a future SA backend

### 3.1 Eval kernel (`KERNEL` signature)

Implement every value in the `KERNEL` module type in
`src/eval_kernel.ml` with the documented argument layout.
The layouts are already SA-shaped:

- Meshes cross as flat arrays: vertices as `Math.v3 array`
  (SA side: three parallel `f64` planes or interleaved
  `f64[3n]` — pick one at landing time and convert at the
  boundary, never inside), faces as `face_idx` (vertex
  indices) + `face_off` (per-face start offsets, length
  `nfaces+1`).
- Results cross as caller-allocated out-arrays (`out_f`
  `float array`, `out_i` `int array`) with the exact slot
  meanings documented per op in the signature comments
  (`report_faces`, `report_tris`, `faces_stats`, `bbox`,
  `open_at`, `quad_splits`, `terrain_grid`, `heat_spread`).
- `transform` / `transform_chain` take a mode/op-stream flat
  `float array` (op codes documented in the signature) and
  return a fresh vertex array; the SA form writes into a
  caller buffer of the same length.
- `radix_ord keys ord n` / `sort_keys` sort in place,
  stable, by the documented key extraction (byte passes
  over the packed key); only `ord.(0..n-1)` is touched
  (`n` may be below the array length for grow-only
  scratch). Stability and tie order are contractual.
- `rand01 i seed` is the exact Int64 mix in the reference;
  integer arithmetic wraps mod 2^64.
- `weld_join verts eps remap` (round 24): PGrid join pass;
  `remap` is caller-allocated, the joined vertex array is
  returned (SA form: representative indices into a caller
  buffer + count).  Cell arithmetic, bucket-chain order and
  the nearest-cell-then-id tie break are contractual.
- No op may allocate memory the caller must free, call back
  into OCaml, read files/env, or keep state between calls
  (scratch buffers are allowed if grow-only and invisible).

### 3.2 Render kernels

- Scene crosses once per render as flat blobs built by
  `render.ml` (materials, lights, world, BVH tables — see the
  blob layout comments at the top of `src/trace_kernel.c`).
  The SA backend consumes the same blobs; blob layout changes
  require updating C, OCaml reference and this file together.
- Per-pixel work is independent and deterministic: pixel
  `(x,y)` seeds `Rng::new(seed * 0x9E3779B97F4A7C15 ^ at,
  at + 1)` with `at = y*w + x`, sample `s` starts with
  `rng_start(s)` (Owen-scrambled Sobol pairs for the first 24
  dimensions, PCG32 after — upstream `math.rt` verbatim, see
  `render.ml` / `trace_kernel.c`). Any SA RNG must reproduce
  this stream bit-for-bit; a "statistically equivalent" RNG
  is a different renderer and fails acceptance.
- Row output is 12 floats per pixel: colour xyz, colour
  variance, albedo xyz, normal xyz (plain sample mean, not
  normalised), albedo variance, normal variance. Variances
  are `max(mean of squares - len2(mean), 0) / hits`, colour
  variance scaled by the furry term `1 - 0.7*furry/hits`.
- Eligibility is explicit: scenes using features the kernel
  does not implement (today in C only photo-texture remains
  OCaml; hair/flake/fog/env/windows/ripple/lit/wet/
  fall-batch/SSS/transmission/emissive are ported (hair:
  8-wide BVH + f64x4 strand quads, round 11; drift splat
  round 12, drift candidate generation round 13, both
  byte-identical PNG vs the OCaml reference on snow/rain/
  wind/aperture probes) — see
  `trace_kernel_handle` in
  `render.ml`) are refused by the dispatcher and run on the
  OCaml reference. An SA backend declares its own eligibility
  the same way; partial coverage is fine, silent semantic
  substitution is not.
- Threading: row blocks are independent; the kernel must be
  reentrant per row block with no shared mutable state except
  read-only scene blobs and grow-only scratch.

### 3.3 Numerics

- `f64` everywhere in eval and trace accumulation; `f32` only
  where the C kernel already uses it (documented per site).
- Same float operations in the same accumulation order as the
  OCaml reference. FMA contraction off (`-ffp-contract=off`
  in `build.sh` today; the SA equivalent must be set
  explicitly). No fast-math reassociation.
- Integer ops wrap; shifts are logical where the reference
  says so.

## 4. Acceptance for landing an SA backend

All of the following, measured, not asserted. The C and OCaml
backends pass these today and are the referee.

1. **Bit-exact eval**: `BOB_EVAL_KERNEL=sa` vs `=c` vs
   `=ocaml` produce identical stdout/stderr (timing fields
   normalised) on all 42 upstream examples, and identical
   GLB bytes on the `game_character --scene` bench.
2. **Bit-exact render**: SA trace vs C trace vs OCaml trace
   produce identical PNG bytes on the retained bench scenes
   (`bench/render_box1.pipe`, `bench/render_redfloor_named.pipe`,
   `bench/render_finish_all.pipe`) at their scripted size/spp.
   (C vs OCaml already meet this; pixel-mean agreement with
   the upstream oracle is a separate, looser check.)
3. **Loud refusal**: ineligible scenes and unknown env values
   fail with a named reason and exit 1, never a silent
   fallback or a wrong-but-plausible image.
4. **Speed**: alternating same-machine runs against the C
   backend on tree/GLB/render benches; report median and min
   for both. Parity is the bar to replace C as default;
   slower-but-correct may land behind the env switch only.
5. **No call-site change**: the landing diff touches the
   backend module/files and `build.sh` wiring only. If a call
   site must change, the interface was wrong — fix this
   document and the signature first, in the open.

Round 14 note (2026-12-27): the C/OCaml referee now includes
the upstream light-subset estimator (share/picks/mark/many,
clamp-before-many) and rounded-edge normal blending (fx
auto-on, neighbour normals in the blob edges section); an SA
backend must reproduce both, including the mark-rng draw
condition (few||subset) and repeated picks of a dominant
light, to pass the bit-exact render gate above.

Until the user orders implementation, the only SA work
allowed here is keeping this document and the `Sa` slot's
loud failure accurate as the C/OCaml interfaces evolve.

Round 15 note (2026-12-27): the C/OCaml referee now also
includes upstream cc_a = 0.0025 clearcoat alpha, f64 BSDF
eval/lobe/pdf/sampling and sample_light, f64 closest-hit
leaf quads (meet acceptance verbatim), ground contact rule,
shadow ground occlusion + pass_through Fresnel/depth tint,
C exposure-meter rows and C PNG deflate (both bit-identical
to the OCaml forms they replace); an SA backend must
reproduce these to pass the bit-exact gates above. SA
remains documentation only.

Round 16 note (2026-12-27): the C/OCaml referee now also
includes upstream hair touch() verbatim (clamped s, t > 2r,
signed h) with every-strand shadow attenuation, the C hair
grow kernel (flat 32-double segs, bit-identical to the OCaml
grow on the fur bench), parallel hair BVH build/widen with
identical splits, sig medium absorption tracking
(beta *= sig_c^(sig_k*t) per segment, set/cleared on
refract in/out from the uneval material), and bind rest
extent for plo/phi. An SA backend must reproduce these to
pass the bit-exact gates above. SA remains documentation
only; BOB_EVAL_KERNEL=sa rc=1 loud, no fallback.

Round 17 note (2026-12-27): the C/OCaml referee now also
includes the upstream f32 denoise verbatim (f32 planes,
set_pixel min(x,1e15) rounding, prep/light/allow/final f64
math stored to f32, guide s=max(0,sa,sn), patch-mean frame
edge replication, output variance sqrt(v*sqrt(v*var_in));
guide cache for steps 1/2 is bit-identical reuse, vector
chunks never overshoot [lo,hi) so no right-edge pollution),
the C mesh BVH build+widen (identical SAH splits/order/
tables to the OCaml build), hair registration without the
blob blit (flat hair array passes through, parallel prep),
CSG add/cut warnings verbatim (mat lost / cut misses) and
scale-adaptive classify candidate search (exact-overlap set
unchanged). Bench PNG md5s changed this round only through
the denoise semantic correction, disclosed in README
round 17 with meanabs improvements vs oracle. An SA backend
must reproduce these to pass the bit-exact gates above. SA
remains documentation only; BOB_EVAL_KERNEL=sa rc=1 loud,
no fallback.

Round 17 addendum semantics an SA backend must reproduce:
cc_a blur widening (lam<2, cc_a=max(cc_a,blur^2)), RNG
double-draw left-to-right order, f64 camera ray, part
axes/turns()/at_rest extent projection (tier A; rest-
triangle lookup tier B labelled). SA remains documentation
only; BOB_EVAL_KERNEL=sa rc=1 loud, no fallback.

Round 18 note (2026-12-27): the C/OCaml referee now also
includes the upstream BVH walker (Ray::new f64 inverse +
origin extrapolation, leaf() slab bounds, nearest-first
descent), meet() f64 verbatim, coplanar above() tie rule,
shadow()/pass_through() transmittance (no f32 octets),
guide tint/sky state machine, value_noise/pattern/planks
f64, dirt fx.z (blob extra slot 47, hair slot 23 hmat;
bounce<2 cosine occlusion ray, base lerp to
base*(0.3,0.26,0.2), rough dulls), rot-turns tier B
(at_rest/rest_records/material_at/pieces/differ; rest
records currently OCaml-only, eligibility-refused in C),
and CSG UV soup survival with all_apart/at_once UV
refusal. Bench PNG md5 changes this round are semantic
corrections disclosed in README round 18 (redfloor
meanabs vs oracle 0.000, dirt probe C byte-identical to
oracle). An SA backend must reproduce these to pass the
bit-exact gates above. SA remains documentation only;
BOB_EVAL_KERNEL=sa rc=1 loud, no fallback.

Round 19 integration note (2026-12-27): referee semantics
now include fin-known apply_material (fin set only when
preset/look recognised the name; skin sss only when look
ran), pend split branches in the C trace (pend[4] LIFO,
Fresnel-weighted reflection, guide closed on pop), hair
above() tie by hmat then segment number, and rest-record
material_at frame transform in the C trace (extended
registration blob). SSS/rest probes byte-identical to
oracle, glass C meanabs 0.034. SA remains documentation
only; BOB_EVAL_KERNEL=sa rc=1 loud, no fallback.

Round 20 note: SA kernel still documentation only (user
order); BOB_EVAL_KERNEL=sa rechecked rc=1 loud, no fallback.
Glass/steel closed vs oracle, toss order and strand/flake
semantics corrected in C+OCaml; eval allocation -14..-27%
words; static link version 3.87->2.62ms. 42/42 verbatim
twice, GLB byte-identical. Residuals in README round 20.

Round 21 note: SA kernel still documentation only (user
order); BOB_EVAL_KERNEL=sa rechecked rc=1 loud, no fallback.
Referee semantics now include aniso/brush GGX (brush_frame,
asp, alpha_x/alpha_y, ground Place centre), flake RNG
Rng::new(seed^i,i)+start(n), shutter moments (seed offset,
row/fall blend pre-denoise), strand alpha pass-through, and
guide tint state machine. Snow/shutter/alpha probes near or
byte-identical to oracle; 42/42 verbatim twice, GLB
byte-identical. Residuals in README round 21.

Round 22 note: SA kernel still documentation only (user
order); BOB_EVAL_KERNEL=sa rechecked rc=1 loud, no fallback.
Referee semantics now include transparent straight-alpha
coverage/moment weights, ortho frame_camera/ray, room
area-light MIS without glare in pdf + meter lens disc,
frames>1 shutter moments with held film bbox, and lazy C
entry for version/help. Transparent/ortho/room/frames probes
byte-identical to oracle; 42/42 verbatim twice, GLB
byte-identical. Residuals in README round 22.

Round 23 note: SA kernel still documentation only (user
order); BOB_EVAL_KERNEL=sa rechecked rc=1 loud, no fallback.
Referee semantics now include no-ground sweep guard
(ground.is_some_and), upstream clamped murk, physical-sky
sun attenuation + windows by_day, empty-list empty mesh
(no mesh-less part), film frames/clips/progress/GIF/Y4M and
empty-scene rc, eval_num exact-order numeric evaluation, and
spec in the C lazy entry. No-ground/physical/legacy/film/
empty probes byte-identical or residual-level vs oracle;
42/42 verbatim twice, GLB byte-identical. Residuals in
README round 23.

Round 25 note: SA kernel still documentation only (user
order); BOB_EVAL_KERNEL=sa rechecked rc=1 loud, no fallback.
transform_chain op2 is rot_x (one-number rot() is rx, round
25 xyz semantics; C and OCaml reference agree). No new
kernel ops this round. Oracle updated f899abce -> 3cf03907
(1.3.1) after verification: 42/42 verbatim vs old, 32/42
vs new (face-count topology diffs). Residuals in README
round 25.

Round 26 note: SA kernel still documentation only (user
order). Fast raster kernel is C (src/fast_kernel.c) behind
the same eval-kernel abstraction shape: flat tri/mat/light/
instance arrays in, RGB bytes out -- an SA backend could
replace it later, not implemented. CPU SIMD/multithread
only, no GPU dependency (user order).
