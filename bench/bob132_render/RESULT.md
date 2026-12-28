# Bob 1.3.2 render batch (2026-12-28)

Oracle `bob-upstream` 6896039 vs 3cf0390, diffs of `src/render.rt`,
`src/render/draw.rt`, `src/main.rt`, `src/cli.rt`. Ours:
`src/render.ml`, `src/trace_kernel.c`, `blender_common.ml`.
Probes in this directory (`probe.py`, `sanity.py`, `*.pipe`);
times are median of 3 wall-clock runs, same machine (4 cores),
same script/size both sides. No byte-identical renders anywhere
(different RNG streams); pixel stats below.

## Upstream changes and verdicts

### render.rt — copied
- **Two-pass + stored light** (`Ctx::spots`): gate
  `exp>0 && spp>4 && !part && fall empty` (transparent, films and
  shutter moments now included). First pass `some` samples
  (film: spp first reduced by `(max(spp,10)-10)/5`, some=4;
  still: `some=max(4,(spp+10)/7)`), diffuse vertex at bounce 1
  records light into 3x2^17 atomic words (low 40 bits sum x4096
  exposure-scaled, high bits count + two place marks, collision
  reads as unknown). `lack()` allocates the rest by 3x3
  variance/edge/fur weight; budget `all=sum.x*0.92`, or spots
  dropped and `all=min(sum.x, w*h*(spp-some)*0.78)` when spot
  hits < `w*h*some/10`. Second pass diffuse paths terminate at
  a known spot (count>=4) adding `by*light`.
  Implemented in OCaml (`trace_ocaml`, fork chunks merge spot
  words by addition = upstream atomic-sum semantics) and C
  kernel (one shared atomic table across row threads,
  `caml_trace_batch_ex` raw-14-float rows). Deviations: pass-2
  sample indices continue `some..` (upstream reseeds with a
  was-flag; ours unbiased); transparent coverage is
  hits/(some+extra) (upstream coverage-weighted hits,
  approximately equivalent); fur lack factor keyed on furry
  count >9 (upstream normal-plane marker >9).
- **Block-adaptive early stop removed** upstream; removed here
  in two-pass mode (single-pass spp<=4 keeps full spp as
  upstream; our old block stop only ever applied spp>=16,
  which is now always two-pass when exp>0).
- **`worth()` direct-light roulette** unified for lights, env
  and emissive triangles (env previously exempt):
  `much=max_comp(v)*exp*(fur?10:20)`, always keep at bounce 0
  non-fur / much>=1 / exp<=0, else keep with prob. much scaled
  1/much and skip the shadow ray. Inserted at all 12 direct
  sites in both OCaml and C paths (flake/strand fur=true, SSS,
  opaque; v0 without MIS factor; few-lights/subset semantics
  preserved).
- **Alpha cutout exempt for strands** (`s.on < STRAND`): fur on
  an alpha<1 part is solid. Fixed in both paths (was same
  defect as pre-1.3.2 upstream).
- Internal only, no action: strands intersected before mesh
  BVH, `meet` front-face sign from lanes, halo emitter
  radiance/pdf folded, `crew` 64MB reserve, pool allocator and
  `mod coat` in main.rt.

### cli.rt — copied
- **Motion-blur moments adaptive**: `most=clamp(spp/2,1,32)`
  when shutter>0 and not fast; script rerun at +0.4/+1.0 of
  shutter open, projected vertex travel (`render::travel`,
  ground corners included) sets
  `moments=min(int(far/1.5), max(int(far/2), spp/7))` capped
  `most-1`, +1; `travel=1e9` (all moments) on empty held bbox
  with unset camera, air/wind, or `tells()` hash change
  (world/lights/textures/material colour+alpha+emissive/
  shader_scale/snow+lit/tex_scale+verts/UVs). Single moment
  renders mid-shutter at full spp. `held.film` removed;
  film-ness from frames>1 (`Render.set_film`).
  Adaptations: tells quantizes look to a 1/8 grid; cam_basis
  auto-frames from held bbox/view as render() does.
- Not render, checked only: `path_key` by inode (batch
  overwrite via hardlink/symlink alias), `finish()` UV drape
  after weld on load, load UV order. Ours has no equivalent
  inode key or post-weld drape on the load path — residual,
  out of this batch's render scope.

### render/draw.rt (--fast) — residual
Upstream changes are mostly speed (projection matrix, sheet
row spans, 32-tri group bounding balls, light-net
coarse-to-fine, shine gating, whole-pixel shortcut) plus
`lit()` early-out -1 outside the lamp map. Ours is an own C
rasterizer (`src/fast_kernel.c`), not a draw.rt port, so
item-by-item equivalence does not hold; probe numbers below
show the standing divergence (fast_glass floor near-black,
fur as 49k ribbon tris vs upstream strand pieces, bounces
log 6 vs 12). Registered as residual; not introduced by
1.3.2 and not fixed here.

### buildings all-cores
Upstream example dropped `threads=1`. Ours already defaults
to all cores: log `threads=4` on this 4-core box both sides.

## Probe results (after; median of 3)

| case | ours | oracle | ratio | mean\|d\| | p99 | exact px | mean ours/oracle |
|---|---|---|---|---|---|---|---|
| room 320x240 spp64 | 6.16s | 6.74s | 0.91 | 0.24 | 2 | 46.7% | 104.5/104.5 |
| room8 spp8 | 1.33s | 1.31s | 1.01 | 0.51 | 3 | 26.7% | 104.5/104.5 |
| glass_alpha spp32 | 5.15s | 4.82s | 1.07 | 0.45 | 8 | 54.2% | 166.1/166.3 |
| transparent spp16 | 0.49s | 0.38s | 1.27 | 0.03 | 1 | 95.0% | 18.3/18.3, alpha 35.0/35.0 |
| motion_static 2f spp32 | 1.18s | 1.01s | 1.17 | 0.04 | 1 | 87.2% | 166.6/166.6 |
| motion_move 2f | 3.26s | 2.93s | 1.11 | 0.04 | 1 | 87.0% | 167.4/167.4 |
| motion_colour 2f | 2.99s | 0.98s | 3.06 | 0.29 | 2 | 51.3% | 166.4/166.4 |
| fast_room | 0.21s | 0.16s | 1.30 | 14.27 | 76 | 0.2% | 112.2/116.6 |
| fast_glass | 0.24s | 0.68s | 0.35 | 72.51 | 202 | 0.0% | 106.2/168.7 |
| buildings 240x135 spp4 (1 run) | 145.3s | 1.19s | 122 | 1.36 | 15 | 35.9% | 103.0/103.6 |

Logs match oracle shape (size/spp/bounces/tris/lights/threads)
on all path cases; motion_move spp=35 both sides (film
reduction + moments), motion_static/colour spp=32 single
moment both sides.

Sanity (`sanity.py`): spp4/spp2 (below two-pass gate) rc=0,
mean|d| 0.63/1.28, means equal. OCaml path
(`BOB_TRACE_KERNEL=0`) vs C path room spp32: 100.0% pixels
exact, mean|d|=0.00; both mean|d|=0.31 vs oracle.
`BOB_TWOPASS=0` room8 1.48s vs two-pass 1.25s.

## Residuals (honest)
- **buildings / shader-material scenes**: C kernel eligibility
  refuses shader>12 or UV-sheet materials, so buildings runs
  the OCaml tracer: trace 142.9s vs oracle 0.63s at
  240x135 spp4, tris 256124 vs 252020. Pre-existing, not a
  1.3.2 delta; pixels still close (mean|d| 1.36).
- **--fast renderer** divergence above (own rasterizer).
- **motion_colour wall time** 3.06x: trace only 100ms; script
  reruns for travel/moments dominate (eval overhead).
- cli `path_key` inode + load post-weld UV drape not ported.
- 42-example 19 DIFF density residuals untouched (out of
  scope unless render-related; none found render-related).
