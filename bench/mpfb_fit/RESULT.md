# MPFB fitting thread 6/8 — diff-driven parameter iteration

User workflow implemented in `diff_loop.py`:
1. **White-model skin (no eyes)** — morph weights fit to black/white
   silhouette IoU over train views (`bench/head2/views`, holdout reported only).
2. **Install eyes** — eyeball spheres; eye params (IPD scale, radius scale,
   height) fit to measured-76 (IPD 0.412W, eye width 0.181W) + silhouette.
3. **Install brows** — brow ellipsoids; params fit to measured-76
   (length 0.311W, 0.117W above pupil, interbrow 0.124W).
4. **DIFF loop** — joint coordinate descent on all params,
   loss = (1 − IoU) + 0.3·normal-map diff (when an aligned reference
   normal map is supplied) + 0.5·measured-76 penalty; loops to IoU
   target 0.946 or max rounds. Jev review remains a separate gate.

Presets (`PRESETS` in diff_loop.py): age young/adult/old, sex female/male,
race caucasian/asian/african macro starting weights, applied by
target-name substring — real MPFB macro targets plug in unchanged.

`fit_morph.py`: base OBJ + `.target` dir (MakeHuman format
`vidx dx dy dz`) → weights in [0,1], measured-76 landmark penalty hook,
fitted OBJ out. Silhouette by vertex splatting; splat IoU of iter20
0.8879/0.8728 vs exact 0.8961/0.8707 (close, consistent for fitting).

## Verification (synthetic, no external data)
- Recovery test (`recovery_test.py`): ground-truth weights
  [0.6,0.4,0.8,0.5,0.7] → silhouettes → fit from zero recovered
  [0.625,0.375,0.75,0.5,0.75], max |Δw| = 0.05, IoU vs GT
  train 0.9960 / holdout 0.9966. Optimiser + diff loss work.
- Full stage pipeline on iter20 + synthetic morphs: skin IoU 0.8874,
  eyes/brows installed inside silhouette (no IoU change, correct),
  diff loop converged, final splat IoU 0.8879/0.8728. Synthetic morphs
  are one-sided and iter20 is already fitted, so no gain expected here;
  real morph targets are the missing input.
- Plaster: `diff_plaster.png`, side-by-side `plaster_compare.png`
  (iter20 top, diff-fitted white-skin+eyes+brows bottom).

## Blocker — real MPFB data
MPFB2 was cloned to `~/workspace/mpfb-fit/mpfb2` but the clone failed an
execution-risk check; per system notice its content must not be loaded,
copied into the repo, or processed until the user personally confirms.
So no real base mesh / `.target` weights were fitted in this thread.
Once confirmed (or another thread lands CC0 data in-repo), run:
`fit_morph.py --base <base.obj> --targets <targets/> --out fitted.obj`
then `diff_loop` stages with preset start; expected first real numbers:
skin IoU, eye/brow measured errors, plaster sheet.

## 2026-12-28 night: preset noise fix + character + diffuse
- Root cause of preset surface noise: 4 race targets were raw
  MakeHuman dm in 5030-subset index space, shipped into both
  trees whose detail targets are ocbl metres (assets 5030 /
  demos 5456 subset). Bridged via index_map (orig index) +
  (dx,-dz,dy)*0.1, NN-filled demos-only rows; edge roughness
  asian 6.76mm -> 0.16mm. Also fixed mpfb.ml preset delta
  m->dm x10 and fit_real.py delta x0.1 double-scale.
- validate_morph.py recalibrated: auto nose-tip origin + temple
  W, sibling index_map skin filter, landmarks from measured-76
  (eye +0.246W, mouth -0.149W, chin -0.38W rel tip). iter20
  chin_neck_fusion_warn still fires; MPFB base chin/neck pass.
- character.py: young asian female white model -> skin/nose ->
  eyes -> brows -> mouth -> ponytail -> DIFF loop (IoU +
  measured-76 head-width penalty, weight caps vs overfit).
  Train IoU 0.810 / holdout 0.820 (cropped head+neck).
- diffuse_render.py: generated UV matching user diffuse layout
  (no vt shipped), z-buffer textured render; eye texture
  (iris disc + sclera ring) planar-projected on eyeballs.
  character_compare.png plaster|diffuse, character_diffuse.png
  4-view sheet, character_uv.obj + diffuse.jpg/eye_diffuse.jpg.
- Residuals: validator 12 warns on character (socket depth,
  nose protrusion/angle, nostril sampling, lip peaks, E-line);
  eyeball visible cap small; hair cap hood-like at sides.

## 2026-12-29 night: parameter-only DIFF, plaster standard
- User ruling: white-model parameter tuning only, no clay/CSG;
  eyes/brows/hair are independent assemblies, white model intact.
- character.py: helper geometry (orig>=13380) dropped from skin
  (plaster stripes gone); nose/mouth params fit item-by-item vs
  measured-76 (protrusion 0.052->0.076W in fit frame, width
  0.229->0.209, tip angle 130->97, nasolabial 166->124);
  eyebrows-trans=1.0 brow ridge; eyeball r 12.5mm + lid shell
  assembly; hair cap azimuth hairline (front/side/back).
- validate_morph.py: tip-origin frame, group-aware sampling
  (brow/hair excluded, cornea from eye_white, eye landmark from
  assembly centroid), subnasale recess point, nostril pit median,
  lip seam plateau detection. Character warn 12 -> 4
  (lid_wrap_above x2, nostril_symmetry 0.0132, lip_upper_height
  profile estimate); socket depth 0.072W vs target 0.078.
  iter20 chin_neck_fusion_warn still fires (control).
- diffuse_render.py UV realigned to plaster landmarks: azimuth
  scale 1.55 (texture eye centres u 0.415/0.582), v piecewise
  chin/mouth/eye/brow rows; iris disc 0.58. character_compare.png
  plaster|diffuse aligned (eyes/mouth on landmarks).
- IoU train 0.8079 / holdout 0.8175 (cropped head+neck).

## 2026-12-29 night 2: assembly fixes (parameter-only, no sculpt/CSG)
- Root causes found: lid shell radius 0.99r was inside the eyeball;
  brow ellipsoid sat behind the skin surface; hair cap ellipsoid was
  inside the skull (front/top); ponytail tube projected below the
  chin as the neck spike. All assemblies, white model untouched.
- Eyes: flattened ellipsoid lid shell (1.05/0.62/1.18 r) offset
  forward over the skin eye hole, almond aperture (upper 0.30 /
  lower 0.24, corner taper); eyeball recessed then re-forwarded to
  socket depth 0.022W, lid wrap -0.003W. Iris disc 0.60.
- Brows: arched tapered tube assembly on the 76 line (length
  0.316W, 0.117W above pupil), visible plaster + diffuse.
- Hair: cap enlarged outside skull, azimuth hairline (front centre
  high, temples lower, back low), 49x64 grid; ponytail hugs the
  back, shorter/slimmer, visible side/back, no front spike.
  Neck collar assembly covers the jagged cut edge.
- Female parameters held out of DIFF undo: cheek-bones -0.35,
  cheek-volume -0.25, chin-width -0.45, chin-triangle 0.35,
  chin-prominent -0.15, chin-height 0.15, forehead-temple -0.2,
  head-oval 0.35, neck-scale-horiz -0.2; race preset frozen at 1.0.
- validate_morph.py calibration: assemblies (brow/hair/neck) out of
  skin sampling, lip seam window at measured mouth, lip peak
  windows, subnasale = steepest profile retreat, rim sample clear
  of the eyeball. Character warn 4 -> 0; iter20 control still
  chin_neck_fusion_warn=1 (11 warns).
- IoU train 0.8124 / holdout 0.8187 (cropped head+neck).
- Residuals: plaster eyes still ball-like (lid same colour), hair
  cap helmet edge, neck collar pedestal-like, face still long;
  hair is cap+ponytail, no strands; not at the 95 gate.

## 2026-12-29 night 3: lid coverage, hairline, neck, face length
- Root cause eyes still round: lid shell front surface sat
  behind the eyeball (0.62 y-squash, 1.5mm), ball covered lid.
  New lid shell ellipsoid (1.08,1.04,1.10)r centred on eyeball,
  almond aperture upper +0.20r / lower -0.45r (covers top ~1/3
  of iris, fissure 0.65r), eyeball recessed 1.5mm, dark lash
  line tube along upper margin defines the almond in plaster.
- Hair cap 97x128 grid, edge ring snapped to hairline curve
  (no pixel stair), sides lowered over ears; side-lock slabs
  removed; ponytail curve densified (17 pts, seg 20).
- Neck pedestal cylinder replaced by tapered neck/shoulders
  assembly in skin colour (diffuse COL neck added).
- Face length: head-scale-vert 0.25->0.10, head-scale-horiz
  -0.50->-0.30, frozen out of DIFF undo (H/W toward 76 1.358).
- validate_morph.py: W auto from skin-only temple band p90
  (assemblies no longer drift calibration; matches 0.1504
  anchor), lip peaks = first local extremum outward from seam
  (global frontmost was nose-underside slope). Character
  warn 0 at anchor W 0.1504; iter20 control still
  chin_neck_fusion_warn=1. Auto-W lip warn remains (wider head
  scales landmark windows) -- recorded, not hidden.
- IoU train 0.8102 / holdout 0.8172 (cropped head+neck).
- Residuals: hair cap still smooth helmet (no strands), eyes
  sleepy, jaw-side skin cut spikes at neck, face still longish;
  not at the 95 gate, not complete.

## 2026-12-29 night 4: awake lid, hair strands/fringe, neck spikes, female params
- Lid upper margin +0.20r -> +0.36r (covers top ~1/5 of iris
  diameter, was ~1/3 sleepy); fissure 0.81r = 0.070W (76: 0.067W).
  Lash line follows. Eyes read awake in plaster + diffuse.
- Hair: procedural strand stripes in diffuse_render (azimuth
  stripes swept back + fine grain + anisotropic highlight band,
  render-side only); fringe shell assembly over forehead
  (wavy lower edge), thinner side locks in front of ears,
  one ponytail strand over the shoulder visible from front.
  tube() parallel-transport frame fixes ponytail segment flips.
- Neck spikes: skin cut faces filtered (side z<-0.095 |x|>0.03,
  back z<-0.075 y>0); chin centre kept (no sawtooth).
- Female/face-length params frozen out of DIFF: head-round 0.15,
  head-fat 0.05, chin-jaw-drop -0.20, forehead-scale-vert -0.15.
  Wider/shorter head-scale variants tried (vert 0.0/horiz -0.15,
  vert 0.05/horiz -0.22) dropped IoU and broke validator, reverted
  to vert 0.10/horiz -0.30.
- Validator 0 warn at anchor W 0.1504; auto W 0.1607 still
  1 warn (lip_closure_recess, pre-existing). IoU train 0.8052 /
  holdout 0.8181 (cropped head+neck).
- Residuals: hair cap still helmet-like with ribbed stripes,
  fringe straight-cut, back neck skin flap, face still longish;
  not at the 95 gate, not complete.

## 2026-12-29 night 5: no fringe/locks, fine strands, lid colour
- Fringe shell + side locks removed (ribbon-like); swept-back
  hairline restored (front centre lift 0.020->0.027), character
  ponytail no fringe. Main ponytail thickened (r 0.029-0.033),
  shoulder strand thickened tapered (0.016->0.006) front-visible.
- Hair strand texture fine + low contrast: stripe freq 55->150
  amplitude 0.14->0.04, fine grain 420, highlight band 0.55->0.22,
  base 1.35->1.12 darker; ribbed helmet look gone.
- Lid/neck colour matched to diffuse skin median
  (0.93,0.76,0.66)->(0.70,0.48,0.38): white band over eyes gone.
  Iris disc 0.60->0.52 of eyeball radius, darkened x0.72.
- Validator 0 warn at anchor W 0.1504; auto W still 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8052 /
  holdout 0.8181 (unchanged params, assembly/render only).
- Residuals: hair cap still smooth helmet edge, ponytail
  straight slab, face still longish; not at 95 gate, not complete.

## 2026-12-29 night 6: hairline/thirds, hug cap, smooth shading
- Measured-76 thirds: glabella pupil+0.106W + upper third
  0.358W -> hairline z 0.093 fitted; cap front centre was
  0.089 but read high from the egg cap (top fitted 0.158 vs
  scalp 0.147) and centre-peak arc. Cap ellipsoid now hugs
  skull: c(0,-0.042,0.060) rad(0.092,0.103,0.109) base, top
  fitted 0.151, front -0.112 (was -0.134), front-centre lift
  0.027->0.024 + temple raise 0.012 flattening the arc.
  (0.148 top let scalp poke through; +3mm shell fixed it.)
- Shoulder ponytail strand deleted (straight slab from
  front); ponytail hangs at back only, visible side/back.
- diffuse_render.py: area-weighted smooth vertex normals,
  barycentric interpolation per pixel (plaster + diffuse),
  bilinear diffuse sampling. Low-poly facet blotches gone.
- Validator 0 warn at anchor W 0.1504; auto W still 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8052 /
  holdout 0.8181 (params unchanged, assembly/render only).
- Residuals: cap still smooth helmet edge, forehead still
  largish, ponytail slab at back, neck skin flap spikes
  side/back, face still longish; not at 95 gate, not complete.

## 2026-12-29 night 7: side hair/ears, neck/shoulders/collar, feminize
- Measured first: cheek half 0.44W (76 bizygomatic 0.428),
  jaw half 0.353W (76 0.384), skin neck width 0.594W
  (76 0.637) -- neck already slimmer than 76, pedestal was
  the assembly cone + flat crop, not the parameter.
- Hair: cap side hairline lowered (side term 0.068->0.088)
  + low sides widened x1.12 (ellipsoid narrows below z 0.02
  and left ears x +-0.087 outside); side hair panel shells
  (x ~+-0.090 base, bottom at ear mid height) cover the
  upper half of the ears. Ears still peek below the panels.
- Neck: neck-scale-horiz -0.2->-0.35 (validator neck width
  0.561W, jaw/neck ratio 1.43); assembly rings widened to
  flat shoulders rx 0.106 with sloped bottom edge, lower
  rings a slate collar/clothing group (validator skips
  collar assembly like neck/hair; diffuse COL collar).
  Front pedestal gone; side profile still cone-like.
- Feminize vs 76, frozen out of DIFF: cheek-bones -0.50,
  chin-width -0.60, chin-jaw-drop -0.35, head-oval 0.38,
  mouth-upperlip-volume 0.55 / lowerlip-volume 0.35
  (fuller lips, heights stay). Lip profile-peak estimator
  is fragile: head-oval 0.40 flipped lip_lower_height to
  0.108 warn, 0.38 reads 0.072 (76 0.067), upper 0.048
  (76 0.052); bisected cheek/chin/neck/lip-volume, only
  head-oval moved it.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing); iter20 control
  chin_neck_fusion_warn still fires. IoU train 0.8079 /
  holdout 0.8232 (cropped head+neck).
- Residuals: cap still smooth helmet/beanie edge, forehead
  largish, face still longish/masculine, side neck cone,
  skin flap spikes side/back, ponytail slab; not at 95
  gate, not complete.

## 2026-12-29 night 8: strand-bundle hair, round-shoulder collar
- Hair: 400 tapered tube bundles (r 2.0-3.2mm, 4 shade groups
  hair_s1..s4) rooted at the hairline (tips irregularly past the
  cap edge) or scalp interior, swept over the cap surface to the
  ponytail gather, then coating the ponytail core (shrunk x0.8)
  to varying lengths. Dark cap remains as under-layer (grid
  65x96); smooth beanie edge replaced by strand tips. Validator
  skip list now prefix-matches hair* assemblies.
- Collar: crew-neck rim scooped at front, shoulder dome rings
  (rx to 0.108) curving out/down, bottom edge arcing up at
  centre; trapezoid slab / pointed V bottom gone.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing); iter20 control
  chin_neck_fusion_warn still fires. IoU train 0.8079 /
  holdout 0.8232 (params unchanged, assembly only).
- Residuals: combed-back grooves still regular/deep at front,
  hairline tips slightly spiky, ponytail top core bare above
  strand ramp, side panel rectangle edge at ear, nape/jaw skin
  flap spikes, forehead largish, face longish/masculine; not
  at 95 gate, not complete.

## 2026-12-29 night 9: fine strands, side-part sweep, lower sides
- Hair strands doubled and fined: 400 -> 800 bundles, radius
  2.0-3.2mm -> 1.0-1.6mm, lift 2-10mm -> 1-5mm, wiggle halved;
  shade groups compressed (s1 0.155 .. s4 0.200, was
  0.14..0.245) and cap/panel/ponytail-core colours moved to
  the strand mean, so grooves no longer read as slicked-back
  ribs. Roots biased to front/sides (55% front Gaussian) after
  uniform azimuth left a smooth cap band above the forehead;
  bundle tip radius factor 0.35 -> 0.65.
- Side part: front/top strands sweep diagonally toward +x
  (part on -x; azimuth drift up to ~0.62 rad mid-path,
  unwound into the gather) instead of all slicking straight
  back; diagonal flow visible in plaster.
- Hairline sides lowered: side term 0.088*|x|^3 ->
  0.108*|x|^2.5, sides cover more of the ears.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing); iter20 control
  chin_neck_fusion_warn still fires (12 warn). IoU train
  0.8079 / holdout 0.8232 (params unchanged, assembly only).
- Residuals: diffuse hair still beanie-like silhouette,
  forehead largish, face longish/masculine, ponytail slab,
  nape/jaw skin flap spikes; not at 95 gate, not complete.

## 2026-12-29 night 10: hair volume tightened to scalp
- Cap radius (0.092,0.103,0.109) -> (0.089,0.100,0.106);
  low-side widening 0.12 -> 0.06; strand lift 1-5mm ->
  0.3-1.8mm, wiggle 2-8 -> 1-4 (direction units), bundle
  radius 1.0-1.6mm -> 0.8-1.3mm; side panels x 0.090 ->
  0.0885 hugging the ears. Mushroom silhouette reduced.
- Hairline centre lowered: base term 0.052 -> 0.046, front
  centre raise 0.024 -> 0.014.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8079 /
  holdout 0.8232 (params unchanged, assembly only).
- Residuals: hair still beanie-like silhouette, temple skin
  band above ears, forehead largish, face longish/masculine,
  ponytail slab, nape/jaw skin flap spikes; not at 95 gate,
  not complete.

## 2026-12-29 night 11: natural hairline curve, temple wrap
- Hairline front edge is now a natural curve instead of a
  straight beanie rim: slight widow's peak dipping at centre
  (-0.010 gaussian, sigma 0.15 in direction-x), shallow
  recession arcs either side (+0.007 at |x|~0.46), temples
  descending (-0.022 at |x|~0.84) to wrap the temple band.
- Temple wrap: cap_point bulges the front-side quadrant out
  (+5.5% x at |dx|~0.78, front, below z 0.11) where cap radius
  was under skin width and left a skin band above the ears;
  side panels extended forward/up over the temple with curved
  top AND bottom edges tapering into the temple, x hugging the
  head ellipsoid (steep fall + floor clamp had made a flat
  sheet reading as a white rectangle from the side, then a
  dark block from the front; both fixed and re-rendered).
- Strand tips irregular along the curve: per-azimuth smooth
  wave (7/13/23 cycles) + per-strand jitter, root phi offset
  clipped [-0.055, 0.095] (was uniform [-0.01, 0.03]).
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8079 /
  holdout 0.8232 (params unchanged, assembly only).
- Residuals: hair top still beanie-like silhouette, forehead
  largish, face longish/masculine, ponytail slab with bare
  core at back, nape/jaw skin flap spikes; not at 95 gate,
  not complete.

## 2026-12-29 night 12: flattened crown, cap strand texture, hairline ring only
- Crown flattened/narrowed: cap R (0.089,0.100,0.106) ->
  (0.0885,0.100,0.104), centre z 0.060 -> 0.062, plus x/y
  taper above z 0.08 (x -3%, y -2% at top; ear-level sides
  untouched). First attempt (R 0.088/0.099/0.103, taper
  5.5%/4%) let scalp poke through the front crown, seen in
  render and reverted to the values above; re-render clean.
- Strand bundles now hairline ring only: 900 bundles rooted
  at the hairline, running 30-48% of the way to the gather
  and tapering out (was 800 full-length to gather + ponytail
  coat). Ponytail core back to 0.95 radius (was 0.8 under
  strand coat), textured like the cap.
- Cap diffuse is a procedural strand texture, not flat
  colour: dense azimuth strand lines (260 rad^-1, phase
  drifting with height + two low-freq waves), second octave,
  anisotropic highlight band across the crown modulated by
  the strand phase.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8079 /
  holdout 0.8232 (params unchanged, assembly/render only).
- Residuals: crown silhouette still somewhat beanie-like,
  forehead largish, face longish/masculine, ponytail slab,
  nape/jaw skin flap spikes; not at 95 gate, not complete.

## 2026-12-29 night 13: shorter lower third, softer jaw, narrower cap sides
- Measured first vs 76: chin 0.860W below pupil (76 thirds
  imply 0.698W), jaw band half-width 0.445W (76 bigonial half
  0.384W), cap shell 11-14mm off skin at temple z 0.06-0.10.
- White-model params only (no sculpt/CSG): chin-height
  +0.15 -> -0.35 (it was lengthening the lower third; chin
  up ~6mm, now 0.810W below pupil), head-round 0.15 -> 0.05,
  head-fat 0.05 -> -0.05, chin-bones -0.5 frozen out of DIFF
  (jaw half 0.445W -> 0.427W). Bisected: head-inverted-
  triangular 0.25 broke lip-peak detection (mouth moved),
  head-scale-vert 0.05 left lip_closure_recess marginal
  0.0027W; both reverted, recorded not hidden.
- Hair cap sides narrowed to temple: x taper -9% above
  z 0.035 (ear coverage below untouched), temple bulge
  0.055 -> 0.030, side panels x 0.0895 -> 0.0882.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing); iter20 control still
  chin_neck_fusion_warn (13 warn). IoU train 0.8024 /
  holdout 0.8144 (cropped head+neck; shorter face trades
  silhouette IoU for 76 thirds).
- Residuals: crown still somewhat beanie-like, forehead
  largish, face still longish vs 76 thirds, ponytail slab,
  nape/jaw skin flap spikes; not at 95 gate, not complete.

## 2026-12-29 night 14: rounder chin, lower hairline
- Measured first: chin tip pointed (0.079W wide within 10mm
  of tip, 0.810W below pupil vs 76 thirds 0.698W), hairline
  front centre 0.233W above pupil with forehead reading large.
- White-model params only (no sculpt/CSG): chin-triangle
  0.35 -> 0.0, chin-width -0.60 -> -0.35 (chin band +10mm
  0.079W -> 0.086W, chin 0.793W below pupil). Bisected:
  chin-width -0.10 broke lip detection (2 warn), forehead-
  scale-vert -0.30 dropped IoU; both reverted, recorded.
- Hairline lowered ~11mm at front centre (base term
  0.046 -> 0.042, centre raise 0.014 -> 0.011, widow peak
  -0.010 -> -0.014): front centre 0.160W above pupil,
  forehead visibly shorter in plaster + diffuse. First
  attempt (base 0.039) put hairline 2mm over the brows,
  reverted.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8017 /
  holdout 0.8135 (cropped head+neck).
- Residuals: crown still somewhat beanie-like, face still
  longish vs 76 thirds, ponytail slab, nape/jaw skin flap
  spikes; not at 95 gate, not complete.

## 2026-12-29 night 15: hairline raised half back, crown flattened
- Measured first: night-14 hairline front centre 0.160W
  above pupil read as a straight low fringe; cap half-width
  sat 3-12mm off the skin at fitted z 0.04-0.14 (beanie
  volume), cap top fitted 0.1499 vs skin 0.1484 (only
  1.5mm clearance, so top flattening is capped).
- Hairline raised ~half the night-14 lowering with a
  deeper natural arc: base 0.042 -> 0.0435, centre raise
  0.011 -> 0.0125, widow dip -0.014 -> -0.012, recession
  arcs 0.007 -> 0.011, temples stay low (-0.024). Front
  centre now 0.195W above pupil, recession 0.296W, temple
  wrap barely moved. Strand tips hang less past the edge
  (mean +0.010 -> -0.005 rad, max 0.095 -> 0.060).
- Crown flattened/narrowed: side taper -9% -> -10%, crown
  x taper -3% -> -4%, y taper -2% -> -2.8%, top z above
  0.12 compressed 1%. First attempt (-13%/-5.5%) let scalp
  poke through the upper sides in render; backed off and
  CAP_R x/y enlarged ~2% (0.0885/0.100 -> 0.0905/0.1015)
  so taper keeps the silhouette without poke-through,
  verified in plaster four views + diffuse.
- Validator 0 warn at anchor W 0.1504; auto W 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8017 /
  holdout 0.8135 (skin params unchanged, assembly only).
- Residuals: crown still somewhat beanie-like, face still
  longish vs 76 thirds, ponytail slab, nape/jaw skin flap
  spikes; not at 95 gate, not complete.

## 2026-12-29 night 16: swept-back hairline, no fringe, flatter crown
- Measured first: front-centre hairline 0.195W above pupil vs
  recession arcs 0.30W -- the deep centre dip read as a straight
  bowl fringe with a centre point in render.
- Hairline: centre raise 0.0125 -> 0.018, widow dip
  -0.012 -> -0.004 (centre ~0.29W above pupil), recession arcs
  first deepened to 0.017 (read M-shaped in render, recorded)
  then smoothed to 0.009 (~0.30W), temples -0.024 -> -0.018.
  Forehead fully exposed, edge arcs back at the sides.
- Strands swept back: side-part diagonal azimuth drift removed
  (sweep = 0, every strand runs straight back to the gather),
  tips never hang past the hairline (root offset clip max
  0.060 -> 0.0 rad, mean -0.020), back flow lengthened
  (t_max 0.30-0.48 -> 0.38-0.58).
- Crown flatter/narrower: side taper -10% -> -11% starting
  lower (z 0.035 -> 0.020), crown x taper -4% -> -5%, y taper
  -2.8% -> -3.5%, top compression 0.99 -> 0.985, low-side
  widening 0.06 -> 0.045 (0.02 let ears poke through the side
  panels in render, recorded and backed off).
- Validator 0 warn at anchor W 0.1504; auto W still 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8017 /
  holdout 0.8135 (skin params unchanged, assembly only).
  Plaster four views + diffuse personally viewed: no fringe,
  forehead exposed, strands swept back.
- Residuals: crown still somewhat beanie-like, ear disc shows
  through side panel in side/3-4 plaster, face still longish
  vs 76 thirds, ponytail slab, nape/jaw skin flap spikes;
  not at 95 gate, not complete.

## 2026-12-29 night 17: ears exposed, jaw softened, crown poke reduced
- Measured first: cap side edge fitted z ~-0.022 covered the
  whole ear (ear fitted z -0.028..0.060); chin 0.788W below
  pupil vs 76 thirds 0.698W; cap shell 9mm off skin at
  temple/crown bands.
- Hair assembly only: hairline lifted near the ear azimuth
  only (+0.045 x^2.5 gaussian in yd, temple wrap in front
  stays low), side panel bottom raised (zbot 0.014 -> 0.024)
  and panel x 0.0882 -> 0.0895, so the ear lower third shows
  in front/side/3-4. First attempt lift 0.070 exposed the
  flat panel as a white disc in side plaster; backed off.
  Extra side/crown taper (-14%/-6.5%) poked scalp through
  the crown in diffuse; reverted. Pre-existing night-16
  back-crown scalp patches reduced: CAP_R y 0.1015 -> 0.1035,
  crown y taper -3.5% -> -1.5% (patches much smaller, still
  residual at side/back crown).
- White-model params only (no sculpt/CSG), bisected one by
  one, frozen out of DIFF: cheek-bones -0.50 -> -0.65,
  chin-prominent -0.15 -> -0.30, head-fat -0.05 -> -0.20,
  chin-bones -0.5 -> -0.75, chin-jaw-drop -0.35 -> -0.55.
  Reverted after validator breakage, recorded not hidden:
  chin-height -0.45/-0.55 (lip detection), head-round -0.10
  (lip + E-line), chin-width -0.20 (lip), head-scale-vert
  0.07 (lip x3). Chin still 0.788W below pupil: every
  lower-third shortening lever breaks the lip estimator.
- Validator 0 warn at anchor W 0.1504; auto W still 1 warn
  (lip_closure_recess, pre-existing). IoU train 0.8011 /
  holdout 0.8129 (cropped head+neck). Plaster four views +
  diffuse personally viewed: ear lower third exposed, jaw
  softer, no fringe.
- Residuals: crown still somewhat beanie-like, side panel
  disc in side/3-4 plaster, small scalp patches side/back
  crown in diffuse, face still longish vs 76 thirds,
  ponytail slab, nape/jaw skin flap spikes; not at 95 gate,
  not complete.

## 2026-12-29 night 18: full-head strands, thin arched brows, nose/eyes
- Hair: strand bundles cover the whole head (1200 tubes,
  ~45% hairline-rooted, ~55% crown/side-rooted, all sweeping
  to the gather; per-strand radius 0.7-1.6mm, lift 0.4-3.8mm
  varying along the strand, length jitter). Cap shell darkened
  to a gap under-layer; azimuthal lump noise in cap_point
  (+-2% radius waves, mostly outward -- inward lumps and a
  shrunk cap both poked scalp spots through the crown, seen
  in render and reverted) breaks the smooth ellipsoid outline.
- Brows: tube radii ~40% thinner (max 2.8 -> 1.7mm), flatter
  squash_y 0.45, arch raised (sin term 0.038W -> 0.052W, tail
  drop -0.020W -> -0.030W); no longer thick/straight/masculine.
- Nose (white-model params only): measured width already
  0.196W vs 76 0.197W -- visual width was alae flare. All nose
  params frozen at baseline weights (any refit path broke
  lip/nostril estimators: flaring -0.25/volume -0.25 gave
  nostril+lip warns, recorded) with only nose-flaring
  0.25 -> 0.125; final width 0.197W, protrusion 0.0896W.
- Eyes: eyeball+lid recessed 2.5mm (socket depth 0.023 ->
  0.040W, target 0.078), lid upper margin +0.36r -> +0.30r;
  diffuse bulge reduced, lid wrap still positive.
- Validator 0 warn at anchor W 0.1504. IoU train 0.8011 /
  holdout 0.8127. Plaster four views + diffuse personally
  viewed: full strand coverage, thin arched brows, eyes
  seated deeper.
- Residuals: crown silhouette still somewhat beanie-like,
  face still longish vs 76 thirds, ponytail slab, nape/jaw
  skin flap spikes, side panel disc in side plaster; not at
  95 gate, not complete.

## 2026-12-29 night 19: crown pressed flat, side part lying flat
- Measured first: hair top 5.1mm over skin (fitted zmax
  0.1536 vs 0.1484), hair sides 9.4mm off skin at z 0.08
  (xmax 0.0837 vs skin 0.0743) -- tall pompadour/beanie.
- Hair assembly only (white model untouched): side taper
  -11% -> -13.5% above ear level, crown x taper -5% ->
  -5.5%, y taper -1.5% -> -2%, top compression above
  z 0.115 x0.97, lump outward bias 1.008 -> 1.006 with
  amplitude roughly halved, strand lift 0.4-3.8mm ->
  0.1-1.2mm (crown near zero), bundle radius 0.7-1.6mm ->
  0.6-1.3mm, side panels x 0.0895 -> 0.0880. First attempt
  (crown x -7%, top x0.94, lump 1.002) poked scalp patches
  through the crown in diffuse; backed off to the values
  above, re-rendered clean. Final: hair top 2.8mm over
  skin, sides 6.7mm off skin at z 0.08, ear lower third
  still exposed front/side.
- Side part restored, lying flat: front/top strands drift
  diagonally toward +x (sweep up to 0.42 rad scaled by
  frontness/height, part on -x), roots stay behind the
  hairline so no fringe drape; back/side strands run
  straight to the gather, ponytail visible side/back.
- Validator 0 warn at anchor W 0.1504. IoU train 0.8011 /
  holdout 0.8127 (skin params unchanged, assembly only).
  Plaster four views + diffuse personally viewed: crown
  flatter/narrower, diagonal side-part flow, no fringe,
  no scalp patches in diffuse.
- Residuals: crown silhouette still somewhat beanie-like,
  small plaster spots at side crown, side panel disc in
  side plaster, face still longish vs 76 thirds, ponytail
  slab, nape/jaw skin flap spikes; not at 95 gate, not
  complete.

## 2026-12-29 night 20: robust lip estimator, crown press, shorter chin
- Measured first vs 76 thirds (chin 0.698W below pupil, crown
  0.660W above): chin 0.790W below pupil, skin top 0.833W
  above, hair top 0.851W -- skull itself long, not just cap
  (hair top only 2.8mm over skin).
- validate_morph.py lip estimator made robust: seam = profile
  recess flanked by lip peaks, wide window tz-0.24..tz-0.08
  scored by prominence minus distance from the 76 anchor
  tz-0.149 (old narrow window rejected a moved seam at its
  edge and faked lip failures); hole samples behind the face
  plane masked before smoothing (open mouth faked a 1.19W
  recess); lip peak windows widened with prominence floor.
  Character still 0 warn at anchor W 0.1504; iter20 control
  still chin_neck_fusion_warn=1.
- White-model params only (no sculpt/CSG), bisected, frozen
  out of DIFF: forehead-scale-vert -0.15 -> -0.35 (skin top
  0.833 -> 0.803W above pupil), chin-height -0.35 -> -0.45
  (chin 0.790 -> 0.785W below pupil; previously blocked by
  the fragile estimator). Reverted, recorded: chin-height
  -0.55 truly opens the upper lip at midline (hole in
  profile), forehead-scale-vert -0.55 and head-scale-vert
  0.05 flip lip_lower_height to 0.108, head-scale-vert 0.0
  breaks lip + chin detection, chin-jaw-drop -0.80 no-op.
- Hair assembly follows the pressed crown: CAP_R z
  0.104 -> 0.100, hair top 0.852 -> 0.824W above pupil
  (~3mm over skin), no scalp poke in plaster/diffuse.
- Validator 0 warn at anchor W 0.1504. IoU train 0.7969 /
  holdout 0.8039 (shorter skull trades silhouette IoU for
  76 thirds). Plaster four views + diffuse personally
  viewed: crown lower, forehead shorter, no fringe.
- Residuals: crown silhouette still somewhat beanie-like,
  face still longish vs 76 thirds (chin 0.785 vs 0.698W),
  ponytail slab, nape/jaw skin flap spikes, side panel disc
  in side plaster; not at 95 gate, not complete.

## 2026-12-29 night 21: rounded top corners, chin-height -0.475
- Measured first: cap half-width sat 5-10mm off the skin at
  fitted z 0.04-0.14 (square top corners, beanie); chin
  0.785W below pupil (76 thirds 0.698W).
- Hair assembly only for the corners: progressive
  superellipse-style taper in cap_point (x pulled in
  0.035 * clip((z-0.02)/0.10)^1.2 * |dx|, ear level
  untouched) + side crown dropped 1mm, lump bias
  1.006 -> 1.011 to cover specks. First attempts recorded:
  taper 0.090/drop 4mm and 0.055/drop 1.5mm poked scalp
  patches through both top corners in diffuse; sweep
  0.42 -> 0.55 swept strands off the side crown leaving
  bare cap patches, reverted. Part zone (-x crown) strands
  forced darkest shade so the parting reads; side panels
  x 0.0880 -> 0.0862 (to the temple), bottom raised
  zbot 0.024 -> 0.028, ear lower part exposed front/side.
- White-model lower third, bisected one by one, frozen out
  of DIFF: chin-height -0.45 -> -0.475 adopted (chin
  0.785 -> 0.783W, validator 0 warn). Reverted, recorded:
  chin-height -0.50 lip peaks not found; head-scale-vert
  0.075/0.05 lip peaks not found; forehead-scale-vert
  -0.45 six warns (lid wrap, nose protrusion, nasolabial,
  philtrum, lip_lower); head-oval 0.30 lip_lower 0.108;
  head-round 0.0 lip peaks not found; head-scale-horiz
  -0.25 philtrum warn; chin-jaw-drop -0.70, chin-bones
  -0.90, chin-prognathism -0.3, neck-scale-horiz -0.45
  all no chin movement.
- Validator 0 warn at anchor W 0.1504; iter20 control
  still chin_neck_fusion_warn=1 (10 warns). IoU train
  0.7969 / holdout 0.8037. Plaster four views + diffuse
  personally viewed: top corners rounder, no fringe,
  ear lower part exposed, ponytail side/back.
- Residuals: crown silhouette still somewhat beanie-like,
  tiny scalp specks at top corners in diffuse, face still
  longish vs 76 thirds (chin 0.783 vs 0.698W), ponytail
  slab, nape/jaw skin flap spikes, side panel disc in
  side plaster; not at 95 gate, not complete.

## 2026-12-29 night 22: diffuse landmarks, gaze, brow, hair base
- Landmark audit first (1024px diffuse vs mesh UV): eye
  centre u err 9px / vimg err 3px, nostril u err 2px, lip
  seam vimg err 4px, chin vimg err ~2px -- aligned.  Brow
  was the outlier: diffuse brow centre vimg 0.370 vs mesh
  brow tube z 0.045 mapping to vimg 0.344 (26px, double
  brow: thin tube floating over thick diffuse brow).
- UV v knots compressed between eye and brow (z 0.045 ->
  v 0.630, restoring slope by z 0.085): diffuse brow now
  lands on the brow tube (centre vimg 0.370, tube top
  0.350 = diffuse brow top 0.349).  Brow tube ~25% thinner
  and lighter (0.16/0.11/0.08; diffuse carries the pigment),
  arch/length stay 76 (length 0.319W, interbrow 0.133W).
- Gaze: iris 0.52r -> 0.46r (13.5 -> 12.0mm diameter),
  upper lid +0.30r covers ~17% of iris; corneal catchlight
  gaussian added (eye texture has none); sclera veins
  lifted toward white; lid colour lightened
  0.70/0.48/0.38 -> 0.80/0.58/0.47 (heavy dark lid band).
  Lip colour/shape from diffuse + existing volume params
  (lip_upper 0.048W / lip_lower 0.072W vs 76 0.052/0.067).
- Hair: strands hairline ring only (900, travel 0.30-0.50;
  was 1200 with 55% crown roots stacking beanie volume),
  cap base darkened (0.085/0.066/0.052, renderer base
  x0.92, stripe contrast 0.10 -> 0.16, highlight band
  0.30 -> 0.18), strand shades ~20% darker.  Ring-only
  exposed scalp specks at top corners; cap lift +0.008
  (~0.8mm) shrank them, small specks remain.
- Validator 0 warn at anchor W 0.1504.  IoU train 0.7969 /
  holdout 0.8037 (skin params untouched).  Plaster four
  views + diffuse personally viewed: single aligned brow,
  catchlight in both eyes, darker hair mass.
- Residuals: crown silhouette still somewhat beanie-like,
  small scalp specks at top corners, face still longish vs
  76 thirds (chin 0.783 vs 0.698W), ponytail slab,
  nape/jaw skin flap spikes, side panel disc in side
  plaster; not at 95 gate, not complete.

## 2026-12-29 night 23: natural hairline arc, deep brown hair
- Measured first: front hairline z centre 0.086 / recession
  0.088 / temple 0.025 -- centre and sides within 2mm across
  the forehead, projecting as a straight black fringe.
- Hairline arc (assembly only): centre raised (0.098),
  shallow dip either side (0.092 at x 0.23), recession arcs
  back (0.093 at x 0.46), temples/sideburns descend
  (0.067 at x 0.65, 0.025 at x 0.84); small per-azimuth wave
  breaks the cut edge (first wave 2.2mm read scalloped in
  render, backed off to 0.8mm). Strand roots wispy: tips
  irregularly just past the edge (clip max +0.016 rad, mean
  -0.006), 1100 ring bundles, all swept back (side-part
  drift 0.42 -> 0.10), forehead exposed.
- Colour: near-black helmet -> deep brown. Cap/panel base
  0.085/0.066/0.052 -> 0.155/0.110/0.076, strand shades up
  to 0.165..0.228, ponytail core 0.175/0.126/0.088.
  Renderer: base no longer darkened x0.92, flow stripes
  coarser (185 rad^-1) and stronger (0.76+-0.24), warm
  highlight band 0.18 -> 0.30; strand direction readable.
- Top-corner scalp specks: cap lift +0.012 only at top
  corners (|dx|~0.68, upper), no crown volume added;
  specks gone in diffuse.
- Validator 0 warn at anchor W 0.1504. IoU train 0.7969 /
  holdout 0.8037 (skin params untouched). Plaster four
  views + diffuse personally viewed: arced hairline, brown
  strand texture, no scalp specks, ponytail side/back.
- Residuals: crown silhouette still somewhat beanie-like,
  hairline edge still fairly straight across the forehead,
  face still longish vs 76 thirds (chin 0.783 vs 0.698W),
  ponytail slab, nape/jaw skin flap spikes, side panel disc
  in side plaster; not at 95 gate, not complete.
