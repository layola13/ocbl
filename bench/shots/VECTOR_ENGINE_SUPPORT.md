# Plugin 2D vector engine — support matrix

Pipeline: our scene/symbol/timeline code -> recorded display
list -> SVG (our SvgCanvas) + PNG (PIL raster, same geometry)
-> GIF/MP4 (ffmpeg). Text CJK: PIL Noto Sans CJK / SVG text.
OCaml mirror: ../../src/vector2d.ml (shapes/tween/SVG/RGB,
stroke-font ASCII text).

| feature | status | where |
|---|---|---|
| rect/rounded-rect | PASS | dual canvas rect r= |
| circle/ellipse | PASS | dual canvas ellipse |
| line/polyline/polygon | PASS | dual canvas line/poly |
| arc (door swing) | PASS | dual canvas arc |
| bezier path | PASS | vector2d BezierPath + engine path op (flattened) |
| fill solid | PASS | dual canvas |
| stroke width | PASS | dual canvas sw |
| stroke dash/cap/join | PASS | engine replay dash segments, round caps via joint discs; SVG native |
| linear/radial gradient | PASS | vector2d Gradient (SVG defs); engine PIL gradient fill |
| pattern wood/tile/wet/grid/checker/dots/stripes | PASS | furniture_assets floors + engine pattern_fill |
| text CJK | PASS | PIL Noto Sans CJK raster; SVG text element |
| text rotated | PASS | text_rot dual canvas |
| image embed | PASS | engine image op (PIL paste / SVG data URI) |
| clip | PASS | engine clip polygon mask (PIL) / clipPath (SVG) |
| mask | PASS | engine alpha mask composite (PIL); SVG mask |
| blend multiply/screen/overlay/darken/lighten | PASS | engine PIL ImageChops; SVG mix-blend-mode |
| opacity | PASS | engine per-op/group alpha |
| transform translate/scale/rotate | PASS | engine affine per op/group; vector2d Transform |
| layers/groups/sections | PASS | Recorder marks + vector2d Layer |
| symbols/movieclips nested | PASS | vector2d Symbol/Instance; furniture parametric symbols |
| timeline/keyframes/tween motion+shape | PASS | vector2d Track/Keyframe, easing incl bounce/back |
| frame labels/loop/onion-skin | PASS | vector2d Symbol |
| bone/IK | PASS-lite | engine ik2 two-bone solver; no skinning |
| particles | PASS-lite | engine particles_step gravity/drag/bounce |
| physics-lite | PASS-lite | engine physics_step AABB gravity bounce |
| export SVG | PASS | SvgCanvas + animated SVG (vector2d) |
| export PNG | PASS | PIL raster of display list |
| export GIF/MP4 | PASS | ffmpeg from engine frames |
| import SVG | PASS-subset | engine import_svg rect/circle/ellipse/line/poly/path M L C Q Z H V + transform |
| GUI editor | UNKNOWN | not built; code-driven scenes |
| ActionScript/scripting in symbols | UNKNOWN | not built |
| native OCaml CJK text | UNKNOWN | src/vector2d.ml stroke font ASCII only; CJK via dual canvas |
