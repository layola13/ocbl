# Procedural interior materials (all procedural, no texture images)

Every material is one procedural field `s(x,y,z)` in [0,1] computed
in both renderers (OCaml path tracer `src/render.ml` `pattern`,
C fast kernel `src/fast_kernel.c` `proc_s`, mirrored formulas).
The same field drives three channels, never colour alone:

- diffuse: `base` mixed toward `color2` by `s`
- roughness: `rough + (s-0.5)*amp` (amp per kind: tile/slab 0.55,
  fluted 0.35, brushed 0.30, leather/glaze/rattan/blinds 0.28,
  most new kinds 0.22, fabric/carpet/linen/boucle 0.18,
  paint 0.12, mirror/screen 0.04)
- normal/bump: finite-difference gradient of `s` perturbs the
  shading normal (`bump=` strength, distance fade in fast kernel)

Use by preset name `mat("herringbone")` or explicitly
`mat(color=..., color2=..., shader="fabric", scale=90, bump=0.55)`.
`scale=` is world-space 1/m; negative preset scales are fitted to
the part in the path tracer. Explicit `color=`/`color2=` override
preset colours; specific presets own their colours against the
colour-word hue rule (green_marble stays deep green).

## Kinds (shader=) and presets

| kind | field | presets |
|---|---|---|
| wood | rings + fibre + pores | wood, oak_wood, walnut, pine |
| herringbone | diagonal alternating planks, joints, grain | herringbone |
| plank | straight staggered boards, joints, grain | plank_floor |
| rattan | cane over-under weave + dark holes | rattan |
| marble | warped veins | marble, green_marble |
| travertine | sedimentary bands + elongated pits | travertine |
| microcement | trowel mottling + arcs | microcement, concrete |
| slab | large polished slab, thin joints, soft veins | polished_slab |
| tile | grid + grout + per-tile tone | tile |
| artpaint | stucco mottling + mineral speckle | art_paint |
| paint | orange-peel micro noise | paint, plaster_paint |
| fabric | plain weave warp/weft + fibre | fabric, velvet, cloth |
| linen | coarse slub yarns | linen |
| boucle | looped-yarn cells | boucle_cushion |
| sheer | fine stripes + weave, transmission | sheer_curtain |
| blinds | horizontal slat bands | blinds |
| carpet | pile speckle + clumps | carpet, rug |
| carpet_pattern | diamond motif + pile | carpet_pattern |
| leather | pebbled voronoi cells | leather, black_leather |
| brushed | anisotropic streaks | brushed_steel, brushed_gold, coffee_machine |
| (metal) | metallic + rough preset | chrome, steel, black_metal, gold, brass, copper |
| fluted | vertical ribs, transmission | fluted_glass |
| (glass) | transmission | glass, water |
| mirror | faint mottling, metal, rough 0.03 | mirror |
| glaze | smooth ceramic field | ceramic_glaze, porcelain |
| bluewhite / dragon | cobalt pattern mask mixed toward color2 | bluewhite, dragon |
| leaf | mottling + vein streaks | leaf |
| paper | fibre speckle | paper, dried_flower |
| petal | soft gradient + fine veins | petal_flower |
| fruit | blush mottling + lenticel speckle | fruit, food |
| acrylic | swirl, partial transmission | acrylic |
| screen | pixel grid, emissive | screen |
| tvimage | warm picture blobs + horizon, emissive | tv_screen |
| lacquer | fine orange peel + streaks | lacquer |
| wallpanel | vertical grooves | wall_panel |
| enamel | very fine peel, rough 0.18 | enamel, appliance_white |
| (emissive) | linen field + emission | emissive_shade, led_strip, neon, lamp |

Plus upstream kinds: checker, noise, gradient, brick, voronoi,
wave, stripes, alpine, windows, ripple.

## Evidence

- `bench/gen_material_sheet.ml` (pure OCaml) generates
  `bench/shots/material_balls.pipe`: 43 labelled material balls.
- `examples/procedural_materials.pipe`: rounded fabric sofa +
  walnut/marble/brushed/leather/tile/carpet/paint close-up.
- `examples/ref_scene1..5_*.pipe`: five reference interiors using
  the library with rounded furniture (bevelled cushions/arms,
  chairs with legs, platform bed, arches, stairs, coves).

Honest limits: fields are world-space (no per-part UV/grain
direction in the fast kernel; path tracer has grain axes for
wood/marble), tvimage is a one-channel warm-scene field, not a
real picture; plants are clustered leaf-material spheres, not
individual leaves; glass in the fast kernel is screen-space.
