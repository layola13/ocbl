# MPFB morph head (CC0 data, original code)

Provenance: base mesh + targets from
github.com/makehumancommunity/mpfb2, CC0 assets
(assets/mpfb/LICENSE.ASSETS.md). MPFB code is GPL and
was not copied; evaluator src/morph.ml + morph_kernel.c
is original (base + sum weight*offset, CSR plan, C kernel).

Assets: assets/mpfb/base_head.obj (head+neck subset,
5030 verts, metres, x right / y back / z up),
assets/mpfb/targets/*.target (300 face targets:
nose/mouth/chin/eyes/forehead/head/expression/
macrodetails/cheek/eyebrows/ears/neck, head-remapped
offsets). Macro neutral corner (female young average)
is empty: base already is that shape; race targets
asian/caucasian/african-female-young stack on top.

Pipe: load("assets/mpfb/base_head.obj") |
morph(dir="assets/mpfb/targets",
      weights="asian-female-young=0.5,nose-width-incr=0.3",
      scale=1.0, at=(0,0.04,-0.715))

face() parameter mapping: detail weights are the morph
parameters (opposed pairs incr/decr, sided l-/r-);
measured-76 fitting = choose weights minimising
proportion error + silhouette IoU. GNM deferred.
