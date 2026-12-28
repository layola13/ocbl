# MPFB face targets — AI parameter interface (thread 3/8)

Module: `src/mpfb_face.ml` · Test: `bench/mpfb_face_test.ml`
Data: MakeHuman `.target` files are CC0 1.0 (provenance kept);
MPFB2 code is GPL-3.0 and not copied — classification/naming
here is an original re-implementation.

## Categories (204 targets → 108 AI parameters)

| category | targets | examples |
|---|---|---|
| nose | 42 | `nose.width` (=scale-horiz), `nose.width1/2/3`, `nose.hump`, `nose.nostrils_width`, `nose.point`, `nose.move_down` |
| mouth | 44 | `mouth.width`, `mouth.lowerlip_volume`, `mouth.upperlip_height`, `mouth.angles`, `mouth.cupidsbow`, `mouth.philtrum_volume` |
| chin | 15 | `chin.prominent`, `chin.width`, `chin.height`, `chin.jaw_drop`, `chin.triangle` (unipolar) |
| eyes | 68 | `eyes.scale`, `eyes.bag`, `eyes.corner1`, `eyes.height1/2/3`, `eyes.move_in`, plus `_left`/`_right` |
| forehead | 8 | `forehead.temple`, `forehead.height`, `forehead.move_forward` |
| head | 27 | `head.width`, `head.height`, `head.depth`, `head.age`, `head.oval`/`round`/`square` (unipolar) |

Verified against the imported data
(`assets/mpfb/targets/`, flat layout):
`nose=42 mouth=44 chin=15 eyes=68 forehead=8 head=27
targets=204 params=108 skipped=92` (skipped = cheek/ear/
brow/neck/macro targets, other threads' categories).
Upstream subdir layout (`targets/nose/*.target`) is also
accepted by `scan`; a missing category dir is a loud error.

## Naming rules

- `-incr`/`-decr`, `-up`/`-down`, `-out`/`-in`,
  `-forward`/`-backward`, `-convex`/`-concave` pairs fold
  into one **bipolar** parameter in `[-1, 1]`:
  positive applies the first target, negative the second
  at `|value|`, `0` = base mesh.
- Unpaired targets (`chin.triangle`, `head.oval`) are
  **unipolar** in `[0, 1]`.
- `l-`/`r-` pairs fold into one symmetric parameter
  (`eyes.scale` drives both eyes) plus `eyes.scale_left`
  / `eyes.scale_right` for asymmetry.
- Token dictionary: `scale-horiz→width`, `scale-vert→height`,
  `trans→move`, `dist→distance`, `rot→rotate`.
- Digit-free alias when unique (`nose.width1` also answers
  to its alias only if `nose.width` is not already a real
  parameter — here `nose.width` is scale-horiz, so no alias).

## AI call surface

```ocaml
let cat = match Mpfb_face.scan "assets/mpfb/targets" with
  | Ok c -> c | Error e -> failwith e in
(* discovery: full parameter list as JSON *)
let json = Mpfb_face.catalog_json cat in
(* assignments -> raw target weights for Morph *)
match Mpfb_face.resolve cat
        [ ("nose.width", 0.5); ("eyes.scale", -0.2);
          ("chin.prominent", 0.3);
          ("mouth.lowerlip_volume", 0.4) ] with
| Ok (weights, warnings) ->
    (* weights : (string * float) list, registry names
       e.g. ("nose-scale-horiz-incr", 0.5),
       ("l-eye-scale-decr", 0.2), ("r-eye-scale-decr", 0.2);
       feed to Morph.registry_find + Morph.compile/apply,
       or join as "name=w,..." for Morph.eval_spec *)
    ignore (weights, warnings)
| Error e -> (* unknown name: loud, with suggestions *) failwith e
```

Out-of-range values clamp with a warning, never silently.
Unknown parameter names return `Error` listing suggestions
(`unknown parameter nose.wdith (did you mean: nose.width1, …)`).

## Test

```
export PATH=$HOME/workspace/local-tools/ocaml414/bin:$PATH
ocamlopt -I src -o /tmp/mpfb_face_test unix.cmxa \
  src/mpfb_face.ml bench/mpfb_face_test.ml
/tmp/mpfb_face_test   # 21 checks, ALL PASS (incl. real data)
```

Integration note for the parent: add `mpfb_face.ml` to the
module lists in `build.sh` (after `morph.ml` if present) —
left untouched here because build.sh is being edited by
parallel threads.
