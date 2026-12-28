# MPFB macrodetails + expression (thread 4/8)

`src/mpfb_macro.ml` — clean-room reimplementation of the
MakeHuman/MPFB macro model from its public specification.
Target data is CC0 (MakeHuman system assets); MPFB code is GPL
and is not copied. Evaluation goes through `Morph`
(`src/morph.ml`, thread morph engine).

## AI interface

```ocaml
let reg = Morph.load_dir "assets/mpfb/targets"
let (verts, macro_missing, expr_missing) =
  Mpfb_macro.eval_spec reg ~base
    ~macro:"gender=1,age=25y,weight=0.8,muscle=0.6"
    ~expr:"smile" ~intensity:0.8 ()
```

Macro parameters, all `[0,1]`:

| param | meaning |
|---|---|
| `gender` | 0 female, 1 male |
| `age` | 0 baby (1y), 0.1875 child (11y), 0.5 young (25y), 1 old (90y); spec accepts `age=25y` |
| `muscle` / `weight` | 0 min, 0.5 average, 1 max |
| `height` / `proportions` | 0 min/uncommon, 0.5 neutral (no target), 1 max/ideal |
| `cupsize` / `firmness` | breast, female-weighted |
| `african` / `asian` / `caucasian` | race mix, normalized to sum 1 |

Weights over sculpted combination targets are products of tent
functions per axis (1 at the sculpt point, linear to 0 at
neighbours) — the MakeHuman macro algorithm. Families:
`macrodetails/<race>-<gender>-<age>`,
`macrodetails/universal-<gender>-<age>-<muscle>muscle-<weight>weight`,
`breast/female-...`, `height/...`, `proportions/...`.
`universal-*-averagemuscle-averageweight` is the base mesh
itself (identity, no file).

Missing targets are **reported**, never silently dropped:
`resolve`/`eval_spec` return the missing `(family, name, weight)`
list. `~renormalize:true` rescales each family's applied weights
to the family's intended total (for partial asset subsets).

## Current asset coverage

`assets/mpfb/targets` (head subset) carries only the
`universal-{female,male}-young-*` cross terms (6 files), so
today gender/muscle/weight at young age evaluate for real;
age/race/breast/height/proportions combinations are generated
correctly and reported missing until the full CC0 macrodetails
set is vendored. Dropping the full set into the same directory
tree (`macrodetails/`, `breast/`, `height/`, `proportions/`)
needs no code change.

## Expressions

Presets composed from shipped detail targets: `neutral`,
`smile`, `grin`, `sad`, `angry`, `surprised`, `frown`, scaled by
`intensity`. True MPFB expression units
(`expression/units/<race>/...`, faceunits01 pack) are not in the
head subset; `expression_units reg` discovers them dynamically
when present.

## Tests

`tests/mpfb_macro_test.ml` — age mapping, tent sums, family
weight sums, extremes, race normalization, spec parsing (loud
errors), registry resolution + expression + end-to-end eval
against shipped assets. All passing 2026-12-28.
