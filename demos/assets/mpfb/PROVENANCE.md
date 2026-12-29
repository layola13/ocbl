# MPFB asset provenance (CC0 data only)

All MakeHuman/MPFB2 data shipped or packed in this repo is
CC0 1.0 Universal (see LICENSE.ASSETS.md); MPFB program
code is GPL and none of it is copied. Files were fetched
individually from makehumancommunity/mpfb2, never by
cloning the whole repo.

- Base mesh hm08 head cut, true UV layout (vt), and helper
  upper-teeth / lower-teeth / tongue geometry:
  `src/mpfb/data/3dobjs/base.obj`, explicitly released
  CC0 in September 2020. Copyright holders at release:
  Data Collection AB, Joel Palmius, Jonas Hauquier.
  Packed in `src/mpfb_data.ml` (skin) and
  `src/mpfb_aux_data.ml` (UVs + helpers).
- Standard-rig skin weights:
  `src/mpfb/data/rigs/standard/weights.default.json`,
  license field "CC0". Packed in `src/mpfb_aux_data.ml`.
- Morph/macro/expression targets under `targets/`:
  upstream CC0 target files converted to head-subset
  indices; each converted file carries its source path.
