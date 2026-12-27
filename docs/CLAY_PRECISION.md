# Clay displacement and textured export

For the current head layout, start from examples/clay_mask.pipe. The
head and two ears are separate solids. A successful watertight check on
each does not make them a single printable shell.

- Use linear 16-bit grayscale PNG for displacement. The sampler also
  accepts the red channel of an RGB PNG. Set neutral=0.5 explicitly for
  maps centred on mid-grey. The compatibility default is 0.52. The
  included example file named Head_Height_16bit.png is actually an
  8-bit RGB preview. Renaming or upscaling it cannot restore precision.
- Choose cell for the geometry you want. Closely spaced cells are
  expensive. The 2,000,000-sample .pipe limit remains in effect. New
  padding includes the maximum outward displacement. If the resulting
  grid is too large, increase cell or lower the displacement amplitude.
- The field is resampled directly while the matching clay grid is in
  cache. Changing cell still resamples the surface, even at zero amp.
  Imported meshes and transformed parts without a matching grid still
  use triangle voxelization. Surface-net extraction resolves ambiguous
  face signs on a copy. Check narrow cuts and sub-cell detail by eye.
- Apply texture last when possible. Editing an already textured mesh
  transfers UVs from nearby triangles. Newly exposed interiors and
  tightly spaced sheets may still need a fresh projection.
- The texture() head projection uses hard-coded landmarks for this
  particular layout. The camera does not define the UVs. Use matching
  center, projection and scale on heightmap and texture.

## Portable skin GLB

    BOB_GLB_EMBED=1 ./bob eval --scene --out head.glb examples/clay_mask.pipe

This option is for UV skin materials made by texture(), with local PNGs.
Standard glTF references carry base colour, normal and roughness. Use a
grayscale roughness texture (green is sampled in glTF); skin metallic
factor is zero. The optional SSS weight is embedded as a texture index
in material.extras.bob_sss_texture. Generic viewers do not interpret it.
Procedural shading, displacement history and bump-only maps are not
baked. No change to the default GLB path extras or to OBJ output.

## Targeted checks

From a checkout with an up-to-date bob:

    python3 bench/clay_regression.py
    ocamlopt -I src -o clay_knife_depth src/sculpt.ml bench/clay_knife_depth.ml
    ./clay_knife_depth

The CLI probe constructs 16-bit fixtures, checks brush symmetry, tests
the last-pixel mip regression, verifies retained UVs and exact embedded
PNG bytes, and counts edge incidence on the head/ear example. It does
not require third-party Python packages. Run it without Python -O.
