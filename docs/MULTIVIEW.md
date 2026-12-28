# Multi-view geometry checks

## Mask vs depth silhouette

```sh
./bob compare mask.png depth.png --grid 3x3 --roi 12,54,488,296 \
  --mask-threshold 128 --depth-threshold 30
```

Use equal-sized, non-interlaced 8-bit grayscale or RGB PNGs.
For WebP sheets, decode without changing the size or contrast,
e.g. `magick mask.webp -depth 8 PNG24:mask.png` and the same for depth.
Both thresholds are strict `>` on green (gray for a grayscale PNG).
Alpha is ignored. Defaults are 128 and 30, one tile, full image.
Grid is columns x rows. ROI is zero-based x,y,width,height **within
each tile**. The example selects columns 12..499 and rows 54..349
of every 512² tile in a 1536² sheet. No registration, crop fitting,
hole filling or foreground cleaning is applied.

Stdout is JSON. Tiles are numbered from 1 in reading order.
`mean_iou` is the arithmetic mean of the per-tile intersection/union
fractions, not a pixel-weighted score. Area ratio is candidate/reference.
Chamfer is the average of the two directed mean nearest-boundary
distances, Hausdorff the greater of the directed maxima. Both use
Euclidean distances in pixels between foreground pixels with an
outside or background 4-neighbour. An empty union is an error.
One missing silhouette gives IoU 0 and null distances. Overlap
measures registration only, not metric depth accuracy.

## Fit an existing mesh

```pipe
part = sphere(0.82,segs=32,rings=20)
  | multiview("views.json",steps=12,strength=0.65,report="fit.json")
```

Run with `./bob eval --scene --out fit.obj model.pipe`. Omit `steps`
or set it to zero for a read-only measurement (same mesh and clay
state). A positive value allows up to 100 iterations. Strength
is in (0,1]. The CLI logs training IoU and loss. The optional JSON
report contains individual before/after measurements, sample counts,
holdout flags, accepted step count and training loss history.
`raster_passes` counts actual single-camera projections, including
alignment and rejected trials. Accepted steps reuse the training
scores and residuals. Holdouts are measured at the start and, if the
mesh changes, once at the end. They never supply residuals.

Example `views.json` for three 96x96 disk masks. The last camera is
excluded from updates and step acceptance. Image paths resolve
relative to the manifest. Manifest and report paths use the working
directory. Use a distinct report filename for each part.

```json
{
  "views": [
    {"name":"front","mask":"disk.png","pos":[0,-4,0],"look":[0,0,0],"ortho_h":3},
    {"name":"side","mask":"disk.png","pos":[4,0,0],"look":[0,0,0],"ortho_h":3},
    {"name":"diagonal","mask":"disk.png","pos":[3,-3,1],"look":[0,0,0],
     "ortho_h":3,"holdout":true}
  ]
}
```

For tiled input add e.g. `"tile":[3,3,2],"roi":[12,54,488,296]`
to a view to select the second tile of a 3x3 sheet and measure
the ROI. The camera still projects onto the **whole tile**.
Use a separate view for each camera. An ROI cuts a contour at
its edge, so leave a margin around the geometry being fitted.

### View fields

| Field | Meaning |
| --- | --- |
| `pos`, `look` | Camera position and target in model coordinates. Same Z-up convention as Gaussian previews. Keep the whole part in front of the camera. |
| `fov` or `ortho_h` | Exactly one of vertical perspective FOV in degrees or orthographic frame height in model units. Centred principal point, square pixels. |
| `mask`, `threshold` | Required PNG8 mask and optional green threshold (default 128). Include the part being fitted only. |
| `depth`, `depth_scale` | Optional grayscale PNG16 with positive camera-forward Z. Raw 0 is invalid. Multiply samples by the required scale to get model units (0.001 for mm samples on a metre model). |
| `normal` | Optional camera-space RGB8 in right, up, toward camera axes, decoded as 2×RGB/255−1 then normalized. Near-zero vectors skipped. Tangent-space maps need conversion first. |
| `landmarks` | Optional list of `[vertex_index,u,v]` observations. Zero-based vertex in this mesh. Coordinates in the full tile, top left origin, pixel centres at half-integers. Include only visible landmarks. |
| `align_px` | Optional integer 0–32 (default 0). Search that many pixels in each direction for a framing offset on an orthographic training camera. |
| `holdout` | Boolean, default false. At least one training view is required. |

Mask, depth and normals must have the same pixel dimensions and
layout. Use non-interlaced PNGs without a palette. The manifest
supports up to 128 frames and 64 MP of distinct source images.
Use true linear Z for fitting. A contrast-adjusted 8-bit depth
preview is suitable for `bob compare` only. Camera pose and scale
must be provided externally.

### Optional framing correction

For a roughly framed orthographic view set e.g. `"align_px":12`.
Before moving the mesh, the solver scans integer screen translations
within ±12 pixels on both axes. It includes pixels just outside the
ROI, chooses the highest mask IoU (smallest shift on ties), and keeps
the change only if the training loss for that view improves. The
camera moves parallel to the image plane. Rotation, scale, the input
manifest and all holdout cameras stay fixed. Use zero on trusted
cameras. Perspective views require zero.

JSON separates original `train_iou_before`, camera-only
`train_iou_registered` and final `train_iou_after`. The loss history
starts after registration. Each `registration` entry records
`shift_px` (right, down positive), IoU, and the resulting
`camera_pos` and `camera_look` (a point one unit forward). Copy
those into `pos` and `look` with alignment disabled to reuse a camera.
With `steps=0` a requested camera search still runs without editing
the mesh. Check `holdout_iou_before` and `holdout_iou_after` for
independent performance, or null if no views were reserved.

### How updates work

The CPU rasterizer records the visible triangle index and camera Z.
Both directions of boundary correspondence contribute residuals.
Pixel centres are back-projected and their corrections distributed
to visible triangle vertices using world-space barycentrics.
Depth and landmark observations can add independent corrections.
For landmarks, average the screen corrections in model coordinates
for each marked vertex, then blend them into the eight surrounding
grid nodes. This gives a sparse marker local influence even on dense
meshes. Each node starts with a base weight of 1/8. Points observed
in several views share one vertex ID. Omit hidden or ambiguous points.
The solver takes numeric coordinates, not coloured dots in the
photograph. Keep unmarked colour sources for texturing.

To test a set of markers, fix the mesh, cameras, masks, steps and
holdouts. Remove only the training landmarks in the control run.
Keep the same landmarks on the holdouts for both runs. Pool their
errors as `sqrt(sum(landmark_n * landmark_rmse_px^2) / sum(landmark_n))`,
skipping views without observations. This tests projected positions
in pixels, not physical distances in 3D.

Only displacements are smoothed over adjacent triangles and a 32-cell
spatial grid. Nearby disconnected surfaces can influence each other,
so fit separate parts independently. Per-step displacement is capped
at 2.5% of the initial bounding-box diagonal times strength.

Step acceptance uses the mean over training cameras of
`1 − IoU + (Chamfer + landmark RMSE) / image diagonal + Z RMSE / initial mesh diagonal`.
Missing optional channels are omitted. Depth RMSE and mean face-normal
angle (degrees) use valid overlapping pixels only. Missing measurements
are null. Hausdorff and normal angles are diagnostics. A training
view with no visible geometry or no usable requested depth is an error.
Backtracking rejects increasing loss, face flips and near collapse
against the starting triangle normals. This does not test global
self-intersections. Inspect the held-out cameras as well as the mean.

The fit preserves mesh indices and carries UVs across the edit. Use
before rig binding. A successful edit checks the grid budget immediately and keeps the
inherited cell size or an explicit `cell=`. The first clay edit or SDF
query builds the field. Mesh export alone skips that work. The field assumes a
closed outward-wound mesh. On a Gaussian layer use
`gaussian_lowpoly()` first if there is no mesh, then `multiview(...)`,
then `gaussian_follow()` to rebind splats after editing. The phase-3
`gaussian_optimize("views.txt",...)` still uses its own colour manifest.

### Head landmarks

The [head landmark guide](HEAD_MARKERS.md) and
[front view schematic](OCBl-Head-Markers-Front.png) use the subject's left and right.
Keep each ID on the same physical point across views. Omit obscured points.

The [annotation template](OCBl-Head-Markers-v1.template.json) defines
20 base IDs and 26 optional IDs. Bind the IDs to your own mesh and
write visible observations to `views[].landmarks` in your view manifest.
The template alone has no camera data or mesh bindings.

### Focused checks

```sh
./build.sh
bash bench/multiview/kernel.sh
python3 bench/multiview/probe.py
```

The probes construct synthetic inputs in a temporary directory. They
check projection, visibility, exact distances, ROI/threshold semantics,
measurement identity, training/holdout isolation, depth-only fitting
and a Gaussian follow round trip.
