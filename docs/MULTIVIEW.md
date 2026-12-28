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
