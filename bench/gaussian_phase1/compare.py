#!/usr/bin/env python3
"""Mesh vs gaussian preview: silhouette IoU (alpha>127) and
foreground-union RGB PSNR, study section 1.2 calibre."""
import math, sys
from PIL import Image

def load(p):
    im = Image.open(p).convert("RGBA")
    return im.size, list(im.getdata())

(w, h), mesh = load(sys.argv[1])
_, gauss = load(sys.argv[2])
inter = union = 0
se = 0.0
for a, b in zip(mesh, gauss):
    fa, fb = a[3] > 127, b[3] > 127
    inter += fa and fb
    union += fa or fb
    if fa or fb:
        se += sum((a[k] - b[k]) ** 2 for k in range(3)) / 3.0
iou = inter / union if union else 1.0
mse = se / union if union else 0.0
psnr = 99.0 if mse == 0 else 10 * math.log10(255.0 ** 2 / mse)
print(f"IoU={iou:.5f} PSNR={psnr:.2f}dB fg_union={union} size={w}x{h}")
