#!/usr/bin/env python3
"""一笔一划 stroke-by-stroke animated SVG demo.

Hand-defined stroke paths (approximate centre-lines, correct stroke order):
户 (4 strokes), 型 (9 strokes), letters S A / S L A, then floorplan walls
one segment at a time.  Each stroke animates stroke-dashoffset via SMIL,
a pen dot follows via animateMotion.  Loops every TOTAL seconds.
Also renders a poster PNG (final frame) with PIL for visual check.
"""
import math, os
HERE = os.path.dirname(os.path.abspath(__file__))
W, H, TOTAL = 960, 660, 18.0

# strokes: (points, width, colour)  points in absolute canvas coords
def shift(pts, dx, dy, s=1.0):
    return [(dx + x * s, dy + y * s) for x, y in pts]

# --- 户 in a 200x200 box, stroke order: 点 横折钩 撇 横折 ---
HU = [
    [(100, 18), (108, 42)],                                            # 点
    [(28, 62), (172, 62), (160, 118), (148, 112)],                     # 横折钩
    [(92, 62), (78, 108), (52, 158), (34, 182)],                       # 撇
    [(70, 108), (152, 108), (152, 182), (70, 182)],                    # 横折(下框左开)
]
# --- 型 200x200, 笔顺: 横 横 竖 横 撇 点 横 竖 横 ---
XING = [
    [(42, 34), (158, 34)],                                             # 横
    [(52, 72), (148, 72)],                                             # 横
    [(100, 20), (100, 108)],                                           # 竖
    [(30, 108), (170, 108)],                                           # 横
    [(66, 108), (44, 142), (28, 160)],                                 # 撇
    [(134, 112), (152, 140), (168, 156)],                              # 点(捺)
    [(58, 142), (142, 142)],                                           # 横(土上)
    [(100, 122), (100, 186)],                                          # 竖(土)
    [(36, 186), (164, 186)],                                           # 横(土底)
]
# letters in 90x120 boxes
S = [[(70, 22), (48, 8), (24, 16), (18, 38), (30, 58), (62, 72), (72, 92), (58, 112), (30, 116), (12, 102)]]
A = [[(8, 118), (45, 6), (82, 118)], [(24, 78), (66, 78)]]
L = [[(18, 6), (18, 118), (78, 118)]]

strokes = []   # (pts, width, colour, group)
for p in HU:   strokes.append((shift(p, 70, 60), 13, "#1d3557", "户"))
for p in XING: strokes.append((shift(p, 320, 60), 13, "#1d3557", "型"))
# SA SLA top-right
for i, glyph in enumerate([S, A]):
    for p in glyph: strokes.append((shift(p, 590 + i * 105, 70), 11, "#c0392b", "SA"))
for i, glyph in enumerate([S, L, A]):
    for p in glyph: strokes.append((shift(p, 560 + i * 105, 230), 11, "#2471a3", "SLA"))

# --- floorplan walls, one segment at a time (thick strokes) ---
# plan box x 90..870, y 420..610 ; rooms split
walls = [
    [(90, 420), (870, 420)], [(870, 420), (870, 610)],
    [(870, 610), (90, 610)], [(90, 610), (90, 420)],          # outer
    [(360, 420), (360, 610)],                                  # inner v1
    [(620, 420), (620, 610)],                                  # inner v2
    [(360, 515), (620, 515)],                                  # inner h
    [(90, 515), (240, 515)],                                   # inner h2 (door gap)
    [(740, 515), (870, 515)],
]
for p in walls: strokes.append((p, 9, "#222222", "墙"))

def path_d(pts):
    return "M " + " L ".join(f"{x:.1f} {y:.1f}" for x, y in pts)

def plen(pts):
    return sum(math.hypot(b[0]-a[0], b[1]-a[1]) for a, b in zip(pts, pts[1:]))

# timeline: speed px/s, small gap between strokes
SPEED, GAP = 520.0, 0.10
t, sched = 0.4, []
for pts, w, c, g in strokes:
    d = max(0.28, plen(pts) / SPEED)
    sched.append((t, d)); t += d + GAP
assert t < TOTAL, f"timeline {t:.1f}s exceeds TOTAL {TOTAL}"
print(f"{len(strokes)} strokes, drawing ends {t:.1f}s / loop {TOTAL}s")

parts = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">',
         '<rect width="100%" height="100%" fill="#fdfaf2"/>',
         '<text x="70" y="42" font-size="26" font-family="Noto Sans CJK SC,sans-serif" fill="#555">一笔一划 · 户型 / SA SLA / 户型墙</text>']
# 米字格 guides for the two characters
for gx in (70, 320):
    parts.append(f'<g stroke="#e3d5c0" stroke-width="1.5" fill="none">'
                 f'<rect x="{gx}" y="60" width="200" height="200"/>'
                 f'<path d="M{gx} 160 H{gx+200} M{gx+100} 60 V260 '
                 f'M{gx} 60 L{gx+200} 260 M{gx+200} 60 L{gx} 260"/></g>')
parts.append('<text x="90" y="405" font-size="20" font-family="Noto Sans CJK SC,sans-serif" fill="#555">户型墙 · 一段一段画</text>')

for (pts, w, c, g), (st, d) in zip(strokes, sched):
    L_ = plen(pts); d_ = path_d(pts)
    kt = f"0;{st/TOTAL:.4f};{(st+d)/TOTAL:.4f};1"
    parts.append(
        f'<path d="{d_}" fill="none" stroke="{c}" stroke-width="{w}" '
        f'stroke-linecap="round" stroke-linejoin="round" '
        f'stroke-dasharray="{L_:.1f}" stroke-dashoffset="{L_:.1f}">'
        f'<animate attributeName="stroke-dashoffset" dur="{TOTAL}s" repeatCount="indefinite" '
        f'values="{L_:.1f};{L_:.1f};0;0" keyTimes="{kt}"/></path>')
    # pen dot following this stroke
    parts.append(
        f'<circle r="7" fill="#e67e22" stroke="#fff" stroke-width="2" opacity="0">'
        f'<animateMotion dur="{TOTAL}s" repeatCount="indefinite" path="{d_}" '
        f'keyPoints="0;0;1;1" keyTimes="{kt}" calcMode="linear"/>'
        f'<animate attributeName="opacity" dur="{TOTAL}s" repeatCount="indefinite" '
        f'values="0;1;1;0" keyTimes="0;{st/TOTAL:.4f};{(st+d)/TOTAL:.4f};{min(1,(st+d+0.05)/TOTAL):.4f}"/>'
        f'</circle>')
parts.append('</svg>')
svg = "\n".join(parts)
out = os.path.join(HERE, "stroke_by_stroke.svg")
open(out, "w", encoding="utf-8").write(svg)
import xml.etree.ElementTree as ET; ET.fromstring(svg)
print("XML OK", out, len(svg), "bytes")

# poster: final frame via PIL
from PIL import Image, ImageDraw, ImageFont
img = Image.new("RGB", (W, H), "#fdfaf2"); dr = ImageDraw.Draw(img)
try:
    font = ImageFont.truetype("/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc", 26)
    font2 = ImageFont.truetype("/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc", 20)
except Exception:
    font = font2 = ImageFont.load_default()
dr.text((70, 14), "一笔一划 · 户型 / SA SLA / 户型墙", fill="#555", font=font)
for gx in (70, 320):
    dr.rectangle([gx, 60, gx+200, 260], outline="#e3d5c0", width=2)
    dr.line([gx, 160, gx+200, 160], fill="#e3d5c0"); dr.line([gx+100, 60, gx+100, 260], fill="#e3d5c0")
dr.text((90, 382), "户型墙 · 一段一段画", fill="#555", font=font2)
for pts, w, c, g in strokes:
    dr.line(pts, fill=c, width=w, joint="curve")
    for x, y in (pts[0], pts[-1]):
        dr.ellipse([x-w/2, y-w/2, x+w/2, y+w/2], fill=c)
poster = os.path.join(HERE, "stroke_by_stroke_poster.png")
img.save(poster); print("poster", poster)
