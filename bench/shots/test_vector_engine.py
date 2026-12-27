"""Engine tests: display list, patterns, clip/blend, SVG import, IK/physics."""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from vector_engine import (Recorder, replay_pil, replay_svg, pattern_fill, animated_svg,
                           gradient_fill, import_svg, ik2, particles_step,
                           physics_step, SUPPORT_MATRIX, support_matrix_md)
from PIL import Image

rec = Recorder()
rec.mark("shapes")
rec.rect(100, 100, 800, 600, fill="#ff0000", r=80)
rec.ellipse(1100, 100, 600, 600, fill="#00aa00")
rec.path([("M", 100, 900), ("C", 500, 700, 900, 1100, 1300, 900),
          ("L", 1300, 1300), ("L", 100, 1300), ("Z",)], fill="#2244cc")
rec.text(900, 1600, "南向四居", size=300, bold=True)
pattern_fill(rec, "wood", 1900, 100, 1200, 800, "#dcc7ab", "#e9d9c4")
pattern_fill(rec, "checker", 1900, 1000, 800, 800, "#333333", "#ffffff", tile=200)
img = replay_pil(rec.ops, 3400, 2000, 0.2)
assert img.size == (680, 400)
assert img.getpixel((90, 70))[0] > 200, img.getpixel((90, 70))  # red rect
svg = replay_svg(rec.ops, 3400, 2000)
assert any("南向四居" in p for p in svg.parts)

# alpha / clip / blend / gradient
half = replay_pil(rec.ops[:1], 3400, 2000, 0.2, alpha_fn=lambda o: 0.5)
assert 200 < half.getpixel((90, 70))[0] < 255
clipped = replay_pil(rec.ops, 3400, 2000, 0.2,
                     clip=[(0, 0), (1000, 0), (1000, 2000), (0, 2000)])
blend = replay_pil(rec.ops[:1], 3400, 2000, 0.2, blend="multiply")
g = gradient_fill(Image.new("RGB", (100, 100), (255, 255, 255)),
                  (0, 0, 100, 100), "#000000", "#ffffff")
assert g.getpixel((50, 5))[0] < g.getpixel((50, 95))[0]

# SVG import subset
ops = import_svg('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 100 100">'
                 '<rect x="1" y="2" width="30" height="40" fill="#ff0000"/>'
                 '<circle cx="50" cy="50" r="10" fill="#00ff00"/>'
                 '<path d="M0 0 L50 50 C60 60 70 70 80 80 Z" stroke="#0000ff"/>'
                 '<text x="10" y="90" font-size="12">卧室</text></svg>')
assert len(ops) == 4, ops

# IK / particles / physics
elbow, end = ik2(0, 0, 120, 0, 100, 100)
assert abs((elbow[0] ** 2 + elbow[1] ** 2) ** 0.5 - 100) < 1e-6
parts = particles_step([{"x": 0, "y": 0, "vx": 10, "vy": 0, "r": 5}],
                       0.1, floor=50)
assert parts[0]["y"] > 0
bodies = physics_step([{"x": 0, "y": 90, "w": 10, "h": 10, "vx": 0, "vy": 100}],
                      0.1, floor=100)
assert bodies[0]["y"] == 90 and bodies[0]["vy"] < 0

assert all(v[0].startswith("PASS") or v[0] == "UNKNOWN"
           for v in SUPPORT_MATRIX.values())
md = support_matrix_md()
assert "text CJK" in md and "UNKNOWN" in md
for mode in ("growth", "hand"):
    svg = animated_svg(rec.ops, 3400, 2000, mode=mode)
    assert "@keyframes" in svg and "transform-box:fill-box" in svg
    if mode == "hand":
        assert "stroke-dasharray" in svg
print("test_vector_engine PASS", len(SUPPORT_MATRIX), "features")
