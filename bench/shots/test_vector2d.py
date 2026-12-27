#!/usr/bin/env python3
import os, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from vector2d import *

def approx(a, b, eps=1e-6): assert abs(a-b) < eps, (a, b)

# easing + motion tween interpolation values
approx(ease("linear", .5), .5); approx(ease("ease-in", .5), .25)
approx(ease("ease-out", .5), .75); approx(ease("ease-in-out", .5), .5)
tr = Track(Rect(w=10, h=10), [
    Keyframe(0, Transform(0, 0, 1, 1, 0, 1), easing="linear"),
    Keyframe(10, Transform(100, 50, 2, 3, 90, 0))])
tf, _ = tr.sample(5)
approx(tf.x, 50); approx(tf.y, 25); approx(tf.scale_x, 1.5)
approx(tf.scale_y, 2); approx(tf.rotation, 45); approx(tf.opacity, .5)
tr2 = Track(Rect(), [Keyframe(0, Transform(0,0), easing="ease-in"),
                     Keyframe(10, Transform(100,0))])
approx(tr2.sample(5)[0].x, 25)          # eased, not linear 50
approx(tr.sample(-3)[0].x, 0); approx(tr.sample(99)[0].x, 100)  # clamp

# shape tween polygon point interpolation
sq = [(0,0),(10,0),(10,10),(0,10)]; rd = [(5,-5),(15,5),(5,15),(-5,5)]
st = Track(Polygon(points=sq), [Keyframe(0, points=sq),
                                Keyframe(10, points=rd)])
_, pts = st.sample(5)
assert pts == [(2.5,-2.5),(12.5,2.5),(7.5,12.5),(-2.5,7.5)], pts
try:
    Track(Polygon(points=sq), [Keyframe(0, points=sq),
                               Keyframe(10, points=rd[:3])]).sample(5)
    raise AssertionError("point-count mismatch not rejected")
except ValueError: pass

# symbol nesting: inner timeline loops inside outer, transforms compose
inner = Symbol("inner", 4, [Layer("l", [
    Track(Circle(r=5), [Keyframe(0, Transform(0,0)),
                        Keyframe(3, Transform(30,0))])])], loop=True)
mid = Symbol("mid", 10, [Layer("l", [
    Track(Instance(inner), [Keyframe(0, Transform(100,50))])])])
outer = Symbol("outer", 10, [Layer("l", [
    Track(Instance(mid), [Keyframe(0, Transform(10,20),
                                   label="go")])])])
flat = outer.sample(2)                  # inner frame2: x=20
assert len(flat) == 1 and isinstance(flat[0][0], Circle)
approx(flat[0][1][4], 10+100+20); approx(flat[0][1][5], 70)
flat6 = outer.sample(6)                 # inner loops: frame 6%4=2
approx(flat6[0][1][4], flat[0][1][4])
assert outer.labels == {"go": 0}
nonloop = Symbol("nl", 4, inner.layers, loop=False)
approx(nonloop.sample(99)[0][1][4], 30)  # clamped at last frame

# onion skin: faded neighbours, no centre frame
onion = outer.onion_skin(5, before=2, after=1)
assert set(onion) == {-2,-1,1}
assert all(op < 0.36 for fr in onion.values() for _,_,op,_ in fr)

# demo scene + SVG contains shapes / gradients / animation
demo = build_demo()
assert demo.duration == 60 and demo.fps == 12
assert demo.labels.get("walk-in") == 0 and "end" in demo.labels
svg = frame_svg(demo, 30)
for needle in ("<rect", "<circle", "<ellipse", "<polygon", "<path",
               "linearGradient", 'id="sky"', "matrix("):
    assert needle in svg, needle
anim = animated_svg(demo)
assert "@keyframes" in anim and anim.count('class="f') == 60
# character actually moves across the stage
xs = []
for f in (0, 30, 59):
    xs.append(max(m[4] for s,m,op,p in demo.sample(f)
                  if isinstance(s, Circle) and s.r == 17))
assert xs[0] < xs[1] < xs[2], xs

# export files exist (small scene for speed, demo exports via main)
with tempfile.TemporaryDirectory() as td:
    out = export_all(demo, td)
    for k in ("animated_svg","poster","gif","mp4"):
        assert os.path.getsize(out[k]) > 0, k
    svgs = os.listdir(out["frames_dir"])
    assert len(svgs) == 60 and "frame_000.svg" in svgs
    with open(os.path.join(out["frames_dir"],"frame_030.svg")) as fh:
        assert "<polygon" in fh.read()
print("test_vector2d PASS")
