#!/usr/bin/env python3
"""vector2d - Flash-like vector 2D animation engine (CPU only).

Model, after Adobe Flash / Animate:
  * vector shapes: rect / circle / ellipse / polygon / bezier path,
    solid or linear-gradient fill, stroke;
  * symbols (movieclips): a symbol owns its own timeline and can be
    instanced inside other symbols (nesting), each instance playing
    its own timeline (looping or clamped);
  * layers, keyframes, motion tweens (position / scale / rotation /
    opacity, per-keyframe easing), shape tweens (polygon point
    interpolation between keyframes), frame labels, looping;
  * onion-skin sampling (neighbour frames at reduced opacity);
  * export: SVG per frame, animated SVG (CSS frame stepping),
    GIF / MP4 by PIL rasterisation (+ ffmpeg for MP4).

Residuals: no GUI editor, no ActionScript, no bone IK yet,
rasterisation is an approximation (bezier flattening, gradient
clipped to shape mask, stroke joins approximated).
"""
import math, os, subprocess, xml.sax.saxutils as xu
from dataclasses import dataclass, field

# ---------------------------------------------------------------- easing
def _lin(t): return t
def _in(t): return t * t
def _out(t): return 1 - (1 - t) * (1 - t)
def _inout(t): return 2*t*t if t < .5 else 1 - ((-2*t+2)**2)/2
def _bounce(t):
    n, d = 7.5625, 2.75
    if t < 1/d: return n*t*t
    if t < 2/d: t -= 1.5/d; return n*t*t + .75
    if t < 2.5/d: t -= 2.25/d; return n*t*t + .9375
    t -= 2.625/d; return n*t*t + .984375
def _back(t):
    c = 1.70158; return 1 + (c+1)*(t-1)**3 + c*(t-1)**2
EASING = {"linear": _lin, "ease-in": _in, "ease-out": _out,
          "ease-in-out": _inout, "bounce": _bounce, "back": _back}
def ease(name, t):
    if name not in EASING: raise ValueError(f"unknown easing {name!r}")
    return EASING[name](max(0.0, min(1.0, t)))

# ---------------------------------------------------------------- affine
# matrix (a,b,c,d,e,f): x' = a*x + c*y + e ; y' = b*x + d*y + f
IDENT = (1.0, 0.0, 0.0, 1.0, 0.0, 0.0)
def mat_mul(m, n):
    a,b,c,d,e,f = m; g,h,i,j,k,l = n
    return (a*g+c*h, b*g+d*h, a*i+c*j, b*i+d*j, a*k+c*l+e, b*k+d*l+f)
def mat_apply(m, x, y):
    a,b,c,d,e,f = m; return (a*x+c*y+e, b*x+d*y+f)
def mat_svg(m):
    return "matrix(%.4f %.4f %.4f %.4f %.4f %.4f)" % m

@dataclass
class Transform:
    x: float = 0.0; y: float = 0.0
    scale_x: float = 1.0; scale_y: float = 1.0
    rotation: float = 0.0          # degrees
    opacity: float = 1.0
    def matrix(self):
        r = math.radians(self.rotation); co, si = math.cos(r), math.sin(r)
        return (co*self.scale_x, si*self.scale_x,
                -si*self.scale_y, co*self.scale_y, self.x, self.y)
    def lerp(self, other, t):
        g = lambda a, b: a + (b-a)*t
        return Transform(g(self.x,other.x), g(self.y,other.y),
                         g(self.scale_x,other.scale_x),
                         g(self.scale_y,other.scale_y),
                         g(self.rotation,other.rotation),
                         g(self.opacity,other.opacity))

# ---------------------------------------------------------------- paint
@dataclass
class Gradient:
    stops: list                    # [(offset0..1, "#rrggbb"), ...]
    x1: float = 0.0; y1: float = 0.0; x2: float = 0.0; y2: float = 1.0
    gid: str = ""
    def svg_def(self):
        s = "".join(f'<stop offset="{o}" stop-color="{c}"/>'
                    for o, c in self.stops)
        return (f'<linearGradient id="{self.gid}" x1="{self.x1}" '
                f'y1="{self.y1}" x2="{self.x2}" y2="{self.y2}" '
                f'gradientUnits="objectBoundingBox">{s}</linearGradient>')
    def color_at(self, t):
        st = sorted(self.stops)
        if t <= st[0][0]: return hex_rgb(st[0][1])
        if t >= st[-1][0]: return hex_rgb(st[-1][1])
        for (o1,c1),(o2,c2) in zip(st, st[1:]):
            if o1 <= t <= o2:
                u = 0 if o2 == o1 else (t-o1)/(o2-o1)
                a, b = hex_rgb(c1), hex_rgb(c2)
                return tuple(round(a[i]+(b[i]-a[i])*u) for i in range(3))
def hex_rgb(c):
    c = c.lstrip("#"); return tuple(int(c[i:i+2],16) for i in (0,2,4))

# ---------------------------------------------------------------- shapes
@dataclass
class Shape:
    fill: object = "#000000"       # "#rrggbb" | Gradient | None
    stroke: object = None
    stroke_width: float = 1.0
    name: str = ""
    def paint_attrs(self):
        if isinstance(self.fill, Gradient):
            f = f'fill="url(#{self.fill.gid})"'
        elif self.fill: f = f'fill="{self.fill}"'
        else: f = 'fill="none"'
        s = (f' stroke="{self.stroke}" stroke-width="{self.stroke_width}"'
             if self.stroke else "")
        return f + s
    def outline(self, points=None):
        """Flattened outline points (local space) for rasterisation."""
        raise NotImplementedError
    def svg(self, points=None): raise NotImplementedError

@dataclass
class Rect(Shape):
    x: float = 0; y: float = 0; w: float = 10; h: float = 10; rx: float = 0
    def outline(self, points=None):
        return [(self.x,self.y),(self.x+self.w,self.y),
                (self.x+self.w,self.y+self.h),(self.x,self.y+self.h)]
    def svg(self, points=None):
        return (f'<rect x="{self.x}" y="{self.y}" width="{self.w}" '
                f'height="{self.h}" rx="{self.rx}" {self.paint_attrs()}/>')

@dataclass
class Circle(Shape):
    cx: float = 0; cy: float = 0; r: float = 10
    def outline(self, points=None):
        return [(self.cx+self.r*math.cos(a), self.cy+self.r*math.sin(a))
                for a in (i*2*math.pi/48 for i in range(48))]
    def svg(self, points=None):
        return (f'<circle cx="{self.cx}" cy="{self.cy}" r="{self.r}" '
                f'{self.paint_attrs()}/>')

@dataclass
class Ellipse(Shape):
    cx: float = 0; cy: float = 0; rx: float = 10; ry: float = 6
    def outline(self, points=None):
        return [(self.cx+self.rx*math.cos(a), self.cy+self.ry*math.sin(a))
                for a in (i*2*math.pi/48 for i in range(48))]
    def svg(self, points=None):
        return (f'<ellipse cx="{self.cx}" cy="{self.cy}" rx="{self.rx}" '
                f'ry="{self.ry}" {self.paint_attrs()}/>')

@dataclass
class Polygon(Shape):
    points: list = field(default_factory=list)   # [(x,y),...]
    def outline(self, points=None):
        return list(points if points is not None else self.points)
    def svg(self, points=None):
        pts = points if points is not None else self.points
        p = " ".join(f"{x:.2f},{y:.2f}" for x, y in pts)
        return f'<polygon points="{p}" {self.paint_attrs()}/>'

@dataclass
class BezierPath(Shape):
    # segments: ("M",x,y) ("L",x,y) ("C",x1,y1,x2,y2,x,y) ("Z",)
    segments: list = field(default_factory=list)
    def outline(self, points=None):
        pts, cur, start = [], (0,0), (0,0)
        for seg in self.segments:
            if seg[0] == "M": cur = start = seg[1:3]; pts.append(cur)
            elif seg[0] == "L": cur = seg[1:3]; pts.append(cur)
            elif seg[0] == "C":
                x1,y1,x2,y2,x,y = seg[1:7]; p0 = cur
                for i in range(1, 25):
                    t = i/24; u = 1-t
                    pts.append((u**3*p0[0]+3*u*u*t*x1+3*u*t*t*x2+t**3*x,
                                u**3*p0[1]+3*u*u*t*y1+3*u*t*t*y2+t**3*y))
                cur = (x, y)
            elif seg[0] == "Z": pts.append(start); cur = start
        return pts
    def svg(self, points=None):
        d = []
        for seg in self.segments:
            d.append(seg[0] + " ".join(str(v) for v in seg[1:]))
        return f'<path d="{" ".join(d)}" {self.paint_attrs()}/>'

# ---------------------------------------------------------------- timeline
@dataclass
class Keyframe:
    frame: int
    transform: Transform = field(default_factory=Transform)
    points: list = None            # polygon points for shape tween
    easing: str = "linear"         # easing towards next keyframe
    label: str = ""

@dataclass
class Track:
    target: object                 # Shape | Instance
    keyframes: list = field(default_factory=list)
    name: str = ""
    def __post_init__(self):
        self.keyframes.sort(key=lambda k: k.frame)
        if not self.keyframes: raise ValueError("track needs keyframes")
    def sample(self, frame):
        """-> (Transform, points|None) interpolated at frame."""
        kfs = self.keyframes
        if frame <= kfs[0].frame:
            k = kfs[0]; return k.transform, k.points
        if frame >= kfs[-1].frame:
            k = kfs[-1]; return k.transform, k.points
        for a, b in zip(kfs, kfs[1:]):
            if a.frame <= frame <= b.frame:
                raw = (frame-a.frame)/(b.frame-a.frame)
                t = ease(a.easing, raw)
                pts = None
                if a.points is not None and b.points is not None:
                    if len(a.points) != len(b.points):
                        raise ValueError("shape tween point count differs")
                    pts = [(x1+(x2-x1)*t, y1+(y2-y1)*t)
                           for (x1,y1),(x2,y2) in zip(a.points,b.points)]
                elif a.points is not None: pts = a.points
                return a.transform.lerp(b.transform, t), pts
        raise AssertionError

@dataclass
class Layer:
    name: str
    tracks: list = field(default_factory=list)
    visible: bool = True

@dataclass
class Instance:
    symbol: object                 # Symbol
    name: str = ""

@dataclass
class Symbol:
    name: str
    duration: int                  # frames
    layers: list = field(default_factory=list)
    loop: bool = True
    fps: int = 12
    @property
    def labels(self):
        out = {}
        for lay in self.layers:
            for tr in lay.tracks:
                for k in tr.keyframes:
                    if k.label: out[k.label] = k.frame
        return out
    def local_frame(self, frame):
        if self.loop: return frame % self.duration
        return max(0, min(frame, self.duration-1))
    def sample(self, frame, parent=IDENT, opacity=1.0):
        """Flatten to [(shape, matrix, opacity, points)] back-to-front."""
        f = self.local_frame(frame); out = []
        for lay in self.layers:
            if not lay.visible: continue
            for tr in lay.tracks:
                tf, pts = tr.sample(f)
                m = mat_mul(parent, tf.matrix())
                op = opacity * tf.opacity
                if isinstance(tr.target, Instance):
                    out += tr.target.symbol.sample(f, m, op)
                else:
                    out.append((tr.target, m, op, pts))
        return out
    def onion_skin(self, frame, before=2, after=2):
        """{offset: flattened sample with faded opacity}."""
        out = {}
        for off in range(-before, after+1):
            if off == 0: continue
            fade = 0.35 / abs(off)
            out[off] = [(s, m, op*fade, p)
                        for s, m, op, p in self.sample(frame+off)]
        return out

# ---------------------------------------------------------------- export
def _gradients(flat):
    seen, out = {}, []
    for shape, *_ in flat:
        if isinstance(shape.fill, Gradient):
            g = shape.fill
            if not g.gid: g.gid = f"g{len(seen)}"
            if g.gid not in seen: seen[g.gid] = g; out.append(g)
    return out

def frame_svg(symbol, frame, width=640, height=360, bg="#ffffff"):
    flat = symbol.sample(frame)
    defs = "".join(g.svg_def() for g in _gradients(flat))
    body = []
    for shape, m, op, pts in flat:
        body.append(f'<g transform="{mat_svg(m)}" opacity="{op:.3f}">'
                    f'{shape.svg(pts)}</g>')
    return (f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" '
            f'height="{height}" viewBox="0 0 {width} {height}">'
            f'<defs>{defs}</defs>'
            f'<rect width="{width}" height="{height}" fill="{bg}"/>'
            + "".join(body) + "</svg>\n")

def animated_svg(symbol, width=640, height=360, bg="#ffffff"):
    """Animated SVG: one <g> per frame, CSS stepping (SMIL-free,
    works in browsers; each frame visible for its slice)."""
    n, dur = symbol.duration, symbol.duration / symbol.fps
    all_flat = [symbol.sample(f) for f in range(n)]
    defs = "".join(g.svg_def()
                   for g in _gradients([x for fl in all_flat for x in fl]))
    css, groups = [], []
    for f, flat in enumerate(all_flat):
        a, b = 100*f/n, 100*(f+1)/n
        css.append(f"@keyframes v{f}{{0%,{a:.3f}%{{opacity:0}}"
                   f"{a+0.001:.3f}%,{b:.3f}%{{opacity:1}}"
                   f"{min(b+0.001,100):.3f}%,100%{{opacity:0}}}}"
                   f".f{f}{{opacity:0;animation:v{f} {dur:.3f}s "
                   f"steps(1,end) infinite}}")
        body = "".join(
            f'<g transform="{mat_svg(m)}" opacity="{op:.3f}">'
            f'{s.svg(p)}</g>' for s, m, op, p in flat)
        groups.append(f'<g class="f{f}">{body}</g>')
    return (f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" '
            f'height="{height}" viewBox="0 0 {width} {height}">'
            f'<style>{"".join(css)}</style><defs>{defs}</defs>'
            f'<rect width="{width}" height="{height}" fill="{bg}"/>'
            + "".join(groups) + "</svg>\n")

def rasterise(symbol, frame, width=640, height=360, bg=(255,255,255)):
    from PIL import Image, ImageDraw
    img = Image.new("RGBA", (width, height), bg + (255,))
    for shape, m, op, pts in symbol.sample(frame):
        outline = [mat_apply(m, x, y) for x, y in shape.outline(pts)]
        if len(outline) < 2: continue
        alpha = max(0, min(255, round(255*op)))
        if shape.fill is not None:
            layer = Image.new("RGBA", (width, height), (0,0,0,0))
            mask = Image.new("L", (width, height), 0)
            ImageDraw.Draw(mask).polygon(outline, fill=alpha)
            if isinstance(shape.fill, Gradient):
                ys = [p[1] for p in outline]
                y0, y1 = min(ys), max(ys)
                grad = Image.new("RGBA", (width, height))
                gd = ImageDraw.Draw(grad)
                for yy in range(max(0,int(y0)), min(height,int(y1)+1)):
                    t = 0 if y1 == y0 else (yy-y0)/(y1-y0)
                    gd.line([(0,yy),(width,yy)],
                            fill=shape.fill.color_at(t)+(255,))
                layer.paste(grad, (0,0), mask)
            else:
                solid = Image.new("RGBA", (width, height),
                                  hex_rgb(shape.fill)+(255,))
                layer.paste(solid, (0,0), mask)
            img.alpha_composite(layer)
        if shape.stroke:
            ImageDraw.Draw(img).line(
                outline + [outline[0]], fill=hex_rgb(shape.stroke)+(alpha,),
                width=max(1, round(shape.stroke_width)))
    return img.convert("RGB")

def export_all(symbol, out_dir, width=640, height=360, prefix="vector2d"):
    os.makedirs(out_dir, exist_ok=True)
    frames_dir = os.path.join(out_dir, f"{prefix}_frames")
    os.makedirs(frames_dir, exist_ok=True)
    for f in range(symbol.duration):
        with open(os.path.join(frames_dir, f"frame_{f:03d}.svg"), "w") as fh:
            fh.write(frame_svg(symbol, f, width, height))
    anim = os.path.join(out_dir, f"{prefix}_animated.svg")
    with open(anim, "w") as fh: fh.write(animated_svg(symbol, width, height))
    imgs = [rasterise(symbol, f, width, height)
            for f in range(symbol.duration)]
    poster = os.path.join(out_dir, f"{prefix}_poster.png")
    imgs[symbol.duration//2].save(poster)
    gif = os.path.join(out_dir, f"{prefix}_demo.gif")
    imgs[0].save(gif, save_all=True, append_images=imgs[1:],
                 duration=round(1000/symbol.fps), loop=0)
    mp4 = os.path.join(out_dir, f"{prefix}_demo.mp4")
    tmp = os.path.join(out_dir, f".{prefix}_frames_png")
    os.makedirs(tmp, exist_ok=True)
    for i, im in enumerate(imgs): im.save(os.path.join(tmp, f"{i:03d}.png"))
    subprocess.run(["ffmpeg","-y","-framerate",str(symbol.fps),
                    "-i",os.path.join(tmp,"%03d.png"),
                    "-c:v","libx264","-pix_fmt","yuv420p",mp4],
                   check=True, capture_output=True)
    for fn in os.listdir(tmp): os.remove(os.path.join(tmp, fn))
    os.rmdir(tmp)
    return {"frames_dir": frames_dir, "animated_svg": anim,
            "poster": poster, "gif": gif, "mp4": mp4}

# ---------------------------------------------------------------- demo
def _kf(frame, x=0, y=0, sx=1, sy=1, rot=0, op=1, ease_="linear",
        points=None, label=""):
    return Keyframe(frame, Transform(x, y, sx, sy, rot, op),
                    points=points, easing=ease_, label=label)

def build_demo():
    sky_grad = Gradient([(0,"#7ec8f7"),(1,"#e8f7ff")], gid="sky")
    # --- sun symbol: rays rotate on its own timeline
    rays = Polygon(fill="#ffd94d", points=[
        (0,-46),(7,-20),(34,-34),(20,-12),(46,0),(20,12),(34,34),
        (7,20),(0,46),(-7,20),(-34,34),(-20,12),(-46,0),(-20,-12),
        (-34,-34),(-7,-20)], name="rays")
    sun = Symbol("sun", 60, [Layer("sun", [
        Track(rays, [_kf(0, rot=0), _kf(59, rot=90)]),
        Track(Circle(fill="#ffe873", stroke="#f5b301", stroke_width=3,
                     r=24), [_kf(0)])])])
    # --- cloud symbol (nested puffs), drifts inside itself
    cloud = Symbol("cloud", 60, [Layer("puffs", [
        Track(Ellipse(fill="#ffffff", rx=42, ry=18), [_kf(0)]),
        Track(Circle(fill="#ffffff", cx=-24, cy=4, r=18), [_kf(0)]),
        Track(Circle(fill="#ffffff", cx=22, cy=2, r=22), [_kf(0)])])])
    # --- character symbol: 12-frame walk cycle, nested in main
    leg = Polygon(fill="#3355aa", points=[(-5,0),(5,0),(4,34),(-4,34)])
    arm = Polygon(fill="#f2a65a", points=[(-4,0),(4,0),(3,28),(-3,28)])
    char = Symbol("character", 12, [
        Layer("legs", [
            Track(leg, [_kf(0,-8,38,rot=28), _kf(6,-8,38,rot=-28),
                        _kf(11,-8,38,rot=28)]),
            Track(Polygon(fill="#224488",
                          points=[(-5,0),(5,0),(4,34),(-4,34)]),
                  [_kf(0,8,38,rot=-28), _kf(6,8,38,rot=28),
                   _kf(11,8,38,rot=-28)])]),
        Layer("body", [
            Track(BezierPath(fill="#e64545", segments=[
                ("M",-16,38),("C",-18,10,-12,-6,0,-6),
                ("C",12,-6,18,10,16,38),("Z",)]), [_kf(0)]),
            Track(arm, [_kf(0,-17,2,rot=-30), _kf(6,-17,2,rot=30),
                        _kf(11,-17,2,rot=-30)]),
            Track(Polygon(fill="#d98a3d",
                          points=[(-4,0),(4,0),(3,28),(-3,28)]),
                  [_kf(0,17,2,rot=30), _kf(6,17,2,rot=-30),
                   _kf(11,17,2,rot=30)])]),
        Layer("head", [
            Track(Circle(fill="#ffd9b3", stroke="#c98a4b",
                         stroke_width=2, cy=-24, r=17), [_kf(0)]),
            Track(Circle(fill="#222222", cx=6, cy=-27, r=2.4), [_kf(0)]),
            Track(BezierPath(fill=None, stroke="#222222", stroke_width=2,
                             segments=[("M",2,-17),("C",6,-13,12,-13,14,-18)]),
                  [_kf(0)]),
            Track(Polygon(fill="#333333", points=[
                (-17,-30),(-10,-44),(0,-36),(8,-46),(16,-32),(8,-34),
                (-6,-35)]), [_kf(0)])])], loop=True)
    # --- ball: shape tween square -> round (same point count)
    sq = [(-22,-22),(0,-22),(22,-22),(22,0),(22,22),(0,22),(-22,22),(-22,0)]
    rd = [(22*math.cos(a), 22*math.sin(a))
          for a in (math.radians(d) for d in
                    (225,270,315,0,45,90,135,180))]
    ball = Polygon(fill=Gradient([(0,"#b388ff"),(1,"#5e35b1")], gid="ball"),
                   stroke="#4527a0", stroke_width=2, points=sq, name="ball")
    main = Symbol("main", 60, [
        Layer("sky", [Track(Rect(fill=sky_grad, w=640, h=360), [_kf(0)])]),
        Layer("sun", [Track(Instance(sun), [_kf(0, 560, 66, label="start")])]),
        Layer("clouds-far", [   # parallax: slow
            Track(Instance(cloud), [_kf(0, 90, 60, .7, .7, op=.85),
                                    _kf(59, 170, 60, .7, .7, op=.85)]),
            Track(Instance(cloud), [_kf(0, 420, 44, .55, .55, op=.7),
                                    _kf(59, 480, 44, .55, .55, op=.7)])]),
        Layer("hills", [Track(Polygon(fill="#8fd18b", points=[
            (0,300),(120,238),(260,292),(400,230),(540,288),(640,252),
            (640,360),(0,360)]), [_kf(0)])]),
        Layer("clouds-near", [  # parallax: faster
            Track(Instance(cloud), [_kf(0, 300, 96, 1, 1, op=.95),
                                    _kf(59, 470, 96, 1, 1, op=.95)])]),
        Layer("ground", [Track(Rect(fill="#5da85f", y=308, w=640, h=52),
                               [_kf(0)])]),
        Layer("ball", [Track(ball, [
            _kf(0, 90, 282, points=sq, ease_="ease-in-out"),
            _kf(20, 240, 210, rot=90, points=rd, ease_="bounce"),
            _kf(40, 400, 282, rot=180, points=sq, ease_="ease-in-out"),
            _kf(59, 540, 226, rot=270, points=rd, label="end")])]),
        Layer("character", [Track(Instance(char), [
            _kf(0, 56, 236, label="walk-in", ease_="linear"),
            _kf(15, 190, 224, sy=1.04), _kf(30, 320, 236),
            _kf(45, 450, 224, sy=1.04), _kf(59, 566, 236)])]),
    ], loop=True, fps=12)
    return main

if __name__ == "__main__":
    here = os.path.dirname(os.path.abspath(__file__))
    out = export_all(build_demo(), here)
    for k, v in out.items():
        size = (sum(os.path.getsize(os.path.join(v, f))
                    for f in os.listdir(v)) if os.path.isdir(v)
                else os.path.getsize(v))
        print(k, v, size)
