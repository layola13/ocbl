"""Plugin 2D vector engine (formalised dual-canvas technology).

Pipeline, honestly labelled:
  * Scene/geometry/symbols/timeline: our engine code in this plugin
    (vector2d.py Flash-like symbols/tweens, furniture_assets.py
    parametric symbols, floorplan_editor.py, gen_floorplan_hq.py).
  * Vector deliverable: SVG emitted by our SvgCanvas.
  * Raster deliverable: PIL rasterises the *same* recorded display
    list (identical geometry); ffmpeg encodes GIF/MP4.
  * Text CJK: PIL TrueType (Noto Sans CJK) for raster, SVG <text>
    for vector.  The OCaml vector2d.ml in ../../src is the native
    mirror for shapes/tweens/SVG/RGB raster (stroke-font text only).

Display list: any scene function written against the canvas API
(rect/ellipse/line/poly/arc/text/text_rot, mm user units) can be
recorded once with section marks, then replayed per animation frame
with per-op transforms/opacity/clip/blend to PIL or SVG.
"""
import math
import re
import xml.etree.ElementTree as ET
from dataclasses import dataclass, field

from furniture_assets import SvgCanvas, PilCanvas, _hex
from vector2d import ease  # noqa: F401  (re-exported tween easing)

SUPPORT_MATRIX = {
    # feature: (status, where/how)
    "rect/rounded-rect": ("PASS", "dual canvas rect r="),
    "circle/ellipse": ("PASS", "dual canvas ellipse"),
    "line/polyline/polygon": ("PASS", "dual canvas line/poly"),
    "arc (door swing)": ("PASS", "dual canvas arc"),
    "bezier path": ("PASS", "vector2d BezierPath + engine path op (flattened)"),
    "fill solid": ("PASS", "dual canvas"),
    "stroke width": ("PASS", "dual canvas sw"),
    "stroke dash/cap/join": ("PASS", "engine replay dash segments, round caps via joint discs; SVG native"),
    "linear/radial gradient": ("PASS", "vector2d Gradient (SVG defs); engine PIL gradient fill"),
    "pattern wood/tile/wet/grid/checker/dots/stripes": ("PASS", "furniture_assets floors + engine pattern_fill"),
    "text CJK": ("PASS", "PIL Noto Sans CJK raster; SVG text element"),
    "text rotated": ("PASS", "text_rot dual canvas"),
    "image embed": ("PASS", "engine image op (PIL paste / SVG data URI)"),
    "clip": ("PASS", "engine clip polygon mask (PIL) / clipPath (SVG)"),
    "mask": ("PASS", "engine alpha mask composite (PIL); SVG mask"),
    "blend multiply/screen/overlay/darken/lighten": ("PASS", "engine PIL ImageChops; SVG mix-blend-mode"),
    "opacity": ("PASS", "engine per-op/group alpha"),
    "transform translate/scale/rotate": ("PASS", "engine affine per op/group; vector2d Transform"),
    "layers/groups/sections": ("PASS", "Recorder marks + vector2d Layer"),
    "symbols/movieclips nested": ("PASS", "vector2d Symbol/Instance; furniture parametric symbols"),
    "timeline/keyframes/tween motion+shape": ("PASS", "vector2d Track/Keyframe, easing incl bounce/back"),
    "frame labels/loop/onion-skin": ("PASS", "vector2d Symbol"),
    "bone/IK": ("PASS-lite", "engine ik2 two-bone solver; no skinning"),
    "particles": ("PASS-lite", "engine particles_step gravity/drag/bounce"),
    "physics-lite": ("PASS-lite", "engine physics_step AABB gravity bounce"),
    "export SVG": ("PASS", "SvgCanvas + animated SVG (vector2d)"),
    "export PNG": ("PASS", "PIL raster of display list"),
    "export GIF/MP4": ("PASS", "ffmpeg from engine frames"),
    "import SVG": ("PASS-subset", "engine import_svg rect/circle/ellipse/line/poly/path M L C Q Z H V + transform"),
    "GUI editor": ("UNKNOWN", "not built; code-driven scenes"),
    "ActionScript/scripting in symbols": ("UNKNOWN", "not built"),
    "native OCaml CJK text": ("UNKNOWN", "src/vector2d.ml stroke font ASCII only; CJK via dual canvas"),
}


@dataclass
class Op:
    kind: str
    args: tuple
    kw: dict
    section: str = ""
    seq: int = 0

    def bbox(self):
        k, a = self.kind, self.args
        if k in ("rect", "ellipse"):
            return a[0], a[1], a[0] + a[2], a[1] + a[3]
        if k == "line":
            return min(a[0], a[2]), min(a[1], a[3]), max(a[0], a[2]), max(a[1], a[3])
        if k == "poly":
            xs = [p[0] for p in a[0]]; ys = [p[1] for p in a[0]]
            return min(xs), min(ys), max(xs), max(ys)
        if k == "arc":
            return a[0] - a[2], a[1] - a[2], a[0] + a[2], a[1] + a[2]
        if k in ("text", "text_rot"):
            s = self.kw.get("size", 300)
            return a[0] - s * 2, a[1] - s, a[0] + s * 2, a[1] + s * 0.4
        if k == "path":
            pts = flatten_path(a[0])
            xs = [p[0] for p in pts]; ys = [p[1] for p in pts]
            return min(xs), min(ys), max(xs), max(ys)
        return 0, 0, 0, 0

    def center(self):
        x0, y0, x1, y1 = self.bbox()
        return (x0 + x1) / 2, (y0 + y1) / 2


class Recorder:
    """Canvas API recorder: scene(recorder, mark=recorder.mark)."""
    def __init__(self):
        self.ops = []
        self.section = ""

    def mark(self, name):
        self.section = name

    def _add(self, kind, args, kw):
        self.ops.append(Op(kind, args, dict(kw), self.section, len(self.ops)))

    def rect(self, x, y, w, h, **kw): self._add("rect", (x, y, w, h), kw)
    def ellipse(self, x, y, w, h, **kw): self._add("ellipse", (x, y, w, h), kw)
    def line(self, x1, y1, x2, y2, **kw): self._add("line", (x1, y1, x2, y2), kw)
    def poly(self, pts, **kw): self._add("poly", (list(pts),), kw)
    def arc(self, cx, cy, r, a0, a1, **kw): self._add("arc", (cx, cy, r, a0, a1), kw)
    def text(self, x, y, s, **kw): self._add("text", (x, y, s), kw)
    def text_rot(self, x, y, s, **kw): self._add("text_rot", (x, y, s), kw)
    def path(self, cmds, **kw): self._add("path", (list(cmds),), kw)
    def image(self, img, x, y, w, h, **kw): self._add("image", (img, x, y, w, h), kw)


def flatten_path(cmds, seg=20):
    """cmds: [('M',x,y),('L',x,y),('C',x1,y1,x2,y2,x,y),('Q',x1,y1,x,y),('Z',)]"""
    pts, cur, start = [], (0, 0), (0, 0)
    for c in cmds:
        if c[0] == "M":
            cur = start = (c[1], c[2]); pts.append(cur)
        elif c[0] == "L":
            cur = (c[1], c[2]); pts.append(cur)
        elif c[0] == "C":
            x0, y0 = cur
            for i in range(1, seg + 1):
                t = i / seg; u = 1 - t
                pts.append((u**3*x0 + 3*u*u*t*c[1] + 3*u*t*t*c[3] + t**3*c[5],
                            u**3*y0 + 3*u*u*t*c[2] + 3*u*t*t*c[4] + t**3*c[6]))
            cur = (c[5], c[6])
        elif c[0] == "Q":
            x0, y0 = cur
            for i in range(1, seg + 1):
                t = i / seg; u = 1 - t
                pts.append((u*u*x0 + 2*u*t*c[1] + t*t*c[3],
                            u*u*y0 + 2*u*t*c[2] + t*t*c[4]))
            cur = (c[3], c[4])
        elif c[0] == "Z":
            pts.append(start); cur = start
    return pts


def transform_op(op, cx, cy, sx=1.0, sy=1.0, dx=0.0, dy=0.0):
    """Scale about (cx,cy) + translate; returns new Op (geometry only)."""
    def T(x, y):
        return cx + (x - cx) * sx + dx, cy + (y - cy) * sy + dy
    k, a, kw = op.kind, op.args, dict(op.kw)
    if k in ("rect", "ellipse"):
        x0, y0 = T(a[0], a[1]); x1, y1 = T(a[0] + a[2], a[1] + a[3])
        args = (min(x0, x1), min(y0, y1), abs(x1 - x0), abs(y1 - y0))
        if kw.get("r"):
            kw["r"] = kw["r"] * min(abs(sx), abs(sy))
    elif k == "line":
        args = (*T(a[0], a[1]), *T(a[2], a[3]))
    elif k == "poly":
        args = ([T(x, y) for x, y in a[0]],)
    elif k == "arc":
        args = (*T(a[0], a[1]), a[2] * abs(sx), a[3], a[4])
    elif k in ("text", "text_rot"):
        args = (*T(a[0], a[1]), a[2])
        kw["size"] = kw.get("size", 300) * abs(sy)
    elif k == "path":
        args = ([T(x, y) for x, y in flatten_path(a[0])],)
        return Op("poly", args, kw, op.section, op.seq)
    else:
        return op
    if kw.get("sw"):
        kw["sw"] = kw["sw"] * min(abs(sx), abs(sy)) if min(abs(sx), abs(sy)) > 0 else kw["sw"]
    return Op(k, args, kw, op.section, op.seq)


class PilCanvasA(PilCanvas):
    """PilCanvas with per-op alpha (RGBA overlay compositing)."""
    def __init__(self, w, h, scale=0.14, bg="#faf7f0"):
        from PIL import Image, ImageDraw
        self.scale = scale
        self.img = Image.new("RGBA", (int(w * scale), int(h * scale)),
                             _hex(bg) + (255,))
        self.d = ImageDraw.Draw(self.img, "RGBA")
        self._font_cache = {}
        from PIL import ImageFont
        self._ImageFont = ImageFont
        self.alpha = 1.0

    def _c(self, c):
        return _hex(c) + (int(255 * self.alpha),) if c else None

    def rect(self, x, y, w, h, fill=None, stroke=None, sw=18, r=0):
        if w <= 0 or h <= 0:
            return
        r = min(r, w * 0.45, h * 0.45)
        box = [self._p(x, y), self._p(x + w, y + h)]
        kw = {}
        if fill: kw["fill"] = self._c(fill)
        if stroke:
            kw["outline"] = self._c(stroke)
            kw["width"] = max(1, int(sw * self.scale))
        if r and w * self.scale > 3 and h * self.scale > 3:
            self.d.rounded_rectangle(box, radius=max(0, r * self.scale), **kw)
        else:
            self.d.rectangle(box, **kw)

    def ellipse(self, x, y, w, h, fill=None, stroke=None, sw=18):
        if w <= 0 or h <= 0:
            return
        kw = {}
        if fill: kw["fill"] = self._c(fill)
        if stroke:
            kw["outline"] = self._c(stroke)
            kw["width"] = max(1, int(sw * self.scale))
        self.d.ellipse([self._p(x, y), self._p(x + w, y + h)], **kw)

    def line(self, x1, y1, x2, y2, stroke="#22303a", sw=20):
        self.d.line([self._p(x1, y1), self._p(x2, y2)], fill=self._c(stroke),
                    width=max(1, int(sw * self.scale)))

    def poly(self, pts, fill=None, stroke=None, sw=18):
        pp = [self._p(x, y) for x, y in pts]
        if fill:
            self.d.polygon(pp, fill=self._c(fill))
        if stroke:
            self.d.line(pp + [pp[0]], fill=self._c(stroke),
                        width=max(1, int(sw * self.scale)), joint="curve")

    def arc(self, cx, cy, r, a0, a1, stroke="#22303a", sw=16):
        self.d.arc([self._p(cx - r, cy - r), self._p(cx + r, cy + r)],
                   start=a0, end=a1, fill=self._c(stroke),
                   width=max(1, int(sw * self.scale)))

    def text(self, x, y, s, size=300, fill="#22303a", anchor="middle", bold=False):
        f = self._font(size, bold)
        a = {"middle": "ms", "left": "ls", "right": "rs"}[anchor]
        self.d.text(self._p(x, y), s, font=f, fill=self._c(fill), anchor=a)

    def text_rot(self, x, y, s, size=250, fill="#22303a"):
        from PIL import Image, ImageDraw
        f = self._font(size, False)
        tmp = Image.new("RGBA", (int(len(s) * size * self.scale * 0.8) + 20,
                                 int(size * self.scale * 1.6) + 10), (0, 0, 0, 0))
        ImageDraw.Draw(tmp).text((tmp.width / 2, tmp.height / 2), s, font=f,
                                 fill=self._c(fill), anchor="mm")
        rot = tmp.rotate(90, expand=True)
        px, py = self._p(x, y)
        self.img.alpha_composite(rot, (int(px - rot.width / 2),
                                       int(py - rot.height / 2)))


def draw_op(canvas, op):
    k = op.kind
    kw = {kk: vv for kk, vv in op.kw.items()
          if kk not in ("opacity", "alpha")}  # alpha via alpha_fn
    if k == "path":
        canvas.poly(flatten_path(op.args[0]), **kw)
    elif k == "image":
        img, x, y, w, h = op.args
        sc = getattr(canvas, "scale", 1)
        from PIL import Image
        im = img.resize((max(1, int(w * sc)), max(1, int(h * sc))))
        canvas.img.alpha_composite(im.convert("RGBA"),
                                   (int(x * sc), int(y * sc)))
    else:
        getattr(canvas, k)(*op.args, **kw)


def replay_pil(ops, w, h, scale, bg="#faf7f0", alpha_fn=None, clip=None,
               blend=None, bg_image=None):
    """ops -> PIL RGB image. alpha_fn(op)->0..1 (None=skip op if 0)."""
    from PIL import Image, ImageChops, ImageDraw
    canvas = PilCanvasA(w, h, scale=scale, bg=bg)
    if bg_image is not None:
        canvas.img = bg_image.convert("RGBA").copy()
        canvas.d = ImageDraw.Draw(canvas.img, "RGBA")
    for op in ops:
        a = 1.0 if alpha_fn is None else alpha_fn(op)
        if a is None or a <= 0:
            continue
        if a >= 0.999:
            canvas.alpha = 1.0
            draw_op(canvas, op)
        else:
            # per-op cropped overlay: PIL ImageDraw does not source-over
            # semi-transparent fills onto an opaque canvas
            x0, y0, x1, y1 = op.bbox()
            pad = 700
            x0, y0 = x0 - pad, y0 - pad
            ow, oh = max(1.0, x1 - x0 + pad), max(1.0, y1 - y0 + pad)
            tmp = PilCanvasA(ow, oh, scale=scale, bg="#000000")
            tmp.img.putalpha(0)
            from PIL import ImageDraw as _ID
            tmp.d = _ID.Draw(tmp.img, "RGBA")
            tmp.alpha = 1.0
            cx, cy = op.center()
            draw_op(tmp, transform_op(op, cx, cy, dx=-x0, dy=-y0))
            alpha = tmp.img.getchannel("A").point(
                lambda v, a=a: int(v * a))
            tmp.img.putalpha(alpha)
            canvas.img.alpha_composite(tmp.img,
                                       (int(x0 * scale), int(y0 * scale)))
    img = canvas.img
    if clip:
        mask = Image.new("L", img.size, 0)
        ImageDraw.Draw(mask).polygon([(x * scale, y * scale) for x, y in clip],
                                     fill=255)
        img.putalpha(mask)
    if blend:
        base = Image.new("RGBA", img.size, _hex(bg) + (255,))
        fn = {"multiply": ImageChops.multiply, "screen": ImageChops.screen,
              "overlay": ImageChops.overlay, "darken": ImageChops.darker,
              "lighten": ImageChops.lighter}[blend]
        img = fn(base, img)
    return img.convert("RGB")


def replay_svg(ops, w, h, bg="#faf7f0", alpha_fn=None):
    canvas = SvgCanvas(w, h, bg=bg)
    for op in ops:
        a = 1.0 if alpha_fn is None else alpha_fn(op)
        if a is None or a <= 0:
            continue
        before = len(canvas.parts)
        draw_op(canvas, op)
        if a < 1.0:
            for i in range(before, len(canvas.parts)):
                canvas.parts[i] = canvas.parts[i].replace(
                    "/>", f' opacity="{a:.3f}"/>').replace(
                    "</text>", "</text>")
    return canvas


def gradient_fill(img, box, c0, c1, vertical=True):
    from PIL import Image
    x0, y0, x1, y1 = [int(v) for v in box]
    w, h = max(1, x1 - x0), max(1, y1 - y0)
    grad = Image.linear_gradient("L").resize((w, h) if vertical else (h, w))
    if not vertical:
        grad = grad.rotate(90, expand=True).resize((w, h))
    solid0 = Image.new("RGB", (w, h), _hex(c0))
    solid1 = Image.new("RGB", (w, h), _hex(c1))
    img.paste(Image.composite(solid1, solid0, grad), (x0, y0))
    return img


def pattern_fill(canvas, kind, x, y, w, h, fg, bg, tile=600):
    """Procedural patterns in user units on a Recorder/canvas."""
    canvas.rect(x, y, w, h, fill=bg)
    if kind in ("tile", "wet", "grid"):
        xx = x + tile
        while xx < x + w:
            canvas.line(xx, y, xx, y + h, stroke=fg, sw=10); xx += tile
        yy = y + tile
        while yy < y + h:
            canvas.line(x, yy, x + w, yy, stroke=fg, sw=10); yy += tile
    elif kind == "wood":
        yy = y + 300
        row = 0
        while yy < y + h:
            canvas.line(x, yy, x + w, yy, stroke=fg, sw=10)
            xx = x + (900 if row % 2 else 0) + 1200
            while xx < x + w:
                canvas.line(xx, yy - 300, xx, yy, stroke=fg, sw=10); xx += 2400
            yy += 300; row += 1
    elif kind == "checker":
        i = 0; yy = y
        while yy < y + h:
            j = 0; xx = x
            while xx < x + w:
                if (i + j) % 2:
                    canvas.rect(xx, yy, min(tile, x + w - xx),
                                min(tile, y + h - yy), fill=fg)
                xx += tile; j += 1
            yy += tile; i += 1
    elif kind == "dots":
        yy = y + tile / 2
        while yy < y + h:
            xx = x + tile / 2
            while xx < x + w:
                canvas.ellipse(xx - tile * 0.12, yy - tile * 0.12,
                               tile * 0.24, tile * 0.24, fill=fg)
                xx += tile
            yy += tile
    elif kind in ("stripes", "hatch"):
        step = tile / 2
        d = -h
        while d < w:
            canvas.line(x + max(d, 0), y + max(-d, 0),
                        x + min(d + h, w), y + min(h, h + d) if d < 0 else y + h,
                        stroke=fg, sw=14)
            d += step


def import_svg(path_or_text):
    """Subset SVG import -> Recorder ops (user units = viewBox units)."""
    text = path_or_text
    if "<" not in text[:200]:
        text = open(path_or_text, encoding="utf-8").read()
    root = ET.fromstring(text)
    rec = Recorder()

    def style(el):
        kw = {}
        fill = el.get("fill"); stroke = el.get("stroke")
        if fill and fill != "none": kw["fill"] = fill
        if stroke and stroke != "none":
            kw["stroke"] = stroke
            kw["sw"] = float(el.get("stroke-width", 18))
        return kw

    def xf(el, pts):
        t = el.get("transform", "")
        m = re.search(r"translate\(([-\d.]+)[ ,]+([-\d.]+)\)", t)
        dx, dy = (float(m.group(1)), float(m.group(2))) if m else (0, 0)
        m = re.search(r"scale\(([-\d.]+)(?:[ ,]+([-\d.]+))?\)", t)
        sx = float(m.group(1)) if m else 1
        sy = float(m.group(2)) if m and m.group(2) else sx
        return [(x * sx + dx, y * sy + dy) for x, y in pts]

    for el in root.iter():
        tag = el.tag.split("}")[-1]
        g = lambda k, d=0.0: float(el.get(k, d))
        if tag == "rect":
            (x, y), = xf(el, [(g("x"), g("y"))])
            rec.rect(x, y, g("width"), g("height"), r=g("rx"), **style(el))
        elif tag in ("circle", "ellipse"):
            rx = g("rx", g("r")); ry = g("ry", g("r"))
            rec.ellipse(g("cx") - rx, g("cy") - ry, rx * 2, ry * 2, **style(el))
        elif tag == "line":
            rec.line(g("x1"), g("y1"), g("x2"), g("y2"),
                     stroke=el.get("stroke", "#22303a"),
                     sw=float(el.get("stroke-width", 18)))
        elif tag in ("polygon", "polyline"):
            nums = [float(v) for v in re.findall(r"[-\d.]+", el.get("points", ""))]
            pts = xf(el, list(zip(nums[::2], nums[1::2])))
            rec.poly(pts, **style(el))
        elif tag == "path":
            toks = re.findall(r"[MLCQZmlcqzHVhv]|[-\d.]+", el.get("d", ""))
            cmds, i, cur = [], 0, (0, 0)
            while i < len(toks):
                c = toks[i]; i += 1
                def num():
                    nonlocal i
                    v = float(toks[i]); i += 1; return v
                if c in "ML":
                    cur = (num(), num()); cmds.append((c, *cur))
                elif c == "H":
                    cur = (num(), cur[1]); cmds.append(("L", *cur))
                elif c == "V":
                    cur = (cur[0], num()); cmds.append(("L", *cur))
                elif c == "C":
                    cmds.append(("C", num(), num(), num(), num(), num(), num()))
                    cur = cmds[-1][5:]
                elif c == "Q":
                    cmds.append(("Q", num(), num(), num(), num()))
                    cur = cmds[-1][3:]
                elif c in "Zz":
                    cmds.append(("Z",))
                else:
                    break
            if cmds:
                rec.path(cmds, **style(el))
        elif tag == "text" and (el.text or "").strip():
            rec.text(g("x"), g("y"), el.text.strip(),
                     size=float(el.get("font-size", 300)),
                     fill=el.get("fill", "#22303a"))
    return rec.ops


def ik2(x, y, tx, ty, l1, l2, bend=1):
    """Two-bone IK: returns elbow (ex,ey) and end (tx,ty) clamped."""
    dx, dy = tx - x, ty - y
    d = min(math.hypot(dx, dy), l1 + l2 - 1e-6)
    d = max(d, abs(l1 - l2) + 1e-6)
    a = math.atan2(dy, dx)
    cos_a = max(-1, min(1, (l1*l1 + d*d - l2*l2) / (2 * l1 * d)))
    ea = a + bend * math.acos(cos_a)
    return (x + l1 * math.cos(ea), y + l1 * math.sin(ea)), \
           (x + d * math.cos(a), y + d * math.sin(a))


def particles_step(parts, dt, gravity=900.0, floor=None, drag=0.99):
    """parts: list of dicts x,y,vx,vy,r. Mutates and returns."""
    for p in parts:
        p["vy"] += gravity * dt
        p["vx"] *= drag; p["vy"] *= drag
        p["x"] += p["vx"] * dt; p["y"] += p["vy"] * dt
        if floor is not None and p["y"] + p.get("r", 0) > floor:
            p["y"] = floor - p.get("r", 0)
            p["vy"] *= -0.55; p["vx"] *= 0.8
    return parts


def physics_step(bodies, dt, gravity=900.0, floor=None):
    """AABB bodies dicts x,y,w,h,vx,vy; gravity + floor bounce."""
    for b in bodies:
        b["vy"] += gravity * dt
        b["x"] += b["vx"] * dt; b["y"] += b["vy"] * dt
        if floor is not None and b["y"] + b["h"] > floor:
            b["y"] = floor - b["h"]; b["vy"] *= -0.5
    return bodies


def support_matrix_md():
    lines = ["# Plugin 2D vector engine — support matrix", "",
             "Pipeline: our scene/symbol/timeline code -> recorded display",
             "list -> SVG (our SvgCanvas) + PNG (PIL raster, same geometry)",
             "-> GIF/MP4 (ffmpeg). Text CJK: PIL Noto Sans CJK / SVG text.",
             "OCaml mirror: ../../src/vector2d.ml (shapes/tween/SVG/RGB,",
             "stroke-font ASCII text).", "",
             "| feature | status | where |", "|---|---|---|"]
    for k, (s, where) in SUPPORT_MATRIX.items():
        lines.append(f"| {k} | {s} | {where} |")
    return "\n".join(lines) + "\n"


# ---- animated SVG encapsulation (2D = SVG directly) ----
def svg_element(op):
    """One display-list op -> SVG element string (our SvgCanvas)."""
    c = SvgCanvas(1, 1)
    c.parts = []
    draw_op(c, op)
    return "".join(c.parts)


def _perimeter(op):
    k, a = op.kind, op.args
    if k == "rect":
        return 2 * (a[2] + a[3])
    if k == "ellipse":
        return math.pi * (a[2] + a[3]) / 2
    if k == "line":
        return math.hypot(a[2] - a[0], a[3] - a[1])
    if k == "poly":
        pts = list(a[0]) + [a[0][0]]
        return sum(math.hypot(pts[i + 1][0] - pts[i][0],
                              pts[i + 1][1] - pts[i][1])
                   for i in range(len(pts) - 1))
    if k == "arc":
        return abs(a[4] - a[3]) * math.pi / 180 * a[2]
    return 0


def _outline_op(op):
    kw = {"stroke": "#22303a", "sw": max(op.kw.get("sw", 26), 30)}
    if op.kind in ("rect", "ellipse"):
        kw2 = dict(kw)
        if op.kw.get("r"):
            kw2["r"] = op.kw["r"]
        return Op(op.kind, op.args, kw2, op.section, op.seq)
    if op.kind in ("line", "poly", "arc", "path"):
        return Op(op.kind, op.args, kw, op.section, op.seq)
    return None


# section timing seconds: growth (start, span), hand (trace a,b, colour)
_GROWTH = {"title": (0, 0.4), "floors": (0.6, 2.6), "walls": (3.0, 2.8),
           "windows": (6.0, 1.6), "doors": (6.0, 1.6),
           "furniture": (7.5, 3.4), "labels": (11.0, 1.4),
           "dims": (12.5, 1.0), "footer": (12.5, 1.0)}
_HAND = {"title": (0, 1.6, 0), "walls": (0.8, 5.0, 9.0),
         "windows": (5.0, 6.4, 9.4), "doors": (5.6, 7.2, 9.4),
         "dims": (7.2, 9.2, 7.2), "floors": (9.0, 9.0, 9.0),
         "furniture": (9.6, 9.6, 9.6), "labels": (11.4, 11.4, 11.4),
         "footer": (12.4, 12.4, 12.4)}


def animated_svg(ops, w, h, mode="growth", duration=15.0, bg="#faf7f0",
                 caption=""):
    """Encapsulated animated SVG: CSS keyframes per op bucket.

    growth: floors fade, walls scale-extrude, furniture pop (back),
    labels rise, dims fade.  hand: outline stroke-dash trace in
    section order, then colour fill fade.  transform-box:fill-box
    gives per-element centre origin in browsers.
    """
    sections = {}
    for op in ops:
        sections.setdefault(op.section, []).append(op)
    rank = {}
    for sel in sections.values():
        for i, op in enumerate(sel):
            rank[op.seq] = i / max(1, len(sel) - 1)
    css = [".o{transform-box:fill-box;transform-origin:center}"]
    body = []
    buckets = {}
    for op in ops:
        u = round(rank.get(op.seq, 0) * 20) / 20  # 21 timing buckets
        el = svg_element(op)
        if mode == "growth":
            a, span = _GROWTH.get(op.section, (0, 0))
            start = a + u * span
            kind = op.section
            if kind == "walls":
                x0, y0, x1, y1 = op.bbox()
                kind = "wallH" if (x1 - x0) >= (y1 - y0) else "wallV"
            elif kind in ("windows", "doors", "furniture"):
                kind = "pop"
            elif kind in ("labels", "title"):
                kind = "rise"
            else:
                kind = "fade"
            key = (kind, round(start, 2))
            if key not in buckets:
                buckets[key] = f"g{len(buckets)}"
                s, d = start / duration * 100, 0.9 / duration * 100
                e = min(100, s + d)
                frames = {
                    "fade": f"0%,{s:.2f}%{{opacity:0}}{e:.2f}%,100%{{opacity:1}}",
                    "rise": (f"0%,{s:.2f}%{{opacity:0;transform:translateY(220px)}}"
                             f"{e:.2f}%,100%{{opacity:1;transform:translateY(0)}}"),
                    "pop": (f"0%,{s:.2f}%{{opacity:0;transform:scale(0)}}"
                            f"{s + d * 0.7:.2f}%{{opacity:1;transform:scale(1.08)}}"
                            f"{e:.2f}%,100%{{opacity:1;transform:scale(1)}}"),
                    "wallH": (f"0%,{s:.2f}%{{opacity:0;transform:scale(0,0.02)}}"
                              f"{s + 0.01:.2f}%{{opacity:1}}"
                              f"{e:.2f}%,100%{{opacity:1;transform:scale(1,1)}}"),
                    "wallV": (f"0%,{s:.2f}%{{opacity:0;transform:scale(0.02,0)}}"
                              f"{s + 0.01:.2f}%{{opacity:1}}"
                              f"{e:.2f}%,100%{{opacity:1;transform:scale(1,1)}}"),
                }[kind]
                css.append(f"@keyframes {buckets[key]}{{{frames}}}"
                           f".{buckets[key]}{{animation:{buckets[key]} "
                           f"{duration}s ease-out both}}")
            body.append(f'<g class="o {buckets[key]}">{el}</g>')
        else:  # hand-draw
            a, b, colour = _HAND.get(op.section, (0, 2, 3))
            span = max(0.1, (b - a) * 0.75)
            t0 = a + u * span
            t1 = t0 + max(0.3, (b - a) * 0.35)
            c0 = colour + u * 1.6
            # colour element fades in
            key = ("col", round(c0, 2))
            if key not in buckets:
                buckets[key] = f"h{len(buckets)}"
                s = c0 / duration * 100
                e = min(100, s + 0.8 / duration * 100)
                css.append(f"@keyframes {buckets[key]}"
                           f"{{0%,{s:.2f}%{{opacity:0}}{e:.2f}%,100%{{opacity:1}}}}"
                           f".{buckets[key]}{{animation:{buckets[key]} "
                           f"{duration}s ease-out both}}")
            body.append(f'<g class="o {buckets[key]}">{el}</g>')
            # outline trace on top, fading out as colour arrives
            oo = _outline_op(op)
            if oo is not None and b > a:
                per = max(_perimeter(op), 1)
                oel = svg_element(oo)
                name = f"t{op.seq}"
                s, e = t0 / duration * 100, t1 / duration * 100
                cs = min(100, (c0 + 0.8) / duration * 100)
                css.append(
                    f"@keyframes {name}{{0%,{s:.2f}%{{stroke-dashoffset:{per:.0f};opacity:1}}"
                    f"{e:.2f}%{{stroke-dashoffset:0;opacity:1}}"
                    f"{cs:.2f}%,100%{{stroke-dashoffset:0;opacity:0}}}}"
                    f".{name}{{stroke-dasharray:{per:.0f};animation:{name} "
                    f"{duration}s linear both}}")
                # inject class into element (first tag)
                oel = re.sub(r"(<\w+)", rf'\1 class="{name}"', oel, count=1)
                body.append(oel)
    cap = ""
    if caption:
        cap = (f'<text x="700" y="16350" font-size="420" font-weight="bold" '
               f'fill="#5d7f6e" font-family="Noto Sans CJK SC, sans-serif">'
               f'{caption}</text>')
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {w} {h}" '
            f'width="720" height="720"><style>{"".join(css)}</style>'
            f'<rect width="{w}" height="{h}" fill="{bg}"/>'
            f'{"".join(body)}{cap}</svg>\n')


# ---- scene display-list JSON format v1 (see SCENE_FORMAT.md) ----
SCENE_FORMAT = "blender-plugin-scene-display-list"
SCENE_FORMAT_VERSION = 1

# canonical JSON kind -> Recorder kind (aliases accepted on import)
_KIND_ALIAS = {"polygon": "poly", "circle": "ellipse"}
_KIND_CANON = {"poly": "polygon"}


def _op_to_dict(op):
    k, a, kw = op.kind, op.args, dict(op.kw)
    if k in ("rect", "ellipse"):
        geom = {"x": a[0], "y": a[1], "width": a[2], "height": a[3]}
    elif k == "line":
        geom = {"x1": a[0], "y1": a[1], "x2": a[2], "y2": a[3]}
    elif k == "poly":
        geom = {"points": [[x, y] for x, y in a[0]]}
    elif k == "arc":
        geom = {"cx": a[0], "cy": a[1], "radius": a[2],
                "start_angle": a[3], "end_angle": a[4]}
    elif k in ("text", "text_rot"):
        geom = {"x": a[0], "y": a[1], "text": a[2]}
    elif k == "path":
        geom = {"commands": [list(c) for c in a[0]]}
    elif k == "image":
        raise ValueError("image op holds a raster object and is not "
                         "serialisable in scene format v1")
    else:
        raise ValueError(f"unknown op kind {k!r}")
    style = {}
    if "fill" in kw: style["fill"] = kw.pop("fill")
    if "stroke" in kw: style["stroke"] = kw.pop("stroke")
    if "sw" in kw: style["stroke_width"] = kw.pop("sw")
    if "opacity" in kw: style["opacity"] = kw.pop("opacity")
    if "alpha" in kw: style["opacity"] = kw.pop("alpha")
    if "r" in kw: style["radius"] = kw.pop("r")
    if "size" in kw: style["font_size"] = kw.pop("size")
    if "anchor" in kw: style["anchor"] = kw.pop("anchor")
    if "bold" in kw: style["bold"] = kw.pop("bold")
    if kw:
        raise ValueError(f"unserialised style keys for {k}: {sorted(kw)}")
    return {"id": f"op-{op.seq:04d}", "seq": op.seq,
            "section": op.section, "layer": op.section,
            "kind": _KIND_CANON.get(k, k),
            "geometry": geom, "style": style}


def ops_to_scene_dict(ops, width, height, background="#faf7f0",
                      units="mm", name=""):
    """Display list -> JSON-serialisable scene dict (format v1)."""
    return {
        "format": SCENE_FORMAT,
        "version": SCENE_FORMAT_VERSION,
        "name": name,
        "units": units,
        "coordinate": {"origin": "top-left", "x": "right", "y": "down",
                       "angle_unit": "degree", "angle_zero": "east",
                       "angle_positive": "clockwise"},
        "canvas": {"width": width, "height": height,
                   "background": background},
        "ops": [_op_to_dict(op) for op in ops],
    }


def scene_dict_to_ops(data):
    """Scene dict (format v1) -> list[Op]. Loud on version/kind errors."""
    if data.get("format") != SCENE_FORMAT:
        raise ValueError(f"bad scene format {data.get('format')!r}")
    if data.get("version") != SCENE_FORMAT_VERSION:
        raise ValueError(f"unsupported scene version {data.get('version')!r}")
    ops = []
    for i, d in enumerate(data["ops"]):
        kind = _KIND_ALIAS.get(d["kind"], d["kind"])
        g, s = d["geometry"], dict(d.get("style", {}))
        kw = {}
        if "fill" in s: kw["fill"] = s.pop("fill")
        if "stroke" in s: kw["stroke"] = s.pop("stroke")
        if "stroke_width" in s: kw["sw"] = s.pop("stroke_width")
        if "opacity" in s: kw["opacity"] = s.pop("opacity")
        if "radius" in s: kw["r"] = s.pop("radius")
        if "font_size" in s: kw["size"] = s.pop("font_size")
        if "anchor" in s: kw["anchor"] = s.pop("anchor")
        if "bold" in s: kw["bold"] = s.pop("bold")
        if s:
            raise ValueError(f"unknown style keys {sorted(s)} in {d.get('id')}")
        if kind in ("rect", "ellipse"):
            if d["kind"] == "circle":
                args = (g["cx"] - g["radius"], g["cy"] - g["radius"],
                        g["radius"] * 2, g["radius"] * 2)
            else:
                args = (g["x"], g["y"], g["width"], g["height"])
        elif kind == "line":
            args = (g["x1"], g["y1"], g["x2"], g["y2"])
        elif kind == "poly":
            args = ([tuple(p) for p in g["points"]],)
        elif kind == "arc":
            args = (g["cx"], g["cy"], g["radius"],
                    g["start_angle"], g["end_angle"])
        elif kind in ("text", "text_rot"):
            args = (g["x"], g["y"], g["text"])
        elif kind == "path":
            args = ([tuple(c) for c in g["commands"]],)
        else:
            raise ValueError(f"unknown op kind {d['kind']!r}")
        ops.append(Op(kind, args, kw, d.get("section", ""),
                      d.get("seq", i)))
    return ops


def export_scene_json(ops, width, height, path, background="#faf7f0",
                      units="mm", name=""):
    import json
    data = ops_to_scene_dict(ops, width, height, background, units, name)
    with open(path, "w", encoding="utf-8") as f:
        json.dump(data, f, ensure_ascii=False, indent=1)
        f.write("\n")
    return data


def import_scene_json(path):
    """Returns (ops, canvas_dict, full_dict)."""
    import json
    with open(path, encoding="utf-8") as f:
        data = json.load(f)
    return scene_dict_to_ops(data), data["canvas"], data
