"""一笔一划画全彩户型图: stroke-by-stroke full-colour HQ floorplan.

Every element of the floorplan_hq160 scene (673 display-list ops) is
drawn one stroke at a time, pen tip following the current stroke:

  walls (thick centreline strokes, full wall thickness)
  -> windows -> doors (gap, leaf, swing arc)
  -> furniture outlines (sketch trace, no fill yet)
  -> flooring (colour wash per room + plank/tile lines traced)
  -> furniture colour fill fade (brush sweep, outlines fade out)
  -> room labels -> dimensions -> title/footer

Final frame = the full-colour HQ plan, identical layout/geometry to
floorplan_hq160 (same scene ops, original z-order, pen gone).

One schedule drives both deliverables:
  * floorplan_stroke.svg  animated SVG, CSS keyframes: stroke-dash
    trace per element + colour opacity fade + pen transform track.
  * floorplan_stroke.mp4/.gif  PIL raster frames of the same schedule
    (same geometry), ffmpeg encode.  Honest pipeline: scene/symbols/
    schedule are our plugin code, SVG emitted by our SvgCanvas,
    raster by PIL, encode by ffmpeg.
"""
import math
import os
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from gen_floorplan_hq import scene, W, H, SCALE_RATIO
from vector_engine import Recorder, Op, replay_pil, svg_element
from furniture_assets import WALL, INK, GREEN_D

HERE = os.path.dirname(os.path.abspath(__file__))
FPS = 12
SIZE = 720
SCALE = SIZE / W
BG = "#faf7f0"
SCALE_ANIM_S = 3.0      # opening: scale ratio/bar calibration first
UNDERLAY_OPACITY = 0.5  # then base plan at 50% under tracing strokes
_underlay = [None]

def underlay_image(ops):
    """Base plan image (greyscale final plan) for tracing underlay."""
    if _underlay[0] is None:
        from PIL import Image
        img = replay_pil(ops, W, H, SCALE, bg=BG)
        grey = img.convert("L").convert("RGB")
        bg = Image.new("RGB", grey.size, (250, 247, 240))
        _underlay[0] = Image.blend(grey, bg, 0.30)
        _underlay[0].save(os.path.join(HERE, "floorplan_base_underlay.png"))
    return _underlay[0]

def scale_frame(t):
    """Opening calibration: ratio options cycle, 1:50 locks,
    scale bar segments fill (each 1m true), dimension true mm."""
    from PIL import Image, ImageDraw, ImageFont
    img = Image.new("RGB", (SIZE, int(H * SCALE)), (250, 247, 240))
    d = ImageDraw.Draw(img)
    fp = "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc"
    fb = "/usr/share/fonts/opentype/noto/NotoSansCJK-Bold.ttc"
    F = lambda sz, bold=False: ImageFont.truetype(fb if bold else fp, sz)
    d.text((60, 90), "比例校准", font=F(44, True), fill=(34, 48, 58))
    d.text((60, 150), "尺寸真值 mm", font=F(24), fill=(90, 105, 100))
    ratios = [100, 75, SCALE_RATIO]
    sel = 0 if t < 1.0 else 1 if t < 2.0 else 2
    for i, r in enumerate(ratios):
        x = 60 + i * 210
        on = i == sel
        d.rounded_rectangle([x, 230, x + 180, 310], 14,
                            fill=(31, 42, 51) if on else (255, 255, 255),
                            outline=(31, 42, 51), width=3)
        d.text((x + 90, 270), f"1:{r}", font=F(36, True),
               fill=(255, 255, 255) if on else (34, 48, 58), anchor="mm")
    if t >= 2.0:
        d.text((640, 270), "✓", font=F(44, True), fill=(46, 125, 50),
               anchor="mm")
    # scale bar: 3 segments, each 1m true (1000mm), fill in sequence
    bx, by, seg = 90, 420, 180
    for i in range(3):
        f = clamp((t - 0.4 - i * 0.7) / 0.7, 0, 1)
        d.rectangle([bx + i * seg, by, bx + (i + 1) * seg, by + 34],
                    outline=(34, 48, 58), width=3)
        if f > 0:
            d.rectangle([bx + i * seg, by, bx + (i + f) * seg, by + 34],
                        fill=(34, 48, 58) if i % 2 == 0 else (255, 255, 255))
        d.text((bx + i * seg, by - 18), str(i), font=F(24),
               fill=(34, 48, 58), anchor="mm")
    d.text((bx + 3 * seg, by - 18), "3 m", font=F(24),
           fill=(34, 48, 58), anchor="mm")
    d.text((bx, by + 60), f"比例尺 1:{SCALE_RATIO} · 每格 1000mm",
           font=F(26), fill=(34, 48, 58))
    # dimension line grows to full plan width, true mm label
    f = clamp(t / 2.6, 0, 1)
    x1, x2, y = 60, 60 + 600 * f, 580
    d.line([60, y, x2, y], fill=(107, 122, 118), width=3)
    for x in (60, x2):
        d.line([x - 10, y + 10, x + 10, y - 10], fill=(107, 122, 118), width=3)
    d.text(((60 + x2) / 2, y - 30), f"{int(14400 * f)} mm",
           font=F(28, True), fill=(67, 82, 78), anchor="mm")
    return img


def clamp(v, a, b):
    return max(a, min(b, v))


# ---------------------------------------------------------------- geometry
def trace_geom(op):
    """(kind, perimeter, start_point, end_point) for the trace stroke.

    kind: wall (thick centreline) / outline (rect/ellipse/poly) /
    line / arc / wash (floor rect colour) / text (fade only).
    """
    k, a = op.kind, op.args
    if k in ("text", "text_rot"):
        return "text", 0.0, (a[0], a[1]), (a[0], a[1])
    if op.section == "walls" and k == "rect":
        x, y, w, h = a
        if w >= h:
            return "wall", w, (x, y + h / 2), (x + w, y + h / 2)
        return "wall", h, (x + w / 2, y), (x + w / 2, y + h)
    if op.section == "floors" and k == "rect":
        x, y, w, h = a
        return "wash", w, (x, y + h / 2), (x + w, y + h / 2)
    if k == "rect":
        x, y, w, h = a
        return "outline", 2 * (w + h), (x, y), (x, y)
    if k == "ellipse":
        x, y, w, h = a
        rx, ry = w / 2, h / 2
        per = math.pi * (3 * (rx + ry)
                         - math.sqrt((3 * rx + ry) * (rx + 3 * ry)))
        return "outline", per, (x + w, y + h / 2), (x + w, y + h / 2)
    if k == "line":
        return "line", math.hypot(a[2] - a[0], a[3] - a[1]), \
            (a[0], a[1]), (a[2], a[3])
    if k == "arc":
        cx, cy, r, a0, a1 = a
        return "arc", abs(a1 - a0) * math.pi / 180 * r, \
            (cx + r * math.cos(math.radians(a0)),
             cy + r * math.sin(math.radians(a0))), \
            (cx + r * math.cos(math.radians(a1)),
             cy + r * math.sin(math.radians(a1)))
    if k == "poly":
        pts = list(a[0]) + [a[0][0]]
        per = sum(math.hypot(pts[i + 1][0] - pts[i][0],
                             pts[i + 1][1] - pts[i][1])
                  for i in range(len(pts) - 1))
        return "outline", per, pts[0], pts[0]
    return "text", 0.0, op.center(), op.center()


def point_at(op, p):
    """Pen position at fraction p of the trace stroke."""
    kind, _, start, end = trace_geom(op)
    k, a = op.kind, op.args
    if kind in ("wall", "line", "wash"):
        return (start[0] + (end[0] - start[0]) * p,
                start[1] + (end[1] - start[1]) * p)
    if k == "rect":
        x, y, w, h = a
        pts = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
        return polyline_at(pts, p)
    if k == "ellipse":
        x, y, w, h = a
        ang = math.radians(360 * p)
        return (x + w / 2 + w / 2 * math.cos(ang),
                y + h / 2 + h / 2 * math.sin(ang))
    if k == "arc":
        cx, cy, r, a0, a1 = a
        ang = math.radians(a0 + (a1 - a0) * p)
        return (cx + r * math.cos(ang), cy + r * math.sin(ang))
    if k == "poly":
        return polyline_at(list(a[0]) + [a[0][0]], p)
    return op.center()


def polyline_at(pts, p):
    segs = [(pts[i], pts[i + 1]) for i in range(len(pts) - 1)]
    total = sum(math.hypot(b[0] - a[0], b[1] - a[1]) for a, b in segs)
    budget = total * p
    for a, b in segs:
        ln = math.hypot(b[0] - a[0], b[1] - a[1])
        if budget <= ln:
            f = budget / ln if ln else 0
            return (a[0] + (b[0] - a[0]) * f, a[1] + (b[1] - a[1]) * f)
        budget -= ln
    return pts[-1]


def partial_segments(pts, p, ink):
    segs = [(pts[i], pts[i + 1]) for i in range(len(pts) - 1)]
    total = sum(math.hypot(b[0] - a[0], b[1] - a[1]) for a, b in segs)
    budget, out = total * p, []
    for a, b in segs:
        if budget <= 0:
            break
        ln = math.hypot(b[0] - a[0], b[1] - a[1])
        f = min(1.0, budget / ln) if ln else 1.0
        out.append(Op("line", (a[0], a[1],
                               a[0] + (b[0] - a[0]) * f,
                               a[1] + (b[1] - a[1]) * f), ink, "", 0))
        budget -= ln
    return out


def trace_colour(op):
    if op.section == "walls":
        return op.kw.get("fill", WALL)  # wall-type colour sync
    if op.section == "floors":
        return "#b49b78"
    if op.section == "dims":
        return "#6b7a76"
    return INK


def partial_trace_ops(op, p):
    """PIL ops for the trace stroke drawn up to fraction p."""
    kind, _, start, end = trace_geom(op)
    k, a = op.kind, op.args
    col = trace_colour(op)
    if kind == "wall":
        x, y, w, h = a
        sw = h if w >= h else w
        ex, ey = point_at(op, p)
        return [Op("line", (start[0], start[1], ex, ey),
                   {"stroke": col, "sw": sw}, "", 0)]
    if kind == "line":
        ex, ey = point_at(op, p)
        return [Op("line", (start[0], start[1], ex, ey),
                   {"stroke": col, "sw": max(op.kw.get("sw", 20), 26)},
                   "", 0)]
    if kind == "arc":
        cx, cy, r, a0, a1 = a
        return [Op("arc", (cx, cy, r, a0, a0 + (a1 - a0) * p),
                   {"stroke": col, "sw": 30}, "", 0)]
    ink = {"stroke": col, "sw": 30}
    if k == "rect":
        x, y, w, h = a
        pts = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
        return partial_segments(pts, p, ink)
    if k == "ellipse":
        x, y, w, h = a
        n = 64
        pts = [(x + w / 2 + w / 2 * math.cos(math.radians(360 * i / n)),
                y + h / 2 + h / 2 * math.sin(math.radians(360 * i / n)))
               for i in range(n + 1)]
        return partial_segments(pts, p, ink)
    if k == "poly":
        return partial_segments(list(a[0]) + [a[0][0]], p, ink)
    return []


def trace_svg_element(op):
    """SVG element for the full trace stroke (dash-animated)."""
    kind, per, start, end = trace_geom(op)
    k, a = op.kind, op.args
    col = trace_colour(op)
    if kind == "wall":
        x, y, w, h = a
        sw = h if w >= h else w
        el = Op("line", (start[0], start[1], end[0], end[1]),
                {"stroke": col, "sw": sw}, "", 0)
    elif kind == "line":
        el = Op("line", a, {"stroke": col,
                            "sw": max(op.kw.get("sw", 20), 26)}, "", 0)
    elif kind == "arc":
        el = Op("arc", a, {"stroke": col, "sw": 30}, "", 0)
    elif k == "rect":
        kw = {"stroke": col, "sw": 30}
        if op.kw.get("r"):
            kw["r"] = op.kw["r"]
        el = Op("rect", a, kw, "", 0)
    elif k == "ellipse":
        el = Op("ellipse", a, {"stroke": col, "sw": 26}, "", 0)
    elif k == "poly":
        el = Op("poly", a, {"stroke": col, "sw": 30}, "", 0)
    else:
        return None, per
    return svg_element(el), per


# ---------------------------------------------------------------- schedule
# phase order: (section, mode) mode trace = trace then colour in;
# outline = trace now, colour in the later colour phase;
# wash = floors (rect wash + line trace, colour in at once)
PHASES = [("walls", "trace"), ("windows", "trace"), ("doors", "trace"),
          ("furniture", "outline"), ("floors", "wash"),
          ("furniture", "colour"), ("labels", "trace"),
          ("dims", "trace"), ("title", "trace"), ("footer", "trace")]

SPEED = {  # trace duration = clamp(perimeter/speed, lo, hi) seconds
    "walls": (20000, 0.10, 0.70), "windows": (40000, 0.02, 0.09),
    "doors": (20000, 0.04, 0.16), "furniture": (70000, 0.018, 0.11),
    "floors": (140000, 0.010, 0.030), "labels": (30000, 0.05, 0.14),
    "dims": (30000, 0.02, 0.10), "title": (20000, 0.05, 0.20),
    "footer": (20000, 0.04, 0.16),
}


class Sched:
    def __init__(self, ops):
        self.ops = ops
        self.timing = {}      # seq -> [trace_a, trace_b, colour_a, colour_b]
        self.pen = []         # (t, x, y) pen-tip keyframes
        self.phase_span = {}
        t = 0.15
        pen_pos = None
        for section, mode in PHASES:
            start_t = t
            sel = [o for o in ops if o.section == section]
            for op in sel:
                kind, per, p_start, p_end = trace_geom(op)
                if mode == "colour":
                    # brush sweep: colour fade, pen dabs at centre
                    cx, cy = op.center()
                    t = self._travel(t, pen_pos, (cx, cy))
                    self.pen.append((t, cx, cy))
                    pen_pos = (cx, cy)
                    rec = self.timing[op.seq]
                    rec[2], rec[3] = t, t + 0.35
                    t += 0.016
                    continue
                if kind == "text":
                    t = self._travel(t, pen_pos, p_start)
                    self.pen.append((t, p_start[0], p_start[1]))
                    pen_pos = p_start
                    slot = 0.07 if section in ("labels", "dims") else 0.09
                    self.timing[op.seq] = [None, None, t, t + 0.22]
                    t += slot
                    continue
                if kind == "wash":
                    t = self._travel(t, pen_pos, p_start)
                    self.pen.append((t, p_start[0], p_start[1]))
                    self.pen.append((t + 0.16, p_end[0], p_end[1]))
                    pen_pos = p_end
                    self.timing[op.seq] = [None, None, t, t + 0.30]
                    t += 0.17
                    continue
                speed, lo, hi = SPEED[section]
                dur = clamp(per / speed, lo, hi)
                t = self._travel(t, pen_pos, p_start)
                self.pen.append((t, p_start[0], p_start[1]))
                self.pen.append((t + dur, p_end[0], p_end[1]))
                pen_pos = p_end
                if mode == "outline":
                    self.timing[op.seq] = [t, t + dur, None, None]
                else:
                    self.timing[op.seq] = [t, t + dur, t + dur,
                                           t + dur + 0.14]
                t += dur
            self.phase_span[(section, mode)] = (start_t, t)
        self.draw_end = t + 0.4
        self.duration = self.draw_end + 0.6

    def _travel(self, t, pen_pos, target):
        if pen_pos is None:
            return t
        dist = math.hypot(target[0] - pen_pos[0], target[1] - pen_pos[1])
        gap = clamp(dist / 400000, 0.002, 0.02)
        # pen lifts and moves to the next stroke start during the gap
        return t + gap

    def pen_at(self, t):
        keys = self.pen
        if t <= keys[0][0]:
            return keys[0][1], keys[0][2]
        for i in range(1, len(keys)):
            if t <= keys[i][0]:
                t0, x0, y0 = keys[i - 1]
                t1, x1, y1 = keys[i]
                f = (t - t0) / (t1 - t0) if t1 > t0 else 1.0
                return x0 + (x1 - x0) * f, y0 + (y1 - y0) * f
        return keys[-1][1], keys[-1][2]

    def pen_alpha(self, t):
        if t < 0.10:
            return t / 0.10
        if t > self.draw_end - 0.45:
            return clamp((self.draw_end - t) / 0.45, 0.0, 1.0)
        return 1.0


def ramp(t, a, b):
    if a is None:
        return 0.0
    return clamp((t - a) / (b - a), 0.0, 1.0) if b > a else float(t >= a)


# ---------------------------------------------------------------- SVG
def build_svg(ops, sched):
    dur = sched.duration
    pct = lambda t: clamp(t / dur * 100, 0, 100)
    css = [".pen{animation:penmove %.2fs linear both}" % dur]
    # pen track (dedupe identical times, keep last)
    keys = []
    for t, x, y in sched.pen:
        if keys and abs(keys[-1][0] - t) < 1e-9:
            keys[-1] = (t, x, y)
        else:
            keys.append((t, x, y))
    frames = ["0%%{transform:translate(%.0fpx,%.0fpx);opacity:0}"
              % (keys[0][1], keys[0][2])]
    for t, x, y in keys:
        frames.append("%.3f%%{transform:translate(%.0fpx,%.0fpx);opacity:1}"
                      % (pct(t), x, y))
    frames.append("%.3f%%{transform:translate(%.0fpx,%.0fpx);opacity:0}"
                  % (pct(sched.draw_end), keys[-1][1], keys[-1][2]))
    frames.append("100%%{transform:translate(%.0fpx,%.0fpx);opacity:0}"
                  % (keys[-1][1], keys[-1][2]))
    css.append("@keyframes penmove{%s}" % "".join(frames))

    body, traces = [], []
    for op in ops:
        ta, tb, ca, cb = sched.timing[op.seq]
        name = "c%d" % op.seq
        css.append(
            "@keyframes %s{0%%,%.3f%%{opacity:0}%.3f%%,100%%{opacity:1}}"
            ".%s{animation:%s %.2fs linear both}"
            % (name, pct(ca), pct(cb), name, name, dur))
        body.append('<g class="%s">%s</g>' % (name, svg_element(op)))
        if ta is not None:
            el, per = trace_svg_element(op)
            if el is None:
                continue
            tname = "t%d" % op.seq
            fade_out = cb + 0.06
            css.append(
                "@keyframes %s{0%%,%.3f%%{stroke-dashoffset:%.0f;opacity:0}"
                "%.3f%%{stroke-dashoffset:%.0f;opacity:1}"
                "%.3f%%{stroke-dashoffset:0;opacity:1}"
                "%.3f%%{stroke-dashoffset:0;opacity:1}"
                "%.3f%%,100%%{stroke-dashoffset:0;opacity:0}}"
                ".%s{stroke-dasharray:%.0f;animation:%s %.2fs linear both}"
                % (tname, pct(ta), per, pct(ta + 0.01), per, pct(tb),
                   pct(cb), pct(fade_out), tname, per, tname, dur))
            import re
            el = re.sub(r"(<\w+)", r'\1 class="%s"' % tname, el, count=1)
            traces.append(el)
    pen = ('<g class="pen">'
           '<polygon points="0,0 300,-210 200,-380" fill="#e8c39a" '
           'stroke="#22303a" stroke-width="22"/>'
           '<polygon points="300,-210 1020,-930 1220,-730 200,-380" '
           'fill="#e8913a" stroke="#22303a" stroke-width="22"/>'
           '<polygon points="1020,-930 1150,-1060 1350,-860 1220,-730" '
           'fill="#e8b4b8" stroke="#22303a" stroke-width="22"/>'
           '<circle cx="0" cy="0" r="55" fill="#c0392b"/></g>')
    underlay = ('<image href="floorplan_base_underlay.png" x="0" y="0" '
                'width="%d" height="%d" opacity="0.5"/>' % (W, H))
    scalebar = ('<g font-family="Noto Sans CJK SC, sans-serif">'
                '<text x="500" y="15600" font-size="340" font-weight="bold">'
                '比例 1:%d · 每格 1000mm</text></g>' % SCALE_RATIO)
    return ('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" '
            'width="720" height="712"><style>%s</style>'
            '<rect width="%d" height="%d" fill="%s"/>%s%s%s%s%s</svg>\n'
            % (W, H, "".join(css), W, H, BG, underlay,
               "".join(body), "".join(traces), scalebar, pen))


# ---------------------------------------------------------------- PIL frames
def pen_ops(x, y):
    def P(dx, dy):
        return (x + dx, y + dy)
    return [
        Op("poly", [[P(0, 0), P(300, -210), P(200, -380)]],
           {"fill": "#e8c39a", "stroke": INK, "sw": 22}, "", 0),
        Op("poly", [[P(300, -210), P(1020, -930), P(1220, -730),
                     P(200, -380)]],
           {"fill": "#e8913a", "stroke": INK, "sw": 22}, "", 0),
        Op("poly", [[P(1020, -930), P(1150, -1060), P(1350, -860),
                     P(1220, -730)]],
           {"fill": "#e8b4b8", "stroke": INK, "sw": 22}, "", 0),
        Op("ellipse", (x - 55, y - 55, 110, 110),
           {"fill": "#c0392b"}, "", 0),
    ]


def frame(ops, sched, t):
    if t < SCALE_ANIM_S:
        return scale_frame(t)
    t = t - SCALE_ANIM_S
    out, alpha = [], {}

    def add(op, a):
        if a > 0:
            out.append(op)
            alpha[id(op)] = a

    for op in ops:                      # final ops, original z-order
        ta, tb, ca, cb = sched.timing[op.seq]
        add(op, ramp(t, ca, cb))
    for op in ops:                      # trace overlays on top
        ta, tb, ca, cb = sched.timing[op.seq]
        if ta is None or t < ta or t > cb + 0.06:
            continue
        p = ramp(t, ta, tb)
        a = 1.0 - ramp(t, cb, cb + 0.06)
        for to in partial_trace_ops(op, max(p, 0.001)):
            add(to, a)
    pa = sched.pen_alpha(t)
    if pa > 0:
        px, py = sched.pen_at(t)
        for po in pen_ops(px, py):
            add(po, pa)
    # tracing: base plan image at 50% opacity under the strokes,
    # fading in after scale calibration, out on the final hold
    from PIL import Image
    ua = UNDERLAY_OPACITY * clamp(t / 0.5, 0, 1) * \
        (1.0 - clamp((t - sched.draw_end + 0.2) / 0.8, 0, 1))
    under = underlay_image(ops)
    bg_img = Image.blend(Image.new("RGB", under.size, (250, 247, 240)),
                         under, ua)
    return replay_pil(out, W, H, SCALE, bg=BG, bg_image=bg_img,
                      alpha_fn=lambda o: alpha.get(id(o), 1.0))


def main():
    rec = Recorder()
    scene(rec, mark=rec.mark)
    ops = rec.ops
    sched = Sched(ops)
    print("ops", len(ops), "scale %.1fs draw_end %.1fs duration %.1fs"
          % (SCALE_ANIM_S, sched.draw_end,
             SCALE_ANIM_S + sched.draw_end + 1.2))
    for (section, mode), (a, b) in sched.phase_span.items():
        print("  %-10s %-8s %5.1f -> %5.1f" % (section, mode, a, b))

    svg = build_svg(ops, sched)
    svg_path = os.path.join(HERE, "floorplan_stroke.svg")
    with open(svg_path, "w", encoding="utf-8") as f:
        f.write(svg)
    print(svg_path, len(svg))

    underlay_image(ops)
    frames_dir = os.path.join(HERE, "floorplan_stroke_frames")
    os.makedirs(frames_dir, exist_ok=True)
    total = SCALE_ANIM_S + sched.draw_end + 1.2  # scale, trace, hold
    n = int(total * FPS) + 1
    for i in range(n):
        img = frame(ops, sched, i / FPS)
        img.save(os.path.join(frames_dir, "f%03d.png" % i))
    print("frames", n)
    mp4 = os.path.join(HERE, "floorplan_stroke.mp4")
    gif = os.path.join(HERE, "floorplan_stroke.gif")
    subprocess.run(["ffmpeg", "-y", "-framerate", str(FPS), "-i",
                    os.path.join(frames_dir, "f%03d.png"),
                    "-vf", "pad=720:712:0:0:color=0xfaf7f0",
                    "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", "20",
                    mp4], check=True, capture_output=True)
    subprocess.run(["ffmpeg", "-y", "-framerate", str(FPS), "-i",
                    os.path.join(frames_dir, "f%03d.png"),
                    "-vf", "fps=8,scale=480:474:flags=lanczos,"
                           "split[s0][s1];[s0]palettegen[p];"
                           "[s1][p]paletteuse",
                    gif], check=True, capture_output=True)
    for p in (mp4, gif):
        print(p, os.path.getsize(p))


if __name__ == "__main__":
    main()
