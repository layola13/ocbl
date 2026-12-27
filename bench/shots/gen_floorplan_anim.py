"""Floorplan animations from HQ scene via plugin 2D vector engine.

Growth (生长): floors fade room-by-room -> walls extrude (thickness
+ length) -> windows/doors pop -> furniture pop-in (back easing) ->
labels fade/rise -> dimensions/footer.
Hand-draw (手绘): pencil traces wall outlines -> windows/doors ->
dimensions, then colour fills fade in, labels last.
Pipeline: our scene/display-list (vector_engine Recorder) -> PIL
raster frames (same geometry) -> ffmpeg MP4/GIF. 15 s, 12 fps,
720x720.
"""
import math
import os
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from gen_floorplan_hq import scene, W, H
from vector_engine import Recorder, Op, replay_pil, transform_op, ease
from furniture_assets import WALL, INK

FPS, DUR, SIZE = 12, 15, 720
SCALE = SIZE / W
HERE = os.path.dirname(os.path.abspath(__file__))


def load_ops():
    rec = Recorder()
    scene(rec, mark=rec.mark)
    return rec.ops


def clamp01(t):
    return max(0.0, min(1.0, t))


def window(t, a, b):
    return clamp01((t - a) / (b - a)) if b > a else (1.0 if t >= a else 0.0)


def stagger(ops, section):
    sel = [o for o in ops if o.section == section]
    return {o.seq: i / max(1, len(sel) - 1) for i, o in enumerate(sel)}


def caption(text):
    return Op("text", (700, 16350, text),
              {"size": 420, "fill": "#5d7f6e", "anchor": "left", "bold": True},
              "caption", 10 ** 9)


def growth_frame(ops, stag, t):
    out = []
    phase = "户型生长"
    for op in ops:
        s = op.section
        u = stag.get(s, {}).get(op.seq, 0.0)
        cx, cy = op.center()
        if s == "title":
            p = ease("ease-out", window(t, 0, 1.2))
            if p > 0:
                out.append((transform_op(op, cx, cy, dy=(1 - p) * -160), p))
        elif s == "floors":
            phase = "地面铺装" if t < 4 else phase
            p = ease("ease-out", window(t, 0.6 + u * 2.6, 1.6 + u * 2.6))
            if p > 0:
                k = 0.94 + 0.06 * p
                out.append((transform_op(op, cx, cy, sx=k, sy=k), p))
        elif s == "walls":
            phase = "墙体生长" if 3 <= t < 7 else phase
            p = ease("ease-in-out", window(t, 3.0 + u * 2.8, 4.4 + u * 2.8))
            if p <= 0:
                continue
            x0, y0, x1, y1 = op.bbox()
            if (x1 - x0) >= (y1 - y0):      # horizontal wall: length+thickness
                out.append((transform_op(op, cx, cy, sx=max(p, 0.001),
                                         sy=max(p, 0.02)), 1.0))
            else:
                out.append((transform_op(op, cx, cy, sx=max(p, 0.02),
                                         sy=max(p, 0.001)), 1.0))
        elif s in ("windows", "doors"):
            phase = "门窗落位" if 6 <= t < 8.5 else phase
            p = ease("back", window(t, 6.0 + u * 1.6, 6.9 + u * 1.6))
            if p > 0:
                k = max(p, 0.001)
                out.append((transform_op(op, cx, cy, sx=k, sy=k), min(1.0, p + 0.2)))
        elif s == "furniture":
            phase = "家具入场" if 7.5 <= t < 12 else phase
            p = ease("back", window(t, 7.5 + u * 3.4, 8.4 + u * 3.4))
            if p > 0:
                k = max(p, 0.001)
                out.append((transform_op(op, cx, cy, sx=k, sy=k), min(1.0, p + 0.2)))
        elif s == "labels":
            phase = "房间标注" if 11 <= t < 13.5 else phase
            p = ease("ease-out", window(t, 11.0 + u * 1.4, 12.0 + u * 1.4))
            if p > 0:
                out.append((transform_op(op, cx, cy, dy=(1 - p) * 220), p))
        elif s in ("dims", "footer"):
            phase = "尺寸标注" if t >= 12.5 else phase
            p = ease("ease-out", window(t, 12.5 + u * 1.0, 13.5 + u * 1.0))
            if p > 0:
                out.append((op, p))
    if t >= 14.4:
        phase = "南向四居 · 160㎡"
    out.append((caption(phase), 1.0))
    alpha = {id(o): a for o, a in out}
    return replay_pil([o for o, _ in out], W, H, SCALE,
                      alpha_fn=lambda o: alpha.get(id(o), 1.0))


def outline_ops(op, p):
    """Partial outline trace of an op at progress p -> (ops, end_point)."""
    k, a = op.kind, op.args
    sw = max(op.kw.get("sw", 26), 30)
    ink = {"stroke": INK, "sw": sw}
    if k == "rect":
        x, y, w, h = a
        pts = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
        return partial_polyline(pts, p, ink)
    if k == "line":
        x1, y1, x2, y2 = a
        ex, ey = x1 + (x2 - x1) * p, y1 + (y2 - y1) * p
        return [Op("line", (x1, y1, ex, ey), ink, op.section, op.seq)], (ex, ey)
    if k == "ellipse":
        x, y, w, h = a
        cx, cy, r = x + w / 2, y + h / 2, max(w, h) / 2
        end = -90 + 360 * p
        ex = cx + (w / 2) * math.cos(math.radians(end))
        ey = cy + (h / 2) * math.sin(math.radians(end))
        return [Op("arc", (cx, cy, r, -90, end), ink, op.section, op.seq)], (ex, ey)
    if k == "poly":
        return partial_polyline(list(a[0]) + [a[0][0]], p, ink)
    if k == "arc":
        cx, cy, r, a0, a1 = a
        end = a0 + (a1 - a0) * p
        return [Op("arc", (cx, cy, r, a0, end), ink, op.section, op.seq)], \
            (cx + r * math.cos(math.radians(end)),
             cy + r * math.sin(math.radians(end)))
    return [], op.center()


def partial_polyline(pts, p, ink):
    segs = [(pts[i], pts[i + 1]) for i in range(len(pts) - 1)]
    total = sum(math.hypot(b[0] - a[0], b[1] - a[1]) for a, b in segs)
    budget, out, end = total * p, [], pts[0]
    for a, b in segs:
        ln = math.hypot(b[0] - a[0], b[1] - a[1])
        if budget <= 0:
            break
        f = min(1.0, budget / ln) if ln else 1.0
        ex, ey = a[0] + (b[0] - a[0]) * f, a[1] + (b[1] - a[1]) * f
        out.append(Op("line", (a[0], a[1], ex, ey), ink, "", 0))
        end = (ex, ey)
        budget -= ln
    return out, end


# hand-draw order: (section, trace start, trace end, colour start)
HAND = [("title", 0.0, 1.6, 0.0), ("walls", 0.8, 5.0, 9.0),
        ("windows", 5.0, 6.4, 9.4), ("doors", 5.6, 7.2, 9.4),
        ("dims", 7.2, 9.2, 7.2), ("floors", 9.0, 9.0, 9.0),
        ("furniture", 9.6, 9.6, 9.6), ("labels", 11.4, 11.4, 11.4),
        ("footer", 12.4, 12.4, 12.4)]


def hand_frame(ops, stag, t):
    out = []          # (op, alpha)
    pencil = None
    phase = "手绘户型"
    for section, a, b, colour_a in HAND:
        sel = [o for o in ops if o.section == section]
        for op in sel:
            u = stag.get(section, {}).get(op.seq, 0.0)
            if section in ("title", "labels", "footer") or op.kind in ("text", "text_rot"):
                p = ease("ease-out", window(t, a + u * max(0.1, (b - a) * 0.7),
                                            a + u * max(0.1, (b - a) * 0.7) + 0.7))
                if p > 0:
                    jitter = (1 - p) * 30
                    cx, cy = op.center()
                    out.append((transform_op(op, cx, cy, dx=jitter, dy=-jitter), p))
                continue
            if section in ("floors", "furniture"):
                p = ease("ease-out", window(t, colour_a + u * 1.8,
                                            colour_a + u * 1.8 + 0.9))
                if p > 0:
                    out.append((op, p))
                continue
            # traced sections: outline first, colour later
            span = max(0.1, (b - a) * 0.75)
            p = window(t, a + u * span, a + u * span + (b - a) * 0.35)
            cp = ease("ease-out", window(t, colour_a + u * 1.2,
                                         colour_a + u * 1.2 + 0.8))
            if cp > 0:
                out.append((op, cp))
            if 0 < p < 1 or (p >= 1 and cp < 1):
                traced, end = outline_ops(op, max(p, 0.001))
                for to in traced:
                    out.append((to, 1.0 - cp * 0.85))
                if 0 < p < 1:
                    pencil = end
    if t < 5:
        phase = "手绘 · 墙体"
    elif t < 7.2:
        phase = "手绘 · 门窗"
    elif t < 9.2:
        phase = "手绘 · 尺寸"
    elif t < 11.4:
        phase = "上色 · 家具"
    elif t < 13.5:
        phase = "标注 · 完成"
    else:
        phase = "南向四居 · 160㎡"
    if pencil:
        px, py = pencil
        out.append((Op("ellipse", (px - 90, py - 90, 180, 180),
                       {"fill": "#c0392b"}, "pencil", 0), 1.0))
        out.append((Op("line", (px, py, px + 620, py - 980),
                       {"stroke": "#8a6d3b", "sw": 90}, "pencil", 0), 1.0))
        out.append((Op("line", (px + 620, py - 980, px + 760, py - 1240),
                       {"stroke": "#e8b4b8", "sw": 90}, "pencil", 0), 1.0))
    out.append((caption(phase), 1.0))
    alpha = {id(o): a for o, a in out}
    return replay_pil([o for o, _ in out], W, H, SCALE,
                      alpha_fn=lambda o: alpha.get(id(o), 1.0))


def render(name, frame_fn, ops, stag):
    frames_dir = os.path.join(HERE, f"{name}_frames")
    os.makedirs(frames_dir, exist_ok=True)
    for f in range(FPS * DUR):
        img = frame_fn(ops, stag, f / FPS)
        img.save(os.path.join(frames_dir, f"f{f:03d}.png"))
    mp4 = os.path.join(HERE, f"{name}.mp4")
    gif = os.path.join(HERE, f"{name}.gif")
    subprocess.run(["ffmpeg", "-y", "-framerate", str(FPS), "-i",
                    os.path.join(frames_dir, "f%03d.png"),
                    "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", "20",
                    mp4], check=True, capture_output=True)
    subprocess.run(["ffmpeg", "-y", "-framerate", str(FPS), "-i",
                    os.path.join(frames_dir, "f%03d.png"),
                    "-vf", "scale=480:480:flags=lanczos,split[s0][s1];"
                           "[s0]palettegen[p];[s1][p]paletteuse",
                    gif], check=True, capture_output=True)
    for p in (mp4, gif):
        print(p, os.path.getsize(p))
    return mp4, gif


def main():
    ops = load_ops()
    print("ops", len(ops), {s: sum(1 for o in ops if o.section == s)
                            for s in sorted({o.section for o in ops})})
    stag = {s: stagger(ops, s) for s in {o.section for o in ops}}
    render("floorplan_growth", growth_frame, ops, stag)
    render("floorplan_handdraw", hand_frame, ops, stag)


if __name__ == "__main__":
    main()
