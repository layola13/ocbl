"""Full film v2: plan -> build -> finished walk -> X-ray walk -> return.

Structure (user order): first a normal finished whole-house
walkthrough with NO concealed works visible, then the SAME path
again with concealed works revealed as a glowing X-ray overlay
through the closed ceiling/floor/walls (ceiling never opens, no
cutaway), then a brief return to the finished home.

How: the walk is rendered once at native 720p from the base pipe
(concealed parts removed).  The X-ray pass reuses those exact
frames (perfect registration, identical path) and screen-blends
a separately rendered concealed-only layer (black background,
emissive tubes) during each room's 2 s stop, with a cool tint.
Render budget ~5 min: walk 720p SS2 dt=0.25 s, build segment
sparse-sampled, X-ray layer 480p (glow is soft, upscaled+blurred
in composite), tracing frames reused from gen_floorplan_stroke.
Strong AO is in the fast kernel (default 0.7, 40 taps).
"""
import glob
import json
import os
import re
import shutil
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor

import numpy as np
from PIL import Image, ImageFilter

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import camera2d3d as cam
import gen_2d_to_3d as g3d

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
FPS = 12                 # output timeline
SIZE = cam.SIZE          # 720
BG = (250, 247, 240)
WALK_T0, WALK_T1, WALK_DT = 29.5, 80.0, 0.25
WALK_FRAMES = int(round((WALK_T1 - WALK_T0) / WALK_DT)) + 1   # 203
DUP = 2                  # walk frame held 2 output frames (6 fps motion)

# concealed part-name prefixes: removed from base pipe, kept
# (only these) in the X-ray pipe
CONCEALED = ("drain", "ppr", "elec", "feed", "dbfeed", "lightwire",
             "heat", "supply", "return", "exhaust", "gaspipe",
             "network", "heaterflue")
BASE_DROP = CONCEALED + ("wp", "arrow", "flow", "gauge", "needle",
                         "tick", "fdrain", "draingrate", "sealcollar",
                         "backbox", "manifold", "gasvalve",
                         "checkvalve", "conduitcap", "ventmesh")
NAME_RE = re.compile(r"([a-z]+)\d+ =")


def smooth(u):
    u = max(0.0, min(1.0, u))
    return u * u * (3 - 2 * u)


def pad(img):
    out = Image.new("RGB", (SIZE, SIZE), BG)
    out.paste(img, (0, round(cam.PAD_Y)))
    return out


def derive_pipes():
    g3d.main()                       # regenerate floorplan_3d.pipe
    lines = open(os.path.join(HERE, "floorplan_3d.pipe")).read().splitlines()
    base, xray = [], []
    for l in lines:
        m = NAME_RE.match(l)
        name = m.group(1) if m else None
        if name not in BASE_DROP:
            base.append(l)
        if name in CONCEALED:
            l = l.replace("emission=0.55", "emission=1.1")
            if name in ("supply", "return", "exhaust"):
                # ducts read as fat white blobs at full radius
                l = (l.replace("],0.100*", "],0.042*")
                      .replace("],0.090*", "],0.038*")
                      .replace("emission=1.1", "emission=0.6"))
            xray.append(l)
        elif l.startswith(("camera(", "render(", "def r", "t0 =",
                           "smooth(")):
            xray.append(l)
        elif l.startswith("world("):
            xray.append('world(top="#000000",horizon="#000000",'
                        'bottom="#000000",strength=0)')
    for fn, ls in (("floorplan_base.pipe", base),
                   ("floorplan_xray.pipe", xray)):
        with open(os.path.join(HERE, fn), "w") as f:
            f.write("\n".join(ls) + "\n")
    print(f"pipes: base {len(base)} lines, xray {len(xray)} lines")
    return len(base), len(xray)


def render_chunks(pipe, jobs, out_dir, res, ss):
    """jobs: list of (t0, fps, nframes, first_index).  Two bob
    processes in parallel, 2 kernel threads each."""
    os.makedirs(out_dir, exist_ok=True)
    env = dict(os.environ, BOB_THREADS="2", BOB_FAST_SS=str(ss),
               OCAMLRUNPARAM="o=20")

    def run(job):
        t0, fps, nfr, first = job
        y4m = os.path.join(out_dir, f"chunk_{first}.y4m")
        subprocess.run([os.path.join(ROOT, "bob"), "eval", "--fast",
                        "-q", "--res", str(res), "--frames", str(nfr),
                        "--fps", str(fps), "--set", f"t0={t0}",
                        "--render", y4m, os.path.join(HERE, pipe)],
                       check=True, cwd=ROOT, capture_output=True, env=env)
        subprocess.run(["ffmpeg", "-y", "-v", "error", "-i", y4m,
                        "-start_number", str(first),
                        os.path.join(out_dir, "f%03d.png")], check=True)
        os.remove(y4m)
    with ThreadPoolExecutor(max_workers=2) as ex:
        list(ex.map(run, jobs))
    return sorted(glob.glob(os.path.join(out_dir, "f*.png")))


def fresh_dir(name):
    d = os.path.join(HERE, name)
    if os.path.isdir(d) and not os.environ.get("REUSE_FRAMES"):
        shutil.rmtree(d)
    os.makedirs(d, exist_ok=True)
    return d


def main():
    timing = {}
    t_all = time.perf_counter()
    derive_pipes()

    # ---- build segment: walls grow (480p) + furniture/ceiling/
    # dive (720p), sparse-sampled, crossfade over the concealed
    # construction interval (not shown: finished home first) ----
    t0 = time.perf_counter()
    build_dir = fresh_dir("floorplan_build_frames")
    if os.environ.get("REUSE_FRAMES") and \
            len(glob.glob(os.path.join(build_dir, "*.png"))) == 27:
        timing["build_render_s"] = float(os.environ.get("REUSE_BUILD_S", "0"))
    else:
        render_chunks("floorplan_base.pipe", [(0, 2, 11, 1)],
                      build_dir, 480, 2)
        render_chunks("floorplan_base.pipe", [(21.5, 2, 16, 12)],
                      build_dir, 720, 2)
        timing["build_render_s"] = round(time.perf_counter() - t0, 2)
    build_files = sorted(glob.glob(os.path.join(build_dir, "f*.png")))
    build_t = [i * 0.5 for i in range(11)] + \
              [21.5 + i * 0.5 for i in range(16)]
    print(f"build frames {len(build_files)} {timing['build_render_s']}s")

    # ---- finished walk, native 720p ----
    t0 = time.perf_counter()
    walk_dir = fresh_dir("floorplan_walk_frames")
    if os.environ.get("REUSE_FRAMES") and \
            len(glob.glob(os.path.join(walk_dir, "*.png"))) == WALK_FRAMES:
        timing["walk_render_s"] = float(os.environ.get("REUSE_WALK_S", "0"))
    else:
        jobs, i = [], 0
        while i < WALK_FRAMES:
            nfr = min(26, WALK_FRAMES - i)
            jobs.append((WALK_T0 + i * WALK_DT, 4, nfr, i + 1))
            i += nfr
        render_chunks("floorplan_base.pipe", jobs, walk_dir, 720, 2)
        timing["walk_render_s"] = round(time.perf_counter() - t0, 2)
    walk_files = sorted(glob.glob(os.path.join(walk_dir, "f*.png")))
    assert len(walk_files) == WALK_FRAMES, len(walk_files)
    print(f"walk frames {len(walk_files)} {timing['walk_render_s']}s")

    # ---- X-ray layer: concealed only, per-room 2 s stops, 480p ----
    t0 = time.perf_counter()
    xray_dir = fresh_dir("floorplan_xray_frames")
    room_idx = [int(round((rs - WALK_T0) / WALK_DT))
                for _rid, _n, _r, rs in g3d.ROOMS]
    n_xray = 9 * len(room_idx)
    if os.environ.get("REUSE_FRAMES") and \
            len(glob.glob(os.path.join(xray_dir, "*.png"))) == n_xray:
        timing["xray_render_s"] = float(os.environ.get("REUSE_XRAY_S", "0"))
    else:
        jobs = [(rs, 4, 9, k * 9 + 1)
                for k, (_rid, _n, _r, rs) in enumerate(g3d.ROOMS)]
        render_chunks("floorplan_xray.pipe", jobs, xray_dir, 480, 1)
        timing["xray_render_s"] = round(time.perf_counter() - t0, 2)
    xray_files = sorted(glob.glob(os.path.join(xray_dir, "f*.png")))
    assert len(xray_files) == n_xray, len(xray_files)
    print(f"xray frames {len(xray_files)} {timing['xray_render_s']}s")

    # ---- composite + encode ----
    t0 = time.perf_counter()
    stroke_files = sorted(glob.glob(os.path.join(
        HERE, "floorplan_stroke_frames", "f*.png")))
    plan = pad(Image.open(stroke_files[-1]).convert("RGB"))
    mp4 = os.path.join(HERE, "floorplan_full_film.mp4")
    enc = subprocess.Popen(
        ["ffmpeg", "-y", "-v", "error", "-f", "rawvideo",
         "-pix_fmt", "rgb24", "-s", f"{SIZE}x{SIZE}",
         "-framerate", str(FPS), "-i", "-",
         "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", "19",
         "-preset", "veryfast", mp4], stdin=subprocess.PIPE)
    idx = [0]

    def save(fr, hold=1):
        b = fr.tobytes()
        for _ in range(hold):
            enc.stdin.write(b)
            idx[0] += 1

    def fade(a, b, n=6):
        for i in range(1, n + 1):
            save(Image.blend(a, b, i / n))

    blank = Image.new("RGB", (SIZE, SIZE), BG)
    save(blank, FPS)                                   # blank 1 s
    for f in stroke_files[::2]:                        # scale + tracing
        save(pad(Image.open(f).convert("RGB")))
    last = None
    for f, t in zip(build_files, build_t):             # build
        fr = Image.open(f).convert("RGB")
        if fr.size != (SIZE, SIZE):
            fr = fr.resize((SIZE, SIZE), Image.LANCZOS)
        a = 0.85 if t < 24 else 0.85 + 0.15 * smooth((t - 24) / 2)
        fr = Image.blend(plan, fr, a) if a < 1 else fr
        if last is not None and t == 21.5:             # montage crossfade
            fade(last, fr)
        save(fr, 4)
        last = fr
    walk = [Image.open(f).convert("RGB") for f in walk_files]
    fade(last, walk[0])
    for fr in walk:                                    # pass 1: finished
        save(fr, DUP)
    # pass 2: same frames, cool tint + X-ray overlay at room stops
    xray_at = {}
    for k, i0 in enumerate(room_idx):
        for j in range(9):
            xray_at[i0 + j] = (xray_files[k * 9 + j],
                               (0.35, 0.75, 1, 1, 1, 1, 1, 0.75, 0.35)[j])
    tint = np.array([0.88, 0.93, 1.0], dtype=np.float32)
    pass2 = []
    for i, fr in enumerate(walk):
        arr = np.asarray(fr).astype(np.float32) / 255.0 * tint
        if i in xray_at:
            xf, alpha = xray_at[i]
            ov = Image.open(xf).convert("RGB").resize(
                (SIZE, SIZE), Image.LANCZOS)
            glow = np.asarray(ov.filter(
                ImageFilter.GaussianBlur(5))).astype(np.float32) / 255.0
            ovn = np.asarray(ov).astype(np.float32) / 255.0
            layer = np.clip(np.maximum(ovn * 0.88, glow * 0.5),
                            0, 0.92) * alpha
            arr = 1 - (1 - arr) * (1 - layer)
        pass2.append(Image.fromarray(
            (np.clip(arr, 0, 1) * 255).astype("uint8")))
    fade(walk[-1], pass2[0])
    for fr in pass2:                                   # pass 2: X-ray
        save(fr, DUP)
    ret = walk[32:41]                                  # t37.5-39.5 living
    fade(pass2[-1], ret[0])
    for fr in ret:                                     # brief finished return
        save(fr, DUP)
    save(ret[-1], FPS)                                 # hold 1 s
    enc.stdin.close()
    enc.wait()
    if enc.returncode:
        raise RuntimeError("ffmpeg encode failed")
    timing["composite_encode_s"] = round(time.perf_counter() - t0, 2)
    timing["total_s"] = round(time.perf_counter() - t_all, 2)
    timing["render_total_s"] = round(
        timing["build_render_s"] + timing["walk_render_s"]
        + timing["xray_render_s"] + timing["composite_encode_s"], 2)
    timing["film_seconds"] = idx[0] / FPS
    timing["frames"] = idx[0]
    timing["note"] = ("720p walk SS2 dt0.25 dup2; pass2 = same frames "
                      "+ 480p xray overlay at room stops; ceiling "
                      "closed, no cutaway; strong AO kernel default")
    with open(os.path.join(HERE, "floorplan_full_film_timing.json"),
              "w") as f:
        json.dump(timing, f, indent=1)
    print("TIMING", timing)
    print(mp4, os.path.getsize(mp4))
    # standalone finished-walk film
    mp4_walk = os.path.join(HERE, "floorplan_2d3d.mp4")
    subprocess.run(["ffmpeg", "-y", "-v", "error", "-framerate", "4",
                    "-i", os.path.join(walk_dir, "f%03d.png"),
                    "-c:v", "libx264", "-pix_fmt", "yuv420p",
                    "-crf", "19", mp4_walk], check=True)
    print(mp4_walk, os.path.getsize(mp4_walk))


if __name__ == "__main__":
    main()
