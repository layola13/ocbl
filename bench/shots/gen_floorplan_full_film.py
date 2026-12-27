"""Seamless full film: blank -> hand-drawn colour plan -> 3D.

Continuity contract:
- One canvas 720x720, one scale, throughout.  The 2D stroke frames
  (720x711) are padded 4px top / 5px bottom on the paper colour, so
  the building bbox is x59..678, y108..633.
- The 3D camera is orthographic with explicit vertical extent
  17.05 m (camera(ortho=17.05)), top-down and pixel-registered to
  that bbox: walls extrude exactly from their 2D footprints at the
  same screen position, furniture grows in place on its 2D symbol
  footprint.  No perspective foreshortening, no scale change.
- The colour plan stays visible under the growing walls: the 3D
  frames are alpha-blended over the final plan frame, alpha 0->0.85 (0-2s), held through walls/concealed works/
  furniture (2-20 s), then ->1 as camera tilts (20-22 s).
- Camera top-down through concealed works (waterproof/drainage/
  PPR/electric/heating/ceiling); concealed hides 22-23 s, furniture
  drops, tilt dollhouse 24-26 s, dive to front door, first-person
  walkthrough eye 1.6 m entering, TV wall builds 35-38 s, kitchen
  cabinets 43-46 s, wardrobes 51-54 s.  No jump cut anywhere.

Pipeline: stroke frames from gen_floorplan_stroke.py; 3D frames from
./bob eval --fast (floorplan_3d.pipe, gen_2d_to_3d.py) as Y4M;
composite + encode with PIL/ffmpeg.
"""
import glob
import json
import os
import time
import subprocess
import sys

from PIL import Image

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import camera2d3d as cam

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
FPS = 12
SIZE = cam.SIZE
BG = (250, 247, 240)


def smooth(u):
    u = max(0.0, min(1.0, u))
    return u * u * (3 - 2 * u)


def pad(img):
    out = Image.new("RGB", (SIZE, SIZE), BG)
    out.paste(img, (0, round(cam.PAD_Y)))
    return out


def main():
    timing = {}
    t_all = time.perf_counter()
    # ---- 3D frames via bob (Y4M, lossless-ish) ----
    t0 = time.perf_counter()
    # Chunked render: one bob process per 84 frames (t0 offset) so
    # peak memory resets between chunks (single long run OOMs).
    f3d_dir = os.path.join(HERE, "floorplan_3d_frames")
    os.makedirs(f3d_dir, exist_ok=True)
    for f in glob.glob(os.path.join(f3d_dir, "*.png")):
        os.remove(f)
    total_frames, chunk = 672, 84
    for ci in range(0, total_frames, chunk):
        nfr = min(chunk, total_frames - ci)
        y4m = os.path.join(HERE, f"floorplan_2d3d_chunk{ci//chunk}.y4m")
        subprocess.run([os.path.join(ROOT, "bob"), "eval", "--fast",
                        "--frames", str(nfr), "--set", f"t0={ci/FPS}",
                        "--render", y4m,
                        os.path.join(HERE, "floorplan_3d.pipe")],
                       check=True, cwd=ROOT, capture_output=True)
        subprocess.run(["ffmpeg", "-y", "-v", "error", "-i", y4m,
                        "-start_number", str(ci+1),
                        os.path.join(f3d_dir, "f%03d.png")], check=True)
        os.remove(y4m)
        print(f"chunk {ci//chunk} frames {ci+1}-{ci+nfr} done")
    f3d = [Image.open(f).convert("RGB")
           for f in sorted(glob.glob(os.path.join(f3d_dir, "*.png")))]
    timing["bob_3d_render_s"] = round(time.perf_counter()-t0, 2)
    print(f"3D frames {len(f3d)} {f3d[0].size} render {timing['bob_3d_render_s']}s")
    t0 = time.perf_counter()

    stroke = [pad(Image.open(f).convert("RGB")) for f in
              sorted(glob.glob(os.path.join(
                  HERE, "floorplan_stroke_frames", "f*.png")))]
    plan = stroke[-1]
    print(f"stroke frames {len(stroke)}")

    frames = []
    frames += [Image.new("RGB", (SIZE, SIZE), BG)] * FPS      # blank 1s
    frames += stroke                                           # hand-draw
    # 3D over plan: alpha schedule by 3D time (s)
    for i, fr in enumerate(f3d):
        t = i / FPS
        if t < 2:
            a = 0.85 * smooth(t / 2)
        elif t < 24:
            a = 0.85
        elif t < 26:
            a = 0.85 + 0.15 * smooth((t - 24) / 2)
        else:
            a = 1.0
        frames.append(Image.blend(plan, fr, a) if a < 1 else fr)
    frames += [frames[-1]] * (2 * FPS)                         # hold 2s
    print(f"total frames {len(frames)} = {len(frames)/FPS:.1f}s")

    out_dir = os.path.join(HERE, "floorplan_full_frames")
    os.makedirs(out_dir, exist_ok=True)
    for f in glob.glob(os.path.join(out_dir, "*.png")):
        os.remove(f)
    for i, fr in enumerate(frames):
        fr.save(os.path.join(out_dir, f"f{i:04d}.png"))

    mp4 = os.path.join(HERE, "floorplan_full_film.mp4")
    subprocess.run(["ffmpeg", "-y", "-v", "error", "-framerate", str(FPS),
                    "-i", os.path.join(out_dir, "f%04d.png"),
                    "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", "20",
                    mp4], check=True)
    gif = os.path.join(HERE, "floorplan_full_film.gif")
    subprocess.run(["ffmpeg", "-y", "-v", "error", "-i", mp4,
                    "-vf", "fps=10,scale=480:480,split[a][b];[a]palettegen[p];"
                           "[b][p]paletteuse", gif], check=True)
    # standalone 3D transition film (same frames, no plan underlay)
    mp4_3d = os.path.join(HERE, "floorplan_2d3d.mp4")
    subprocess.run(["ffmpeg", "-y", "-v", "error", "-framerate", str(FPS),
                    "-i", os.path.join(f3d_dir, "f%03d.png"),
                    "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", "20",
                    mp4_3d], check=True)
    subprocess.run(["ffmpeg", "-y", "-v", "error", "-i", mp4_3d,
                    "-vf", "fps=10,scale=480:480,split[a][b];[a]palettegen[p];"
                           "[b][p]paletteuse",
                    os.path.join(HERE, "floorplan_2d3d.gif")], check=True)
    timing["composite_encode_s"] = round(time.perf_counter()-t0, 2)
    timing["total_s"] = round(time.perf_counter()-t_all, 2)
    timing["film_seconds"] = len(frames)/FPS
    timing["frames"] = len(frames)
    with open(os.path.join(HERE, "floorplan_full_film_timing.json"), "w") as f:
        json.dump(timing, f, indent=1)
    print("TIMING", timing)
    for p in (mp4, gif, mp4_3d):
        print(p, os.path.getsize(p))


if __name__ == "__main__":
    main()
