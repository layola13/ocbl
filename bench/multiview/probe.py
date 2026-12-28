"""Focused CLI checks. Run after ./build.sh. No external data or packages."""
import json
import math
import struct
import subprocess
import tempfile
import zlib
from pathlib import Path

BOB = Path(__file__).resolve().parents[2] / "bob"


def run(*args, error=None):
    p = subprocess.run([BOB, *args], text=True, capture_output=True)
    if error is not None:
        assert p.returncode != 0 and error in p.stderr, (args, p.stderr)
    else:
        assert p.returncode == 0, (args, p.stderr)
    return p.stdout


def png(path, w, h, pixel, bits=8, color=0):
    def chunk(name, data):
        return (struct.pack(">I", len(data)) + name + data +
                struct.pack(">I", zlib.crc32(name + data)))
    raw = b"".join(b"\0" + b"".join(pixel(x, y) for x in range(w))
                   for y in range(h))
    header = struct.pack(">IIBBBBB", w, h, bits, color, 0, 0, 0)
    path.write_bytes(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", header) +
                     chunk(b"IDAT", zlib.compress(raw)) + chunk(b"IEND", b""))


def obj_indices(d):
    # Relative indices use counts at the face, before the last v/vt.
    obj, src, result = d/"mesh.obj", d/"load.pipe", d/"loaded.glb"
    src.write_text(f'p=load("{obj}")\n')
    def export(first, second):
        obj.write_text("o square\nv 0 0 0\nv 1 0 0\nv 1 0 1\n"
                       "vt 0 0\nvt 1 0\nvt 1 1\n"
                       f"f {first}\nv 0 0 1\nvt 0 1\nf {second}\n")
        run("eval", "--scene", "--out", result, src)
        return result.read_bytes()
    reference = export("1/1 2/2 3/3", "1/1 3/3 4/4")
    assert b"TEXCOORD_0" in reference
    assert export("-3/-3 -2/-2 -1/-1", "1/1 -2/-2 -1/-1") == reference
    print("PASS interleaved OBJ vertices, UVs and negative indices")


def sheets(d):
    a, b = d/"mask.png", d/"depth.png"
    png(a, 16, 8, lambda x, y: bytes([255, 129 if (x % 8, y) == (2, 2)
                                      else 128, 255]), color=2)
    png(b, 16, 8, lambda x, y: bytes([31 if (x, y) in [(2, 2), (13, 6)]
                                      or y == 0 else 30]))
    result = json.loads(run("compare", a, b, "--grid", "2x1", "--roi", "1,1,6,6"))
    first, second = result["tiles"]
    assert first["iou"] == 1 and second["iou"] == 0 and result["mean_iou"] == 0.5
    assert second["chamfer_px"] == second["hausdorff_px"] == 5
    run("compare", a, b, "--grid", "3x1", error="divide")
    run("compare", a, b, "--roi", "0,1,16,8", error="ROI")
    run("compare", a, b, "--mask-threshold", "256", error="threshold")
    run("compare", a, b, "--mask-threshold", "255", "--depth-threshold", "255",
        error="empty union")
    png(b, 7, 7, lambda x, y: b"\xff")
    run("compare", a, b, error="mismatch")
    png(a, 7, 7, lambda x, y: bytes([255 if x == y == 3 else 0]))
    nested = json.loads(run("compare", a, b))["tiles"][0]
    assert math.isclose(nested["hausdorff_px"], math.sqrt(18))
    assert nested["chamfer_px"] > 3  # both directed distances matter
    print("PASS sheet thresholds, grid, ROI, exact and nested contours")


def registration(d):
    # The square extends across one ROI border before alignment. Incoming
    # pixels must be available when the projected geometry shifts right.
    png(d/"shift.png", 64, 64, lambda x, y: bytes([
        255 if 21 <= x < 53 and 13 <= y < 45 else 0]))
    view = dict(pos=[0, -4, 0], look=[0, 0, 0], ortho_h=4, mask="shift.png",
                roi=[20, 5, 40, 50], align_px=8)
    manifest, report, script = d/"shift.json", d/"alignment.json", d/"align.pipe"
    script.write_text(f'a=box(2) | multiview("{manifest}",steps=4,report="{report}")\n')

    def score(obj):
        manifest.write_text(json.dumps(dict(views=[obj, dict(obj, holdout=True)])))
        run("eval", script)
        return json.loads(report.read_text())

    measured = score(view)
    aligned, held = measured["registration"]
    assert aligned["shift_px"] == [5, -3] and held["shift_px"] == [0, 0]
    assert measured["train_iou_registered"] == 1 and measured["accepted_steps"] == 0
    assert measured["holdout_iou_before"] == measured["holdout_iou_after"] < 1
    limited = score(dict(view, align_px=2))
    assert limited["registration"][0]["shift_px"] == [2, -2]
    assert limited["train_iou_registered"] < 1
    perspective = dict(view, fov=45)
    del perspective["ortho_h"]
    manifest.write_text(json.dumps(dict(views=[perspective])))
    run("eval", script, error="align_px requires ortho_h")
    print("PASS bounded camera shift, overscan and isolated holdout")


def geometry(d):
    png(d/"disk.png", 96, 96, lambda x, y: bytes([
        255 if (x-47.5)**2 + (y-47.5)**2 < 32**2 else 0]))
    manifest, report = d/"views.json", d/"report.json"
    views = [dict(name=name, pos=pos, look=[0, 0, 0], mask="disk.png",
                  ortho_h=3, holdout=name == "diagonal")
             for name, pos in [("front", [0, -4, 0]), ("side", [4, 0, 0]),
                               ("diagonal", [3, -3, 1])]]
    part = 'sphere(0.82,segs=32,rings=20)'

    def evaluate(label, script, error=None):
        path = d/(label+".pipe")
        path.write_text("a="+script+"\n")
        run("eval", "--scene", "--out", d/(label+".obj"), path, error=error)
        if error is None:
            return (d/(label+".obj")).read_bytes()

    def fit(steps):
        return part + f' | multiview("{manifest}",steps={steps},report="{report}")'

    manifest.write_text(json.dumps(dict(views=views)))
    base = evaluate("original", part)
    assert evaluate("measure", fit(0)) == base
    assert json.loads(report.read_text())["raster_passes"] == 3
    evaluate("one", fit(1))
    first = json.loads(report.read_text())
    assert first["accepted_steps"] == 1 and first["raster_passes"] == 6
    fitted = evaluate("fit", fit(12))
    r = json.loads(report.read_text())
    assert r["train"] == 2 and r["holdout"] == 1
    assert r["accepted_steps"] > 0 and r["train_iou_after"] > 0.95
    assert r["after"][2]["iou"] > r["before"][2]["iou"]
    assert all(a > b for a, b in zip(r["loss"], r["loss"][1:]))
    assert r["after"][0]["normal_deg"] is None
    assert fitted != base

    def faces(blob):
        return [line for line in blob.splitlines() if line.startswith(b"f ")]
    assert faces(fitted) == faces(base)
    manifest.write_text(json.dumps(dict(views=[views[0], views[2], views[1]])))
    assert evaluate("middle", fit(12)) == fitted
    interleaved = json.loads(report.read_text())
    assert interleaved["after"] == [r["after"][i] for i in (0, 2, 1)]
    assert interleaved["raster_passes"] == r["raster_passes"]
    reserved = dict(views[2], landmarks=[[0, 5, 6]])
    manifest.write_text(json.dumps(dict(views=[views[0], views[1], reserved])))
    assert evaluate("reserved_marks", fit(12)) == fitted
    measured = json.loads(report.read_text())
    assert measured["after"][2]["landmark_n"] == 1
    assert measured["loss"] == r["loss"]
    manifest.write_text(json.dumps(dict(views=views[:2])))
    assert evaluate("train_only", fit(12)) == fitted
    # Deferred voxelisation must still honour the fitted part's pitch.
    brush = ' | sculpt("subtract",at=(0,-0.96,0),r=0.12,strength=0.7'
    block = fit(3)[:-1] + ',cell=0.05)'
    edit = evaluate("inherited", block + brush + ')')
    assert edit == evaluate("explicit", block + brush + ',cell=0.05)')
    assert edit != evaluate("unedited", block)
    evaluate("grid_budget", fit(1)[:-1] + ',cell=0.00000001)', error="too large")
    manifest.write_text(json.dumps(dict(views=views[2:])))
    evaluate("held_out", fit(1), error="training view")
    manifest.write_text(json.dumps(dict(views=[dict(views[0], depth="disk.png",
                                                       depth_scale=0.001)])))
    evaluate("fake_depth", fit(1), error="PNG16")
    manifest.write_text(json.dumps(dict(views=[dict(views[0], landmarks=[[99999, 1, 1]])])))
    evaluate("bad_index", fit(1), error="landmark outside mesh")
    print("PASS fixed topology, identity, descending loss, independent holdout, invalid data")


def channels_and_follow(d):
    # A 2x2 unit box, front face Z=3. Its mask already matches, so
    # reducing error requires depth-driven movement along the camera ray.
    mask, depth, normal = d/"box.png", d/"z.png", d/"normal.png"
    png(mask, 64, 64, lambda x, y: bytes([255 if 16 <= x < 48 and 16 <= y < 48 else 0]))
    png(depth, 64, 64, lambda x, y: struct.pack(">H", 3050 if x > 16 else 0), bits=16)
    png(normal, 64, 64, lambda x, y: bytes([128, 128, 255]), color=2)
    view = dict(mask=mask.name, depth=depth.name, depth_scale=0.001,
                normal=normal.name, pos=[0, -4, 0], look=[0, 0, 0], ortho_h=4)
    manifest, report = d/"box.json", d/"box-score.json"
    manifest.write_text(json.dumps(dict(views=[view])))
    path = d/"chain.pipe"
    path.write_text(f'a=box(2) | gaussian(spacing=0.2)\n'
                    f' | multiview("{manifest}",steps=3,report="{report}")\n'
                    ' | sculpt("smooth",at=(0,-1,0),r=0.1,strength=0)\n'
                    f' | gaussian_follow() | gaussian_save("{d}/result.ply")\n')
    log = run("eval", path)
    assert "gaussian_follow: bound=" in log and (d/"result.ply").exists()
    r = json.loads(report.read_text())
    b, a = r["before"][0], r["after"][0]
    assert b["iou"] == 1 and b["depth_n"] == 31*32
    assert math.isclose(b["depth_rmse"], 0.05) and a["depth_rmse"] < 0.05
    assert b["normal_n"] == 1024 and b["normal_deg"] < 0.4
    print("PASS PNG16 depth-only correction, normals, sculpt → gaussian_follow")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as tmp:
        obj_indices(Path(tmp))
        sheets(Path(tmp))
        registration(Path(tmp))
        geometry(Path(tmp))
        channels_and_follow(Path(tmp))
