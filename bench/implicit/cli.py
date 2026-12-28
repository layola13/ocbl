"""Exercise the public clay path with synthetic data and no external assets."""
import json
import math
import subprocess
import sys
import tempfile
from pathlib import Path

bob = Path(sys.argv[1] if len(sys.argv) > 1 else "./bob").resolve()


def exercise(root):
    def save(name, data):
        (root / name).write_text(json.dumps(data), encoding="utf-8")

    def run(opts, tail="", error=None):
        script = 'part=csg_fit("views.json",cell=0.01,' + opts + ')' + tail
        (root / "test.pipe").write_text(script + "\n", encoding="utf-8")
        proc = subprocess.run([bob, "eval", "--scene", "--out", "mesh.obj", "test.pipe"],
                              cwd=root, capture_output=True, text=True, timeout=30)
        log = proc.stdout + proc.stderr
        if error:
            assert proc.returncode and error in log, log
            return
        assert proc.returncode == 0 and "WT=ok" in log, log
        return (root / "mesh.obj").read_bytes(), log

    circle = ["".join("#" if (x - 19.5)**2 + (y - 19.5)**2 < 144 else "."
                      for x in range(40)) for y in range(40)]
    cams, marks, named = [], [], []
    for i in range(8):
        angle = i * 22.5
        cams.append(dict(yaw=angle, pitch=0, rows=circle, holdout=i == 7))
        u = 20 - 10.5 * math.sin(math.radians(angle))
        marks.append(dict(landmarks=[[42, u, 20]]))
        named.append(dict(points={"R05": [u, 20, 1], "bad": [1, 1, 0.1]}))
    save("views.json", dict(ortho_h=0.40, views=cams))
    save("marks.json", dict(catalog={"R05": {"vertex_index": 42}}, views=marks))
    opts = 'mode="hull",largest=true,landmarks="marks.json"'
    mesh, log = run(opts)
    assert "training surface markers 1/1" in log, log
    named[-1] = dict(points={"R05": [2, 2]})
    cams[-1]["rows"] = ["." * 40] * 40
    save("views.json", dict(ortho_h=0.40, views=cams))
    save("marks.json", dict(views=named))
    assert mesh == run(opts)[0], "changed geometry after replacing held-out data"
    assert mesh != run('mode="hull",largest=true')[0], "marker had no effect"
    run('mode="hybrid",spheres=6,largest=true', ' | mv_score("views.json")')
    run('mode="hull"', ' | sculpt("add",at=(0,-0.11,0),r=0.03,strength=0.5)')
    run('mode="hull",misses=7', error="smaller than train count")
    run('mode="hybrid",residual=1.1', error="residual")
    run('mode="hull",smooth=-1', error="smooth")
    run('mode="invalid"', error="unknown mode")
    save("marks.json", dict(views=[{}] * len(cams)))
    run(opts, error="no reliable training")
    print("PASS CLI modes, both landmark formats, holdout isolation, sculpt, bad inputs")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as sandbox:
        exercise(Path(sandbox))
