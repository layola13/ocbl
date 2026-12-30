#!/usr/bin/env python3
"""Segment I.1 differential probe vs upstream Bob 1.4 binary.
Cases adapted from upstream bench/test_surfaces.py +
test_indexed_mesh.py (MIT): plane/sheet t=0, flip(), mesh()."""
import json, os, struct, subprocess, sys, tempfile
OURS = os.environ.get("OURS", os.path.join(os.path.dirname(__file__), "..", "..", "bob"))
UP = os.environ.get("UP", os.path.expanduser("~/workspace/bob-upstream-1.4/dist/bob-linux-x86_64"))
GRID = "[[(0,0,0),(1,0,0),(2,0,0)],[(0,1,1),(1,1,0),(2,1,1)]]"
CASES = [
    "plane(2,3,t=0)", "plane(2,4,t=0) | flip()", "plane(1)", "plane()",
    f"sheet({GRID},t=0)", f"sheet({GRID})",
    "sheet([[(1,0,0),(0,1,0),(-1,0,0),(0,-1,0)],[(0,0,1) for i in range(4)]],t=0,wrap_u=true)",
    "sheet([[(0,0,z),(1,0,z),(1,1,z),(0,1,z)] for z in range(3)],t=0,wrap_u=true)",
    "mesh([(0,0,0),(2,0,0),(2,1,0),(0,1,0)],[(0,1,2,3)],uvs=[(0,0),(1,0),(1,1),(0,1)])",
    "mesh([(0,0,0),(1,0,0),(0,1,0),(0,0,1)],[(0,2,1),(0,1,3),(1,2,3),(2,0,3)])",
    "mesh([(0,0,0),(9,9,9),(1,0,0),(0,1,0)],[(0,2,3)])",
    "box(1) | flip()", "plane(t=0,at=[(0,0,0),(0.5,0,0)])",
    "join(plane(t=0), plane(t=0,rot=(90,0,0)))",
]
ERRS = [f"sheet({GRID},t=-1)", f"sheet({GRID},t=1e-7)",
        "mesh([(0,0,0),(1,0,0)],[(0,1,4)])",
        "mesh([(0,0,0),(1,0,0),(1,1,0)],[(0,1)])"]
KEYS = ["faces", "watertight", "components", "volume", "bbox_min",
        "bbox_max", "verts", "tris", "surface_area", "boundary_edges",
        "non_manifold_edges"]

def ev(bob, expr, *args):
    p = subprocess.run([bob, "eval", "--strict", "--full", "--json", *args, "-"],
                       text=True, input=expr + "\n", capture_output=True, timeout=30)
    return p.returncode, json.loads(p.stdout)

def glb_mat_uv(bob, expr):
    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, "a.glb")
        rc, r = ev(bob, expr, "--out", path)
        if rc != 0: return ("ERR", r.get("error"))
        b = open(path, "rb").read()
    n = struct.unpack("<I", b[12:16])[0]
    doc = json.loads(b[20:20+n])
    mat = doc["materials"][0]
    prim = doc["meshes"][0]["primitives"][0]
    return (mat.get("doubleSided"), "TEXCOORD_0" in prim["attributes"])

fails = 0
for expr in CASES:
    ro, ru = ev(OURS, expr), ev(UP, expr)
    po = ro[1].get("parts", {}).get("result", {})
    pu = ru[1].get("parts", {}).get("result", {})
    diff = {k: (po.get(k), pu.get(k)) for k in KEYS if po.get(k) != pu.get(k)}
    ok = ro[0] == ru[0] == 0 and not diff
    print(("PASS " if ok else "FAIL ") + expr + ("" if ok else f"  {diff} rc={ro[0]}/{ru[0]}"))
    fails += 0 if ok else 1
for expr in ERRS:
    ro, ru = ev(OURS, expr), ev(UP, expr)
    ok = ro[0] != 0 and ru[0] != 0
    print(("PASS(err) " if ok else "FAIL(err) ") + expr +
          f"  ours={ro[1].get('error','')[:90]} up={ru[1].get('error','')[:90]}")
    fails += 0 if ok else 1
for expr in ["plane(2,4,t=0)", "box(1) | unwrap()",
             "mesh([(0,0,0),(1,0,0),(1,1,0),(0,1,0)],[(0,1,2,3)],uvs=[(0,0),(1,0),(1,1),(0,1)])"]:
    go, gu = glb_mat_uv(OURS, expr), glb_mat_uv(UP, expr)
    ok = go == gu
    print(("PASS(glb) " if ok else "FAIL(glb) ") + expr + f"  ours={go} up={gu}")
    fails += 0 if ok else 1
print(f"{len(CASES)+len(ERRS)+3-fails}/{len(CASES)+len(ERRS)+3}")
sys.exit(1 if fails else 0)
