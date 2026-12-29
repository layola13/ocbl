#!/usr/bin/env python3
"""Segment G probe: examples 42 name set + tube default density +
anim/merged GLB channels, skin/bind, lights/camera/group.
Usage: probe.py <bob-binary>"""
import json, os, struct, subprocess, sys, tempfile

BOB = sys.argv[1]
ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..")
fails = []

def check(name, cond, detail=""):
    print(("ok  " if cond else "FAIL"), name, detail)
    if not cond:
        fails.append(name)

def eval_json(script):
    with tempfile.TemporaryDirectory() as d:
        f = os.path.join(d, "t.pipe")
        open(f, "w").write(script)
        p = subprocess.run([BOB, "eval", "--json", f],
                           capture_output=True, text=True, timeout=120)
        lines = p.stdout.strip().splitlines()
        return p.returncode, json.loads(lines[-1]) if lines else {}

def eval_glb(script, *opts):
    with tempfile.TemporaryDirectory() as d:
        f = os.path.join(d, "t.pipe")
        out = os.path.join(d, "t.glb")
        open(f, "w").write(script)
        p = subprocess.run([BOB, "eval", "--scene", *opts,
                            "--out", out, f],
                           capture_output=True, text=True, timeout=300)
        if p.returncode != 0 or not os.path.exists(out):
            return p.returncode, {}
        data = open(out, "rb").read()
        ln = struct.unpack("<I", data[12:16])[0]
        return 0, json.loads(data[20:20 + ln])

# tube default segs=12 upstream (lang.rt tube primitive):
# 2-point tube = 12 side + 2 caps; 3-point = 24 + 2.
rc, j = eval_json("a = tube([(0,0,0),(0,0,1)], 0.1)\n")
check("tube_2pt_faces", j["parts"]["a"]["faces"] == 14,
      str(j["parts"]["a"]))
rc, j = eval_json("a = tube([(0,0,0),(0,0.5,0.5),(0,1,1)], 0.1)\n")
check("tube_3pt_faces", j["parts"]["a"]["faces"] == 26,
      str(j["parts"]["a"]))
rc, j = eval_json("a = tube([(0,0,0),(0,0,1)], [0.1,0.05])\n")
check("tube_radii_faces", j["parts"]["a"]["faces"] == 14,
      str(j["parts"]["a"]))

# merged writer keeps lights/camera; group of merged parts is
# dropped upstream too (merged node has no group tag).
rc, j = eval_glb(
    'a = box(1,1,1)\nb = sphere(0.3, at=(2,0,0))\n'
    'group("g1", ["a","b"], pivot=(1,0,0))\n'
    'light("point", at=(3,3,3), power=100)\n'
    'camera((0,-5,2), (0,0,0), fov=40)\n', "--merge")
names = [n.get("name") for n in j.get("nodes", [])]
check("merged_node", "merged" in names, str(names))
check("merged_lights",
      bool(j.get("extensions", {}).get("KHR_lights_punctual")))
check("merged_camera", len(j.get("cameras", [])) == 1)

# anim channels: translation/rotation/scale, keyframe thinning
# (linear translation and scale thin to 2 keys over 11 frames).
rc, j = eval_glb(
    "render(frames=10, fps=10)\n"
    "a = box(1,1,1) | move(t,0,0) | rot(0,0,t*90) "
    "| scale(1+t*0.5,1,1)\n")
anims = j.get("animations", [])
paths = [c["target"]["path"] for a in anims for c in a["channels"]]
check("anim_paths", sorted(paths) ==
      ["rotation", "scale", "translation"], str(paths))
keys = {}
for a in anims:
    for c, s in zip(a["channels"], a["samplers"]):
        keys[c["target"]["path"]] = j["accessors"][s["input"]]["count"]
check("anim_thinning", keys.get("translation") == 2
      and keys.get("scale") == 2, str(keys))

print("FAILURES", len(fails), fails)
sys.exit(1 if fails else 0)
