#!/usr/bin/env python3
"""Probe for Bob v1.3.3 tools copied in segment E (MCP/live/blender/cad/
installers/reel/skills/docs/examples). Verbatim MIT upstream files;
this probe only checks they run against our ./bob. Full upstream
suites: tools/mcp/test_mcp.py (3 known fails, see docs/BOB_UPSTREAM.md)
and bench/bob133_corpus test_live.py staged (21/23, 1 skip)."""
import json
import os
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
BOB = os.path.join(ROOT, "bob")
fails = []


def check(cond, name):
    print(("ok  " if cond else "FAIL"), name)
    if not cond:
        fails.append(name)


for rel in ("tools/mcp/bob-mcp.py", "tools/live/bob-live.py", "tools/live/bob-live.html",
            "tools/blender/bob_import.py", "tools/bob_cad.py", "tools/install.sh",
            "tools/install.ps1", "tools/reel/reel.py", "skills/bob/SKILL.md",
            "skills/bob/scenes.md", "docs/FAQ.md", "docs/FBX.md", "docs/3d-printing.md",
            "bench/fuzz.py", "bench/tokens.py", "bench/compare.py", "bench/live_view.js"):
    check(os.path.isfile(os.path.join(ROOT, rel)), "present " + rel)

env = dict(os.environ, BOB=BOB)
p = subprocess.Popen([sys.executable, os.path.join(ROOT, "tools/mcp/bob-mcp.py")],
                     stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True, env=env, cwd="/tmp")


def send(obj):
    p.stdin.write(json.dumps(obj) + "\n")
    p.stdin.flush()
    return json.loads(p.stdout.readline())


r = send({"jsonrpc": "2.0", "id": 1, "method": "initialize",
          "params": {"protocolVersion": "2025-11-25", "capabilities": {},
                     "clientInfo": {"name": "probe", "version": "0"}}})
check(r["result"]["serverInfo"]["name"] == "bob", "mcp initialize")
p.stdin.write(json.dumps({"jsonrpc": "2.0", "method": "notifications/initialized"}) + "\n")
p.stdin.flush()
r = send({"jsonrpc": "2.0", "id": 2, "method": "tools/list", "params": {}})
check([t["name"] for t in r["result"]["tools"]] ==
      ["spec", "eval", "render", "live_preview", "inspect"], "mcp tools/list")
r = send({"jsonrpc": "2.0", "id": 3, "method": "tools/call",
          "params": {"name": "eval", "arguments": {"script": "b = box(1)\n"}}})
check(not r["result"].get("isError") and "WT=ok" in r["result"]["content"][0]["text"],
      "mcp eval box WT=ok")
p.kill()

for rel in ("examples/animation.pipe", "examples/breakfast_photo.pipe",
            "examples/character.pipe", "examples/character_real.pipe",
            "examples/game_character.pipe", "examples/material_spheres.pipe",
            "examples/rounded_edges.pipe", "examples/table_lamp.pipe",
            "examples/terrain_mountains.pipe", "examples/threejs_scene.pipe"):
    r = subprocess.run([BOB, "eval", "-q", os.path.join(ROOT, rel)],
                       capture_output=True, text=True, timeout=60)
    check(r.returncode == 0, "eval " + rel)

print("FAILURES", len(fails), fails)
sys.exit(1 if fails else 0)
