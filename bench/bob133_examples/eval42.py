#!/usr/bin/env python3
"""Eval the 42 upstream Bob v1.3.3 examples with our bob only.
No upstream binary is run. Records rc/ok/parts/faces/watertight
plus full normalized JSON for before/after name-set comparison.
Usage: eval42.py <bob-binary> <out.json> [name ...]"""
import json, os, subprocess, sys

NAMES = ("acoustic_guitar alpine_valley animation bicycle bird_flight "
         "breakfast_photo buildings camera_lens character character_real "
         "emissive_lights evening_round furnace_test game_character "
         "game_kit gear_train hdri_lighting interior_table kit_real "
         "material_spheres night_skyline office_chair outdoor_sun_sky "
         "photo_textures physical_sky_sunset pond pond_real rounded_edges "
         "shader_showcase sketch_hinge sneaker studio_product table_lamp "
         "teapot terrain_alpine terrain_mountains threejs_scene tree "
         "tree_real v8_engine walk_cycle wear_and_dirt").split()

def main():
    bob, out_path = sys.argv[1], sys.argv[2]
    names = sys.argv[3:] or NAMES
    root = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                        "..", "..", "examples")
    out = {}
    for n in names:
        f = os.path.join(root, n + ".pipe")
        try:
            p = subprocess.run([bob, "eval", "--json", f],
                               capture_output=True, text=True,
                               timeout=300, cwd=root)
            lines = p.stdout.strip().splitlines()
            j = {}
            if lines:
                try:
                    j = json.loads(lines[-1])
                except json.JSONDecodeError:
                    j = {"unparsed": lines[-1][:500]}
            j.pop("elapsed_ms", None)
            parts = j.get("parts", {})
            faces = sum(v.get("faces", 0) for v in parts.values()) \
                if isinstance(parts, dict) else 0
            wt = all(v.get("watertight", True) for v in parts.values()) \
                if parts else None
            print(f"{n} rc={p.returncode} ok={j.get('ok')} "
                  f"parts={len(parts)} faces={faces} wt={wt} "
                  f"err={p.stderr.strip()[:160]!r}", flush=True)
            out[n] = {"rc": p.returncode, "json": j,
                      "stderr": p.stderr.strip()}
        except subprocess.TimeoutExpired:
            print(f"{n} TIMEOUT", flush=True)
            out[n] = {"rc": "timeout", "json": {}, "stderr": ""}
        json.dump(out, open(out_path, "w"), indent=1, sort_keys=True)

if __name__ == "__main__":
    main()
