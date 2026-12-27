"""Scene display-list JSON v1 round-trip test (SCENE_FORMAT.md)."""
import json
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from vector_engine import (Recorder, replay_svg, export_scene_json,
                           import_scene_json, ops_to_scene_dict,
                           scene_dict_to_ops, SCENE_FORMAT)
from gen_floorplan_hq import scene, W, H

HERE = os.path.dirname(os.path.abspath(__file__))
path = os.path.join(HERE, "floorplan_hq160.json")

rec = Recorder()
scene(rec, mark=rec.mark)
data = export_scene_json(rec.ops, W, H, path, name="floorplan_hq160")
assert data["format"] == SCENE_FORMAT and data["version"] == 1
assert data["units"] == "mm"
assert data["coordinate"]["origin"] == "top-left"
assert data["canvas"] == {"width": W, "height": H,
                           "background": "#faf7f0"}
assert len(data["ops"]) == len(rec.ops) == 673
assert data["ops"][0]["id"] == "op-0000"
assert all(o["layer"] == o["section"] for o in data["ops"])
kinds = {o["kind"] for o in data["ops"]}
assert kinds <= {"rect", "ellipse", "line", "polygon", "arc",
                 "text", "text_rot"}, kinds

ops2, canvas, data2 = import_scene_json(path)
assert canvas["width"] == W and len(ops2) == 673
# re-export of reimported ops is identical JSON data
assert ops_to_scene_dict(ops2, W, H, name="floorplan_hq160") == data
# replayed SVG geometry identical element-for-element
svg1 = replay_svg(rec.ops, W, H)
svg2 = replay_svg(ops2, W, H)
assert svg1.parts == svg2.parts, "SVG replay differs after round-trip"
# and identical to the shipped floorplan_hq160.svg body
shipped = open(os.path.join(HERE, "floorplan_hq160.svg"),
               encoding="utf-8").read()
for part in svg2.parts:
    assert part in shipped

# aliases + loud errors
alias = {"format": SCENE_FORMAT, "version": 1, "units": "mm",
         "canvas": {"width": 100, "height": 100, "background": "#fff"},
         "ops": [{"id": "op-0000", "seq": 0, "section": "s",
                  "kind": "circle",
                  "geometry": {"cx": 50, "cy": 50, "radius": 10},
                  "style": {"fill": "#ff0000", "opacity": 0.5}}]}
ops3 = scene_dict_to_ops(alias)
assert ops3[0].kind == "ellipse" and ops3[0].args == (40, 40, 20, 20)
for bad in ({"format": "nope", "version": 1, "ops": []},
            {"format": SCENE_FORMAT, "version": 99, "ops": []}):
    try:
        scene_dict_to_ops(bad)
        raise AssertionError("bad scene accepted")
    except ValueError:
        pass

size = os.path.getsize(path)
print(f"test_scene_format PASS 673 ops round-trip SVG identical, "
      f"floorplan_hq160.json {size}B")
