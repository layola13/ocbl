"""Tests: H001-H150 registry, thickness rule, assets, closure, A/B cases."""
import json, math, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from floorplan_editor import (Editor, Wall, Asset, ASSET_TYPES, RULES,
                              FloorplanError, build_home160)

def raises(fn):
    try: fn()
    except FloorplanError: return True
    return False

# registry complete
assert len(RULES) == 150 and set(RULES) == {f"H{i:03d}" for i in range(1, 151)}
assert all(v["name"] for v in RULES.values())

# 所有墙都要有厚度: defaults + zero rejected + thick polygon
e = Editor()
w_out = e.add_wall((0, 0), (4000, 0), wall_type="外墙")
w_in = e.add_wall((0, 3000), (4000, 3000), wall_type="内墙")
assert w_out.thickness == 240 and w_in.thickness == 120
assert raises(lambda: e.add_wall((0, 0), (1000, 0), thickness=0))
assert raises(lambda: e.add_wall((0, 0), (1000, 0), thickness=-5))
assert raises(lambda: Wall("X", (0, 0), (1000, 0), thickness=0))
assert raises(lambda: e.set_thickness(w_in.id, 0))
poly = w_out.polygon(); assert len(poly) == 4
ys = [p[1] for p in poly]; assert max(ys)-min(ys) == 240  # thick, not line

# 定位线 cycle 中内外交替 + offsets
assert [e.cycle_location() for _ in range(3)] == ["内", "外", "中"]
assert Wall("A", (0, 0), (1000, 0), 200, location="中").offset_range() == (-100, 100)
assert Wall("A", (0, 0), (1000, 0), 200, location="内").offset_range() == (0, 200)
assert Wall("A", (0, 0), (1000, 0), 200, location="外").offset_range() == (-200, 0)

# orthogonal lock + snap endpoints/intersections
e2 = Editor(); e2.orthogonal = True
w = e2.add_wall((0, 0), (3000, 400)); assert w.p2 == (3000, 0)
e2.add_wall((1500, -1000), (1500, 1000))
assert e2.snap((1490, 10))[1].startswith("intersection")
assert e2.snap((10, 10))[1].startswith("endpoint")

# B01 rect net/centre/outer; room closure + net area of thickness
e3 = Editor(); e3.add_rect_room(0, 0, 3800, 3200, thickness=200)
rooms = e3.rooms(); assert len(rooms) == 1
assert abs(rooms[0].gross_area_m2-12.16) < 0.01
assert abs(rooms[0].net_area_m2-10.80) < 0.05, rooms[0].net_area_m2  # 3600x3000
assert e3.closure_diagnostics() == []

# split/connect/align/lock, H043/H047/B05
e4 = Editor(); a = e4.add_wall((0, 0), (5000, 0), thickness=120)
e4.add_opening(a.id, "平开窗", offset=2800, width=1200)
assert raises(lambda: e4.split_wall(a.id, 0))
assert raises(lambda: e4.split_wall(a.id, 3200))       # through window
left, right = e4.split_wall(a.id, 2000)
op = list(e4.openings.values())[0]
assert op.host == right.id and op.offset == 800        # [800,2000] local
merged = e4.connect_walls(left.id, right.id); assert abs(merged.length-5000) < 1
b = e4.add_wall((5000, 0), (8000, 0), thickness=240)
assert raises(lambda: e4.connect_walls(merged.id, b.id))  # thickness differs
e4.lock([merged.id]); assert raises(lambda: e4.set_length(merged.id, 4000))
assert raises(lambda: e4.lock([merged.id, op.id]))        # 墙与门窗混锁

# arc B02, sloped B03
assert raises(lambda: Editor().add_arc_wall((0, 0), (2400, 0), radius=1000))
arc = Editor().add_arc_wall((0, 0), (2400, 0), sagitta=400)
assert abs(arc.radius-2000) < 1
e5 = Editor(); sl = e5.add_wall((0, 0), (3000, 4000))
assert sl.length == 5000
assert e5.add_dimension((0, 0), (3000, 4000), "对齐")["value"] == 5000
assert e5.add_dimension((0, 0), (3000, 4000), "线性")["value"] == 4000

# height conversion H037-H039
e6 = Editor(storey_height=2800); w = e6.add_wall((0, 0), (3000, 0))
e6.set_wall_height(w.id, 1200); assert w.wall_type == "矮墙"
e6.set_wall_height(w.id, 2800); assert w.wall_type == "内墙"
assert raises(lambda: e6.set_wall_height(w.id, 3000))
e6.set_wall_height(w.id, 3000, confirm_sync=True); assert e6.storey_height == 3000

# openings anchored, no 凭空/穿墙, cut through thickness, assets all types
e7 = Editor(); host = e7.add_wall((0, 0), (6000, 0), wall_type="外墙")
assert raises(lambda: e7.add_opening("NOPE", "平开门"))
assert raises(lambda: e7.add_opening(host.id, "平开门", offset=5500, width=900))
for kind in ASSET_TYPES:
    a_ = Asset(kind, 1200, 2100)
    assert a_.plan_shapes(240) and a_.elevation_shapes(), kind
door = e7.add_opening(host.id, "平开门", offset=1000, width=900)
cut = e7.opening_polygon(door)
ys = [p[1] for p in cut]; assert max(ys)-min(ys) == 240   # through thickness
shapes = e7.opening_asset_plan(door)
assert any(s == "polyline" for s, _ in shapes)            # swing arc
assert Asset("平开门", 900, 2100).leaf_thickness == 40
assert Asset("双开门", 1600, 2100).swing_clearance() == 800
# swing clearance hit: wall in swing zone
e7.add_wall((1000, 500), (3000, 500), encloses=False)
assert e7.swing_check(door.id), "swing should hit partition"

# structures, outdoor crossing, splits
e8 = build_home160()
assert len(e8.rooms()) == 6 and e8.closure_diagnostics() == []
assert all(w.thickness > 0 for w in e8.walls.values())
assert all(r.net_area_m2 < r.gross_area_m2 for r in e8.rooms())
assert abs(sum(r.gross_area_m2 for r in e8.rooms())-160) < 0.1
assert raises(lambda: e8.add_outdoor([(15000, 5000), (18000, 5000),
                                      (18000, 8000), (15000, 8000)]))
e8.add_outdoor([(17000, 0), (20000, 0), (20000, 4000), (17000, 4000)])
e8.split_room([(3000, 0), (3000, 10000)], "仅地面")
assert len(e8.rooms()) == 7

# multi-floor align B06, flip/copy, layers, undo
e9 = Editor(); e9.add_floor("2F"); e9.current_floor = "2F"
w = e9.add_wall((1200, 800), (4200, 800))
res = e9.align_floor("2F", (1200, 800), (1500, 600))
assert res["delta"] == (300, -200) and w.p1 == (1500, 600)
e10 = build_home160(); n0 = len(e10.walls)
e10.save_original(); e10.mark_demolition(list(e10.walls)[0])
new = e10.add_new_wall_same_place(list(e10.walls)[0])
view = e10.demolition_view(); assert view["demolition"] and view["new"]
e10.flip(axis_x=8000)
assert e10.undo() and e10.redo()
copied = e10.copy_objects([new.id], (0, 0), (0, 20000)); assert copied

# evaluate: no fake PASS for unknown, summary sane
ev = e8.evaluate(); assert len(ev) == 150
assert all(v["status"] in ("PASS", "FAIL", "UNKNOWN", "NA") for v in ev.values())
assert all(v["status"] == "UNKNOWN" for v in ev.values() if not v["executable"])
summ = e8.summary(); assert summ.get("PASS", 0) >= 60, summ

# SVG uses thick polygons + assets; JSON roundtrip; vector2d integration
svg = e8.export_svg()
assert "<polygon" in svg and "客厅" in svg and "㎡" in svg
assert svg.count("<polygon") >= len(e8.walls)
d = e8.to_json(); e8b = Editor.from_json(json.loads(json.dumps(d)))
assert len(e8b.walls) == len(e8.walls) and len(e8b.rooms()) >= 6
sym = e8.to_vector2d()
assert sym is None or sym.name == "floorplan"
print("test_floorplan_editor PASS", summ)

# architectural dimensions: values true to geometry, no circle in demo SVG
e11 = build_home160(); dc = e11.dimension_chains()
assert dc["total_x"] == 16000 and dc["total_y"] == 10000, dc
assert dc["x"][2]["segments"] == [16000] and dc["y"][2]["segments"] == [10000]
assert dc["x"][1]["segments"] == [6000, 5000, 5000]          # 轴线
assert dc["y"][1]["segments"] == [3000, 3000, 4000]
assert dc["x"][0]["segments"] == [2000, 1000, 5000, 1800, 6200]  # 洞口定位 south
assert sum(dc["x"][0]["segments"]) == 16000
assert dc["y"][0]["segments"] == [5200, 1800, 3000]          # 飘窗 west
assert dc["wall_thicknesses"] == [120, 240]
assert all(o["width"] > 0 and o["edge_distance"] >= 0 for o in dc["openings"])
svg11 = e11.export_svg()
assert "<circle" not in svg11
for token in ('data-row="洞口定位"', 'data-row="轴线"', 'data-row="总尺寸"',
              'class="dim-tick"', 'class="extension"', 'data-dim-value="16000"',
              'data-dim-value="10000"', '墙厚240', '墙厚120', '离边2000',
              '净面积', '比例尺 1:100 / 1:50', 'N 北', '图名：户型平面图',
              '比例 1:100', '单位 mm', '柱 400x400'):
    assert token in svg11, token
print("dimensions PASS", dc["x"], dc["y"])
