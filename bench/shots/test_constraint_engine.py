#!/usr/bin/env python3
"""Engine self-tests: manual §5 samples T01/T02/T12 + core primitives."""
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from constraint_engine import (parse_registry, build_registry, TABLE_A, cmp_min,
    PASS, FAIL, UNKNOWN, NA, pipe_slope, pipe_slope_datum, drainage_check,
    support_trace, swept_sector_hit, grid_path, Engine, summarise)
from home160_engine import MANUAL, SUPPLEMENT, build_scene, checkers, checkers_with_pack, build_deps

base_rules, base_cats = parse_registry(MANUAL)
assert len(base_rules) == 248 and len(base_cats) == 18
rules, cats, meta = build_registry(MANUAL, SUPPLEMENT)
# 248 + 43 + 32 + 15 = 338; I1 split +1, I3 P0 sub-items +2 => 341 / 23 cats
assert len(rules) == 341 and len(cats) == 23, (len(rules), cats)
assert meta["supplement"] == {"must":43, "suggest":32, "optional":15}
assert len(TABLE_A) == 18 and meta["table_a_new_rows"] == 10
by = {r.id: r for r in rules}
assert by["06.04a"].severity == "P0" and by["06.04b"].severity == "P1"  # I1
assert "06.04" not in by
assert by["16.03a"].severity == by["15.04a"].severity == "P0"          # I3
assert by["18.12"].severity == "P0"                                     # I7
assert not by["03.02"].auto_repair_allowed and "报审" in by["03.02"].repair  # I2
assert by["05.02"].repair.startswith("仅对标记为可移动且未锁定的物件")     # I2
assert "凸窗" in by["17.04"].condition and "600" in by["17.04"].condition  # I4
assert "户门不强制斜坡" in by["09.15"].exception                        # I5
assert "开关设备、控制设备、电源插座和接线盒" in by["11.02"].condition   # I8
assert "坡度基准点" in by["10.03"].params and pipe_slope_datum((0,0,1),(1,0,0),0.05,None) is None  # I9
assert "归属17.05" in by["17.05"].condition                             # I10
assert "否则NA" in by["03.10"].exception                                 # I11
titles = [by[i].title for i in ("03.14","14.08","01.11","15.12","06.05","07.08","07.05","15.06")]
assert len(set(titles)) == 8, titles                                     # I12
# I6 stage/conditional severity through Engine
eng0 = Engine(rules, {})
res,_ = eng0.evaluate({"contract":{"project":{"stage":"设计"}}, "wet_or_elderly":True})
sev = {r.rule:r.severity for r in res}
assert sev["09.14"] == "P1" and sev["15.09"] == "P0"
res,_ = eng0.evaluate({"contract":{"project":{"stage":"验收"}}})
assert {r.rule:r.severity for r in res}["09.14"] == "P0"
# locked/immovable repair candidate rejected (I2)
acc, conf = eng0.repair_trial({}, {"rule":"05.02","locked":True}, lambda t,c: None, {"furn"})
assert not acc and conf
assert [cmp_min(v, 800) for v in (799, 800, 801)] == [FAIL, PASS, PASS]  # T01
assert cmp_min(800, 800, uncertainty=2) == UNKNOWN                        # T02
pts = [(0, 0, 0.100), (1, 0, 0.070), (2, 0, 0.080)]                       # T12
assert pipe_slope(pts[0], pts[1]) > 0 and pipe_slope(pts[1], pts[2]) < 0
assert drainage_check([[3, 2], [2, 1]], {(1, 1)}) == []
assert drainage_check([[3, 1], [2, 2]], {(1, 1)}) == [(0, 1), (1, 0)]  # pits
unsup, cycles = support_trace({"a": "b", "b": "a", "c": "floor"}, {"floor"})
assert cycles and not unsup
st, hit, steps = swept_sector_hit((0, 0), 0.9, 0, 1.57, [("box", (0.4, 0.4, 0.6, 0.6))])
assert st == FAIL and hit[0] == "box", (st, hit)
st, length, _ = grid_path((0, 0, 4, 4), [(1.9, 0, 2.1, 3.0)], (0.5, 2), (3.5, 2))
assert st == PASS and length > 3
# PASS with missing evidence must downgrade to UNKNOWN (no fake green)
eng = Engine(rules, {"01.01": lambda sc: {"status": PASS, "missing": ["x"]}})
res, _ = eng.evaluate({})
assert [r for r in res if r.rule == "01.01"][0].status == UNKNOWN
# home160 full run shape
C = checkers_with_pack(None); eng = Engine(rules, C, build_deps(C))
res, dt = eng.evaluate(build_scene()); s = summarise(res)
assert s["total"] == 341 and s["executable"] == len(C) == 174
assert sum(s["by_status"].values()) == 341
assert [r.rule for r in res if r.status == FAIL] == []  # 13.06 fixed: coils avoid cabinets
assert [r for r in res if r.rule == "13.06"][0].status == PASS
print(f"OK 341 rules/23 cats (248+43+32+15+3 corrections), executable={len(C)}, "
      f"status={s['by_status']}, full={dt*1000:.0f}ms")

# ---- contract pack + five tiers + repair/undo (engine completion) ----
from constraint_contract import example_pack, validate_pack, evaluate_entry, load_pack
import copy as _copy
pack = example_pack()
assert validate_pack(pack) == [] and pack["example"] is True
assert load_pack(os.path.join(os.path.dirname(os.path.abspath(__file__)),
                              "home160_example_contract.json"))["pack_id"] == "home160-example"
bad = _copy.deepcopy(pack); del bad["entries"]["19.01"]["evidence_refs"]
assert validate_pack(bad)
expired = _copy.deepcopy(pack); expired["proofs"]["material_report"]["expiry"] = "2020-01-01"
assert evaluate_entry(expired, "19.01")["status"] == UNKNOWN  # expired evidence
assert evaluate_entry(pack, "10.03")["status"] == PASS        # slopes derived from generator
assert evaluate_entry(pack, "14.01")["status"] == PASS        # zoned net heights derived
import home160_constraints as _HC
assert min(_HC.drain_slopes_pct()) >= 1.0, _HC.drain_slopes_pct()
assert _HC.WALL_H*1000 >= 3000
assert min(_HC.ceiling_net_mm(n) for n in _HC.LIVING_ROOMS) >= 2600
assert min(_HC.ceiling_net_mm(n) for n in _HC.WET_ROOMS) >= 2200
assert evaluate_entry(pack, "17.17")["status"] == NA          # proven NA only
assert evaluate_entry(pack, "02.01") is None                  # no entry, no fake
Cp = checkers_with_pack(pack); engp = Engine(rules, Cp, build_deps(Cp))
resp, _ = engp.evaluate(build_scene(contract_pack=pack)); sp = summarise(resp)
assert sp["by_status"] == {"PASS": 138, "FAIL": 0, "UNKNOWN": 182, "NA": 21}, sp
# pack entries tagged 示例, except 14.01 whose geometry PASS is never overridden
assert all("[示例数据]" in r.detail for r in resp
           if r.rule in pack["entries"] and r.rule != "14.01"
           and r.status in (PASS, FAIL, NA))
assert [r.status for r in resp if r.rule == "14.01"] == [PASS]
# five tiers
from constraint_engine import TIERS
assert TIERS == ("极速", "轻量", "标准", "高级", "专业")
sc_pack = build_scene(contract_pack=pack)
for tier in TIERS:
    e = Engine(rules, Cp, build_deps(Cp))
    out = e.solve(sc_pack, tier, changed_categories={"furn"},
                  candidates=[{"rule": "05.02", "cost": 1, "displacement": 0.3},
                              {"rule": "03.02", "cost": 1, "displacement": 0.1},
                              {"rule": "05.02", "locked": True}],
                  apply_fn=lambda t, c: None)
    assert out["tier"] == tier and out["summary"]["total"] == 341
    if tier == "极速":
        assert out["summary"]["by_status"][UNKNOWN] > sp["by_status"][UNKNOWN]
    if tier in ("标准", "高级", "专业"):
        assert out["conflict_set"] == []  # example FAILs fixed (10.03/14.01)
    if tier in ("高级", "专业"):
        modes = [(c["rule"], c["mode"]) for c in out["repair_candidates"]]
        assert ("03.02", "preview") in modes  # opening: preview only
    if tier == "专业":
        assert out["audit_trail"]["pack_example"] is True
        assert len(out["audit_trail"]["rules"]) == 341 and e.audit_log
# repair permission / apply / undo / redo on a toy scene
toy_rules = [r for r in rules if r.id in ("05.02", "03.02")]
toy = Engine(toy_rules, {"05.02": lambda sc: {"status": PASS if sc.get("fixed") else FAIL},
                         "03.02": lambda sc: {"status": PASS}})
assert toy.repair_permission({"rule": "05.02"}) == "auto"
assert toy.repair_permission({"rule": "03.02"}) == "preview"
assert toy.repair_permission({"rule": "05.02", "locked": True}) == "preview"
scene0 = {"fixed": False}
scene1, acc, conf, mode = toy.apply_repair(
    scene0, {"rule": "05.02"}, lambda t, c: t.__setitem__("fixed", True))
assert acc and mode == "auto" and scene1["fixed"] and not scene0["fixed"]
back = toy.undo(scene1); assert back == {"fixed": False}
fwd = toy.redo(back); assert fwd == {"fixed": True}
# candidate introducing new hard FAIL is rejected, undo stack unchanged
toy2 = Engine(toy_rules, {"05.02": lambda sc: {"status": PASS if sc.get("fixed") else FAIL},
                          "03.02": lambda sc: {"status": FAIL if sc.get("fixed") else PASS}})
acc, conf = toy2.repair_trial({"fixed": False}, {"rule": "05.02"},
                              lambda t, c: t.__setitem__("fixed", True), set())
assert not acc and conf == ["03.02"] and not toy2.undo_stack
print(f"OK contract pack entries={len(pack['entries'])} example-run={sp['by_status']} tiers=5")
