#!/usr/bin/env python3
"""柜体与门窗定制自测: 手册T01-T06/T21 + 四份数据/五种尺寸/80条/A-B-A."""
import copy, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cabinet_custom as cab

def main():
    design = cab.default_design()
    # 注册表80条 C01-C80 无漏无重
    reg = cab.build_cabinet_registry()
    assert len(reg) == 80, len(reg)
    assert [r["id"] for r in reg] == [f"C{i:02d}" for i in range(1, 81)]
    # A厂派生 (手册5.2)
    rel_a = cab.release(design, cab.POLICIES["A"])
    da = rel_a["derived"]["dims"]
    assert da["right_net_mm"] == 646 and da["door_w_mm"] == 597
    assert da["drawer_box_w_mm"] == 621 and da["top_bottom_w_mm"] == 1164
    assert da["divider_h_mm"] == 2064 and da["layer_clear_h_mm"] == 1023
    assert da["seam_offset_from_divider_center_mm"] == 73  # T04偏离量
    # B厂派生真实改变
    rel_b = cab.release(design, cab.POLICIES["B"])
    db = rel_b["derived"]["dims"]
    assert db["right_net_mm"] == 640 and db["door_w_mm"] == 596
    assert db["drawer_box_w_mm"] == 614 and db["top_bottom_w_mm"] == 1160
    assert db["divider_h_mm"] == 2060 and db["layer_clear_h_mm"] == 1020
    diffs = cab.diff_releases(rel_a, rel_b)
    assert len(diffs) >= 10, diffs
    assert any(d["field"] == "dims.right_net_mm" for d in diffs)
    # B导轨装不下报少多少: 614 < 620 少6
    c34b = [r for r in rel_b["rules"] if r["rule"] == "C34"][0]
    assert c34b["status"] == cab.FAIL and "少6" in c34b["detail"], c34b
    c34a = [r for r in rel_a["rules"] if r["rule"] == "C34"][0]
    assert c34a["status"] == cab.PASS
    # 切回A逐项一致 (尺寸/用料/价格/生产/哈希)
    rel_a2 = cab.release(design, cab.POLICIES["A"])
    assert cab.identical(rel_a, rel_a2)
    assert rel_a["bom"] == rel_a2["bom"] and rel_a["quote"] == rel_a2["quote"]
    # 稳定ID跨厂不变
    assert [p["id"] for p in rel_a["derived"]["parts"]] == \
           [p["id"] for p in rel_b["derived"]["parts"]]
    kids = cab.split_part(rel_a["derived"]["parts"][0])
    assert [k["id"] for k in kids] == ["SIDE-L.a", "SIDE-L.b"]
    assert all(k["source_id"] == "SIDE-L" for k in kids)
    # 五种尺寸齐全且不混用
    assert set(rel_a["derived"]["sizes"]) == set(cab.SIZE_KINDS)
    assert rel_a["derived"]["sizes"]["site_net"] == [1240, 2700]
    assert rel_a["derived"]["sizes"]["finished"] == [1200, 2100, 580]
    for p in rel_a["derived"]["parts"]:
        assert set(p["sizes"]) == set(cab.SIZE_KINDS)
        assert p["sizes"]["finished"] and p["sizes"]["production"]
    # 四份数据分离
    assert set(rel_a) >= {"design", "policy", "derived", "snapshot_hash"}
    assert rel_a["design"]["bays"][0]["net_w_mm"] == 500  # 意图跨厂保留
    assert rel_b["design"] == rel_a["design"]
    # 规则判定分布: 可执行真判 + UNKNOWN不假绿 + NA有据
    from collections import Counter
    ca, cb = Counter(r["status"] for r in rel_a["rules"]), \
        Counter(r["status"] for r in rel_b["rules"])
    assert sum(ca.values()) == 80 and ca[cab.PASS] >= 25, ca
    assert ca[cab.UNKNOWN] >= 20 and ca[cab.NA] >= 10, ca
    assert cb[cab.FAIL] >= 1  # B导轨
    # T02: A加18垫板 603 差17 所需右格663
    d2 = copy.deepcopy(design); d2["drawer"]["spacer_mm"] = 18
    rel2 = cab.release(d2, cab.POLICIES["A"])
    assert rel2["derived"]["dims"]["drawer_box_w_mm"] == 603
    c34 = [r for r in rel2["rules"] if r["rule"] == "C34"][0]
    assert c34["status"] == cab.FAIL and "少17" in c34["detail"]
    assert "663" in c34["detail"]
    # T04: 要求中缝落板则FAIL偏离73, 不静默移板
    pol = copy.deepcopy(cab.POLICIES["A"]); pol["seam_support_required"] = True
    rel4 = cab.release(design, pol)
    c27 = [r for r in rel4["rules"] if r["rule"] == "C27"][0]
    assert c27["status"] == cab.FAIL and c27["measured"] == 73
    # T21报价: 2.52x800+80=2096
    assert rel_a["quote"]["area_m2"] == 2.52
    assert rel_a["quote"]["total"] == 2096.0
    # 分层BOM+生产对账
    assert rel_a["reconcile"]["ok"] and rel_b["reconcile"]["ok"]
    assert [l["layer"] for l in rel_a["bom"]["layers"]] == \
        ["板材层", "门板层", "背板层", "五金层", "封边层"]
    # 门窗复用
    win = cab.window_series_material()
    assert win["series"] == "SYS60" and win["bom_total"] > 0
    assert win["rules"].get(cab.UNKNOWN, 0) >= 1  # W07不假绿
    # 验收产物
    rep, *_ = cab.run_acceptance()
    assert rep["back_to_A_identical"] and rep["registry"] == 80
    print(f"PASS cabinet_custom A右格646抽盒621门597 BOM¥{rel_a['bom']['total']} "
          f"报价¥{rel_a['quote']['total']}; B右格640抽盒614少6 FAIL "
          f"BOM¥{rel_b['bom']['total']} 报价¥{rel_b['quote']['total']}; "
          f"差异{len(diffs)}项; 切回A逐项一致; 规则A{dict(ca)} B{dict(cb)}; "
          f"门窗SYS60 BOM¥{win['bom_total']}")

if __name__ == "__main__":
    main()
