#!/usr/bin/env python3
"""window_custom 自测: spec §4 A/B/C + 分层BOM + 同版号."""
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import window_custom as W

def main():
    rep = W.run_prototype()
    a = rep["A_resize"]
    assert a["before"] == [550, 1060.0, 550] and a["after"] == [550, 1260.0, 550], a
    assert a["outer"] == [2380, 2580] and a["mid_area_m2"] == [1.4416, 1.7136]
    assert a["perimeter_m"] == [7.72, 8.12] and "-40" in a["reject_1300"]
    b, bf = rep["B_faucet_hit"], rep["B_faucet_far"]
    assert b["status"] == "FAIL" and b["conflict_angle_deg"] == 45.0 \
        and b["engine_swept_hit"] is True, b
    assert bf["status"] == "PASS" and bf["engine_swept_hit"] is False, bf
    assert rep["B_right_opening"]["ids_unchanged"]
    assert rep["B_right_opening"]["faucet_after"]["status"] == "PASS"
    assert rep["batch_handles"] == {"SASH-L": "SLIM", "SASH-R": "LONG-300"}, \
        rep["batch_handles"]  # 批改保留单扇覆盖
    assert not any("SASH-L" in i for i in rep["C_left_fixed_hw_ids"]), \
        rep["C_left_fixed_hw_ids"]  # 左改固定五金退出
    assert rep["delivery"]["same_version"]
    layers = rep["bom_layers"]
    assert [l["layer"] for l in layers] == ["型材层", "玻璃层", "五金层",
                                            "纱扇层", "密封胶条层", "遮板层"]
    assert abs(sum(l["subtotal"] for l in layers) - rep["bom_total"]) < 0.01
    cons = {c["id"]: c["status"] for c in rep["constraints"]}
    assert cons["04.08"] == "PASS" and cons["W01"] == "PASS" \
        and cons["W07"] == "UNKNOWN" and cons["W08"] == "PASS", cons
    # 全规格数据模型齐
    for t in ("casement_in", "sliding", "folding", "fixed", "screen", "corner_bay"):
        assert t in W.OPENING_TYPES
    for f in rep["files"] + ["window_custom_report.json"]:
        assert os.path.getsize(os.path.join(W.HERE, f)) > 0, f
    # 弧型: 弧面/拱顶/曲边
    arep = W.run_arc_prototype()
    cv, ar, ff = arep["curved"], arep["arched"], arep["freeform"]
    assert abs(cv["arc_mm"] - 2627.4) < 1 and abs(cv["sagitta_mm"] - 458.4) < 1, cv
    assert abs(cv["theta_deg"] - 83.62) < 0.1 and cv["net_clear_mm"] == 2280
    assert abs(sum(c["glass_area_m2"] for c in cv["cells"])
               - cv["glass_area_m2"]) < 0.01
    assert abs(ar["radius_mm"] - 2000) < 1 and abs(ar["arc_mm"] - 2574.0) < 2, ar
    assert ar["glass_area_m2"] > 3.0 and ff["top_len_mm"] > 2400 \
        and ff["glass_area_m2"] > 3.3, (ar, ff)
    assert arep["sweep_hit"]["status"] == "FAIL" \
        and arep["sweep_hit"]["engine_swept_hit"] is True, arep["sweep_hit"]
    assert arep["sweep_far"]["status"] == "PASS"
    assert "直径" in arep["reject_chord"]
    acons = {c["id"]: c["status"] for c in arep["constraints"]}
    assert acons["W-ARC-R"] == "PASS" and acons["17.04"] == "PASS" \
        and acons["W07"] == "UNKNOWN" and acons["W08"] == "PASS" \
        and acons["18.13"] == "PASS", acons
    assert arep["delivery"]["same_version"]
    assert [l["layer"] for l in arep["bom_layers"]] == \
        ["型材层", "玻璃层", "五金层", "纱扇层", "密封胶条层", "遮板层"]
    assert abs(sum(l["subtotal"] for l in arep["bom_layers"])
               - arep["bom_total"]) < 0.01
    for f in arep["files"] + ["window_arc_report.json"]:
        assert os.path.getsize(os.path.join(W.HERE, f)) > 0, f
    print("test_window_custom PASS", rep["delivery"], "bom_total", rep["bom_total"],
          "arc", arep["delivery"], "arc_bom_total", arep["bom_total"])

if __name__ == "__main__":
    main()
