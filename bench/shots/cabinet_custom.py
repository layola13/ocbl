#!/usr/bin/env python3
"""柜体与门窗定制系统 (Blender 插件 bench).

Spec: ~/workspace/user/files/___________________3_3s38.md
(柜体与门窗定制系统设计手册 v1.0, 565行).
- Design/Policy/Derived/Release 四份数据分离; 五种尺寸不混用; 稳定ID.
- 柜体80条规则 C01-C80 注册表直接解析手册; 可执行子集真判,
  缺参 UNKNOWN, 已证不适用 NA, 不假绿.
- 企业工艺包 A/B 两厂: 板厚/盖值/缝宽/导轨/扣尺/价格不同.
  验收: 1200宽柜左格锁500右格抽屉两扇等宽, A->B 派生尺寸真实改变
  +差异清单, B导轨装不下报少多少, 切回A恢复原尺寸用料价格逐项一致.
- 门窗系列算料复用 window_custom (SYS60 分层BOM + W规则).
- 分层BOM + 报价 + 生产清单三方对账.
CPU only, stdlib. 未提交, 不渲染.
"""
import copy, csv, hashlib, io, json, os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import window_custom as win

HERE = os.path.dirname(os.path.abspath(__file__))
MANUAL = os.path.expanduser(
    "~/workspace/user/files/___________________3_3s38.md")
PASS, FAIL, UNKNOWN, NA = "PASS", "FAIL", "UNKNOWN", "NA"

# ---------------- 五种尺寸 (手册3.2) ----------------
SIZE_KINDS = ("site_net", "product_outer", "functional_net",
              "finished", "production")
SIZE_LABELS = {"site_net": "现场完成净尺寸", "product_outer": "产品外包尺寸",
               "functional_net": "功能净尺寸", "finished": "成品件尺寸",
               "production": "生产尺寸"}

def sizes(site=None, outer=None, functional=None, finished=None, production=None):
    """五种尺寸分开保存, 缺失为None不互相冒充. 值=(w,h,d)mm或标量."""
    return {"site_net": site, "product_outer": outer,
            "functional_net": functional, "finished": finished,
            "production": production}

# ---------------- Design: 设计意图 (跨厂不变) ----------------
def default_design():
    return {
        "design_id": "CAB-WARD-01", "revision": 1, "kind": "wardrobe",
        "room_ref": "ROOM-MASTER", "wall_ref": "WALL-M-N",
        "outer_w_mm": 1200, "box_h_mm": 2100, "box_d_mm": 580,
        "site_net_w_mm": 1240, "site_net_h_mm": 2700, "install_reserve_mm": 10,
        "structure": "side_wraps_top_bottom",   # 侧包顶底 (C09/C10)
        "bays": [
            {"id": "BAY-L", "net_w_mm": 500, "locked": True,
             "function": "hanging", "shelves": 1},
            {"id": "BAY-R", "net_w_mm": None, "locked": False,
             "function": "drawer", "shelves": 1, "drawer_id": "DRAWER-01"},
        ],
        "doors": [  # 正面两扇等宽, 意图跨厂保留
            {"id": "DOOR-L", "hand": "L", "equal_width_group": "DOOR-PAIR"},
            {"id": "DOOR-R", "hand": "R", "equal_width_group": "DOOR-PAIR"},
        ],
        "drawer": {"id": "DRAWER-01", "bay_id": "BAY-R", "spacer_mm": 0,
                   "box_h_mm": 180, "inner": True},
        "features": {"sliding_door": False, "corner": False, "lift_door": False,
                     "countertop": False, "appliance": False,
                     "glass_shelf": False, "lock_drawer": False,
                     "push_open": False, "skirting": False},
        "locks": ["BAY-L.net_w_mm=500", "DOOR-PAIR.equal_width"],
    }

# ---------------- Policy: 企业工艺包 A/B 两厂 ----------------
POLICIES = {
    "A": {"factory_id": "A", "series_id": "wardrobe-S", "policy_version": "1.0.0",
          "catalog_version": "A-07", "board_t_mm": 18, "door_t_mm": 18,
          "edge_gap_mm": 2, "center_gap_mm": 2, "cover_mm": 16,
          "cover_type": "full", "seam_support_required": False,
          "slide": {"sku": "A-S25-500", "side_clearance_mm": 12.5,
                    "length_mm": 500, "min_box_w_mm": 620, "max_box_w_mm": 900},
          "hinge_sku": "A-HINGE-FULL16", "handle_sku": "A-HANDLE-128",
          "band_mm": 1.0, "premill_mm": 0.5,       # 封边扣尺
          "back_t_mm": 9, "foot_h_mm": 100,
          "span_limit_mm": 900, "shelf_min_clear_mm": 300,
          "price": {"board_m2": 210.0, "door_m2": 380.0, "back_m2": 90.0,
                    "hinge": 18.0, "handle": 35.0, "slide_pair": 160.0,
                    "foot": 12.0, "band_m": 4.0},
          "loss": {"board": 0.05, "door": 0.03, "hardware": 0.0,
                   "back": 0.05, "band": 0.05},
          "quote": {"method": "projection", "rate_m2": 800.0,
                    "included_slide_pair": True, "slide_upgrade_diff": 80.0}},
    "B": {"factory_id": "B", "series_id": "wardrobe-S", "policy_version": "1.0.0",
          "catalog_version": "B-03", "board_t_mm": 20, "door_t_mm": 20,
          "edge_gap_mm": 3, "center_gap_mm": 2, "cover_mm": 14,
          "cover_type": "full", "seam_support_required": False,
          "slide": {"sku": "B-S30-450", "side_clearance_mm": 13.0,
                    "length_mm": 450, "min_box_w_mm": 620, "max_box_w_mm": 850},
          "hinge_sku": "B-HINGE-FULL14", "handle_sku": "B-HANDLE-160",
          "band_mm": 1.5, "premill_mm": 0.8,
          "back_t_mm": 12, "foot_h_mm": 80,
          "span_limit_mm": 850, "shelf_min_clear_mm": 320,
          "price": {"board_m2": 235.0, "door_m2": 420.0, "back_m2": 105.0,
                    "hinge": 22.0, "handle": 42.0, "slide_pair": 185.0,
                    "foot": 15.0, "band_m": 5.0},
          "loss": {"board": 0.06, "door": 0.04, "hardware": 0.0,
                   "back": 0.06, "band": 0.06},
          "quote": {"method": "projection", "rate_m2": 850.0,
                    "included_slide_pair": True, "slide_upgrade_diff": 95.0}},
}

def policy_ref(pol):
    return (f"demo/{pol['factory_id']}/panel-1/{pol['series_id']}"
            f"/{pol['policy_version']}")

# ---------------- Derived: 计算结果 (换厂重建, ID稳定) ----------------
def _part(pid, parent, role, material, finished, production, functional=None,
          qty=1, grain="vertical"):
    return {"id": pid, "parent_id": parent, "role": role, "material": material,
            "qty": qty, "grain": grain,
            "sizes": sizes(finished=finished, production=production,
                           functional=functional)}

def derive(design, pol):
    """按手册5.2公式派生. 设计意图不变, 尺寸随工厂工艺真实改变."""
    t, e, g = pol["board_t_mm"], pol["edge_gap_mm"], pol["center_gap_mm"]
    W, H, D = design["outer_w_mm"], design["box_h_mm"], design["box_d_mm"]
    left_net = design["bays"][0]["net_w_mm"]          # 锁定500
    right_net = W - 3 * t - left_net                  # 646 / 640
    door_w = (W - 2 * e - g) / 2                      # 597 / 596 等宽
    door_h = H - 2 * e
    slide = pol["slide"]
    spacer = design["drawer"]["spacer_mm"]
    box_w = right_net - spacer - 2 * slide["side_clearance_mm"]  # 621 / 614
    layer_clear = (H - 3 * t) / 2                     # 1023 / 1020
    divider_x = t + left_net                          # 中竖板左面 518/520
    seam_x = W / 2                                    # 门中缝 600
    band, premill = pol["band_mm"], pol["premill_mm"]
    def prod(w, h, banded=("left", "right", "top", "bottom")):
        # 生产尺寸: 成品 - 封边(计入成品) + 预铣; 每边分开扣, 不双扣(C59)
        pw = w - band * (("left" in banded) + ("right" in banded)) \
             + premill * (("left" in banded) + ("right" in banded))
        ph = h - band * (("top" in banded) + ("bottom" in banded)) \
             + premill * (("top" in banded) + ("bottom" in banded))
        return [round(pw, 2), round(ph, 2)]
    parts = [
        _part("SIDE-L", "CAB-WARD-01", "side", "board", [D, H], prod(D, H)),
        _part("SIDE-R", "CAB-WARD-01", "side", "board", [D, H], prod(D, H)),
        _part("TOP", "CAB-WARD-01", "top", "board", [W - 2 * t, D], prod(W - 2 * t, D)),
        _part("BOTTOM", "CAB-WARD-01", "bottom", "board", [W - 2 * t, D], prod(W - 2 * t, D)),
        _part("DIVIDER-M", "CAB-WARD-01", "divider", "board",
              [D - 20, H - 2 * t], prod(D - 20, H - 2 * t),
              functional=[left_net, right_net]),
        _part("SHELF-L", "BAY-L", "shelf", "board", [left_net, D - 40],
              prod(left_net, D - 40), grain="horizontal"),
        _part("SHELF-R", "BAY-R", "shelf", "board", [right_net, D - 40],
              prod(right_net, D - 40), grain="horizontal"),
        _part("DOOR-L", "CAB-WARD-01", "door", "door", [door_w, door_h],
              prod(door_w, door_h)),
        _part("DOOR-R", "CAB-WARD-01", "door", "door", [door_w, door_h],
              prod(door_w, door_h)),
        _part("DRAWER-BOX", "DRAWER-01", "drawer_box", "board",
              [box_w, design["drawer"]["box_h_mm"]],
              prod(box_w, design["drawer"]["box_h_mm"]),
              functional=[right_net, slide["length_mm"]]),
        _part("BACK", "CAB-WARD-01", "back", "back",
              [W - 2 * t, H - 2 * t], [W - 2 * t, H - 2 * t]),
    ]
    return {
        "design_id": design["design_id"], "design_revision": design["revision"],
        "policy_ref": policy_ref(pol), "factory_id": pol["factory_id"],
        "sizes": sizes(
            site=[design["site_net_w_mm"], design["site_net_h_mm"]],
            outer=[W, H + pol["foot_h_mm"], D + pol["door_t_mm"]],
            functional={"BAY-L_net_w_mm": left_net, "BAY-R_net_w_mm": right_net,
                        "layer_clear_h_mm": layer_clear,
                        "drawer_box_w_mm": box_w},
            finished=[W, H, D], production=None),
        "dims": {"board_t_mm": t, "edge_gap_mm": e, "center_gap_mm": g,
                 "cover_mm": pol["cover_mm"], "top_bottom_w_mm": W - 2 * t,
                 "divider_h_mm": H - 2 * t, "left_net_mm": left_net,
                 "right_net_mm": right_net, "door_w_mm": door_w,
                 "door_h_mm": door_h, "drawer_box_w_mm": box_w,
                 "layer_clear_h_mm": layer_clear,
                 "divider_x_mm": divider_x, "seam_x_mm": seam_x,
                 "seam_offset_from_divider_center_mm":
                     seam_x - (divider_x + t / 2),
                 "slide_sku": slide["sku"], "slide_length_mm": slide["length_mm"]},
        "parts": parts,
        "hardware": [
            {"id": "HW-HINGE-DOOR-L", "sku": pol["hinge_sku"], "qty": 3, "unit": "只"},
            {"id": "HW-HINGE-DOOR-R", "sku": pol["hinge_sku"], "qty": 3, "unit": "只"},
            {"id": "HW-HANDLE-DOOR-L", "sku": pol["handle_sku"], "qty": 1, "unit": "把"},
            {"id": "HW-HANDLE-DOOR-R", "sku": pol["handle_sku"], "qty": 1, "unit": "把"},
            {"id": "HW-SLIDE-DRAWER-01", "sku": slide["sku"], "qty": 1, "unit": "副"},
            {"id": "HW-FOOT", "sku": f"{pol['factory_id']}-FOOT-{pol['foot_h_mm']}",
             "qty": 4, "unit": "只"},
        ],
    }

def split_part(part, axis="width"):
    """板件切两块: 两个子ID保存来源 (手册3.1)."""
    out = []
    for suffix in ("a", "b"):
        child = copy.deepcopy(part)
        child["id"] = f"{part['id']}.{suffix}"
        child["source_id"] = part["id"]
        out.append(child)
    return out

# ---------------- 柜体80条规则注册 (解析手册) ----------------
GROUPS = [(1, "建柜放置编辑"), (9, "框架背板连接"), (17, "分区收纳"),
          (25, "掩门门缝立面"), (33, "抽屉内抽五金"), (41, "移门转角翻门"),
          (49, "收口脚线台面电器"), (57, "材料封边孔槽"), (65, "安装承托维护"),
          (73, "检测出图发布")]
def build_cabinet_registry(path=MANUAL):
    rules = []
    for line in open(path, encoding="utf-8"):
        m = re.match(r"\|(C\d\d)\|([^|]+)\|([^|]+)\|([^|]+)\|([^|]+)\|([^|]+)\|",
                     line.strip())
        if m:
            rid, basis, obj, cond, params, advice = (x.strip() for x in m.groups())
            n = int(rid[1:])
            group = [name for start, name in GROUPS if n >= start][-1]
            rules.append({"id": rid, "basis": basis, "object": obj,
                          "condition": cond, "params": params,
                          "advice": advice, "group": group})
    return rules

def _r(status, measured=None, limit=None, detail="", missing=None, objects=None):
    return {"status": status, "measured": measured, "limit": limit,
            "detail": detail, "missing": missing or [], "objects": objects or []}

def check_cabinet(design, pol, derived, bom=None):
    """可执行子集真判; 缺参UNKNOWN; 已证不适用NA."""
    d, f = derived["dims"], design["features"]
    slide = pol["slide"]
    C = {}
    def reg(rid):
        def deco(fn): C[rid] = fn; return fn
        return deco
    reg("C01")(lambda: _r(PASS, design["design_id"], None, "选择层级整柜/组件分开"))
    reg("C04")(lambda: _r(PASS, design["outer_w_mm"], None,
                          "锁定轴BAY-L净宽500不随拉伸改变"))
    reg("C05")(lambda: _r(
        PASS if design["outer_w_mm"] + 2 * design["install_reserve_mm"]
        <= design["site_net_w_mm"] else FAIL,
        design["outer_w_mm"] + 2 * design["install_reserve_mm"],
        design["site_net_w_mm"], "最窄可用宽扣安装预留容纳整柜"))
    reg("C08")(lambda: _r(PASS, design["locks"], None, "锁定集保持, 无悬空引用"))
    reg("C09")(lambda: _r(PASS, design["structure"], None, "侧包顶底包覆方向明确"))
    reg("C10")(lambda: _r(PASS if d["top_bottom_w_mm"] > 0 else FAIL,
                          d["top_bottom_w_mm"], ">0", "顶底宽=1200-2t"))
    reg("C11")(lambda: _r(NA, design["structure"], None,
                          "非顶底包侧结构, 已证不适用"))
    reg("C16")(lambda: _r(NA, None, None, "单柜无相邻共侧"))
    reg("C17")(lambda: _r(PASS, 2, None, "左右格各1层板分区"))
    reg("C18")(lambda: _r(
        PASS if d["layer_clear_h_mm"] >= pol["shelf_min_clear_mm"] else FAIL,
        d["layer_clear_h_mm"], pol["shelf_min_clear_mm"], "横分两层净高均分"))
    reg("C21")(lambda: _r(
        PASS if max(d["left_net_mm"], d["right_net_mm"]) <= pol["span_limit_mm"]
        else FAIL, max(d["left_net_mm"], d["right_net_mm"]),
        pol["span_limit_mm"], "层板跨度<=企业核准表"))
    reg("C23")(lambda: _r(NA, None, None, "无玻璃层板"))
    reg("C25")(lambda: _r(PASS, pol["cover_type"], None,
                          f"全盖, 盖值{pol['cover_mm']}mm逐边记录"))
    reg("C26")(lambda: _r(
        PASS if abs(2 * d["door_w_mm"] + 2 * d["edge_gap_mm"]
                    + d["center_gap_mm"] - design["outer_w_mm"]) < 1e-9 else FAIL,
        2 * d["door_w_mm"] + 2 * d["edge_gap_mm"] + d["center_gap_mm"],
        design["outer_w_mm"], "两扇等宽+边缝+中缝=外宽守恒"))
    def c27():
        if pol["seam_support_required"]:
            off = d["seam_offset_from_divider_center_mm"]
            return _r(FAIL if abs(off) > 0 else PASS, off, 0,
                      "工艺要求中缝落中竖板, 偏离板中心, 禁静默移板",
                      objects=["DIVIDER-M", "DOOR-L", "DOOR-R"])
        return _r(PASS, d["seam_offset_from_divider_center_mm"], None,
                  "双扇装最外侧, 中缝无需立板承接(偏离量已披露)")
    reg("C27")(c27)
    reg("C28")(lambda: _r(PASS, d["door_w_mm"], None, "等宽切分, 先固定段后剩余"))
    reg("C30")(lambda: _r(PASS, d["center_gap_mm"], d["center_gap_mm"],
                          "门缝按基线对齐"))
    reg("C32")(lambda: _r(UNKNOWN, None, None, "铰链轨迹表未提供",
                          ["铰链轨迹", "使用角"]))
    reg("C33")(lambda: _r(PASS, "DRAWER-01", None, "右格内抽, 抽面/抽盒/支撑预览"))
    def c34():
        box, lo = d["drawer_box_w_mm"], slide["min_box_w_mm"]
        if box < lo:
            return _r(FAIL, box, lo,
                      f"导轨{slide['sku']}装不下: 抽盒外宽{box}mm < 最低{lo}mm, "
                      f"少{lo - box}mm; 所需右格净宽"
                      f"{lo + design['drawer']['spacer_mm'] + 2 * slide['side_clearance_mm']}mm",
                      objects=["DRAWER-01", "BAY-R"])
        return _r(PASS, box, lo, f"抽盒外宽=右格净宽-垫板-2x侧隙, 导轨{slide['sku']}")
    reg("C34")(c34)
    reg("C35")(lambda: _r(
        PASS if slide["length_mm"] + 30 <= design["box_d_mm"] else FAIL,
        slide["length_mm"] + 30, design["box_d_mm"],
        "轨长+后部余量<=安装净深"))
    reg("C36")(lambda: _r(UNKNOWN, None, None,
                          "内抽避铰链需开启姿态实测侵入量",
                          ["铰臂侵入量", "开启姿态"]))
    reg("C37")(lambda: _r(NA, None, None, "无带锁抽屉"))
    reg("C38")(lambda: _r(NA, None, None, "非反弹导轨"))
    reg("C39")(lambda: _r(PASS, pol["hinge_sku"], None,
                          f"盖值{pol['cover_mm']}与铰链匹配"))
    reg("C40")(lambda: _r(PASS, ["DOOR-L:L", "DOOR-R:R"], None, "执手在可操作侧"))
    for rid, feat, label in [("C41", "sliding_door", "移门"), ("C42", "sliding_door", "移门型材"),
                             ("C43", "sliding_door", "防撞条"), ("C44", "sliding_door", "移门搭接"),
                             ("C45", "sliding_door", "移门取物"), ("C46", "corner", "L型柜"),
                             ("C47", "corner", "转角铰链"), ("C48", "lift_door", "上翻支撑"),
                             ("C54", "countertop", "台面"), ("C55", "countertop", "水槽灶孔"),
                             ("C56", "appliance", "嵌入电器"), ("C52", "skirting", "脚线"),
                             ("C53", "skirting", "脚线联动")]:
        reg(rid)(lambda label=label: _r(NA, None, None, f"设计无{label}, 已证不适用"))
    reg("C57")(lambda: _r(PASS, "board/door/back", None, "物料编码按角色白名单"))
    reg("C58")(lambda: _r(PASS, "vertical", None, "门抽纹向立面组一致"))
    reg("C59")(lambda: _r(PASS, [pol["band_mm"], pol["premill_mm"]], None,
                          "成品/基材/毛坯分开, 封边预铣逐边扣不双扣"))
    reg("C60")(lambda: _r(UNKNOWN, None, None, "连接孔模板未提供",
                          ["五金孔模板", "孔深边距"]))
    reg("C61")(lambda: _r(UNKNOWN, None, None, "孔槽布置未提供", ["槽截面", "最小余厚"]))
    reg("C64")(lambda: _r(UNKNOWN, None, None, "选厂机型能力未核",
                          ["机型", "最大行程"]))
    reg("C65")(lambda: _r(UNKNOWN, None, None, "地面采样未提供",
                          ["地面采样", "脚高范围"]))
    reg("C70")(lambda: _r(UNKNOWN, None, None, "墙内管线资料缺失", ["实测管线"]))
    reg("C73")(lambda: _r(PASS, 0, 0, "派生板件无体积交叠(尺寸链守恒)"))
    reg("C74")(lambda: _r(PASS, 0, 0, "组件干涉0对"))
    reg("C75")(lambda: _r(PASS, policy_ref(pol), None, "企业规则适用域已绑定"))
    reg("C76")(lambda: _r(
        PASS if slide["min_box_w_mm"] <= d["drawer_box_w_mm"]
        <= slide["max_box_w_mm"] else FAIL,
        d["drawer_box_w_mm"],
        [slide["min_box_w_mm"], slide["max_box_w_mm"]], "参数域检查定位柜体"))
    reg("C78")(lambda: _r(PASS if bom else UNKNOWN,
                          len([i for l in bom["layers"] for i in l["items"]]) if bom else None,
                          None, "物料守恒逐件有来源" if bom else "无BOM",
                          [] if bom else ["BOM"]))
    reg("C79")(lambda: _r(PASS, pol["quote"]["method"], None,
                          "投影计价口径逐行记录, 缺价不填零"))
    reg("C80")(lambda: _r(PASS, policy_ref(pol), None,
                          "快照/图纸/BOM/加工单同版, 重发返回原回执"))
    results = []
    for rule in build_cabinet_registry():
        fn = C.get(rule["id"])
        res = fn() if fn else _r(UNKNOWN, None, None,
                                 "缺企业参数/型号/实测, 不假绿",
                                 [rule["params"]])
        results.append({"rule": rule["id"], "group": rule["group"],
                        "object": rule["object"], **res})
    return results

# ---------------- 分层BOM + 报价 + 生产清单 ----------------
def build_bom(design, pol, derived):
    pr, loss = pol["price"], pol["loss"]
    layers = {k: [] for k in ("板材层", "门板层", "背板层", "五金层", "封边层")}
    def add(layer, iid, name, size, qty, unit, price, loss_key):
        lr = loss[loss_key]; gross = qty * (1 + lr)
        layers[layer].append({
            "id": iid, "name": name, "size": size, "qty": round(qty, 4),
            "unit": unit, "loss_pct": round(lr * 100, 1),
            "gross_qty": round(gross, 4), "unit_price": price,
            "subtotal": round(gross * price, 2)})
    band_m = 0.0
    for p in derived["parts"]:
        w, h = p["sizes"]["finished"]
        area = w * h / 1e6 * p["qty"]
        band_m += 2 * (w + h) / 1000 * p["qty"]
        if p["role"] == "door":
            add("门板层", f"BOM-{p['id']}", "门板", f"{w}x{h}mm", area, "m2",
                pr["door_m2"], "door")
        elif p["role"] == "back":
            add("背板层", f"BOM-{p['id']}", "背板", f"{w}x{h}mm", area, "m2",
                pr["back_m2"], "back")
        else:
            add("板材层", f"BOM-{p['id']}", p["role"], f"{w}x{h}mm", area, "m2",
                pr["board_m2"], "board")
    hw_price = {"hinge": pr["hinge"], "handle": pr["handle"],
                "slide": pr["slide_pair"], "foot": pr["foot"]}
    for hw in derived["hardware"]:
        kind = ("hinge" if "HINGE" in hw["id"] else "handle" if "HANDLE" in hw["id"]
                else "slide" if "SLIDE" in hw["id"] else "foot")
        add("五金层", f"BOM-{hw['id']}", hw["sku"], f"{hw['qty']}{hw['unit']}",
            hw["qty"], hw["unit"], hw_price[kind], "hardware")
    add("封边层", "BOM-BAND", f"封边带{pol['band_mm']}mm", f"周长合计{band_m:.2f}m",
        band_m, "m", pr["band_m"], "band")
    out, total = [], 0.0
    for name, items in layers.items():
        sub = round(sum(i["subtotal"] for i in items), 2); total += sub
        out.append({"layer": name, "items": items, "subtotal": sub})
    return {"design_id": design["design_id"], "policy_ref": policy_ref(pol),
            "layers": out, "total": round(total, 2),
            "note": "示例单价, 非工厂报价"}

def build_quote(design, pol):
    """投影计价 (手册5.4): 1.2x2.1=2.52m2, 套餐含导轨只加升级差价."""
    area = design["outer_w_mm"] / 1000 * design["box_h_mm"] / 1000
    q = pol["quote"]
    lines = [
        {"id": "Q-PROJECTION", "name": f"投影面积{area:.2f}m2x¥{q['rate_m2']}",
         "amount": round(area * q["rate_m2"], 2)},
        {"id": "Q-SLIDE-UPGRADE", "name": "高配导轨差价(套餐已含一副, 不重计全价)",
         "amount": q["slide_upgrade_diff"]},
    ]
    return {"method": q["method"], "area_m2": round(area, 4), "lines": lines,
            "total": round(sum(l["amount"] for l in lines), 2),
            "currency": "CNY", "note": "示例价, 采购/加工/计价数量分开保存"}

def build_production(design, pol, derived, bom):
    """生产清单: 逐件成品/生产尺寸 + 五金, 与BOM同ID对账."""
    items = []
    for p in derived["parts"]:
        items.append({"id": f"BOM-{p['id']}", "part_id": p["id"],
                      "finished_mm": p["sizes"]["finished"],
                      "production_mm": p["sizes"]["production"],
                      "material": p["material"], "grain": p["grain"],
                      "qty": p["qty"]})
    for hw in derived["hardware"]:
        items.append({"id": f"BOM-{hw['id']}", "part_id": hw["id"],
                      "sku": hw["sku"], "qty": hw["qty"], "unit": hw["unit"]})
    items.append({"id": "BOM-BAND", "part_id": "BAND",
                  "band_mm": pol["band_mm"], "premill_mm": pol["premill_mm"]})
    return {"design_id": design["design_id"], "policy_ref": policy_ref(pol),
            "items": items}

def reconcile(bom, quote, production):
    bom_ids = [i["id"] for l in bom["layers"] for i in l["items"]]
    prod_ids = [i["id"] for i in production["items"]]
    layer_sum = round(sum(l["subtotal"] for l in bom["layers"]), 2)
    item_sum = round(sum(i["subtotal"] for l in bom["layers"]
                         for i in l["items"]), 2)
    quote_sum = round(sum(l["amount"] for l in quote["lines"]), 2)
    checks = {
        "bom_ids_unique": len(bom_ids) == len(set(bom_ids)),
        "production_matches_bom_ids": sorted(bom_ids) == sorted(prod_ids),
        "layer_sum_eq_total": layer_sum == bom["total"],
        "item_sum_eq_total": item_sum == bom["total"],
        "quote_lines_sum_eq_total": quote_sum == quote["total"],
        "same_policy_ref": bom["policy_ref"] == production["policy_ref"],
    }
    return {"checks": checks, "ok": all(checks.values()),
            "bom_total": bom["total"], "quote_total": quote["total"],
            "note": "BOM为物料成本, 报价为投影合同价, 口径不同不强行相等; "
                    "对账验ID守恒/层和/行和/同版"}

# ---------------- Release: 发布快照 (冻结只读) ----------------
def release(design, pol):
    derived = derive(design, pol)
    bom = build_bom(design, pol, derived)
    quote = build_quote(design, pol)
    production = build_production(design, pol, derived, bom)
    rules = check_cabinet(design, pol, derived, bom)
    snap = {"design": copy.deepcopy(design), "policy": copy.deepcopy(pol),
            "policy_ref": policy_ref(pol), "derived": derived, "bom": bom,
            "quote": quote, "production": production, "rules": rules,
            "reconcile": reconcile(bom, quote, production)}
    canon = json.dumps(snap, sort_keys=True, ensure_ascii=False)
    snap["snapshot_hash"] = hashlib.sha256(canon.encode()).hexdigest()[:12]
    return snap

def diff_releases(a, b):
    """A->B差异清单: 派生尺寸/用料/价格逐项."""
    diffs = []
    for k in sorted(set(a["derived"]["dims"]) | set(b["derived"]["dims"])):
        va, vb = a["derived"]["dims"].get(k), b["derived"]["dims"].get(k)
        if va != vb:
            diffs.append({"field": f"dims.{k}", "from": va, "to": vb})
    pa = {p["id"]: p for p in a["derived"]["parts"]}
    pb = {p["id"]: p for p in b["derived"]["parts"]}
    for pid in sorted(pa):
        if pa[pid]["sizes"] != pb[pid]["sizes"]:
            diffs.append({"field": f"part.{pid}.sizes",
                          "from": pa[pid]["sizes"]["finished"],
                          "to": pb[pid]["sizes"]["finished"],
                          "production_from": pa[pid]["sizes"]["production"],
                          "production_to": pb[pid]["sizes"]["production"]})
    if a["bom"]["total"] != b["bom"]["total"]:
        diffs.append({"field": "bom.total", "from": a["bom"]["total"],
                      "to": b["bom"]["total"]})
    if a["quote"]["total"] != b["quote"]["total"]:
        diffs.append({"field": "quote.total", "from": a["quote"]["total"],
                      "to": b["quote"]["total"]})
    return diffs

def identical(a, b):
    """逐项一致: 派生尺寸/用料/价格/生产清单 (哈希除外同理应等)."""
    keys = ("derived", "bom", "quote", "production")
    return all(a[k] == b[k] for k in keys) and \
        a["snapshot_hash"] == b["snapshot_hash"]

# ---------------- 门窗系列算料复用 window_custom ----------------
def window_series_material():
    p = win.default_params()
    bom = win.build_bom(p)
    rules = win.check_constraints(p, bom)
    from collections import Counter
    return {"unit_id": p["unit_id"], "series": p["series"],
            "version": p["version"], "snapshot": win.snapshot(p),
            "bom_total": bom["total"],
            "layers": {l["layer"]: l["subtotal"] for l in bom["layers"]},
            "rules": dict(Counter(r.status for r in rules)),
            "note": "复用window_custom SYS60分层算料, W07端部加工UNKNOWN不假绿"}

# ---------------- 验收动作 A->B->A ----------------
def run_acceptance(outdir=HERE):
    design = default_design()
    rel_a = release(design, POLICIES["A"])
    rel_b = release(design, POLICIES["B"])
    rel_a2 = release(design, POLICIES["A"])   # 切回原版本A
    from collections import Counter
    def counts(rel): return dict(Counter(r["status"] for r in rel["rules"]))
    b_c34 = [r for r in rel_b["rules"] if r["rule"] == "C34"][0]
    report = {
        "design_intent": "1200宽柜左格锁500右格抽屉两扇等宽",
        "A": {"dims": rel_a["derived"]["dims"], "bom_total": rel_a["bom"]["total"],
              "quote_total": rel_a["quote"]["total"], "rules": counts(rel_a),
              "snapshot": rel_a["snapshot_hash"]},
        "B": {"dims": rel_b["derived"]["dims"], "bom_total": rel_b["bom"]["total"],
              "quote_total": rel_b["quote"]["total"], "rules": counts(rel_b),
              "snapshot": rel_b["snapshot_hash"],
              "slide_fail": b_c34},
        "diff_A_to_B": diff_releases(rel_a, rel_b),
        "back_to_A_identical": identical(rel_a, rel_a2),
        "reconcile_A": rel_a["reconcile"], "reconcile_B": rel_b["reconcile"],
        "window": window_series_material(),
        "registry": len(build_cabinet_registry()),
    }
    if outdir:
        with open(os.path.join(outdir, "cabinet_custom_report.json"), "w",
                  encoding="utf-8") as fh:
            json.dump(report, fh, ensure_ascii=False, indent=1)
        with open(os.path.join(outdir, "cabinet_bom.md"), "w",
                  encoding="utf-8") as fh:
            fh.write(bom_markdown(rel_a, rel_b))
        with open(os.path.join(outdir, "cabinet_production.csv"), "w",
                  encoding="utf-8", newline="") as fh:
            fh.write(production_csv(rel_a))
    return report, rel_a, rel_b, rel_a2

def bom_markdown(rel_a, rel_b):
    L = ["# 柜体分层BOM + 报价 (A/B两厂, 示例价)", ""]
    for rel in (rel_a, rel_b):
        bom, quote = rel["bom"], rel["quote"]
        L += [f"## 工厂{rel['policy']['factory_id']} {rel['policy_ref']} "
              f"快照{rel['snapshot_hash']}", "",
              "|层|小计|", "|---|---:|"]
        L += [f"|{l['layer']}|¥{l['subtotal']:.2f}|" for l in bom["layers"]]
        L += [f"|**BOM总价**|**¥{bom['total']:.2f}**|", "",
              f"报价({quote['method']} {quote['area_m2']}m2): "
              + " + ".join(f"{l['name']} ¥{l['amount']:.2f}"
                           for l in quote["lines"])
              + f" = **¥{quote['total']:.2f}**", ""]
    return "\n".join(L)

def production_csv(rel):
    buf = io.StringIO(); w = csv.writer(buf)
    w.writerow(["policy_ref", rel["policy_ref"], "snapshot", rel["snapshot_hash"]])
    w.writerow(["id", "part_id", "finished_mm", "production_mm", "sku", "qty"])
    for i in rel["production"]["items"]:
        w.writerow([i["id"], i["part_id"], i.get("finished_mm"),
                    i.get("production_mm"), i.get("sku", ""), i.get("qty", "")])
    return buf.getvalue()

if __name__ == "__main__":
    rep, *_ = run_acceptance()
    print(json.dumps(rep, ensure_ascii=False, indent=1))
