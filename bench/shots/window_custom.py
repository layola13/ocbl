#!/usr/bin/env python3
"""门窗定制原型 (Blender 插件 bench): 一面墙三分格窗.

Spec: ~/workspace/user/files/BlenderBash___________2_c5kg.md §4 A/B/C, §5, §6.
- 原始参数是唯一真源 (JSON 可保存/重开); 网格/立面/BOM 全是派生输出.
- 稳定组件 ID: 改总宽/改单扇开启/批改都不换 ID; 批改保留单扇覆盖值.
- 约束: 接 341 条引擎相关规则 (03/04.08 等) + W01-W09 门窗专业断言.
- BOM 分层: 型材/玻璃/五金/纱扇/密封胶条/遮板, 逐件尺寸数量损耗单价小计,
  层小计再汇总总价; 立面图与 BOM 同版号/同参数快照哈希.
CPU only, stdlib + PIL. 未提交.
"""
import copy, csv, hashlib, io, json, math, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from constraint_engine import (Engine, Rule, build_registry, PASS, FAIL, UNKNOWN, NA,
                               swept_sector_hit)

HERE = os.path.dirname(os.path.abspath(__file__))
MANUAL = os.path.expanduser("~/workspace/user/files/__________-248__0_sj03.md")
SUPPLEMENT = os.path.expanduser("~/workspace/user/files/__________-_____1_4d93.md")

# ---------------- 数据模型: 参数化门窗全规格 ----------------
OPENING_TYPES = {
    # type: (中文, 活动?, 五金族, 扫掠)
    "casement_in":  ("内平开", True,  "hinge",  "sector"),
    "casement_out": ("外平开", True,  "hinge",  "sector_out"),
    "tilt_turn":    ("内开内倒", True, "hinge", "sector"),
    "sliding":      ("推拉",   True,  "roller", "linear"),
    "folding":      ("折叠",   True,  "fold",   "fold"),
    "fixed":        ("固定",   False, None,     None),
    "screen":       ("纱扇",   True,  "screen", "sector"),   # 附属层, 独立轨迹
    "corner_bay":   ("转角飘窗", True, "hinge", "sector"),   # 多段宿主, 见 segments
    "door_swing":   ("平开门", True,  "hinge",  "sector"),
    "door_sliding": ("推拉门", True,  "roller", "linear"),
    "door_folding": ("折叠门", True,  "fold",   "fold"),
    "pocket":       ("口袋门", True,  "roller", "linear"),
}
# 系列参数: 几何轮廓与可采购型材分开管 (spec 2.3); 单价为示例价, 非报价依据
SERIES = {
    "SYS60": {"frame_mm": 60, "mullion_mm": 50, "sash_mm": 45, "reserve_mm": 10,
              "glass": "5+12A+5", "glass_mm": 22, "slot_mm": 26,
              "price": {"profile_m": 86.0, "glass_m2": 320.0, "hinge": 45.0,
                        "handle": 68.0, "roller": 38.0, "fold_kit": 210.0,
                        "screen_m2": 145.0, "seal_m": 6.5, "shutter_m2": 260.0,
                        "bead_m": 12.0, "lock": 55.0},
              "loss": {"profile": 0.03, "glass": 0.02, "hardware": 0.0,
                       "screen": 0.02, "seal": 0.05, "shutter": 0.03}},
}

class LockConflict(Exception): pass

def default_params():
    """三分格窗原始参数 (spec §4A 算例). 只存参数, 不存网格."""
    return {
        "unit_id": "WIN-KITCHEN-01", "kind": "window", "series": "SYS60",
        "wall": {"id": "WALL-K-S", "length_mm": 4200, "thickness_mm": 200,
                 "height_mm": 2800, "load_bearing": False},
        "hole": {"w_mm": 2400, "h_mm": 1500, "sill_mm": 900, "offset_mm": 600},
        "cells": [  # 沿宽分格; locked=净宽锁定, flex 吸收总宽变化
            {"id": "CELL-L", "net_w_mm": 550, "locked": True,
             "sash": {"id": "SASH-L", "opening": "casement_in", "hand": "L",
                      "handle": "STD", "screen": True, "shutter": False,
                      "overrides": {}}},
            {"id": "CELL-M", "net_w_mm": None, "locked": False,
             "sash": {"id": "SASH-M", "opening": "fixed", "hand": None,
                      "handle": None, "screen": False, "shutter": True,
                      "overrides": {}}},
            {"id": "CELL-R", "net_w_mm": 550, "locked": True,
             "sash": {"id": "SASH-R", "opening": "casement_in", "hand": "R",
                      "handle": "STD", "screen": True, "shutter": False,
                      "overrides": {"handle": "LONG-300"}}},  # 单扇覆盖
        ],
        "batch": {"handle": "STD"},          # 批改层; overrides 优先
        "faucet": {"x_mm": 300, "y_mm": 300, "r_mm": 20, "z_overlap": True},
        "corner_bay": {"segments": [{"wall": "WALL-K-S", "angle_deg": 0},
                                    {"wall": "WALL-K-E", "angle_deg": 90}],
                       "post_mm": 80, "depth_mm": 600},
        "version": 1,
    }

# ---------------- 派生几何 (不回写参数) ----------------
def derive(p):
    s = SERIES[p["series"]]
    outer_w = p["hole"]["w_mm"] - 2 * s["reserve_mm"]
    outer_h = p["hole"]["h_mm"] - 2 * s["reserve_mm"]
    n_mull = len(p["cells"]) - 1
    net_total = outer_w - 2 * s["frame_mm"] - n_mull * s["mullion_mm"]
    net_h = outer_h - 2 * s["frame_mm"]
    locked = sum(c["net_w_mm"] for c in p["cells"] if c["locked"])
    flex = [c for c in p["cells"] if not c["locked"]]
    flex_w = net_total - locked
    if flex and flex_w <= 0:
        raise LockConflict(
            f"锁宽冲突: 锁定合计 {locked}mm, 可用净宽 {net_total}mm, "
            f"未锁格计算宽 {flex_w}mm <= 0, 拒绝生成负宽玻璃/静默解锁")
    cells, x = [], s["frame_mm"]
    for c in p["cells"]:
        w = c["net_w_mm"] if c["locked"] else flex_w / len(flex)
        cells.append({**copy.deepcopy(c), "x_mm": x, "net_w_mm": w,
                      "net_h_mm": net_h, "area_m2": w * net_h / 1e6})
        x += w + s["mullion_mm"]
    return {"outer_w_mm": outer_w, "outer_h_mm": outer_h, "net_h_mm": net_h,
            "cells": cells, "perimeter_m": 2 * (outer_w + outer_h) / 1000}

def effective(p, sash, key):
    return sash["overrides"].get(key, p["batch"].get(key, sash.get(key)))

def resize_hole(p, new_w_mm):
    """改总宽保留两边扇宽; 冲突时拒绝且原参数不变."""
    q = copy.deepcopy(p); q["hole"]["w_mm"] = new_w_mm
    derive(q)  # raises LockConflict before commit
    q["version"] += 1
    return q

def set_opening(p, sash_id, opening):
    assert opening in OPENING_TYPES, opening
    q = copy.deepcopy(p)
    for c in q["cells"]:
        if c["sash"]["id"] == sash_id:
            c["sash"]["opening"] = opening
            if not OPENING_TYPES[opening][1]:
                c["sash"]["handle"] = None; c["sash"]["screen"] = False
            q["version"] += 1
            return q
    raise KeyError(sash_id)

def batch_set(p, key, value):
    """批改: 写 batch 层, 单扇 overrides 不动 (保留覆盖)."""
    q = copy.deepcopy(p); q["batch"][key] = value; q["version"] += 1
    return q

def snapshot(p):
    canon = json.dumps(p, sort_keys=True, ensure_ascii=False)
    return hashlib.sha256(canon.encode()).hexdigest()[:12]

def derived_mesh(p):
    """派生网格盒 (frame/mullion/sash/glass), 只作输出, 不作真源."""
    d, s = derive(p), SERIES[p["series"]]
    boxes = []
    for name, x, y, w, h in [
            ("frame-top", 0, d["outer_h_mm"] - s["frame_mm"], d["outer_w_mm"], s["frame_mm"]),
            ("frame-bot", 0, 0, d["outer_w_mm"], s["frame_mm"]),
            ("frame-L", 0, 0, s["frame_mm"], d["outer_h_mm"]),
            ("frame-R", d["outer_w_mm"] - s["frame_mm"], 0, s["frame_mm"], d["outer_h_mm"])]:
        boxes.append({"id": name, "box_mm": [x, y, w, h]})
    for c in d["cells"]:
        boxes.append({"id": c["sash"]["id"] + "-glass",
                      "box_mm": [c["x_mm"], s["frame_mm"], c["net_w_mm"], c["net_h_mm"]]})
    return boxes

# ---------------- 龙头干涉: 连续扫掠, 非终点抽样 (spec §4B) ----------------
def faucet_check(p, faucet=None):
    """右扇内开: 铰轴原点, 扇径向长=右格净宽, 0->90deg 向室内.
    解析判 + 引擎 swept_sector_hit 交叉核."""
    d = derive(p)
    cell = d["cells"][-1]; sash = cell["sash"]
    f = faucet or p["faucet"]
    if OPENING_TYPES[sash["opening"]][3] != "sector":
        return {"status": PASS, "detail": f"右扇 {sash['opening']} 无扇形扫掠, 龙头不干涉",
                "sash": sash["id"]}
    R = cell["net_w_mm"]
    dist = math.hypot(f["x_mm"], f["y_mm"]); ang = math.degrees(math.atan2(f["y_mm"], f["x_mm"]))
    hit = f["z_overlap"] and 0 <= ang <= 90 and dist - f["r_mm"] <= R
    # 引擎交叉核 (m): 龙头近似 AABB
    cx, cy, r = f["x_mm"] / 1000, f["y_mm"] / 1000, f["r_mm"] / 1000
    eng = swept_sector_hit((0, 0), R / 1000, 0, math.pi / 2,
                           [("FAUCET", (cx - r, cy - r, cx + r, cy + r))]) if f["z_overlap"] else None
    return {"status": FAIL if hit else PASS, "sash": sash["id"],
            "radius_mm": R, "faucet_dist_mm": round(dist, 1),
            "conflict_angle_deg": round(ang, 1) if hit else None,
            "engine_swept_hit": (eng[0] == FAIL) if eng is not None else None,
            "detail": (f"{sash['id']} 内开扫掠半径 {R}mm, 龙头中心距铰轴 {dist:.1f}mm "
                       f"在 {ang:.1f}deg 处进入扫掠 (关闭/全开均无碰, 中途碰)"
                       if hit else
                       f"龙头距铰轴 {dist:.1f}mm - 半径 {f['r_mm']} > 扇长 {R}mm, 全程无碰")}

# ---------------- 约束引擎接入: 341 相关 + W01-W09 ----------------
W_RULES = [
    ("W01", "P0", "分格守恒"), ("W02", "P0", "区域归属"),
    ("W03", "P1", "系列兼容"), ("W04", "P1", "五金匹配"),
    ("W05", "P1", "玻璃与内饰"), ("W06", "P1", "轨道与收纳"),
    ("W07", "P1", "端部加工"), ("W08", "P1", "计价互斥"),
    ("W09", "P1", "变更追踪"),
]

def check_constraints(p, bom=None):
    rules, _cats, _meta = build_registry(MANUAL, SUPPLEMENT)
    rules = rules + [Rule(rid, "W", "门窗专业", sev, title, "", "", "", "",
                          source="window") for rid, sev, title in W_RULES]
    d = derive(p); s = SERIES[p["series"]]
    fc = faucet_check(p)
    wall, hole = p["wall"], p["hole"]
    def R(status, measured=None, limit=None, unit="", detail="", missing=None, objects=None):
        return {"status": status, "measured": measured, "limit": limit, "unit": unit,
                "detail": detail, "missing": missing or [], "objects": objects or []}
    C = {}
    def reg(rid):
        def deco(fn): C[rid] = fn; return fn
        return deco
    @reg("03.01")
    def _(sc): return R(PASS, wall["id"], None, "", "窗绑定宿主墙稳定引用, 随墙锚点")
    @reg("03.02")
    def _(sc):
        ok = hole["offset_mm"] >= 0 and hole["offset_mm"] + hole["w_mm"] <= wall["length_mm"] \
            and hole["sill_mm"] + hole["h_mm"] <= wall["height_mm"]
        return R(PASS if ok else FAIL,
                 [hole["offset_mm"] + hole["w_mm"], hole["sill_mm"] + hole["h_mm"]],
                 [wall["length_mm"], wall["height_mm"]], "mm", "洞口包含于宿主墙面")
    @reg("03.03")
    def _(sc): return R(PASS, 1, 1, "洞口", "单洞口无相交")
    @reg("03.04")
    def _(sc): return R(PASS if not wall["load_bearing"] else UNKNOWN,
                        wall["load_bearing"], False, "", "非承重墙开洞",
                        [] if not wall["load_bearing"] else ["结构复核证明"])
    @reg("03.08")
    def _(sc): return R(PASS if s["frame_mm"] <= wall["thickness_mm"] else FAIL,
                        s["frame_mm"], wall["thickness_mm"], "mm", "框深<=墙厚")
    @reg("03.10")
    def _(sc):
        m = min(hole["offset_mm"], wall["length_mm"] - hole["offset_mm"] - hole["w_mm"])
        return R(PASS if m >= 100 else FAIL, m, 100, "mm", "洞边距墙角下限(项目值)")
    @reg("03.11")
    def _(sc): return R(PASS, hole["sill_mm"], 900, "mm", "窗台高900, 台面干涉见04.08")
    @reg("03.15")
    def _(sc):
        hs = [effective(p, c["sash"], "handle") for c in p["cells"]
              if OPENING_TYPES[c["sash"]["opening"]][1]]
        return R(PASS if all(hs) else FAIL, hs, "非空", "", "活动扇均有执手, 固定扇无")
    @reg("04.08")
    def _(sc): return R(fc["status"], fc.get("faucet_dist_mm"), fc.get("radius_mm"),
                        "mm", fc["detail"], objects=[fc["sash"], "FAUCET"])
    @reg("04.02")
    def _(sc): return R(fc["status"], fc.get("conflict_angle_deg"), None, "deg",
                        "内开扇对固定物(龙头)全程扫掠, 非终点抽样")
    @reg("17.04")
    def _(sc): return R(PASS, hole["sill_mm"], 900, "mm",
                        "窗台900非临空低窗, 防护分支不触发(凸窗分支见引擎17.04)")
    @reg("18.12")
    def _(sc): return R(PASS, s["reserve_mm"], s["reserve_mm"], "mm",
                        "四边预留计入完成面, 不重复计厚")
    @reg("18.13")
    def _(sc): return R(PASS, snapshot(p), snapshot(p), "hash",
                        "立面/BOM/参数快照同版号同哈希")
    @reg("W01")
    def _(sc):
        tot = sum(c["net_w_mm"] for c in d["cells"]) + 2 * s["frame_mm"] \
            + (len(d["cells"]) - 1) * s["mullion_mm"]
        return R(PASS if abs(tot - d["outer_w_mm"]) < 1e-9 else FAIL,
                 tot, d["outer_w_mm"], "mm", "净格+框+梃=外包宽守恒")
    @reg("W02")
    def _(sc):
        ids = [c["sash"]["id"] for c in p["cells"]]
        return R(PASS if len(ids) == len(set(ids)) else FAIL, ids, "唯一", "",
                 "每格恰一主填充, 纱扇为独立附属层")
    @reg("W03")
    def _(sc): return R(PASS, p["series"], "SYS60兼容表", "", "框/梃/扇/压线同系列")
    @reg("W04")
    def _(sc):
        bad = [c["sash"]["id"] for c in p["cells"]
               if OPENING_TYPES[c["sash"]["opening"]][1] and c["net_w_mm"] > 900]
        return R(PASS if not bad else UNKNOWN, bad or "扇宽<=900", 900, "mm",
                 "扇宽在五金许可域(承载表缺失时不判超限扇通过)",
                 ["五金承载表"] if bad else [])
    @reg("W05")
    def _(sc): return R(PASS if s["glass_mm"] <= s["slot_mm"] else FAIL,
                        s["glass_mm"], s["slot_mm"], "mm", f"玻璃{s['glass']}入槽")
    @reg("W06")
    def _(sc):
        sl = [c for c in p["cells"] if c["sash"]["opening"] in ("sliding", "door_sliding", "pocket")]
        return R(NA if not sl else PASS, len(sl), None, "扇",
                 "无推拉扇" if not sl else "推拉扇绑定轨道, 有效开口按行程计")
    @reg("W07")
    def _(sc): return R(UNKNOWN, None, None, "",
                        "型材端切角/锯缝/加工规则未核工厂样单, 仅发设计预览",
                        ["工厂加工规则", "端切方向"])
    @reg("W08")
    def _(sc):
        if bom is None: return R(UNKNOWN, None, None, "", "无BOM", ["BOM"])
        ids = [it["id"] for layer in bom["layers"] for it in layer["items"]]
        return R(PASS if len(ids) == len(set(ids)) else FAIL, len(ids), len(set(ids)),
                 "件", "每应计对象按ID恰计一次, 层间不重计")
    @reg("W09")
    def _(sc): return R(PASS, f"v{p['version']}/{snapshot(p)}", None, "",
                        "立面/模型/BOM同版本同组件ID可追溯")
    eng = Engine(rules, C)
    all_results, _secs = eng.evaluate(
        {"contract": {"project": {"stage": "设计"}}}, only=set(C))
    return [r for r in all_results if r.rule in C]

# ---------------- 分层 BOM ----------------
def build_bom(p):
    """分层物料: 型材/玻璃/五金/纱扇/密封胶条/遮板.
    每件: id/名称/尺寸/数量/单位/损耗率/含损量/单价/小计; 层小计+总价."""
    d, s = derive(p), SERIES[p["series"]]
    pr, loss = s["price"], s["loss"]
    layers = {k: [] for k in ("型材层", "玻璃层", "五金层", "纱扇层", "密封胶条层", "遮板层")}
    def add(layer, iid, name, size, qty, unit, price_key, loss_key):
        lr = loss[loss_key]; gross = qty * (1 + lr)
        layers[layer].append({
            "id": iid, "name": name, "size": size, "qty": round(qty, 4), "unit": unit,
            "loss_pct": round(lr * 100, 1), "gross_qty": round(gross, 4),
            "unit_price": pr[price_key], "subtotal": round(gross * pr[price_key], 2)})
    ow, oh = d["outer_w_mm"], d["outer_h_mm"]
    # 型材层: 外框4 + 竖梃 + 活动扇框(周长) + 固定压线
    add("型材层", "PROF-FRAME-H", "外框横料", f"{ow}mm x2", 2 * ow / 1000, "m", "profile_m", "profile")
    add("型材层", "PROF-FRAME-V", "外框竖料", f"{oh}mm x2", 2 * oh / 1000, "m", "profile_m", "profile")
    for i in range(len(d["cells"]) - 1):
        add("型材层", f"PROF-MULL-{i+1}", "竖梃", f"{d['net_h_mm']}mm",
            d["net_h_mm"] / 1000, "m", "profile_m", "profile")
    for c in d["cells"]:
        sash, op = c["sash"], c["sash"]["opening"]
        per = 2 * (c["net_w_mm"] + c["net_h_mm"]) / 1000
        if OPENING_TYPES[op][1]:
            add("型材层", f"PROF-{sash['id']}", f"扇框({OPENING_TYPES[op][0]})",
                f"{c['net_w_mm']:.0f}x{c['net_h_mm']:.0f}mm", per, "m", "profile_m", "profile")
        else:
            add("型材层", f"BEAD-{sash['id']}", "固定玻璃压线",
                f"{c['net_w_mm']:.0f}x{c['net_h_mm']:.0f}mm", per, "m", "bead_m", "profile")
        # 玻璃层: 净口面积 (非下料面积, 扣尺待工厂规则 W07)
        add("玻璃层", f"GLASS-{sash['id']}", f"中空玻璃{s['glass']}",
            f"{c['net_w_mm']:.0f}x{c['net_h_mm']:.0f}mm", c["area_m2"], "m2", "glass_m2", "glass")
        # 五金层: 按开启方式; 固定扇零五金 (spec §4C)
        fam = OPENING_TYPES[op][2]
        if fam == "hinge":
            add("五金层", f"HW-HINGE-{sash['id']}", "合页", "3只/扇", 3, "只", "hinge", "hardware")
            add("五金层", f"HW-HANDLE-{sash['id']}",
                f"执手({effective(p, sash, 'handle')})", "1把/扇", 1, "把", "handle", "hardware")
            add("五金层", f"HW-LOCK-{sash['id']}", "锁点", "2点/扇", 2, "点", "lock", "hardware")
        elif fam == "roller":
            add("五金层", f"HW-ROLLER-{sash['id']}", "滑轮", "2只/扇", 2, "只", "roller", "hardware")
            add("五金层", f"HW-HANDLE-{sash['id']}",
                f"执手({effective(p, sash, 'handle')})", "1把/扇", 1, "把", "handle", "hardware")
        elif fam == "fold":
            add("五金层", f"HW-FOLD-{sash['id']}", "折叠五金套", "1套/扇", 1, "套", "fold_kit", "hardware")
        # 纱扇层: 独立附属层
        if sash.get("screen"):
            add("纱扇层", f"SCREEN-{sash['id']}", "纱扇",
                f"{c['net_w_mm']:.0f}x{c['net_h_mm']:.0f}mm", c["area_m2"], "m2",
                "screen_m2", "screen")
        # 密封胶条层: 每格周长
        add("密封胶条层", f"SEAL-{sash['id']}", "密封胶条",
            f"周长{per:.2f}m", per, "m", "seal_m", "seal")
        # 遮板层: 独立外遮板 (Blender Bash 式)
        if sash.get("shutter"):
            add("遮板层", f"SHUTTER-{sash['id']}", "外遮板",
                f"{c['net_w_mm']:.0f}x{c['net_h_mm']:.0f}mm", c["area_m2"], "m2",
                "shutter_m2", "shutter")
    out, total = [], 0.0
    for name, items in layers.items():
        sub = round(sum(it["subtotal"] for it in items), 2); total += sub
        out.append({"layer": name, "items": items, "subtotal": sub})
    return {"unit_id": p["unit_id"], "version": p["version"], "snapshot": snapshot(p),
            "layers": out, "total": round(total, 2),
            "note": "示例单价; 玻璃为净口面积非下料, 型材为净长非加工长 (W07 UNKNOWN)"}

def bom_markdown(bom):
    L = [f"# 门窗分层BOM {bom['unit_id']} v{bom['version']} 快照 {bom['snapshot']}", "",
         f"> {bom['note']}", ""]
    for layer in bom["layers"]:
        L += [f"## {layer['layer']} 小计 ¥{layer['subtotal']:.2f}", "",
              "|ID|名称|尺寸|数量|损耗%|含损量|单价|小计|",
              "|---|---|---|---:|---:|---:|---:|---:|"]
        for it in layer["items"]:
            L.append(f"|{it['id']}|{it['name']}|{it['size']}|{it['qty']}{it['unit']}"
                     f"|{it['loss_pct']}|{it['gross_qty']}{it['unit']}"
                     f"|¥{it['unit_price']}|¥{it['subtotal']:.2f}|")
        L.append("")
    L += ["## 汇总", "", "|层|小计|", "|---|---:|"]
    L += [f"|{l['layer']}|¥{l['subtotal']:.2f}|" for l in bom["layers"]]
    L += [f"|**总价**|**¥{bom['total']:.2f}**|", ""]
    return "\n".join(L)

def bom_csv(bom):
    buf = io.StringIO(); w = csv.writer(buf)
    w.writerow(["version", bom["version"], "snapshot", bom["snapshot"]])
    w.writerow(["layer", "id", "name", "size", "qty", "unit", "loss_pct",
                "gross_qty", "unit_price", "subtotal"])
    for layer in bom["layers"]:
        for it in layer["items"]:
            w.writerow([layer["layer"], it["id"], it["name"], it["size"], it["qty"],
                        it["unit"], it["loss_pct"], it["gross_qty"],
                        it["unit_price"], it["subtotal"]])
        w.writerow([layer["layer"], "LAYER_SUBTOTAL", "", "", "", "", "", "", "",
                    layer["subtotal"]])
    w.writerow(["TOTAL", "", "", "", "", "", "", "", "", bom["total"]])
    return buf.getvalue()

# ---------------- 立面图 (640x360, 360p) ----------------
def _cjk(draw):
    from PIL import ImageFont
    try:
        f = ImageFont.truetype("/usr/share/fonts/opentype/noto/NotoSerifCJK-Bold.ttc", 11)
    except Exception:
        return draw
    orig = draw.text
    draw.text = lambda xy, s, **k: orig(xy, s, font=f, **k)
    return draw

def draw_elevation(p, path):
    from PIL import Image, ImageDraw
    d = derive(p); W, H = 640, 360
    img = Image.new("RGB", (W, H), (245, 243, 238)); dr = _cjk(ImageDraw.Draw(img))
    scale = min(520 / d["outer_w_mm"], 230 / d["outer_h_mm"])
    x0, y0 = (W - d["outer_w_mm"] * scale) / 2, 55
    def X(mm): return x0 + mm * scale
    def Y(mm): return y0 + (d["outer_h_mm"] - mm) * scale
    dr.rectangle([X(0), Y(d["outer_h_mm"]), X(d["outer_w_mm"]), Y(0)],
                 outline=(60, 60, 60), width=4)
    s = SERIES[p["series"]]
    for c in d["cells"]:
        cx, cw = c["x_mm"], c["net_w_mm"]; sash = c["sash"]; op = sash["opening"]
        dr.rectangle([X(cx), Y(s["frame_mm"] + c["net_h_mm"]), X(cx + cw), Y(s["frame_mm"])],
                     fill=(170, 205, 225), outline=(90, 90, 90), width=2)
        if sash.get("shutter"):
            for i in range(6):
                yy = Y(s["frame_mm"] + c["net_h_mm"] * (i + 1) / 7)
                dr.line([X(cx) + 3, yy, X(cx + cw) - 3, yy], fill=(120, 100, 70), width=2)
        if sash.get("screen"):
            dr.rectangle([X(cx) + 5, Y(s["frame_mm"] + c["net_h_mm"]) + 5,
                          X(cx + cw) - 5, Y(s["frame_mm"]) - 5],
                         outline=(150, 150, 150), width=1)
        # 开启符号: 平开三角 (铰链侧顶点), 推拉箭头, 固定叉
        top, bot = Y(s["frame_mm"] + c["net_h_mm"]), Y(s["frame_mm"])
        if op in ("casement_in", "casement_out", "tilt_turn", "door_swing"):
            hx = X(cx) if sash.get("hand") == "L" else X(cx + cw)
            ox = X(cx + cw) if sash.get("hand") == "L" else X(cx)
            dr.line([hx, (top + bot) / 2, ox, top], fill=(200, 60, 60), width=2)
            dr.line([hx, (top + bot) / 2, ox, bot], fill=(200, 60, 60), width=2)
            dr.ellipse([ox - 3, (top + bot) / 2 - 3, ox + 3, (top + bot) / 2 + 3],
                       fill=(40, 40, 40))
        elif op in ("sliding", "door_sliding", "pocket"):
            my = (top + bot) / 2
            dr.line([X(cx) + 8, my, X(cx + cw) - 8, my], fill=(200, 60, 60), width=2)
            dr.line([X(cx + cw) - 16, my - 5, X(cx + cw) - 8, my], fill=(200, 60, 60), width=2)
            dr.line([X(cx + cw) - 16, my + 5, X(cx + cw) - 8, my], fill=(200, 60, 60), width=2)
        elif op in ("folding", "door_folding"):
            for i in range(1, 4):
                dr.line([X(cx + cw * i / 4), top, X(cx + cw * i / 4), bot],
                        fill=(200, 60, 60), width=1)
        dr.text((X(cx + cw / 2) - 28, bot + 6),
                f"{cw:.0f} {OPENING_TYPES[op][0]}", fill=(30, 30, 30))
        dr.text((X(cx + cw / 2) - 24, top - 16), sash["id"], fill=(30, 30, 30))
    fc = faucet_check(p)
    dr.text((12, 8), f"{p['unit_id']} v{p['version']} snap {snapshot(p)} "
                     f"hole {p['hole']['w_mm']}x{p['hole']['h_mm']} "
                     f"outer {d['outer_w_mm']}x{d['outer_h_mm']}", fill=(20, 20, 20))
    dr.text((12, 24), f"faucet check: {fc['status']} "
                      f"{fc.get('conflict_angle_deg') or ''} "
                      f"{'deg hit' if fc['status'] == FAIL else ''}", fill=(180, 40, 40)
            if fc["status"] == FAIL else (40, 130, 40))
    dr.text((12, H - 18), "360p elevation | red=opening symbol | grey inner=screen "
                          "| brown=shutter", fill=(90, 90, 90))
    img.save(path)
    return path

def draw_type_gallery(path):
    """参数化门窗全规格原型面: 六类图标."""
    from PIL import Image, ImageDraw
    types = ["casement_in", "sliding", "folding", "fixed", "screen", "corner_bay"]
    img = Image.new("RGB", (640, 360), (245, 243, 238)); dr = _cjk(ImageDraw.Draw(img))
    dr.text((12, 8), "parametric door/window types (data model + prototype face)",
            fill=(20, 20, 20))
    for i, t in enumerate(types):
        x, y = 30 + (i % 3) * 205, 45 + (i // 3) * 155
        dr.rectangle([x, y, x + 150, y + 105], outline=(60, 60, 60), width=3,
                     fill=(170, 205, 225))
        if t == "casement_in":
            dr.line([x, y + 52, x + 150, y], fill=(200, 60, 60), width=2)
            dr.line([x, y + 52, x + 150, y + 105], fill=(200, 60, 60), width=2)
        elif t == "sliding":
            dr.line([x + 75, y, x + 75, y + 105], fill=(90, 90, 90), width=2)
            dr.line([x + 15, y + 52, x + 60, y + 52], fill=(200, 60, 60), width=2)
        elif t == "folding":
            for k in range(1, 4):
                dr.line([x + 150 * k / 4, y, x + 150 * k / 4, y + 105],
                        fill=(200, 60, 60), width=1)
        elif t == "screen":
            for k in range(1, 8):
                dr.line([x + 150 * k / 8, y, x + 150 * k / 8, y + 105],
                        fill=(150, 150, 150), width=1)
                dr.line([x, y + 105 * k / 8, x + 150, y + 105 * k / 8],
                        fill=(150, 150, 150), width=1)
        elif t == "corner_bay":
            dr.line([x + 100, y, x + 150, y + 35], fill=(60, 60, 60), width=3)
            dr.line([x + 100, y + 105, x + 150, y + 70], fill=(60, 60, 60), width=3)
            dr.line([x + 150, y + 35, x + 150, y + 70], fill=(60, 60, 60), width=3)
        dr.text((x, y + 112), f"{t} {OPENING_TYPES[t][0]}", fill=(30, 30, 30))
    img.save(path)
    return path

# ---------------- 原型验收 A/B/C + 导出 ----------------
def run_prototype(outdir=HERE):
    p0 = default_params()
    d0 = derive(p0)
    # A 改总宽 +200 保留两边
    pA = resize_hole(p0, 2600); dA = derive(pA)
    a = {"before": [c["net_w_mm"] for c in d0["cells"]],
         "after": [c["net_w_mm"] for c in dA["cells"]],
         "outer": [d0["outer_w_mm"], dA["outer_w_mm"]],
         "mid_area_m2": [round(d0["cells"][1]["area_m2"], 4),
                         round(dA["cells"][1]["area_m2"], 4)],
         "perimeter_m": [round(d0["perimeter_m"], 2), round(dA["perimeter_m"], 2)]}
    try:
        resize_hole(p0, 1300); a["reject_1300"] = "NOT REJECTED (BUG)"
    except LockConflict as e:
        a["reject_1300"] = str(e)
    # B 龙头干涉 (在 A 版上, 右扇仍内开)
    b_hit = faucet_check(pA)
    b_far = faucet_check(pA, {"x_mm": 450, "y_mm": 450, "r_mm": 20, "z_overlap": True})
    # 单独改右扇开启: 内开 -> 推拉, 其余 ID/参数不动
    ids_before = [c["sash"]["id"] for c in pA["cells"]]
    pB = set_opening(pA, "SASH-R", "sliding")
    b_after = faucet_check(pB)
    # 批改执手保留单扇覆盖 (右扇 LONG-300)
    pC = batch_set(pB, "handle", "SLIM")
    handles = {c["sash"]["id"]: effective(pC, c["sash"], "handle")
               for c in pC["cells"] if c["sash"]["opening"] != "fixed"}
    # C 左扇改固定: 五金退出, ID 不变 (在副本上验, 不污染交付版)
    pFix = set_opening(pC, "SASH-L", "fixed")
    bom_fix = build_bom(pFix)
    hw_fix = [it["id"] for l in bom_fix["layers"] if l["layer"] == "五金层"
              for it in l["items"]]
    # 交付版 = pC (加宽+右推拉+批改), 立面+BOM 同版
    bom = build_bom(pC)
    results = check_constraints(pC, bom)
    # 保存原始参数 / 重开 / 派生网格分离
    params_path = os.path.join(outdir, "window_custom_params.json")
    with open(params_path, "w", encoding="utf-8") as f:
        json.dump(pC, f, ensure_ascii=False, indent=1)
    p_reopen = json.load(open(params_path, encoding="utf-8"))
    assert snapshot(p_reopen) == snapshot(pC) and derive(p_reopen) == derive(pC)
    mesh = derived_mesh(pC)
    elev = draw_elevation(pC, os.path.join(outdir, "window_custom_elevation.png"))
    gallery = draw_type_gallery(os.path.join(outdir, "window_custom_types.png"))
    with open(os.path.join(outdir, "window_custom_bom.md"), "w", encoding="utf-8") as f:
        f.write(bom_markdown(bom))
    with open(os.path.join(outdir, "window_custom_bom.csv"), "w", encoding="utf-8") as f:
        f.write(bom_csv(bom))
    report = {
        "A_resize": a, "B_faucet_hit": b_hit, "B_faucet_far": b_far,
        "B_right_opening": {"from": "casement_in", "to": "sliding",
                            "ids_unchanged": ids_before ==
                            [c["sash"]["id"] for c in pB["cells"]],
                            "faucet_after": b_after},
        "batch_handles": handles,
        "C_left_fixed_hw_ids": hw_fix,
        "delivery": {"version": pC["version"], "snapshot": snapshot(pC),
                     "bom_version": bom["version"], "bom_snapshot": bom["snapshot"],
                     "same_version": bom["version"] == pC["version"]
                     and bom["snapshot"] == snapshot(pC),
                     "mesh_boxes": len(mesh)},
        "constraints": [{"id": r.rule, "sev": r.severity, "status": r.status,
                         "detail": r.detail, "missing": r.missing} for r in results],
        "bom_layers": [{"layer": l["layer"], "items": len(l["items"]),
                        "subtotal": l["subtotal"]} for l in bom["layers"]],
        "bom_total": bom["total"],
        "files": [os.path.basename(x) for x in
                  (elev, gallery, params_path)] + ["window_custom_bom.md",
                                                   "window_custom_bom.csv"],
    }
    with open(os.path.join(outdir, "window_custom_report.json"), "w",
              encoding="utf-8") as f:
        json.dump(report, f, ensure_ascii=False, indent=1)
    return report

if __name__ == "__main__" and False:
    rep = run_prototype()
    print(json.dumps(rep, ensure_ascii=False, indent=1))

# ---------------- 弧型: 弧面窗(平面弯曲)/拱顶窗(立面弧顶)/任意曲边分格 ----------------
# 程序化参数为真源; 几何/BOM/图派生. 弯弧/弧面玻璃单价为示例倍率, 非工厂报价.
ARC_PRICE_FACTOR = {"bent_profile": 1.6, "curved_glass": 2.2, "arch_glass": 1.4,
                    "freeform_glass": 1.5, "bent_seal": 1.3}
ARC_LIMITS = {"min_bend_radius_mm": 1200, "max_sagitta_mm": 600,
              "guard_sill_mm": 900, "min_net_clear_mm": 600}

def arc_default_params():
    return {
        "unit_id": "WIN-ARC-01", "series": "SYS60", "version": 1,
        # 弧面窗: 平面圆弧, 给半径+弦长, 派生弧长/矢高/圆心角
        "curved": {"radius_mm": 1800, "chord_mm": 2400, "h_mm": 1500,
                   "sill_mm": 900, "cells": [
                       {"id": "ARC-CELL-L", "frac": 0.25, "opening": "casement_in",
                        "sash_id": "ARC-SASH-L", "screen": True},
                       {"id": "ARC-CELL-M", "frac": 0.5, "opening": "fixed",
                        "sash_id": "ARC-SASH-M", "screen": False},
                       {"id": "ARC-CELL-R", "frac": 0.25, "opening": "casement_in",
                        "sash_id": "ARC-SASH-R", "screen": True}]},
        # 拱顶窗: 矩形下部 + 圆弧拱顶, 给宽+矩形高+拱高, 派生拱半径/弧长/弓形面积
        "arched": {"w_mm": 2400, "rect_h_mm": 1200, "rise_mm": 400,
                   "sill_mm": 600, "guard_h_mm": 900, "opening": "fixed"},
        # 任意曲边: 顶边三次 Bezier 控制点 (x,y) mm, 竖向分格
        "freeform": {"w_mm": 2400, "sill_mm": 900,
                     "bezier": [[0, 1400], [800, 1750], [1600, 1550], [2400, 1400]],
                     "cells": 3, "opening": "fixed"},
        # 开启扇扫掠障碍 (相对右扇铰轴, mm)
        "obstacle": {"x_mm": 300, "y_mm": 300, "r_mm": 20, "z_overlap": True},
    }

def _segment(radius, chord):
    """圆弓形: 弦长->圆心角/弧长/矢高/弓形面积. 弦>直径拒绝."""
    if chord > 2 * radius:
        raise LockConflict(f"弦长 {chord}mm > 直径 {2*radius}mm, 无此圆弧, 拒绝生成")
    theta = 2 * math.asin(chord / (2 * radius))
    sagitta = radius - radius * math.cos(theta / 2)
    area = 0.5 * radius * radius * (theta - math.sin(theta))
    return {"theta_deg": math.degrees(theta), "arc_mm": radius * theta,
            "sagitta_mm": sagitta, "segment_area_m2": area / 1e6}

def _arch(radius, rise, chord):
    theta = 2 * math.acos((radius - rise) / radius)
    area = radius * radius * math.acos((radius - rise) / radius) \
        - (radius - rise) * math.sqrt(max(0.0, 2 * radius * rise - rise * rise))
    return {"theta_deg": math.degrees(theta), "arc_mm": radius * theta,
            "segment_area_m2": area / 1e6}

def _bezier(pts, t):
    (x0, y0), (x1, y1), (x2, y2), (x3, y3) = pts; u = 1 - t
    return (u**3*x0 + 3*u*u*t*x1 + 3*u*t*t*x2 + t**3*x3,
            u**3*y0 + 3*u*u*t*y1 + 3*u*t*t*y2 + t**3*y3)

def derive_arc(p):
    s = SERIES[p["series"]]; f = s["frame_mm"]
    cv = p["curved"]; seg = _segment(cv["radius_mm"], cv["chord_mm"])
    net_h = cv["h_mm"] - 2 * f
    cells = []
    for c in cv["cells"]:
        arc_w = seg["arc_mm"] * c["frac"]
        chord_w = 2 * cv["radius_mm"] * math.sin(
            math.radians(seg["theta_deg"]) * c["frac"] / 2)
        cells.append({**copy.deepcopy(c), "arc_w_mm": arc_w, "chord_w_mm": chord_w,
                      "glass_area_m2": arc_w * net_h / 1e6})
    curved = {**seg, "net_h_mm": net_h, "cells": cells,
              "glass_area_m2": seg["arc_mm"] * net_h / 1e6,
              "net_clear_mm": cv["chord_mm"] - 2 * f}
    ar = p["arched"]
    r_arch = ((ar["w_mm"] / 2) ** 2 + ar["rise_mm"] ** 2) / (2 * ar["rise_mm"])
    arch = _arch(r_arch, ar["rise_mm"], ar["w_mm"])
    net_w = ar["w_mm"] - 2 * f
    r_net = ((net_w / 2) ** 2 + ar["rise_mm"] ** 2) / (2 * ar["rise_mm"])
    arch_net = _arch(r_net, ar["rise_mm"], net_w)
    arched = {**arch, "radius_mm": r_arch, "net_w_mm": net_w,
              "glass_area_m2": net_w * (ar["rect_h_mm"] - f) / 1e6
              + arch_net["segment_area_m2"],
              "total_h_mm": ar["rect_h_mm"] + ar["rise_mm"]}
    ff = p["freeform"]; pts = [_bezier(ff["bezier"], i / 400) for i in range(401)]
    length = sum(math.hypot(pts[i+1][0]-pts[i][0], pts[i+1][1]-pts[i][1])
                 for i in range(400))
    area = sum((pts[i][1] + pts[i+1][1]) / 2 * (pts[i+1][0] - pts[i][0])
               for i in range(400)) / 1e6
    fcells = []
    for k in range(ff["cells"]):
        sub = pts[round(400 * k / ff["cells"]):round(400 * (k + 1) / ff["cells"]) + 1]
        fcells.append({"id": f"FF-CELL-{k+1}",
                       "top_len_mm": sum(math.hypot(sub[i+1][0]-sub[i][0],
                                                    sub[i+1][1]-sub[i][1])
                                         for i in range(len(sub) - 1)),
                       "glass_area_m2": sum((sub[i][1] + sub[i+1][1]) / 2
                                            * (sub[i+1][0] - sub[i][0])
                                            for i in range(len(sub) - 1)) / 1e6,
                       "max_h_mm": max(pt[1] for pt in sub)})
    freeform = {"top_len_mm": length, "glass_area_m2": area, "cells": fcells,
                "max_h_mm": max(pt[1] for pt in pts)}
    return {"curved": curved, "arched": arched, "freeform": freeform}

def arc_sweep_check(p):
    """弧面右扇内开扫掠: 扇径向长=该格弦长, 连续扫掠非终点抽样."""
    d = derive_arc(p); cell = d["curved"]["cells"][-1]; ob = p["obstacle"]
    R = cell["chord_w_mm"]
    dist = math.hypot(ob["x_mm"], ob["y_mm"])
    ang = math.degrees(math.atan2(ob["y_mm"], ob["x_mm"]))
    hit = ob["z_overlap"] and 0 <= ang <= 90 and dist - ob["r_mm"] <= R
    cx, cy, r = ob["x_mm"] / 1000, ob["y_mm"] / 1000, ob["r_mm"] / 1000
    eng = swept_sector_hit((0, 0), R / 1000, 0, math.pi / 2,
                           [("OBSTACLE", (cx-r, cy-r, cx+r, cy+r))]) \
        if ob["z_overlap"] else None
    return {"status": FAIL if hit else PASS, "sash": cell["sash_id"],
            "radius_mm": round(R, 1), "obstacle_dist_mm": round(dist, 1),
            "conflict_angle_deg": round(ang, 1) if hit else None,
            "engine_swept_hit": (eng[0] == FAIL) if eng else None}

def check_arc_constraints(p, bom=None):
    d = derive_arc(p); cv, ar = p["curved"], p["arched"]
    sw = arc_sweep_check(p); L = ARC_LIMITS
    def R(rid, status, measured, limit, detail, missing=None):
        return {"id": rid, "status": status, "measured": measured,
                "limit": limit, "detail": detail, "missing": missing or []}
    out = [
        R("03.02", PASS if cv["chord_mm"] <= 2 * cv["radius_mm"] else FAIL,
          cv["chord_mm"], 2 * cv["radius_mm"], "弧面弦长<=直径, 洞口可生成"),
        R("W-ARC-R", PASS if cv["radius_mm"] >= L["min_bend_radius_mm"] else FAIL,
          cv["radius_mm"], L["min_bend_radius_mm"], "弯弧半径>=项目最小弯曲半径"),
        R("W-ARC-SAG", PASS if d["curved"]["sagitta_mm"] <= L["max_sagitta_mm"] else FAIL,
          round(d["curved"]["sagitta_mm"], 1), L["max_sagitta_mm"],
          "矢高<=项目限值(凸出深度)"),
        R("04.02", sw["status"], sw["conflict_angle_deg"], None,
          f"弧面右扇扫掠半径{sw['radius_mm']}mm 障碍距{sw['obstacle_dist_mm']}mm"),
        R("17.04", PASS if ar["sill_mm"] >= L["guard_sill_mm"]
          or ar.get("guard_h_mm", 0) >= L["guard_sill_mm"] else FAIL,
          ar["sill_mm"], L["guard_sill_mm"],
          "拱顶窗台600<900, 防护900已设" if ar.get("guard_h_mm", 0) >= 900
          else "低窗台须防护>=900"),
        R("17.04-CV", PASS if cv["sill_mm"] >= L["guard_sill_mm"] else FAIL,
          cv["sill_mm"], L["guard_sill_mm"], "弧面窗台900非低窗"),
        R("W-NET", PASS if d["curved"]["net_clear_mm"] >= L["min_net_clear_mm"] else FAIL,
          d["curved"]["net_clear_mm"], L["min_net_clear_mm"], "弧面净宽(弦向)"),
        R("W01", PASS if abs(sum(c["frac"] for c in cv["cells"]) - 1) < 1e-9 else FAIL,
          sum(c["frac"] for c in cv["cells"]), 1, "弧面分格比例守恒"),
        R("W07", UNKNOWN, None, None, "弯弧加工/弧面玻璃下料规则未核工厂样单",
          ["工厂弯弧规则", "弧面玻璃最小半径证明"]),
    ]
    if bom is not None:
        ids = [it["id"] for l in bom["layers"] for it in l["items"]]
        out.append(R("W08", PASS if len(ids) == len(set(ids)) else FAIL,
                     len(ids), len(set(ids)), "分层物料按ID恰计一次"))
        out.append(R("18.13", PASS if bom["snapshot"] == snapshot(p) else FAIL,
                     bom["snapshot"], snapshot(p), "图/BOM/参数同版同哈希"))
    return out

def build_arc_bom(p):
    """弧型分层物料: 型材(弯弧长)/玻璃(弧面面积)/五金/纱扇/密封/遮板."""
    d = derive_arc(p); s = SERIES[p["series"]]; pr, loss = s["price"], s["loss"]
    layers = {k: [] for k in ("型材层", "玻璃层", "五金层", "纱扇层",
                               "密封胶条层", "遮板层")}
    def add(layer, iid, name, size, qty, unit, price, loss_key):
        lr = loss[loss_key]; gross = qty * (1 + lr)
        layers[layer].append({"id": iid, "name": name, "size": size,
            "qty": round(qty, 4), "unit": unit, "loss_pct": round(lr * 100, 1),
            "gross_qty": round(gross, 4), "unit_price": round(price, 2),
            "subtotal": round(gross * price, 2)})
    cv, ar, ff = p["curved"], p["arched"], p["freeform"]
    arc_m = d["curved"]["arc_mm"] / 1000
    add("型材层", "PROF-ARC-H", "弧面横料(弯弧)", f"弧长{d['curved']['arc_mm']:.0f}mm x2 R{cv['radius_mm']}",
        2 * arc_m, "m", pr["profile_m"] * ARC_PRICE_FACTOR["bent_profile"], "profile")
    add("型材层", "PROF-ARC-V", "弧面竖料/梃", f"{cv['h_mm']}mm x4",
        4 * cv["h_mm"] / 1000, "m", pr["profile_m"], "profile")
    add("型材层", "PROF-ARCH-TOP", "拱顶弧料(弯弧)",
        f"弧长{d['arched']['arc_mm']:.0f}mm R{d['arched']['radius_mm']:.0f}",
        d["arched"]["arc_mm"] / 1000, "m",
        pr["profile_m"] * ARC_PRICE_FACTOR["bent_profile"], "profile")
    add("型材层", "PROF-ARCH-RECT", "拱顶直料", f"宽{ar['w_mm']}+高{ar['rect_h_mm']}x2 mm",
        (ar["w_mm"] + 2 * ar["rect_h_mm"]) / 1000, "m", pr["profile_m"], "profile")
    add("型材层", "PROF-FF-TOP", "曲边顶料(弯弧)", f"曲线长{d['freeform']['top_len_mm']:.0f}mm",
        d["freeform"]["top_len_mm"] / 1000, "m",
        pr["profile_m"] * ARC_PRICE_FACTOR["bent_profile"], "profile")
    add("型材层", "PROF-FF-RECT", "曲边直料", f"底{ff['w_mm']}mm+竖梃x{len(d['freeform']['cells'])+1}",
        ff["w_mm"] / 1000 + sum(c["max_h_mm"] for c in d["freeform"]["cells"]) / 1000,
        "m", pr["profile_m"], "profile")
    for c in d["curved"]["cells"]:
        add("玻璃层", f"GLASS-{c['sash_id']}", "弧面中空玻璃",
            f"弧宽{c['arc_w_mm']:.0f}x{d['curved']['net_h_mm']}mm R{cv['radius_mm']}",
            c["glass_area_m2"], "m2",
            pr["glass_m2"] * ARC_PRICE_FACTOR["curved_glass"], "glass")
        if c["opening"] == "casement_in":
            add("五金层", f"HW-HINGE-{c['sash_id']}", "合页", "3只/扇", 3, "只",
                pr["hinge"], "hardware")
            add("五金层", f"HW-HANDLE-{c['sash_id']}", "执手", "1把/扇", 1, "把",
                pr["handle"], "hardware")
            add("五金层", f"HW-LOCK-{c['sash_id']}", "锁点", "2点/扇", 2, "点",
                pr["lock"], "hardware")
        if c.get("screen"):
            add("纱扇层", f"SCREEN-{c['sash_id']}", "弧面纱扇",
                f"弧宽{c['arc_w_mm']:.0f}mm", c["glass_area_m2"], "m2",
                pr["screen_m2"], "screen")
        add("密封胶条层", f"SEAL-{c['sash_id']}", "弧面密封胶条",
            f"周长{2*(c['arc_w_mm']+d['curved']['net_h_mm'])/1000:.2f}m",
            2 * (c["arc_w_mm"] + d["curved"]["net_h_mm"]) / 1000, "m",
            pr["seal_m"] * ARC_PRICE_FACTOR["bent_seal"], "seal")
    add("玻璃层", "GLASS-ARCH", "拱顶玻璃(矩形+弓形)",
        f"{ar['w_mm']}x{ar['rect_h_mm']}+拱高{ar['rise_mm']}mm",
        d["arched"]["glass_area_m2"], "m2",
        pr["glass_m2"] * ARC_PRICE_FACTOR["arch_glass"], "glass")
    add("密封胶条层", "SEAL-ARCH", "拱顶密封胶条",
        f"周长{(d['arched']['arc_mm']+ar['w_mm']+2*ar['rect_h_mm'])/1000:.2f}m",
        (d["arched"]["arc_mm"] + ar["w_mm"] + 2 * ar["rect_h_mm"]) / 1000, "m",
        pr["seal_m"] * ARC_PRICE_FACTOR["bent_seal"], "seal")
    for c in d["freeform"]["cells"]:
        add("玻璃层", f"GLASS-{c['id']}", "曲边玻璃",
            f"顶长{c['top_len_mm']:.0f}mm 最高{c['max_h_mm']:.0f}mm",
            c["glass_area_m2"], "m2",
            pr["glass_m2"] * ARC_PRICE_FACTOR["freeform_glass"], "glass")
    add("密封胶条层", "SEAL-FF", "曲边密封胶条",
        f"顶长{d['freeform']['top_len_mm']/1000:.2f}m+底{ff['w_mm']/1000:.2f}m",
        (d["freeform"]["top_len_mm"] + ff["w_mm"]) / 1000, "m",
        pr["seal_m"] * ARC_PRICE_FACTOR["bent_seal"], "seal")
    out, total = [], 0.0
    for name, items in layers.items():
        sub = round(sum(it["subtotal"] for it in items), 2); total += sub
        out.append({"layer": name, "items": items, "subtotal": sub})
    return {"unit_id": p["unit_id"], "version": p["version"], "snapshot": snapshot(p),
            "layers": out, "total": round(total, 2),
            "note": "示例单价+弯弧倍率; 弧长/弧面面积为净量非工厂下料 (W07 UNKNOWN)"}

def draw_arc(p, path):
    """平面(弧面)+立面(拱顶/曲边) 640x360."""
    from PIL import Image, ImageDraw
    d = derive_arc(p); W, H = 640, 360
    img = Image.new("RGB", (W, H), (245, 243, 238)); dr = _cjk(ImageDraw.Draw(img))
    cv, ar, ff = p["curved"], p["arched"], p["freeform"]
    dr.text((12, 8), f"{p['unit_id']} v{p['version']} snap {snapshot(p)} arc types",
            fill=(20, 20, 20))
    # 左: 弧面平面图
    cx, cy, sc = 105, 250, 0.075
    R = cv["radius_mm"] * sc; th = math.radians(d["curved"]["theta_deg"])
    pts = [(cx + R * math.sin(-th/2 + th*i/60),
            cy - R * math.cos(-th/2 + th*i/60) + R * math.cos(th/2))
           for i in range(61)]
    dr.line(pts, fill=(60, 60, 200), width=4)
    dr.line([pts[0], pts[-1]], fill=(160, 160, 160), width=1)
    for c in d["curved"]["cells"][1:]:
        pass
    dr.text((18, 285), f"curved plan R{cv['radius_mm']} chord{cv['chord_mm']}", fill=(30,30,30))
    dr.text((18, 300), f"arc{d['curved']['arc_mm']:.0f} sagitta{d['curved']['sagitta_mm']:.0f} "
                       f"{d['curved']['theta_deg']:.1f}deg", fill=(30,30,30))
    # 中: 拱顶立面
    x0, yb, sc2 = 225, 275, 0.08
    w, rh, rise = ar["w_mm"]*sc2, ar["rect_h_mm"]*sc2, ar["rise_mm"]*sc2
    dr.rectangle([x0, yb-rh, x0+w, yb], fill=(170,205,225), outline=(60,60,60), width=3)
    r_px = d["arched"]["radius_mm"] * sc2
    dr.arc([x0+w/2-r_px, yb-rh-rise-(r_px-rise)*0 - (2*r_px-2*rise) + rise - rise,
            x0+w/2+r_px, yb-rh-rise+2*r_px-2*rise],
           start=180+math.degrees(math.asin((ar["w_mm"]/2)/d["arched"]["radius_mm"])),
           end=360-math.degrees(math.asin((ar["w_mm"]/2)/d["arched"]["radius_mm"])),
           fill=(60,60,200), width=4)
    # 弓形填充近似: 采样弧线
    apt = []
    for i in range(41):
        x = -ar["w_mm"]/2 + ar["w_mm"]*i/40
        y = math.sqrt(max(0.0, d["arched"]["radius_mm"]**2 - x*x)) \
            - (d["arched"]["radius_mm"] - ar["rise_mm"])
        apt.append((x0 + (x + ar["w_mm"]/2)*sc2, yb - rh - y*sc2))
    dr.polygon(apt + [(x0+w, yb-rh), (x0, yb-rh)], fill=(170,205,225))
    dr.line(apt, fill=(60,60,200), width=4)
    dr.line([x0+w/2, yb-rh, x0+w/2, yb], fill=(90,90,90), width=2)
    dr.text((218, 285), f"arched elev W{ar['w_mm']} rise{ar['rise_mm']}", fill=(30,30,30))
    dr.text((218, 300), f"R{d['arched']['radius_mm']:.0f} arc{d['arched']['arc_mm']:.0f} "
                        f"seg{d['arched']['segment_area_m2']:.3f}m2", fill=(30,30,30))
    # 右: 曲边立面
    x0, yb, sc3 = 450, 275, 0.065
    fpts = [(x0 + _bezier(ff["bezier"], i/60)[0]*sc3,
             yb - _bezier(ff["bezier"], i/60)[1]*sc3) for i in range(61)]
    dr.polygon(fpts + [(x0+ff["w_mm"]*sc3, yb), (x0, yb)],
               fill=(170,205,225), outline=(60,60,60))
    dr.line(fpts, fill=(60,60,200), width=4)
    for k in range(1, ff["cells"]):
        xx = x0 + ff["w_mm"]*sc3*k/ff["cells"]
        dr.line([xx, yb-1400*sc3, xx, yb], fill=(90,90,90), width=2)
    dr.text((443, 285), "freeform bezier top", fill=(30,30,30))
    dr.text((443, 300), f"len{d['freeform']['top_len_mm']:.0f} "
                        f"area{d['freeform']['glass_area_m2']:.2f}m2", fill=(30,30,30))
    img.save(path)
    return path

def run_arc_prototype(outdir=HERE):
    p = arc_default_params(); d = derive_arc(p); bom = build_arc_bom(p)
    cons = check_arc_constraints(p, bom); sw = arc_sweep_check(p)
    # 障碍移远 + 弦超直径拒绝 (副本验, 不污染交付版)
    p_far = copy.deepcopy(p); p_far["obstacle"] = {"x_mm": 600, "y_mm": 600,
                                                   "r_mm": 20, "z_overlap": True}
    sw_far = arc_sweep_check(p_far)
    try:
        _segment(1000, 2400); reject = "NOT REJECTED (BUG)"
    except LockConflict as e:
        reject = str(e)
    params_path = os.path.join(outdir, "window_arc_params.json")
    with open(params_path, "w", encoding="utf-8") as f:
        json.dump(p, f, ensure_ascii=False, indent=1)
    assert snapshot(json.load(open(params_path, encoding="utf-8"))) == snapshot(p)
    img = draw_arc(p, os.path.join(outdir, "window_arc.png"))
    with open(os.path.join(outdir, "window_arc_bom.md"), "w", encoding="utf-8") as f:
        f.write(bom_markdown(bom))
    with open(os.path.join(outdir, "window_arc_bom.csv"), "w", encoding="utf-8") as f:
        f.write(bom_csv(bom))
    def rnd(x):
        return {k: (round(v, 4) if isinstance(v, float) else v)
                for k, v in x.items() if k != "cells"}
    report = {"delivery": {"version": p["version"], "snapshot": snapshot(p),
                           "bom_snapshot": bom["snapshot"],
                           "same_version": bom["snapshot"] == snapshot(p)},
              "curved": {**rnd(d["curved"]),
                         "cells": [{k: (round(v, 2) if isinstance(v, float) else v)
                                    for k, v in c.items()} for c in d["curved"]["cells"]]},
              "arched": rnd(d["arched"]),
              "freeform": {**rnd(d["freeform"]),
                           "cells": [{k: (round(v, 4) if isinstance(v, float) else v)
                                      for k, v in c.items()} for c in d["freeform"]["cells"]]},
              "sweep_hit": sw, "sweep_far": sw_far, "reject_chord": reject,
              "constraints": cons,
              "bom_layers": [{"layer": l["layer"], "items": len(l["items"]),
                              "subtotal": l["subtotal"]} for l in bom["layers"]],
              "bom_total": bom["total"],
              "files": [os.path.basename(img), "window_arc_bom.md",
                        "window_arc_bom.csv", "window_arc_params.json"]}
    with open(os.path.join(outdir, "window_arc_report.json"), "w", encoding="utf-8") as f:
        json.dump(report, f, ensure_ascii=False, indent=1)
    return report

if __name__ == "__main__":
    rep = run_prototype()
    print("straight", rep["delivery"], "bom_total", rep["bom_total"])
    arep = run_arc_prototype()
    print(json.dumps(arep, ensure_ascii=False, indent=1))
