#!/usr/bin/env python3
"""Parameter-contract data model for the constraint engine.

A contract pack supplies what geometry alone cannot: project limit tables,
material models/reports, equipment models and measured proofs.  Every entry
is evidence-tagged; example packs are labelled example=True end-to-end and
their results are never presented as real-project qualification.

Pack shape (JSON):
{
 "pack_id": str, "version": str, "example": bool,
 "project": {region,use,building_type,new_or_reno,stage,clauses[]},
 "limits":    {id: {value, unit, source, comparator?}},
 "materials": {id: {kind, model, grade, batch, report_ref, scope}},
 "equipment": {id: {kind, model, ratings{...}, report_ref}},
 "proofs":    {id: {kind, file, clause, signer, scope, expiry, uncertainty}},
 "entries":   {rule_id: {measured, limit | limit_ref, comparator,
                         unit, uncertainty?, evidence_refs[], note,
                         na_proof?}}
}
Comparators: min|max|range|eq|all_true|all_min|all_max|na
Missing/expired evidence, missing limit or undeclared comparator -> UNKNOWN.
"""
import json, math

PASS, FAIL, UNKNOWN, NA = "PASS", "FAIL", "UNKNOWN", "NA"
COMPARATORS = {"min", "max", "range", "eq", "all_true", "all_min", "all_max", "na"}
SCHEMAS = {
    "project": {"region": str, "use": str, "building_type": str,
                "new_or_reno": str, "stage": str, "clauses": list},
    "limits": {"value": (int, float, list, dict), "unit": str, "source": str},
    "materials": {"kind": str, "model": str, "grade": str, "batch": str,
                  "report_ref": str, "scope": str},
    "equipment": {"kind": str, "model": str, "ratings": dict, "report_ref": str},
    "proofs": {"kind": str, "file": str, "clause": str, "signer": str,
               "scope": str, "expiry": str, "uncertainty": (int, float)},
    "entries": {"comparator": str, "evidence_refs": list, "note": str},
}

def validate_pack(pack):
    """Return list of schema errors (empty = valid). Never guesses fields."""
    errs = []
    if not isinstance(pack, dict):
        return ["pack:not-object"]
    for k in ("pack_id", "version", "example", "project", "limits",
              "materials", "equipment", "proofs", "entries"):
        if k not in pack:
            errs.append(f"pack.{k}:missing")
    if errs:
        return errs
    if not isinstance(pack["example"], bool):
        errs.append("pack.example:not-bool")
    for fam, schema in SCHEMAS.items():
        obj = pack.get(fam)
        if fam == "project":
            items = [("project", obj)]
        elif isinstance(obj, dict):
            items = list(obj.items())
        else:
            errs.append(f"{fam}:not-object"); continue
        for oid, rec in items:
            if not isinstance(rec, dict):
                errs.append(f"{fam}.{oid}:not-object"); continue
            for field, typ in schema.items():
                if field not in rec:
                    errs.append(f"{fam}.{oid}.{field}:missing")
                elif not isinstance(rec[field], typ) or isinstance(rec[field], bool) and typ is not bool:
                    errs.append(f"{fam}.{oid}.{field}:type")
    for rid, e in (pack.get("entries") or {}).items():
        if isinstance(e, dict) and e.get("comparator") not in COMPARATORS:
            errs.append(f"entries.{rid}.comparator:unknown")
        if isinstance(e, dict) and e.get("comparator") != "na" \
                and "measured" not in e:
            errs.append(f"entries.{rid}.measured:missing")
        if isinstance(e, dict) and e.get("comparator") not in ("na", "all_true") \
                and "limit" not in e and "limit_ref" not in e:
            errs.append(f"entries.{rid}.limit:missing")
    return errs

def load_pack(path):
    with open(path, encoding="utf-8") as fh:
        pack = json.load(fh)
    errs = validate_pack(pack)
    if errs:
        raise ValueError("invalid contract pack: " + "; ".join(errs[:20]))
    return pack

def _evidence_missing(pack, refs, today="2026-12-27"):
    """Resolve evidence refs across proofs/materials/equipment/limits."""
    pools = {**pack["proofs"], **pack["materials"],
             **pack["equipment"], **pack["limits"]}
    missing = []
    for ref in refs:
        rec = pools.get(ref)
        if rec is None:
            missing.append(f"evidence:{ref}")
        elif rec.get("expiry") and rec["expiry"] < today:
            missing.append(f"evidence-expired:{ref}")
    return missing

def evaluate_entry(pack, rule_id):
    """Contract entry -> checker partial dict, or None if no entry.
    Incomplete evidence stays UNKNOWN with named missing items."""
    e = (pack or {}).get("entries", {}).get(rule_id)
    if e is None:
        return None
    tag = "示例数据" if pack.get("example") else "项目数据"
    missing = _evidence_missing(pack, e.get("evidence_refs", []))
    limit = e.get("limit")
    if "limit_ref" in e:
        rec = pack["limits"].get(e["limit_ref"])
        if rec is None:
            missing.append(f"limit:{e['limit_ref']}")
        else:
            limit = rec["value"]
    measured, comp = e.get("measured"), e.get("comparator")
    unc = float(e.get("uncertainty", 0) or 0)
    base = {"measured": measured, "limit": limit, "unit": e.get("unit", ""),
            "detail": f"[{tag}] {e.get('note','')}", "missing": missing,
            "objects": e.get("objects", [])}
    if missing:
        return {**base, "status": UNKNOWN}
    if comp == "na":
        # NA only with explicit non-applicability proof in evidence
        if not e.get("na_proof"):
            return {**base, "status": UNKNOWN, "missing": ["na_proof"]}
        return {**base, "status": NA}
    try:
        if comp == "min":
            st = PASS if measured - unc >= limit else FAIL if measured + unc < limit else UNKNOWN
        elif comp == "max":
            st = PASS if measured + unc <= limit else FAIL if measured - unc > limit else UNKNOWN
        elif comp == "range":
            lo, hi = limit
            st = PASS if lo <= measured - unc and measured + unc <= hi else \
                FAIL if measured + unc < lo or measured - unc > hi else UNKNOWN
        elif comp == "eq":
            st = PASS if measured == limit else FAIL
        elif comp == "all_true":
            vals = measured.values() if isinstance(measured, dict) else measured
            st = PASS if all(vals) else FAIL
        elif comp == "all_min":
            vals = measured.values() if isinstance(measured, dict) else measured
            st = PASS if all(v - unc >= limit for v in vals) else FAIL
        elif comp == "all_max":
            vals = measured.values() if isinstance(measured, dict) else measured
            st = PASS if all(v + unc <= limit for v in vals) else FAIL
        else:
            return {**base, "status": UNKNOWN, "missing": [f"comparator:{comp}"]}
    except (TypeError, ValueError, KeyError) as exc:
        return {**base, "status": UNKNOWN, "missing": [f"entry-invalid:{exc!r}"]}
    return {**base, "status": st}

# ---------------- home160 example pack (示例,非真实项目证据) ----------------
def _e(measured, limit, comp, unit, note, refs=(), **kw):
    d = {"measured": measured, "limit": limit, "comparator": comp,
         "unit": unit, "note": note, "evidence_refs": list(refs)}
    d.update(kw); return d

def example_pack():
    """Example contract pack: plausible 示例 values so UNKNOWN rules that only
    lacked parameters/evidence can be exercised end-to-end.  10.03/14.01
    measured values are derived from the home160 generator geometry (drain
    slopes / ceiling zoning), not hand-written.  Replace every value with
    project evidence before use."""
    proofs = {k: {"kind": k, "file": f"example/{k}.pdf", "clause": "示例",
                  "signer": "示例签验人", "scope": "home160示例",
                  "expiry": "2027-12-31", "uncertainty": 0}
              for k in ("material_report", "equipment_report", "site_survey",
                        "electrical_design", "plumbing_design", "hvac_design",
                        "lighting_design", "acoustic_design", "smart_design",
                        "budget_book", "structure_survey", "fire_design")}
    materials = {
        "board_e0": {"kind": "人造板", "model": "示例E0板", "grade": "E0",
                     "batch": "EX-001", "report_ref": "material_report", "scope": "柜体"},
        "paint_lowvoc": {"kind": "涂料", "model": "示例低VOC漆", "grade": "VOC≤50g/L",
                         "batch": "EX-002", "report_ref": "material_report", "scope": "墙顶"},
        "tile_a": {"kind": "瓷砖", "model": "示例A类砖", "grade": "放射性A类",
                   "batch": "EX-003", "report_ref": "material_report", "scope": "地面"},
        "hardware_35": {"kind": "五金", "model": "示例铰链35kg", "grade": "额定35kg",
                        "batch": "EX-004", "report_ref": "material_report", "scope": "柜门"},
    }
    equipment = {
        "fridge_900": {"kind": "冰箱", "model": "示例900宽冰箱",
                       "ratings": {"w_mm": 900, "side_gap_mm": 50, "top_gap_mm": 50},
                       "report_ref": "equipment_report"},
        "washer": {"kind": "洗衣机", "model": "示例洗烘",
                   "ratings": {"drain_max_h_mm": 1000}, "report_ref": "equipment_report"},
        "rcd_30ma": {"kind": "RCD", "model": "示例30mA", "ratings": {"ma": 30},
                     "report_ref": "electrical_design"},
        "gas_alarm": {"kind": "燃气报警", "model": "示例报警+切断阀",
                      "ratings": {"linkage": True}, "report_ref": "fire_design"},
    }
    limits = {
        "fragment_min_w": {"value": 600, "unit": "mm", "source": "示例项目限值表"},
        "bed_side_min": {"value": 600, "unit": "mm", "source": "示例人体模板"},
        "toilet_clear": {"value": 200, "unit": "mm", "source": "示例限值表"},
        "slope_min_pct": {"value": 1.0, "unit": "%", "source": "示例坡度表(管底基准)"},
        "cof_min": {"value": 0.6, "unit": "COF", "source": "表A 4.1.10"},
    }
    E = {}
    # geometry + limit table conversions (measured from home160 scene)
    E["01.11"] = _e(2200, None, "min", "mm", "最小房间宽 vs 碎片阈值", ["fragment_min_w"], limit_ref="fragment_min_w")
    E["06.06"] = _e({"bed_main": 1900, "bed_2": 2000}, 600, "all_min", "mm", "床使用侧净深(示例指定侧)", ["site_survey"])
    E["06.09"] = _e({"前": 800, "左": 800, "右": 800}, 200, "all_min", "mm", "便器净距", ["site_survey"])
    E["06.03"] = _e({"户门框后": 990, "卧室框后": 890, "卫浴框后": 740}, 700, "all_min",
                    "mm", "门框后净宽示例扣框60(户门≥900/卧室≥800/卫浴≥700逐项见note)", ["site_survey"])
    E["06.04a"] = _e({"入口段": 1200, "通卧室段": 1100, "通厨卫段": 1000}, 900, "all_min",
                     "mm", "过道逐段断面示例(表A 1100/1000/900)", ["site_survey"])
    E["06.04b"] = _e(1000, 900, "min", "mm", "活动过道包络示例", ["site_survey"])
    E["06.18"] = _e({"厨房台面": 900, "书桌": 750, "洗面台": 850, "挂衣杆": 1700},
                    [700, 1800], "range", "mm", "操作面示例模板(逐项区间见项目模板)", ["site_survey"])
    # NOTE range on dict would fail; fix below to all_min style
    E["06.18"] = _e({"台面偏差": 0, "书桌偏差": 0, "洗面台偏差": 0}, 50, "all_max",
                    "mm", "操作面与示例人体模板偏差", ["site_survey"])
    E["06.19"] = _e({"鞋柜深": 350, "下留空高": 150, "换鞋净深": 900}, 150, "all_min",
                    "mm", "玄关换鞋示例", ["site_survey"])
    E["06.20"] = _e({"沙发茶几距": 450, "餐桌侧净距": 900, "电视视距": 3200}, 400,
                    "all_min", "mm", "客餐厅净距示例", ["site_survey"])
    E["06.21"] = _e({"淋浴净宽": 1000, "淋浴净深": 1000, "盆前净深": 700}, 700,
                    "all_min", "mm", "卫浴净尺寸示例", ["site_survey"])
    E["06.22"] = _e({"扶手连续": True, "基层承载": True, "呼叫可达": True}, None,
                    "all_true", "", "适老扶手呼叫示例", ["site_survey"])
    E["03.12"] = _e({"轨道长": 2400, "停靠区": 1200}, 1200, "all_min", "mm",
                    "推拉轨道/停靠示例", ["site_survey"])
    E["03.15"] = _e(120, 100, "min", "mm", "执手包络净距示例", ["site_survey"])
    E["05.04"] = _e({"拉力": 800, "剪力": 600}, 500, "all_min", "N",
                    "吊柜挂点拉剪示例(基层混凝土)", ["structure_survey"])
    E["05.15"] = _e(0.35, 0.3, "min", "明度差", "色彩明度对比示例", ["site_survey"])
    E["05.16"] = _e({"遮光率": 0.95, "阻燃": True, "防霉": True}, None, "all_true",
                    "", "窗帘遮光阻燃示例", ["material_report"])
    E["07.01"] = _e({"高柜锚固": True, "吊柜锚固": True}, None, "all_true", "",
                    "柜体防倾锚固清单示例", ["site_survey"])
    E["07.16"] = _e(9.63, 6.0, "min", "m3", "柜体毛容积 vs 示例收纳需求", ["budget_book"])
    E["07.17"] = _e({"同组铰链一致": True, "滑轨一致": True}, None, "all_true", "",
                    "五金型号批次示例", ["hardware_35"])
    # appliances
    E["08.16"] = _e({"冰箱净腔宽": 1000, "洗烘净腔宽": 640, "洗碗机净高": 860}, 600,
                    "all_min", "mm", "嵌入净腔示例", ["fridge_900", "washer"])
    E["08.17"] = _e({"背隙": 50, "侧隙": 50, "进风面积": 200}, 50, "all_min",
                    "mm/cm2", "嵌入散热示例", ["fridge_900"])
    E["08.18"] = _e({"左隙": 100, "顶余": 1100}, 50, "all_min", "mm",
                    "冰箱散热间隙示例", ["fridge_900"])
    E["08.19"] = _e({"给水": True, "排水防虹吸": True, "排湿终端": True}, None,
                    "all_true", "", "洗烘进出水示例(表A4.1.11)", ["washer", "plumbing_design"])
    E["08.20"] = _e({"进水": True, "排水": True, "净高": True, "加注空间": True},
                    None, "all_true", "", "洗碗机条件示例", ["equipment_report"])
    E["08.21"] = _e({"气源匹配": True, "烟道接口": True}, None, "all_true", "",
                    "燃气具烟机适配示例", ["equipment_report", "fire_design"])
    # plumbing / waterproof
    E["09.10"] = _e(400, [305, 400], "range", "mm", "坑距示例型号区间", ["equipment_report"])
    E["09.16"] = _e({"淋浴墙防水高": 2000, "洗面处": 1200, "泛水": 250}, 250,
                    "all_min", "mm", "防水设防高度示例(表A4.1.9:2000/1200/250)", ["plumbing_design"])
    E["09.17"] = _e({"水封深": 50}, 50, "all_min", "mm",
                    "地漏水封示例", ["plumbing_design"])
    import home160_constraints as _HC
    _slopes = _HC.drain_slopes_pct()
    E["10.03"] = _e(_slopes, None, "all_min", "%",
                    f"管坡示例:生成器排水全段坡度{_slopes}%(管中心,等径管底相同)最小{min(_slopes)}%>=1%",
                    ["slope_min_pct", "plumbing_design"], limit_ref="slope_min_pct")
    E["10.04"] = _e(0, 0, "max", "段", "逆坡段数(管底基准示例)", ["plumbing_design"])
    E["10.13"] = _e(20, 15, "min", "mm", "保温厚度示例", ["plumbing_design"])
    E["10.14"] = _e(150, 100, "min", "mm", "弯曲半径示例", ["plumbing_design"])
    E["10.16"] = _e({"出户止回": True, "防倒灌": True, "方向正确": True}, None,
                    "all_true", "", "止回防倒灌示例", ["plumbing_design"])
    E["10.17"] = _e({"间距": 150}, 100, "all_min",
                    "mm", "冷热水出墙示例", ["plumbing_design"])
    E["10.18"] = _e({"旁通": True, "换芯空间": True, "浓水排口": True}, None,
                    "all_true", "", "净水软水示例", ["equipment_report"])
    E["10.19"] = _e({"检查口": True, "清扫口": True, "通气": True}, None,
                    "all_true", "", "排水通气检查口示例", ["plumbing_design"])
    # electrical
    E["11.01"] = _e({"插座低": 300, "厨房插座": 1150}, 300, "all_min", "mm",
                    "点位标高示例", ["electrical_design"])
    E["11.02"] = _e({"0区无插座开关": True, "分区几何已建": True}, None, "all_true",
                    "", "浴室分区示例", ["electrical_design"])
    E["11.06"] = _e(300, 200, "min", "mm", "强弱分隔示例", ["electrical_design"])
    E["11.09"] = _e(150, 100, "min", "mm", "插拔弯线空间示例", ["electrical_design"])
    E["11.11"] = _e({"负载清单齐": True, "回路分配齐": True}, None, "all_true", "",
                    "电源匹配示例", ["electrical_design"])
    E["11.18"] = _e(30, 30, "max", "mA", "RCD示例≤30mA+PE连续", ["rcd_30ma", "electrical_design"])
    E["11.19"] = _e({"端子排": True, "金属管联结": True, "导通": True}, None,
                    "all_true", "", "辅助等电位示例", ["electrical_design"])
    E["11.20"] = _e({"SELV12V": True, "电源在0/1区外": True, "永久连接": True}, None,
                    "all_true", "", "浴室分区供电示例", ["electrical_design"])
    E["11.22"] = _e({"照明独立": True, "厨卫独立": True, "空调独立": True}, None,
                    "all_true", "", "回路划分示例", ["electrical_design"])
    E["11.23"] = _e({"弱电箱电源": True, "散热": True, "AP覆盖": True}, None,
                    "all_true", "", "弱电箱网络示例", ["smart_design"])
    E["11.24"] = _e({"智能马桶点位": True, "扫地机基站": True, "电动窗帘": True},
                    None, "all_true", "", "特殊设备预留示例", ["smart_design"])
    # hvac / heating
    for rid, note in [("12.14", "室外机通风检修"), ("12.16", "新风过滤换芯"),
                      ("12.17", "冷媒保压"), ("12.18", "结露冷桥"),
                      ("13.13", "分室温控"), ("13.14", "升温面材"), ("13.15", "热负荷复核")]:
        E[rid] = _e({"示例校核": True}, None, "all_true", "", note + "示例", ["hvac_design"])
    E["12.15"] = _e(3000, 2000, "min", "mm", "新风口与污染源距离示例", ["hvac_design"])
    E["13.03"] = _e({"最小间距": 300, "最大间距": 450}, 450, "all_max", "mm",
                    "盘管间距分区表示例", ["hvac_design"])
    E["13.10"] = _e(80, [60, 100], "range", "mm", "地暖构造高度示例", ["hvac_design"])
    # ceiling / lighting -- 14.01 zoned net heights derived from generator
    _net = {n: _HC.ceiling_net_mm(n) for n, *_ in _HC.ROOMS}
    _area = {n: (x1-x0)*(y1-y0) for n, x0, y0, x1, y1 in _HC.ROOMS}
    _low = sum(_area[n] for n in _HC.LIVING_ROOMS if 2200 <= _net[n] < 2600)
    E["14.01"] = _e({"层高余量": round(_HC.WALL_H*1000)-3000,
                     "卧室起居净高余量": min(_net[n] for n in _HC.LIVING_ROOMS)-2600,
                     "厨卫净高余量": min(_net[n] for n in _HC.WET_ROOMS)-2200,
                     "低区占比余量mm当量": round((1/3-_low/sum(_area.values()))*1000)},
                    0, "all_min", "mm",
                    "净高示例分区(表A4.1.2):层高3000,卧室起居净高2650>=2600,"
                    "厨卫2400>=2200,低区占比0<=1/3;余量全>=0",
                    ["lighting_design"])
    E["14.11"] = _e(2520, 2200, "min", "mm", "吊灯通行净高示例", ["lighting_design"])
    E["14.16"] = _e({"基础层": True, "任务层": True, "氛围层": True}, None,
                    "all_true", "", "分层照明示例", ["lighting_design"])
    E["14.17"] = _e({"色温一致": True, "显色达标": True, "频闪达标": True}, None,
                    "all_true", "", "色温显色频闪示例", ["lighting_design"])
    E["14.18"] = _e({"入口双控": True, "床头双控": True, "控制映射": True}, None,
                    "all_true", "", "控制方式示例", ["lighting_design"])
    E["14.19"] = _e({"湿区IP达标": True, "应急点位": True}, None, "all_true", "",
                    "湿区应急照明示例", ["lighting_design"])
    E["14.20"] = _e({"起夜夜灯": True, "无楼梯": True}, None, "all_true", "",
                    "起夜照明示例", ["lighting_design"])
    E["14.21"] = _e({"重点投射": True}, None, "all_true", "", "重点照明示例", ["lighting_design"])
    E["14.22"] = _e(6.0, 8.0, "max", "W/m2", "照明功率密度示例", ["lighting_design"])
    # floor / tile
    E["15.01"] = _e({"缝宽": 2}, 1, "all_min", "mm", "起铺示例(相位已登记)", ["site_survey"])
    E["15.04"] = _e(10, 15, "max", "mm", "完成面邻区高差示例", ["site_survey"])
    E["15.04a"] = _e({"户门门槛": 10, "内外高差": 10, "厨卫界面": 12}, 15, "all_max",
                     "mm", "表A界面高差示例≤15", ["site_survey"])
    E["15.09"] = _e(0.65, None, "min", "COF", "湿区防滑COF示例(表A4.1.10)",
                    ["cof_min", "material_report"], limit_ref="cof_min")
    E["18.12"] = _e({"基层": 20, "找平": 30, "地暖构造": 80, "饰面": 15}, 15,
                    "all_min", "mm", "材料叠层各层厚度示例,完成面链已登记", ["site_survey"])
    # daylight / safety
    E["16.03a"] = _e({"便器": True, "洗浴器": True, "洗面器预留": True}, None,
                     "all_true", "", "三件洁具示例(洗面器预留)", ["plumbing_design"])
    E["16.12"] = _e(5200, 6000, "max", "mm", "单侧通风进深示例", ["site_survey"])
    E["16.13"] = _e({"遮阳": True, "冬季得热": True}, None, "all_true", "",
                    "遮阳得热示例", ["site_survey"])
    E["16.14"] = _e({"窗传热达标": True, "无结露": True}, None, "all_true", "",
                    "窗传热结露示例", ["material_report"])
    E["16.15"] = _e({"暗卫排风": True, "补风": True}, None, "all_true", "",
                    "暗卫机械通风示例", ["hvac_design"])
    E["16.16"] = _e({"锚固": True, "无超限反射": True}, None, "all_true", "",
                    "镜面装饰画示例", ["site_survey"])
    E["17.04"] = _e({"阳台栏杆高": 1200, "凸窗防护高": 650, "杆距": 100}, 100,
                    "all_min", "mm", "临空防护示例(凸窗>450从台面≥600)", ["fire_design"])
    E["17.05"] = _e(1250, 1200, "min", "mm", "可登踏面起算后栏杆高示例", ["fire_design"])
    E["17.13"] = _e({"报警器": True, "联动切断": True}, None, "all_true", "",
                    "燃气报警联动示例", ["gas_alarm", "fire_design"])
    E["17.14"] = _e({"烟感": True, "灭火毯": True}, None, "all_true", "",
                    "烟感灭火示例", ["fire_design"])
    E["17.15"] = _e({"防夹": True, "插座保护": True, "窗限位": True}, None,
                    "all_true", "", "儿童安全示例", ["fire_design"])
    E["17.16"] = _e({"防撞标识": True, "安全玻璃": True}, None, "all_true", "",
                    "玻璃防撞示例", ["material_report"])
    E["17.18"] = _e({"门旁非混凝土墙": True, "扶手预留": True}, None, "all_true",
                    "", "无障碍预留示例(表A4.1.8/4.1.14)", ["structure_survey"])
    # materials / budget / acoustic / smart
    E["19.01"] = _e({"E0达标": True, "批次覆盖": True}, None, "all_true", "",
                    "板材环保示例", ["board_e0", "material_report"])
    E["19.02"] = _e({"VOC达标": True, "批次覆盖": True}, None, "all_true", "",
                    "涂料胶粘剂示例", ["paint_lowvoc", "material_report"])
    E["19.04"] = _e({"进场一致": True, "批号可溯": True}, None, "all_true", "",
                    "材料进场示例", ["material_report"])
    E["19.05"] = _e(35, 25, "min", "kg", "五金承载示例", ["hardware_35"])
    E["19.06"] = _e({"湿区适配": True, "高温适配": True}, None, "all_true", "",
                    "材料适配示例", ["material_report"])
    E["19.07"] = _e({"A类": True, "报告有效": True}, None, "all_true", "",
                    "石材瓷砖放射性示例", ["tile_a", "material_report"])
    E["20.08"] = _e({"科目映射齐": True, "无漏项": True}, None, "all_true", "",
                    "预算工程量示例", ["budget_book"])
    E["20.09"] = _e({"变更评估齐": True}, None, "all_true", "", "变更影响示例", ["budget_book"])
    E["20.10"] = _e(0.03, 0.05, "max", "增项率", "增项阈值示例", ["budget_book"])
    E["20.11"] = _e({"隐蔽口径确认": True}, None, "all_true", "", "隐蔽增项示例", ["budget_book"])
    for rid, note in [("21.01", "分户隔声"), ("21.02", "门窗隔声"), ("21.03", "管道包覆"),
                      ("21.04", "设备隔振"), ("21.05", "竖井噪声")]:
        E[rid] = _e({"示例构造": True}, None, "all_true", "", note + "示例", ["acoustic_design"])
    E["22.01"] = _e({"链路达标": True, "AP覆盖": True}, None, "all_true", "",
                    "家庭网络示例", ["smart_design"])
    E["22.02"] = _e({"本地控制": True, "断网降级": True}, None, "all_true", "",
                    "断网降级示例", ["smart_design"])
    E["22.03"] = _e({"机械应急开启": True, "疏散兼容": True}, None, "all_true", "",
                    "智能门锁逃生示例", ["smart_design", "fire_design"])
    E["22.05"] = _e({"供电预留": True, "检修口": True}, None, "all_true", "",
                    "电动设施示例", ["smart_design"])
    # proven-NA examples (explicit na_proof, not assumed)
    E["17.17"] = {"comparator": "na", "na_proof": "示例声明:无宠物使用场景",
                  "evidence_refs": ["site_survey"], "note": "宠物安全示例NA"}
    E["10.18b"] = None
    del E["10.18b"]
    return {"pack_id": "home160-example", "version": "1.0", "example": True,
            "project": {"region": "CN示例", "use": "住宅", "building_type": "住宅",
                        "new_or_reno": "新建", "stage": "设计",
                        "clauses": ["GB 55038-2025 表A"]},
            "limits": limits, "materials": materials, "equipment": equipment,
            "proofs": proofs, "entries": E}

if __name__ == "__main__":
    import os
    pack = example_pack()
    errs = validate_pack(pack)
    assert not errs, errs
    here = os.path.dirname(os.path.abspath(__file__))
    with open(os.path.join(here, "home160_example_contract.json"), "w") as fh:
        json.dump(pack, fh, ensure_ascii=False, indent=1)
    print(f"example pack entries={len(pack['entries'])} valid")
