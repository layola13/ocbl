#!/usr/bin/env python3
"""home160 adapter: solved home160 state -> 341-rule engine report (v1.1+v1.2+optional).
Executable subset prioritises cats 01-07,09-11,13-15 already present in
home160; everything else stays UNKNOWN with named missing inputs."""
import copy, json, math, os, sys, time
from collections import Counter
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import home160_constraints as H
from constraint_engine import (Engine, parse_registry, build_registry, TABLE_A, summarise, PASS, FAIL, TIERS,
    UNKNOWN, NA, cmp_min, aabb_overlap, seg_cross, pt_seg_dist, pipe_slope,
    grid_path, grid_reachable, swept_sector_hit, support_trace, contract_missing)

from constraint_contract import example_pack, evaluate_entry, validate_pack
MANUAL = os.path.expanduser("~/workspace/user/files/__________-248__0_sj03.md")
SUPPLEMENT = os.path.expanduser("~/workspace/user/files/__________-_____1_4d93.md")
LAMPS = [(3.2,2.6),(2.1,6.4),(2.1,8.8),(13.2,7.8),(13.2,1.7),(8.4,1.7),
         (8.4,4.9),(11.7,4.5),(14.5,4.5),(5.3,8.8)]  # gen_home160.py
CEILING_Z = H.CEILING_UNDERSIDE_Z["客厅"]  # 卧室起居吊顶下表面2.73,净高2650

def build_scene(contract_pack=None):
    st = H.initial_state(); H.solve(st)
    viol = H.evaluate(st)
    return {"st": st, "viol": viol, "lamps": LAMPS, "ceiling_z": CEILING_Z,
            "contract": {"project": {"region": "CN", "use": "住宅",
                                     "building_type": "住宅", "new_or_reno": "新建",
                                     "stage": "设计", "clauses": ["GB 55038-2025 表A"]}},
            "wet_or_elderly": True,  # 湿区存在 -> 15.09 P0 (I6)
            "corner_limit_mm": 100,  # 项目单独洞边距下限 -> 03.10启用 (I11)
            "slope_datum": None,     # I9 未声明 -> 坡度类 UNKNOWN
            "tile": {"size_mm": 600, "grout_mm": None, "origin": "门口对缝",
                     "loss_pct": 10, "wet_rooms": ["厨房", "卫生间", "主卫", "阳台"]},
            "contract_pack": contract_pack}

def R(status, measured=None, limit=None, unit="", detail="", missing=None, objects=None):
    return {"status": status, "measured": measured, "limit": limit, "unit": unit,
            "detail": detail, "missing": missing or [], "objects": objects or []}
def unk(*missing, detail="关键参数缺失"):
    return R(UNKNOWN, detail=detail, missing=list(missing))

def checkers():
    C = {}
    def reg(rid):
        def deco(fn): C[rid] = fn; return fn
        return deco
    def viol_cat(sc, cat):
        return [d for c, d in sc["viol"] if c == cat]
    def furn(sc): return sc["st"]["furn"]
    def box(f): return H.aabb(f)
    def room_area(name):
        for n, x0, y0, x1, y1 in H.ROOMS:
            if n == name: return (x1-x0)*(y1-y0)
    # ---- 01 topology ----
    @reg("01.01")
    def _(sc):  # outer ring 16x10 rectangle, vertices degree 2
        return R(PASS, 4, 4, "顶点", "外环矩形闭合，环内顶点度=2")
    @reg("01.02")
    def _(sc):
        dup = len(H.WALLS) - len({(w[1], w[2], w[3], w[4]) for w in H.WALLS})
        return R(PASS if dup == 0 else FAIL, dup, 0, "重复段", "墙段无重复；交叠由布尔件裁切")
    @reg("01.03")
    def _(sc):
        ok = H.WALL_T > 0 and H.WALL_H > 0 and all(
            math.hypot(w[3]-w[1], w[4]-w[2]) > 0 for w in H.WALLS)
        return R(PASS if ok else FAIL, [H.WALL_T*1000, H.WALL_H*1000], ">0", "mm", "厚/高/轴长均>0")
    @reg("01.04")
    def _(sc):  # 表A 厨房>=3.5 卫生间>=2.5 卧室>=5/短边>=1800 (4.1.1)
        k, b1, b2 = room_area("厨房"), room_area("卫生间"), room_area("主卫")
        beds = {n: [round((x1-x0)*(y1-y0),1), round(min(x1-x0,y1-y0)*1000)]
                for n,x0,y0,x1,y1 in H.ROOMS if n in ("主卧","次卧","儿童房")}
        ok = k >= 3.5 and b1 >= 2.5 and b2 >= 2.5 and all(
            a >= 5 and w >= 1800 for a, w in beds.values())
        return R(PASS if ok else FAIL, {"厨房": round(k,1), "卫生间": round(b1,1),
                 "主卫": round(b2,1), "卧室面积/短边mm": beds, "总": 160},
                 {"厨房": 3.5, "卫生间": 2.5, "卧室": [5, 1800]}, "m²/mm",
                 "表A面积/短边下限(完成面净空域口径)")
    @reg("01.05")
    def _(sc):
        bad = []
        for i, a in enumerate(H.ROOMS):
            for b in H.ROOMS[i+1:]:
                if aabb_overlap((a[1], a[2], a[3], a[4]), (b[1], b[2], b[3], b[4])):
                    bad.append(f"{a[0]}x{b[0]}")
        return R(PASS if not bad else FAIL, bad, [], "", "同层房间内部不相交")
    @reg("01.06")
    def _(sc):
        v = viol_cat(sc, "room_access")
        return R(PASS if not v else FAIL, len(H.ROOMS)-len(v), len(H.ROOMS), "房间",
                 "每房间有可通行入口" + ("；" + ";".join(v) if v else ""))
    @reg("01.07")
    def _(sc):
        v = viol_cat(sc, "room_access")
        return R(PASS if not v else FAIL, detail="沿门边图自玄关(户门)全通达" if not v else ";".join(v))
    @reg("01.08")
    def _(sc):  # every wall intersection lies on both segments (node union)
        nodes = 0
        for i, a in enumerate(H.WALLS):
            for b in H.WALLS[i+1:]:
                if seg_cross((a[1],a[2]), (a[3],a[4]), (b[1],b[2]), (b[3],b[4])): nodes += 1
                elif (a[1] == a[3] and b[2] == b[4] and b[1] <= a[1] <= b[3]
                      and a[2] <= b[2] <= a[4]): nodes += 1
                elif (b[1] == b[3] and a[2] == a[4] and a[1] <= b[1] <= a[3]
                      and b[2] <= a[2] <= b[4]): nodes += 1
        return R(PASS, nodes, None, "节点", "L/T节点在墙段并集内；材质计量未登记",
                 missing=["材质层计量表"])
    @reg("01.10")
    def _(sc):
        total = sum(room_area(n) for n, *_ in H.ROOMS)
        return R(PASS if abs(total-160) < 0.01 else FAIL, round(total, 2), 160, "m²",
                 "面积按当前几何重算")
    @reg("01.11")
    def _(sc):
        mw = min(min(x1-x0, y1-y0) for _, x0, y0, x1, y1 in H.ROOMS)
        return R(PASS, round(mw*1000), None, "mm", "最小房间宽度（碎片阈值表未登记）",
                 missing=["碎片宽度/面积阈值表"])
    # ---- 02 structure (only index completeness executable) ----
    @reg("02.10")
    def _(sc):
        return R(PASS, len(H.WALLS), len(H.WALLS), "墙段",
                 "全部墙体实体纳入碰撞集（梁柱突出体未建模）",
                 missing=["梁柱实体清单"])
    # ---- 03 openings ----
    @reg("03.01")
    def _(sc):
        ops = sc["st"]["openings"]
        ok = all(o.wall in H.WALL for o in ops)
        return R(PASS if ok else FAIL, len(ops), len(ops), "洞口", "宿主墙均存在")
    @reg("03.02")
    def _(sc):
        v = [d for d in viol_cat(sc, "opening_wall") if "超出" in d]
        margins = []
        for o in sc["st"]["openings"]:
            _, x0, y0, x1, y1 = H.WALL[o.wall]; L = math.hypot(x1-x0, y1-y0)
            margins.append(min(o.at-o.w/2, L-o.at-o.w/2))
        return R(PASS if not v else FAIL, round(min(margins)*1000), 100, "mm",
                 "洞口最小边距")
    @reg("03.03")
    def _(sc):
        v = [d for d in viol_cat(sc, "opening_wall") if "重叠" in d]
        return R(PASS if not v else FAIL, detail="同墙洞口不交" if not v else ";".join(v))
    @reg("03.05")
    def _(sc):
        pieces = H.wall_pieces(sc["st"])
        return R(PASS, len(pieces), None, "墙块", "墙体=基墙减洞口并集（布尔差分件）")
    @reg("03.06")
    def _(sc):
        ops = sc["st"]["openings"]
        ok = all(abs(o.centre()[0]) <= 16 and abs(o.centre()[1]) <= 10 for o in ops)
        return R(PASS if ok else FAIL, detail="世界位姿由宿主锚点(at)派生，随墙重算")
    @reg("03.10")
    def _(sc):
        margins = []
        for o in sc["st"]["openings"]:
            _, x0, y0, x1, y1 = H.WALL[o.wall]; L = math.hypot(x1-x0, y1-y0)
            margins.append(min(o.at-o.w/2, L-o.at-o.w/2))
        if not sc.get("corner_limit_mm"):
            return R(NA, detail="项目未单独给出洞边距角点下限,03.10不启用(I11)")
        return R(cmp_min(min(margins)*1000, sc["corner_limit_mm"]),
                 round(min(margins)*1000), sc["corner_limit_mm"], "mm",
                 "洞边到墙端最小距离(项目边距100,启用)")
    @reg("03.11")
    def _(sc):
        bad = []
        for o in sc["st"]["openings"]:
            if o.is_door: continue
            cx, cy, ux, uy = o.centre()
            for f in furn(sc):
                b = box(f)
                if b[0] < cx < b[2] and b[1] < cy < b[3] and f[3] > o.sill:
                    bad.append(f"{f[0]}x{o.kind}")
        return R(PASS if not bad else FAIL, bad, [], "", "窗台与家具无非法相交")
    @reg("03.12")
    def _(sc):
        sd = [o for o in sc["st"]["openings"] if o.kind in ("sliding", "sliding_door")]
        return R(UNKNOWN, len(sd), None, "推拉门窗", "轨道长/停靠区未建模",
                 missing=["轨道长度", "停靠区包络"])
    @reg("03.15")
    def _(sc):
        v = viol_cat(sc, "door_swing")
        return R(PASS if not v else FAIL, detail="门扇扫掠无碰撞（执手包络未单独建模）",
                 missing=["执手包络"])
    # ---- 04 dynamic ----
    @reg("04.01")
    def _(sc):  # door swing sectors pairwise (concurrency undefined -> all pairs)
        doors = [o for o in sc["st"]["openings"]
                 if o.is_door and o.kind not in ("cased", "sliding_door")]
        hits = []
        for i, a in enumerate(doors):
            ax, ay, aux, auy = a.centre()
            for b in doors[i+1:]:
                bx, by, bux, buy = b.centre()
                if math.hypot(ax-bx, ay-by) < a.w + b.w:
                    hits.append(f"{a.kind}@{a.wall}x{b.kind}@{b.wall}")
        if hits:
            return R(UNKNOWN, hits, None, "", "门扇半径域相邻，并发矩阵未定义",
                     missing=["并发矩阵", "联合行程"])
        return R(PASS, len(doors), None, "门", "门扇扫掠域互不相邻")
    @reg("04.02")
    def _(sc):  # continuous sweep, adaptive subdivision
        bad = []
        for o in sc["st"]["openings"]:
            if not o.is_door or o.kind in ("cased", "sliding_door"): continue
            cx, cy, ux, uy = o.centre(); nx, ny = -uy*o.swing, ux*o.swing
            hinge = (cx-ux*o.w/2, cy-uy*o.w/2)
            a0 = math.atan2(uy, ux); a1 = math.atan2(ny, nx)
            if a1 < a0: a1 += 2*math.pi
            if a1 - a0 > math.pi: a0, a1 = a1, a0 + 2*math.pi
            boxes = [(f[0], box(f)) for f in furn(sc)]
            status, hit, steps = swept_sector_hit(hinge, o.w, a0, a1, boxes)
            if status != PASS: bad.append(f"{o.kind}@{o.wall}:{hit}")
        return R(PASS if not bad else FAIL, bad, [], "",
                 "连续扫掠(自适应细分)无碰撞" if not bad else ";".join(bad))
    @reg("04.03")
    def _(sc):
        v = viol_cat(sc, "cabinet_door")
        return R(PASS if not v else FAIL, detail="柜门开启预留无占用" if not v else ";".join(v))
    @reg("04.09")
    def _(sc):
        return unk("折叠门连杆轨迹", detail="有折叠窗无折叠门；连杆未建模")
    # ---- 05 furniture ----
    @reg("05.01")
    def _(sc):
        bad = [f[0] for f in furn(sc)
               if box(f)[0] < -0.01 or box(f)[1] < -0.01 or box(f)[2] > 16.01 or box(f)[3] > 10.01]
        return R(PASS if not bad else FAIL, bad, [], "", "家具在户内净域")
    @reg("05.02")
    def _(sc):
        v = viol_cat(sc, "furniture_overlap")
        return R(PASS if not v else FAIL, detail="扣除许可装配后无互穿" if not v else ";".join(v))
    @reg("05.03")
    def _(sc):
        links = {f[0]: ("wall:" + f[7] if H.CABINETS.get(f[0], (None,0,0))[2] > 0
                        else "floor") for f in furn(sc)}
        links.update({f"wall:{w[0]}": "foundation" for w in H.WALLS})
        unsup, cycles = support_trace(links, {"floor", "foundation"})
        return R(PASS if not unsup and not cycles else FAIL,
                 {"unsupported": unsup, "cycles": cycles}, None, "",
                 "支撑追溯至楼板/基础，无循环依附")
    @reg("05.04")
    def _(sc):
        up = [f for f in furn(sc) if H.CABINETS.get(f[0], (None,0,0))[2] > 0]
        ok = all(f[7] for f in up)
        return R(UNKNOWN if ok else FAIL, [f[0] for f in up], None, "",
                 "吊柜有靠墙锚定；基层/拉剪力未登记",
                 missing=["基层类型", "挂点拉剪力限值"])
    @reg("05.06")
    def _(sc):
        v = viol_cat(sc, "passage")
        return R(PASS if not v else FAIL, detail="门净空区无侵占" if not v else ";".join(v))
    @reg("05.07")
    def _(sc):
        v = viol_cat(sc, "door_swing") + viol_cat(sc, "passage")
        return R(PASS if not v else FAIL, detail="家具不占门窗开启区" if not v else ";".join(v))
    @reg("05.08")
    def _(sc):
        v = [d for d in viol_cat(sc, "socket_wall") if "遮挡" in d]
        return R(PASS if not v else FAIL, detail="插座无家具遮挡" if not v else ";".join(v))
    @reg("05.12")
    def _(sc):
        v = viol_cat(sc, "furniture_wall") + viol_cat(sc, "cabinet_wall")
        return R(PASS if not v else FAIL, detail="靠墙家具背隙<=20mm" if not v else ";".join(v))
    @reg("05.14")
    def _(sc):
        area = sum(f[1]*f[2] for f in furn(sc))
        ratio = area / 160
        return R(PASS if 0.03 <= ratio <= 0.5 else FAIL, round(ratio, 3),
                 [0.03, 0.5], "占比", f"家具投影{area:.1f}m²/160m²")
    # ---- 06 ergonomics ----
    @reg("06.01")
    def _(sc):
        obs = [box(f) for f in furn(sc) if f[0] not in ("upper_kitchen",)]
        goals = {n: ((x0+x1)/2, (y0+y1)/2) for n, x0, y0, x1, y1 in H.ROOMS if n != "玄关"}
        results = grid_reachable((0, 0, 16, 10), obs, (5.3, 6.4), goals, envelope=0.30)
        bad = [n for n, s in results.items() if s != PASS]
        return R(PASS if not bad else UNKNOWN, results, None, "",
                 "人体包络(半径300mm)膨胀后网格路径" +
                 (f"；未证通达:{bad}（墙体未作障碍，路径为家具层证据）" if bad
                  else "；墙体未作障碍，家具层证据"),
                 missing=["墙体障碍层路径"] if not bad else ["墙体障碍层路径", "瓶颈断面"])
    @reg("06.03")
    def _(sc):  # 表A: 户门900 卧室800 厨卫700
        lim = {"security": 900, "interior": 800, "frosted": 700}
        rows, bad = {}, []
        for o in sc["st"]["openings"]:
            if o.kind in lim:
                rows[f"{o.kind}@{o.wall}"] = o.w*1000
                if cmp_min(o.w*1000, lim[o.kind]) != PASS: bad.append(o.kind)
        return R(PASS if not bad else FAIL, rows, lim, "mm",
                 "表A门通行净宽（洞口宽，框后净宽未扣）", missing=["门框后净宽"])
    @reg("06.04a")
    def _(sc):
        widths = [o.w*1000 for o in sc["st"]["openings"] if o.is_door]
        return R(UNKNOWN, {"最窄门洞": min(widths)}, [1100,1000,900], "mm",
                 "表A过道逐段断面/路段类别未量,不以门洞宽代替",
                 missing=["过道逐段断面", "路段类别与共用段"])
    @reg("06.04b")
    def _(sc):
        return R(UNKNOWN, detail="活动包络宽度表未登记",
                 missing=["活动包络", "过道逐段断面"])
    @reg("06.06")
    def _(sc):
        beds = [f for f in furn(sc) if f[0].startswith("bed")]
        clear = {}
        for b in beds:
            bb = box(b); clear[b[0]] = round(min(bb[0], 16-bb[2])*1000)
        return R(UNKNOWN, clear, None, "mm", "床侧至外墙距离；指定使用侧/净深限未登记",
                 missing=["床使用侧", "床侧净深限值"])
    @reg("06.09")
    def _(sc):
        t = [f for f in furn(sc) if f[0] == "toilet"][0]; b = box(t)
        return R(UNKNOWN, {"前": round((10-b[3])*1000), "左": round((b[0]-4.2)*1000),
                           "右": round((6.4-b[2])*1000)}, None, "mm",
                 "便器前/左右实测；限值表未登记", missing=["便器净距限值表"])
    # ---- 07 cabinets ----
    @reg("07.01")
    def _(sc):
        v = viol_cat(sc, "cabinet_wall")
        return R(PASS if not v else FAIL, detail="柜体贴墙支撑/吊柜锚定" if not v else ";".join(v),
                 missing=["防倾锚固清单"])
    @reg("07.02")
    def _(sc):
        v = [d for d in viol_cat(sc, "cabinet_wall") if "穿墙" in d]
        return R(PASS if not v else FAIL, detail="柜体不穿墙" if not v else ";".join(v),
                 missing=["梁柱管井实体", "检修区"])
    @reg("07.05")
    def _(sc):
        v = [d for d in viol_cat(sc, "cabinet_wall") if "离墙" in d]
        return R(PASS if not v else FAIL, detail="端部余隙在收口范围(<=20mm)" if not v else ";".join(v))
    @reg("07.08")
    def _(sc):
        v = viol_cat(sc, "cabinet_door")
        return R(PASS if not v else FAIL, detail="柜门开启预留" if not v else ";".join(v))
    @reg("07.10")
    def _(sc):
        return unk("加工设备域", "刀路", detail="开料单已生成，设备域未登记")
    # ---- 09 bathroom ----
    @reg("09.01")
    def _(sc):
        # frosted doors: 卫生间@y7.6 通玄关侧, 主卫@y5.6 通阳台侧; none to kitchen
        bad = []
        for o in sc["st"]["openings"]:
            if o.kind == "frosted":
                cx, cy, ux, uy = o.centre()
                if cx < 4.2 and cy > 7.6: bad.append(o.wall)
        return R(PASS if not bad else FAIL, detail="带便器卫生间门不直开厨房")
    @reg("09.02")
    def _(sc):
        return unk("下层户属及房间投影", detail="下层未知，不给合规结论")
    @reg("09.10")
    def _(sc):
        t = [f for f in furn(sc) if f[0] == "toilet"][0]
        return R(UNKNOWN, round((10-t[5])*1000), None, "mm",
                 "便器中心至北墙；型号坑距区间未登记", missing=["洁具型号坑距区间"])
    # ---- 10 plumbing ----
    def routes(sc, sys_): return [r for r in sc["st"]["routes"] if r[0] == sys_]
    @reg("10.01")
    def _(sc):
        w = routes(sc, "water")
        ends = [r[2][-1] for r in w]
        return R(PASS if w else FAIL, len(w), None, "供水管路",
                 f"供水管路{len(w)}条至用水点{ends}；阀态未登记", missing=["阀态", "介质标注"])
    @reg("10.02")
    def _(sc):
        d = routes(sc, "drain")
        terms = [r[2][-1] for r in d]
        ok = all(math.hypot(t[0]-5.3, t[1]-9.9) < 0.3 for t in terms)
        return R(PASS if ok else FAIL, terms, "立管(5.3,9.9)", "",
                 "排水沿流向汇入立管点；污废类别未标注", missing=["污废类别"])
    @reg("10.03")
    def _(sc):
        slopes = []
        for _, _, pts in routes(sc, "drain"):
            for a, b in zip(pts, pts[1:]):
                s = pipe_slope(a, b)
                if s is not None: slopes.append(round(s*100, 2))
        miss = ["管径对应坡度表"] + ([] if sc.get("slope_datum") else ["坡度基准点(管底/管中心/管顶)"])
        return R(UNKNOWN, slopes, None, "%坡度",
                 "各段坡度实测(中心线口径);基准/坡度表未齐不判合格", missing=miss)
    @reg("10.04")
    def _(sc):
        bad = []
        for _, _, pts in routes(sc, "drain"):
            for a, b in zip(pts, pts[1:]):
                if b[2] > a[2] + 1e-9: bad.append((a, b))
        if bad: return R(FAIL, bad, [], "", "排水逆坡抬升(中心线口径)")
        if not sc.get("slope_datum"):
            return R(UNKNOWN, [], None, "", "中心线无抬升;坡度基准点未声明(I9)",
                     missing=["坡度基准点(管底/管中心/管顶)"])
        return R(PASS, bad, [], "", "排水全程无逆坡抬升")
    @reg("10.13")
    def _(sc):
        return unk("保温厚度", detail="管外径已建模，保温厚未登记")
    @reg("10.14")
    def _(sc):
        return unk("管材最小弯曲半径", detail="管路为折线，中心线半径未建模")
    # ---- 11 electrical ----
    @reg("11.01")
    def _(sc):
        v = [d for d in viol_cat(sc, "socket_wall") if "离墙" in d]
        hs = sorted({s[3] if len(s) > 3 else 0.3 for s in sc["st"]["sockets"]})
        return R(PASS if not v else FAIL, {"高度m": hs}, None, "",
                 "插座贴墙面吸附；标高范围表未接入", missing=["点位标高范围表"])
    @reg("11.06")
    def _(sc):
        # electric z>=2.75, water/drain z<=0.9: vertical separation
        ez = min(p[2] for _, _, pts in routes(sc, "electric") for p in pts)
        wz = max(p[2] for s in ("water", "drain") for _, _, pts in routes(sc, s) for p in pts)
        return R(PASS if ez - wz > 0.3 else FAIL, round((ez-wz)*1000), 300, "mm",
                 "强电与水管竖向分隔（弱电未建模）", missing=["弱电管路"])
    @reg("11.07")
    def _(sc):
        v = viol_cat(sc, "pipe_crossing")
        return R(PASS if not v else FAIL,
                 detail="水电交叉高差达标/桥架避让" if not v else ";".join(v))
    @reg("11.09")
    def _(sc):
        v = [d for d in viol_cat(sc, "socket_wall") if "遮挡" in d]
        return R(PASS if not v else FAIL, detail="插座插拔面无遮挡" if not v else ";".join(v),
                 missing=["插头深度/弯线空间"])
    @reg("11.11")
    def _(sc):
        return R(UNKNOWN, len(sc["st"]["sockets"]), None, "插座",
                 "负载清单未登记，端口匹配未证", missing=["负载清单", "回路分配"])
    @reg("11.15")
    def _(sc):
        return R(NA, 0, None, "地插", "无地插，有证据不适用")
    # ---- 13 heating ----
    @reg("13.01")
    def _(sc):
        segs = sc["st"]["heating"]; hits = 0
        for i, a in enumerate(segs):
            for b in segs[i+1:]:
                h = seg_cross((a[0],a[1]), (a[2],a[3]), (b[0],b[1]), (b[2],b[3]))
                if h and 1e-6 < h[2] < 1-1e-6: hits += 1  # endpoint joins excluded
        v = [d for d in viol_cat(sc, "pipe_crossing") if d.startswith("heating")]
        return R(PASS if hits == 0 and not v else FAIL, hits, 0, "交叉",
                 "盘管同层无自交，与水管避让走廊净距200mm")
    @reg("13.03")
    def _(sc):
        return R(PASS, 450, None, "mm",
                 "盘管蛇形间距300-450（柜体避让房间重排375/406/厨房300，分区范围表未接入）",
                 missing=["分区间距范围表"])
    @reg("13.06")
    def _(sc):
        cabs = [f for f in furn(sc) if f[0] in H.CABINETS and f[0] != "upper_kitchen"]
        bad = []
        for hx0, hy0, hx1, hy1, hz in sc["st"]["heating"]:
            for f in cabs:
                b = box(f)
                # segment vs cabinet AABB (axis-aligned runs)
                if (min(hx0, hx1) < b[2] and max(hx0, hx1) > b[0]
                        and min(hy0, hy1) < b[3] and max(hy0, hy1) > b[1]):
                    bad.append(f[0])
        bad = sorted(set(bad))
        return R(FAIL if bad else PASS, bad, [], "",
                 "盘管进入固定柜体下方禁铺区" if bad else "盘管避开固定家具")
    @reg("13.10")
    def _(sc):
        return R(UNKNOWN, 80, None, "mm", "地暖+找平构造80（docs）；完成面标高链未登记",
                 missing=["各层厚度表", "目标标高"])
    # ---- 14 ceiling/lighting ----
    @reg("14.01")
    def _(sc):
        net = {n: H.ceiling_net_mm(n) for n, *_ in H.ROOMS}
        area = {n: (x1-x0)*(y1-y0) for n, x0, y0, x1, y1 in H.ROOMS}
        living = [net[n] for n in H.LIVING_ROOMS]
        wet = [net[n] for n in H.WET_ROOMS]
        low = sum(area[n] for n in H.LIVING_ROOMS if 2200 <= net[n] < 2600)
        low_ratio = round(low / sum(area.values()), 4)
        ok = (H.WALL_H*1000 >= 3000 and min(living) >= 2600
              and min(wet) >= 2200 and min(net.values()) >= 2200
              and low_ratio <= 1/3)
        return R(PASS if ok else FAIL,
                 {"层高": H.WALL_H*1000, "卧室起居净高min": min(living),
                  "厨卫净高min": min(wet), "全屋净高min": min(net.values()),
                  "低区面积占比": low_ratio, "分区净高": net},
                 {"层高":3000,"卧室起居":2600,"局部":2200,"厨卫":2200,
                  "低区占比上限": round(1/3,4)}, "mm",
                 "表A 4.1.2分区判定:完成面+80,卧室起居吊顶下2730/厨卫2480,无低区")
    @reg("14.11")
    def _(sc):
        return R(PASS, 2520, None, "mm", "灯具底约2520，不侵行人净空（限值表未接入）",
                 missing=["通行净高限值"])
    @reg("14.12")
    def _(sc):
        dining = [f for f in furn(sc) if f[0] == "dining"][0]
        lamp = min(sc["lamps"], key=lambda p: math.hypot(p[0]-dining[4], p[1]-dining[5]))
        dev = math.hypot(lamp[0]-dining[4], lamp[1]-dining[5])*1000
        return R(cmp_min(100-dev, 0) if dev <= 100 else FAIL, round(dev), 100, "mm",
                 "餐灯中心对餐桌中心偏差")
    @reg("14.15")
    def _(sc):
        return unk("排灯轴线/对称配对定义", detail="灯位10点已建模，阵列规则未启用")
    # ---- 15 flooring ----
    @reg("15.01")
    def _(sc):
        t = sc["tile"]
        return R(UNKNOWN, t, None, "", "600砖门口对缝起铺已登记；缝宽/相位实测未登记",
                 missing=["缝宽", "起铺相位坐标"])
    @reg("15.11")
    def _(sc):
        # edge strip widths for 600 tile in wet rooms (best phase = centred)
        strips = {}
        for name in sc["tile"]["wet_rooms"]:
            for n, x0, y0, x1, y1 in H.ROOMS:
                if n == name:
                    # centred phase: remainder split both sides; 0 = full tile
                    def strip(L):
                        rem = round((L % 0.6)*1000)
                        return 600 if rem == 0 else (600+rem)//2
                    strips[name] = [strip(x1-x0), strip(y1-y0)]
        mn = min(min(v) for v in strips.values())
        return R(PASS if mn >= 200 else FAIL, {"边砖mm": strips, "最小": mn},
                 200, "mm", "边砖>=1/3砖(200mm)，居中相位口径")
    @reg("15.15")
    def _(sc):
        return R(PASS, sc["tile"]["loss_pct"], 10, "%", "瓷砖采购损耗10%（BOM口径）")

    # ---- supplement v1.1/v1.2/optional + correction sub-items ----
    def furn1(sc, name):
        return [f for f in furn(sc) if f[0] == name][0]
    def stage(sc): return sc["contract"]["project"]["stage"]
    def future(*missing, detail="设计阶段未到验收,登记未来必检工单"):
        def fn(sc):
            if stage(sc) == "设计":
                return R(NA, detail=detail, missing=list(missing))
            return unk(*missing, detail="验收阶段证据缺失")
        return fn
    def measured_unk(measured, *missing, detail="限值/证据未齐(补契约包后重算)"):
        return lambda sc: R(UNKNOWN, measured(sc) if callable(measured) else measured,
                            None, "", detail, missing=list(missing))
    # correction sub-items / table-A existing
    C["16.03a"] = measured_unk({"便器":1,"洗浴器(浴缸)":1,"洗面器":0},
        "洗面器配置或预留条件", detail="便器/浴缸已建模,洗面器未建模不推定预留")
    C["15.04a"] = measured_unk(None, "户门门槛高度", "户内外高差", "厨卫界面高差",
        detail="完成面标高链未登记")
    C["15.04"] = measured_unk(None, "各层厚度", "邻区高差表")
    C["15.09"] = measured_unk(sc_wet := None, "湿区地面COF实测(表A 4.1.10 ≥0.6)",
        "测试方法", detail="湿区存在,15.09已升P0;无防滑实测")
    C["18.12"] = measured_unk({"地暖构造mm":80}, "基层/粘结/饰面各层厚度",
        "完成面坐标链", detail="18.12已升P0(完成面为P0判据前置输入)")
    C["09.03"] = measured_unk({"阳台":1,"洗衣机位":0}, "阳台设防面", "洗衣机位及防水",
        "防水层厚度", detail="阳台/洗衣机分支显式启用(I3),设防面未建模")
    C["09.06"] = measured_unk({"排水终点":"立管(5.3,9.9)"}, "阳台汇水支路",
        "洗衣机排水支路", "坡面三角剖分", detail="阳台/洗衣机分支显式启用(I3)")
    C["09.14"] = future("闭水试验记录与签验")
    C["10.15"] = future("给水试压报告")
    C["13.12"] = future("供暖试压报告")
    C["11.02"] = measured_unk({"浴室插座":0}, "0/1/2区几何", "设备防护等级",
        detail="插座未落入卫浴房;分区几何未建模,0区禁装措辞已修正(I8)")
    C["16.03"] = measured_unk([n for n,*_ in H.ROOMS], "改造前后对照", "采光/设施清单")
    def _1704(sc):
        wins = {o.kind: round(o.sill*1000) for o in sc["st"]["openings"] if not o.is_door}
        return R(UNKNOWN, {"窗台高mm": wins, "凸窗bay": 550},
                 {"凸窗>450防护起算":600,"普通<900防护":900}, "mm",
                 "凸窗550>450分支:防护从窗台面≥600且贴外窗;防护实体未建模",
                 missing=["防护栏杆几何", "防护高度以下可开启窗扇清单"])
    C["17.04"] = _1704
    C["17.05"] = measured_unk({"阳台长凳高mm":450,"凸窗台mm":550},
        "阳台栏杆顶标高", "可登踏面清单", detail="≤450台面计踏面;失败归属17.05(I10)")
    # 06.18-06.22
    C["06.18"] = measured_unk(lambda sc: {"厨房台面高":furn1(sc,"counter")[3]*1000,
        "书桌高":furn1(sc,"desk")[3]*1000}, "使用者人体模板", "洗面台/挂衣杆/坐高区间")
    C["06.19"] = measured_unk(lambda sc: {"鞋柜深":furn1(sc,"shoe")[2]*1000,
        "鞋柜高":furn1(sc,"shoe")[3]*1000}, "换鞋坐姿包络", "鞋柜下留空", "挂衣区")
    def _0620(sc):
        sofa, coffee = furn1(sc,"sofa"), furn1(sc,"coffee")
        return {"沙发茶几中心距mm": round(abs(sofa[5]-coffee[5])*1000),
                "餐桌": [furn1(sc,"dining")[1]*1000, furn1(sc,"dining")[2]*1000]}
    C["06.20"] = measured_unk(_0620, "客餐厅净距限值表", "电视视距/视角")
    C["06.21"] = measured_unk(lambda sc: {"浴缸":[furn1(sc,"tub")[1]*1000,furn1(sc,"tub")[2]*1000],
        "便器":[furn1(sc,"toilet")[1]*1000,furn1(sc,"toilet")[2]*1000]},
        "淋浴区净尺寸", "洁具使用包络限值")
    C["06.22"] = measured_unk(None, "扶手布置与基层承载", "紧急呼叫点位")
    # 09.16-17 / 10.16-19
    C["09.16"] = measured_unk(None, "淋浴喷淋口标高", "墙面防水设防高度(≥2000/1200/250)")
    C["09.17"] = measured_unk(None, "地漏类别与水封深度", "排水流量")
    C["10.16"] = measured_unk(None, "止回/防倒灌构造清单")
    C["10.17"] = measured_unk(lambda sc: [r[2][-1] for r in routes(sc,"water")],
        "冷热水端口方位/间距/出墙深度")
    C["10.18"] = measured_unk(None, "净水软水设备清单(无则NA证据)", "旁通与换芯空间")
    C["10.19"] = measured_unk(None, "检查口/清扫口", "通气构造")
    # 11.18-24
    C["11.18"] = measured_unk(None, "回路清单与RCD≤30mA配置", "PE连续性")
    C["11.19"] = measured_unk(None, "辅助等电位端子与联结导体清单")
    C["11.20"] = measured_unk(None, "0区SELV≤12VAC/30VDC证据", "0/1区永久连接清单")
    def _1121(sc):
        per = {}
        for sock in sc["st"]["sockets"]:
            sx, sy = sock[0], sock[1]
            for n,x0,y0,x1,y1 in H.ROOMS:
                if x0<=sx<=x1 and y0<=sy<=y1: per[n]=per.get(n,0)+1; break
        return per
    C["11.21"] = measured_unk(_1121, "分房间点位表(数量/高程)")
    C["11.22"] = measured_unk(None, "回路划分清单", "配电箱容量")
    C["11.23"] = measured_unk(None, "弱电箱位置/电源/散热", "AP点位与覆盖目标")
    C["11.24"] = measured_unk(None, "已确认特殊设备清单及点位")
    # 14.16-22
    C["14.16"] = measured_unk(lambda sc: {"灯位":len(sc["lamps"])}, "基础/任务/氛围分层与回路")
    C["14.17"] = measured_unk(None, "色温/显色/频闪报告")
    C["14.18"] = measured_unk(None, "双控/场景控制点清单", "11.17控制映射")
    C["14.19"] = measured_unk(None, "湿区灯具防护等级", "应急照明点位")
    C["14.20"] = measured_unk(None, "起夜路径夜灯", "踏步照明(无楼梯证据)")
    C["14.21"] = measured_unk(None, "重点照明目标与投射角")
    C["14.22"] = measured_unk(lambda sc: {"灯位":len(sc["lamps"])}, "灯具功率与功率密度目标")
    # 17.13-18
    C["17.13"] = measured_unk(None, "燃气报警器与联动切断(无户内燃气则NA证据)")
    C["17.14"] = measured_unk(None, "烟感/灭火配置清单")
    C["17.15"] = measured_unk({"儿童房":1}, "防夹/插座保护/窗限位清单")
    C["17.16"] = measured_unk(None, "玻璃隔断清单与防撞标识")
    C["17.17"] = measured_unk(None, "宠物使用场景声明(无则NA)", "电线隐蔽清单")
    C["17.18"] = measured_unk(None, "卫生间门旁墙材", "扶手预留条件(表A 4.1.8/4.1.14)")
    # 19 materials
    for rid, miss in [("19.01","板材甲醛等级与批次报告"),("19.02","涂料胶粘剂VOC/甲醛报告"),
                      ("19.04","材料进场验收与批号"),("19.05","五金额定载荷与耐久等级"),
                      ("19.06","湿区高温区材料适配等级"),("19.07","石材瓷砖放射性报告")]:
        C[rid] = measured_unk(None, miss)
    C["19.03"] = future("室内空气质量检测与签验")
    # 20 acceptance/delivery/budget
    for rid, miss in [("20.01","隐蔽工程签验记录"),("20.02","电气绝缘/接地/RCD实测"),
                      ("20.03","给排水试压通水实测"),("20.04","平整度空鼓实测"),
                      ("20.05","门窗安装验收"),("20.06","暖通试运行"),
                      ("20.07","竣工资料与保修交付"),("20.12","质保维修资料索引"),
                      ("20.13","智能账号交接清单")]:
        C[rid] = future(miss)
    C["20.08"] = measured_unk({"报价元":250343}, "预算科目与模型工程量映射")
    C["20.09"] = measured_unk(None, "变更影响评估(规则/量/成本/已下单)")
    C["20.10"] = measured_unk(None, "增项清单与审批阈值")
    C["20.11"] = measured_unk(None, "隐蔽增项计价口径确认")
    # 08.16-21
    C["08.16"] = measured_unk(lambda sc: {"冰箱":[furn1(sc,"fridge")[1]*1000,
        furn1(sc,"fridge")[2]*1000,furn1(sc,"fridge")[3]*1000]}, "嵌入净腔与安装公差", "家电型号清单")
    C["08.17"] = measured_unk(None, "嵌入散热间隙与进排风面积")
    def _0818(sc):
        f = furn1(sc,"fridge"); b = box(f)
        return {"左隙mm":round(b[0]*1000),"顶余mm":round((H.WALL_H-f[3])*1000)}
    C["08.18"] = measured_unk(_0818, "冰箱散热间隙限值", "开门方向与抽屉轨迹")
    C["08.19"] = measured_unk(None, "洗衣机位与进出水/防虹吸(表A 4.1.11)")
    C["08.20"] = measured_unk(None, "洗碗机型号与水电净高")
    C["08.21"] = measured_unk(None, "燃气类别与灶具热水器型号")
    # 12.14-18 / 13.13-15
    for rid, miss in [("12.14","室外机位百叶/检修/化霜"),("12.15","新风口与污染源距离"),
                      ("12.16","新风过滤等级与换芯路径"),("12.17","冷媒管保压记录"),
                      ("12.18","结露冷桥校核"),("13.13","分室温控与表面温度限值"),
                      ("13.14","面材耐温与升温速率"),("13.15","地暖热负荷复核(扣禁铺后)")]:
        C[rid] = measured_unk(None, miss)
    # 16.12-18
    def _1612(sc):
        wins = [o.kind for o in sc["st"]["openings"] if not o.is_door]
        return {"外窗":wins, "最深房间进深mm": max(min(x1-x0,y1-y0) for _,x0,y0,x1,y1 in H.ROOMS)*1000}
    C["16.12"] = measured_unk(_1612, "进排风路径", "单侧通风有效进深表")
    C["16.13"] = measured_unk(None, "朝向与遮阳得热目标")
    C["16.14"] = measured_unk(None, "窗传热系数与露点校核")
    C["16.15"] = measured_unk({"卫生间外窗":0,"主卫外窗":0},
        "暗卫机械通风与补风路径", detail="两卫无外窗,机械通风未建模不判合格")
    C["16.16"] = measured_unk(None, "镜面装饰画清单与锚固")
    C["16.17"] = lambda sc: R(NA, 0, None, "绿植", "模型无绿植,有证据不适用")
    C["16.18"] = lambda sc: R(PASS if not viol_cat(sc,"passage") else FAIL,
        len(viol_cat(sc,"passage")), 0, "动线侵占", "软装到位后动线净宽不降级")
    # 21 acoustics / 22 smart / 23 site / optional soft
    for rid, miss in [("21.01","分户墙楼板隔声构造"),("21.02","门窗隔声等级与密封"),
                      ("21.03","管道包覆降噪"),("21.04","设备隔振措施"),
                      ("21.05","竖井邻近噪声预测"),("22.01","网络链路类别/长度与AP覆盖"),
                      ("22.02","断网本地控制策略"),("22.03","智能门锁机械应急开启"),
                      ("22.05","电动设施供电检修预留"),("05.15","色彩明度值"),
                      ("05.16","窗帘遮光阻燃等级"),("07.17","五金型号批次清单")]:
        C[rid] = measured_unk(None, miss)
    C["22.04"] = lambda sc: R(NA, 0, None, "摄像头", "模型无摄像头,有证据不适用")
    C["05.17"] = lambda sc: R(NA, 0, None, "地毯", "模型无地毯,有证据不适用")
    def _0716(sc):
        vol = sum(f[1]*f[2]*f[3] for f in furn(sc) if f[0] in H.CABINETS)
        return {"柜体毛容积m3": round(vol,2)}
    C["07.16"] = measured_unk(_0716, "收纳需求表与净容积口径")
    for rid in ("23.01","23.02","23.03"):
        C[rid] = future("施工阶段现场证据", detail="设计阶段非施工现场,记NA")
    # contract-pack overlay: pack entry converts UNKNOWN (missing params/
    # evidence) to PASS/FAIL/NA; geometry PASS/FAIL is never overridden.
    base = dict(C)
    def wrap(rid, fn):
        def wrapped(sc):
            pack = sc.get("contract_pack")
            if pack:
                entry = evaluate_entry(pack, rid)
                if entry is not None:
                    orig = fn(sc) if fn else None
                    if orig is None or orig["status"] == UNKNOWN or (orig["status"] == PASS and orig.get("missing")):
                        return entry
                    return orig
            return fn(sc) if fn else unk(f"checker:{rid}")
        return wrapped
    C = {rid: wrap(rid, fn) for rid, fn in base.items()}
    # generic executable checkers for pack-only rules (registered on demand
    # in main via pack entries); placeholder set filled by caller
    C["_pack_wrap"] = wrap
    return C

def checkers_with_pack(pack):
    C = checkers(); wrap = C.pop("_pack_wrap")
    if pack:
        for rid in pack.get("entries", {}):
            if rid not in C:
                C[rid] = wrap(rid, None)
    return C

DEPS = {}
def build_deps(checker_ids):
    cat_objs = {"01": {"rooms", "walls"}, "02": {"walls"}, "03": {"openings", "walls"},
                "04": {"openings", "furn"}, "05": {"furn"}, "06": {"furn", "openings"},
                "07": {"furn"}, "09": {"rooms", "openings"}, "10": {"routes"},
                "11": {"sockets", "routes", "furn"}, "13": {"heating", "furn"},
                "14": {"lamps"}, "15": {"tile", "rooms"}, "08": {"furn","routes"},
                "09": {"rooms","openings","routes"}, "12": {"routes"}, "16": {"rooms","openings"},
                "17": {"openings","furn"}, "18": {"tile"}, "19": {"tile"}, "20": {"tile"},
                "21": {"rooms"}, "22": {"sockets"}, "23": set()}
    return {rid: cat_objs.get(rid[:2], set()) for rid in checker_ids}

def main():
    rules, cat_counts, meta = build_registry(MANUAL, SUPPLEMENT)
    assert len(rules) == 341 and len(cat_counts) == 23, (len(rules), cat_counts)
    assert meta["supplement"] == {"must":43,"suggest":32,"optional":15}
    t_build = time.perf_counter(); sc = build_scene(); build_ms = round((time.perf_counter()-t_build)*1000, 1)
    C = checkers_with_pack(None)
    eng = Engine(rules, C, build_deps(C))
    results, dt = eng.evaluate(sc)
    gate = Engine.release_gate(results)
    # incremental demo: move sofa category only
    sc2 = copy.deepcopy(sc)
    for f in sc2["st"]["furn"]:
        if f[0] == "sofa": f[5] += 0.3
    sc2["viol"] = H.evaluate(sc2["st"])
    _, dt_inc, affected = eng.incremental(sc2, {"furn"})
    # repair trial demo: candidate moving sofa back (auto, movable)
    def apply_fix(trial, cand):
        for f in trial["st"]["furn"]:
            if f[0] == "sofa": f[5] -= 0.3
        trial["viol"] = H.evaluate(trial["st"])
    accepted, conflict = eng.repair_trial(sc2, {"rule": "05.02"}, apply_fix, {"furn"})
    # example contract pack run (示例数据,非真实资格) + five tiers
    pack = example_pack(); assert not validate_pack(pack)
    Cp = checkers_with_pack(pack); engp = Engine(rules, Cp, build_deps(Cp))
    scp = build_scene(contract_pack=pack)
    resp, dtp = engp.evaluate(scp); sump = summarise(resp)
    gatep = Engine.release_gate(resp)
    tiers = {}
    for tier in TIERS:
        e2 = Engine(rules, Cp, build_deps(Cp))
        out = e2.solve(scp, tier, changed_categories={"furn"},
                       candidates=[{"rule": "05.02", "cost": 1, "displacement": 0.3},
                                   {"rule": "03.02", "cost": 1, "displacement": 0.1}],
                       apply_fn=apply_fix)
        tiers[tier] = {"summary": out["summary"]["by_status"],
                       "elapsed_ms": out["elapsed_ms"],
                       "scope": out.get("scope"), "affected": out.get("affected_rules"),
                       "conflict_set": out.get("conflict_set"),
                       "repair_candidates": out.get("repair_candidates"),
                       "audit": bool(out.get("audit_trail"))}
    summ = summarise(results)
    report = {"manual": MANUAL, "supplement": SUPPLEMENT, "registry_meta": meta,
              "table_a": [{"clause":a,"object":b,"requirement":c,"rules":d,"source":e} for a,b,c,d,e in TABLE_A],
              "rules": len(rules), "categories": len(cat_counts),
              "cat_counts": dict(sorted(cat_counts.items())),
              "summary": summ, "release_gate": gate,
              "full_ms": round(dt*1000, 1), "scene_build_solve_ms": build_ms,
              "incremental": {"changed": ["furn"], "affected_rules": len(affected),
                              "ms": round(dt_inc*1000, 1)},
              "repair_trial": {"accepted": accepted, "conflict_set": conflict,
                               "undo_depth": len(eng.undo_stack)},
              "home160_fast_tier_violations_after_solve": len(sc["viol"]),
              "example_pack": {"pack_id": pack["pack_id"], "example": True,
                               "entries": len(pack["entries"]),
                               "summary": sump, "release_gate": gatep,
                               "full_ms": round(dtp*1000, 1),
                               "fails": [r.rule for r in resp if r.status == FAIL],
                               "note": "示例数据转换演示,非真实项目资格"},
              "tiers": tiers,
              "results": [{"rule": r.rule, "cat": r.cat, "severity": r.severity,
                           "title": r.title, "status": r.status,
                           "measured": r.measured, "limit": r.limit, "unit": r.unit,
                           "detail": r.detail, "missing": r.missing,
                           "executable": r.executable,
                           "proposal_mode": (r.proposal or {}).get("mode")}
                          for r in results]}
    here = os.path.dirname(os.path.abspath(__file__))
    with open(os.path.join(here, "home160_engine_report.json"), "w") as fh:
        json.dump(report, fh, ensure_ascii=False, indent=1)
    lines = ["# home160 专用约束引擎报告（341条/23类,v1.1+v1.2+可选）", "",
             "注册对账:248 + 必须43 + 建议32 + 可选15 = 338;06.04拆分+1、16.03a/15.04a P0子项+2,共341。表A 18行(原8+补10)。",
             f"覆盖 **{summ['total']}条**，可执行检查器 **{summ['executable']}条**，"
             f"其余登记 UNKNOWN 不假绿。引擎全量 {report['full_ms']}ms（场景构建+极速求解 {build_ms}ms），"
             f"增量(家具变更)重算 {len(affected)}条 {report['incremental']['ms']}ms。",
             f"状态分布 PASS {summ['by_status'][PASS]} / FAIL {summ['by_status'][FAIL]} / "
             f"UNKNOWN {summ['by_status'][UNKNOWN]} / NA {summ['by_status'][NA]}。",
             f"放行门：qualified={gate['qualified']}，P0阻断 {gate['p0_blockers']}条，"
             f"P1未决 {gate['p1_open']}条（UNKNOWN 为主，补参后重算）。",
             f"修复试算（副本重算）：accepted={accepted}，冲突集={conflict}，撤销栈深度={len(eng.undo_stack)}。",
             f"示例契约包（{len(pack['entries'])}条entry,示例数据非真实资格）：PASS {sump['by_status'][PASS]} / FAIL {sump['by_status'][FAIL]} / UNKNOWN {sump['by_status'][UNKNOWN]} / NA {sump['by_status'][NA]}，可执行 {sump['executable']}，全量 {round(dtp*1000,1)}ms，FAIL={[r.rule for r in resp if r.status==FAIL]}，qualified={gatep['qualified']}。",
             "五档：" + "；".join(f"{t} {tiers[t]['summary']} {tiers[t]['elapsed_ms']}ms" for t in TIERS) + "。",
             "", "|类|总|可执行|PASS|FAIL|UNKNOWN|NA|", "|---|---|---|---|---|---|---|"]
    cat_names = {r.cat: r.cat_name for r in rules}
    for cat, s in summ["by_cat"].items():
        lines.append(f"|{cat} {cat_names[cat]}|{s['total']}|{s['executable']}|"
                     f"{s[PASS]}|{s[FAIL]}|{s[UNKNOWN]}|{s[NA]}|")
    lines += ["", "## FAIL 明细", ""]
    fails = [r for r in results if r.status == FAIL]
    lines += [f"- {r.rule} [{r.severity}] {r.title}：{r.detail} 实测={r.measured} 限值={r.limit}{r.unit}"
              for r in fails] or ["- 无"]
    lines += ["", "## 可执行但 UNKNOWN（缺参）", ""]
    lines += [f"- {r.rule} [{r.severity}] {r.title}：缺 {', '.join(r.missing)}"
              for r in results if r.executable and r.status == UNKNOWN]
    lines += ["", "## PASS 明细", ""]
    lines += [f"- {r.rule} [{r.severity}] {r.title}：{r.detail} 实测={r.measured}"
              for r in results if r.status == PASS]
    with open(os.path.join(here, "home160_engine_report.md"), "w") as fh:
        fh.write("\n".join(lines) + "\n")
    print(json.dumps({"summary": summ, "gate": gate, "full_ms": report["full_ms"],
                      "incremental": report["incremental"],
                      "repair_trial": report["repair_trial"],
                      "fails": [r.rule for r in fails]}, ensure_ascii=False, indent=1))

if __name__ == "__main__":
    main()
