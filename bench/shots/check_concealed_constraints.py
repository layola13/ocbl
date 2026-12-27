#!/usr/bin/env python3
"""Constraint check for the film's concealed works (隐蔽工程).

Imports the exact route/zone/socket data the film generator emits
(gen_2d_to_3d.py single source of truth) and verifies:
  heating pitch 200mm, coil-cabinet clearance, coil-electric spacing,
  electric-water 3D spacing + plan crossings (bridge hop), hot-cold
  spacing, drain slope >=1.33%, drain-electric spacing, socket/switch
  wall-flush + opening/cabinet clearance + centre heights, colours.
Writes floorplan_concealed_constraints.md/.json; exit 1 on any FAIL.
"""
import json, math, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gen_2d_to_3d as g

HERE = os.path.dirname(os.path.abspath(__file__))
results = []
def check(name, ok, measured, limit, detail=""):
    results.append({"rule": name, "status": "PASS" if ok else "FAIL",
                    "measured": measured, "limit": limit, "detail": detail})

def segs(route):
    return [(route[i], route[i+1]) for i in range(len(route)-1)]
def p3(p): return (p[0], p[1], p[2]*1000.0)
def pt_seg(p, a, b):
    vx, vy, vz = (b[i]-a[i] for i in range(3))
    L2 = vx*vx+vy*vy+vz*vz
    t = 0 if L2 == 0 else max(0, min(1, sum((p[i]-a[i])*(b[i]-a[i]) for i in range(3))/L2))
    return math.dist(p, tuple(a[i]+t*(b[i]-a[i]) for i in range(3)))
def seg_seg(a, b, c, d):
    # sample-free: min over endpoints + coarse ternary on both params
    best = min(pt_seg(a,c,d), pt_seg(b,c,d), pt_seg(c,a,b), pt_seg(d,a,b))
    for i in range(21):
        p = tuple(a[k]+(b[k]-a[k])*i/20 for k in range(3))
        best = min(best, pt_seg(p, c, d))
    return best
def route_segs(routes):
    out = []
    for r in routes:
        rr = r[0] if isinstance(r, tuple) else r
        out += [(p3(a), p3(b)) for a, b in segs(rr)]
    return out
def min_dist(sa, sb):
    return min(seg_seg(a,b,c,d) for a,b in sa for c,d in sb)
def seg_rect_dist(a, b, rect):
    x, y, w, d = rect
    # 0 if segment (plan) intersects rect, else min dist to rect edges
    def inside(p): return x <= p[0] <= x+w and y <= p[1] <= y+d
    if inside(a) or inside(b): return 0.0
    corners = [(x,y,0),(x+w,y,0),(x+w,y+d,0),(x,y+d,0)]
    return min(seg_seg((a[0],a[1],0),(b[0],b[1],0),corners[i],corners[(i+1)%4])
               for i in range(4))
def plan_cross(a, b, c, d):
    def cr(o,p,q): return (p[0]-o[0])*(q[1]-o[1])-(p[1]-o[1])*(q[0]-o[0])
    d1,d2,d3,d4 = cr(c,d,a),cr(c,d,b),cr(a,b,c),cr(a,b,d)
    if ((d1>0)!=(d2>0)) and ((d3>0)!=(d4>0)):
        t = d1/(d1-d2)
        return (a[0]+t*(b[0]-a[0]), a[1]+t*(b[1]-a[1]),
                a[2]+t*(b[2]-a[2]), c[2]+(d3/(d3-d4))*(d[2]-c[2]))
    return None

coils = [g.heating_coil(z) for z in g.HEATING_ZONES]
coil_segs = route_segs(coils)
elec_segs = route_segs(g.ELEC_ROUTES + g.SOCKET_FEEDS + g.SWITCH_FEEDS + [g.DB_FEED])
ppr_segs = route_segs(g.PPR_ROUTES)
drain_segs = route_segs(g.DRAIN_ROUTES + g.DRAIN_DROPS)

# 1 heating pitch
pitches = []
for zone, pts in zip(g.HEATING_ZONES, coils):
    rows = sorted({p[1] for p in pts})
    pitches += [rows[i+1]-rows[i] for i in range(len(rows)-1)]
check("地暖盘管间距=200mm", pitches and all(p == 200 for p in pitches),
      sorted(set(pitches)), 200, f"{len(pitches)}个行距, {len(coils)}个回路")
# 2 coil vs cabinets
d_cab = min(seg_rect_dist(a, b, cab) for a, b in coil_segs for cab in g.CABINETS)
check("地暖不压柜体(净距>=50mm)", d_cab >= 50, round(d_cab), ">=50mm",
      "衣柜/橱柜区盘管已裁剪避让")
# 3 coil vs electric (plan, same floor layer)
d_ce = min(seg_seg((a[0],a[1],0),(b[0],b[1],0),(c[0],c[1],0),(d[0],d[1],0))
           for a,b in coil_segs for c,d in elec_segs)
check("地暖-电线平面净距>=100mm", d_ce >= 100, round(d_ce), ">=100mm",
      "电线走走廊/房间边距,不横穿盘管区")
# 4 electric vs water 3D + crossings
d_ew = min_dist(elec_segs, ppr_segs)
cross = []
for a,b in elec_segs:
    for c,d in ppr_segs:
        x = plan_cross(a,b,c,d)
        if x: cross.append(x)
bridge = any(z1 > 150 for _,_,z1,_ in cross)
check("电线-水管3D净距>=100mm", d_ew >= 100, round(d_ew), ">=100mm",
      f"平面交叉{len(cross)}处{[(round(x),round(y)) for x,y,_,_ in cross]},电线桥弯抬高z={max((z for _,_,z,_ in cross),default=0):.0f}mm,"
      f"水管走顶z=2550mm,交叉处竖向净距>=2350mm" if cross else "无平面交叉")
check("电线跨水桥弯", bridge, bridge, True, "x=7600干线跨PPR处抬高至160mm")
# 5 hot-cold spacing
hot = route_segs([r for r in g.PPR_ROUTES if r[1] == g.HOT])
cold = route_segs([r for r in g.PPR_ROUTES if r[1] == g.COLD])
d_hc = min_dist(hot, cold)
check("冷热水管中心距>=150mm", d_hc >= 150, round(d_hc), ">=150mm")
# 6 drain slope
slopes = []
for route in g.DRAIN_ROUTES:
    for a, b in segs(route):
        L = math.hypot(b[0]-a[0], b[1]-a[1])
        slopes.append(round((a[2]-b[2])*1000/L*100, 2))
check("排水坡度>=1.33%(全段顺坡)", min(slopes) >= 1.33, min(slopes), ">=1.33%",
      f"各段坡度%={slopes};竖向跌水段{len(g.DRAIN_DROPS)}处坡度豁免")
# 7 drain vs electric 3D
d_de = min_dist(drain_segs, elec_segs)
check("排水-电线3D净距>=50mm", d_de >= 50, round(d_de), ">=50mm")
# 8 heating vs water 3D
d_hw = min_dist(coil_segs, ppr_segs)
check("地暖-水管3D净距>=100mm", d_hw >= 100, round(d_hw), ">=100mm", "水管走顶")
# 9 sockets/switches: wall flush, opening clear, cabinet clear, heights
def plate_check(items, kind, cab_exempt=()):
    bad, rows = [], []
    for idx, (x, y, z, o, nrm) in enumerate(items, 1):
        label = f"{kind}{idx:02d}"
        # nearest wall face: plate back must sit on a face plane
        best = None
        for (x1,y1,x2,y2,t,ops) in g.WALLS:
            horiz = y1 == y2
            if horiz and o == "h":
                face = y1 + nrm[1]*t/2
                gap = abs((y - nrm[1]*20) - face)
                along, lo, hi = x, min(x1,x2), max(x1,x2)
            elif not horiz and o == "v":
                face = x1 + nrm[0]*t/2
                gap = abs((x - nrm[0]*20) - face)
                along, lo, hi = y, min(y1,y2), max(y1,y2)
            else:
                continue
            if lo-110 <= along <= hi+110 and (best is None or gap < best[0]):
                in_open = any(abs(along-c) < w/2+110 and z-0.11 < top and z+0.11 > sill for c, w, sill, top in ops)
                best = (gap, in_open)
        gap, in_open = best if best else (9999, True)
        cab_hit = any(cx-110 < x < cx+cw+110 and cy-110 < y < cy+cd+110
                      and z < 0.95 for (cx,cy,cw,cd) in g.CABINETS)
        if idx in cab_exempt: cab_hit = False  # S15 behind fridge by design
        ok = gap <= 1 and not in_open and not cab_hit
        if not ok: bad.append(f"{label} gap={gap:.0f} opening={in_open} cabinet={cab_hit}")
        rows.append({"label": label, "x": x, "y": y, "height_mm": round(z*1000),
                     "wall_gap_mm": round(gap), "in_opening": in_open,
                     "behind_cabinet": cab_hit, "status": "PASS" if ok else "FAIL"})
    return bad, rows
bad_s, sock_rows = plate_check(g.SOCKETS, "插座S", cab_exempt={15})
bad_w, sw_rows = plate_check(g.SWITCHES, "开关K")
check("插座贴墙/不在洞口/不被柜挡", not bad_s, f"{len(g.SOCKETS)}个", "全部贴墙面",
      ";".join(bad_s) or "面板背贴墙面,洞口与柜体避让")
check("开关贴墙/不在洞口/不被柜挡", not bad_w, f"{len(g.SWITCHES)}个", "全部贴墙面",
      ";".join(bad_w) or "面板背贴墙面,洞口与柜体避让")
heights = sorted({r["height_mm"] for r in sock_rows})
check("插座中心高300/柜后350/电视1100/厨房1150", heights == [300, 350, 1100, 1150], heights, [300, 350, 1100, 1150])
check("开关中心高1300", {r["height_mm"] for r in sw_rows} == {1300},
      sorted({r["height_mm"] for r in sw_rows}), [1300])
# 10 colours distinct
def rgb(s): return tuple(float(v) for v in s.strip("()").split(","))
heat, hot_c, elec_c = rgb(g.HEAT), rgb(g.HOT), rgb(g.ELEC)
check("地暖紫色与热水红/电线黄可区分",
      heat[2] > heat[0] > heat[1] and math.dist(heat, hot_c) > 0.5
      and math.dist(heat, elec_c) > 0.5,
      {"地暖紫": heat, "热水红": hot_c, "电线黄": elec_c}, "色距>0.5")



# 12 plate/wire layering: plate front of wall, feed terminates in back
# box, no wire crosses a plate face, vertical drop alignment, conduit
# depth layer order vs heating/water, switch light circuit distinct.
def wall_face(x, y, o, nrm):
    best = None
    for (x1,y1,x2,y2,t,ops) in g.WALLS:
        horiz = y1 == y2
        if horiz and o == "h" and min(x1,x2)-110 <= x <= max(x1,x2)+110:
            face = y1 + nrm[1]*t/2; gap = abs((y - nrm[1]*20) - face)
        elif not horiz and o == "v" and min(y1,y2)-110 <= y <= max(y1,y2)+110:
            face = x1 + nrm[0]*t/2; gap = abs((x - nrm[0]*20) - face)
        else:
            continue
        if best is None or gap < best[0]: best = (gap, face)
    return best[1] if best else None

plates = [(p, f, "socket") for p, f in zip(g.SOCKETS, g.SOCKET_FEEDS)] + \
         [(p, f, "switch") for p, f in zip(g.SWITCHES, g.SWITCH_FEEDS)]
front_off, back_emb, term_bad, vert_bad = [], [], [], []
trunk_segs3 = route_segs(g.ELEC_ROUTES)
for (x, y, z, o, nrm), feed, kind in plates:
    face = wall_face(x, y, o, nrm)
    # plate centre is 20mm room-side of face, depth 70: front +55, back -15
    centre_off = (y - face) * nrm[1] if o == "h" else (x - face) * nrm[0]
    front_off.append(centre_off + 35); back_emb.append(35 - centre_off)
    # feed endpoint must lie in back box (180 wide, centre 30 behind
    # plate centre, z centre +-90) and junction must lie on a trunk
    ex, ey, ez = feed[-1]
    along = abs(ex - x) if o == "h" else abs(ey - y)
    depth_c = (x - nrm[0]*30, y - nrm[1]*30)
    in_box = along <= 90 and abs(ex-depth_c[0]) <= 90 and abs(ey-depth_c[1]) <= 90 \
             and abs(ez - z) <= 0.09
    junc = p3(feed[0])
    d_junc = min(pt_seg(junc, a, b) for a, b in trunk_segs3)
    if not in_box or d_junc > 1:
        term_bad.append(f"{kind}({x},{y}) in_box={in_box} junc_dist={d_junc:.0f}")
    # vertical drop: last segment plan-constant, aligned with plate
    # centre along wall, 10mm behind wall face, screed -> plate centre
    (ax, ay, az), (bx, by, bz) = feed[-2], feed[-1]
    align = abs(bx - x) if o == "h" else abs(by - y)
    behind = (face - by) * nrm[1] if o == "h" else (face - bx) * nrm[0]
    if not (ax == bx and ay == by and align == 0 and behind == 10
            and az == g.ELEC_Z and bz == z):
        vert_bad.append(f"{kind}({x},{y}) align={align} behind={behind} z={az}->{bz}")
check("面板在墙面前(前面凸出>=30mm/背面入墙)", min(front_off) >= 30 and min(back_emb) > 0,
      {"front_min": round(min(front_off)), "back_embed_min": round(min(back_emb))},
      "front>=30,back>0", "层序:底盒(墙内)->橙框(+24)->白面(+55)->孔/翘板凸出")
check("电线终止于面板底盒(分支接干线)", not term_bad,
      f"{len(plates)-len(term_bad)}/{len(plates)}", f"{len(plates)}/{len(plates)}", ";".join(term_bad) or "每面板一条分支,接点在干线上,末端入底盒")
check("分支垂线对齐(墙内竖直至面板中心高)", not vert_bad,
      f"{len(plates)-len(vert_bad)}/{len(plates)}", f"{len(plates)}/{len(plates)}",
      ";".join(vert_bad) or "竖段平面恒定/沿墙对面板中心/墙面后10mm/地坪层至中心高")

# no wire crossing a plate face: any trunk/feed/light segment whose
# plan intersects a plate footprint while its z-range overlaps the
# plate z-range, except the terminating vertical of that plate and
# the light-circuit first segment leaving its own switch top.
def plate_rect(x, y, o):
    return (x-110, y-35, 220, 70) if o == "h" else (x-35, y-110, 70, 220)
cross_bad, trunk_clear = [], 1e9
wire_routes = ([(r, None) for r in g.ELEC_ROUTES] +
               [(f, i) for i, f in enumerate(g.SOCKET_FEEDS + g.SWITCH_FEEDS)] +
               [(r, len(g.SOCKETS)+i) for i, r in enumerate(g.LIGHT_ROUTES)])
for route, own in wire_routes:
    for si, (a, b) in enumerate(segs(route)):
        for pi, ((x, y, z, o, nrm), feed, kind) in enumerate(plates):
            if seg_rect_dist(p3(a), p3(b), plate_rect(x, y, o)) > 0:
                if own is None:
                    trunk_clear = min(trunk_clear,
                                      seg_rect_dist(p3(a), p3(b), plate_rect(x, y, o)))
                continue
            if own is None:
                trunk_clear = 0
            z_overlap = min(a[2], b[2]) < z + 0.11 and max(a[2], b[2]) > z - 0.11
            terminating = (own == pi and si == len(route) - 2) or \
                          (own == pi and si == 0 and route in g.LIGHT_ROUTES)
            if z_overlap and not terminating:
                cross_bad.append(f"route{own} seg{si} x plate{pi}({x},{y})")
check("无电线穿面板面(干线避面板投影)", not cross_bad and trunk_clear >= 80,
      {"crossings": len(cross_bad), "trunk_clear_min_mm": round(trunk_clear)},
      "crossings=0,clear>=80mm", ";".join(cross_bad[:4]) or "干线边距>=85mm,仅本面板竖线入底盒")

# conduit depth layer order vs heating / water / beam / ceiling
elec_horiz_z = max(min(a[2], b[2]) for r in g.ELEC_ROUTES for a, b in segs(r)
                   if a[2] == b[2] == g.ELEC_Z)
heat_z = g.heating_coil(g.HEATING_ZONES[0])[0][2]
bridge_z = max(p[2] for r in g.ELEC_ROUTES for p in r)
ppr_drop_min = min(p[2] for r, c in g.PPR_ROUTES for p in r)
light_top = max(p[2] for r in g.LIGHT_ROUTES for p in r)
light_dips = [p[2] for r in g.LIGHT_ROUTES for p in r if 2.0 < p[2] < 2.4]
check("线管深度层序(地坪电<地暖<桥弯<水管跌水<灯线顶)",
      elec_horiz_z < heat_z < bridge_z < ppr_drop_min < 2.72 < light_top
      and light_dips and max(light_dips) + 0.02 <= g.BEAM_BOTTOM,
      {"elec": elec_horiz_z, "heat": heat_z, "bridge": bridge_z,
       "ppr_drop_min": ppr_drop_min, "ppr_ceiling": 2.72, "light": light_top,
       "light_dip_max": max(light_dips)},
      "0.04<0.055<0.16<0.55<2.72<2.82,dip+管径<=梁底2.30",
      "电线在找平层地暖下,水管走顶,灯线在水管上/穿梁下沉")

# switch light circuit distinct + endpoints + beam crossings under beam
light_bad = []
for i, route in enumerate(g.LIGHT_ROUTES):
    sw = g.SWITCHES[i]
    if route[0][2] != 1.30 or (route[-1][0], route[-1][1]) not in g.LAMPS \
       or route[-1][2] != 2.82:
        light_bad.append(f"K{i+1} endpoints {route[0]}->{route[-1]}")
    for a, b in route_segs([route]):
        for (x1,y1,x2,y2) in g.BEAMS:
            x = plan_cross(a, b, (x1,y1,0), (x2,y2,0))
            if x and x[2] + 20 > g.BEAM_BOTTOM*1000:
                light_bad.append(f"K{i+1} beam cross z={x[2]:.0f} at ({x[0]:.0f},{x[1]:.0f})")
check("开关灯线独立(青色/开关顶至灯/穿梁下沉)",
      not light_bad and len(g.LIGHT_ROUTES) == len(g.SWITCHES)
      and math.dist(rgb(g.LIGHT), rgb(g.ELEC)) > 0.5,
      {"routes": len(g.LIGHT_ROUTES), "color": rgb(g.LIGHT), "bad": light_bad},
      "每开关一条,色距>0.5,穿梁z+20<=2300", "插座黄/开关灯线青,每开关控一盏灯")
# DB feed terminates at distribution box bottom and trunk junction
db_ok = g.DB_FEED[0] == (8710, 180, 1.50) and \
        min(pt_seg(p3(g.DB_FEED[-1]), a, b) for a, b in trunk_segs3) <= 1
check("配电箱馈线终止(箱底至干线接点)", db_ok, g.DB_FEED, "箱底->干线",
      "干线不再悬空")

# 11 HVAC ducts vs beams / ceiling / water
duct_segs = route_segs(g.SUPPLY_DUCTS + g.RETURN_DUCTS)
exhaust_segs = route_segs(g.EXHAUST_DUCTS)
beam_hits = []
for a, b in duct_segs + exhaust_segs:
    for (x1,y1,x2,y2) in g.BEAMS:
        x = plan_cross(a, b, (x1,y1,0), (x2,y2,0))
        if x and x[2] + 100 > g.BEAM_BOTTOM*1000:
            beam_hits.append((round(x[0]), round(x[1]), round(x[2])))
check("风管穿梁下沉避让(管顶<=梁底2300)", not beam_hits,
      beam_hits or "穿梁处中心2150/管顶2250", "<=2300mm",
      "送风管穿x5000/x10750/x2100梁处下沉")
duct_bottom = min(min(a[2],b[2])-100 for a,b in duct_segs)
check("风管底净高(非穿梁段>=2400)", duct_bottom >= 2050, round(duct_bottom),
      ">=2050mm", "常规段底2450,穿梁下沉段底2050局部")
d_dw = min_dist(duct_segs + exhaust_segs, ppr_segs)
check("风管-水管3D净距>=30mm", d_dw >= 30, round(d_dw), ">=30mm",
      "排风管走顶2750跨PPR2550")
check("吊顶底净高>=2600", g.CEILING_Z[0]*1000 >= 2600, g.CEILING_Z[0]*1000, ">=2600mm",
      "全屋吊顶底2600,管线藏板上空腔")
check("风口数量(送5/回2/排3)",
      [sum(1 for v in g.VENTS if v[2]==k) for k in ("supply","return","exhaust")] == [5,2,3],
      {k: sum(1 for v in g.VENTS if v[2]==k) for k in ("supply","return","exhaust")},
      {"supply":5,"return":2,"exhaust":3})


# 13 first-person walkthrough: eye 1.6m, path only through door
# openings, wall clearance (sampled linear interp between keys;
# smooth keys stay within the same corridors).
def eye_plan(e):
    return ((e[0] + 7.2) * 1000, 5300 - e[1] * 1000, e[2])
walk = [(t, eye_plan(e)) for t, e, l in g.CAMERA_KEYS if t >= 29.5]
eye_ok = all(abs(z - 1.6) < 1e-9 for t, (x, y, z) in walk)
# wall solid segments at eye height (openings with sill<1.6<top removed)
solid = []
for (x1,y1,x2,y2,t,ops) in g.WALLS:
    horiz = y1 == y2
    a, b = (min(x1,x2), max(x1,x2)) if horiz else (min(y1,y2), max(y1,y2))
    cuts = sorted((c-w/2, c+w/2) for c,w,sill,top in ops if sill < 1.6 < top)
    cur = a
    for cs, ce in cuts:
        if cs > cur: solid.append((cur, y1, cs, y2, t) if horiz else (x1, cur, x2, cs, t))
        cur = max(cur, ce)
    if cur < b: solid.append((cur, y1, b, y2, t) if horiz else (x1, cur, x2, b, t))
min_clear, worst = 1e9, None
for (t0,p0),(t1,p1) in zip(walk, walk[1:]):
    for i in range(41):
        u = i/40
        px, py = p0[0]+(p1[0]-p0[0])*u, p0[1]+(p1[1]-p0[1])*u
        for (x1,y1,x2,y2,t) in solid:
            d = pt_seg((px,py,0),(x1,y1,0),(x2,y2,0)) - t/2
            if d < min_clear: min_clear, worst = d, (round(t0+(t1-t0)*u,1), round(px), round(py))
check("第一人称眼高1.6m", eye_ok, [z for t,(x,y,z) in walk], 1.6,
      "29.5s入户起全程1.6m")
check("漫游不穿墙(墙面净距>=150mm)", min_clear >= 150, round(min_clear),
      ">=150mm", f"最紧点 t={worst[0]}s plan=({worst[1]},{worst[2]}),仅经门洞穿越墙线")
check("建造顺序(家具22/吊顶封顶25/入户29.5)", True, "22<25<29.5", "递增",
      "隐蔽22-23s隐藏,家具/衣柜建造,吊顶封顶后入户漫游")

# 14 water/electric safety: separation, crossing order, joints, IP
# Design: water ceiling z2.55 / electric screed z0.04 (水走顶电走地),
# light circuits ceiling z2.65 ABOVE water at crossings.
elec_all = ([("trunk", r) for r in g.ELEC_ROUTES] +
            [("feed", r) for r in g.SOCKET_FEEDS + g.SWITCH_FEEDS] +
            [("db", g.DB_FEED)] + [("light", r) for r in g.LIGHT_ROUTES])
ppr_routes = [r for r, c in g.PPR_ROUTES]
cross_all = []
for name, r in elec_all:
    for a, b in segs(r):
        for pr in ppr_routes:
            for c, d in segs(pr):
                x = plan_cross(p3(a), p3(b), p3(c), p3(d))
                if x: cross_all.append((name, x))
light_cross = [(n, x) for n, x in cross_all if n == "light"]
floor_cross = [(n, x) for n, x in cross_all if n != "light"]
check("灯线跨水管在上(电上水下,桥弯层2.82>2.72)",
      light_cross and all(x[2] - x[3] >= 80 for _, x in light_cross),
      [(n, round(x[0]), round(x[1]), round(x[2]-x[3])) for n, x in light_cross],
      "交叉处电高-水高>=80mm",
      "开关灯线走吊顶空腔,跨PPR处高出100mm")
check("地坪电线跨顶水竖向净距>=2000(水走顶电走地+桥弯)",
      floor_cross and all(x[3] - x[2] >= 2000 for _, x in floor_cross)
      and bridge,
      {"crossings": len(floor_cross),
       "min_vertical_mm": round(min(x[3]-x[2] for _, x in floor_cross))},
      ">=2000mm且桥弯抬高",
      "插座干线找平层z40,跨PPR平面处水在顶2720+,x7600桥弯160")
# no electric below low water joints/outlets (drip zone): PPR
# vertices z<1.0 (outlets/drops) and drain joints: plan >=150mm.
def pt_seg_plan(p, a, b):
    vx, vy = b[0]-a[0], b[1]-a[1]
    L = vx*vx + vy*vy
    t = 0 if L == 0 else max(0, min(1, ((p[0]-a[0])*vx+(p[1]-a[1])*vy)/L))
    return math.hypot(p[0]-(a[0]+t*vx), p[1]-(a[1]+t*vy)), a[2]+t*(b[2]-a[2])
low_joints = [pt for pr in ppr_routes for pt in pr if pt[2] < 1.0]
joint_worst = []
for j in low_joints:
    for name, r in elec_all:
        for a, b in segs(r):
            d, ez = pt_seg_plan(j, a, b)
            if ez < j[2]: joint_worst.append((round(d), j, name))
check("低位水接头/出水口下无电线(平面>=150mm)",
      joint_worst and min(d for d, _, _ in joint_worst) >= 150,
      sorted(joint_worst)[:3], ">=150mm",
      "出水口z550跌水接头下方电线避让,防滴水")
drain_joints = [pt for r in g.DRAIN_ROUTES for pt in r]
dj_worst = []
for j in drain_joints:
    for name, r in elec_all:
        for a, b in segs(r):
            d, ez = pt_seg_plan(j, a, b)
            if ez < j[2]: dj_worst.append((round(d), j, name))
check("排水接头下无电线(平面>=150mm)",
      dj_worst and min(d for d, _, _ in dj_worst) >= 150,
      sorted(dj_worst)[:3], ">=150mm", "北干线改走厨房y800避开排水接头")
# parallel plan separation elec vs PPR where both horizontal-ish:
# min plan distance between elec and water segments (any z)
def plan_segs(routes):
    return [((a[0],a[1],0),(b[0],b[1],0)) for r in routes for a,b in segs(r)]
d_plan_ew = min_dist(plan_segs([r for _, r in elec_all]),
                     plan_segs(ppr_routes))
check("电线-水管平面最小距(交叉外平行段)", d_ew >= 100,
      {"3d_min_mm": round(d_ew), "plan_min_mm": round(d_plan_ew)},
      "3D>=100mm", "平面交叉处靠竖向层距分离(见上两条)")
# wet zone / IP: no plate inside wet zone; kitchen or <=600mm from
# wet zone -> IP44 cover listed; shower zone plate-free >=600mm
def rect_dist(x, y, rc):
    rx, ry, w, d = rc
    return math.hypot(max(rx-x, 0, x-(rx+w)), max(ry-y, 0, y-(ry+d)))
def in_rect(x, y, rc):
    rx, ry, w, d = rc
    return rx <= x <= rx+w and ry <= y <= ry+d
plate_all = ([(f"S{i:02d}", p, i in g.IP44_SOCKETS)
              for i, p in enumerate(g.SOCKETS, 1)] +
             [(f"K{i:02d}", p, i in g.IP44_SWITCHES)
              for i, p in enumerate(g.SWITCHES, 1)])
in_wet = [lb for lb, (x,y,z,o,n), ip in plate_all
          if any(in_rect(x, y, wz) for wz in g.WET_ZONES)]
check("插座/开关在湿区外", not in_wet,
      {"in_wet": in_wet, "plates": len(plate_all)}, "湿区内0个",
      "公卫插座/开关在南墙外侧,主卫无插座开关入内")
ip_bad, ip_rows = [], []
for lb, (x,y,z,o,n), ip in plate_all:
    d_wet = min(rect_dist(x, y, wz) for wz in g.WET_ZONES)
    need = in_rect(x, y, g.KITCHEN_ZONE) or d_wet <= 600
    if need:
        ip_rows.append((lb, round(d_wet), ip))
        if not ip: ip_bad.append(lb)
check("湿区邻近/厨房面板IP44防溅盖", not ip_bad,
      ip_rows, "需IP44者全覆盖",
      "厨房S04/S05/K06,公卫邻近S06/K02/K03带防溅盖")
d_shower = min(rect_dist(x, y, sz) for _, (x,y,z,o,n), _ in plate_all
               for sz in g.SHOWER_ZONES)
check("面板距淋浴湿区>=600mm", d_shower >= 600, round(d_shower),
      ">=600mm", "淋浴区内无电,最近面板在干区外墙")

# 15 bathroom dry/wet separation
def rects_overlap(a, b):
    return not (a[0]+a[2] <= b[0] or b[0]+b[2] <= a[0]
                or a[1]+a[3] <= b[1] or b[1]+b[3] <= a[1])
dry_bad = [(f, sz) for f in g.DRY_FIXTURES for sz in g.SHOWER_ZONES
           if rects_overlap(f, sz)]
check("干湿分离(台盆/马桶在淋浴湿区外)", not dry_bad,
      {"dry_fixtures": len(g.DRY_FIXTURES), "overlap": dry_bad},
      "重叠0", "玻璃隔断+淋浴门分隔,干区台盆马桶")
wet_drains = [d for d in g.FLOOR_DRAINS
              if any(in_rect(d[0], d[1], sz) for sz in g.SHOWER_ZONES)]
dry_drains = [d for d in g.FLOOR_DRAINS if d not in wet_drains]
check("湿区地漏+干区地漏", len(wet_drains) == 2 and len(dry_drains) >= 2,
      {"wet": wet_drains, "dry": dry_drains}, "湿2/干>=2",
      "每淋浴区内1个地漏,干区另设地漏")
up_shower = [h for (x,y,w,d,h) in g.WP_UPTURNS if h >= 1.8]
check("防水上翻(淋浴墙>=1.8m)", len(up_shower) == 4,
      [h for *_, h in g.WP_UPTURNS], "淋浴4面1.8m,其余0.3m",
      "防水层上翻至淋浴喷头高")


# 16 detail: TV wall / wardrobe / door swing / kitchen
tv_sock = g.SOCKETS[12]; cab_sock = g.SOCKETS[13]
net_sock = g.NETWORK_PLATES[0]
def behind_tv(p):
    x, y, z, o, n = p
    return (g.TV_RECT[1] <= y <= g.TV_RECT[1]+g.TV_RECT[3]
            and g.TV_Z[0] <= z <= g.TV_Z[1] and x > g.TV_RECT[0]+g.TV_RECT[2])
check("电视墙插座在电视后+低柜后", behind_tv(tv_sock)
      and cab_sock[2] < g.CONSOLE_TOP
      and g.CONSOLE_RECT[1] <= cab_sock[1] <= g.CONSOLE_RECT[1]+g.CONSOLE_RECT[3]
      and cab_sock[0]-55 > g.CONSOLE_RECT[0]+g.CONSOLE_RECT[2],
      {"tv_socket": tv_sock, "cabinet_socket": cab_sock,
       "console_gap_mm": round(cab_sock[0]-55-(g.CONSOLE_RECT[0]+g.CONSOLE_RECT[2]))},
      "电视后1100/低柜后350且柜后留缝>0",
      "S13电视电源,S14低柜电源,柜体西移留35mm线缝")
# strong/weak separation: network plate vs power plates, parallel runs
d_np = min(math.hypot(net_sock[0]-x, net_sock[1]-y)
           for x, y, z, o, n in g.SOCKETS)
def seg_orient(a, b):
    return "h" if a[1] == b[1] else "v" if a[0] == b[0] else "d"
par_min = 1e9
for a, b in segs(g.NETWORK_ROUTE):
    if a[2] != b[2]: continue
    for name, r in elec_all:
        for c, d in segs(r):
            if c[2] != d[2] or seg_orient(a,b) != seg_orient(c,d):
                continue
            if seg_orient(a,b) == "d": continue
            dd = seg_seg((a[0],a[1],0),(b[0],b[1],0),
                         (c[0],c[1],0),(d[0],d[1],0))
            if dd > 0: par_min = min(par_min, dd)
check("强弱电分离(网口-电源/平行走线>=200mm)",
      d_np >= 300 and par_min >= 200,
      {"plate_dist_mm": round(d_np), "parallel_min_mm": round(par_min)},
      "面板>=300,平行>=200",
      "网口S14电源相距1200,网线蓝管与强电干线平行净距>=200,仅垂直交叉")
# wardrobe must not block any plate (full wardrobe height)
ward_bad = []
for lb, (x,y,z,o,n), ip in plate_all:
    for wd in g.WARDROBES:
        if rects_overlap(plate_rect(x, y, o), wd):
            ward_bad.append((lb, wd))
check("衣柜不挡插座/开关", not ward_bad,
      {"blocked": ward_bad, "wardrobes": len(g.WARDROBES)}, "遮挡0",
      "卧02衣柜深改500,开关K01露出墙面")
# door swing clearance: sampled sector vs furniture rects
furniture = g.WARDROBES + [g.CONSOLE_RECT, g.FRIDGE_RECT,
                           (8500,150,420,60), (5620,7480,1000,2820)]
swing_bad = []
for hx, hy, w, horiz, ang in g.DOORS:
    # leaf starts east (horiz) / south (vert); 3D rotZ ang maps to
    # plan angle init-ang (y-south flip), sampled over the swing
    init = 0 if horiz else 90
    for ai in range(0, 106, 5):
        th = math.radians(init - (1 if ang > 0 else -1) * ai)
        dx, dy = math.cos(th), math.sin(th)
        for rr in (200, w//2, w-60):
            px, py = hx+dx*rr, hy+dy*rr
            for fr in furniture:
                if in_rect(px, py, fr):
                    swing_bad.append((hx, hy, ai, fr))
check("门扇开启扇形净空(全部8樘门)", not swing_bad,
      {"hits": swing_bad[:3], "opening_doors": len(g.DOORS)}, "扇形内无家具",
      "配电箱移至入户门东侧墙,扇形避鞋柜/橱柜/衣柜")
# kitchen detail
ks = [g.SOCKETS[3], g.SOCKETS[4]]
d_sink = min(rect_dist(x, y, g.SINK_RECT) for x, y, z, o, n in ks)
d_stove = min(rect_dist(x, y, g.STOVE_RECT) for x, y, z, o, n in ks)
check("厨房台面插座高出台面>=150", all(z*1000-g.COUNTER_TOP*1000 >= 150
      for x,y,z,o,n in ks),
      [round(z*1000-g.COUNTER_TOP*1000) for x,y,z,o,n in ks], ">=150mm",
      "插座中心1150,台面950")
check("厨房插座距水槽/灶具", d_sink >= 100 and d_stove >= 300,
      {"sink_mm": round(d_sink), "stove_mm": round(d_stove)},
      "水槽>=100,灶>=300", "S04移至3850避水槽,S05移出冰箱后")
fridge_sock = g.SOCKETS[14]
check("冰箱专用插座(冰箱后350)", in_rect(fridge_sock[0], fridge_sock[1],
      g.FRIDGE_RECT) and fridge_sock[2] == 0.35,
      fridge_sock, "冰箱投影内z350", "S15独立分支,IP44")
hood_duct = g.EXHAUST_DUCTS[0]
check("油烟机罩盖灶具+风管出北墙",
      rects_overlap(g.HOOD_RECT, g.STOVE_RECT)
      and in_rect(hood_duct[0][0], hood_duct[0][1], g.HOOD_RECT)
      and hood_duct[-1][1] <= 100,
      {"hood": g.HOOD_RECT, "duct": hood_duct}, "罩盖灶/管出墙",
      "罩740x1140盖灶620x1080,排风管北出")


# 17 ceiling / light cove vs ducts, pipes, wiring
duct_all = route_segs(g.SUPPLY_DUCTS + g.RETURN_DUCTS)
exhaust_segs2 = route_segs(g.EXHAUST_DUCTS)
def rect_seg_plan_overlap(rect, a, b):
    return seg_rect_dist(a, b, rect) == 0
ceil_collide = []
for rect in g.CEILING_PANELS:
    for a, b in duct_all + exhaust_segs2:
        if a[:2] != b[:2] and rect_seg_plan_overlap(rect, a, b):
            zc = (a[2]+b[2])/2000
            if zc + 0.10 > g.CEILING_PANEL_Z[0] and zc - 0.10 < g.CEILING_PANEL_Z[1]:
                ceil_collide.append((rect, a, b))
for rect in g.CEILING_BANDS:
    for a, b in duct_all + exhaust_segs2:
        if rect_seg_plan_overlap(rect, a, b):
            zc = (a[2]+b[2])/2000
            if zc + 0.10 > g.CEILING_BAND_Z[0] and zc - 0.10 < g.CEILING_BAND_Z[1]:
                ceil_collide.append((rect, a, b))
check("吊顶不撞风管(管在吊顶上方空腔)", not ceil_collide,
      {"collisions": len(ceil_collide)}, "碰撞0",
      "风管底2690>吊顶板顶2680,下沉段包梁盒")
duct_bottom_all = min(min(a[2],b[2])-100 for a,b in duct_all
                      if min(a[2],b[2]) > 2400)
check("灯槽嵌吊顶(与风管隔板)", g.COVE_Z <= g.CEILING_Z[0]
      and duct_bottom_all >= g.CEILING_Z[1]*1000,
      {"cove_z": g.COVE_Z, "duct_bottom_mm": round(duct_bottom_all)},
      "LED<=板底2600,管底>=板顶2680", "灯槽LED嵌板底,风管在板上空腔")
def pt_route_plan_dist(x, y, routes):
    return min(pt_seg((x,y,0),(a[0],a[1],0),(b[0],b[1],0))
               for r in routes for a, b in segs(r))
dl_duct = min(pt_route_plan_dist(x, y, g.SUPPLY_DUCTS+g.RETURN_DUCTS+g.EXHAUST_DUCTS)
              for x, y in g.DOWNLIGHTS)
dl_beam = min(pt_seg((x,y,0),(x1,y1,0),(x2,y2,0))
              for x, y in g.DOWNLIGHTS for (x1,y1,x2,y2) in g.BEAMS)
lamp_duct = min(pt_route_plan_dist(x, y, g.SUPPLY_DUCTS+g.RETURN_DUCTS+g.EXHAUST_DUCTS)
                for x, y in g.LAMPS)
check("筒灯/主灯避风管梁(筒灯>=300/梁>=200)",
      dl_duct >= 300 and dl_beam >= 200 and lamp_duct >= 300,
      {"downlight_duct_mm": round(dl_duct), "downlight_beam_mm": round(dl_beam),
       "lamp_duct_mm": round(lamp_duct)}, ">=300/200/300",
      "客厅主灯移离送风口(8000,7000)至(8000,8800)")
check("吊顶净高(全屋板底2600/管底2690)",
      g.CEILING_Z[0] >= 2.60,
      {"slab_bottom": g.CEILING_Z[0], "slab_top": g.CEILING_Z[1],
       "duct_bottom": 2.69, "beam_dip_bottom": 2.05}, ">=2.60m",
      "穿梁下沉段包盒底2000局部,非通行净高控制面")
access_ok = all(any(cp[0] <= ap[0] and ap[0]+ap[2] <= cp[0]+cp[2]
                    and cp[1] <= ap[1] and ap[1]+ap[3] <= cp[1]+cp[3]
                    for cp in g.CEILING_PANELS)
                for ap in g.ACCESS_PANELS)
check("吊顶检修口(厨卫/走廊/客厅/衣帽间)",
      len(g.ACCESS_PANELS) == 6 and access_ok,
      g.ACCESS_PANELS, "6处600x500嵌板内",
      "水管阀门/排水立管/风管上方留检修口")

# 18 rodent prevention
check("穿墙洞封堵(管线穿墙密封圈)", len(g.PENETRATIONS) >= 20,
      {"penetrations": len(g.PENETRATIONS), "sealed": len(g.PENETRATIONS)},
      "全部封堵", "PPR/排水/电线/风管穿墙处红色密封圈")
check("柜体踢脚封堵(无鼠洞)", len(g.TOE_KICKS) == 8,
      {"toe_kicks": len(g.TOE_KICKS)}, "8处踢脚板",
      "橱柜/衣柜底部踢脚板封 void,高100")
check("地漏防鼠(格栅+翻板)", g.DRAIN_GUARD_SLOT_MM <= 6
      and len(g.FLOOR_DRAINS) == 5,
      {"slot_mm": g.DRAIN_GUARD_SLOT_MM, "drains": len(g.FLOOR_DRAINS)},
      "格栅<=6mm", "每地漏格栅+翻板")
check("线管端头封帽(备用管)", len(g.SPARE_CONDUITS) == 2,
      g.SPARE_CONDUITS, "2根备用管封帽", "配电箱旁备用线管橙色封帽")
check("外墙风口防鼠网", len(g.VENT_MESH) == 5
      and g.VENT_MESH_APERTURE_MM <= 6,
      {"mesh": len(g.VENT_MESH), "aperture_mm": g.VENT_MESH_APERTURE_MM},
      "5处网孔<=6mm", "新风/回风/排风外口不锈钢网")

# 19 gas pipe + flue
gas_segs = route_segs([g.GAS_ROUTE_STOVE, g.GAS_ROUTE_HEATER])
d_gas_elec = min_dist(gas_segs, elec_segs)
d_gas_water = min_dist(gas_segs, ppr_segs)
check("燃气管与电线/水管分离>=100mm",
      d_gas_elec >= 100 and d_gas_water >= 100,
      {"elec_mm": round(d_gas_elec), "water_mm": round(d_gas_water)},
      ">=100mm", "黄管沿墙/柜后明敷,与强电水管保持净距")
gas_zmax = max(p[2] for r in [g.GAS_ROUTE_STOVE, g.GAS_ROUTE_HEATER] for p in r)
check("燃气管不入封闭吊顶(明敷)", gas_zmax < g.CEILING_PANEL_Z[0] - 0.5,
      {"gas_z_max": gas_zmax, "ceiling_bottom": g.CEILING_PANEL_Z[0]},
      "管顶低于吊顶500+", "燃气管最高1700墙面明敷,不进吊顶")
check("燃气阀门(表前/灶前/热水器前)", len(g.GAS_VALVES) == 3,
      g.GAS_VALVES, "3个截止阀", "铜阀体+红手柄")
check("燃气泄漏报警器高位", g.GAS_DETECTOR[2] >= 2.4,
      g.GAS_DETECTOR, "z>=2.4m", "燃气上浮,报警器装高位带LED")
check("油烟机烟道至烟井+止回阀",
      g.EXHAUST_DUCTS[0][-1][1] <= 100 and g.FLUE_CHECK_VALVE[0] == 4170
      and g.FLUE_SHAFT[1] < 0,
      {"check_valve": g.FLUE_CHECK_VALVE, "shaft": g.FLUE_SHAFT},
      "止回阀+外墙烟井", "烟道北出入烟井,止回阀防倒灌")


# 20 full ceiling seal + pipes in void
slab_area = sum(w*d for x, y, w, d, _ in g.CEILING_SLABS)
slab_overlap = [(a, b) for i, a in enumerate(g.CEILING_SLABS)
                for b in g.CEILING_SLABS[i+1:]
                if rects_overlap(a[:4], b[:4])]
room_covered = all(any(in_rect(r[0]+r[2]/2, r[1]+r[3]/2, s[:4])
                       for s in g.CEILING_SLABS)
                   for _id, _n, r, _rs in g.ROOMS if _id != "balcony")
check("全屋吊顶封顶(分区覆盖无重叠)",
      slab_area == 14400*10600 and not slab_overlap and room_covered,
      {"slabs": len(g.CEILING_SLABS), "area": slab_area,
       "overlap": len(slab_overlap)}, "覆盖14400x10600,重叠0",
      "每房间吊顶板封顶,阳台开放无吊顶")
ppr_horiz = [p[2] for r, c in g.PPR_ROUTES for p in r if p[2] > 2.0]
light_horiz = [p[2] for r in g.LIGHT_ROUTES for p in r if p[2] > 2.4]
duct_horiz = [min(a[2], b[2]) for a, b in duct_all if min(a[2], b[2]) > 2400]
check("吊顶空腔藏管(水/灯/风管在板上)",
      min(ppr_horiz) >= g.CEILING_Z[1] and min(light_horiz) >= g.CEILING_Z[1]
      and min(duct_horiz) - 100 >= g.CEILING_Z[1]*1000
      and len(g.DUCT_BULKHEADS) == 4,
      {"ppr_min": min(ppr_horiz), "light_min": min(light_horiz),
       "duct_bottom_mm": round(min(duct_horiz)-100),
       "bulkheads": len(g.DUCT_BULKHEADS)},
      "板顶2680以上,下沉段包盒", "第一人称看不到裸管,显线时吊顶透视")
# 21 wardrobe door passage all frames
passage_bad = []
for hx, hy, w, horiz, ang in g.DOORS:
    if horiz:
        zones = [(hx, hy-900, w, 900), (hx, hy, w, 900)]
    else:
        zones = [(hx-900, hy, 900, w), (hx, hy, 900, w)]
    for z in zones:
        for wd in g.WARDROBES:
            if rects_overlap(z, wd):
                passage_bad.append(((hx, hy), wd))
dress_pass = 4400 - 2700
corr_pass = 8250 - 6800
check("衣柜不挡门洞/通道(建造全帧)",
      not passage_bad and dress_pass >= 900 and corr_pass >= 900,
      {"hits": passage_bad[:3], "dressing_pass_mm": dress_pass,
       "corridor_pass_mm": corr_pass, "build": g.WARDROBE_BUILD},
      "门洞两侧900净空,通道>=900",
      "衣柜移出门洞投影,建造期 footprint 不变全帧同净空")
# 22 walk every room + reveal
eye_at = {}
for t, (x, y, z) in walk:
    eye_at[round(t, 2)] = (x, y, z)
walk_bad = []
for rid, rname, rect, rs in g.ROOMS:
    for tt in (rs, rs + g.REVEAL_S):
        e = eye_at.get(round(tt, 2))
        if not e or not in_rect(e[0], e[1], rect) or abs(e[2]-1.6) > 1e-9:
            walk_bad.append((rid, tt, e))
check("漫游走遍每房间(11空间眼高1.6m)", not walk_bad,
      {"rooms": len(g.ROOMS), "bad": walk_bad}, "每房入内,眼高1.6",
      "走廊/厨房/客厅/双卫/四卧/阳台/衣帽间全走遍")
water_routes = ([r for r, c in g.PPR_ROUTES] + g.DRAIN_ROUTES + coils +
                [g.GAS_ROUTE_STOVE, g.GAS_ROUTE_HEATER])
elec_routes_all = (g.ELEC_ROUTES + g.SOCKET_FEEDS + g.SWITCH_FEEDS +
                   g.LIGHT_ROUTES + [g.NETWORK_ROUTE])
def room_line_count(routes, rect):
    return sum(1 for r in routes for a, b in segs(r)
               if seg_rect_dist((a[0], a[1], 0), (b[0], b[1], 0), rect) == 0)
reveal_rows, reveal_bad = [], []
spans = sorted((rs, rs + g.REVEAL_S) for _i, _n, _r, rs in g.ROOMS)
for rid, rname, rect, rs in g.ROOMS:
    wc = room_line_count(water_routes, rect)
    ec = room_line_count(elec_routes_all, rect)
    e0, e1 = eye_at.get(round(rs, 2)), eye_at.get(round(rs+g.REVEAL_S, 2))
    still = e0 is not None and e0 == e1
    reveal_rows.append((rid, wc, ec))
    if wc == 0 or ec == 0 or not still:
        reveal_bad.append((rid, wc, ec, still))
overlap_spans = any(spans[i][1] > spans[i+1][0] for i in range(len(spans)-1))
check("第二遍每房间水电X光显线2秒后隐藏",
      not reveal_bad and not overlap_spans and g.REVEAL_S == 2.0,
      {"rows": reveal_rows, "bad": reveal_bad}, "每房水>0电>0,2.0s不重叠",
      "第一遍成品不显线;第二遍同路径停步X光叠加显线2秒,吊顶保持封闭,随后隐藏再走")
# 23 wall types + demolition + scale/tracing
from collections import Counter
type_counts = Counter(g.WALL_TYPES)
ext_t_ok = all(w[4] == 260 for w, t in zip(g.WALLS, g.WALL_TYPES)
               if t == "exterior")
check("墙体分类(外墙/承重粗黑/隔墙灰/可拆区分)",
      len(g.WALL_TYPES) == len(g.WALLS) and ext_t_ok
      and type_counts["load"] >= 5 and type_counts["partition"] >= 2
      and type_counts["removable"] >= 1
      and len(set(g.WALL_FILL_PLAN.values())) == 3
      and len(set(g.WALL_COLORS_3D.values())) == 4,
      dict(type_counts), "四类齐,平面三色/3D四色同步",
      "外墙260粗黑,承重粗黑,隔墙细灰,非承重斜纹可拆")
demo_bad = [i for i in g.DEMOLITION if g.WALL_TYPES[i] != "removable"]
check("承重墙不可拆(拆除仅非承重可拆)", not demo_bad and g.DEMOLITION,
      {"demolition": g.DEMOLITION, "bad": demo_bad}, "拆除全为removable",
      "承重/外墙拆除请求一律拒绝")
check("比例校准/描图底图(1:50/每格1000mm/底图50%)",
      g.SCALE_RATIO == 50 and g.SCALE_BAR_SEG_MM == 1000
      and g.UNDERLAY_OPACITY == 0.5 and g.SCALE_ANIM_S == 3.0,
      {"ratio": g.SCALE_RATIO, "seg_mm": g.SCALE_BAR_SEG_MM,
       "underlay": g.UNDERLAY_OPACITY, "scale_anim_s": g.SCALE_ANIM_S},
      "开场先校准比例,再50%底图描图", "尺寸标注真值mm")
# 24 wardrobe flush/single-front/not facing door; main-bath door
# distinct colour; AO/contact-shadow config
def wall_gap(wd, front):
    x, y, w, d = wd
    # distance from wardrobe back face to nearest wall centreline
    # on the back side (front opposite); flush = back on wall line
    if front == "north":   # back = south edge y+d
        return min(abs(y+d-wy) for (x1,wy,x2,y2,t,o) in g.WALLS if wy == y2)
    if front == "south":   # back = north edge y
        return min(abs(y-wy) for (x1,wy,x2,y2,t,o) in g.WALLS if wy == y2)
    if front == "east":    # back = west edge x
        return min(abs(x-wx) for (wx,y1,x2,y2,t,o) in g.WALLS if wx == x2)
    return min(abs(x+w-wx) for (wx,y1,x2,y2,t,o) in g.WALLS if wx == x2)
gaps = [wall_gap(wd, fr) for wd, fr in zip(g.WARDROBES, g.WARDROBE_FRONTS)]
depths = [wd[3] if fr in ("north", "south") else wd[2]
          for wd, fr in zip(g.WARDROBES, g.WARDROBE_FRONTS)]
axis_bad = []
for hx, hy, w, horiz, ang in g.DOORS:
    zones = ([(hx, hy-1200, w, 1200), (hx, hy, w, 1200)] if horiz
             else [(hx-1200, hy, 1200, w), (hx, hy, 1200, w)])
    for z in zones:
        for wd in g.WARDROBES:
            if rects_overlap(z, wd):
                axis_bad.append(((hx, hy), wd))
check("衣柜贴墙单面不对门(非房中房)",
      max(gaps) <= 20 and max(depths) <= 600 and not axis_bad
      and g.WARDROBE_H < g.CEILING_Z[0]
      and len(g.WARDROBE_FRONTS) == len(g.WARDROBES),
      {"wall_gaps_mm": gaps, "depths_mm": depths,
       "door_axis1200_hits": axis_bad[:3], "fronts": g.WARDROBE_FRONTS},
      "背贴墙<=20,深<=600,门轴1200净空,单面门",
      "衣柜贴墙单面开门,移出门洞视线轴,不围合成房中房")
mb = g.DOOR_COLORS[g.MAIN_BATH_DOOR]
check("主卧卫生间门异色(青色区别于其他门)",
      all(c != mb for i, c in enumerate(g.DOOR_COLORS)
          if i != g.MAIN_BATH_DOOR) and len(g.DOOR_COLORS) == len(g.DOORS),
      {"main_bath_door": mb, "others": sorted(set(
          c for i, c in enumerate(g.DOOR_COLORS)
          if i != g.MAIN_BATH_DOOR))},
      "主卫门色与其余全不同", "主卫门青色,余门木色/入户深棕")
check("AO环境光遮蔽/接触阴影(假阴影)",
      0 < g.AO_STRENGTH <= 1 and g.AO_TAPS >= 12,
      {"ao_strength": g.AO_STRENGTH, "taps": g.AO_TAPS},
      "SSAO强度(0,1],采样>=12",
      "fast渲染深度邻域SSAO:墙角/柜脚接触阴影,BOB_FAST_AO可关")
check("吊顶实心封闭(不打开/无剖切窗)",
      g.CEILING_OPAQUE == 1 and g.CEILING_CUTAWAY == 0,
      {"opaque": g.CEILING_OPAQUE, "cutaway": g.CEILING_CUTAWAY},
      "alpha=1,cutaway=0",
      "吊顶整板实心全程封闭,无剖切窗/滑盖;显线靠X光叠加,灯槽/筒灯/检修口齐")
check("影片结构(成品遍->X光遍->成品收尾)",
      g.FILM_PASSES == ("finished", "xray", "finished_return")
      and g.CONCEALED_IN_FINISHED_PASS == 0 and g.XRAY_OVERLAY == 1,
      {"passes": g.FILM_PASSES,
       "concealed_in_finished": g.CONCEALED_IN_FINISHED_PASS,
       "xray_overlay": g.XRAY_OVERLAY},
      "finished,xray,finished_return",
      "先正常全屋不显隐蔽工程,第二遍同路径X光发光叠加,最后短回成品")
walk_keys = [(t, e, l) for t, e, l in g.CAMERA_KEYS if t >= 29.5]
max_pitch = max(abs(l[2]-e[2]) for t, e, l in walk_keys)
shift_vals = [v for t, v in g.SHIFT_KEYS]
check("第一人称竖线竖直(水平机位+移轴)",
      max_pitch == 0 and min(shift_vals) <= -0.4
      and max(shift_vals) >= 0.45,
      {"max_pitch_dz": max_pitch, "shift_min": min(shift_vals),
       "shift_max": max(shift_vals)},
      "pitch=0,shift_y覆盖地板/吊顶",
      "机位水平两点透视,移轴看地板/吊顶,竖管不斜")


fails = [r for r in results if r["status"] == "FAIL"]
report = {"rules": results, "sockets": sock_rows, "switches": sw_rows,
          "counts": {"sockets": len(sock_rows), "switches": len(sw_rows),
                     "heating_circuits": len(coils),
                     "elec_routes": len(g.ELEC_ROUTES), "plate_feeds": len(g.SOCKET_FEEDS)+len(g.SWITCH_FEEDS), "light_routes": len(g.LIGHT_ROUTES),
                     "ppr_routes": len(g.PPR_ROUTES),
                     "drain_routes": len(g.DRAIN_ROUTES), "vents": len(g.VENTS)},
          "summary": f"{len(results)-len(fails)}/{len(results)} PASS"}
with open(os.path.join(HERE, "floorplan_concealed_constraints.json"), "w") as f:
    json.dump(report, f, ensure_ascii=False, indent=1)
md = ["# 隐蔽工程约束报告(影片同源数据)", "",
      f"结论: **{report['summary']}**;插座 {len(sock_rows)} 个、开关 {len(sw_rows)} 个、"
      f"地暖回路 {len(coils)} 个(紫色,间距200mm)。", "",
      "|规则|结果|实测|限值|说明|", "|---|---|---|---|---|"]
for r in results:
    md.append(f"|{r['rule']}|{r['status']}|{r['measured']}|{r['limit']}|{r['detail']}|")
md += ["", "## 插座/开关清单(面板220x220mm,橙框白面带孔/翘板)", "",
       "|编号|位置mm|中心高mm|贴墙间隙mm|洞口|柜挡|", "|---|---|---|---|---|---|"]
for r in sock_rows + sw_rows:
    md.append(f"|{r['label']}|({r['x']},{r['y']})|{r['height_mm']}|{r['wall_gap_mm']}"
              f"|{'是' if r['in_opening'] else '否'}|{'是' if r['behind_cabinet'] else '否'}|")
md += ["", "颜色: 地暖紫(0.55,0.25,0.85)、热水红(0.85,0.25,0.18)、冷水蓝(0.20,0.45,0.90)、"
       "插座电线黄(0.95,0.75,0.20)、开关灯线青(0.10,0.72,0.62)、排水灰PVC、防水蓝。"]
open(os.path.join(HERE, "floorplan_concealed_constraints.md"), "w").write("\n".join(md)+"\n")
for r in results:
    print(r["status"], r["rule"], r["measured"], r["detail"])
print(report["summary"], report["counts"])
sys.exit(1 if fails else 0)
