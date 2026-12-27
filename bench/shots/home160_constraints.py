#!/usr/bin/env python3
"""Round28 极速约束求解档 (fast tier) for home160.

Projection solver, not a general CSP: spatial checks + minimal-translation
fixes, dirty-set incremental re-solve. Constraints:
  socket_wall      sockets snapped to wall face, clear of furniture/door arcs
  pipe_crossing    water/drain/electric/heating plan crossings need height
                   separation (bridge) or heating keep-out trim around pipes
  furniture_wall   anchored furniture gap to wall <= 20mm
  furniture_overlap AABB non-overlap
  door_swing       swing sector + 900mm clear zone free of furniture
  passage          opening width >= 800mm, clear zones (above) = passage
  opening_wall     doors/windows sit in a wall segment, inside its span and
                   height, margins kept; wall pieces = boolean difference
  room_access      every room reachable through openings (auto cased opening)
  heating_cabinet  floor-heating coils keep out of fixed-cabinet footprints
                   (13.06): serpentine re-spaced in front of anchored cabinets
"""
import copy, json, math, time
from dataclasses import dataclass, field

WALL_T = 0.18          # wall thickness
WALL_H = 3.0            # 层高 (表A 4.1.2 >=3000)
FLOOR_BUILDUP = 0.08    # 地暖+找平+饰面完成面标高
ROOMS = [("客厅",0,0,6.4,5.2),("餐厅",0,5.2,4.2,7.6),("厨房",0,7.6,4.2,10),
 ("玄关",4.2,5.2,6.4,7.6),("卫生间",4.2,7.6,6.4,10),("主卧",10.4,5.6,16,10),
 ("次卧",10.4,0,16,3.4),("儿童房",6.4,0,10.4,3.4),("书房",6.4,3.4,10.4,6.4),
 ("主卫",10.4,3.4,13.0,5.6),("阳台",13.0,3.4,16,5.6),("走廊",6.4,6.4,10.4,10)]
# 吊顶下表面标高分区: 卧室起居净高 2730-80=2650>=2600, 厨卫 2480-80=2400>=2200,
# 其余同卧室起居; 卧室起居无低区 (低区面积占比 0 <= 1/3)
CEILING_UNDERSIDE_Z = {n: (2.48 if n in ("厨房","卫生间","主卫") else 2.73)
                       for n, *_ in ROOMS}
LIVING_ROOMS = ("客厅","餐厅","主卧","次卧","儿童房","书房")
WET_ROOMS = ("厨房","卫生间","主卫")
def ceiling_net_mm(room):
    return round((CEILING_UNDERSIDE_Z[room]-FLOOR_BUILDUP)*1000)
def drain_slopes_pct(routes=None):
    """每段重力排水坡度% (管中心线; 等径段管底坡度相同)."""
    out=[]
    for sys_,rad,pts in (routes or ORIG_ROUTES):
        if sys_!="drain": continue
        for a,b in zip(pts,pts[1:]):
            out.append(round((a[2]-b[2])/math.hypot(b[0]-a[0],b[1]-a[1])*100,2))
    return out
# architectural wall segments (full, before boolean openings): id,x0,y0,x1,y1
WALLS = [("S",0,0,16,0),("N",0,10,16,10),("W",0,0,0,10),("E",16,0,16,10),
 ("x6.4",6.4,0,6.4,10),("x10.4",10.4,0,10.4,10),("y5.2a",0,5.2,4.2,5.2),
 ("y5.2b",4.2,5.2,6.4,5.2),("y7.6",0,7.6,6.4,7.6),("x4.2",4.2,5.2,4.2,10),
 ("y3.4",6.4,3.4,16,3.4),("y6.4",6.4,6.4,10.4,6.4),("y5.6",10.4,5.6,16,5.6),
 ("x13",13.0,3.4,13.0,5.6)]
WALL = {w[0]: w for w in WALLS}
# original round27 wall pieces (door gaps only where drawn) for before-count
ORIG_WALL_PIECES = [(0,0,16,0,1.0),(16,0,16,10,WALL_H),(16,10,0,10,WALL_H),(0,10,0,0,WALL_H),
 (6.4,0,6.4,2.0,WALL_H),(6.4,3.0,6.4,10,WALL_H),(10.4,0,10.4,4.0,WALL_H),(10.4,5.0,10.4,10,WALL_H),
 (0,5.2,4.2,5.2,WALL_H),(4.2,5.2,4.2,10,WALL_H),(0,7.6,6.4,7.6,WALL_H),(6.4,3.4,16,3.4,WALL_H),
 (6.4,6.4,9.0,6.4,WALL_H),(9.8,6.4,10.4,6.4,WALL_H),(10.4,5.6,16,5.6,WALL_H),(13.0,3.4,13.0,5.6,WALL_H)]

@dataclass
class Opening:
    kind: str; wall: str; at: float; w: float; h: float; sill: float = 0.0
    swing: int = 1; auto: bool = False
    @property
    def is_door(self): return self.kind in ("security","interior","frosted","cased","sliding_door")
    def centre(self):
        _,x0,y0,x1,y1 = WALL[self.wall]
        L = math.hypot(x1-x0,y1-y0); ux,uy = (x1-x0)/L,(y1-y0)/L
        return (x0+ux*self.at, y0+uy*self.at, ux, uy)

# at = centre distance along wall from its start point
ORIG_OPENINGS = [
 Opening("floor","S",3.2,3.6,2.6,0.05), Opening("casement","S",8.4,1.8,1.5,0.9),
 Opening("bay","S",13.2,2.4,1.6,0.55), Opening("sliding_door","y5.6",4.1,2.2,2.2,0.1),
 Opening("folding","N",2.1,2.6,1.5,0.9), Opening("casement","N",13.2,2.2,1.6,0.85),
 Opening("sliding","N",8.4,1.8,1.4,0.95),
 Opening("security","y5.2b",1.1,1.05,2.15), Opening("interior","x6.4",2.5,0.95,2.1),
 Opening("interior","x10.4",4.5,0.95,2.1), Opening("interior","x10.4",7.5,0.95,2.1),
 Opening("frosted","y7.6",5.3,0.8,2.05), Opening("frosted","y5.6",1.3,0.8,2.05),
]
ORIG_SOCKETS = [(1,0.15),(5.5,0.15),(0.15,4),(6.25,4.5),(10.55,2),(15.85,2),
 (15.85,8),(10.55,8),(2,9.85),(8.4,9.85),(13,5.75),(7,3.55)]
# name,sx,sy,sz,x,y,color,anchor wall id or None (snap that side to wall face)
ORIG_FURN = [
 ("sofa",2.6,1.0,0.75,3.2,1.2,(0.35,0.45,0.60),None),
 ("coffee",1.4,0.7,0.4,3.2,2.6,(0.55,0.40,0.25),None),
 ("tv",2.2,0.08,1.3,3.2,5.05,(0.12,0.12,0.14),"y5.2a"),
 ("dining",1.6,0.95,0.75,2.1,6.4,(0.55,0.40,0.25),None),
 ("counter",3.6,0.65,0.9,2.1,9.6,(0.85,0.87,0.88),"N"),
 ("fridge",0.9,0.65,1.8,0.6,8.2,(0.75,0.78,0.80),"W"),
 ("bed_main",1.8,2.1,0.55,13.2,8.2,(0.85,0.80,0.75),None),
 ("ward_main",2.4,0.6,2.3,13.2,9.65,(0.55,0.40,0.25),"N"),
 ("bed_2",1.6,2.0,0.55,13.2,1.7,(0.80,0.82,0.78),None),
 ("ward_2",2.0,0.6,2.3,13.2,3.05,(0.55,0.40,0.25),"y3.4"),
 ("bed_child",1.2,1.9,0.5,8.4,1.6,(0.70,0.80,0.95),None),
 ("desk",1.4,0.6,0.75,8.4,5.9,(0.55,0.40,0.25),"y6.4"),
 ("toilet",0.6,0.6,0.45,5.3,8.6,(0.95,0.95,0.95),None),
 ("tub",1.7,0.75,0.55,11.7,4.9,(0.92,0.95,0.97),None),
 ("bench",1.8,0.7,0.45,14.5,4.5,(0.45,0.65,0.45),None),
 ("shoe",0.8,0.35,1.6,5.4,6.4,(0.55,0.40,0.25),"x6.4"),
 ("upper_kitchen",3.6,0.35,0.8,2.1,9.7,(0.85,0.87,0.88),"N"),
]
CABINETS={"ward_main":("hinged",0.60,0.0),"ward_2":("sliding",0.15,0.0),
 "counter":("hinged+drawer",0.60,0.0),"shoe":("hinged",0.45,0.0),
 "upper_kitchen":("wall_hung",0.45,1.5)}
# routes: system, radius, [(x,y,z)...]; drain z=管中心标高, 全段坡度>=1%
ORIG_ROUTES = [
 ("water",0.035,[(5.3,9.8,0.25),(5.3,8.8,0.25),(2.0,8.8,0.25),(2.0,9.3,0.9)]),
 ("water",0.035,[(5.3,9.8,0.35),(5.3,8.6,0.35),(11.7,8.6,0.35),(11.7,4.6,0.35)]),
 ("drain",0.055,[(2.0,9.3,0.14),(5.0,9.5,0.09),(5.3,9.9,0.02)]),  # 坡度1.66%/14%
 ("drain",0.055,[(11.7,4.6,0.17),(11.7,9.5,0.105),(5.3,9.9,0.02)]),  # 坡度1.33%/1.33%
 ("electric",0.02,[(0.3,2.6,2.75),(15.7,2.6,2.75)]),
 ("electric",0.02,[(0.3,6.4,2.75),(15.7,6.4,2.75)]),
 ("electric",0.02,[(0.3,8.8,2.75),(15.7,8.8,2.75)]),
 ("electric",0.02,[(3.2,0.3,2.75),(3.2,9.7,2.75)]),
 ("electric",0.02,[(8.4,0.3,2.75),(8.4,9.7,2.75)]),
 ("electric",0.02,[(13.2,0.3,2.75),(13.2,9.7,2.75)]),
]

FIXED_CABINETS = [n for n in CABINETS if n != "upper_kitchen"]  # wall-hung: floor free
HEATING_CLEAR = 0.10      # coil centreline clearance from fixed-cabinet face
HEATING_SPACING = 0.45    # nominal serpentine spacing; re-spaced rooms stay <= this

def heating_runs(furn=None):
    """Serpentine per room as axis-aligned segments [(x0,y0,x1,y1,z)].

    furn=None reproduces the round27 layout (coils under fixed cabinets,
    13.06 FAIL). With the solved furniture list, each room's heating field
    is pulled back to HEATING_CLEAR in front of any anchored fixed cabinet
    occupying a room edge (counter/ward_main/ward_2 on a horizontal wall,
    shoe on a vertical wall) and the same number of runs is re-spaced evenly
    over the remaining field, so the coil stays one continuous serpentine
    with spacing <= HEATING_SPACING instead of being clipped at the cabinet.
    """
    segs = []
    for name,x0,y0,x1,y1 in ROOMS:
        if name in ("卫生间","主卫","阳台"): continue
        xa,xb,ya,yb = x0+0.35,x1-0.35,y0+0.35,y1-0.35
        if furn:
            for f in furn:
                if f[0] not in FIXED_CABINETS: continue
                b = aabb(f)
                ex = (b[0]-HEATING_CLEAR,b[1]-HEATING_CLEAR,
                      b[2]+HEATING_CLEAR,b[3]+HEATING_CLEAR)
                if not overlap((x0,y0,x1,y1),ex): continue
                # cabinet anchored on a room edge -> shrink field to its front
                if ex[3] >= y1-0.01 and ex[1] > y0: yb = min(yb,ex[1])
                if ex[1] <= y0+0.01 and ex[3] < y1: ya = max(ya,ex[3])
                if ex[2] >= x1-0.01 and ex[0] > x0: xb = min(xb,ex[0])
                if ex[0] <= x0+0.01 and ex[2] < x1: xa = max(xa,ex[2])
        ys=[]; y=y0+0.35
        while y < y1-0.25: ys.append(y); y+=HEATING_SPACING
        if ys and (yb < ys[-1]-1e-9 or ya > ys[0]+1e-9):
            lo,hi = max(ya,ys[0]) if ya > ys[0] else ys[0], min(yb,ys[-1])
            if len(ys) > 1 and hi > lo:
                ys = [lo+(hi-lo)*i/(len(ys)-1) for i in range(len(ys))]
        pts=[]; flip=False
        for y in ys:
            a,b = (xa,xb) if not flip else (xb,xa)
            pts += [(a,y),(b,y)]; flip=not flip
        for a,b in zip(pts,pts[1:]): segs.append((a[0],a[1],b[0],b[1],0.06))
    return segs

def initial_state():
    return {"sockets":[list(s) for s in ORIG_SOCKETS],
            "furn":[list(f) for f in ORIG_FURN],
            "openings":copy.deepcopy(ORIG_OPENINGS),
            "routes":copy.deepcopy(ORIG_ROUTES),
            "heating":heating_runs(), "bridges":[], "actions":[]}

# ---------- geometry helpers ----------
def seg_cross(a,b,c,d):
    def cr(o,p,q): return (p[0]-o[0])*(q[1]-o[1])-(p[1]-o[1])*(q[0]-o[0])
    d1,d2,d3,d4 = cr(c,d,a),cr(c,d,b),cr(a,b,c),cr(a,b,d)
    if ((d1>0)!=(d2>0)) and ((d3>0)!=(d4>0)):
        t = d1/(d1-d2); return (a[0]+t*(b[0]-a[0]), a[1]+t*(b[1]-a[1]), t)
    return None
def pt_seg_dist(p,a,b):
    vx,vy = b[0]-a[0],b[1]-a[1]; L2 = vx*vx+vy*vy
    t = 0 if L2==0 else max(0,min(1,((p[0]-a[0])*vx+(p[1]-a[1])*vy)/L2))
    return math.hypot(p[0]-(a[0]+t*vx), p[1]-(a[1]+t*vy)), t
def aabb(f): return (f[4]-f[1]/2, f[5]-f[2]/2, f[4]+f[1]/2, f[5]+f[2]/2)
def overlap(a,b):
    ox = min(a[2],b[2])-max(a[0],b[0]); oy = min(a[3],b[3])-max(a[1],b[1])
    return (ox,oy) if ox>1e-9 and oy>1e-9 else None
def route_segs(routes):
    out=[]
    for ri,(sys_,rad,pts) in enumerate(routes):
        for a,b in zip(pts,pts[1:]): out.append((ri,sys_,rad,a,b))
    return out

# ---------- evaluation ----------
def evaluate(st, original_walls=False, only=None):
    v = []
    # opening_wall
    for o in st["openings"]:
        _,x0,y0,x1,y1 = WALL[o.wall]; L = math.hypot(x1-x0,y1-y0)
        if o.at-o.w/2 < 0.10 or o.at+o.w/2 > L-0.10:
            v.append(("opening_wall",f"{o.kind}@{o.wall} 超出墙段/边距不足"))
        if o.sill+o.h > WALL_H-0.05:
            v.append(("opening_wall",f"{o.kind}@{o.wall} 超出墙高"))
        if o.is_door and o.w < 0.80:
            v.append(("passage",f"{o.kind}@{o.wall} 洞口宽{o.w}<0.80"))
        if original_walls:
            cx,cy,ux,uy = o.centre(); ok=False
            for px0,py0,px1,py1,ph in ORIG_WALL_PIECES:
                dist,t = pt_seg_dist((cx,cy),(px0,py0),(px1,py1))
                if dist < WALL_T/2 and o.sill+o.h <= ph+1e-9:
                    # wall piece must contain a gap (door) or be cut (window):
                    # round27 pieces had gaps only at x6.4/2.5, x10.4/4.5, y6.4
                    gap = (abs(cx-6.4)<0.1 and abs(cy-2.5)<0.6) or \
                          (abs(cx-10.4)<0.1 and abs(cy-4.5)<0.6)
                    ok = gap or not o.is_door and ph>=o.sill+o.h and False
                    # windows: no boolean cut existed at all in round27
                    ok = gap
                    break
            if not ok:
                v.append(("opening_wall",f"{o.kind}@{o.wall}({cx:.1f},{cy:.1f}) 无对应墙体洞口(浮空/穿墙/超高)"))
    # opening-opening overlap on same wall
    for i,a in enumerate(st["openings"]):
        for b in st["openings"][i+1:]:
            if a.wall==b.wall and abs(a.at-b.at) < (a.w+b.w)/2+0.1:
                v.append(("opening_wall",f"{a.kind}/{b.kind}@{a.wall} 洞口重叠"))
    # room access graph
    def room_at(x,y):
        for n,x0,y0,x1,y1 in ROOMS:
            if x0-0.01<=x<=x1+0.01 and y0-0.01<=y<=y1+0.01: return n
        return None
    adj={n:set() for n, *_ in ROOMS}
    for o in st["openings"]:
        if not o.is_door: continue
        cx,cy,ux,uy=o.centre(); nx,ny=-uy,ux
        r1,r2=room_at(cx+nx*0.3,cy+ny*0.3),room_at(cx-nx*0.3,cy-ny*0.3)
        if r1 and r2 and r1!=r2: adj[r1].add(r2); adj[r2].add(r1)
    seen={"玄关"}; stack=["玄关"]
    while stack:
        for m in adj[stack.pop()]:
            if m not in seen: seen.add(m); stack.append(m)
    for n,*_ in ROOMS:
        if n not in seen: v.append(("room_access",f"{n} 无门洞通达"))
    # sockets
    for i,sock in enumerate(st["sockets"]):
        x,y=sock[0],sock[1]
        best=min(pt_seg_dist((x,y),(w[1],w[2]),(w[3],w[4]))[0] for w in WALLS)
        gap = best - WALL_T/2 - 0.025
        if gap > 0.01: v.append(("socket_wall",f"socket{i}({x},{y}) 离墙面{gap*1000:.0f}mm"))
        sz=sock[3] if len(sock)>3 else 0.3
        for f in st["furn"]:
            a=aabb(f); fz=CABINETS.get(f[0],(None,0,0))[2]
            if fz<=sz<f[3]+fz and a[0]-0.02<x<a[2]+0.02 and a[1]-0.02<y<a[3]+0.02:
                v.append(("socket_wall",f"socket{i} 被{f[0]}遮挡"))
    # furniture
    for f in st["furn"]:
        if f[7]:
            _,x0,y0,x1,y1=WALL[f[7]]; a=aabb(f)
            if x0==x1: gap=abs(a[0]-x0) if f[4]>x0 else abs(x0-a[2])
            else: gap=abs(a[1]-y0) if f[5]>y0 else abs(y0-a[3])
            gap-=WALL_T/2
            if gap>0.02: v.append(("furniture_wall",f"{f[0]} 离墙{gap*1000:.0f}mm"))
    for i,a in enumerate(st["furn"]):
        for b in st["furn"][i+1:]:
            za=CABINETS.get(a[0],(None,0,0))[2]; zb=CABINETS.get(b[0],(None,0,0))[2]
            if za+a[3]<=zb or zb+b[3]<=za: continue
            if overlap(aabb(a),aabb(b)):
                v.append(("furniture_overlap",f"{a[0]}x{b[0]}"))
    # door swing sector + clear zone
    for o in st["openings"]:
        if not o.is_door or o.kind in ("cased","sliding_door"): continue
        cx,cy,ux,uy=o.centre(); nx,ny=-uy*o.swing,ux*o.swing
        hx,hy=cx-ux*o.w/2,cy-uy*o.w/2  # hinge
        for f in st["furn"]:
            a=aabb(f)
            # clear zone: rectangle w x 0.9 both sides
            for s in (1,-1):
                zx=[cx+ux*o.w/2+nx*s*0.9, cx-ux*o.w/2+nx*s*0.9, cx+ux*o.w/2, cx-ux*o.w/2]
                zy=[cy+uy*o.w/2+ny*s*0.9, cy-uy*o.w/2+ny*s*0.9, cy+uy*o.w/2, cy-uy*o.w/2]
                if overlap(a,(min(zx),min(zy),max(zx),max(zy))):
                    v.append(("passage",f"{f[0]} 侵入门{o.kind}@{o.wall} 900mm净空区")); break
            # swing sector: sample furniture corners/centre vs hinge radius+quadrant
            for px,py in [(a[0],a[1]),(a[0],a[3]),(a[2],a[1]),(a[2],a[3]),(f[4],f[5])]:
                dx,dy=px-hx,py-hy
                if math.hypot(dx,dy)<o.w and dx*ux+dy*uy>-0.02 and dx*nx+dy*ny>-0.02:
                    v.append(("door_swing",f"{f[0]} 在{o.kind}@{o.wall} 开启扇区内")); break
    # cabinets:贴墙/不悬空/不穿墙/门开启预留
    for f in st["furn"]:
        if f[0] not in CABINETS: continue
        door_type,clear,z0=CABINETS[f[0]]; a=aabb(f)
        if not f[7]:
            v.append(("cabinet_wall",f"{f[0]} 无靠墙锚定"))
        else:
            _,x0,y0,x1,y1=WALL[f[7]]
            if x0==x1: gap=(a[0]-x0 if f[4]>x0 else x0-a[2])-WALL_T/2
            else: gap=(a[1]-y0 if f[5]>y0 else y0-a[3])-WALL_T/2
            if gap>0.02: v.append(("cabinet_wall",f"{f[0]} 离墙{gap*1000:.0f}mm 悬空/未贴墙"))
            if gap<-0.005: v.append(("cabinet_wall",f"{f[0]} 穿墙{-gap*1000:.0f}mm"))
        if z0>0 and not f[7]:
            v.append(("cabinet_wall",f"{f[0]} 吊柜悬空无墙体支撑"))
        # 穿墙: AABB vs any wall segment (excluding anchor face contact)
        for wid,x0,y0,x1,y1 in WALLS:
            if wid==f[7]: continue
            wa=(min(x0,x1)-WALL_T/2,min(y0,y1)-WALL_T/2,max(x0,x1)+WALL_T/2,max(y0,y1)+WALL_T/2)
            if overlap(a,wa): v.append(("cabinet_wall",f"{f[0]} 穿墙{wid}"))
        # door clearance zone in front (away from anchor wall)
        if f[7]:
            _,x0,y0,x1,y1=WALL[f[7]]
            if x0==x1:
                zx=(a[2],a[2]+clear) if f[4]>x0 else (a[0]-clear,a[0]); zy=(a[1],a[3])
            else:
                zy=(a[3],a[3]+clear) if f[5]>y0 else (a[1]-clear,a[1]); zx=(a[0],a[2])
            for g in st["furn"]:
                if g is f or g[0]=="upper_kitchen" or f[0]=="upper_kitchen": continue
                if overlap(aabb(g),(zx[0],zy[0],zx[1],zy[1])):
                    v.append(("cabinet_door",f"{f[0]}({door_type}) 门开启{clear*1000:.0f}mm预留被{g[0]}占用"))
    # heating coils vs fixed-cabinet keep-out (13.06), one violation per cabinet
    for f in st["furn"]:
        if f[0] not in FIXED_CABINETS: continue
        b=aabb(f)
        if any(min(hx0,hx1)<b[2] and max(hx0,hx1)>b[0] and
               min(hy0,hy1)<b[3] and max(hy0,hy1)>b[1]
               for hx0,hy0,hx1,hy1,hz in st["heating"]):
            v.append(("heating_cabinet",f"盘管进入固定柜体{f[0]}下方禁铺区"))
    if only and "pipe_crossing" not in only: return v
    # pipe crossings
    segs=route_segs(st["routes"])
    for i,(ri,si,rad_i,a,b) in enumerate(segs):
        for rj,sj,rad_j,c,d in segs[i+1:]:
            if ri==rj: continue
            if max(a[0],b[0])<min(c[0],d[0]) or max(c[0],d[0])<min(a[0],b[0]) or \
               max(a[1],b[1])<min(c[1],d[1]) or max(c[1],d[1])<min(a[1],b[1]): continue
            hit=seg_cross(a,b,c,d)
            if not hit: continue
            x,y,t=hit
            if math.hypot(x-5.3,y-9.85)<0.25: continue  # manifold junction
            za=a[2]+t*(b[2]-a[2]); _,tc=pt_seg_dist((x,y),c,d); zc=c[2]+tc*(d[2]-c[2])
            if abs(za-zc) < rad_i+rad_j+0.03:
                v.append(("pipe_crossing",f"{si}x{sj}@({x:.1f},{y:.1f}) 高差{abs(za-zc)*1000:.0f}mm"))
    for hx0,hy0,hx1,hy1,hz in st["heating"]:
        for ri,sys_,rad,a,b in segs:
            if sys_=="electric": continue
            if max(hx0,hx1)<min(a[0],b[0]) or max(a[0],b[0])<min(hx0,hx1) or \
               max(hy0,hy1)<min(a[1],b[1]) or max(a[1],b[1])<min(hy0,hy1): continue
            hit=seg_cross((hx0,hy0),(hx1,hy1),a,b)
            if hit and abs(hz-(a[2]+hit[2]*(b[2]-a[2]))) < 0.028+rad+0.03:
                v.append(("pipe_crossing",f"heatingx{sys_}@({hit[0]:.1f},{hit[1]:.1f})"))
    return v

# ---------- solver fixes ----------
def wall_pieces(st):
    """Boolean difference: wall segment minus openings -> boxes.
    Returns [(cx,cy,sx,sy,z0,height)] in plan coords."""
    pieces=[]
    for wid,x0,y0,x1,y1 in WALLS:
        L=math.hypot(x1-x0,y1-y0); ux,uy=(x1-x0)/L,(y1-y0)/L
        ops=sorted([o for o in st["openings"] if o.wall==wid],key=lambda o:o.at)
        spans=[]; cur=0.0
        for o in ops:
            spans.append((cur,o.at-o.w/2,0,WALL_H))
            if o.sill>0: spans.append((o.at-o.w/2,o.at+o.w/2,0,o.sill))
            if o.sill+o.h<WALL_H: spans.append((o.at-o.w/2,o.at+o.w/2,o.sill+o.h,WALL_H))
            cur=o.at+o.w/2
        spans.append((cur,L,0,WALL_H))
        for a,b,z0,z1 in spans:
            if b-a<0.01 or z1-z0<0.01: continue
            mx,my=x0+ux*(a+b)/2,y0+uy*(a+b)/2
            sx=max(abs(ux)*(b-a),WALL_T); sy=max(abs(uy)*(b-a),WALL_T)
            pieces.append((mx,my,sx,sy,z0,z1-z0))
    return pieces

def solve(st, changed=None):
    """changed=None full solve; else set of ids like {'socket3','tub'} for
    incremental re-solve of only the affected categories."""
    t0=time.perf_counter(); acts=st["actions"]
    def want(cat_ids):
        return changed is None or bool(changed & cat_ids)
    # 1 room access: auto cased opening to an already-reachable neighbour
    if want({"openings"}):
        def room_at(x,y):
            for n,x0,y0,x1,y1 in ROOMS:
                if x0-0.01<=x<=x1+0.01 and y0-0.01<=y<=y1+0.01: return n
            return None
        for _ in range(10):
            iso=[d.split()[0] for c,d in evaluate(st) if c=="room_access"]
            if not iso: break
            seen={n for n,*_ in ROOMS if n not in iso}
            added=False
            for name in iso:
                for wid,x0,y0,x1,y1 in WALLS:
                    L=math.hypot(x1-x0,y1-y0); ux,uy=(x1-x0)/L,(y1-y0)/L; nx,ny=-uy,ux
                    at=0.8
                    while at<=L-0.8 and not added:
                        cx,cy=x0+ux*at,y0+uy*at
                        r1,r2=room_at(cx+nx*0.3,cy+ny*0.3),room_at(cx-nx*0.3,cy-ny*0.3)
                        if {r1,r2}=={name} or name not in (r1,r2): at+=0.4; continue
                        other=r2 if r1==name else r1
                        if other not in seen: at+=0.4; continue
                        if any(o.wall==wid and abs(o.at-at)<(o.w+1.0)/2+0.1 for o in st["openings"]):
                            at+=0.4; continue
                        st["openings"].append(Opening("cased",wid,round(at,2),1.0,2.1,0,auto=True))
                        acts.append(f"room_access: {name} 自动加垭口 {wid}@{at:.1f} 宽1.0 通{other}")
                        added=True
                    if added: break
                if added: break
            if not added: break
    # 2 openings clamp into wall span
    if want({"openings"}):
        for o in st["openings"]:
            _,x0,y0,x1,y1=WALL[o.wall]; L=math.hypot(x1-x0,y1-y0)
            na=max(0.10+o.w/2,min(L-0.10-o.w/2,o.at))
            if na!=o.at: acts.append(f"opening_wall: {o.kind}@{o.wall} 沿墙 {o.at:.2f}->{na:.2f}"); o.at=na
            if o.sill+o.h>WALL_H-0.05: o.h=WALL_H-0.05-o.sill
    # 3 furniture wall snap + overlap projection + door clear/swing
    furn_ids={f[0] for f in st["furn"]}
    if want(furn_ids|{"openings"}):
        for f in st["furn"]:
            if changed and f[0] not in changed and "openings" not in changed: continue
            if f[7]:
                _,x0,y0,x1,y1=WALL[f[7]]
                if x0==x1: f[4]=x0+(WALL_T/2+0.01+f[1]/2)*(1 if f[4]>x0 else -1)
                else: f[5]=y0+(WALL_T/2+0.01+f[2]/2)*(1 if f[5]>y0 else -1)
        cats=("furniture_overlap","passage","door_swing","cabinet_door")
        flipped=set()
        for _ in range(30):
            viol=[(c,d) for c,d in evaluate(st,only=set(cats)) if c in cats]
            if not viol: break
            moved=False
            for o in st["openings"]:
                if o.is_door and o.kind not in ("cased","sliding_door") and id(o) not in flipped:
                    flipped.add(id(o)); o.swing*=-1
                    now=len([1 for c,d in evaluate(st,only=set(cats)) if c in cats])
                    if now<len(viol):
                        acts.append(f"door_swing: {o.kind}@{o.wall} 改开启方向"); moved=True; break
                    o.swing*=-1
            if moved: continue
            names={f[0] for f in st["furn"] if any(f[0] in d for _,d in viol)}
            if changed: names &= changed | {n for n in names if n not in
                {f[0] for f in st["furn"] if f[7]}}
            for f in st["furn"]:
                if f[0] not in names or f[0]=="upper_kitchen": continue
                ox,oy,osx,osy=f[4],f[5],f[1],f[2]
                pre=len([1 for c,d in evaluate(st,only=set(cats+("furniture_wall","cabinet_wall","socket_wall"))) if c in cats+
                         ("furniture_wall","cabinet_wall","socket_wall")])
                trials=[(dx,dy,0) for d in (0.15,0.3,0.45,0.6,0.9)
                        for dx,dy in [(d,0),(-d,0),(0,d),(0,-d)]]
                trials+=[(dx,dy,1) for dx,dy in [(0,0),(-0.6,0),(0.6,0),(0,-0.6),(0,0.6),(-0.9,0)]]
                for dx,dy,rot in trials:
                    if rot: f[1],f[2]=osy,osx
                    f[4],f[5]=ox+dx,oy+dy
                    now=len([1 for c,d in evaluate(st,only=set(cats+("furniture_wall","cabinet_wall","socket_wall"))) if c in cats+
                             ("furniture_wall","cabinet_wall","socket_wall")])
                    f[4],f[5],f[1],f[2]=ox,oy,osx,osy
                    if now<pre:
                        if rot: f[1],f[2]=osy,osx
                        f[4],f[5]=ox+dx,oy+dy
                        acts.append(f"furniture: {f[0]} 移({dx:+.2f},{dy:+.2f}){' 旋转90°' if rot else ''} 避让门/通道/柜门")
                        moved=True; break
                if moved: break
            if not moved: break
    # 4 sockets snap to nearest wall face, slide along wall if blocked
    if want({f"socket{i}" for i in range(len(st['sockets']))}|furn_ids):
        for i,s in enumerate(st["sockets"]):
            if changed and f"socket{i}" not in changed and not (changed & furn_ids): continue
            x,y=s[0],s[1]; best=None
            for wid,x0,y0,x1,y1 in WALLS:
                dist,t=pt_seg_dist((x,y),(x0,y0),(x1,y1))
                if best is None or dist<best[0]: best=(dist,wid,t)
            dist,wid,t=best; _,x0,y0,x1,y1=WALL[wid]
            L=math.hypot(x1-x0,y1-y0); ux,uy=(x1-x0)/L,(y1-y0)/L; nx,ny=-uy,ux
            px,py=x0+ux*t*L,y0+uy*t*L
            side=1 if (x-px)*nx+(y-py)*ny>=0 else -1
            off=WALL_T/2+0.025+0.005
            for slide in [0,0.3,-0.3,0.6,-0.6,0.9,-0.9]:
                cx,cy=px+ux*slide+nx*side*off, py+uy*slide+ny*side*off
                blocked=any(CABINETS.get(f[0],(None,0,0))[2]<=0.3<f[3]+CABINETS.get(f[0],(None,0,0))[2]
                            and aabb(f)[0]-0.02<cx<aabb(f)[2]+0.02
                            and aabb(f)[1]-0.02<cy<aabb(f)[3]+0.02 for f in st["furn"])
                if not blocked:
                    if abs(cx-x)>0.005 or abs(cy-y)>0.005:
                        acts.append(f"socket_wall: socket{i} ({x:.2f},{y:.2f})->({cx:.2f},{cy:.2f}) 贴{wid}墙面")
                    st["sockets"][i]=[round(cx,3),round(cy,3),wid,0.3]; break
            else:
                # behind a counter: raise to countertop socket height, still wall-snapped
                cx,cy=px+nx*side*off,py+ny*side*off
                acts.append(f"socket_wall: socket{i} 台面插座抬高至1.15m 贴{wid}墙面({cx:.2f},{cy:.2f})")
                st["sockets"][i]=[round(cx,3),round(cy,3),wid,1.15]
    # 5 pipe crossings: electric verticals bridge over horizontals;
    #    heating re-routed around fixed cabinets (13.06), then trimmed out
    #    of the water/drain keep-out corridor
    if want({"routes"}|set(FIXED_CABINETS)):
        for ri,(sys_,rad,pts) in enumerate(st["routes"]):
            if sys_=="electric" and abs(pts[0][0]-pts[1][0])<0.01 and pts[0][2]<2.84:
                st["routes"][ri]=(sys_,rad,[(x,y,2.84) for x,y,z in pts])
                st["bridges"].append((pts[0][0],2.6)); st["bridges"].append((pts[0][0],6.4))
                st["bridges"].append((pts[0][0],8.8))
                acts.append(f"pipe_crossing: 电管竖线x={pts[0][0]} 抬高2.75->2.84 跨越横线(高差90mm)")
        rerouted=heating_runs(st["furn"])
        if rerouted!=st["heating"]:
            gaps=[]
            for name,x0,y0,x1,y1 in ROOMS:
                ys=sorted({round(hy0,4) for hx0,hy0,hx1,hy1,hz in rerouted
                           if abs(hy0-hy1)<1e-9 and x0<=(hx0+hx1)/2<=x1
                           and y0<=hy0<=y1})
                gaps += [round((b-a)*1000) for a,b in zip(ys,ys[1:])]
            msg=(f"heating_cabinet: 盘管绕行固定柜体禁铺区"
                 f"({'/'.join(FIXED_CABINETS)}，柜前净距{HEATING_CLEAR*1000:.0f}mm，"
                 f"蛇形间距{min(gaps)}-{max(gaps)}mm) {len(rerouted)}段")
            if msg not in acts: acts.append(msg)
            st["heating"]=rerouted
        segs=[s for s in route_segs(st["routes"]) if s[1]!="electric"]
        new_heat=[]; trimmed=0
        for hx0,hy0,hx1,hy1,hz in st["heating"]:
            L=math.hypot(hx1-hx0,hy1-hy0); steps=max(2,int(L/0.02))
            keep=[]
            for k in range(steps+1):
                px,py=hx0+(hx1-hx0)*k/steps, hy0+(hy1-hy0)*k/steps
                keep.append(all(pt_seg_dist((px,py),a,b)[0]>=0.20 for _,_,_,a,b in segs))
            run=None
            for k in range(steps+2):
                on = k<=steps and keep[k]
                if on and run is None: run=k
                if not on and run is not None:
                    a,b=run/steps,(k-1)/steps
                    if (b-a)*L>=0.30:
                        new_heat.append((hx0+(hx1-hx0)*a,hy0+(hy1-hy0)*a,
                                         hx0+(hx1-hx0)*b,hy0+(hy1-hy0)*b,hz))
                    trimmed+=1; run=None
        if len(new_heat)!=len(st["heating"]):
            acts.append(f"pipe_crossing: 地暖盘管避让水管走廊(净距200mm) {len(st['heating'])}段->{len(new_heat)}段")
        st["heating"]=new_heat
    return time.perf_counter()-t0

def report():
    st=initial_state()
    before=evaluate(st,original_walls=True)
    dt=solve(st)
    after=evaluate(st)
    # incremental: drag sofa into coffee + pull a socket off wall, re-solve dirty only
    st2=copy.deepcopy(st); st2["actions"]=[]
    for f in st2["furn"]:
        if f[0]=="sofa": f[5]+=0.8
    st2["sockets"][0]=[1.0,0.6]
    inc_before=evaluate(st2)
    dt_inc=solve(st2,changed={"sofa","socket0"})
    inc_after=evaluate(st2)
    from collections import Counter
    rep={"tier":"极速约束 (projection, dirty-set incremental)",
      "before_total":len(before),"before_by":dict(Counter(c for c,_ in before)),
      "after_total":len(after),"after_by":dict(Counter(c for c,_ in after)),
      "after_detail":[f"{c}: {d}" for c,d in after],
      "solve_ms":round(dt*1000,1),
      "incremental":{"perturb":"sofa+0.8y, socket0离墙","before":len(inc_before),
                     "after":len(inc_after),"solve_ms":round(dt_inc*1000,1)},
      "actions":st["actions"],
      "wall_pieces":len(wall_pieces(st)),"openings":len(st["openings"]),
      "auto_openings":[f"{o.kind}@{o.wall}" for o in st["openings"] if o.auto]}
    return st,rep

if __name__=="__main__":
    st,rep=report()
    print(json.dumps(rep,ensure_ascii=False,indent=1))
    with open("home160_constraints.json","w") as fh: json.dump(rep,fh,ensure_ascii=False,indent=1)
    with open("home160_constraints.md","w") as fh:
        fh.write("# home160 极速约束求解报告 (round28)\n\n")
        fh.write(f"违反数 **{rep['before_total']} -> {rep['after_total']}**，"
                 f"全量求解 {rep['solve_ms']}ms，增量重解 {rep['incremental']['solve_ms']}ms"
                 f"（扰动 {rep['incremental']['perturb']}：{rep['incremental']['before']}->{rep['incremental']['after']}）\n\n")
        fh.write("|类别|求解前|求解后|\n|---|---|---|\n")
        for c in sorted(set(rep['before_by'])|set(rep['after_by'])):
            fh.write(f"|{c}|{rep['before_by'].get(c,0)}|{rep['after_by'].get(c,0)}|\n")
        fh.write("\n## 求解动作\n\n"+"\n".join(f"- {a}" for a in rep['actions'])+"\n")
        if rep['after_detail']:
            fh.write("\n## 残余违反\n\n"+"\n".join(f"- {d}" for d in rep['after_detail'])+"\n")
