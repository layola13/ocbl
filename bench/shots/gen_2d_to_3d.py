"""2D -> 3D bridge: HQ floorplan data -> plugin .pipe 3D scene.

Source of truth for geometry: gen_floorplan_hq.py layout (14400x10600 mm
+ south balcony 4600x1600, 4 bed / 2 living / 2 bath).  Walls carry
thickness (ext 260 / int 180 mm) and height 2.9 m; door/window openings
are cut as sill + lintel boxes; furniture 2D symbols pair with simple 3D
box models at the same footprint.  Timeline (10 s): flat plan -> walls
grow (1-4 s) -> furniture drops in (5-7 s) -> camera tilts from top
plan view to dollhouse perspective (3-9 s).
Plan coords: x east, y south (mm).  3D: X east, Y north, Z up (m).
"""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import camera2d3d as cam  # shared 2D/3D camera, no manual calibration

HERE = os.path.dirname(os.path.abspath(__file__))
CX, CY = 7200.0, 5300.0
WALL_H = 2.9

def X(x): return (x - CX) / 1000.0
def Y(y): return -(y - CY) / 1000.0

lines = []
n = [0]
def emit(s):
    n[0] += 1
    lines.append(s)

def box(name, x, y, w, d, h, z0, color, rough=0.85, grow=None, drop=None, hide=False, mat_extra=""):
    """Plan-mm rect (x,y top-left, w east, d south) -> 3D box."""
    cx, cy = X(x + w / 2), Y(y + d / 2)
    if grow:
        hz = f"{h:.3f}*{grow}"
        zz = f"{z0:.3f}*{grow}" if z0 else "0"
    elif drop:
        hz = f"{h:.3f}*{drop}"
        zz = f"{z0:.3f}*{drop}"
    else:
        hz, zz = f"{h:.3f}", f"{z0:.3f}"
    if hide:  # shrink + sink below slab (zero-height box still draws a face)
        hz = f"({hz})*(1-r(22,23))"
        zz = f"({zz})-0.5*r(22,23)"
    emit(f"{name}{n[0]} = box({w/1000:.3f},{d/1000:.3f},{hz},"
         f"at=({cx:.3f},{cy:.3f},0),z0={zz}) | "
         f"mat(color={color},roughness={rough}{mat_extra})")

WALLC = "(0.52,0.50,0.46)"
GLASS = "(0.84,0.91,0.94)"
WOOD = "(0.72,0.55,0.38)"
WHITE = "(0.96,0.96,0.94)"

def wall(x1, y1, x2, y2, t, openings=(), h=WALL_H, inside=1, wtype="partition"):
    """Axis wall centreline mm, openings=(centre_along,width,sill,top)."""
    horiz = (y1 == y2)
    a, b = (min(x1, x2), max(x1, x2)) if horiz else (min(y1, y2), max(y1, y2))
    cuts = sorted((c - w / 2, c + w / 2, sill, top) for c, w, sill, top in openings)
    segs, cur = [], a
    for s, e, sill, top in cuts:
        if s > cur: segs.append((cur, s, 0.0, h))
        if sill > 0: segs.append((s, e, 0.0, sill))
        if top < h: segs.append((s, e, top, h))
        cur = max(cur, e)
    if cur < b: segs.append((cur, b, 0.0, h))
    for s, e, z0, z1 in segs:
        if e - s < 10 or z1 - z0 < 0.01: continue
        if horiz:
            box("wall", s - (t/2 if s == a else 0), y1 - t/2,
                (e - s) + (t/2 if s == a else 0) + (t/2 if e == b else 0),
                t, z1 - z0, z0, WALL_COLORS_3D[wtype], 0.9, grow="r(2,5)")
        else:
            box("wall", x1 - t/2, s - (t/2 if s == a else 0), t,
                (e - s) + (t/2 if s == a else 0) + (t/2 if e == b else 0),
                z1 - z0, z0, WALL_COLORS_3D[wtype], 0.9, grow="r(2,5)")
    # window openings (sill>0, incl. balcony sliding door sill=0.1):
    # detailed unit, not a glass slab
    for c, w, sill, top in openings:
        if sill <= 0: continue
        if horiz and c == 8000 and w == 3700:
            balcony_door_unit(c, w, sill, top, y1, t)
        else:
            window_unit(c, w, sill, top, horiz, y1 if horiz else x1, t, inside)

FRAMEC = "(0.23,0.22,0.21)"   # dark bronze window/door frame
HANDLEC = "(0.62,0.64,0.66)"  # brushed steel handle/hinge
GLASS_MAT = ",alpha=0.18"     # transparent: see skybox/outside through

def window_unit(c, w, sill, top, horiz, coord, t, inside=1):
    """Outer frame + mullions + transom + sash frames + transparent
    glass + lever handle + sill board.  along = mm along wall from
    opening start; off = mm normal from wall centreline (+ = plan
    +y for horiz wall, +x for vert wall); inside = interior sign."""
    a0 = c - w/2
    def wb(name, along, off, alen, depth, h, z0, color, rough=0.45,
           mat_extra=""):
        if horiz:
            box(name, a0+along, coord+off-depth/2, alen, depth, h, z0,
                color, rough, grow="r(2.5,5)", mat_extra=mat_extra)
        else:
            box(name, coord+off-depth/2, a0+along, depth, alen, h, z0,
                color, rough, grow="r(2.5,5)", mat_extra=mat_extra)
    fd = min(t, 150)            # frame depth in wall thickness
    H = top - sill
    # outer frame: jambs, head, bottom rail
    wb("winframe", 0, 0, 60, fd, H, sill, FRAMEC)
    wb("winframe", w-60, 0, 60, fd, H, sill, FRAMEC)
    wb("winframe", 0, 0, w, fd, 0.06, top-0.06, FRAMEC)
    wb("winframe", 0, 0, w, fd, 0.06, sill, FRAMEC)
    # sill board protruding both faces (interior more), drip edge
    wb("winsill", -60, inside*20, w+120, fd+110, 0.04, sill-0.02,
       "(0.88,0.86,0.82)", 0.5)
    # mullions: panes <= ~900mm
    npane = max(1, round(w/900))
    mull = [w*i/npane for i in range(1, npane)]
    for m in mull:
        wb("winmull", m-22, 0, 45, fd-20, H-0.12, sill+0.06, FRAMEC)
    # transom rail upper third when tall enough
    tz = sill + H*0.74
    if H > 1.2:
        wb("wintrans", 60, 0, w-120, fd-20, 0.045, tz, FRAMEC)
    # sashes: inset frame rails + transparent glass per pane,
    # sash plane offset toward interior face of frame
    soff = inside*(fd/2-35)
    edges = [0] + mull + [w]
    for i in range(npane):
        pa, pb = edges[i]+(60 if i == 0 else 22), edges[i+1]-(60 if i == npane-1 else 22)
        pw = pb - pa
        if pw < 80: continue
        for (sa, sz, sl, sh) in [(pa, sill+0.06, 35, H-0.12),
                                 (pb-35, sill+0.06, 35, H-0.12),
                                 (pa, sill+0.06, pw, 0.05),
                                 (pa, top-0.11, pw, 0.05)]:
            wb("winsash", sa, soff, sl, 42, sh, sz, FRAMEC)
        wb("glass", pa+30, soff, pw-60, 12, H-0.20, sill+0.10,
           GLASS, 0.08, mat_extra=GLASS_MAT)
    # lever handle on first mullion (or sash edge), interior side:
    # backplate + neck + horizontal lever at z=1.05m
    ha = (mull[0] if mull else w-95)
    wb("winhandleplate", ha-16, inside*(fd/2+6), 32, 14, 0.16, 0.97,
       HANDLEC, 0.35, mat_extra=",metallic=0.85")
    wb("winhandleneck", ha-11, inside*(fd/2+32), 22, 40, 0.024, 1.045,
       HANDLEC, 0.35, mat_extra=",metallic=0.85")
    wb("winhandle", ha-115, inside*(fd/2+52), 115, 20, 0.022, 1.045,
       HANDLEC, 0.35, mat_extra=",metallic=0.85")

def balcony_door_unit(c, w, sill, top, coord, t):
    """4-panel sliding door: centre pair slides over fixed side
    panels 57.5-59s, leaving centre open for the walkthrough."""
    a0 = c - w / 2
    pw = w / 4
    # frame head/sill/jambs + threshold
    box("balcframe", a0, coord-75, w, 150, 0.07, top-0.07, FRAMEC, 0.45, grow="r(2.5,5)")
    box("balcframe", a0, coord-75, 60, 150, top-sill, sill, FRAMEC, 0.45, grow="r(2.5,5)")
    box("balcframe", a0+w-60, coord-75, 60, 150, top-sill, sill, FRAMEC, 0.45, grow="r(2.5,5)")
    box("balcthresh", a0, coord-110, w, 220, 0.10, 0, "(0.62,0.60,0.57)", 0.5, grow="r(2.5,5)")
    for i, slide in enumerate((0, -pw, pw, 0)):
        px = a0 + i * pw
        off = -30 if slide else 30   # sliding pair inside fixed pair
        parts = [(px+8, 36, top-sill-0.14, sill+0.07, FRAMEC, ""),
                 (px+pw-44, 36, top-sill-0.14, sill+0.07, FRAMEC, ""),
                 (px+8, pw-16, 0.05, sill+0.07, FRAMEC, ""),
                 (px+8, pw-16, 0.05, top-0.12, FRAMEC, ""),
                 (px+44, pw-88, top-sill-0.24, sill+0.12, GLASS, GLASS_MAT)]
        for (bx, bw, bh, bz, col, extra) in parts:
            cx0, cy = X(bx + bw/2), Y(coord + off)
            if slide:
                cx1 = X(bx + bw/2 + slide)
                at = (f"keys(t+t0,[(0,({cx0:.3f},{cy:.3f},0)),"
                      f"(57.5,({cx0:.3f},{cy:.3f},0)),"
                      f"(59,({cx1:.3f},{cy:.3f},0)),(90,({cx1:.3f},{cy:.3f},0))],ease=\"smooth\")")
            else:
                at = f"({cx0:.3f},{cy:.3f},0)"
            emit(f"balcpane{n[0]} = box({bw/1000:.3f},0.042,{bh:.3f}*r(2.5,5),"
                 f"at={at},z0={bz:.3f}*r(2.5,5)) | "
                 f"mat(color={col},roughness=0.3{extra})")
    # pull handles on sliding pair meeting stiles
    for hx in (c-70, c+40):
        box("balchandle", hx, coord-85, 30, 24, 0.55, 0.85, HANDLEC, 0.35,
            grow="r(2.5,5)", mat_extra=",metallic=0.85")

def door_unit(hx, hy, w, horiz, t_wall=180, open_t=None, angle=-105,
              color="(0.55,0.40,0.26)", front=False,
              panel_color=None, frame_color=None):
    """Detailed door: frame jambs+head, architrave both faces,
    threshold, leaf with raised panels both faces, lever handles
    both sides, key escutcheon, 3 hinges.  (hx,hy) = hinge-side
    opening corner on wall centreline; leaf extends +along.
    open_t: swing open at that second for the walkthrough."""
    fd = t_wall + 30
    def fb(name, along, off, alen, depth, h, z0, col, rough=0.6,
           mat_extra=""):
        # static frame part in plan coords
        if horiz:
            box(name, hx+along, hy+off-depth/2, alen, depth, h, z0,
                col, rough, grow="r(3,5.5)", mat_extra=mat_extra)
        else:
            box(name, hx+off-depth/2, hy+along, depth, alen, h, z0,
                col, rough, grow="r(3,5.5)", mat_extra=mat_extra)
    frame_c = frame_color or ("(0.42,0.30,0.19)" if not front
                              else "(0.30,0.24,0.20)")
    # frame jambs + head (inside opening, leaf clears by 5mm)
    fb("doorframe", 0, 0, 40, fd, 2.14, 0, frame_c)
    fb("doorframe", w-40, 0, 40, fd, 2.14, 0, frame_c)
    fb("doorframe", 0, 0, w, fd, 0.04, 2.10, frame_c)
    # architrave trim proud of both wall faces
    for sgn in (1, -1):
        off = sgn*(t_wall/2+8)
        fb("architrave", -55, off, 70, 16, 2.20, 0, frame_c)
        fb("architrave", w-15, off, 70, 16, 2.20, 0, frame_c)
        fb("architrave", -55, off, w+110, 16, 0.07, 2.13, frame_c)
    # threshold: stone for front door, wood strip inside
    fb("threshold", 0, 0, w, fd+70, 0.025, 0,
       "(0.45,0.44,0.42)" if front else "(0.62,0.48,0.32)", 0.5)
    # leaf assembly in hinge-local coords (u along from hinge,
    # v normal from centreline); rotates as one when opening
    def lb(name, u, v, du, dv, h, z0, col, rough=0.65, mat_extra=""):
        if horiz:
            dims = f"{du/1000:.3f},{dv/1000:.3f}"
            at = f"({(u+du/2)/1000:.3f},{-(v+dv/2)/1000:.3f},0)"
        else:
            dims = f"{dv/1000:.3f},{du/1000:.3f}"
            at = f"({(v+dv/2)/1000:.3f},{-(u+du/2)/1000:.3f},0)"
        rot = ""
        if open_t is not None:
            rot = (f"rot(0,0,keys(t+t0,[(0,0),({open_t},0),"
                   f"({open_t+1.5},{angle}),(90,{angle})],"
                   f"ease=\"smooth\")) | ")
        emit(f"{name}{n[0]} = box({dims},{h:.3f}*r(3.5,6),at={at},"
             f"z0={z0:.3f}*r(3.5,6)) | {rot}"
             f"move({X(hx):.3f},{Y(hy):.3f},0) | "
             f"mat(color={col},roughness={rough}{mat_extra})")
    leaf_u, leaf_w = 45, w-90
    lb("doorleaf", leaf_u, -22, leaf_w, 45, 2.04, 0.02, color, 0.6)
    # raised panels both faces: upper + lower, moulding frame + slab
    panel_c = panel_color or ("(0.48,0.34,0.21)" if not front
                              else "(0.36,0.28,0.22)")
    for sgn in (1, -1):
        v0 = 23 if sgn > 0 else -31
        for (pz, ph) in [(1.18, 0.72), (0.28, 0.68)]:
            lb("doorpanel", leaf_u+110, v0, leaf_w-220, 8, ph, pz,
               panel_c, 0.6)
            lb("doorpanelin", leaf_u+165, v0+(2 if sgn > 0 else -2),
               leaf_w-330, 8, ph-0.11, pz+0.055, color, 0.6)
    # lever handles both sides near free edge, z=1.02 + escutcheon
    hu = leaf_u + leaf_w - 95
    for sgn in (1, -1):
        lb("doorplate", hu-22, (23 if sgn > 0 else -37), 45, 14,
           0.24, 0.90, HANDLEC, 0.35, ",metallic=0.85")
        lb("doorneck", hu-11, (37 if sgn > 0 else -77), 22, 40,
           0.026, 1.01, HANDLEC, 0.35, ",metallic=0.85")
        lb("doorhandle", hu-120, (65 if sgn > 0 else -85), 120, 20,
           0.024, 1.01, HANDLEC, 0.35, ",metallic=0.85")
        lb("doorkey", hu-14, (23 if sgn > 0 else -35), 28, 12,
           0.07, 0.86, HANDLEC, 0.35, ",metallic=0.85")
    if front:  # peephole
        lb("peephole", leaf_u+leaf_w/2-15, -28, 30, 56, 0.03, 1.55,
           HANDLEC, 0.3, ",metallic=0.9")
    # 3 hinges at hinge edge: barrel + leaf plate
    for hz in (0.25, 1.02, 1.80):
        lb("hinge", leaf_u-16, -14, 18, 28, 0.10, hz,
           HANDLEC, 0.35, ",metallic=0.85")
        lb("hingeplate", leaf_u+2, -26, 55, 6, 0.09, hz+0.005,
           HANDLEC, 0.35, ",metallic=0.85")

def bed(x, y, w, d, blanket, head="left"):
    box("bed", x, y, w, d, 0.35, 0, WOOD, drop="r(22,24)")
    box("matt", x+60, y+60, w-120, d-120, 0.22, 0.35, WHITE, drop="r(22,24)")
    if head == "left":
        box("blank", x+w*0.38, y+60, w*0.58, d-120, 0.10, 0.57, blanket, drop="r(22,24)")
        box("head", x, y, 90, d, 1.0, 0, WOOD, drop="r(22,24)")
        box("pill", x+160, y+140, 420, d/2-220, 0.14, 0.57, WHITE, drop="r(22,24)")
        box("pill", x+160, y+d/2+80, 420, d/2-220, 0.14, 0.57, WHITE, drop="r(22,24)")
    else:
        box("blank", x+60, y+60, w*0.58, d-120, 0.10, 0.57, blanket, drop="r(22,24)")
        box("head", x+w-90, y, 90, d, 1.0, 0, WOOD, drop="r(22,24)")
        box("pill", x+w-580, y+140, 420, d/2-220, 0.14, 0.57, WHITE, drop="r(22,24)")
        box("pill", x+w-580, y+d/2+80, 420, d/2-220, 0.14, 0.57, WHITE, drop="r(22,24)")

def wardrobe(x, y, w, d, front="south"):
    """Flush-to-wall wardrobe, SINGLE front face only (doors +
    handles on `front` side; back/sides plain carcass against the
    wall).  Light warm-white carcass distinct from floor/walls so
    it reads as furniture, not a room-in-room partition; cornice
    + dark plinth break the slab.  Built 22.5-24.5s, footprint
    fixed clear of every door axis (checker rule)."""
    box("ward", x, y, w, d, 2.35, 0, "(0.88,0.82,0.72)", grow="r(22.5,24)")
    box("wardcornice", x-15, y-15, w+30, d+30, 0.06, 2.35,
        "(0.78,0.70,0.58)", 0.6, grow="r(23.5,24.5)")
    box("wardplinth", x+10, y+10, w-20, d-20, 0.09, 0,
        "(0.42,0.38,0.34)", 0.7, grow="r(22.5,23.5)")
    horiz = front in ("north", "south")   # doors arrayed along x
    span = w if horiz else d
    ndoor = max(1, round(span/700))
    for i in range(ndoor):
        a = (x if horiz else y) + span*i/ndoor
        seg = span/ndoor
        if front == "south":
            box("warddoor", a+22, y+d-6, seg-44, 18, 2.18, 0.11,
                "(0.80,0.71,0.58)", 0.55, grow="r(23,24.5)")
            box("wardhandle", a+seg-70, y+d+14, 18, 18, 0.55, 0.95,
                HANDLEC, 0.35, grow="r(23.5,24.5)", mat_extra=",metallic=0.85")
        elif front == "north":
            box("warddoor", a+22, y-12, seg-44, 18, 2.18, 0.11,
                "(0.80,0.71,0.58)", 0.55, grow="r(23,24.5)")
            box("wardhandle", a+seg-70, y-32, 18, 18, 0.55, 0.95,
                HANDLEC, 0.35, grow="r(23.5,24.5)", mat_extra=",metallic=0.85")
        elif front == "east":
            box("warddoor", x+w-6, a+22, 18, seg-44, 2.18, 0.11,
                "(0.80,0.71,0.58)", 0.55, grow="r(23,24.5)")
            box("wardhandle", x+w+14, a+seg-70, 18, 18, 0.55, 0.95,
                HANDLEC, 0.35, grow="r(23.5,24.5)", mat_extra=",metallic=0.85")
        else:  # west
            box("warddoor", x-12, a+22, 18, seg-44, 2.18, 0.11,
                "(0.80,0.71,0.58)", 0.55, grow="r(23,24.5)")
            box("wardhandle", x-32, a+seg-70, 18, 18, 0.55, 0.95,
                HANDLEC, 0.35, grow="r(23.5,24.5)", mat_extra=",metallic=0.85")

def desk(x, y, w, d):
    box("desk", x, y, w, d, 0.06, 0.72, WOOD, drop="r(22,24)")
    box("deskleg", x+40, y+40, w-80, d-80, 0.72, 0, "(0.60,0.48,0.36)", drop="r(22,24)")

def plant(x, y, r=260):
    box("pot", x-r/2, y-r/2, r, r, 0.4, 0, "(0.70,0.45,0.32)", drop="r(22,24)")
    emit(f"leaf{n[0]} = sphere({r/1000:.3f}*r(22,24),at=({X(x):.3f},{Y(y):.3f},"
         f"0.75)) | mat(color=(0.30,0.55,0.32),roughness=0.9)")

def bath(x, y, shower_w, shower_d, part_side="south"):
    """Dry/wet separation: framed glass partition + shower door
    (handle, hinges, top/bottom rails) on the dry-side edge;
    fixed glass on the other exposed edge.  Glass transparent."""
    def gb(name, bx, by, bw, bd, h, z0, col, rough=0.4, mat_extra=""):
        box(name, bx, by, bw, bd, h, z0, col, rough, drop="r(22,24)",
            mat_extra=mat_extra)
    if part_side == "south":  # public bath: partition along y+d
        py = y + shower_d
        door_w = 650
        gb("showerglass", x, py-6, shower_w-door_w, 12, 1.95, 0.06,
           GLASS, 0.08, ",alpha=0.25")
        gb("showerdoor", x+shower_w-door_w, py-6, door_w, 12, 1.95, 0.06,
           GLASS, 0.08, ",alpha=0.25")
        gb("showerrail", x, py-16, shower_w, 32, 0.05, 2.01, FRAMEC)
        gb("showerrail", x, py-16, shower_w, 32, 0.06, 0, FRAMEC)
        gb("showerpost", x+shower_w-door_w-18, py-16, 36, 32, 2.06, 0, FRAMEC)
        gb("showerhandle", x+shower_w-door_w+70, py+26, 24, 20, 0.55, 0.85,
           HANDLEC, 0.35, ",metallic=0.85")
        for hz in (0.35, 1.65):
            gb("showerhinge", x+shower_w-40, py-20, 40, 40, 0.09, hz,
               HANDLEC, 0.35, ",metallic=0.85")
        gb("showerglass", x-6, y, 12, shower_d, 1.95, 0.06,
           GLASS, 0.08, ",alpha=0.25")
        gb("showerrail", x-16, y, 32, shower_d, 0.05, 2.01, FRAMEC)
    else:  # main bath: partition along x+w (east), door at south end
        px = x + shower_w
        door_w = 650
        gb("showerglass", px-6, y, 12, shower_d-door_w, 1.95, 0.06,
           GLASS, 0.08, ",alpha=0.25")
        gb("showerdoor", px-6, y+shower_d-door_w, 12, door_w, 1.95, 0.06,
           GLASS, 0.08, ",alpha=0.25")
        gb("showerrail", px-16, y, 32, shower_d, 0.05, 2.01, FRAMEC)
        gb("showerrail", px-16, y, 32, shower_d, 0.06, 0, FRAMEC)
        gb("showerpost", px-16, y+shower_d-door_w-18, 32, 36, 2.06, 0, FRAMEC)
        gb("showerhandle", px+26, y+shower_d-door_w+70, 20, 24, 0.55, 0.85,
           HANDLEC, 0.35, ",metallic=0.85")
        for hz in (0.35, 1.65):
            gb("showerhinge", px-20, y+shower_d-40, 40, 40, 0.09, hz,
               HANDLEC, 0.35, ",metallic=0.85")
        gb("showerglass", x, y+shower_d-6, shower_w, 12, 1.95, 0.06,
           GLASS, 0.08, ",alpha=0.25")
        gb("showerrail", x, y+shower_d-16, shower_w, 32, 0.05, 2.01, FRAMEC)

# ---- concealed works (隐蔽工程), same plan-mm coords / shared camera ----
def _seg_rect(x1, y1, x2, y2, rect):
    """Plan segment vs rect (Liang-Barsky clip)."""
    rx, ry, rw, rd = rect
    dx, dy = x2 - x1, y2 - y1
    t0, t1 = 0.0, 1.0
    for pp, qq in ((-dx, x1 - rx), (dx, rx + rw - x1),
                   (-dy, y1 - ry), (dy, ry + rd - y1)):
        if pp == 0:
            if qq < 0: return False
        else:
            u = qq / pp
            if pp < 0: t0 = max(t0, u)
            else: t1 = min(t1, u)
            if t0 > t1: return False
    return True

def vis_expr(x1, y1, x2, y2):
    """Line visibility: ONLY a 2s pulse in each room the segment
    passes through (second-pass X-ray overlay reveal).  Never
    visible in the build or the first finished walkthrough."""
    pulses = []
    for rid, _name, rect, rs in ROOMS:
        if _seg_rect(x1, y1, x2, y2, rect):
            pulses.append(f"r({rs:.1f},{rs+0.25:.2f})*(1-r({rs+1.75:.2f},{rs+2:.1f}))")
    if not pulses:
        return "0"
    return "min(1," + "+".join(pulses) + ")"

def tube(name, pts, rad, color, a, b):
    """pts=[(x_mm,y_mm,z_m)]; segments appear sequentially a->b,
    hide after concealed works, reappear 2s per room reveal."""
    seg = max(1, len(pts) - 1)
    for i in range(seg):
        (x1, y1, z1), (x2, y2, z2) = pts[i], pts[i + 1]
        t0 = a + (b - a) * i / seg; t1 = a + (b - a) * (i + 1) / seg
        vis = vis_expr(x1, y1, x2, y2)
        # reveal pulse slightly fattens the line so it reads as
        # a glowing X-ray overlay through closed surfaces
        emit(f"{name}{n[0]} = tube([({X(x1):.3f},{Y(y1):.3f},{z1:.3f}),"
             f"({X(x2):.3f},{Y(y2):.3f},{z2:.3f})],{rad:.3f}*r({t0:.2f},{t1:.2f})*{vis}*(0.85+0.35*{vis}),segs=8) | "
             f"mat(color={color},roughness=0.45,emissive={color},emission=0.55)")

def strips(name, x, y, w, d, h, z0, color, a, b, along_x=True, nstrip=6, hide=False):
    for i in range(nstrip):
        g = f"r({a+(b-a)*i/nstrip:.2f},{a+(b-a)*(i+1)/nstrip:.2f})"
        if along_x:
            box(name, x + w*i/nstrip, y, w/nstrip, d, h, z0, color, 0.6, grow=g, hide=hide)
        else:
            box(name, x, y + d*i/nstrip, w, d/nstrip, h, z0, color, 0.6, grow=g, hide=hide)

WP = "(0.20,0.45,0.75)"; PVC = "(0.55,0.58,0.60)"
HOT = "(0.85,0.25,0.18)"; COLD = "(0.20,0.45,0.90)"
ELEC = "(0.95,0.75,0.20)"; HEAT = "(0.55,0.25,0.85)"  # purple, distinct from hot red / electric yellow

# ---- concealed-works data: single source of truth ----
# check_concealed_constraints.py imports these exact routes/zones and
# verifies spacing / crossing / slope / socket-wall rules against them.
# Plan coords mm (x east, y south), z in metres.
DRAIN_ROUTES = [  # gravity PVC, z falls toward stack; slope >= 1.33%
    [(9830,2200,0.22),(9830,900,0.18),(10400,900,0.15),(10400,300,0.10)],
    [(9200,1350,0.20),(9830,1350,0.18)],
    [(500,6000,0.22),(500,4700,0.17),(300,4700,0.12),(300,4300,0.08)],
    [(1600,4680,0.20),(500,4680,0.16)],
    [(700,4900,0.20),(500,4900,0.16)],
    [(4300,450,0.20),(4300,250,0.14),(4050,250,0.10)],
]
DRAIN_DROPS = [[(10040,850,0.20),(10040,900,0.16)]]  # vertical drop, slope-exempt
# PPR hot/cold in ceiling void z=2.72 (slab 2.60-2.68), centre spacing 200 mm; where a
# branch must cross the other trunk it hops over at z=2.70 (bridge).
PPR_ROUTES = [
    ([(7500,300,2.72),(7500,3300,2.72),(8900,3300,2.72),(8900,1100,2.72),
      (9500,1100,0.55)], HOT),
    ([(7500,300,2.72),(4100,300,2.72),(4200,400,0.55)], HOT),
    ([(7500,3300,2.72),(2300,3300,2.72),(2300,4500,2.72),
      (1600,4500,0.55)], HOT),
    ([(7700,500,2.72),(7700,3100,2.72),(7700,3180,2.88),(7700,3420,2.88),(7700,3500,2.72),
      (7700,3500,2.72),(9100,3500,2.72),(9100,1300,2.72),
      (9500,1300,0.55)], COLD),
    ([(7700,500,2.72),(7650,500,2.88),(7350,500,2.88),(7300,500,2.72),
      (4300,500,2.72),(4200,600,0.55)], COLD),
    ([(7700,3500,2.72),(2500,3500,2.72),(2500,4700,2.72),
      (1600,4700,0.55)], COLD),
]
# Electric conduits IN THE SCREED (centre z=0.04, below heating coils
# z=0.055, far below ceiling PPR z=2.72).  Trunks run in room margins
# offset >=85mm clear of every plate footprint -- a trunk never passes
# through/behind a plate.  Each plate gets its own branch feed (below)
# that leaves the trunk at a junction, runs in the screed to the wall
# base, then rises VERTICALLY inside the wall (10mm behind the wall
# face, behind the plate) and terminates in the plate back box.
# The x=7600 trunk hops (bridge z=0.16) where it crosses the PPR
# ceiling route in plan at y=3300/3500.
ELEC_Z = 0.04
ELEC_ROUTES = [
    [(7600,320,ELEC_Z),(7600,3250,ELEC_Z),(7600,3350,0.16),(7600,3550,0.16),
     (7600,3650,ELEC_Z),(9050,3650,ELEC_Z),(9050,6900,ELEC_Z)],      # DB->corridor, bridge over PPR
    [(7600,320,ELEC_Z),(6900,320,ELEC_Z),(6900,800,ELEC_Z),(3750,800,ELEC_Z),(3750,320,ELEC_Z),(320,320,ELEC_Z),(320,3750,ELEC_Z),
     (2600,3750,ELEC_Z)],                                            # north/west margin -> bed02
    [(7600,550,ELEC_Z),(12000,550,ELEC_Z),(12000,320,ELEC_Z)],       # east + bed03 north socket trunk
    [(11000,550,ELEC_Z),(11000,7000,ELEC_Z)],                        # east margin, clear of bed03/04 coils+plates
    [(9050,6900,ELEC_Z),(4850,6900,ELEC_Z),(4850,10330,ELEC_Z)],     # living/main-bed north+south margins
    [(5250,6900,ELEC_Z),(320,6900,ELEC_Z),(320,8000,ELEC_Z)],        # main-bed west margin
    [(5250,6900,ELEC_Z),(5250,10330,ELEC_Z),(10000,10330,ELEC_Z)],   # living east/south margins
]
# sockets/switches: (x, y, z_centre_m, orient, normal) orient "h"=plate
# on horizontal wall, "v"=on vertical wall; normal = room-side unit
# vector.  Plate 220x220mm (86-panel exaggerated x2.6 so it reads at
# whole-house scale), back flush with wall face, dark holes / rocker.
# Heights are plate centres: socket 300, kitchen 1150, switch 1300.
SOCKETS = [(1200,150,0.30,"h",(0,1)),(3000,150,0.30,"h",(0,1)),
           (12000,150,0.30,"h",(0,1)),
           (3850,150,1.15,"h",(0,1)),(6690,1200,1.15,"v",(-1,0)),  # kitchen east wall, clear of window/fridge
           (8850,4010,0.30,"h",(0,1)),(10860,6000,0.30,"v",(1,0)),
           (14250,7000,0.30,"v",(-1,0)),(150,8000,0.30,"v",(1,0)),
           (4800,10450,0.30,"h",(0,-1)),(5600,10450,0.30,"h",(0,-1)),
           (10000,10450,0.30,"h",(0,-1)),
           (10640,9200,1.10,"v",(-1,0)),   # S13 TV power behind TV
           (10640,9800,0.35,"v",(-1,0)),   # S14 low-cabinet power
           (6300,150,0.35,"h",(0,1))]      # S15 fridge (behind fridge)
SWITCHES = [(2600,4040,1.30,"h",(0,-1)),(10100,4010,1.30,"h",(0,1)),
            (10860,3600,1.30,"v",(1,0)),(10860,5750,1.30,"v",(1,0)),
            (5110,6700,1.30,"v",(1,0)),(6650,3440,1.30,"h",(0,-1)),
            (2210,5600,1.30,"v",(1,0)),(10200,10450,1.30,"h",(0,-1))]
PLATE_MM = 220
# Wet zones (bathrooms) / shower wet areas / dry fixtures.
# Sockets+switches must sit OUTSIDE wet zones; plates in kitchen
# or within 600mm of a wet zone need an IP44 splash cover.
WET_ZONES = [(8650,0,2100,3900),(0,4150,2100,2600)]       # 公卫/主卫
KITCHEN_ZONE = (3650,0,3150,3550)
SHOWER_ZONES = [(9450,130,1180,1450),(130,4280,1020,1250)]
DRY_FIXTURES = [(8820,1080,600,540),(9480,1980,700,450),   # 公卫 basin/toilet
                (1240,4420,740,520),(280,5620,450,700)]    # 主卫 basin/toilet
FLOOR_DRAINS = [(10000,1400),(600,5300),                    # inside showers (wet)
                (10200,1750),(1800,6500),(9800,11200)]     # dry zone / balcony
# waterproof upturns: (x,y,w,d,height) shower walls 1.8m, rest 0.3m
WP_UPTURNS = [(9450,90,1180,40,1.8),(10600,130,40,1450,1.8),
              (130,4240,1020,40,1.8),(90,4280,40,1250,1.8),
              (8690,3860,2020,40,0.3),(40,6710,2020,40,0.3)]
# IP44 splash-cover plates: kitchen sockets S04/S05, bath-adjacent
# S06/K02/K03, kitchen switch K06 (1-based within each list)
IP44_SOCKETS = {4, 5, 6, 15}
IP44_SWITCHES = {1, 2, 3, 6, 7}
# Detail-constraint data: TV wall / kitchen / doors
TV_RECT = (10260,8000,80,2400); TV_Z = (0.55,1.90)
CONSOLE_RECT = (10100,7620,450,3200); CONSOLE_TOP = 0.45
# Wardrobes flush to a wall (gap 0), single front facing AWAY
# from that wall, and clear of every door's 1200mm axis corridor
# (not facing/blocking a door).  Dressing: west run + east run,
# middle walkway open -- no enclosed room-in-room corner.
WARDROBES = [(170,3650,2300,500),(12100,4050,2100,600),
             (12100,4650,2100,600),(2100,4150,600,580),
             (2100,4750,600,550),(4400,4150,600,1200),
             (8250,2050,400,1650)]
WARDROBE_FRONTS = ["north","north","south","east","east","west","west"]
WARDROBE_H = 2.35
# Door leaf colours in DOORS order; main-bath door (index 5)
# teal, distinct from every other door so it reads at a glance.
DOOR_COLORS = ["(0.38,0.29,0.22)"] + ["(0.55,0.40,0.26)"]*4 + \
              ["(0.16,0.45,0.52)"] + ["(0.55,0.40,0.26)"]*2
MAIN_BATH_DOOR = 5
# Fast-renderer AO/contact shadow (src/fast_kernel.c SSAO)
AO_STRENGTH = 0.7
AO_TAPS = 40
# Ceiling is SOLID opaque (alpha 1 always) and stays CLOSED:
# no cutaway section, no sliding cover (user: opening the
# ceiling looked wrong).  Concealed works are revealed in the
# second walkthrough pass as a glowing X-ray overlay composited
# over the identical finished frames, through the closed
# ceiling/floor/walls.  Film structure: finished walk (no
# concealed) -> X-ray walk (same path) -> brief finished return.
CEILING_OPAQUE = 1
CEILING_CUTAWAY = 0
FILM_PASSES = ("finished", "xray", "finished_return")
CONCEALED_IN_FINISHED_PASS = 0
XRAY_OVERLAY = 1
WARDROBE_BUILD = (22.5, 24.5)  # footprint constant while height grows
# doors: (hinge_x, hinge_y, width, horiz, open_angle_or_None)
DOORS = [(7450,0,950,True,-105),(2750,4150,900,True,105),
         (9050,3900,850,True,105),(10750,3750,900,False,105),
         (10750,4650,900,False,105),(2100,5850,800,False,105),
         (5000,5600,950,False,105),(6800,2700,850,False,105)]
SINK_RECT = (3950,180,700,440); STOVE_RECT = (3860,1050,620,1080)
FRIDGE_RECT = (6100,130,640,900); HOOD_RECT = (3800,1020,740,1140)
COUNTER_TOP = 0.95
# Ceiling: FULL seal, slab partition covering whole footprint
# 14400x10600, bottom z2.60 top z2.68; pipes/ducts in void above,
# lights flush in slab, access panels per wet/kitchen/corridor.
# (x,y,w,d,room_id) room_id ghosts slab during that room reveal.
CEILING_SLABS = [
    (0,0,3650,4150,"bed02"), (3650,0,3150,3550,"kitchen"),
    (6800,0,1850,3900,"corridor"), (8650,0,2100,3900,"pubbath"),
    (10750,0,3650,4650,"bed03"), (0,4150,2100,2600,"mainbath"),
    (2100,4150,2900,2600,"dressing"), (3650,3550,1350,600,"living"),
    (5000,3550,1800,350,"living"), (5000,3900,5750,6700,"living"),
    (0,6750,5000,3850,"mainbed"), (10750,4650,3650,5950,"bed04")]
CEILING_Z = (2.60, 2.68)
CEILING_PANELS = [(x,y,w,d) for x,y,w,d,_ in CEILING_SLABS]
CEILING_BANDS = []
CEILING_PANEL_Z = CEILING_Z; CEILING_BAND_Z = CEILING_Z
COVE_STRIPS = [(5000,6180,5750,60),(5000,9980,5750,60)]
COVE_Z = 2.595
DOWNLIGHTS = [(6000,5900),(10000,5900),(6000,10300),(10000,10300),
              (1500,10300),(3500,10300),(1800,800),(5200,3200),
              (7600,1200),(9500,2600),(12600,800),(12600,9800),
              (1050,6400),(3500,6400)]
ACCESS_PANELS = [(3900,150,600,500),(9700,450,600,500),(450,4550,600,500),
                 (7300,600,600,500),(7600,6400,600,500),(3000,4550,600,500)]
# bulkhead soffits enclosing duct dips under beams (below ceiling)
DUCT_BULKHEADS = [(4700,6750,600,500),(10450,6750,600,500),
                  (10450,3150,600,500),(1800,4650,600,500)]
# Rodent prevention
TOE_KICKS = [(3820,730,2800,40),(746,770,40,2400),          # kitchen counters (front plinth)
             (170,3610,2300,40),(12100,4010,2100,40),
             (12100,5250,2100,40),(2660,4150,40,580),
             (2660,4750,40,550),(4360,4150,40,1200)]       # wardrobe fronts
DRAIN_GUARD_SLOT_MM = 6
SPARE_CONDUITS = [(8550,320),(8600,320)]  # capped spare ends at DB
VENT_MESH = [(8000,11400),(8450,11400),(4170,100),(9700,100),(100,4700)]
VENT_MESH_APERTURE_MM = 6
# Gas: meter on BALCONY, yellow pipe EXPOSED on wall /
# behind counters (never in enclosed ceiling), shutoff valves at
# meter + stove + water heater, leak detector high (gas rises).
GASC = "(0.95,0.80,0.10)"
GAS_METER = (9950,10680,300,180)        # on BALCONY north wall, z1.35-1.90
GAS_ROUTE_STOVE = [(10150,12100,1.70),(10150,10900,1.70),
                   (10150,10900,1.30),(5600,10900,1.30),
                   (5600,10450,1.30),(5150,10450,0.25),
                   (5150,3450,0.25),(4450,3450,0.25),
                   (4450,1590,0.25),(4350,1590,0.90)]
GAS_ROUTE_HEATER = [(9950,10900,1.30),(9650,10900,1.30),
                    (9650,10900,1.05)]
WATER_HEATER = (9400,10680,500,300)     # balcony, beside meter
GAS_VALVES = [(10150,10900,1.55),(4450,1450,0.45),(9650,10900,1.30)]
GAS_DETECTOR = (6000,300,2.45)
# Hood flue to shaft with check valve; heater flue vertical out
FLUE_CHECK_VALVE = (4170,700,2.81)
FLUE_SHAFT = (3950,-520,440,440)

# Branch feeds, parallel to SOCKETS / SWITCHES: junction on a trunk ->
# screed run to wall base -> vertical rise inside wall -> terminate at
# plate centre height in the back box (endpoint = plate back).
SOCKET_FEEDS = [
    [(1200,320,ELEC_Z),(1200,120,ELEC_Z),(1200,120,0.30)],
    [(3000,320,ELEC_Z),(3000,120,ELEC_Z),(3000,120,0.30)],
    [(12000,320,ELEC_Z),(12000,120,ELEC_Z),(12000,120,0.30)],
    [(3850,800,ELEC_Z),(3850,120,ELEC_Z),(3850,120,1.15)],   # kitchen
    [(7600,1200,ELEC_Z),(6720,1200,ELEC_Z),(6720,1200,1.15)],  # kitchen east
    [(9050,3980,ELEC_Z),(8850,3980,ELEC_Z),(8850,3980,0.30)],
    [(11000,6000,ELEC_Z),(10830,6000,ELEC_Z),(10830,6000,0.30)],
    [(11000,7000,ELEC_Z),(11000,10330,ELEC_Z),(14280,10330,ELEC_Z),
     (14280,7000,ELEC_Z),(14280,7000,0.30)],                 # east margin, clear of coils
    [(320,8000,ELEC_Z),(120,8000,ELEC_Z),(120,8000,0.30)],
    [(4850,10330,ELEC_Z),(4800,10330,ELEC_Z),(4800,10480,ELEC_Z),(4800,10480,0.30)],
    [(5600,10330,ELEC_Z),(5600,10480,ELEC_Z),(5600,10480,0.30)],
    [(10000,10330,ELEC_Z),(10000,10480,ELEC_Z),(10000,10480,0.30)],
    [(10000,10330,ELEC_Z),(10620,10330,ELEC_Z),(10620,9200,ELEC_Z),
     (10670,9200,ELEC_Z),(10670,9200,1.10)],                 # S13 TV
    [(10000,10330,ELEC_Z),(10670,10330,ELEC_Z),(10670,9800,ELEC_Z),
     (10670,9800,0.35)],                                     # S14 cabinet
    [(6300,800,ELEC_Z),(6300,120,ELEC_Z),(6300,120,0.35)],   # S15 fridge
]
# Network (weak current) plate behind low cabinet + blue route from
# entry, parallel separation >=200mm from power trunks.
NETWORK_PLATES = [(10640,8600,0.35,"v",(-1,0))]
NETWORK_ROUTE = [(7900,320,ELEC_Z),(7900,6650,ELEC_Z),
                 (10670,6650,ELEC_Z),(10670,8600,ELEC_Z),
                 (10670,8600,0.35)]
NETWORKC = "(0.15,0.35,0.90)"
SWITCH_FEEDS = [
    [(2600,3750,ELEC_Z),(2600,4070,ELEC_Z),(2600,4070,1.30)],
    [(11000,3980,ELEC_Z),(10100,3980,ELEC_Z),(10100,3980,1.30)],
    [(11000,3600,ELEC_Z),(10830,3600,ELEC_Z),(10830,3600,1.30)],
    [(11000,5750,ELEC_Z),(10830,5750,ELEC_Z),(10830,5750,1.30)],
    [(5250,6900,ELEC_Z),(5080,6900,ELEC_Z),(5080,6700,ELEC_Z),(5080,6700,1.30)],
    [(7600,3470,0.16),(6650,3470,ELEC_Z),(6650,3470,1.30)],  # junction on bridge hop
    [(5250,6900,ELEC_Z),(2300,6900,ELEC_Z),(2300,5600,ELEC_Z),
     (2180,5600,ELEC_Z),(2180,5600,1.30)],                   # K07 main bath
    [(10000,10330,ELEC_Z),(10200,10330,ELEC_Z),
     (10200,10480,ELEC_Z),(10200,10480,1.30)],               # K08 balcony
]
# Distribution box feed: DB bottom -> down wall face -> trunk junction.
DB_FEED = [(8710,180,1.50),(8710,320,ELEC_Z),(7600,320,ELEC_Z)]
# Switch light circuits: DISTINCT teal, switch top -> up inside wall ->
# ceiling void z=2.82 (above PPR 2.72) -> its lamp; where the route
# crosses a structural beam/wall it dips to z=2.20, under the beam
# bottom (2.30), never through the beam.
LIGHT = "(0.10,0.72,0.62)"
LAMPS = [(1800,2100),(5200,1800),(9500,1950),(12600,2300),
         (1050,5450),(2500,8800),(7200,8800),(12600,7600),(7200,11400)]
LIGHT_ROUTES = [
    [(2600,4070,1.30),(2600,4070,2.20),(2600,3900,2.20),(2600,3900,2.82),
     (1800,3900,2.82),(1800,2100,2.82)],                     # K01 -> bed02 lamp
    [(10100,3980,1.30),(10100,3980,2.20),(10100,3700,2.20),(10100,3700,2.82),
     (9500,3700,2.82),(9500,1950,2.82)],                     # K02 -> public bath lamp
    [(10830,3600,1.30),(10830,3600,2.20),(11000,3600,2.20),(11000,3600,2.82),
     (13400,3600,2.82),(13400,2300,2.82),(12600,2300,2.82)], # K03 -> bed03 lamp
    [(10830,5750,1.30),(10830,5750,2.20),(11000,5750,2.20),(11000,5750,2.82),
     (13400,5750,2.82),(13400,7600,2.82),(12600,7600,2.82)], # K04 -> bed04 lamp
    [(5080,6700,1.30),(5080,6700,2.20),(4700,6700,2.20),(4700,6700,2.82),
     (2300,6700,2.82),(2300,8800,2.82),(2500,8800,2.82)],    # K05 -> main-bed lamp
    [(6650,3470,1.30),(6650,3470,2.82),(5200,3470,2.82),
     (5200,1800,2.82)],                     # K06 -> kitchen lamp, above PPR
    [(2180,5600,1.30),(2180,5600,2.20),(2050,5600,2.20),
     (2050,5600,2.82),(1050,5600,2.82),(1050,5450,2.82)],   # K07 -> main bath
    [(10200,10480,1.30),(10200,10480,2.20),(10200,10750,2.20),
     (10200,10750,2.82),(7200,10750,2.82),(7200,11400,2.82)],  # K08 -> balcony
]
# HVAC / fresh air: supply mint, return orange, exhaust grey-blue.
# Duct centre z=2.79 in ceiling void (r=0.10, bottom 2.69); where a duct crosses a
# structural beam (bottom z=2.30) it dips under: centre 2.15, top 2.25.
BEAMS = [(10750,0,10750,10600),(5000,5600,5000,10600),(8650,3900,10750,3900),
         (0,4150,5000,4150),(3650,0,3650,4150),(6800,0,6800,3550),
         (2100,4150,2100,6750),(10750,4650,14400,4650)]
BEAM_BOTTOM = 2.30
SUPPLY_DUCTS = [
    [(8000,11400,2.79),(8000,7000,2.79)],                       # unit->living
    [(8000,7000,2.79),(5150,7000,2.79),(5000,7000,2.15),(4850,7000,2.79),
     (2500,7000,2.79)],                                         # ->main bed, dip under x5000 beam
    [(8000,7000,2.79),(10600,7000,2.79),(10750,7000,2.15),
     (10900,7000,2.79),(12600,7000,2.79)],                      # ->bed04, dip under x10750 beam
    [(8000,7000,2.79),(8000,3400,2.79),(10600,3400,2.79),
     (10750,3400,2.15),(10900,3400,2.79),(12600,3400,2.79),
     (12600,4500,2.79)],    # ->bed03, crosses wall north of door
    [(8000,4500,2.79),(8000,4900,2.79),(2250,4900,2.79),(2100,4900,2.15),
     (1950,4900,2.79),(1800,4900,2.79)],                        # ->dressing, south of PPR, dip x2100 beam
]
RETURN_DUCTS = [
    [(8450,11400,2.79),(8450,7600,2.79)],                       # living return->unit
    [(8450,7600,2.79),(8450,4800,2.79)],                        # corridor return
]
EXHAUST_DUCTS = [
    [(4170,1590,2.20),(4170,1590,2.81),(4170,100,2.81)],        # kitchen hood->north out
    [(9700,600,2.40),(9700,600,2.81),(9700,100,2.81)],          # public bath->north out
    [(1050,4700,2.40),(1050,4700,2.81),(100,4700,2.81)],        # main bath->west out
]
VENTS = [(8000,7000,"supply"),(2500,7000,"supply"),(12600,7000,"supply"),
         (12600,4500,"supply"),(1800,4900,"supply"),
         (8450,7600,"return"),(8450,4800,"return"),
         (4170,1590,"exhaust"),(9700,600,"exhaust"),(1050,4700,"exhaust")]
# Heating zones trimmed clear of fixed cabinets (wardrobes): bed02 zone
# ends y=3400 (wardrobe y>=3480), bed03 ends y=3800 (wardrobe y>=3880),
# bed04 starts y=5500 (wardrobe ends y=5420).  Coil pitch 200 mm.
HEATING_ZONES = [(300,7000,4400,3300),(5400,7000,5000,3300),
                 (11050,700,3250,3100),(11050,5500,3250,4700),
                 (300,300,3050,3100)]
HEATING_PITCH_MM = 200
CABINETS = [(170,3650,2300,500),(12100,4050,2100,600),(12100,4650,2100,600),
            (2100,4150,600,580),(2100,4750,600,550),(4400,4150,600,1200),
            (3820,130,2800,640),(3820,770,700,2400)]  # wardrobes + kitchen counters
# Wall centrelines (x1,y1,x2,y2,thickness,openings[(centre,width)])
WALLS = [
    (0,0,14400,0,260,[(1800,2400,0.9,2.4),(5100,1900,0.9,2.4),(7925,950,0,2.1),(9700,1400,0.9,2.4),(12600,2400,0.9,2.4)]),
    (0,10600,14400,10600,260,[(1800,2400,0.9,2.4),(8000,3700,0.1,2.4),(12600,2400,0.9,2.4)]),
    (0,0,0,10600,260,[(5450,1200,0.9,2.4)]),(14400,0,14400,10600,260,[]),
    (3650,0,3650,4150,180,[]),(0,4150,5000,4150,180,[(3200,900,0,2.1)]),
    (3650,3550,6800,3550,180,[]),(6800,0,6800,3550,180,[(3125,850,0,2.1)]),
    (8650,0,8650,3900,180,[]),(8650,3900,10750,3900,180,[(9475,850,0,2.1)]),
    (10750,0,10750,10600,180,[(4200,900,0,2.1),(5100,900,0,2.1)]),
    (10750,4650,14400,4650,180,[]),(2100,4150,2100,6750,180,[(6250,800,0,2.1)]),
    (0,6750,2100,6750,180,[]),(5000,5600,5000,10600,180,[(6025,950,0,2.1)]),
]

# Wall types, aligned with WALLS: exterior/load-bearing thick
# solid black in plan + dark in 3D; interior partition thin grey;
# non-load removable distinct (hatched plan / warm 3D), only
# removable walls may be demolished.
WALL_TYPES = ["exterior","exterior","exterior","exterior",
              "load","load","removable","load","partition","load",
              "load","load","load","partition","load"]
WALL_COLORS_3D = {"exterior": "(0.30,0.29,0.28)", "load": "(0.34,0.32,0.30)",
                  "partition": "(0.62,0.60,0.57)",
                  "removable": "(0.78,0.66,0.48)"}
WALL_FILL_PLAN = {"exterior": "#14181c", "load": "#14181c",
                  "partition": "#9a9a94", "removable": "#e3c493"}
DEMOLITION = [6]  # kitchen south wall only: non-load removable
SCALE_RATIO = 50          # selectable drawing scale 1:50
SCALE_BAR_SEG_MM = 1000   # scale-bar segment = 1m true
UNDERLAY_OPACITY = 0.5    # tracing base plan opacity
SCALE_ANIM_S = 3.0        # opening scale-calibration animation
# Rooms walked first-person, each reveals its water/electric
# lines for exactly 2s (reveal_start .. +2), then hides them.
ROOMS = [
    ("corridor","走廊",(6800,0,1850,3900),30.5),
    ("kitchen","厨房",(3650,0,3150,3550),34.5),
    ("living","客餐厅",(5000,3550,5750,7050),39.5),
    ("pubbath","公卫",(8650,0,2100,3900),43.5),
    ("bed03","卧室03",(10750,0,3650,4650),48.5),
    ("bed04","卧室04",(10750,4650,3650,5950),53.5),
    ("balcony","阳台",(5750,10600,4600,1600),59.5),
    ("dressing","衣帽间",(2100,4150,2900,2600),64.5),
    ("bed02","卧室02",(0,0,3650,4150),68.5),
    ("mainbath","主卫",(0,4150,2100,2600),73.5),
    ("mainbed","主卧",(0,6750,5000,3850),77.5),
]
REVEAL_S = 2.0
T_END = 81.0

def compute_penetrations():
    """Pipe/wire/duct crossings of wall centrelines: each gets a
    seal collar (rodent/fire sealant) in the film."""
    routes = ([r for r, c in PPR_ROUTES] + DRAIN_ROUTES +
              ELEC_ROUTES + SUPPLY_DUCTS + RETURN_DUCTS + EXHAUST_DUCTS)
    out = []
    for r in routes:
        for a, b in zip(r, r[1:]):
            for (x1,y1,x2,y2,t,ops) in WALLS:
                horiz = y1 == y2
                if horiz and (a[1]-y1)*(b[1]-y1) < 0 and a[1] != b[1]:
                    u = (y1-a[1])/(b[1]-a[1]); x = a[0]+u*(b[0]-a[0])
                    if min(x1,x2) <= x <= max(x1,x2):
                        out.append((round(x), y1, round(a[2]+u*(b[2]-a[2]),2)))
                if not horiz and (a[0]-x1)*(b[0]-x1) < 0 and a[0] != b[0]:
                    u = (x1-a[0])/(b[0]-a[0]); y = a[1]+u*(b[1]-a[1])
                    if min(y1,y2) <= y <= max(y1,y2):
                        out.append((x1, round(y), round(a[2]+u*(b[2]-a[2]),2)))
    # dedupe near-identical (hot/cold pair share a penetration)
    uniq = []
    for pt in out:
        if not any(abs(pt[0]-q[0])<120 and abs(pt[1]-q[1])<120
                   and abs(pt[2]-q[2])<0.3 for q in uniq):
            uniq.append(pt)
    return uniq
PENETRATIONS = compute_penetrations()

def heating_coil(zone):
    """Serpentine pts for one zone: pitch 200mm, inset 200mm from zone."""
    x, y, w, d = zone
    pts, yy, i = [], y + 200, 0
    while yy <= y + d - 200:
        pts += [(x+200, yy, 0.055), (x+w-200, yy, 0.055)] if i % 2 == 0 \
               else [(x+w-200, yy, 0.055), (x+200, yy, 0.055)]
        yy += HEATING_PITCH_MM; i += 1
    return pts


def plate(x, y, zc, orient, normal, kind):
    """Visible wall plate: orange frame, white face, dark holes (socket)
    or grey rocker (switch).  Centre (x,y) mm, zc centre height m."""
    nx, ny = normal
    # back box inside the wall, behind the plate: feed terminates here.
    # Layer order from wall face outward: back box (in wall) -> frame
    # (front +24mm) -> face (front +55mm) -> holes/rocker (proud).
    bw, bd = (180, 60) if orient == "h" else (60, 180)
    bx, by = x - nx*30, y - ny*30
    box("backbox", bx-bw/2, by-bd/2, bw, bd, 0.18, zc-0.09,
        "(0.25,0.25,0.27)", 0.5, grow="r(12.2,13.2)", hide=True)
    # frame (slightly larger, behind face)
    w, d = (PLATE_MM+40, 24) if orient == "h" else (24, PLATE_MM+40)
    box("plateframe", x-w/2-nx*8, y-d/2-ny*8, w, d, (PLATE_MM+40)/1000,
        zc-(PLATE_MM+40)/2000, "(0.92,0.45,0.12)", 0.5, grow="r(12.4,13.5)")
    w, d = (PLATE_MM, 70) if orient == "h" else (70, PLATE_MM)
    box("plate", x-w/2, y-d/2, w, d, PLATE_MM/1000, zc-PLATE_MM/2000,
        "(0.55,0.70,0.95)" if kind == "network" else WHITE,
        0.35, grow="r(12.4,13.5)")
    fx, fy = x + nx*42, y + ny*42  # face plane, holes proud of face
    if kind == "socket":
        for along, dz in [(-55,0.045),(55,0.045),(0,-0.05),(-55,-0.05),(55,-0.05)]:
            hx = fx + (along if orient == "h" else 0)
            hy = fy + (along if orient == "v" else 0)
            hw, hd = (30, 14) if orient == "h" else (14, 30)
            box("hole", hx-hw/2, hy-hd/2, hw, hd, 0.03, zc+dz-0.015,
                "(0.08,0.08,0.09)", 0.4, grow="r(12.4,13.5)")
    elif kind == "network":
        hw, hd = (70, 14) if orient == "h" else (14, 70)
        box("rj45", fx-hw/2, fy-hd/2, hw, hd, 0.06, zc-0.03,
            "(0.08,0.08,0.09)", 0.4, grow="r(12.4,13.5)")
    else:
        hw, hd = (110, 16) if orient == "h" else (16, 110)
        box("rocker", fx-hw/2, fy-hd/2, hw, hd, 0.15, zc-0.075,
            "(0.35,0.37,0.40)", 0.4, grow="r(12.6,13.5)")


ARROW_ROT = {(1,0): "(0,90,0)", (-1,0): "(0,-90,0)",
             (0,1): "(90,0,0)", (0,-1): "(-90,0,0)"}  # plan dir -> cone rot (tested)
def arrow(x, y, z, direction, color, a):
    emit(f"arrow{n[0]} = cone(0.11*r({a},{a+0.5})*(1-r(22,23)),0.0,0.34*r({a},{a+0.5})*(1-r(22,23)),segs=16,at=(0,0,0)) | "
         f"rot{ARROW_ROT[direction]} | move({X(x):.3f},{Y(y):.3f},{z:.2f}) | "
         f"mat(color={color},emissive={color},emission=1.2)")

def particle(route, t_start, duration, color, rad=0.055):
    """Glowing sphere travelling the route by arc length, then shrinking."""
    import math as _m
    pts = [(X(x), Y(y), z) for x, y, z in route]
    lens = [_m.dist(pts[i], pts[i+1]) for i in range(len(pts)-1)]
    total = sum(lens) or 1
    keys, acc = [], 0.0
    for i, pt in enumerate(pts):
        if i: acc += lens[i-1]
        keys.append(f"({t_start+duration*acc/total:.2f},({pt[0]:.3f},{pt[1]:.3f},{pt[2]:.3f}))")
    t_end = t_start + duration
    emit(f"flow{n[0]} = sphere({rad}*r({t_start},{t_start+0.3})*(1-r({t_end},{t_end+0.3})),segs=12,"
         f"at=keys(t+t0,[{','.join(keys)}])) | "
         f"mat(color={color},emissive={color},emission=2.5)")

def flow_and_arrows():
    # supply flow in: cyan/white particles inlet -> outlets 11-13.5,
    # second burst 19-20 then stop for pressure hold 20-22
    for route, col in PPR_ROUTES:
        for k in range(3):
            particle(route, 11 + k*0.7, 2.2, "(0.45,0.95,1.0)")
        particle(route, 19.0, 1.0, "(0.45,0.95,1.0)")
    arrow(7500, 1500, 2.55, (0,1), "(0.45,0.95,1.0)", 11)   # supply in, south
    arrow(7700, 1500, 2.55, (0,1), "(0.45,0.95,1.0)", 11)
    arrow(5800, 300, 2.55, (-1,0), "(0.45,0.95,1.0)", 11.2) # west branch
    arrow(8300, 3300, 2.55, (1,0), "(0.45,0.95,1.0)", 11.2) # east branch
    # drain flow out to stack 9-11.5, orange-brown particles + arrows
    for route in DRAIN_ROUTES:
        for k in range(2):
            particle(route, 9 + k*0.8, 1.8, "(1.0,0.62,0.25)", 0.05)
    arrow(9830, 1600, 0.30, (0,-1), "(1.0,0.62,0.25)", 9)   # to stack, north
    arrow(500, 5400, 0.30, (0,-1), "(1.0,0.62,0.25)", 9)
    arrow(4100, 350, 0.30, (-1,0), "(1.0,0.62,0.25)", 9)
    # heating circulation 16-19: white-violet particles along coils,
    # arrows show serpentine direction (east row0, west row1, ...)
    for zone in HEATING_ZONES:
        pts = heating_coil(zone)
        for k in range(3):
            seg = pts[k*4:k*4+7]
            if len(seg) > 1:
                particle(seg, 16 + k*0.5, 2.4, "(0.85,0.70,1.0)", 0.05)
        x, y, w, d = zone
        arrow(x+w*0.35, y+200, 0.22, (1,0), "(0.75,0.45,1.0)", 16)
        arrow(x+w*0.65, y+400, 0.22, (-1,0), "(0.75,0.45,1.0)", 16)
    # HVAC flow: supply mint in, return orange back, exhaust out
    for route in SUPPLY_DUCTS:
        particle(route, 18.5, 1.6, "(0.45,1.0,0.75)", 0.07)
    for route in RETURN_DUCTS:
        particle(list(reversed(route)), 18.5, 1.6, "(1.0,0.70,0.35)", 0.07)
    for route in EXHAUST_DUCTS:
        particle(route, 18.5, 1.2, "(0.75,0.85,0.95)", 0.06)
    arrow(8000, 9000, 2.55, (0,-1), "(0.45,1.0,0.75)", 18.5)  # fresh air in
    arrow(8450, 9500, 2.55, (0,1), "(1.0,0.70,0.35)", 18.5)   # return to unit
    arrow(4170, 700, 2.75, (0,-1), "(0.75,0.85,0.95)", 18.5)  # kitchen exhaust out
    arrow(9700, 350, 2.75, (0,-1), "(0.75,0.85,0.95)", 18.5)  # bath exhaust out
    arrow(500, 4700, 2.75, (-1,0), "(0.75,0.85,0.95)", 18.5)

def hvac():
    # beams (grow with walls, handled in main via BEAMS) + ducts 16-18.5
    for i, route in enumerate(SUPPLY_DUCTS):
        tube("supply", route, 0.10, "(0.20,0.80,0.60)", 16+i*0.3, 17.6+i*0.2)
    for i, route in enumerate(RETURN_DUCTS):
        tube("return", route, 0.10, "(0.95,0.55,0.20)", 16.4+i*0.3, 17.8+i*0.2)
    for i, route in enumerate(EXHAUST_DUCTS):
        tube("exhaust", route, 0.09, "(0.45,0.55,0.65)", 16.8+i*0.3, 18.2+i*0.1)
    box("freshunit", 7600, 11100, 1100, 700, 0.55, 2.05, "(0.75,0.85,0.80)",
        0.5, grow="r(16,17)")
    for (x, y, kind) in VENTS:
        col = {"supply": "(0.20,0.80,0.60)", "return": "(0.95,0.55,0.20)",
               "exhaust": "(0.45,0.55,0.65)"}[kind]
        box("vent", x-260, y-160, 520, 320, 0.07, 2.53, WHITE, 0.4, grow="r(17.5,18.5)")
        for k in range(4):
            box("ventslat", x-220, y-120+k*70, 440, 34, 0.03, 2.50, col, 0.4,
                grow="r(17.5,18.5)")

def pressure_gauge():
    # face-up gauge by the manifold (readable from top camera):
    # needle rises 20-20.8 to 0.8MPa and holds 20.8-22, flow stopped
    gx, gy, gz = X(7850), Y(1050), 0.62
    emit(f"gauge{n[0]} = cyl(0.42*r(19.5,20)*(1-r(22,23)),0.14,at=({gx:.3f},{gy:.3f},{gz})) | "
         f"mat(color=(0.15,0.15,0.17),roughness=0.4)")
    emit(f"gaugeface{n[0]} = cyl(0.37*r(19.5,20)*(1-r(22,23)),0.16,at=({gx:.3f},{gy:.3f},{gz+0.01})) | "
         f"mat(color=(1,1,1),roughness=0.3)")
    emit(f"needle{n[0]} = box(0.05*(1-r(22,23)),0.62*(1-r(22,23)),0.04,at=(0,0.16,0),z0=0) | "
         f"rot(0,0,keys(t+t0,[(19.5,55),(20,55),(20.8,-55),(22,-55),(24,-55)])) | "
         f"move({gx:.3f},{gy:.3f},{gz+0.10}) | "
         f"mat(color=(0.9,0.1,0.1),emissive=(0.9,0.1,0.1),emission=1.5)")
    import math as _m
    for ang in (-55, -28, 0, 28, 55):
        tx = gx + 0.30*_m.sin(_m.radians(-ang)); ty = gy + 0.30*_m.cos(_m.radians(ang))
        emit(f"tick{n[0]} = box(0.04*(1-r(22,23)),0.10*(1-r(22,23)),0.04,at=({tx:.3f},{ty:.3f},0),z0={gz+0.09:.3f}) | "
             f"mat(color=(0.1,0.1,0.1))")

def splash_cover(x, y, zc, orient, normal):
    """IP44 translucent splash cover proud of the plate face."""
    nx, ny = normal
    w, d = (280, 30) if orient == "h" else (30, 280)
    box("ip44cover", x-w/2+nx*62, y-d/2+ny*62, w, d, 0.28, zc-0.14,
        "(0.80,0.88,0.92)", 0.15, grow="r(12.6,13.5)",
        mat_extra=",alpha=0.35")

def rodent_prevention():
    # seal collars at every pipe/wire/duct wall penetration
    for (x, y, z) in PENETRATIONS:
        box("sealcollar", x-85, y-85, 170, 170, 0.17, max(0, z-0.085),
            "(0.72,0.30,0.22)", 0.7, grow="r(14,16)", hide=True)
    # toe-kick plinths sealing cabinet voids (no rodent gap)
    for (x, y, w, d) in TOE_KICKS:
        box("toekick", x, y, w, d, 0.10, 0, "(0.45,0.42,0.40)", 0.7,
            grow="r(20,21)")
    # floor-drain anti-rodent grate + flap disc
    for (x, y) in FLOOR_DRAINS:
        emit(f"drainflap{n[0]} = cyl(0.11*r(8.4,9)*(1-r(22,23)),0.02,"
             f"at=({X(x):.3f},{Y(y):.3f},0.045)) | "
             f"mat(color=(0.30,0.32,0.34),roughness=0.4)")
        for k in (-60, 0, 60):
            box("draingrate", x-90, y+k-8, 180, 16, 0.015, 0.055,
                "(0.55,0.57,0.60)", 0.4, grow="r(8.4,9)", hide=True)
    # capped spare conduit ends at distribution box
    for (x, y) in SPARE_CONDUITS:
        emit(f"conduitcap{n[0]} = cyl(0.035*r(11,12),0.05,"
             f"at=({X(x):.3f},{Y(y):.3f},0.10)) | "
             f"mat(color=(0.90,0.45,0.12),roughness=0.5)")
    # stainless mesh at exterior vent openings
    for (x, y) in VENT_MESH:
        for k in range(-2, 3):
            box("ventmesh", x-110, y+k*45-6, 220, 12, 0.20, 2.45,
                "(0.62,0.64,0.66)", 0.35, grow="r(17,18.5)",
                mat_extra=",metallic=0.8")
            box("ventmesh", x+k*45-6, y-110, 12, 220, 0.20, 2.45,
                "(0.62,0.64,0.66)", 0.35, grow="r(17,18.5)",
                mat_extra=",metallic=0.8")

def gas_system():
    # meter + water heater boxes (finish, stay after hide)
    box("gasmeter", *GAS_METER[:2], GAS_METER[2], GAS_METER[3],
        0.55, 1.35, "(0.85,0.86,0.84)", 0.4, grow="r(15,16)")
    box("gasmeterdial", 10030, 10860, 140, 20, 0.16, 1.58,
        "(0.15,0.16,0.18)", 0.3, grow="r(15,16)")
    box("waterheater", *WATER_HEATER[:2], WATER_HEATER[2],
        WATER_HEATER[3], 0.80, 1.05, "(0.88,0.89,0.90)", 0.35,
        grow="r(15,16)")
    # yellow gas pipes, exposed (hide with concealed works)
    tube("gaspipe", GAS_ROUTE_STOVE, 0.021, GASC, 15, 16)
    tube("gaspipe", GAS_ROUTE_HEATER, 0.021, GASC, 15.2, 16)
    # shutoff valves: brass body + red lever
    for (x, y, z) in GAS_VALVES:
        box("gasvalve", x-45, y-45, 90, 90, 0.09, z-0.045,
            "(0.72,0.55,0.25)", 0.35, grow="r(15.5,16.5)", hide=True,
            mat_extra=",metallic=0.8")
        box("gasvalvelever", x-90, y-14, 180, 28, 0.03, z+0.06,
            "(0.85,0.15,0.12)", 0.4, grow="r(15.5,16.5)", hide=True)
    # leak detector high on wall + status LED
    dx, dy, dz = GAS_DETECTOR
    box("gasdetector", dx-80, dy-35, 160, 70, 0.11, dz,
        "(0.92,0.92,0.90)", 0.4, grow="r(16,17)")
    emit(f"gasled{n[0]} = sphere(0.022*r(16,17),"
         f"at=({X(dx):.3f},{Y(dy+45):.3f},{dz+0.055})) | "
         f"mat(color=(0.2,0.9,0.3),emissive=(0.2,0.9,0.3),emission=2.5)")
    # hood flue check valve disc + exterior shaft; heater flue up
    cx, cy, cz = FLUE_CHECK_VALVE
    emit(f"checkvalve{n[0]} = cyl(0.085*r(16.5,17.5),0.03,"
         f"at=({X(cx):.3f},{Y(cy):.3f},{cz})) | rot(90,0,0) | "
         f"mat(color=(0.85,0.45,0.12),roughness=0.4)")
    box("flueshaft", *FLUE_SHAFT[:2], FLUE_SHAFT[2], FLUE_SHAFT[3],
        3.1, 0, "(0.60,0.58,0.55)", 0.8, grow="r(16.5,17.5)")
    tube("heaterflue", [(9650,10900,1.85),(9650,10900,2.92)], 0.055,
         "(0.70,0.72,0.74)", 16, 17)

def concealed():
    # 5-7 waterproof: wet floors + wall upstands (shower 1.8m, rest 0.3m)
    for (x, y, w, d) in [(8650,0,2100,3900),(0,4150,2100,2600),(5750,10600,4600,1600)]:
        strips("wp", x+40, y+40, w-80, d-80, 0.015, 0.036, WP, 5, 6.4, hide=True)
    for (x, y, w, d, h) in WP_UPTURNS:
        box("wpup", x, y, w, d, h, 0.04, WP, 0.6, grow="r(6,7)", hide=True)
    # 7-9 drainage PVC, slope down toward stack (z falls along flow)
    for i, route in enumerate(DRAIN_ROUTES):
        tube("drain", route, 0.055 if i in (0, 2) else 0.04, PVC,
             7 + i*0.15, 8.2 + i*0.15)
    for route in DRAIN_DROPS:
        tube("drain", route, 0.04, PVC, 7.8, 8.4)
    for (x, y) in FLOOR_DRAINS:
        emit(f"fdrain{n[0]} = sphere(0.09*r(8.4,9)*(1-r(22,23)),at=({X(x):.3f},{Y(y):.3f},0.06)) | "
             f"mat(color=(0.35,0.38,0.40),roughness=0.4)")
    # 9-11 water supply PPR hot/cold pair, ceiling route z=2.55
    for i, (route, col) in enumerate(PPR_ROUTES):
        tube("ppr", route, 0.032, col, 9 + (i % 3)*0.3, 10.2 + (i % 3)*0.4)
    # 11-12.4 electric trunks in screed (margin routes, bridge over PPR)
    for i, route in enumerate(ELEC_ROUTES):
        tube("elec", route, 0.026, ELEC, 11 + i*0.15, 12.2 + i*0.1)
    tube("dbfeed", DB_FEED, 0.026, ELEC, 11, 11.8)
    # 12.2-13.4 branch feeds: junction -> wall base -> vertical in wall
    # -> terminate in each plate back box (never through a plate face)
    for i, route in enumerate(SOCKET_FEEDS + SWITCH_FEEDS):
        tube("feed", route, 0.020, ELEC, 12.2 + i*0.04, 13.1 + i*0.02)
    # sockets (0.3m, kitchen 1.15m) + switches (1.3m): face proud of
    # wall face, back box in wall, feed already terminating behind
    for i, (x, y, z, o, nrm) in enumerate(SOCKETS, 1):
        plate(x, y, z, o, nrm, "socket")
        if i in IP44_SOCKETS: splash_cover(x, y, z, o, nrm)
    for i, (x, y, z, o, nrm) in enumerate(SWITCHES, 1):
        plate(x, y, z, o, nrm, "switch")
        if i in IP44_SWITCHES: splash_cover(x, y, z, o, nrm)
    tube("network", NETWORK_ROUTE, 0.018, NETWORKC, 12.4, 13.4)
    for (x, y, z, o, nrm) in NETWORK_PLATES:
        plate(x, y, z, o, nrm, "network")
    # 13.2-14.2 switch light circuits (teal, distinct from socket yellow)
    for i, route in enumerate(LIGHT_ROUTES):
        tube("lightwire", route, 0.020, LIGHT, 13.2 + i*0.12, 14.0 + i*0.05)
    box("dbbox", 8500, 150, 420, 60, 0.55, 1.5, "(0.85,0.86,0.85)", 0.4, grow="r(11,12)")
    # 13.5-16 floor heating serpentine coils (purple, pitch 200mm) + manifold
    for ri, zone in enumerate(HEATING_ZONES):
        tube("heat", heating_coil(zone), 0.026, HEAT,
             13.5 + ri*0.4, 15.2 + ri*0.16)
    box("manifold", 6900, 900, 500, 180, 0.45, 0.1, "(0.55,0.25,0.85)", 0.4, grow="r(13.5,14.5)", hide=True)
    hvac()
    flow_and_arrows()
    pressure_gauge()
    rodent_prevention()
    gas_system()
    # 25-27.5 FULL ceiling seal (after furniture, during tilt/dive):
    # SOLID opaque slab partition seals every room and stays
    # CLOSED for the whole film -- no cutaway, no sliding cover,
    # no transparency.  Pipes/ducts hidden in void above
    # (2.68-2.90), lights flush, access panels, bulkheads
    # enclose duct dips.  Second-pass reveal is an X-ray overlay
    # composited over these closed surfaces (gen_floorplan_full_film).
    def ceiling_box(name, x, y, w, d, z_bot, h, a, b, color,
                    alpha_keys=None, rough=0.85, extra=""):
        cx, cy = X(x + w/2), Y(y + d/2)
        mat_extra = extra
        if alpha_keys:
            mat_extra += f",alpha={alpha_keys}"
        # XY grows too: a zero-height slab anchored at its top
        # would otherwise cover the room before it seals
        emit(f"{name}{n[0]} = box({w/1000:.3f}*r({a},{b}),"
             f"{d/1000:.3f}*r({a},{b}),"
             f"{h:.3f}*r({a},{b}),at=({cx:.3f},{cy:.3f},0),"
             f"z0={z_bot+h:.3f}-{h:.3f}*r({a},{b})) | "
             f"mat(color={color},roughness={rough}{mat_extra})")
    for i, (x, y, w, d, rid) in enumerate(CEILING_SLABS):
        a, b = 25+i*0.08, 26.5+i*0.08
        ceiling_box("ceilslab", x, y, w, d, CEILING_Z[0],
                    CEILING_Z[1]-CEILING_Z[0], a, b,
                    "(0.96,0.95,0.93)")
    for (x, y, w, d) in DUCT_BULKHEADS:
        ceiling_box("bulkhead", x, y, w, d, 2.00, 0.60, 25.4, 26.8,
                    "(0.93,0.92,0.90)")
    for (x, y, w, d) in COVE_STRIPS:  # LED flush in living ceiling
        ceiling_box("covetrough", x, y-20, w, d+40, 2.575, 0.025,
                    26.5, 27.5, "(0.55,0.53,0.50)", rough=0.7)
        emit(f"led{n[0]} = box({w/1000:.3f},{d/1000:.3f},"
             f"0.015*r(26.5,27.5),at=({X(x+w/2):.3f},{Y(y+d/2):.3f},0),"
             f"z0={COVE_Z-0.015}) | mat(color=(1,0.85,0.6),"
             f"emissive=(1,0.8,0.55),emission=3)")
    for (x, y) in DOWNLIGHTS:  # flush downlights in slab bottom
        emit(f"downlight{n[0]} = cyl(0.09*r(26.5,27.5),0.05,"
             f"at=({X(x):.3f},{Y(y):.3f},2.585)) | "
             f"mat(color=(0.9,0.9,0.9),emissive=(1,0.9,0.72),emission=2)")
    for (x, y, w, d) in ACCESS_PANELS:  #检修口 flush in slab
        ceiling_box("accessframe", x-25, y-25, w+50, d+50, 2.575,
                    0.025, 26.5, 27.5, "(0.62,0.64,0.66)", rough=0.4)
        ceiling_box("accesspanel", x, y, w, d, 2.58, 0.02,
                    26.5, 27.5, "(0.88,0.87,0.85)", rough=0.5)

def _P(x, y, z): return (round(X(x),3), round(Y(y),3), z)
eye_top = tuple(round(v,4) for v in cam.EYE_TOP)
look_top = tuple(round(v,4) for v in cam.LOOK_TOP)
# First-person itinerary: enter, then EVERY room; in each space
# eye stops, look pans floor lines -> ceiling lines during the
# room 2s reveal (ROOMS), lines hide, walk on.  Eye z=1.6 walk.
def _K(t, ex, ey, lx, ly, lz=1.4):
    return (t, _P(ex, ey, 1.6), _P(lx, ly, lz))
CAMERA_KEYS = [
    (0, eye_top, look_top), (24, eye_top, look_top),
    (26, (-8,-40,28), (0,0.4,0.3)), (27, (-8,-40,28), (0,0.4,0.3)),
    (28.5, _P(7925,-3200,6), _P(7925,800,1.2)),
    _K(29.5, 7925,600, 7600,2800,1.5),
    _K(30.5, 7500,1800, 7500,3800,0.4),          # corridor reveal
    _K(32.5, 7500,1800, 7500,3800,2.4),
    _K(33.5, 7050,3125, 5200,1600,1.3),
    _K(34.5, 6400,3200, 4000,600,0.4),           # kitchen reveal
    _K(36.5, 6400,3200, 4000,600,2.4),
    _K(37.5, 7050,3125, 7800,5200,1.4),
    _K(38.5, 7600,4800, 8200,8200,1.4),
    _K(39.5, 7200,6800, 10400,9200,0.4),         # living reveal
    _K(41.5, 7200,6800, 10400,9200,2.4),
    _K(42.5, 9475,4700, 9475,3200,1.4),
    _K(43.5, 9475,3200, 9600,700,0.4),           # public bath reveal
    _K(45.5, 9475,3200, 9600,700,2.4),
    _K(46.5, 9475,4400, 10750,4200,1.4),
    _K(47.5, 10500,4200, 12800,2200,1.3),
    _K(48.0, 11200,4200, 12800,2200,1.3),
    _K(48.5, 11600,3400, 13200,1100,0.4),        # bed03 reveal
    _K(50.5, 11600,3400, 13200,1100,2.4),
    _K(51.0, 11200,4200, 10500,4800,1.3),
    _K(51.5, 10500,4200, 10500,5100,1.4),
    _K(52.5, 10500,5100, 12800,8200,1.3),
    _K(53.0, 11200,5100, 12800,8200,1.3),
    _K(53.5, 11600,5900, 13200,9000,0.4),        # bed04 reveal
    _K(55.5, 11600,5900, 13200,9000,2.4),
    _K(56.0, 11200,5100, 8200,7000,1.3),
    _K(56.5, 10500,5100, 8200,7600,1.4),
    _K(57.5, 8000,8200, 8000,11400,1.4),
    _K(58.5, 8000,10100, 9000,11000,1.4),
    _K(59.5, 6600,11700, 9800,10800,0.4),        # balcony reveal (gas)
    _K(61.5, 6600,11700, 9800,10800,1.8),
    _K(62.5, 8000,9800, 5400,6075,1.4),
    _K(63.5, 5450,6075, 3200,5200,1.3),
    _K(64.0, 4600,6075, 3200,5400,1.3),
    _K(64.5, 3550,5000, 2400,5600,0.4),          # dressing reveal
    _K(66.5, 3550,5000, 2400,5600,2.4),
    _K(67.5, 3200,4550, 3200,3300,1.3),
    _K(68.5, 3200,3300, 1400,1300,0.4),          # bed02 reveal
    _K(70.5, 3200,3300, 1400,1300,2.4),
    _K(71.0, 3200,4550, 3200,5600,1.3),
    _K(71.5, 3600,4550, 3000,6250,1.3),
    _K(72.5, 2750,6250, 900,5200,1.3),
    _K(73.0, 1650,6250, 1200,5400,1.3),
    _K(73.5, 1750,6450, 700,4600,0.4),           # main bath reveal
    _K(75.5, 1750,6450, 700,4600,2.4),
    _K(76.0, 1650,6250, 2800,6250,1.3),
    _K(76.5, 2800,6250, 3400,8200,1.3),
    _K(77.5, 4600,7400, 1800,9000,0.4),          # main bed reveal
    _K(79.5, 4600,7400, 1800,9000,2.4),
    _K(81, 4600,7400, 1700,10400,1.5),
]
# Architectural two-point perspective for the walk: camera
# stays LEVEL (look z = eye z = 1.6, pitch 0) so vertical pipes/
# walls stay vertical on screen (no keystone slant); floor ->
# ceiling reveal is a shift-lens principal-point move instead
# of pitching.  shift_y -0.45 looks down, +0.5 looks up.
CAMERA_KEYS = [(t, e, (l[0], l[1], 1.6) if t >= 29.5 else l)
               for t, e, l in CAMERA_KEYS]
SHIFT_KEYS = [(0, 0.0), (29.5, 0.0)]
for _rid, _nm, _rect, _rs in ROOMS:
    SHIFT_KEYS += [(_rs, -0.45), (_rs+1.0, 0.8), (_rs+2.0, 0.15)]
SHIFT_KEYS.append((90, 0.15))
globals()["CAMERA_KEYS"] = CAMERA_KEYS
globals()["SHIFT_KEYS"] = SHIFT_KEYS

def main():
    lines.append("# floorplan_hq160 2D->3D: plan -> walls grow -> furnished dollhouse")
    lines.append("t0 = 0")
    lines.append('def r(a,b) = ease(min(1,max(0.001,(t+t0-a)/(b-a))),"smooth")')
    lines.append("smooth(30)")
    # slab + floors (room flooring colours from 2D)
    box("slab", -130, -130, 14660, 10860, 0.12, -0.12, "(0.90,0.88,0.84)", 0.95)
    box("slab", 5670, 10500, 4760, 1780, 0.12, -0.12, "(0.90,0.88,0.84)", 0.95)
    floors = [
        (0, 0, 14400, 10600, "(0.93,0.90,0.85)"),          # tile base
        (0, 0, 3650, 4150, "(0.88,0.76,0.60)"),            # 卧02 wood
        (3650, 0, 3150, 3550, "(0.80,0.88,0.89)"),         # kitchen
        (8650, 0, 2100, 3900, "(0.78,0.86,0.88)"),         # 公卫 wet
        (10750, 0, 3650, 4650, "(0.88,0.76,0.60)"),        # 卧03
        (10750, 4650, 3650, 5950, "(0.88,0.76,0.60)"),     # 卧04
        (0, 4150, 2100, 2600, "(0.78,0.86,0.88)"),         # 主卫
        (2100, 4150, 2900, 2600, "(0.88,0.76,0.60)"),      # dressing
        (0, 6750, 5000, 3850, "(0.88,0.76,0.60)"),         # 主卧
        (5750, 10600, 4600, 1600, "(0.85,0.74,0.60)"),     # balcony
    ]
    # Anti z-fighting: tile base top z=0.020, room floors sit on it
    # (z0=0.020, top 0.035) so no two visible floor tops are coplanar.
    # Balcony floor has no base under it: same top height for consistency.
    for i, (x, y, w, d, c) in enumerate(floors):
        if i == 0:
            box("floor", x, y, w, d, 0.02, 0, c, 0.75)
        else:
            box("floor", x, y, w, d, 0.015, 0.02, c, 0.75)
    t_out, t_in = 260, 180
    # walls from WALLS data + types (plan/3D sync): exterior/load
    # dark, partition grey, removable warm; south wall full height
    for (x1, y1, x2, y2, t, ops), wt in zip(WALLS, WALL_TYPES):
        wall(x1, y1, x2, y2, t, ops, inside=-1 if y1 == 10600 else 1,
             wtype=wt)
    wall(5750, 10600, 5750, 12200, 160, h=1.05, wtype="partition")
    wall(10350, 10600, 10350, 12200, 160, h=1.05, wtype="partition")
    wall(5750, 12200, 10350, 12200, 160, h=1.05, wtype="partition")
    # door leaves (closed, in opening plane)
    door_unit(7450, 0, 950, True, t_out, open_t=27.5, angle=105, front=True,
              color="(0.38,0.29,0.22)")  # front door opens for entry
    door_unit(2750, 4150, 900, True, t_in, open_t=67, angle=105)
    door_unit(9050, 3900, 850, True, t_in, open_t=42, angle=105)
    door_unit(10750, 3750, 900, False, t_in, open_t=47, angle=105)
    door_unit(10750, 4650, 900, False, t_in, open_t=52, angle=105)
    door_unit(2100, 5850, 800, False, t_in, open_t=72, angle=-105,
              color=DOOR_COLORS[MAIN_BATH_DOOR],
              panel_color="(0.11,0.34,0.41)",
              frame_color="(0.10,0.30,0.37)")  # main-bath door: teal, distinct
    door_unit(5000, 5600, 950, False, t_in, open_t=63, angle=-105)  # dressing, swings inward
    door_unit(6800, 2700, 850, False, t_in, open_t=33, angle=-105)  # kitchen, swings inward
    for (x1, y1, x2, y2) in BEAMS:  # structural beams, bottom 2.30m
        if y1 == y2:
            box("beam", min(x1,x2), y1-120, abs(x2-x1), 240, 0.6, BEAM_BOTTOM,
                "(0.45,0.43,0.40)", 0.9, grow="r(2,5)")
        else:
            box("beam", x1-120, min(y1,y2), 240, abs(y2-y1), 0.6, BEAM_BOTTOM,
                "(0.45,0.43,0.40)", 0.9, grow="r(2,5)")
    concealed()
    # furniture paired with 2D symbols (same footprints as gen_floorplan_hq)
    desk(1750, 130, 1400, 600); plant(3380, 430, 240)
    bed(170, 1180, 2100, 1600, "(0.72,0.80,0.75)", "left")
    wardrobe(170, 3650, 2300, 500, "north")
    # kitchen cabinets built 43-46s (walkthrough sequence, after TV wall)
    box("counter", 3820, 130, 2800, 640, 0.9, 0, "(0.85,0.87,0.86)", grow="r(22,23.5)")
    box("countertop", 3800, 110, 2840, 680, 0.05, 0.9, "(0.45,0.42,0.40)", grow="r(22.5,24)")
    box("wallcab", 3820, 130, 2800, 350, 0.8, 1.5, "(0.80,0.68,0.52)", grow="r(22.5,24)")
    box("fridge", 6100, 130, 640, 900, 1.85, 0, "(0.78,0.82,0.81)", grow="r(22.2,23.8)")
    box("counter", 3820, 770, 700, 2400, 0.9, 0, "(0.85,0.87,0.86)", grow="r(22,23.5)")
    box("wallcab", 3820, 770, 350, 2400, 0.8, 1.5, "(0.80,0.68,0.52)", grow="r(22.5,24)")
    box("stove", 3860, 1050, 620, 1080, 0.92, 0, "(0.25,0.25,0.27)",
        grow="r(22.2,23.8)")
    box("hood", 3800, 1020, 740, 1140, 0.09, 1.78, "(0.70,0.72,0.74)",
        0.35, grow="r(22.5,24)", mat_extra=",metallic=0.7")
    box("hoodchimney", 4020, 1440, 300, 300, 0.73, 1.87,
        "(0.70,0.72,0.74)", 0.35, grow="r(22.8,24)",
        mat_extra=",metallic=0.7")
    bath(9450, 130, 1180, 1450)
    box("basin", 8820, 1080, 600, 540, 0.85, 0, WHITE, drop="r(22,24)")
    box("toilet", 9480, 1980, 700, 450, 0.45, 0, WHITE, drop="r(22,24)")
    desk(11020, 130, 1400, 600)
    bed(11880, 1280, 2150, 1600, "(0.86,0.72,0.58)", "right")
    wardrobe(12100, 4050, 2100, 600, "north")
    wardrobe(12100, 4650, 2100, 600, "south"); desk(12580, 5680, 1500, 600)
    bed(11880, 7920, 2150, 1600, "(0.73,0.79,0.84)", "right")
    plant(11280, 10180, 260)
    bath(130, 4280, 1020, 1250, "east")
    box("basin", 1240, 4420, 740, 520, 0.85, 0, WHITE, drop="r(22,24)")
    box("toilet", 280, 5620, 450, 700, 0.45, 0, WHITE, drop="r(22,24)")
    wardrobe(2100, 4150, 600, 580, "east"); wardrobe(2100, 4750, 600, 550, "east")
    wardrobe(4400, 4150, 600, 1200, "west")
    bed(170, 7920, 2200, 1700, "(0.68,0.78,0.79)", "left")
    plant(4580, 10180, 280)
    wardrobe(8250, 2050, 400, 1650, "west")  # shoe cabinet, wardrobe seq
    # dining
    box("dtable", 5900, 5050, 1800, 1000, 0.06, 0.72, WOOD, drop="r(22,24)")
    box("dleg", 6000, 5150, 1600, 800, 0.72, 0, "(0.60,0.48,0.36)", drop="r(22,24)")
    for i in range(3):
        box("chair", 6000+i*600, 4620, 450, 450, 0.9, 0, "(0.80,0.68,0.52)", drop="r(22,24)")
        box("chair", 6000+i*600, 6180, 450, 450, 0.9, 0, "(0.80,0.68,0.52)", drop="r(22,24)")
    # living: rug, sofa, coffee table, tv
    box("rug", 5520, 7320, 4350, 3150, 0.02, 0.035, "(0.89,0.91,0.85)", drop="r(22,24)")
    box("sofa", 5620, 7480, 1000, 2820, 0.45, 0, "(0.85,0.83,0.76)", drop="r(22,24)")
    box("sofaback", 5620, 7480, 280, 2820, 0.95, 0, "(0.82,0.80,0.72)", drop="r(22,24)")
    box("sofaarm", 5620, 7480, 1780, 300, 0.70, 0, "(0.82,0.80,0.72)", drop="r(22,24)")
    box("sofaarm", 5620, 10000, 1780, 300, 0.70, 0, "(0.82,0.80,0.72)", drop="r(22,24)")
    box("coffee", 7720, 7980, 820, 1820, 0.40, 0, "(0.77,0.60,0.42)", drop="r(22,24)")
    # TV wall built 35-38s: back panel + slats, then console + screen
    box("tvpanel", 10580, 7400, 80, 3600, 2.55, 0, "(0.62,0.52,0.40)", 0.7, grow="r(22,23.5)")
    for i in range(9):
        box("tvslat", 10545, 7520+i*390, 35, 90, 2.55, 0, "(0.50,0.40,0.29)", 0.7,
            grow=f"r({22.2+i*0.12:.2f},{23.5+i*0.08:.2f})")
    box("tvconsole", 10100, 7620, 450, 3200, 0.45, 0, WOOD, grow="r(22.5,24)")
    box("tv", 10260, 8000, 80, 2400, 1.35, 0.55, "(0.12,0.13,0.15)", 0.3, grow="r(23,24.5)")
    plant(10320, 7150, 280)
    # balcony set
    box("btable", 8850, 11200, 800, 800, 0.06, 0.68, WHITE, drop="r(22,24)")
    box("bchair", 8450, 11300, 450, 600, 0.85, 0, "(0.80,0.68,0.52)", drop="r(22,24)")
    box("bchair", 9750, 11300, 450, 600, 0.85, 0, "(0.80,0.68,0.52)", drop="r(22,24)")
    plant(6180, 11400, 300); plant(10050, 11400, 230)
    # ceiling lamps + lights on at end
    for lx, ly in LAMPS:
        emit(f"lamp{n[0]} = sphere(0.09*r(26.5,27.5),at=({X(lx):.2f},{Y(ly):.2f},2.56)) | "
             f"mat(color=(1,1,1),emissive=(1,0.9,0.72),emission=7)")
        emit(f'light("point",at=({X(lx):.2f},{Y(ly):.2f},2.45),'
             f'power=keys(t+t0,[(0,0),(28,0),(29,18),(90,18)]),color=(1,0.9,0.72))')
    lines.append('light("sun",at=(-8,-10,14),look=(0,0,0),power=4.2,color=(1,0.96,0.90))')
    # Shared camera (camera2d3d.py) top-down ortho through concealed
    # works; tilt dollhouse 24-26; dive over the roof to the front
    # door 26-29.5 (ortho->perspective, fov 24->55); then FIRST-PERSON
    # walkthrough eye height 1.6m: enter front door, living (TV wall
    # builds 35-38), kitchen (cabinets 43-46), dressing (wardrobes
    # 51-54).  Path centred on door openings, no wall clipping
    # (checked in check_concealed_constraints.py CAMERA_KEYS).
    lines.append('world(top="#faf7f0",horizon="#faf7f0",bottom="#faf7f0",strength=0.9)')
    # Shanghai equirect skybox: strength 0 through plan/concealed/
    # dollhouse (paper background), fades in on the dive so the
    # first-person window/exterior view sees the skyline.
    # rotation=90 puts the panorama centre facing south windows.
    lines.append('skybox("bench/shots/assets/shanghai_skybox.png",'
                 'rotation=90,strength=keys(t+t0,[(0,0),(26,0),'
                 '(29.5,1),(90,1)]))')
    eye_keys = ",".join(f"({t},{e})" for t, e, l in CAMERA_KEYS)
    look_keys = ",".join(f"({t},{l})" for t, e, l in CAMERA_KEYS)
    shift_keys = ",".join(f"({t},{v})" for t, v in SHIFT_KEYS)
    lines.append(f"camera(keys(t+t0,[{eye_keys}],ease=\"smooth\"),"
                 f"keys(t+t0,[{look_keys}],ease=\"smooth\"),"
                 f"fov=keys(t+t0,[(0,24.1),(26,24.1),(29.5,55),(90,55)]),"
                 f"shift_y=keys(t+t0,[{shift_keys}],ease=\"smooth\"),"
                 f"ortho=keys(t+t0,[(0,{cam.ORTHO_EXTENT_M}),(26,{cam.ORTHO_EXTENT_M}),(29.5,0),(56,0)]))")
    lines.append(f"render(size=(720,720),spp=16,frames={int(T_END*12)},fps=12,ground=false,exposure=1.05)")
    out = os.path.join(HERE, "floorplan_3d.pipe")
    with open(out, "w") as f:
        f.write("\n".join(lines) + "\n")
    print(f"wrote {out} {len(lines)} lines")

if __name__ == "__main__":
    main()
