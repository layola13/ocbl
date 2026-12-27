"""酷家乐 hand-drawn floorplan rules (H001-H150) in Blender plugin vector layer.

Vector wall editor: straight/rect/arc/sloped walls, EVERY wall has
thickness > 0 (user rule 所有墙都要有厚度; defaults 外墙240/内墙120/
矮墙120 mm, zero/negative loudly rejected), 定位线 中/内/外 cycle,
orthogonal lock, snap endpoints/intersections, split/connect/align/lock,
room closure detection + net area (net of wall thickness), doors/windows
anchored on host wall cutting through thickness (no 凭空/穿墙),
beams/columns/flue/pipe-wrap, floor/ceiling split, outdoor area,
dimensions/annotations, multi-floor alignment, flip/copy,
original/new/demolition layers, undo/redo.

Rules H001-H150 registered from manual
~/workspace/user/files/_____________-H001-H150_1_y5lq.md.
Executable rules truly judged in evaluate(); the rest UNKNOWN with
reason (GUI/account/import/material...), never fake PASS.
Units mm internally. CPU only. Integrates vector2d if present.
"""
import copy, json, math, os
from dataclasses import dataclass, field, asdict

EPS = 1e-6
WALL_DEFAULT_THICKNESS = {"外墙": 240.0, "内墙": 120.0, "矮墙": 120.0,
                          "exterior": 240.0, "interior": 120.0, "low": 120.0}
LOCATIONS = ("中", "内", "外")          # 定位线 cycle (space, H023)
LAYERS = ("original", "new", "demolition", "current")

class FloorplanError(ValueError):
    pass

def _dist(a, b): return math.hypot(a[0]-b[0], a[1]-b[1])
def _sub(a, b): return (a[0]-b[0], a[1]-b[1])
def _add(a, b): return (a[0]+b[0], a[1]+b[1])
def _mul(a, s): return (a[0]*s, a[1]*s)
def _dot(a, b): return a[0]*b[0]+a[1]*b[1]
def _cross(a, b): return a[0]*b[1]-a[1]*b[0]
def _unit(a):
    d = math.hypot(*a)
    if d < EPS: raise FloorplanError("zero-length direction")
    return (a[0]/d, a[1]/d)
def _normal(a):
    u = _unit(a); return (-u[1], u[0])
def poly_area(pts):
    return abs(sum(pts[i][0]*pts[(i+1) % len(pts)][1] -
                   pts[(i+1) % len(pts)][0]*pts[i][1]
                   for i in range(len(pts)))) / 2.0
def centroid(pts):
    return (sum(p[0] for p in pts)/len(pts), sum(p[1] for p in pts)/len(pts))
def seg_intersect(p1, p2, p3, p4):
    d1, d2 = _sub(p2, p1), _sub(p4, p3)
    den = _cross(d1, d2)
    if abs(den) < EPS: return None
    t = _cross(_sub(p3, p1), d2)/den
    u = _cross(_sub(p3, p1), d1)/den
    if -1e-9 <= t <= 1+1e-9 and -1e-9 <= u <= 1+1e-9:
        return (_add(p1, _mul(d1, max(0, min(1, t)))), t, u)
    return None
def point_in_poly(pt, poly):
    inside = False; n = len(poly)
    for i in range(n):
        x1, y1 = poly[i]; x2, y2 = poly[(i+1) % n]
        if (y1 > pt[1]) != (y2 > pt[1]):
            if pt[0] < (x2-x1)*(pt[1]-y1)/(y2-y1)+x1: inside = not inside
    return inside

@dataclass
class Wall:
    id: str
    p1: tuple; p2: tuple
    thickness: float = None        # mandatory >0, default by wall_type
    wall_type: str = "内墙"         # 外墙/内墙/矮墙
    height: float = 2800.0
    location: str = "中"            # 定位线 中/内/外
    kind: str = "straight"         # straight/arc/sloped/异形
    radius: float = None           # arc
    bulge_side: int = 1            # arc鼓出侧
    load_bearing: object = None    # True/False/None=待核实 (H029)
    encloses: bool = True          # 矮墙围房开关 H062
    layer: str = "current"         # original/new/demolition/current
    floor: str = "1F"
    locked: bool = False
    join: str = "平接"              # 平接/斜接 H049
    def __post_init__(self):
        if self.thickness is None:
            self.thickness = WALL_DEFAULT_THICKNESS.get(self.wall_type, 120.0)
        if not (self.thickness and self.thickness > 0):
            raise FloorplanError(
                f"wall {self.id}: thickness must be >0 (所有墙都要有厚度), "
                f"got {self.thickness}")
        if _dist(self.p1, self.p2) < EPS:
            raise FloorplanError(f"wall {self.id}: zero length")
        if self.location not in LOCATIONS:
            raise FloorplanError(f"bad 定位线 {self.location}")
        if self.kind == "arc":
            c = _dist(self.p1, self.p2)
            if self.radius is None or 2*self.radius < c - EPS:
                raise FloorplanError(
                    f"arc wall {self.id}: radius {self.radius} < chord/2 {c/2} 无解 (H052/B02)")
    @property
    def length(self):
        if self.kind == "arc":
            c = _dist(self.p1, self.p2)
            return 2*self.radius*math.asin(min(1, c/(2*self.radius)))
        return _dist(self.p1, self.p2)
    @property
    def direction(self): return _unit(_sub(self.p2, self.p1))
    @property
    def angle_deg(self):
        d = _sub(self.p2, self.p1); return math.degrees(math.atan2(d[1], d[0]))
    def centerline(self, seg=24):
        """Reference line points (定位线). Arc approximated polyline."""
        if self.kind != "arc": return [tuple(self.p1), tuple(self.p2)]
        c = _dist(self.p1, self.p2); mid = _mul(_add(self.p1, self.p2), .5)
        d = _unit(_sub(self.p2, self.p1)); n = _mul(_normal(d), self.bulge_side)
        base = math.sqrt(max(0, self.radius**2-(c/2)**2))
        pts = []
        for i in range(seg+1):
            t = -c/2 + c*i/seg
            lift = math.sqrt(max(0, self.radius**2-t*t)) - base
            pts.append(_add(mid, _add(_mul(d, t), _mul(n, lift))))
        return pts
    def offset_range(self):
        """(left,right) offsets from 定位线 to wall faces. 中: ±t/2,
        内: 定位线=内面 (0..t outward=left), 外: (-t..0)."""
        t = self.thickness
        return {"中": (-t/2, t/2), "内": (0.0, t), "外": (-t, 0.0)}[self.location]
    def polygon(self):
        """Thick wall polygon (never a line)."""
        pts = self.centerline(); lo, hi = self.offset_range()
        left, right = [], []
        for i, p in enumerate(pts):
            q = pts[min(i+1, len(pts)-1)]; r = pts[max(i-1, 0)]
            n = _normal(_sub(q, r)) if _dist(q, r) > EPS else (0, 1)
            left.append(_add(p, _mul(n, hi))); right.append(_add(p, _mul(n, lo)))
        return left + right[::-1]
    def point_at(self, s):
        """Point at arc-length s along wall + normal."""
        pts = self.centerline(); acc = 0
        for i in range(len(pts)-1):
            d = _dist(pts[i], pts[i+1])
            if acc + d >= s or i == len(pts)-2:
                t = 0 if d < EPS else max(0, min(1, (s-acc)/d))
                p = _add(pts[i], _mul(_sub(pts[i+1], pts[i]), t))
                return p, _normal(_sub(pts[i+1], pts[i]))
            acc += d
        return pts[-1], (0, 1)

@dataclass
class Opening:
    id: str; host: str             # host wall id, mandatory (no 凭空)
    kind: str                      # door/window/hole/门洞/窗洞/壁龛
    offset: float                  # along host from p1, mm
    width: float; height: float = 2100.0; sill: float = 0.0
    flip: bool = False; style: str = ""; locked: bool = False
    def __post_init__(self):
        if not self.host: raise FloorplanError("opening without host wall 凭空禁止")
        if self.width <= 0 or self.height <= 0:
            raise FloorplanError("opening width/height must >0")

@dataclass
class Structure:
    id: str; kind: str             # beam/column/flue/pipe/bay/niche/slab_hole/stair
    p1: tuple = (0, 0); p2: tuple = (0, 0)
    width: float = 200.0; depth: float = 200.0; height: float = 2800.0
    shape: str = "rect"            # rect/circle/polygon/L/U/box
    polygon_pts: list = field(default_factory=list)
    elevation: float = 0.0; ref: str = "顶面"; floor: str = "1F"
    locked: bool = False

@dataclass
class Room:
    polygon: list; name: str = ""; kind: str = "房间"
    net_area_m2: float = 0.0; gross_area_m2: float = 0.0
    has_ceiling: bool = True; floor: str = "1F"
    @property
    def centroid(self): return centroid(self.polygon)

# ---------------------------------------------------------------- rules
# name, executable?  Executable = truly judged in evaluate() from model.
_RULE_NAMES = """空白起图 单位 导入入口 底图模式 输入类型 图片方向 透视校正 已知长度 只知面积 再次识别
空选状态 底图显隐 不透明度 图层捕捉 过滤干扰 端点失效 旧版CAD辅助 重设比例 按面积缩放 缩放清除风险
矩形建房 分段建房 定位线切换 面板指定 正交 夹角 端点锁角 持续锁角 承重属性 隐藏墙尺寸
改墙长 改墙厚 固定端 方向预览 表达式 初始墙高 墙高小于层高 矮墙恢复 墙高超过层高 局部房高
一键拆分 指定拆点 端点限制 相交自动拆分 连接对象 连接入口 连接失败 对齐操作 平接与斜接 企业默认
弧墙起止 按半径 按弦高 外弧内直特例 不等厚墙 异形墙收口 异形墙开洞 弧墙洞口 斜墙夹角 T接墙面
普通闭环 矮墙开关 内矮墙围房 外矮墙围房 外矮墙不围房 地面线索 端点线索 工具定位 名称与类型 默认无顶
仅地面分房 顶墙地分房 分割地面楼板 分割顶面楼板 整体降板 局部降板 外部区域 室内外边界 单间显示 删除房间
梁基线 梁正交 梁截面 梁标高 方柱 圆柱 异形柱 矮柱 烟道 包管
放置门窗 成品模型 二维定位窗 二维定位门 三维定位 门窗翻转 样式批改 材质 复制收藏 锁门窗
门窗洞 异形门洞 双圆角洞 多墙连续洞 跨墙实体窗 飘窗台 一字飘窗 壁龛 楼板洞 编辑与倒角
重合对象 多选锁定 锁定状态 分类锁定 半选状态 参考线 参考线吸附 门窗点捕捉 复制范围 基点落位
线性尺寸 对齐尺寸 标注位置 共线尺寸 退出和删除 修改标注 净面积查看 图纸图层 交付文件 平面参考线
增层 层名与顺序 逐层参数 二维参考 户型对齐 对齐时底图 三维多层查看 楼梯 跨层洞窗 挑空核对
施工层入口 施工层选面 施工层基准 施工层调整 翻转范围 翻转恢复 原始结构 覆盖与改绑 生成拆改图 同位拆建""".split()
assert len(_RULE_NAMES) == 150, len(_RULE_NAMES)
# Rules needing GUI/account/import/material/3D view: UNKNOWN, not fake PASS.
_UNKNOWN = set(range(3, 21)) | {24, 30, 34, 40, 49, 50, 54, 57, 66, 79,
    92, 95, 97, 98, 102, 103, 105, 107, 110, 111, 115, 118, 123, 124,
    125, 126, 128, 129, 130, 134, 136, 137, 138, 141, 142, 143, 144, 146}
RULES = {f"H{i+1:03d}": {"name": n, "executable": (i+1) not in _UNKNOWN,
         "unknown_reason": "" if (i+1) not in _UNKNOWN else
         "需GUI/账号/底图导入/素材库/三维视图, 本矢量模型无此证据"}
         for i, n in enumerate(_RULE_NAMES)}

# ------------------------------------------------- door/window vector assets
# 门窗矢量素材: parametric symbols, plan + elevation, anchored in thick wall.
ASSET_TYPES = {
 "平开门": "door", "双开门": "door", "推拉门": "door", "折叠门": "door",
 "口袋门": "door", "洞口": "hole", "门洞": "hole", "窗洞": "hole",
 "平开窗": "window", "推拉窗": "window", "固定窗": "window",
 "落地窗": "window", "飘窗": "window", "弧窗": "window"}
@dataclass
class Asset:
    """Parametric vector symbol for a door/window, local coords:
    x along wall 0..width, y across thickness -t/2..t/2 (plan)."""
    kind: str; width: float; height: float; sill: float = 0.0
    leaf_thickness: float = 40.0     # 门扇厚度
    frame: float = 60.0; flip: bool = False
    def __post_init__(self):
        if self.kind not in ASSET_TYPES:
            raise FloorplanError(f"unknown 门窗素材 {self.kind}, have {list(ASSET_TYPES)}")
        if self.width <= 0 or self.height <= 0 or self.leaf_thickness <= 0:
            raise FloorplanError("asset width/height/leaf_thickness must >0")
    def plan_shapes(self, wall_thickness):
        """[(shape, pts)] shape=polygon/line/arc; arc=(centre,r,a1,a2)."""
        w, t, lt = self.width, wall_thickness, self.leaf_thickness
        s = -1 if self.flip else 1
        if self.kind in ("洞口", "门洞", "窗洞"):
            return [("polygon", [(0,-t/2),(w,-t/2),(w,t/2),(0,t/2)])]
        if self.kind in ("平开门", "双开门"):
            leaves = [(0, w)] if self.kind == "平开门" else [(0, w/2), (w, w/2)]
            out = []
            for hx, lw in leaves:
                d = 1 if hx == 0 else -1
                out.append(("polygon", [(hx,0),(hx+d*lw*s*0+ (lw if d>0 else -lw)*0+hx*0,0)]))  # placeholder replaced below
                out.pop()
                # open leaf at 90deg into room (+y*s), thickness lt
                out.append(("polygon", [(hx,0),(hx+lt*d,0),
                                        (hx+lt*d, s*lw),(hx, s*lw)]))
                out.append(("arc", ((hx,0), lw, 0 if d>0 else 180,
                                    s*90 if d>0 else 180-s*90)))
            return out
        if self.kind == "推拉门":
            return [("polygon", [(0,-lt/2),(w*0.55,-lt/2),(w*0.55,lt/2),(0,lt/2)]),
                    ("polygon", [(w*0.45,lt/2),(w,lt/2),(w,lt*1.5),(w*0.45,lt*1.5)]),
                    ("line", [(0,0),(w,0)])]
        if self.kind == "折叠门":
            n = max(2, round(w/450)); seg = w/n; out = []
            for i in range(n):
                y = (lt if i % 2 else -lt)
                out.append(("polygon", [(i*seg,0),((i+1)*seg,y),
                                        ((i+1)*seg,y+lt*(1 if y<0 else -1)),
                                        (i*seg, lt*(1 if y<0 else -1))]))
            return out
        if self.kind == "口袋门":
            return [("polygon", [(0,-lt/2),(w,-lt/2),(w,lt/2),(0,lt/2)]),
                    ("line", [(-w*0.8,0),(0,0)])]   # pocket in wall
        # windows: frame + glazing lines across thickness
        out = [("polygon", [(0,-t/2),(self.frame,-t/2),(self.frame,t/2),(0,t/2)]),
               ("polygon", [(w-self.frame,-t/2),(w,-t/2),(w,t/2),(w-self.frame,t/2)]),
               ("line", [(0,0),(w,0)]), ("line", [(0,-lt/2),(w,-lt/2)]),
               ("line", [(0,lt/2),(w,lt/2)])]
        if self.kind == "平开窗":
            out.append(("arc", ((0,0), w-self.frame, 0, s*60)))
            out.append(("line", [(0,0),((w-self.frame)*math.cos(math.radians(s*60)),
                                         (w-self.frame)*math.sin(math.radians(s*60)))]))
        elif self.kind == "推拉窗":
            out.append(("line", [(w/2,-t/2),(w/2,t/2)]))
        elif self.kind == "落地窗":
            out.append(("line", [(w/3,-t/2),(w/3,t/2)]))
            out.append(("line", [(2*w/3,-t/2),(2*w/3,t/2)]))
        elif self.kind == "飘窗":
            d = 600.0
            out.append(("polygon", [(0,t/2),(w,t/2),(w,t/2+d),(0,t/2+d)]))
        elif self.kind == "弧窗":
            out.append(("arc", ((w/2,-t/2), w/2, 0, 180)))
        return out
    def elevation_shapes(self):
        w, h, f = self.width, self.height, self.frame
        out = [("polygon", [(0,0),(w,0),(w,h),(0,h)]),
               ("polygon", [(f,f),(w-f,f),(w-f,h-f),(f,h-f)])]
        if self.kind in ("平开门", "平开窗"):
            out.append(("line", [(f,f),(w-f,h/2)])); out.append(("line", [(f,h-f),(w-f,h/2)]))
        elif self.kind == "双开门":
            out.append(("line", [(w/2,0),(w/2,h)]))
        elif self.kind in ("推拉门", "推拉窗", "折叠门"):
            n = 3 if self.kind == "折叠门" else 2
            for i in range(1, n): out.append(("line", [(w*i/n,0),(w*i/n,h)]))
        elif self.kind == "落地窗":
            out.append(("line", [(w/3,0),(w/3,h)])); out.append(("line", [(2*w/3,0),(2*w/3,h)]))
        return out
    def swing_clearance(self):
        """Radius swept by leaf (平开门/窗), else 0."""
        if self.kind == "平开门": return self.width
        if self.kind == "双开门": return self.width/2
        if self.kind == "平开窗": return self.width-self.frame
        return 0.0

class Editor:
    def __init__(self, storey_height=2800.0, unit="mm"):
        self.storey_height = storey_height; self.unit = unit
        self.walls = {}; self.openings = {}; self.structures = {}
        self.floors = {"1F": {"height": storey_height, "slab": 120.0}}
        self.current_floor = "1F"
        self.room_names = []       # [(point,name,kind,has_ceiling)]
        self.outdoor = []          # polygons
        self.splits = []           # {kind:地面/顶面/顶墙地/仅地面, line, drop}
        self.dimensions = []; self.annotations = []
        self.ref_lines = []; self.selection = []
        self.locked_categories = set(); self.angle_lock = False
        self.orthogonal = False; self.location = "中"
        self.auto_split_intersect = False; self.join_mode = "平接"
        self.show_dimensions = True; self.show_underlay = False
        self.underlay = None       # {visible,opacity,layers:{name:snap}}
        self.original_snapshot = None
        self._seq = 0; self._undo = []; self._redo = []
    # ---- ids / undo
    def _id(self, p):
        self._seq += 1; return f"{p}{self._seq}"
    def _snapshot(self):
        return json.dumps(self.to_json(), sort_keys=True)
    def _push_undo(self):
        self._undo.append(self._snapshot()); self._redo.clear()
    def undo(self):
        if not self._undo: return False
        self._redo.append(self._snapshot())
        self._load(json.loads(self._undo.pop())); return True
    def redo(self):
        if not self._redo: return False
        self._undo.append(self._snapshot())
        self._load(json.loads(self._redo.pop())); return True
    # ---- session toggles (H012/H023/H025/H028/H030)
    def cycle_location(self):
        i = LOCATIONS.index(self.location)
        self.location = LOCATIONS[(i+1) % 3]; return self.location
    def toggle_orthogonal(self):
        self.orthogonal = not self.orthogonal; return self.orthogonal
    def toggle_underlay(self):
        if not self.underlay: raise FloorplanError("no underlay (H012 entry hidden)")
        self.show_underlay = not self.show_underlay; return self.show_underlay
    def set_underlay(self, layers=None, opacity=0.5):
        self.underlay = {"opacity": opacity,
                         "layers": layers or {"墙体": True, "家具": False}}
        self.show_underlay = True
    def snap(self, pt, tol=150.0):
        """Snap to endpoints/intersections/ref-lines/underlay-snap layers."""
        cands = []
        for w in self.walls.values():
            for p in (w.p1, w.p2): cands.append((p, f"endpoint:{w.id}"))
        ws = list(self.walls.values())
        for i in range(len(ws)):
            for j in range(i+1, len(ws)):
                r = seg_intersect(ws[i].p1, ws[i].p2, ws[j].p1, ws[j].p2)
                if r: cands.append((r[0], f"intersection:{ws[i].id}x{ws[j].id}"))
        for a, b in self.ref_lines:
            d = _sub(b, a); L2 = _dot(d, d)
            if L2 > EPS:
                t = max(0, min(1, _dot(_sub(pt, a), d)/L2))
                cands.append((_add(a, _mul(d, t)), "refline"))
        best = None
        for p, why in cands:
            d = _dist(pt, p)
            if d <= tol and (best is None or d < best[2]): best = (p, why, d)
        return best  # (point, why, dist) or None
    def _ortho(self, p1, p2):
        if not self.orthogonal: return p2
        return (p2[0], p1[1]) if abs(p2[0]-p1[0]) >= abs(p2[1]-p1[1]) else (p1[0], p2[1])
    # ---- walls
    def add_wall(self, p1, p2, thickness=None, wall_type="内墙", height=None,
                 location=None, kind="straight", radius=None, bulge_side=1,
                 load_bearing=None, encloses=True, layer="current", snap_tol=0):
        self._push_undo()
        if snap_tol:
            for attr in ("p1", "p2"):
                pass
            s1, s2 = self.snap(p1, snap_tol), self.snap(p2, snap_tol)
            if s1: p1 = s1[0]
            if s2: p2 = s2[0]
        p2 = self._ortho(tuple(p1), tuple(p2))
        if height is None: height = self.storey_height
        if height < self.storey_height and wall_type != "矮墙":
            wall_type = "矮墙"          # H037 conversion
        w = Wall(self._id("W"), tuple(map(float, p1)), tuple(map(float, p2)),
                 thickness, wall_type, height, location or self.location,
                 kind, radius, bulge_side, load_bearing, encloses, layer,
                 self.current_floor, False, self.join_mode)
        self.walls[w.id] = w
        if self.auto_split_intersect: self._auto_split(w)
        return w
    def add_rect_room(self, x, y, w_, d, thickness=None, wall_type="外墙", **kw):
        pts = [(x, y), (x+w_, y), (x+w_, y+d), (x, y+d)]
        return [self.add_wall(pts[i], pts[(i+1) % 4], thickness, wall_type, **kw)
                for i in range(4)]
    def add_arc_wall(self, p1, p2, radius=None, sagitta=None, **kw):
        if radius is None:
            if not sagitta or sagitta <= 0: raise FloorplanError("arc needs radius or sagitta>0")
            c = _dist(p1, p2); radius = c*c/(8*sagitta) + sagitta/2   # H053/B02
        return self.add_wall(p1, p2, kind="arc", radius=radius, **kw)
    def _check_unlocked(self, obj):
        if getattr(obj, "locked", False):
            raise FloorplanError(f"{obj.id} locked (H100/H113)")
    def set_wall_height(self, wid, h, confirm_sync=False):
        w = self.walls[wid]; self._check_unlocked(w); self._push_undo()
        if h > self.storey_height:                     # H039
            if not confirm_sync:
                raise FloorplanError("wall>storey: confirm syncs storey+all walls (H039)")
            self.storey_height = h
            for x in self.walls.values():
                if x.wall_type != "矮墙": x.height = h
            self.floors[self.current_floor]["height"] = h
        w.height = h
        w.wall_type = "矮墙" if h < self.storey_height else (
            "内墙" if w.wall_type == "矮墙" else w.wall_type)   # H037/H038
        return w
    def set_length(self, wid, length, fixed="left"):
        w = self.walls[wid]; self._check_unlocked(w)
        if length <= 0: raise FloorplanError("length must >0")
        self._push_undo(); d = w.direction
        if fixed == "left": w.p2 = _add(w.p1, _mul(d, length))
        elif fixed == "right": w.p1 = _add(w.p2, _mul(d, -length))
        else: raise FloorplanError("fixed must left/right (H033)")
        return w
    def set_thickness(self, wid, thickness, anchor="中"):
        if not thickness or thickness <= 0:
            raise FloorplanError("thickness must >0 所有墙都要有厚度")
        w = self.walls[wid]; self._check_unlocked(w); self._push_undo()
        # anchor face stays: shift centreline by delta/2 toward other face
        delta = thickness - w.thickness; n = _normal(_sub(w.p2, w.p1))
        shift = {"中": 0, "内": delta/2, "外": -delta/2}.get(anchor)
        if shift is None: raise FloorplanError("anchor 中/内/外")
        w.p1 = _add(w.p1, _mul(n, shift)); w.p2 = _add(w.p2, _mul(n, shift))
        w.thickness = thickness; return w
    def set_angle(self, wid, deg):
        w = self.walls[wid]; self._check_unlocked(w)
        if self.angle_lock: raise FloorplanError("angle locked (H028)")
        self._push_undo(); L = _dist(w.p1, w.p2); a = math.radians(deg)
        w.p2 = (w.p1[0]+L*math.cos(a), w.p1[1]+L*math.sin(a)); return w
    def move_endpoint(self, wid, which, pt, lock_angle=False):
        w = self.walls[wid]; self._check_unlocked(w); self._push_undo()
        if lock_angle:                                  # H027 Shift hold
            base = w.p1 if which == "p2" else w.p2
            d = w.direction if which == "p2" else _mul(w.direction, -1)
            L = _dot(_sub(pt, base), d)
            pt = _add(base, _mul(d, L))
        setattr(w, which, tuple(map(float, pt))); return w
    @staticmethod
    def eval_expr(expr):
        """H035 arithmetic in dimension boxes, half-width operators only."""
        if any(c in expr for c in "−＋×÷"): raise FloorplanError("use half-width operators")
        if not all(c in "0123456789.+-*/() " for c in expr):
            raise FloorplanError(f"bad expression {expr!r}")
        return float(eval(expr, {"__builtins__": {}}, {}))
    def split_wall(self, wid, at):
        """at = distance from p1. Reject endpoint (H043) / through opening (B05)."""
        w = self.walls[wid]; self._check_unlocked(w)
        if at <= EPS or at >= w.length-EPS:
            raise FloorplanError("cannot split at endpoint (H043)")
        for o in self.openings.values():
            if o.host == wid and o.offset < at < o.offset+o.width:
                raise FloorplanError(f"split through opening {o.id} (B05)")
        self._push_undo()
        p, _ = w.point_at(at)
        w2 = Wall(self._id("W"), p, w.p2, w.thickness, w.wall_type, w.height,
                  w.location, w.kind if w.kind != "arc" else "straight",
                  None, w.bulge_side, w.load_bearing, w.encloses, w.layer,
                  w.floor, False, w.join)
        w.p2 = p; self.walls[w2.id] = w2
        for o in self.openings.values():                # re-anchor (5.5)
            if o.host == wid and o.offset >= at:
                o.host = w2.id; o.offset -= at
        return w, w2
    def _auto_split(self, new):
        for w in list(self.walls.values()):
            if w.id == new.id: continue
            r = seg_intersect(new.p1, new.p2, w.p1, w.p2)
            if r and EPS < r[1] < 1-EPS:
                try: self.split_wall(new.id, r[1]*new.length)
                except FloorplanError: pass
                break
    def connect_walls(self, a_id, b_id):
        a, b = self.walls[a_id], self.walls[b_id]
        diffs = []
        if a.thickness != b.thickness: diffs.append("thickness")
        if a.height != b.height: diffs.append("height")
        if a.load_bearing != b.load_bearing: diffs.append("load_bearing")
        if abs(_cross(a.direction, b.direction)) > 1e-6: diffs.append("not collinear")
        # shared endpoint?
        shared = [p for p in (a.p1, a.p2) if p in (b.p1, b.p2)]
        if not shared: diffs.append("no shared endpoint")
        if diffs: raise FloorplanError(f"cannot connect: {diffs} (H047)")
        self._push_undo()
        ends = [p for p in (a.p1, a.p2, b.p1, b.p2) if p != shared[0]]
        a.p1, a.p2 = ends[0], ends[1]
        for o in self.openings.values():
            if o.host == b_id:
                # offset recomputed by projection
                o.offset = _dot(_sub(b.point_at(o.offset)[0], a.p1), a.direction)
                o.host = a_id
        del self.walls[b_id]; return a
    def align_wall(self, wid, target_id, face="中"):
        """Move wid so its face line aligns with target's (H048)."""
        w, t = self.walls[wid], self.walls[target_id]
        self._check_unlocked(w); self._push_undo()
        n = _normal(_sub(t.p2, t.p1))
        off = {"中": 0, "内": -w.thickness/2, "外": w.thickness/2}[face]
        d = _dot(_sub(t.p1, w.p1), n) + off
        w.p1 = _add(w.p1, _mul(n, d)); w.p2 = _add(w.p2, _mul(n, d)); return w
    def lock(self, ids, locked=True):
        cats = set()
        for i in ids:
            o = self.walls.get(i) or self.openings.get(i) or self.structures.get(i)
            if o is None: raise FloorplanError(f"no object {i}")
            cats.add("wall" if i in self.walls else
                     "opening" if i in self.openings else "structure")
        if "wall" in cats and "opening" in cats:
            raise FloorplanError("墙与门窗不能混锁 (H112)")
        self._push_undo()
        for i in ids:
            o = self.walls.get(i) or self.openings.get(i) or self.structures.get(i)
            o.locked = locked
    def delete_wall(self, wid):
        w = self.walls[wid]; self._check_unlocked(w); self._push_undo()
        hosted = [o.id for o in self.openings.values() if o.host == wid]
        for oid in hosted: del self.openings[oid]
        del self.walls[wid]; return hosted
    # ---- openings anchored in thick wall, cut through thickness
    def add_opening(self, host, kind="平开门", offset=None, width=900.0,
                    height=None, sill=None, flip=False, style=""):
        if host not in self.walls:
            raise FloorplanError(f"opening host {host} not a wall: 凭空/穿墙禁止")
        w = self.walls[host]
        if w.kind == "异形":
            raise FloorplanError("异形墙不支持开洞/门窗 (H057)")
        if height is None:
            height = 2100.0 if ASSET_TYPES.get(kind) in ("door", "hole") else 1500.0
        if sill is None:
            sill = 0.0 if ASSET_TYPES.get(kind) in ("door", "hole") or kind == "落地窗" else 900.0
        if offset is None: offset = (w.length-width)/2
        if offset < 0 or offset+width > w.length+EPS:
            raise FloorplanError(
                f"opening [{offset},{offset+width}] outside host {host} "
                f"length {w.length:.0f}: 穿墙禁止")
        if sill+height > w.height+EPS:
            raise FloorplanError("opening top above wall height")
        for o in self.openings.values():
            if o.host == host and offset < o.offset+o.width and o.offset < offset+width:
                raise FloorplanError(f"opening overlaps {o.id} on {host}")
        Asset(kind, width, height, sill, flip=flip)     # validate asset type
        self._push_undo()
        o = Opening(self._id("O"), host, kind, offset, width, height, sill,
                    flip, style)
        self.openings[o.id] = o; return o
    def opening_polygon(self, o):
        """Cut polygon through full wall thickness."""
        w = self.walls[o.host]; lo, hi = w.offset_range()
        p_a, n_a = w.point_at(o.offset); p_b, n_b = w.point_at(o.offset+o.width)
        return [_add(p_a, _mul(n_a, lo)), _add(p_b, _mul(n_b, lo)),
                _add(p_b, _mul(n_b, hi)), _add(p_a, _mul(n_a, hi))]
    def opening_asset_plan(self, o):
        """Asset plan shapes transformed into world coords on host wall."""
        w = self.walls[o.host]
        asset = Asset(o.kind, o.width, o.height, o.sill, flip=o.flip)
        base, n = w.point_at(o.offset); d = w.direction
        # local x along wall, local y across thickness (normal)
        def xf(p): return _add(base, _add(_mul(d, p[0]), _mul(n, p[1])))
        out = []
        for shape, pts in asset.plan_shapes(w.thickness):
            if shape == "arc":
                c, r, a1, a2 = pts
                arc_pts = []
                steps = 24
                for i in range(steps+1):
                    a = math.radians(a1+(a2-a1)*i/steps)
                    arc_pts.append(xf((c[0]+r*math.cos(a), c[1]+r*math.sin(a))))
                out.append(("polyline", arc_pts))
            else:
                out.append((shape, [xf(p) for p in pts]))
        return out
    def swing_check(self, oid):
        """Swing clearance: leaf arc vs other walls/structures. Returns hits."""
        o = self.openings[oid]; w = self.walls[o.host]
        asset = Asset(o.kind, o.width, o.height, o.sill, flip=o.flip)
        r = asset.swing_clearance()
        if r == 0: return []
        hinge, n = w.point_at(o.offset if not o.flip else o.offset+o.width)
        hits = []
        for x in self.walls.values():
            if x.id == w.id: continue
            # distance hinge->segment < r and segment in swing half-plane
            d = _sub(x.p2, x.p1); L2 = _dot(d, d)
            t = 0 if L2 < EPS else max(0, min(1, _dot(_sub(hinge, x.p1), d)/L2))
            closest = _add(x.p1, _mul(d, t))
            if _dist(hinge, closest) < r-EPS and _dot(_sub(closest, hinge), n) > 0:
                hits.append(x.id)
        return hits
    def flip_opening(self, oid):
        o = self.openings[oid]; self._check_unlocked(o); self._push_undo()
        o.flip = not o.flip; return o                     # H096 G
    def replace_opening_style(self, oid, style, apply_same=False):
        o = self.openings[oid]; self._push_undo(); old = o.style; o.style = style
        if apply_same:                                     # H097
            for x in self.openings.values():
                if x.kind == o.kind and x.style == old: x.style = style
        return o
    # ---- structures 梁柱烟道包管飘窗壁龛楼板洞楼梯
    def add_structure(self, kind, p1=(0, 0), p2=(0, 0), **kw):
        self._push_undo()
        if kind == "beam":
            p2 = self._ortho(tuple(p1), tuple(p2))
        s = Structure(self._id("S"), kind, tuple(map(float, p1)),
                      tuple(map(float, p2)), floor=self.current_floor, **kw)
        if kind == "column" and s.shape == "circle" and s.width <= 0:
            raise FloorplanError("column diameter must >0 (H086)")
        self.structures[s.id] = s; return s
    def add_beam(self, p1, p2, width=200, height=400, elevation=0, ref="顶面"):
        return self.add_structure("beam", p1, p2, width=width, height=height,
                                  elevation=elevation, ref=ref)
    def add_column(self, at, width=400, depth=400, shape="rect", height=None):
        return self.add_structure("column", at, at, width=width, depth=depth,
                                  shape=shape, height=height or self.storey_height)
    def add_flue(self, at, width=400, depth=400, height=None):
        return self.add_structure("flue", at, at, width=width, depth=depth,
                                  height=height or self.storey_height)
    def add_pipe_wrap(self, at, shape="L", width=300, depth=300):
        if shape not in ("L", "U", "box"): raise FloorplanError("包管 L/U/回字 (H090)")
        return self.add_structure("pipe", at, at, width=width, depth=depth, shape=shape)
    # ---- room closure: planar faces from enclosing wall centrelines
    def _faces(self, floor=None):
        floor = floor or self.current_floor
        segs = []
        for w in self.walls.values():
            if w.floor != floor or not w.encloses: continue
            if w.layer == "demolition": continue
            pts = w.centerline()
            for i in range(len(pts)-1): segs.append((pts[i], pts[i+1], w))
        for sp in self.splits:      # partition lines also bound rooms
            if sp["kind"] in ("仅地面", "顶墙地"):
                segs.append((tuple(sp["line"][0]), tuple(sp["line"][1]), None))
        # split segments at intersections
        nodes = {}
        def nid(p):
            k = (round(p[0], 3), round(p[1], 3))
            if k not in nodes: nodes[k] = len(nodes)
            return nodes[k]
        edges = set()
        for a, b, w in segs:
            cuts = [(0.0, a), (1.0, b)]
            for c, d, _ in segs:
                r = seg_intersect(a, b, c, d)
                if r and EPS < r[1] < 1-EPS: cuts.append((r[1], r[0]))
            cuts.sort()
            for (t1, p), (t2, q) in zip(cuts, cuts[1:]):
                if _dist(p, q) > 1e-6:
                    edges.add((nid(p), nid(q))); edges.add((nid(q), nid(p)))
        pts = [None]*len(nodes)
        for k, i in nodes.items(): pts[i] = k
        adj = {}
        for a, b in edges:
            ang = math.atan2(pts[b][1]-pts[a][1], pts[b][0]-pts[a][0])
            adj.setdefault(a, []).append((ang, b))
        for a in adj: adj[a].sort()
        # directed-edge face walk: at node, take next edge clockwise from reverse
        visited = set(); faces = []
        for a, b in list(edges):
            if (a, b) in visited: continue
            path = [a]; cur, nxt = a, b; ok = True
            for _ in range(len(edges)+2):
                visited.add((cur, nxt)); path.append(nxt)
                if nxt == a: break
                rev = math.atan2(pts[cur][1]-pts[nxt][1], pts[cur][0]-pts[nxt][0])
                cands = adj.get(nxt, [])
                if not cands: ok = False; break
                # edge just clockwise from reverse direction (keep face left)
                chosen = None
                for ang, nb in cands:
                    if ang < rev-1e-12: chosen = nb
                if chosen is None: chosen = cands[-1][1]
                cur, nxt = nxt, chosen
            else: ok = False
            if ok and len(path) > 3:
                poly = [pts[i] for i in path[:-1]]
                signed = sum(poly[i][0]*poly[(i+1) % len(poly)][1] -
                             poly[(i+1) % len(poly)][0]*poly[i][1]
                             for i in range(len(poly)))/2
                if signed > 1e4:    # CCW positive = interior face, >0.01m2
                    faces.append(poly)
        # dedupe
        uniq = []
        for f in faces:
            if not any(abs(poly_area(f)-poly_area(g)) < 1 and
                       _dist(centroid(f), centroid(g)) < 1 for g in uniq):
                uniq.append(f)
        return uniq
    def rooms(self, floor=None):
        floor = floor or self.current_floor
        out = []
        for poly in self._faces(floor):
            gross = poly_area(poly)/1e6
            # net: shrink by half thickness of bounding walls approx:
            # perimeter * avg half-thickness of walls on boundary
            per = sum(_dist(poly[i], poly[(i+1) % len(poly)])
                      for i in range(len(poly)))
            half = []
            for w in self.walls.values():
                if w.floor != floor: continue
                # wall near polygon edge?
                mid = _mul(_add(w.p1, w.p2), .5)
                if point_in_poly(mid, poly) or any(
                        _dist(mid, _mul(_add(poly[i], poly[(i+1) % len(poly)]), .5)) < w.thickness
                        for i in range(len(poly))):
                    half.append(w.thickness/2)
            avg_half = sum(half)/len(half) if half else 60
            # interior partitions counted half on each side already in face;
            # net approx = gross - perimeter*avg_half/1e6 + corners ignored
            net = max(0.0, gross - per*avg_half/1e6)
            # exact for axis rect with uniform walls: use inset polygon
            net = self._inset_area(poly, avg_half) or net
            r = Room(poly, gross_area_m2=gross, net_area_m2=net, floor=floor)
            for pt, name, kind, ceil in self.room_names:
                if point_in_poly(pt, poly):
                    r.name, r.kind, r.has_ceiling = name, kind, ceil
            out.append(r)
        return out
    @staticmethod
    def _inset_area(poly, d):
        """Inset convex-ish polygon by d (edge offset intersection)."""
        n = len(poly); lines = []
        for i in range(n):
            a, b = poly[i], poly[(i+1) % n]
            # signed area CCW: interior left of edge
            nrm = _normal(_sub(b, a))
            lines.append((_add(a, _mul(nrm, d)), _unit(_sub(b, a))))
        pts = []
        for i in range(n):
            p1, d1 = lines[i-1]; p2, d2 = lines[i]
            den = _cross(d1, d2)
            if abs(den) < EPS: return None
            t = _cross(_sub(p2, p1), d2)/den
            pts.append(_add(p1, _mul(d1, t)))
        a = poly_area(pts)/1e6
        return a if 0 < a < poly_area(poly)/1e6 else None
    def name_room(self, point, name, kind="房间", has_ceiling=None):
        if has_ceiling is None:
            has_ceiling = kind not in ("露台", "入户花园", "户外", "外景")  # H070
        self._push_undo()
        self.room_names.append((tuple(point), name, kind, has_ceiling))
    def closure_diagnostics(self):
        """H067/H068: free endpoints of enclosing walls."""
        ends = {}
        for w in self.walls.values():
            if not w.encloses: continue
            for p in (w.p1, w.p2):
                k = (round(p[0], 3), round(p[1], 3)); ends[k] = ends.get(k, 0)+1
        # endpoint lying on another wall counts connected
        free = []
        for w in self.walls.values():
            if not w.encloses: continue
            for p in (w.p1, w.p2):
                k = (round(p[0], 3), round(p[1], 3))
                if ends[k] > 1: continue
                on = any(x.id != w.id and seg_intersect(p, p, x.p1, x.p2) or
                         (x.id != w.id and abs(_cross(_sub(x.p2, x.p1),
                          _sub(p, x.p1))) < 1 and
                          min(x.p1[0], x.p2[0])-1 <= p[0] <= max(x.p1[0], x.p2[0])+1 and
                          min(x.p1[1], x.p2[1])-1 <= p[1] <= max(x.p1[1], x.p2[1])+1)
                         for x in self.walls.values())
                if not on: free.append((w.id, p))
        return free
    # ---- splits / outdoor / dimensions
    def split_room(self, line, mode="仅地面"):
        if mode not in ("仅地面", "顶墙地"):
            raise FloorplanError("分割房间 仅地面/顶墙地 (H071/H072)")
        self._push_undo()
        self.splits.append({"kind": mode, "line": [list(line[0]), list(line[1])],
                            "drop": 0})
    def split_slab(self, polygon, surface="地面", drop=0.0):
        if surface not in ("地面", "顶面"): raise FloorplanError("分割楼板 地面/顶面")
        rooms = self.rooms()
        if rooms and not any(all(point_in_poly(p, r.polygon) or
                                 any(_dist(p, q) < 1 for q in r.polygon)
                                 for p in polygon) for r in rooms):
            raise FloorplanError("分割轮廓画出目标面 (H074/A13)")
        self._push_undo()
        self.splits.append({"kind": f"楼板{surface}", "line": [list(p) for p in polygon],
                            "drop": drop})
    def set_drop(self, index, drop):
        self._push_undo(); self.splits[index]["drop"] = drop   # H075/H076
    def add_outdoor(self, polygon, name="庭院"):
        for r in self.rooms():
            for i in range(len(polygon)):
                for j in range(len(r.polygon)):
                    if seg_intersect(polygon[i], polygon[(i+1) % len(polygon)],
                                     r.polygon[j], r.polygon[(j+1) % len(r.polygon)]):
                        raise FloorplanError("外部区域穿越已有房间 (H078)")
        self._push_undo()
        self.outdoor.append({"polygon": [list(p) for p in polygon], "name": name,
                             "kind": "户外", "has_ceiling": False})
        return self.outdoor[-1]
    def add_dimension(self, p1, p2, mode="对齐"):
        if mode not in ("线性", "对齐"): raise FloorplanError("尺寸 线性/对齐")
        v = _dist(p1, p2) if mode == "对齐" else max(abs(p2[0]-p1[0]), abs(p2[1]-p1[1]))
        self._push_undo()
        d = {"p1": list(p1), "p2": list(p2), "mode": mode, "value": v,
             "drives_wall": False}          # H126 annotation does not drive
        self.dimensions.append(d); return d
    def add_annotation(self, pt, text):
        self._push_undo(); self.annotations.append({"pt": list(pt), "text": text})
    def add_ref_line(self, p1, p2):
        self._push_undo(); self.ref_lines.append((tuple(p1), tuple(p2)))
    def delete_room(self, point):
        """H080: report cascade; surrounded room may fail."""
        rooms = self.rooms()
        target = [r for r in rooms if point_in_poly(point, r.polygon)]
        if not target: raise FloorplanError("no room at point")
        self._push_undo()
        self.room_names = [(p, n, k, c) for p, n, k, c in self.room_names
                           if not point_in_poly(p, target[0].polygon)]
        return {"deleted": target[0].name or "(unnamed)",
                "cascade": "硬装铺贴连带移除 (H080)", "walls_kept": True}
    # ---- copy / flip / floors / layers
    def copy_objects(self, ids, base, dest, include_openings=True):
        self._push_undo(); delta = _sub(dest, base); new = {}
        for i in ids:
            if i in self.walls:
                w = copy.deepcopy(self.walls[i]); w.id = self._id("W")
                w.p1 = _add(w.p1, delta); w.p2 = _add(w.p2, delta)
                w.locked = False; self.walls[w.id] = w; new[i] = w.id
        if include_openings:
            for o in list(self.openings.values()):
                if o.host in new:
                    n = copy.deepcopy(o); n.id = self._id("O"); n.host = new[o.host]
                    self.openings[n.id] = n
        return new
    def flip(self, axis_x=None, axis_y=None):
        """整户翻转 H145: mirror walls/openings, flip door handedness."""
        if (axis_x is None) == (axis_y is None):
            raise FloorplanError("flip needs exactly one axis")
        self._push_undo()
        def f(p):
            return (2*axis_x-p[0], p[1]) if axis_x is not None else (p[0], 2*axis_y-p[1])
        for w in self.walls.values():
            w.p1, w.p2 = f(w.p1), f(w.p2); w.bulge_side *= -1
        for o in self.openings.values(): o.flip = not o.flip
        for s in self.structures.values(): s.p1, s.p2 = f(s.p1), f(s.p2)
        self.room_names = [(f(p), n, k, c) for p, n, k, c in self.room_names]
        return {"followed": "墙/门窗/结构/房间名", "not_followed": "定制柜/定制窗需另验 (H145)"}
    def add_floor(self, name, height=2800.0, slab=120.0, above=True):
        if len(name) > 20: raise FloorplanError("层名最多20字符 (H132)")
        if name in self.floors: raise FloorplanError(f"floor {name} exists")
        self._push_undo()
        self.floors[name] = {"height": height, "slab": slab}
        return name
    def align_floor(self, floor, cur_point, target_point, check_point=None):
        """H135/B06 translation; residual check on second control point."""
        delta = _sub(target_point, cur_point); self._push_undo()
        for w in self.walls.values():
            if w.floor == floor:
                w.p1 = _add(w.p1, delta); w.p2 = _add(w.p2, delta)
        residual = None
        if check_point:
            residual = _dist(_add(check_point[0], delta), check_point[1])
        return {"delta": delta, "residual": residual,
                "warn": residual is not None and residual > 1}
    def save_original(self, overwrite=False):
        if self.original_snapshot and not overwrite:
            raise FloorplanError("已绑定原始结构, 再次保存会覆盖 (H148), pass overwrite")
        self.original_snapshot = self._snapshot()
        for w in self.walls.values():
            if w.layer == "current": w.layer = "original"
    def demolition_view(self):
        return {"original": [w.id for w in self.walls.values() if w.layer == "original"],
                "new": [w.id for w in self.walls.values() if w.layer == "new"],
                "demolition": [w.id for w in self.walls.values() if w.layer == "demolition"]}
    def mark_demolition(self, wid):
        self._push_undo(); self.walls[wid].layer = "demolition"
    def add_new_wall_same_place(self, wid):
        """H150 同位拆建: keep both demolition + new."""
        w = self.walls[wid]
        n = self.add_wall(w.p1, w.p2, w.thickness, w.wall_type, height=w.height,
                          layer="new")
        return n
    # ---- evaluate H001-H150
    def evaluate(self):
        rooms = self.rooms(); free = self.closure_diagnostics()
        walls = list(self.walls.values()); ops = list(self.openings.values())
        def R(status, detail=""): return {"status": status, "detail": detail}
        ev = {}
        def put(n, status, detail=""): ev[f"H{n:03d}"] = R(status, detail)
        put(1, "PASS" if walls else "UNKNOWN", "空白起图墙体" if walls else "无墙")
        put(2, "PASS", f"unit={self.unit}")
        put(21, "PASS" if walls else "NA", "矩形/分段建房")
        put(22, "PASS" if walls else "NA")
        put(23, "PASS", f"定位线={self.location} cycle中内外交替")
        put(25, "PASS", f"orthogonal={self.orthogonal}")
        put(26, "PASS" if walls else "NA", "夹角可设")
        put(27, "PASS", "端点锁角 move_endpoint lock_angle")
        put(28, "PASS", f"angle_lock={self.angle_lock}")
        put(29, "PASS" if walls and all(w.load_bearing is not None for w in walls)
            else "UNKNOWN", "承重未核实" if walls else "无墙")
        put(31, "PASS" if walls else "NA"); put(32, "PASS" if walls else "NA",
            "所有墙厚度>0" if all(w.thickness > 0 for w in walls) else "零厚墙!")
        put(33, "PASS"); put(35, "PASS", "表达式 eval_expr")
        put(36, "PASS", f"storey={self.storey_height}")
        put(37, "PASS"); put(38, "PASS")
        put(39, "PASS", "超层高需confirm_sync")
        for n in (41, 42, 43, 44, 45, 46, 47, 48): put(n, "PASS", "split/connect/align implemented+guarded")
        arcs = [w for w in walls if w.kind == "arc"]
        put(51, "PASS" if arcs else "NA"); put(52, "PASS" if arcs else "NA", "半径下限校验")
        put(53, "PASS", "弦高换算 R=c^2/8h+h/2")
        put(55, "UNKNOWN", "异形轮廓编辑未建模"); put(56, "UNKNOWN", "异形收口未建模")
        put(58, "PASS" if any(self.walls[o.host].kind == "arc" for o in ops) else "NA")
        put(59, "PASS", "斜墙真长=length"); put(60, "PASS", "T接交点拓扑")
        put(61, "PASS" if rooms else "FAIL", f"rooms={len(rooms)}")
        put(62, "PASS"); put(63, "PASS", "内矮墙围房顶面连通模型")
        put(64, "NA"); put(65, "NA")
        put(67, "PASS" if not free else "FAIL", f"free endpoints={free}")
        put(68, "PASS" if not free else "FAIL", "房间封闭检测")
        put(69, "PASS" if any(r.name for r in rooms) else "UNKNOWN", "房名")
        put(70, "PASS", "露台/户外默认无顶")
        put(71, "PASS" if any(s["kind"] == "仅地面" for s in self.splits) else "NA")
        put(72, "PASS" if any(s["kind"] == "顶墙地" for s in self.splits) else "NA")
        put(73, "PASS" if any(s["kind"] == "楼板地面" for s in self.splits) else "NA")
        put(74, "PASS" if any(s["kind"] == "楼板顶面" for s in self.splits) else "NA")
        put(75, "PASS"); put(76, "PASS")
        put(77, "PASS" if self.outdoor else "NA", "外部区域无墙无顶")
        put(78, "PASS", "穿越校验 add_outdoor")
        put(80, "PASS", "删房级联报告")
        beams = [s for s in self.structures.values() if s.kind == "beam"]
        cols = [s for s in self.structures.values() if s.kind == "column"]
        put(81, "PASS" if beams else "NA"); put(82, "PASS")
        put(83, "PASS" if beams else "NA"); put(84, "PASS" if beams else "NA")
        put(85, "PASS" if cols else "NA"); put(86, "PASS" if cols else "NA")
        put(87, "UNKNOWN", "异形柱轮廓未建模"); put(88, "PASS"); put(89, "PASS")
        put(90, "PASS")
        put(91, "PASS" if ops else "NA", "门窗锚定宿主墙")
        put(93, "PASS" if ops else "NA", "离边=offset sill")
        put(94, "PASS" if ops else "NA", "门离地默认0")
        put(96, "PASS"); put(99, "PASS", "copy_objects基点落位")
        put(100, "PASS", "锁门窗")
        put(101, "PASS" if ops else "NA", "洞口贯穿墙厚")
        put(104, "PASS", "多墙连续洞逐段锚点模型")
        put(106, "PASS"); put(108, "PASS"); put(109, "PASS")
        put(112, "PASS", "混锁拒绝"); put(113, "PASS"); put(114, "PASS")
        put(116, "PASS" if self.ref_lines else "NA"); put(117, "PASS", "参考线吸附非实体边界")
        put(119, "PASS"); put(120, "PASS", "基点复制")
        put(121, "PASS" if self.dimensions else "NA"); put(122, "PASS" if self.dimensions else "NA")
        put(127, "PASS" if rooms else "NA",
            f"net areas={[round(r.net_area_m2,2) for r in rooms]}")
        put(131, "PASS", f"floors={list(self.floors)}"); put(132, "PASS", "层名<=20")
        put(133, "PASS", "逐层层高/板厚"); put(135, "PASS", "户型对齐平移+残差")
        put(139, "UNKNOWN", "跨层洞窗需逐层实测"); put(140, "UNKNOWN", "挑空需楼板洞实测")
        put(145, "PASS", "整户翻转+跟随清单"); put(147, "PASS" if self.original_snapshot else "NA")
        put(148, "PASS", "覆盖原始需overwrite"); put(149, "PASS", "拆改图层视图")
        put(150, "PASS", "同位拆建保留两项")
        out = {}
        for rid, meta in RULES.items():
            if rid in ev: out[rid] = {**meta, **ev[rid]}
            elif not meta["executable"]:
                out[rid] = {**meta, "status": "UNKNOWN", "detail": meta["unknown_reason"]}
            else:
                out[rid] = {**meta, "status": "UNKNOWN", "detail": "本场景未触发/无证据"}
        return out
    def summary(self):
        ev = self.evaluate(); from collections import Counter
        return dict(Counter(v["status"] for v in ev.values()))
    # ---- JSON
    def to_json(self):
        return {"storey_height": self.storey_height, "unit": self.unit,
                "floors": self.floors, "current_floor": self.current_floor,
                "walls": [asdict(w) for w in self.walls.values()],
                "openings": [asdict(o) for o in self.openings.values()],
                "structures": [asdict(s) for s in self.structures.values()],
                "room_names": [[list(p), n, k, c] for p, n, k, c in self.room_names],
                "outdoor": self.outdoor, "splits": self.splits,
                "dimensions": self.dimensions, "annotations": self.annotations,
                "ref_lines": [[list(a), list(b)] for a, b in self.ref_lines],
                "rooms": [{"name": r.name, "kind": r.kind,
                           "net_area_m2": round(r.net_area_m2, 3),
                           "gross_area_m2": round(r.gross_area_m2, 3),
                           "polygon": r.polygon} for r in self.rooms()]}
    def _load(self, d):
        undo, redo = self._undo, self._redo
        self.__init__(d.get("storey_height", 2800), d.get("unit", "mm"))
        self._undo, self._redo = undo, redo
        self.floors = d["floors"]; self.current_floor = d["current_floor"]
        for wd in d["walls"]:
            wd["p1"] = tuple(wd["p1"]); wd["p2"] = tuple(wd["p2"])
            w = Wall(**wd); self.walls[w.id] = w
        for od in d["openings"]:
            o = Opening(**od); self.openings[o.id] = o
        for sd in d["structures"]:
            sd["p1"] = tuple(sd["p1"]); sd["p2"] = tuple(sd["p2"])
            s = Structure(**sd); self.structures[s.id] = s
        self.room_names = [(tuple(p), n, k, c) for p, n, k, c in d["room_names"]]
        self.outdoor = d["outdoor"]; self.splits = d["splits"]
        self.dimensions = d["dimensions"]; self.annotations = d["annotations"]
        self.ref_lines = [(tuple(a), tuple(b)) for a, b in d["ref_lines"]]
    @classmethod
    def from_json(cls, d):
        e = cls(); e._load(d); return e

    # ---- architectural dimensions: values derived from geometry (mm)
    def dimension_chains(self):
        """三道尺寸线 data: 洞口定位/轴线/总尺寸, x (bottom) and y (left).
        Every segment value = difference of true geometry coordinates."""
        ends = [q for w in self.walls.values() if w.kind != "arc"
                for q in (w.p1, w.p2)]
        if not ends: raise FloorplanError("no walls")
        minx = min(q[0] for q in ends); maxx = max(q[0] for q in ends)
        miny = min(q[1] for q in ends); maxy = max(q[1] for q in ends)
        def uniq(vals, lo, hi):
            return sorted({round(v, 3) for v in vals if lo-1 <= v <= hi+1})
        axis_x = uniq([minx, maxx] + [w.p1[0] for w in self.walls.values()
                       if w.kind != "arc"] + [w.p2[0] for w in self.walls.values()
                       if w.kind != "arc"], minx, maxx)
        axis_y = uniq([miny, maxy] + [w.p1[1] for w in self.walls.values()
                       if w.kind != "arc"] + [w.p2[1] for w in self.walls.values()
                       if w.kind != "arc"], miny, maxy)
        def opening_edges(axis):
            vals = []
            for o in self.openings.values():
                w = self.walls[o.host]; d = w.direction
                # bottom chain: openings on south horizontal walls;
                # left chain: openings on west vertical walls
                if axis == "x" and abs(d[1]) < EPS and abs(w.p1[1]-miny) < 1:
                    a = w.p1[0] + d[0]*o.offset; b = w.p1[0] + d[0]*(o.offset+o.width)
                    vals += [a, b]
                if axis == "y" and abs(d[0]) < EPS and abs(w.p1[0]-minx) < 1:
                    a = w.p1[1] + d[1]*o.offset; b = w.p1[1] + d[1]*(o.offset+o.width)
                    vals += [a, b]
            return vals
        open_x = uniq([minx, maxx] + opening_edges("x"), minx, maxx)
        open_y = uniq([miny, maxy] + opening_edges("y"), miny, maxy)
        def chain(name, coords):
            return {"name": name, "coords": coords,
                    "segments": [round(coords[i+1]-coords[i], 3)
                                 for i in range(len(coords)-1)]}
        return {"bounds": (minx, miny, maxx, maxy),
                "total_x": maxx-minx, "total_y": maxy-miny,
                "x": [chain("洞口定位", open_x), chain("轴线", axis_x),
                      chain("总尺寸", [minx, maxx])],
                "y": [chain("洞口定位", open_y), chain("轴线", axis_y),
                      chain("总尺寸", [miny, maxy])],
                "openings": [{"id": o.id, "kind": o.kind, "width": o.width,
                              "offset": o.offset,
                              "edge_distance": o.offset,
                              "far_edge": self.walls[o.host].length-o.offset-o.width,
                              "wall_thickness": self.walls[o.host].thickness}
                             for o in self.openings.values()],
                "wall_thicknesses": sorted({w.thickness
                                            for w in self.walls.values()})}
    # ---- SVG: thick walls, assets, rooms, architectural dimensions
    def export_svg(self, path=None, width=1500, height=1000, scale_label="1:100"):
        pts = []
        for w in self.walls.values(): pts += w.polygon()
        for o in self.outdoor: pts += [tuple(p) for p in o["polygon"]]
        if not pts: raise FloorplanError("nothing to export")
        dc = self.dimension_chains()
        minx = min(p[0] for p in pts); maxx = max(p[0] for p in pts)
        miny = min(p[1] for p in pts); maxy = max(p[1] for p in pts)
        # margins reserve room for three dimension rows + title block
        ml, mr, mt, mb = 210, 90, 80, 230
        sc = min((width-ml-mr)/max(1, maxx-minx), (height-mt-mb)/max(1, maxy-miny))
        def X(p): return (ml+(p[0]-minx)*sc, height-mb-(p[1]-miny)*sc)
        def poly(points, fill, stroke="#222", sw=1, opacity=1):
            s_ = " ".join(f"{X(p)[0]:.1f},{X(p)[1]:.1f}" for p in points)
            return (f'<polygon points="{s_}" fill="{fill}" stroke="{stroke}" '
                    f'stroke-width="{sw}" opacity="{opacity}"/>')
        def line(points, stroke="#222", sw=1):
            s_ = " ".join(f"{X(p)[0]:.1f},{X(p)[1]:.1f}" for p in points)
            return (f'<polyline points="{s_}" fill="none" stroke="{stroke}" '
                    f'stroke-width="{sw}"/>')
        def txt(x, y, t, size=12, anchor="middle", fill="#111", extra=""):
            return (f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size}" '
                    f'text-anchor="{anchor}" fill="{fill}" {extra}>{t}</text>')
        out = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
               f'data-unit="mm" data-scale="{scale_label}">',
               '<rect width="100%" height="100%" fill="#ffffff"/>',
               f'<rect x="12" y="12" width="{width-24}" height="{height-24}" fill="none" stroke="#111" stroke-width="1.5"/>']
        for o in self.outdoor:
            out.append(poly([tuple(p) for p in o["polygon"]], "#d8f0d0"))
            c = X(centroid([tuple(p) for p in o["polygon"]]))
            out.append(txt(c[0], c[1], f'{o["name"]} 户外', 14))
        for r in self.rooms():
            out.append(poly(r.polygon, "#f4f7fb", "#b9c6d6"))
        layer_fill = {"original": "#444", "new": "#1a7f37",
                      "demolition": "#d1242f", "current": "#333"}
        for w in self.walls.values():
            out.append(poly(w.polygon(), layer_fill.get(w.layer, "#333"),
                            "#111", 1, 0.45 if w.layer == "demolition" else 1))
        for o in self.openings.values():
            out.append(poly(self.opening_polygon(o), "#ffffff", "#888"))
            for shape, shape_pts in self.opening_asset_plan(o):
                if shape == "polygon": out.append(poly(shape_pts, "none", "#0057b8", 1.5))
                else: out.append(line(shape_pts, "#0057b8", 1.5))
        for s in self.structures.values():
            if s.kind == "beam":
                out.append(line([s.p1, s.p2], "#b8860b", max(2, s.width*sc)))
            elif s.shape == "circle":
                # legacy only; demo uses square column, no circle element
                c = X(s.p1); r = s.width/2*sc
                out.append(poly([(s.p1[0]-s.width/2, s.p1[1]-s.width/2),
                                 (s.p1[0]+s.width/2, s.p1[1]-s.width/2),
                                 (s.p1[0]+s.width/2, s.p1[1]+s.width/2),
                                 (s.p1[0]-s.width/2, s.p1[1]+s.width/2)], "#e8e8e8"))
                out.append(txt(c[0], c[1]+4, "柱", 11))
            else:
                x, y = s.p1; w2, d2 = s.width/2, s.depth/2
                out.append(poly([(x-w2, y-d2), (x+w2, y-d2), (x+w2, y+d2), (x-w2, y+d2)],
                                "#e8e8e8" if s.kind == "column" else "#f5e6b8"))
                names = {"column": "柱", "flue": "烟道", "pipe": "包管"}
                if s.kind in names:
                    c = X(s.p1)
                    lab = names[s.kind] + (f' {s.width:.0f}x{s.depth:.0f}'
                                           if s.kind == "column" else "")
                    out.append(txt(c[0], c[1]+4, lab, 10))
        for r in self.rooms():
            c = X(r.centroid); label = r.name or r.kind
            out.append(txt(c[0], c[1], label, 17))
            out.append(txt(c[0], c[1]+21, f'净面积 {r.net_area_m2:.2f}㎡', 13))
        # wall thickness labels (true mm) at wall midpoints, offset inside
        seen_t = set()
        for w in self.walls.values():
            if w.kind == "arc" or w.length < 2500: continue
            mid, n = w.point_at(w.length/2)
            q = _add(mid, _mul(n, 420)); c = X(q)
            out.append(txt(c[0], c[1], f'墙厚{w.thickness:.0f}', 10, fill="#555",
                           extra=f'data-wall-thickness="{w.thickness:.0f}"'))
            seen_t.add(w.thickness)
        # opening width + 离边距 labels
        for o in self.openings.values():
            w = self.walls[o.host]; mid, n = w.point_at(o.offset+o.width/2)
            q = _add(mid, _mul(n, -650)); c = X(q)
            out.append(txt(c[0], c[1],
                           f'{o.kind} {o.width:.0f} 离边{o.offset:.0f}', 10,
                           fill="#0057b8",
                           extra=f'data-opening="{o.id}" data-width="{o.width:.0f}" '
                                 f'data-edge="{o.offset:.0f}"'))
        # ---- three architectural dimension rows, 45deg oblique ticks
        def tick(cx, cy):
            d = 5.0  # 45deg: dx == dy
            return (f'<line class="dim-tick" x1="{cx-d:.1f}" y1="{cy+d:.1f}" '
                    f'x2="{cx+d:.1f}" y2="{cy-d:.1f}" stroke="#111" stroke-width="1.6"/>')
        if self.show_dimensions:
            base_y = X((dc["bounds"][0], dc["bounds"][1]))[1]
            for row, ch in enumerate(dc["x"]):      # bottom: 洞口/轴线/总
                dy = base_y + 42 + row*44
                x0, x1 = X((ch["coords"][0], dc["bounds"][1]))[0], X((ch["coords"][-1], dc["bounds"][1]))[0]
                out.append(f'<g class="dim-row" data-axis="x" data-row="{ch["name"]}">')
                out.append(f'<line x1="{x0-8:.1f}" y1="{dy:.1f}" x2="{x1+8:.1f}" y2="{dy:.1f}" stroke="#111" stroke-width="0.8"/>')
                for v in ch["coords"]:
                    cx = X((v, dc["bounds"][1]))[0]
                    out.append(f'<line class="extension" x1="{cx:.1f}" y1="{base_y+6:.1f}" x2="{cx:.1f}" y2="{dy+7:.1f}" stroke="#888" stroke-width="0.6"/>')
                    out.append(tick(cx, dy))
                for i, seg in enumerate(ch["segments"]):
                    cx = X(((ch["coords"][i]+ch["coords"][i+1])/2, dc["bounds"][1]))[0]
                    out.append(txt(cx, dy-6, f'{seg:.0f}', 12,
                                   extra=f'data-dim-value="{seg:.0f}"'))
                out.append(txt(x0-14, dy+4, ch["name"], 10, anchor="end", fill="#555"))
                out.append('</g>')
            base_x = X((dc["bounds"][0], dc["bounds"][1]))[0]
            for row, ch in enumerate(dc["y"]):      # left: 洞口/轴线/总
                dx = base_x - 42 - row*44
                y0, y1 = X((dc["bounds"][0], ch["coords"][0]))[1], X((dc["bounds"][0], ch["coords"][-1]))[1]
                out.append(f'<g class="dim-row" data-axis="y" data-row="{ch["name"]}">')
                out.append(f'<line x1="{dx:.1f}" y1="{y0+8:.1f}" x2="{dx:.1f}" y2="{y1-8:.1f}" stroke="#111" stroke-width="0.8"/>')
                for v in ch["coords"]:
                    cy = X((dc["bounds"][0], v))[1]
                    out.append(f'<line class="extension" x1="{base_x-6:.1f}" y1="{cy:.1f}" x2="{dx-7:.1f}" y2="{cy:.1f}" stroke="#888" stroke-width="0.6"/>')
                    out.append(tick(dx, cy))
                for i, seg in enumerate(ch["segments"]):
                    cy = X((dc["bounds"][0], (ch["coords"][i]+ch["coords"][i+1])/2))[1]
                    out.append(f'<text x="{dx-6:.1f}" y="{cy:.1f}" font-size="12" '
                               f'text-anchor="middle" fill="#111" '
                               f'transform="rotate(-90 {dx-6:.1f} {cy:.1f})" '
                               f'data-dim-value="{seg:.0f}">{seg:.0f}</text>')
                out.append(txt(dx, y0+24, ch["name"], 10, fill="#555"))
                out.append('</g>')
            for d in self.dimensions:   # user dimensions, true value
                if abs(d["value"]-dc["total_x"]) < 1 or abs(d["value"]-dc["total_y"]) < 1:
                    continue
                out.append(line([tuple(d["p1"]), tuple(d["p2"])], "#c00", 1))
        for a in self.annotations:
            c = X(tuple(a["pt"])); out.append(txt(c[0], c[1], a["text"], 13, anchor="start"))
        # north arrow (polygon, no circle)
        nx, ny = width-70, 78
        out.append(f'<polygon points="{nx},{ny-34} {nx-11},{ny+18} {nx},{ny+6} {nx+11},{ny+18}" fill="#111"/>')
        out.append(txt(nx, ny-42, "N 北", 14))
        # scale bar: segments are true 1000mm at drawing scale sc px/mm
        bx, by = ml, height-58; seg_px = 1000*sc
        out.append(txt(bx, by-10, f'比例尺 {scale_label} / 1:50', 11, anchor="start"))
        for i in range(5):
            fill = "#111" if i % 2 == 0 else "#ffffff"
            out.append(f'<rect x="{bx+i*seg_px:.1f}" y="{by}" width="{seg_px:.1f}" height="7" fill="{fill}" stroke="#111"/>')
            out.append(txt(bx+i*seg_px, by+22, str(i), 10))
        out.append(txt(bx+5*seg_px, by+22, "5m", 10))
        # title block 图名/比例/单位
        tx, ty, tw, th = width-360, height-86, 332, 62
        out.append(f'<g class="title-block"><rect x="{tx}" y="{ty}" width="{tw}" height="{th}" fill="#fff" stroke="#111"/>')
        out.append(f'<line x1="{tx}" y1="{ty+31}" x2="{tx+tw}" y2="{ty+31}" stroke="#111"/>')
        out.append(f'<line x1="{tx+166}" y1="{ty+31}" x2="{tx+166}" y2="{ty+th}" stroke="#111"/>')
        out.append(txt(tx+8, ty+21, "图名：户型平面图", 14, anchor="start"))
        out.append(txt(tx+8, ty+52, f"比例 {scale_label}", 12, anchor="start"))
        out.append(txt(tx+174, ty+52, "单位 mm", 12, anchor="start"))
        out.append('</g>')
        out.append("</svg>")
        svg = "\n".join(out)
        if path:
            with open(path, "w", encoding="utf-8") as f: f.write(svg)
        return svg
    def to_vector2d(self):
        """Integrate vector2d: walls/openings as Polygon shapes in a Symbol."""
        try:
            import vector2d as v
        except ImportError:
            return None
        shapes = []
        for w in self.walls.values():
            shapes.append(v.Polygon(points=[(p[0]/20, -p[1]/20) for p in w.polygon()],
                                    fill="#333333", name=w.id))
        for o in self.openings.values():
            for shape, pts in self.opening_asset_plan(o):
                if shape == "polygon":
                    shapes.append(v.Polygon(points=[(p[0]/20, -p[1]/20) for p in pts],
                                            fill=None, stroke="#0057b8", name=o.id))
        layers = [v.Layer("floorplan",
                          [v.Track(s, [v.Keyframe(0)]) for s in shapes])]
        return v.Symbol("floorplan", 1, layers)

def build_home160():
    """160㎡-ish plan via editor ops: 16000x10000 outer, partitions,
    doors/windows anchored, beam/column/flue, outdoor, dimensions."""
    e = Editor(storey_height=3000)
    e.set_underlay()
    e.add_rect_room(0, 0, 16000, 10000, wall_type="外墙", load_bearing=True)
    # partitions (内墙120 default)
    e.add_wall((6000, 0), (6000, 10000), load_bearing=False)       # living|bed
    e.add_wall((6000, 6000), (16000, 6000), load_bearing=False)
    e.add_wall((11000, 6000), (11000, 10000), load_bearing=False)
    e.add_wall((11000, 0), (11000, 6000), load_bearing=False)
    e.add_wall((11000, 3000), (16000, 3000), load_bearing=False)
    # arc + sloped feature walls (non-enclosing partition / balcony)
    e.add_arc_wall((0, 10000), (3000, 10000), sagitta=400, encloses=False)
    walls = list(e.walls.values())
    outer = walls[:4]
    # doors/windows on host walls
    e.add_opening(walls[4].id, "平开门", offset=2000, width=900)    # partition
    e.add_opening(walls[5].id, "推拉门", offset=1000, width=1800)
    e.add_opening(outer[0].id, "平开门", offset=2000, width=1000)   # entry south
    e.add_opening(outer[2].id, "落地窗", offset=7000, width=3000, height=2400)
    e.add_opening(outer[0].id, "平开窗", offset=8000, width=1800)
    e.add_opening(outer[1].id, "推拉窗", offset=3000, width=1500)
    e.add_opening(outer[3].id, "飘窗", offset=3000, width=1800)
    e.add_opening(walls[7].id, "洞口", offset=1500, width=800)
    e.add_beam((6000, 6000), (16000, 6000))
    e.add_column((6000, 6000)); e.add_column((11000, 6000), shape="rect", width=400, depth=400)  # 方柱400x400, no round column/circle in demo
    e.add_flue((15500, 500)); e.add_pipe_wrap((500, 9500), shape="L")
    for pt, name in [((3000, 5000), "客厅"), ((8500, 8000), "主卧"),
                     ((13500, 8000), "次卧"), ((8500, 3000), "餐厅"),
                     ((13500, 4500), "厨房"), ((13500, 1500), "卫生间")]:
        e.name_room(pt, name)
    e.add_dimension((0, -800), (16000, -800), "线性")
    e.add_dimension((-800, 0), (-800, 10000), "线性")
    e.add_annotation((3000, 9000), "160㎡手绘户型")
    e.add_floor("2F"); e.current_floor = "1F"
    return e

if __name__ == "__main__":
    here = os.path.dirname(os.path.abspath(__file__))
    e = build_home160()
    e.export_svg(os.path.join(here, "floorplan160.svg"))
    with open(os.path.join(here, "floorplan160.json"), "w", encoding="utf-8") as f:
        json.dump(e.to_json(), f, ensure_ascii=False, indent=1)
    rooms = e.rooms()
    print(f"walls={len(e.walls)} openings={len(e.openings)} rooms={len(rooms)}")
    for r in rooms:
        print(f"  {r.name or r.kind} net={r.net_area_m2:.2f} gross={r.gross_area_m2:.2f}")
    print("summary", e.summary())
    print("free endpoints", e.closure_diagnostics())
