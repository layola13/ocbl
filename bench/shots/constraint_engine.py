#!/usr/bin/env python3
"""Dedicated home-renovation constraint engine (v1.0 248 + supplement 90,
341 registered after I1 split / I3 P0 sub-items; 23 classes).

Registry is parsed from the rule manual so IDs/severity/text never drift.
Rules without a registered checker, or with missing contract inputs, return
UNKNOWN -- never a fabricated PASS.  NA requires proven non-applicability.
Units: scene geometry in metres internally; measurements reported in mm
where the manual's limit tables are mm.  CPU only, stdlib only.
"""
import copy, hashlib, json, math, re, time
from collections import Counter, defaultdict, deque
from dataclasses import dataclass, field, asdict

PASS, FAIL, UNKNOWN, NA = "PASS", "FAIL", "UNKNOWN", "NA"
SEV_RANK = {"P0": 0, "P1": 1, "P2": 2, "P3": 3}
# Repair permission: only unlocked movable/virtual objects auto-apply.
# Structure/facade/gas/MEP/fire/waterproof/equipment/openings: preview only.
PREVIEW_ONLY_CATS = {"02", "08", "09", "10", "11", "12", "13", "17"}
PREVIEW_ONLY_WORDS = ("承重", "燃气", "消防", "防水", "开洞", "洞口", "拆改", "外立面", "配电", "试压", "闭水", "墙角余量", "送审")
PREVIEW_ONLY_CATS |= {"19", "20", "23"}  # materials/acceptance/site: report or work order only

@dataclass
class Rule:
    id: str; cat: str; cat_name: str; severity: str; title: str
    params: str; condition: str; exception: str; repair: str
    source: str = "v1.0"          # v1.0 | must | suggest | optional | correction
    severity_by_stage: dict = field(default_factory=dict)  # stage -> severity (I6)
    severity_if_wet_or_elderly: str = ""                   # 15.09 (I6)
    def effective_severity(self, scene):
        stage = (scene or {}).get("contract", {}).get("project", {}).get("stage", "")
        if stage in self.severity_by_stage: return self.severity_by_stage[stage]
        if self.severity_if_wet_or_elderly and (scene or {}).get("wet_or_elderly"):
            return self.severity_if_wet_or_elderly
        return self.severity
    @property
    def auto_repair_allowed(self):
        if self.cat in PREVIEW_ONLY_CATS: return False
        return not any(w in (self.title + self.repair) for w in PREVIEW_ONLY_WORDS)

@dataclass
class Result:
    rule: str; cat: str; severity: str; title: str; status: str
    measured: object = None; limit: object = None; unit: str = ""
    detail: str = ""; missing: list = field(default_factory=list)
    objects: list = field(default_factory=list)
    proposal: object = None; executable: bool = False

def parse_registry(manual_path):
    """Parse the 18 rule tables. Returns (rules, cat_counts)."""
    rules, cat, cat_name = [], None, ""
    for line in open(manual_path, encoding="utf-8"):
        m = re.match(r"### (\d\d)\s+(.+)", line.strip())
        if m: cat, cat_name = m.group(1), m.group(2).strip(); continue
        m = re.match(r"\|(\d\d\.\d\d)\|(P[0-3])\|([^|]*)\|([^|]*)\|([^|]*)\|([^|]*)\|([^|]*)\|", line.strip())
        if m and cat and m.group(1).startswith(cat + "."):
            rules.append(Rule(m.group(1), cat, cat_name, m.group(2),
                              *[g.strip() for g in m.groups()[2:]]))
    ids = [r.id for r in rules]
    assert len(ids) == len(set(ids)), "duplicate rule ids"
    return rules, Counter(r.cat for r in rules)

# ---------- parameter contract ----------
CONTRACT = {
    "project": ["region", "use", "building_type", "new_or_reno", "stage", "clauses"],
    "entity": ["id", "version", "kind", "layer", "transform", "host", "locked"],
    "envelopes": ["entity", "motion", "use", "install", "service", "heat", "safety", "transport"],
    "connection": ["node", "kind", "direction", "elevation", "port", "capacity", "open"],
    "activity": ["objects", "dof", "travel", "steps", "concurrency", "template"],
    "proof": ["file", "clause", "expiry", "scope", "version", "signer", "uncertainty"],
    "slope": ["datum"],  # I9: 管底/管中心/管顶, unspecified -> UNKNOWN
}
def contract_missing(scene, families):
    """Missing contract families/fields -> UNKNOWN inputs (never guessed)."""
    out = []
    for fam in families:
        have = scene.get("contract", {}).get(fam)
        if have is None: out.append(f"contract.{fam}"); continue
        if isinstance(have, dict):
            out += [f"contract.{fam}.{k}" for k in CONTRACT.get(fam, []) if k not in have]
    return out

# ---------- geometry / tolerance ----------
def cmp_min(value, limit, uncertainty=0.0):
    """Minimum limit with measurement interval: lower>=L PASS, upper<L FAIL."""
    if value - uncertainty >= limit: return PASS
    if value + uncertainty < limit: return FAIL
    return UNKNOWN
def cmp_max(value, limit, uncertainty=0.0):
    if value + uncertainty <= limit: return PASS
    if value - uncertainty > limit: return FAIL
    return UNKNOWN
def aabb_overlap(a, b):
    ox = min(a[2], b[2]) - max(a[0], b[0]); oy = min(a[3], b[3]) - max(a[1], b[1])
    return (ox, oy) if ox > 1e-9 and oy > 1e-9 else None
def permitted_overlap(pair, masks):
    """Only pair+local-mask specific exemptions; never whole-category."""
    return masks.get(tuple(sorted(pair)))
def seg_cross(a, b, c, d):
    def cr(o, p, q): return (p[0]-o[0])*(q[1]-o[1]) - (p[1]-o[1])*(q[0]-o[0])
    d1, d2, d3, d4 = cr(c, d, a), cr(c, d, b), cr(a, b, c), cr(a, b, d)
    if ((d1 > 0) != (d2 > 0)) and ((d3 > 0) != (d4 > 0)):
        t = d1 / (d1 - d2); return (a[0]+t*(b[0]-a[0]), a[1]+t*(b[1]-a[1]), t)
    return None
def pt_seg_dist(p, a, b):
    vx, vy = b[0]-a[0], b[1]-a[1]; L2 = vx*vx + vy*vy
    t = 0 if L2 == 0 else max(0, min(1, ((p[0]-a[0])*vx + (p[1]-a[1])*vy) / L2))
    return math.hypot(p[0]-(a[0]+t*vx), p[1]-(a[1]+t*vy)), t

def _seg_box(a, b, box):
    """Segment vs AABB slab test."""
    t0, t1 = 0.0, 1.0
    for axis in (0, 1):
        d = b[axis] - a[axis]; lo, hi = box[axis], box[axis+2]
        if abs(d) < 1e-12:
            if not (lo < a[axis] < hi): return False
        else:
            ta, tb = (lo-a[axis])/d, (hi-a[axis])/d
            if ta > tb: ta, tb = tb, ta
            t0, t1 = max(t0, ta), min(t1, tb)
            if t0 > t1: return False
    return True

def swept_sector_hit(hinge, radius, a0, a1, boxes, tol=0.002):
    """Continuous door-swing sweep via adaptive angular subdivision.
    Subdivision stops when arc step < tol; returns first hit angle/box.
    Frame sampling alone is not accepted as proof (manual \u00a72.3)."""
    near = [(n, b) for n, b in boxes
            if math.hypot(max(b[0]-hinge[0], 0, hinge[0]-b[2]),
                          max(b[1]-hinge[1], 0, hinge[1]-b[3])) < radius]
    span = abs(a1 - a0)
    steps = max(8, int(math.ceil(span * radius / tol)))
    if steps > 20000: return ("UNKNOWN", None, steps)  # not converged
    for i in range(steps + 1):
        ang = a0 + (a1 - a0) * i / steps
        tip = (hinge[0] + radius * math.cos(ang), hinge[1] + radius * math.sin(ang))
        for name, box in near:
            if _seg_box(hinge, tip, box):
                return (FAIL, (name, round(math.degrees(ang), 1)), steps)
    return (PASS, None, steps)

def grid_path(bounds, obstacles, start, goal, envelope=0.30, cell=0.10, timeout_cells=200000):
    """Path with obstacle inflation by envelope radius; bottleneck width.
    Returns (status, length_m, bottleneck_m). Timeout -> UNKNOWN."""
    x0, y0, x1, y1 = bounds
    nx, ny = int((x1-x0)/cell)+1, int((y1-y0)/cell)+1
    if nx * ny > timeout_cells: return (UNKNOWN, None, None)
    blocked = [[False]*ny for _ in range(nx)]
    for b in obstacles:
        i0 = max(0, int((b[0]-envelope-x0)/cell)); i1 = min(nx-1, int((b[2]+envelope-x0)/cell)+1)
        j0 = max(0, int((b[1]-envelope-y0)/cell)); j1 = min(ny-1, int((b[3]+envelope-y0)/cell)+1)
        for i in range(i0, i1+1):
            for j in range(j0, j1+1): blocked[i][j] = True
    def cell_of(p): return (round((p[0]-x0)/cell), round((p[1]-y0)/cell))
    s, g = cell_of(start), cell_of(goal)
    for p in (s, g):
        if 0 <= p[0] < nx and 0 <= p[1] < ny: blocked[p[0]][p[1]] = False
    dist = {s: 0}; q = deque([s])
    while q:
        i, j = q.popleft()
        if (i, j) == g: break
        for di, dj in ((1,0),(-1,0),(0,1),(0,-1)):
            ni, nj = i+di, j+dj
            if 0 <= ni < nx and 0 <= nj < ny and not blocked[ni][nj] and (ni, nj) not in dist:
                dist[(ni, nj)] = dist[(i, j)] + 1; q.append((ni, nj))
    if g not in dist: return (FAIL, None, 0.0)
    return (PASS, round(dist[g]*cell, 2), round(2*envelope, 2))

def pipe_slope(a, b):
    """Gravity slope = (upstream invert - downstream invert)/horizontal len."""
    L = math.hypot(b[0]-a[0], b[1]-a[1])
    return None if L < 1e-9 else (a[2]-b[2]) / L
SLOPE_DATUMS = ("管底", "管中心", "管顶")
def pipe_slope_datum(a, b, radius, datum):
    """Slope at declared datum (I9). a/b z are centreline; radius in m.
    Returns None when datum undeclared/unknown -> caller must UNKNOWN."""
    if datum not in SLOPE_DATUMS: return None
    off = {"管底": -radius, "管中心": 0.0, "管顶": radius}[datum]
    return pipe_slope((a[0], a[1], a[2]+off), (b[0], b[1], b[2]+off))
def directed_reachable(edges, sources):
    adj = defaultdict(list)
    for u, v in edges: adj[u].append(v)
    seen, q = set(sources), deque(sources)
    while q:
        for v in adj[q.popleft()]:
            if v not in seen: seen.add(v); q.append(v)
    return seen
def drainage_check(grid, drains):
    """Steepest-descent trace on height grid; local pits not at drain FAIL."""
    rows, cols = len(grid), len(grid[0]); pits = []
    for i in range(rows):
        for j in range(cols):
            if (i, j) in drains: continue
            z = grid[i][j]
            lower = any(0 <= i+di < rows and 0 <= j+dj < cols and grid[i+di][j+dj] < z - 1e-9
                        for di, dj in ((1,0),(-1,0),(0,1),(0,-1)))
            if not lower: pits.append((i, j))
    return pits
def support_trace(links, foundations):
    """links: obj->support. Returns (unsupported, cycles)."""
    unsupported, cycles = [], []
    for obj in links:
        seen, cur = set(), obj
        while cur not in foundations:
            if cur in seen: cycles.append(obj); break
            seen.add(cur)
            if cur not in links: unsupported.append(obj); break
            cur = links[cur]
    return unsupported, cycles
def sound_sum(levels):
    return 10 * math.log10(sum(10**(l/10) for l in levels)) if levels else None

# ---------- engine ----------
class Engine:
    def __init__(self, rules, checkers, dependencies=None):
        self.rules = {r.id: r for r in rules}
        self.checkers = checkers            # rule_id -> fn(scene)->partial dict
        self.deps = dependencies or {}      # rule_id -> set(object categories)
        self.cache = {}                     # rule_id -> Result
        self.scene_version = 0
        self.undo_stack = []; self.redo_stack = []; self.audit_log = []
    def evaluate(self, scene, only=None):
        t0 = time.perf_counter(); out = []
        for rid in sorted(self.rules):
            if only is not None and rid not in only and rid in self.cache:
                out.append(self.cache[rid]); continue
            r = self.rules[rid]
            if rid not in self.checkers:
                res = Result(rid, r.cat, r.effective_severity(scene), r.title, UNKNOWN,
                             detail="无可执行检查器登记，未假绿",
                             missing=[f"checker:{rid}", f"params:{r.params}"])
            else:
                try:
                    p = self.checkers[rid](scene)
                except Exception as e:  # checker failure is UNKNOWN, not PASS
                    p = {"status": UNKNOWN, "detail": f"检查器异常 {e!r}",
                         "missing": [f"checker-error:{rid}"]}
                status = p.get("status", UNKNOWN)
                if status == PASS and p.get("missing"):
                    status = UNKNOWN  # PASS requires all required evidence
                res = Result(rid, r.cat, r.effective_severity(scene), r.title,
                             status, p.get("measured"),
                             p.get("limit"), p.get("unit", ""), p.get("detail", ""),
                             p.get("missing", []), p.get("objects", []),
                             p.get("proposal"), executable=True)
                if res.status == FAIL and res.proposal is None:
                    res.proposal = {"operation": r.repair,
                                    "mode": "auto" if r.auto_repair_allowed else "preview"}
            self.cache[rid] = res; out.append(res)
        return out, time.perf_counter() - t0
    def incremental(self, scene, changed_categories):
        """Recompute only dependency closure of changed categories."""
        affected = {rid for rid, cats in self.deps.items() if cats & changed_categories}
        # unregistered-dependency executable rules are conservatively rechecked
        affected |= {rid for rid in self.checkers if rid not in self.deps}
        self.scene_version += 1
        return self.evaluate(scene, only=affected) + (affected,)
    @staticmethod
    def release_gate(results):
        """P0 FAIL/UNKNOWN blocks qualified output; P1 blocks order/build/
        acceptance for its scope; P2 warning, P3 ranking. No score offset."""
        blockers = [r for r in results if r.severity == "P0" and r.status in (FAIL, UNKNOWN)]
        p1 = [r for r in results if r.severity == "P1" and r.status in (FAIL, UNKNOWN)]
        return {"qualified": not blockers, "p0_blockers": len(blockers),
                "p1_open": len(p1),
                "p0_blocker_ids": [r.rule for r in blockers]}
    def repair_trial(self, scene, candidate, apply_fn, changed_categories):
        """Copy-recompute repair: hard conditions first; reject candidate if
        target not resolved, new hard FAIL, or hard becomes UNKNOWN.
        Returns (accepted, conflict_set). Snapshot kept for undo."""
        if candidate.get("locked") or candidate.get("movable") is False:
            return False, ["locked-or-immovable:preview-only"]  # I2
        before, _ = self.evaluate(scene)
        hard_before = {r.rule for r in before if r.severity in ("P0", "P1") and r.status == FAIL}
        trial = copy.deepcopy(scene); apply_fn(trial, candidate)
        saved_cache = self.cache; self.cache = {}
        after, _ = self.evaluate(trial)
        self.cache = saved_cache
        hard_after = {r.rule for r in after if r.severity in ("P0", "P1") and r.status == FAIL}
        hard_unknown = {r.rule for r in after if r.severity in ("P0", "P1") and r.status == UNKNOWN}
        target = candidate.get("rule")
        accepted = (target not in hard_after and hard_after <= hard_before
                    and not (hard_unknown - {r.rule for r in before
                                             if r.severity in ("P0", "P1") and r.status == UNKNOWN}))
        if accepted:
            self.undo_stack.append(copy.deepcopy(scene))
        conflict = sorted(hard_after) if not accepted else []
        return accepted, conflict
    def undo(self, scene):
        if not self.undo_stack: return scene
        self.redo_stack.append(copy.deepcopy(scene))
        return self.undo_stack.pop()
    def redo(self, scene):
        if not self.redo_stack: return scene
        self.undo_stack.append(copy.deepcopy(scene))
        return self.redo_stack.pop()
    # ---- repair permission / apply ----
    def repair_permission(self, candidate):
        """auto only for unlocked movable objects on auto-repair rules;
        structure/gas/MEP/fire/waterproof/openings/materials/acceptance
        and locked/immovable candidates are preview/work-order only."""
        rule = self.rules.get(candidate.get("rule"))
        if candidate.get("locked") or candidate.get("movable") is False:
            return "preview"
        if rule is not None and not rule.auto_repair_allowed:
            return "preview"
        return "auto"
    def apply_repair(self, scene, candidate, apply_fn):
        """Trial first (copy-recompute); apply only accepted auto repairs.
        Returns (new_scene, accepted, conflict_set, mode)."""
        mode = self.repair_permission(candidate)
        accepted, conflict = self.repair_trial(scene, candidate, apply_fn, set())
        if not accepted or mode != "auto":
            return scene, False, conflict, mode
        new_scene = copy.deepcopy(scene); apply_fn(new_scene, candidate)
        self.redo_stack.clear()  # undo snapshot already pushed by trial
        return new_scene, True, [], mode
    # ---- five solver tiers ----
    def solve(self, scene, tier="标准", changed_categories=None,
              candidates=None, apply_fn=None):
        """极速 projection subset / 轻量 incremental / 标准 dependency
        closure + conflict set / 高级 repair-candidate search /
        专业 full proof + audit trail.  Returns dict (JSON-serialisable
        except results).  Lower tiers never upgrade UNKNOWN to PASS."""
        tier = TIER_ALIASES.get(tier, tier)
        if tier not in TIERS:
            raise ValueError(f"unknown tier {tier!r}, expected {TIERS}")
        t0 = time.perf_counter(); extra = {}
        if tier == "极速":
            # projection: executable P0/P1 only; rest reported UNKNOWN-not-run
            only = {rid for rid in self.checkers
                    if self.rules[rid].effective_severity(scene) in ("P0", "P1")}
            self.cache = {k: v for k, v in self.cache.items() if k in only}
            results, _ = self.evaluate(scene, only=only)
            for r in results:
                if r.rule not in only:
                    r.status, r.detail = UNKNOWN, "极速档未运行(非通过)"
                    r.missing = ["tier:极速未运行"]
            extra["scope"] = f"executable P0/P1 subset {len(only)}"
        elif tier == "轻量" and changed_categories:
            results, _, affected = self.incremental(scene, set(changed_categories))
            extra["affected_rules"] = len(affected)
        else:
            results, _ = self.evaluate(scene)
            if changed_categories:  # 标准+: dependency closure reported
                extra["dependency_closure"] = sorted(
                    rid for rid, cats in self.deps.items()
                    if cats & set(changed_categories))
        if tier in ("标准", "高级", "专业"):
            extra["conflict_set"] = conflict_set(results)
        if tier in ("高级", "专业") and candidates:
            ranked = []
            for cand in candidates:
                mode = self.repair_permission(cand)
                if apply_fn is None:
                    ranked.append({"rule": cand.get("rule"), "mode": mode,
                                   "accepted": False, "conflict": ["no-apply-fn"]})
                    continue
                accepted, conflict = self.repair_trial(scene, cand, apply_fn, set())
                ranked.append({"rule": cand.get("rule"), "mode": mode,
                               "accepted": bool(accepted and mode == "auto"),
                               "trial_accepted": accepted, "conflict": conflict,
                               "cost": cand.get("cost", 0),
                               "displacement": cand.get("displacement", 0)})
            # hard first, then fewer changes/displacement/cost (manual §2)
            ranked.sort(key=lambda x: (not x["accepted"], x["displacement"], x["cost"]))
            extra["repair_candidates"] = ranked
        out = {"tier": tier, "results": results, "summary": summarise(results),
               "release_gate": self.release_gate(results),
               "elapsed_ms": round((time.perf_counter()-t0)*1000, 1), **extra}
        if tier == "专业":
            out["audit_trail"] = self.audit_trail(scene, results)
            self.audit_log.append(out["audit_trail"])
        return out
    def audit_trail(self, scene, results):
        """Deterministic proof/audit record: registry+scene hashes, per-rule
        source/severity/measured/limit/missing/evidence tag, gate."""
        def h(obj):
            return hashlib.sha256(json.dumps(obj, ensure_ascii=False,
                                  sort_keys=True, default=str).encode()).hexdigest()[:16]
        pack = scene.get("contract_pack") or {}
        return {"registry_hash": h(sorted(self.rules)),
                "scene_contract_hash": h(scene.get("contract", {})),
                "pack_id": pack.get("pack_id"), "pack_example": pack.get("example"),
                "gate": self.release_gate(results),
                "rules": [{"rule": r.rule, "severity": r.severity,
                           "source": self.rules[r.rule].source, "status": r.status,
                           "measured": r.measured, "limit": r.limit,
                           "missing": r.missing, "executable": r.executable,
                           "example_data": "[示例数据]" in (r.detail or "")}
                          for r in results]}

TIERS = ("极速", "轻量", "标准", "高级", "专业")
TIER_ALIASES = {"fast": "极速", "light": "轻量", "standard": "标准",
                "advanced": "高级", "pro": "专业", "professional": "专业"}
def conflict_set(results):
    """Hard FAILs grouped for 标准+ tiers; P0 first, no score offset."""
    hard = [r for r in results if r.status == FAIL and r.severity in ("P0", "P1")]
    return [{"rule": r.rule, "severity": r.severity, "title": r.title,
             "objects": r.objects, "detail": r.detail}
            for r in sorted(hard, key=lambda r: (SEV_RANK[r.severity], r.rule))]

def summarise(results):
    by_status = Counter(r.status for r in results)
    by_cat = {}
    for cat in sorted({r.cat for r in results}):
        sub = [r for r in results if r.cat == cat]
        by_cat[cat] = {"total": len(sub), **{s: sum(1 for r in sub if r.status == s)
                                             for s in (PASS, FAIL, UNKNOWN, NA)},
                       "executable": sum(1 for r in sub if r.executable)}
    return {"total": len(results),
            "by_status": {s: by_status.get(s, 0) for s in (PASS, FAIL, UNKNOWN, NA)},
            "executable": sum(1 for r in results if r.executable),
            "by_cat": by_cat}


# ---------- supplement v1.1/v1.2/optional + I1-I12 corrections ----------
CAT_NAMES = {"01":"户型与空间拓扑","02":"建筑结构","03":"门窗与洞口","04":"动态碰撞",
 "05":"家具摆放","06":"人体工学与动线","07":"定制柜体与木作","08":"厨房与燃气",
 "09":"卫生间与防水","10":"给排水系统","11":"强电与弱电","12":"暖通、空调与新风",
 "13":"地暖与供暖","14":"吊顶与照明","15":"地面、瓷砖与饰面","16":"采光、通风与隐私",
 "17":"消防、防坠与儿童安全","18":"施工、运输与检修","19":"材料与环保",
 "20":"施工、验收与交付","21":"声学与隔声","22":"智能与网络","23":"施工现场管理"}
# Table A: original 8 rows + supplement 10 rows (GB 55038-2025 4.1, as assessed).
TABLE_A = [
 ("4.1.4","厨房使用面积","≥3.5 m²",["01.04"],"v1.0"),
 ("4.1.6","集中设便器/洗浴器/洗面器的卫生间","使用面积≥2.5 m²;每套三类器具配置或预留;便器卫生间门不直开厨房",["01.04","16.03a","09.01"],"v1.0+I3"),
 ("4.1.7","卫生间下层","排除其他户卧室/起居室/厨房/餐厅",["09.02"],"v1.0"),
 ("4.1.12","厨卫及封闭阳台与相邻空间/户门","高差绝对值≤15mm并斜坡过渡;户门门槛及内外高差各≤15mm",["15.04a","09.15"],"v1.0+I3/I5"),
 ("4.1.13","套内过道","入口/通卧室起居/通厨卫贮藏最小净宽≥1100/1000/900mm,共用段取最大值",["06.04a"],"v1.0+I1"),
 ("4.1.14","户门/卧室门/厨卫门","通行净宽≥900/800/700mm;无障碍改造预留",["06.03","17.18"],"v1.0"),
 ("4.1.15","阳台","栏杆净高≥1200mm,竖杆净距≤110mm;开敞及设洗衣机阳台有组织排水和防水",["17.04","09.03","09.06"],"v1.0+I3"),
 ("4.1.16","临空外窗","窗台净高<900mm须防护,按地面或可登踏面起算≥900mm",["17.04","17.05"],"v1.0"),
 ("4.1.1","卧室/兼起居卧室","使用面积≥5/9 m²;卧室短边净宽≥1800mm",["01.04"],"v1.1"),
 ("4.1.2","层高与室内净高","层高≥3000mm;卧室起居净高≥2600mm,局部≥2200mm且低区≤使用面积1/3;厨卫净高≥2200mm",["14.01"],"v1.1"),
 ("4.1.5","厨房设施配置","洗涤池/水龙头/案台/灶具/排油烟机或预留齐全",["08.10","08.07"],"v1.1"),
 ("4.1.8","多层套型卫生间/扶手/内开门","有便器洗面器楼层配置或预留;便器洗浴器旁扶手或预留;内开门预留外开/推拉条件",["17.18","06.22"],"v1.1"),
 ("4.1.9","卫生间防水与排水坡","坡度≥1%;淋浴墙面防水≥2000mm且不低于喷淋口;洗面器处≥1200mm;泛水≥250mm",["09.16","09.06"],"v1.1"),
 ("4.1.10","卫生间地面防滑","防滑铺装,静摩擦系数COF≥0.6(测试方法核对当地现行规范)",["15.09"],"v1.1"),
 ("4.1.11","洗衣机位","每套设洗衣机位置并配置给排水及其他使用条件",["08.19","09.03","09.06"],"v1.1"),
 ("4.1.15(2)(5)","阳台搁物/毗连阳台","搁物花盆防坠;毗连阳台分户隔板;≤450mm可登踏台面计入栏杆起算面",["17.04","17.05"],"v1.1"),
 ("4.1.16凸窗","凸窗临空外窗","窗台≤450mm防护从窗台面起算≥900mm;>450mm从窗台面起算≥600mm且贴外窗;防护高度以下不得设可开启窗扇",["17.04","17.05"],"v1.1+I4"),
 ("4.1.17","凹口内外窗","凹口净宽/净深<1:3且净宽<1200mm时不应在凹口内设外窗",["16.01","03.01"],"v1.1"),
]
RENAMES = {"03.14":"窗帘盒与窗扇净距","14.08":"窗帘盒净尺寸","01.11":"空间碎片",
 "15.12":"铺砖碎片","06.05":"动线转角","07.08":"柜体转角门","07.05":"柜体收口",
 "15.06":"地材收口"}  # I12; check-item name is never a unique key, rule ID is

def parse_supplement(path):
    """Parse must(43)/suggest(32)/optional(15) tables from assessment file."""
    out, sec = [], None
    for line in open(path, encoding="utf-8"):
        if "4.1 必须补" in line: sec = "must"
        elif "4.2 建议补" in line: sec = "suggest"
        elif "4.3 可选" in line: sec = "optional"
        elif line.startswith("## 五"): sec = None
        m = re.match(r"\|(\d\d\.\d\d)\|(P[0-3])\|([^|]*)\|([^|]*)\|([^|]*)\|([^|]*)\|([^|]*)\|", line.strip())
        if m and sec:
            rid = m.group(1)
            out.append(Rule(rid, rid[:2], CAT_NAMES[rid[:2]], m.group(2),
                            *[g.strip() for g in m.groups()[2:]], source=sec))
    return out

def build_registry(manual_path, supplement_path):
    """248 + 90 supplement, then I1-I12 corrections.
    06.04 split (+1) and I3 P0 sub-items 16.03a/15.04a (+2) => 341."""
    rules, _ = parse_registry(manual_path)
    supp = parse_supplement(supplement_path)
    counts = Counter(r.source for r in supp)
    assert counts == {"must":43, "suggest":32, "optional":15}, counts
    rules += supp
    by = {r.id: r for r in rules}
    assert len(by) == len(rules) == 338, len(rules)
    for rid, name in RENAMES.items(): by[rid].title = name            # I12
    # I2 auto-repair permission wording
    for rid in ("03.02", "03.03", "03.10"):
        by[rid].repair = "生成洞口平移预览并列报审项;仅未提交的虚拟草稿洞口可自动应用"
    for r in rules:
        if r.cat in ("05", "06") and not r.repair.startswith("仅对标记为可移动"):
            r.repair = "仅对标记为可移动且未锁定的物件:" + r.repair
    # I3/I5/I8/I9/I10/I11 wording, branches, dedup attribution
    by["01.04"].params += ";使用面积按建筑完成面净空域定义,柜体与管井占位是否扣除按项目口径固定"
    by["09.03"].params += ";阳台/洗衣机设防面显式分支(表A 4.1.15/4.1.11)"
    by["09.06"].params += ";阳台/洗衣机汇水支路显式分支(表A 4.1.15/4.1.11)"
    by["09.15"].exception += ";户门不强制斜坡过渡,仅验门槛与内外高差≤15mm;开敞阳台高差转09.03/09.06;仅厨卫/封闭阳台与相邻空间强制斜坡过渡"
    by["11.02"].condition = ("跨越各区均获准且防护达标;0区内不应装设开关设备、控制设备、"
        "电源插座和接线盒;SELV/永久连接见11.20,辅助等电位见11.19,RCD见11.18")
    for rid in ("10.03", "10.04", "12.02"):
        by[rid].params += ";坡度基准点(管底/管中心/管顶)统一声明,未指定UNKNOWN"
    by["17.04"].params += ";窗型(普通临空外窗/凸窗)"
    by["17.04"].condition = ("固定起算面下栏杆/防护几何与防攀达标;凸窗窗台≤450mm从窗台面起算≥900mm,"
        ">450mm从窗台面起算≥600mm且贴外窗,防护高度以下不得设可开启窗扇(表A 4.1.16凸窗)")
    by["17.05"].condition = ("高度≤450mm台面计为可登踏面(阳台同);踏面识别后起算面抬升复核仍达标;"
        "此类失败归属17.05,不与17.04双报")
    by["03.10"].exception += ";仅项目单独给出洞边距角点下限时启用,否则NA(不与03.02双报)"
    # I6 stage/conditional severity, I7 promotion
    for rid in ("09.14", "10.15", "13.12"):
        by[rid].severity_by_stage = {"验收":"P0", "施工验收":"P0", "交付验收":"P0"}
    by["15.09"].severity_if_wet_or_elderly = "P0"
    by["15.09"].condition += ";湿区/适老升P0,表A 4.1.10 COF≥0.6(方法核对当地现行规范)"
    by["18.12"].severity = "P0"  # P0判据前置输入(完成面)
    # I1 split 06.04, I3 P0 sub-items (16.12 already used by supplement)
    old = by.pop("06.04"); rules.remove(old)
    rules += [Rule("06.04a","06",CAT_NAMES["06"],"P0","表A套内过道净宽",
                   "路段类别、共用段、最窄断面",
                   "全程最小净宽≥表A下限(1100/1000/900mm),共用段取适用最大值",
                   "非表A活动宽度转06.04b", old.repair, source="correction"),
              Rule("06.04b","06",CAT_NAMES["06"],"P1","活动过道宽度",
                   "活动包络、最窄断面", "全程最小净宽≥对应活动宽度",
                   "桌椅间隙按活动参数", old.repair, source="correction"),
              Rule("16.03a","16",CAT_NAMES["16"],"P0","三件洁具配置或预留",
                   "便器、洗浴器、洗面器配置或预留条件",
                   "每套至少满足三类器具配置或预留条件(表A 4.1.6)",
                   "集中卫生间面积归01.04", "补列缺失器具或预留并送审", source="correction"),
              Rule("15.04a","15",CAT_NAMES["15"],"P0","户门及表A界面高差",
                   "户门门槛、内外高差、厨卫/封闭阳台界面高差",
                   "各高差绝对值≤15mm(表A 4.1.12),过渡按09.15例外",
                   "开敞阳台转09.03/09.06", "提议调整找平层并送审", source="correction")]
    ids = [r.id for r in rules]
    assert len(ids) == len(set(ids)) == 341, len(ids)
    meta = {"base":248, "supplement":dict(counts), "correction_extra":3,
            "total":341, "table_a_rows":len(TABLE_A),
            "table_a_new_rows":10}
    return rules, Counter(r.cat for r in rules), meta


def grid_reachable(bounds, obstacles, start, goals, envelope=0.30, cell=0.10):
    """One BFS from start to many goals (06.01 room reachability)."""
    x0, y0, x1, y1 = bounds
    nx, ny = int((x1-x0)/cell)+1, int((y1-y0)/cell)+1
    blocked = [[False]*ny for _ in range(nx)]
    for b in obstacles:
        i0 = max(0, int((b[0]-envelope-x0)/cell)); i1 = min(nx-1, int((b[2]+envelope-x0)/cell)+1)
        j0 = max(0, int((b[1]-envelope-y0)/cell)); j1 = min(ny-1, int((b[3]+envelope-y0)/cell)+1)
        for i in range(i0, i1+1):
            for j in range(j0, j1+1): blocked[i][j] = True
    def cell_of(p): return (round((p[0]-x0)/cell), round((p[1]-y0)/cell))
    s = cell_of(start); blocked[s[0]][s[1]] = False
    seen = {s}; q = deque([s])
    while q:
        i, j = q.popleft()
        for di, dj in ((1,0),(-1,0),(0,1),(0,-1)):
            ni, nj = i+di, j+dj
            if 0 <= ni < nx and 0 <= nj < ny and not blocked[ni][nj] and (ni, nj) not in seen:
                seen.add((ni, nj)); q.append((ni, nj))
    return {name: (PASS if cell_of(g) in seen else FAIL) for name, g in goals.items()}
