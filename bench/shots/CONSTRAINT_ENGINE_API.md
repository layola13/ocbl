# 专用约束引擎 API（Blender 插件内，CPU only，stdlib only）

341 条 / 23 类（248 + 必须43 + 建议32 + 可选15 + I1/I3 修正3），表 A 18 行。
判定四态 `PASS / FAIL / UNKNOWN / NA`：缺参数/缺证据/证据过期一律 UNKNOWN，
PASS 带 missing 自动降 UNKNOWN；NA 必须有不适用证明；评分不抵消硬违规。
放行门：P0 FAIL/UNKNOWN 阻断 qualified，P1 未决阻断下单/施工/验收范围。

## 模块

|文件|职责|
|---|---|
|`constraint_engine.py`|规则注册表解析、几何/扫掠/路径/管网原语、Engine、五档求解、修复权限/副本重算/撤销栈、放行门、审计轨迹|
|`constraint_contract.py`|参数契约数据模型：schema 校验、限值表/材料型号报告/设备型号/实测证明、entry 判定、home160 示例包生成|
|`home160_engine.py`|home160 场景适配器（174 可执行检查器）+ 契约包 overlay + 报告生成|
|`home160_example_contract.json`|示例契约包（104 entry，`example:true`，非真实项目证据）|
|`test_constraint_engine.py`|自测：注册表/I1–I12/契约包/五档/修复撤销|

## 规则注册

```python
from constraint_engine import build_registry, Engine, summarise, TIERS
rules, cat_counts, meta = build_registry(manual_path, supplement_path)
# rules: list[Rule(id, cat, cat_name, severity, title, params, condition,
#                   exception, repair, source, severity_by_stage, ...)]
# 检查器: rule_id -> fn(scene) -> partial dict
checkers = {"06.03": lambda sc: {"status": "PASS", "measured": 990,
            "limit": 900, "unit": "mm", "detail": "...", "missing": [],
            "objects": ["door1"], "proposal": None}}
eng = Engine(rules, checkers, dependencies={"06.03": {"openings"}})
results, dt = eng.evaluate(scene)          # 全量
results, dt, affected = eng.incremental(scene, {"furn"})  # 依赖闭包增量
gate = Engine.release_gate(results)        # {qualified, p0_blockers, p1_open, p0_blocker_ids}
summ = summarise(results)                  # {total, by_status, executable, by_cat}
```

Result 字段：`rule, cat, severity（阶段/湿区适老已折算）, title, status,
measured, limit, unit, detail, missing[], objects[], proposal, executable`。
无检查器的规则返回 UNKNOWN + `missing=[checker:<id>, params:<原文>]`，不假绿。
检查器抛异常返回 UNKNOWN + `checker-error:<id>`。

## 参数契约包（输入 JSON）

```json
{
  "pack_id": "home160-example", "version": "1.0", "example": true,
  "project": {"region": "CN", "use": "住宅", "building_type": "住宅",
              "new_or_reno": "新建", "stage": "设计", "clauses": ["GB 55038-2025 表A"]},
  "limits":    {"cof_min": {"value": 0.6, "unit": "COF", "source": "表A 4.1.10"}},
  "materials": {"board_e0": {"kind": "人造板", "model": "...", "grade": "E0",
                             "batch": "...", "report_ref": "material_report", "scope": "柜体"}},
  "equipment": {"rcd_30ma": {"kind": "RCD", "model": "...", "ratings": {"ma": 30},
                             "report_ref": "electrical_design"}},
  "proofs":    {"material_report": {"kind": "material_report", "file": "...",
                "clause": "...", "signer": "...", "scope": "...",
                "expiry": "2027-12-31", "uncertainty": 0}},
  "entries": {
    "15.09": {"measured": 0.65, "limit_ref": "cof_min", "comparator": "min",
              "unit": "COF", "evidence_refs": ["cof_min", "material_report"],
              "note": "湿区防滑"},
    "17.17": {"comparator": "na", "na_proof": "无宠物使用场景声明",
              "evidence_refs": ["site_survey"], "note": "宠物安全"}
  }
}
```

- comparator：`min|max|range|eq|all_true|all_min|all_max|na`；
  `measured` 可为标量/列表/字典（all_* 逐值判），`uncertainty` 做区间判定
  （跨限值即 UNKNOWN）。
- `evidence_refs` 在 proofs/materials/equipment/limits 中解析；
  缺失或过期 → UNKNOWN 并点名 `evidence:<id>` / `evidence-expired:<id>`。
- `example:true` 的包，结果 detail 带 `[示例数据]` 前缀，审计轨迹记
  `pack_example:true`，不得作为真实项目资格。
- 校验：`validate_pack(pack) -> [errors]`；`load_pack(path)` 校验失败抛错。
- 接入场景：`scene["contract_pack"] = pack`；home160 适配器
  `build_scene(contract_pack=pack)` + `checkers_with_pack(pack)`。
  Overlay 规则：契约 entry 只转换 UNKNOWN（缺参/缺证据），
  几何已判 PASS/FAIL 不被覆盖；无检查器但有 entry 的规则自动获得
  通用可执行检查器。

## 五档求解器

```python
out = eng.solve(scene, tier="标准", changed_categories={"furn"},
                candidates=[{"rule": "05.02", "cost": 1, "displacement": 0.3}],
                apply_fn=lambda trial, cand: ...)
# out: {tier, results, summary, release_gate, elapsed_ms, ...档位附加}
```

|档|行为|附加输出|
|---|---|---|
|极速|投影子集：仅可执行 P0/P1，未运行记 UNKNOWN「极速档未运行」|`scope`|
|轻量|增量：依赖闭包重算（无 changed 则全量）|`affected_rules`|
|标准|全量 + 依赖闭包 + 冲突集（P0/P1 FAIL 分组）|`dependency_closure, conflict_set`|
|高级|标准 + 自动修复候选搜索（副本重算，硬条件优先，次序 位移→成本）|`repair_candidates[{rule,mode,accepted,conflict,cost,displacement}]`|
|专业|高级 + 全量证明/审计轨迹|`audit_trail{registry_hash, scene_contract_hash, pack_id, pack_example, gate, rules[]}`，并入 `eng.audit_log`|

档名别名：`fast/light/standard/advanced/pro`。未知档抛 `ValueError`。
低档永不把 UNKNOWN 升级为 PASS。

## 自动修复权限 / 副本重算 / 撤销

```python
eng.repair_permission(candidate)   # "auto" | "preview"
accepted, conflict = eng.repair_trial(scene, candidate, apply_fn, changed)
new_scene, accepted, conflict, mode = eng.apply_repair(scene, candidate, apply_fn)
scene = eng.undo(scene); scene = eng.redo(scene)
```

- `auto` 仅限未锁定可移动物件 + 非预览类规则；结构/燃气/水电/消防/
  防水/开洞/材料/验收类与锁定候选一律 `preview`（预览/报审/工单）。
- 副本重算：目标未解除、引入新 P0/P1 FAIL、或硬条件转 UNKNOWN → 拒绝，
  返回冲突集；接受才压撤销栈。`apply_repair` 只应用接受的 auto 修复，
  原场景不被修改；undo/redo 对称。

## 输出 JSON（home160 报告）

`home160_engine.py` 写 `home160_engine_report.json/.md`：
`registry_meta, table_a[], summary, release_gate, full_ms,
scene_build_solve_ms, incremental{affected_rules,ms},
repair_trial{accepted,conflict_set,undo_depth},
example_pack{entries,summary,release_gate,full_ms,fails,note},
tiers{极速/轻量/标准/高级/专业:{summary,elapsed_ms,...}}, results[]`。

## home160 读数（2026-12-27）

- 无契约包（真实几何口径）：PASS 35 / FAIL 0 / UNKNOWN 286 / NA 20，
  可执行 174，全量约 18ms，qualified=False（P0 阻断 75）。
- 示例契约包（104 entry，示例数据）：PASS 136 / FAIL 2（10.03 管坡、
  14.01 净高，示例故意暴露）/ UNKNOWN 182 / NA 21，
  qualified 仍 False。示例转换只证明补参通道，不证明项目合格。
- 剩余 UNKNOWN 主因：结构/燃气/消防等无检查器规则（167 条）与
  真实型号/报告/实测未提供；补真实契约包后逐条重算。
