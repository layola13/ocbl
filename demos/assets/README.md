# demos/assets — MPFB 白模型资产

MakeHuman / MPFB2 白模型（皮肤先行，无眼球无眉毛），**CC0 1.0**，出处见
`mpfb/LICENSE.ASSETS.md`（Data Collection AB / Joel Palmius / Jonas Hauquier, 2020）。
MPFB 代码为 GPL，本仓未复制其代码；此处仅 CC0 数据资产。

## 内容

- `mpfb/base_head.obj` — 基础网格头+颈肩子集（眼眶+眼睑已成形）
- `mpfb/index_map.txt` — 子集顶点 → 原始全网格顶点索引（target 按此寻址）
- `mpfb/targets/` — 296 个 morph target（chin/eyebrows/forehead/head/l-eye/
  r-eye/mouth/neck/nose/universal macro 等），格式 `index dx dy dz`
- `mpfb/presets.json` — 30 种白模型预设清单 + target 全表
- `mpfb/LICENSE.ASSETS.md` — CC0 全文

## 白模型预设（30 种）

年龄 baby/child/young/middleage/old × 种族 caucasian/african/asian ×
性别 female/male，命名如 `middleage_caucasian_female`、`old_african_female`。

## AI 调用

流程：选白模型预设 → 皮肤 → 装眼睛 → 装眉毛 → DIFF 循环调参
（渲染 vs 参考黑白/法线 diff，自动调 morph 权重）。

Pipe op（`src/mpfb.ml`）：

```
mpfb_face(scale=0.1, at=(0,0,0), preset="middleage_caucasian_female", eyes=false, brows=false)
```

OCaml：`Mpfb.face ?scale ?at ?preset ?eyes ?brows ?weights ?offsets ()`

参数接口：`docs/face-ai-api.md` + `docs/face-ai-api.schema.json`
（26 参数）；face targets 108 个 AI 参数见 `docs/mpfb-face-targets.md`
（如 `nose.width`）；宏参数（gender/age/weight/race/表情）见
`docs/mpfb-macro.md`。约束验证：`bench/head2/validate_morph.py MESH.obj --json`
（眼眶/眼睑/鼻/嘴/下巴颈融合报警）。

注：macro targets 未全量落地前，请求未覆盖预设响亮报错，不静默冒充。
