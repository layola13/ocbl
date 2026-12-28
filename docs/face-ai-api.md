# face() AI 开放接口 (MPFB 抄袭线程5/8)

AI 直接调参生成人头:写一个 JSON(全参数可选),校验后生成
`.pipe`,再 `bob eval` 出 OBJ/渲染。参数面与 MPFB2 的
target 分类对齐(eyes/nose/mouth/chin/ears/cheeks/head/
expression),但本接口是绝对量(米),不是 0..1 morph 权重;
换算:权重式调参先乘 `head_w` 得米。默认值 = 2026-12-28
76 项实测(`docs/head-constraints.json`),`head_w=0.18m`。

## 调用

```sh
python3 examples/face_ai.py examples/face_ai_head.json -o /tmp/head.pipe
./bob eval --out /tmp/head.obj --render /tmp/head.png /tmp/head.pipe
# 只校验不生成:
python3 examples/face_ai.py params.json --check
# 严格模式:跨参数硬约束违例即报错退出(默认只警告):
python3 examples/face_ai.py params.json --strict -o /tmp/head.pipe
```

最小示例(只改三项,其余实测默认):

```json
{"nose_h": 0.02, "mouth_arc": 0.6, "neck_r": 0.057}
```

生成脚本等价于:

```
head = clay("ellipsoid", size=(head_w, head_d, head_h), cell=cell)
  | face(head_w=..., ..., at=(x,y,z), k=..., cell=...)
```

坐标:x 左右、z 高、y 深,脸朝 -y,原点头中心。
Schema:`docs/face-ai-api.schema.json`(JSON Schema
2020-12,`additionalProperties:false`,未知键报错)。

## 参数表(默认/范围/语义)

| 参数 | 组 | 默认(m) | 默认/W | 范围(m) | 单位 | 语义 | MPFB 类比 |
|---|---|---|---|---|---|---|---|
| `head_w` | head | 0.18 | 1.000 | 0.12..0.26 | m | 头宽(双颞最大宽),全表归一化基准W | head/head-scale-horiz |
| `head_h` | head | 0.24444 | 1.358 | 0.16..0.34 | m | 头高(颏下至头顶),默认1.358W | head/head-scale-vert |
| `head_d` | head | 0.22392 | 1.244 | 0.16..0.32 | m | 头深(眉间至枕后),默认1.244W | head/head-scale-depth |
| `eye_spacing` | eyes | 0.07416 | 0.412 | 0.054..0.09 | m | 瞳距IPD,默认0.412W,硬界0.30-0.50W | eyes/eye-spacing |
| `eye_w` | eyes | 0.03258 | 0.181 | 0.0234..0.0432 | m | 单眼宽,默认0.181W,硬界0.13-0.24W | eyes/eye-size |
| `eye_h` | eyes | 0.01188 | 0.066 | 0.006..0.02 | m | 眼裂高,默认0.066W | eyes/eye-height |
| `eye_depth` | eyes | 0.01404 | 0.078 | 0.004..0.026 | m | 眼窝深(眉弓至角膜),默认0.078W;眼球须凸出不得凹陷 | eyes/eye-socket-depth |
| `eye_z` | eyes | 0.00324 | 0.018 | -0.02..0.03 | m | 瞳孔中心z(头中心系,+上),默认+0.018W | eyes/eye-height-pos |
| `brow_h` | brows | 0.0044 | 0.024 | 0.001..0.012 | m | 眉厚(未实测,软先验);眉长=1.72*eye_w,眉在瞳上0.117W | eyebrows/brow-thickness |
| `nose_len` | nose | 0.05076 | 0.282 | 0.035..0.075 | m | 瞳至鼻底长,默认0.282W(眉间至鼻底0.389W) | nose/nose-length |
| `nose_h` | nose | 0.01584 | 0.088 | 0.004..0.03 | m | 鼻尖突出量,默认0.088W;鼻尖角105.7度 | nose/nose-protrusion |
| `nose_w` | nose | 0.03546 | 0.197 | 0.0252..0.0468 | m | 鼻宽(双翼),默认0.197W,硬界0.14-0.26W;鼻孔镜像对称 | nose/nose-width |
| `mouth_w` | mouth | 0.05976 | 0.332 | 0.045..0.0756 | m | 口宽,默认0.332W,硬界0.25-0.42W | mouth/mouth-width |
| `mouth_arc` | mouth | 0.25 | 1.389 | -1..1 | 1 | 口角弧度(正=上扬微笑,负=下垂,未实测软先验) | expression/mouth-smile |
| `mouth_depth` | mouth | 0.00936 | 0.052 | 0.002..0.02 | m | 上唇高/唇深,默认0.052W(下唇0.067W) | mouth/lip-thickness |
| `mouth_z` | mouth | -0.07272 | -0.404 | -0.11..-0.04 | m | 口中心z,默认-0.404W;人中0.088W | mouth/mouth-height-pos |
| `ear_h` | ears | 0.0522 | 0.290 | 0.0378..0.0666 | m | 耳长,默认0.290W,硬界0.21-0.37W | ears/ear-size |
| `ear_w` | ears | 0.01638 | 0.091 | 0.008..0.028 | m | 耳宽,默认0.091W | ears/ear-width |
| `ear_z` | ears | -0.03168 | -0.176 | -0.07..0.01 | m | 耳中心z,默认-0.176W(耳顶瞳下0.049W,禁用耳顶齐眉规则) | ears/ear-height-pos |
| `cheek_w` | cheeks | 0.01584 | 0.088 | 0..0.03 | m | 颧突量,颧宽默认0.855W | cheeks/cheekbone |
| `chin_h` | chin | 0.01872 | 0.104 | 0.006..0.04 | m | 颏高半量,全颏高0.207W;下巴颈部禁止融合 | chin/chin-height |
| `hair_h` | hair | 0 | 0.000 | 0..0.08 | m | 发高(0=无发),未实测软先验 | hair/hair-volume |
| `neck_r` | neck | 0 | 0.000 | 0..0.09 | m | 颈半径(0=无颈;启用实测0.318W,颈宽0.637W);过大触发下巴颈融合报警 | neck/neck-width |
| `k` | blend | 0.004 | 0.022 | 0.0005..0.012 | m | smin/smax平滑半径,小k只局部软化,不得吃掉眼眶/下颌线 | - |
| `cell` | mesh | 0.003 | 0.017 | 0.001..0.008 | m | 体素格距,越小越细越慢;唇缝细节需<=0.0022 | - |
| `at` | placement | [0,0,0] | - | 任意 | m | 头中心位置,脸朝-y | - |

范围口径:有实测硬界者(eye_spacing/eye_w/nose_w/
mouth_w/ear_h/H-W)按 `docs/head-functions.md` 硬界
×0.18m;余者为工程容差(单样本实测,非人群统计)。
缩放整头:所有长度参数同乘系数,`mouth_arc` 不变,
`k/cell` 按细节需求单独定。

## 跨参数硬约束(转换器校验,--strict 报错)

- H/W ∈ [1.20,1.50](实测 1.358);eye_spacing/W ∈
  [0.30,0.50];mouth_w/W ∈ [0.25,0.42];nose_w/W ∈
  [0.14,0.26];ear_h/W ∈ [0.21,0.37]。
- 眼:眼球完整凸球硬并集最后施加,眼眶凹陷+眼睑包覆
  只露虹膜区,禁止裸球/泄气凹陷(`eye_*_convex_warn`)。
- 鼻孔镜像对称(位置/大小/形状,容差 ±0.035W);
  鼻桥曲率连续、鼻翼对称、突出 0.088W、鼻尖角
  105.7°、鼻唇角 122.0°。
- 嘴:唇闭合线、人中 0.088W、口角对称、上下唇
  0.052/0.067W、E 线 -0.022/-0.014W。
- 头颈禁止融合:下颌线/颏下间隙/颈宽 0.637W/颏颈角
  须可测,`neck_r > 0.38W` 或 `chin_h` 过小触发
  `chin_neck_fusion_warn` 风险警告。
- 对称:成对器官 dy ≤0.02H、中点偏移 ≤0.035W、
  尺寸比 ≤1.25;缺器官/缺 landmark = INVALID,
  不许静默通过。

## AI 调参建议

一次只动一组(eyes/nose/mouth/...),步长 ≤10% 默认值;
改完跑 `--check` 看警告,再渲染石膏图核眼眶/鼻/嘴/
下巴颈四处;黑白 IoU 是硬指标,Jev 分开评审 100/95。

冒烟读数(2026-12-28):cell=0.006,neck_r=0.057,生成+eval 11.9s,F=13998,WT=NO g=3 NM=31(残差,非水密,如实标注)。
