# 建模底层缺接口清单（对照 MPFB / Blender 插件功能面）

2026-12-28 挖掘。口径：MPFB v2 面板（New human / Model / Apply assets /
Manage save files / Rigging / Create assets / Operations / System and
resources / Developer）+ Blender 建模底层通用面，逐项对 ocbl 现有接口
（src/ 模块 + pipe op + AI JSON spec）。状态：有 / 半 / 缺。
优先级：P0 = 女性机器人真模型当晚必需；P1 = 角色管线完整；
P2 = 通用建模底层；P3 = 远期。每项给 AI 调用形态（拟定签名，
实现时照此注册 pipe op + JSON schema，AI 一次调用一组参数）。

2026-12-29 MPFB 插件闭环落地（docs/mpfb-plugin.md）：
mpfb_face 独立/pipe 双式（preset/macro/108 face/expr/
eyes/brows/hair/diffuse 槽）、mpfb_catalog、mpfb_validate、
save_character/load_character、OBJ 导出示例、23 项测试。
残差：shipped CC0 子集只有 young race target，baby/child/
old 预设响亮失败（catalog 标 supported_presets 4/30）；
breast/height/proportions 家族缺 target 显式警告跳过；
teeth/rig/pose 仍缺（下表 P0 余项）。
2026-12-29 续：年龄 macro 包入库 30 预设全通；teeth/tongue/
cavity 装配、rig+weights 导出、pose 库落地；breast216/
height144/proportions108 macro 家族 + expression units
34x3 CC0 入库（units= 按人种权重混合）；jaw_open 下脸
皮肤绕耳轴转动、gaze_yaw/pitch 眼球+虹膜转动落地。

## 已有（不重复造）

| 面 | 现状 |
|---|---|
| 参数化人头 | mpfb_face：30 预设（年龄×种族×性别）、108 face 参数、macro（性别/年龄/体重/人种/表情预设）、morph C 核求值 |
| 约束验证 | validate_morph.py 逐项实测报警（眼眶/鼻/嘴/下巴颈融合）+ constraint_engine |
| CSG/隐式 | csg.ml/implicit.ml：union/difference/inter、smin/smax、球拟合 |
| 雕刻 | sculpt.ml SDF 笔刷 add/subtract/smooth/pinch + stroke + knife |
| 减面 | decimate.ml QEM 边折叠（特征保护权重待接，见 P1） |
| UV | unwrap.ml 切分打包、uv.ml 贴图采样（per-corner UV 随件走） |
| 骨骼/权重 | rig.ml：命名骨、热扩散权重、LBS 蒙皮、两骨 IK（reach） |
| 动画 | anim.ml：缓动、路径、现成 cycle、keys |
| 材质/渲染 | render.ml：Principled BSDF、SSS、程序纹理/bump、毛发 strand 生成 |
| 导出 | export.ml/fbx.ml：OBJ/PLY/STL/DAE/USDA/USDZ/3MF/glTF(+UV/材质扩展)/FBX |
| 高斯 | gaussian.ml 重建管线 |

## P0 真模型必需（缺）

1. **眼睛资产装配**（缺）：mpfb_face eyes=true 现响亮报错。需眼球
   （巩膜+虹膜+瞳孔+角膜凸球）按眼眶 landmark 定位、随 morph
   参数（眼距/眼宽）跟随、眼睑包裹验证。MPFB 对应 Apply assets >
   Eyes。AI：`mpfb_face(..., eyes="default", iris_color=(r,g,b), gaze=(yaw,pitch))`
2. **眉毛/睫毛资产**（缺）：brows=true 同上。眉形参数（粗细/弧度/
   长度）+ 睫毛线。AI：`brows="default", brow_thickness=0.5, brow_arc=0.5`
3. **牙齿/舌头/口腔**（缺）：张口/微笑表情露齿必需，防穿唇验证已有
   约束口径无资产。AI：`teeth=true, mouth_open=0.2`
4. **Diffuse 贴图槽 + UV 保真**（半）：uv.ml 有采样，但 mpfb 基础网格
   切头后 UV 未随 morph 导出、face() 无贴图参数。角色 diffuse 替换
   需：基础网格 UV 入数据、morph 后 UV 不变、皮肤材质槽。
   AI：`mpfb_face(..., diffuse="demos/head/skin.png", roughness=0.6)`
5. **材质槽（多材质件）**（半）：Mesh 无 material slot（uv.ml 注释
   明说），皮肤/眼睛/牙齿/头发分材质靠拆件。需 per-face 材质索引
   随 morph/导出（glTF 已支持多材质，缺网格侧）。
   AI：`material(mesh, slot="skin", diffuse=..., sss=0.3)`
6. **MPFB 权重/骨骼导入**（缺）：rig.ml 有热扩散自算权重，但 MPFB
   自带 rig+weights（CC0）未导入；标准骨架（Default/Rigify）+ 权重
   按原始顶点索引映射到切头网格。AI：`mpfb_rig(preset=..., rig="default")`
   → 可 pose 的 bind 件。
7. **Pose 库/姿势参数**（半）：anim 有 cycle，无命名 pose（站立/
   转头/微笑定格）与 pose JSON 存取（MPFB Load pose）。
   AI：`pose(rig, name="head_turn_left", amount=0.7)` / `pose_json=...`
8. **表情 units 全集**（已落地 2026-12-29）：34 units x 3 人种
   CC0 入库，`units="eye-left-closure=1"` 按人种权重混合；
   7 个命名预设保留。
9. **头发资产**（半）：render 有 strand 生成，无发型资产/贴合头皮
   接口（马尾等）。AI：`hair(style="ponytail", color=..., length=0.4)`
10. **Save/load 角色文件**（缺）：MPFB Manage save files 对应——
    参数集 JSON 存取+版本+校验（face-ai-api schema 已有，缺落盘
    格式与 load op）。AI：`save_character(path, params)` /
    `load_character(path)`

## P1 角色管线完整

11. **通用 shape key 系统**（半）：morph 引擎只服务 MPFB target；
    任意网格 shape key（建/删/权重/相对-绝对/镜像）未开放。
    AI：`shape_key(mesh, name, deltas=..., weight=0.5)`
12. **Corrective shape key**（缺）：关节弯曲/表情叠加修正（MPFB/
    Blender corrective smooth+shape）。AI：`corrective(mesh, bone, angle, key)`
13. **Drivers**（缺）：参数→参数驱动（骨旋转驱动表情、滑杆驱动
    多 morph）。AI：`driver(target="smile", source="jaw_open", curve=[...])`
14. **骨骼约束全集**（半）：只有两骨 IK；缺多骨 IK 链、Copy
    Rotation/Location、Limit、Damped Track、Stretch To、FK/IK 切换。
    AI：`bone_constraint(rig, bone, type="ik", target=..., chain=3)`
15. **权重绘制/编辑 API**（缺）：权重刷、归一化、镜像、权重转移
    （Transfer Weights）、顶点组增删。AI：
    `weight_paint(mesh, group="head", centre=..., radius=..., strength=...)`、
    `transfer_weights(src, dst)`
16. **顶点组/面集**（缺）：命名顶点组（资产贴合/权重/雕刻 mask
    共用底座）。AI：`vertex_group(mesh, name, select="...")`
17. **资产贴合（proxy/clothes）**（缺）：MPFB Create/Apply assets
    ——衣服/眼镜等 proxy 网格随 morph+权重跟随（shrinkwrap+权重
    转移）。AI：`apply_asset(character, asset="glasses")`
18. **重拓扑**（缺）：四边面 remesh（QuadriFlow 类）、shrinkwrap
    贴合、retopo 后 UV/权重转移。现有 decimate 是三角减面。
    AI：`remesh(mesh, mode="quad", target_faces=8000, preserve="eyes,mouth")`
19. **特征保护 QEM 接入**（半）：decimate 有 QEM，嘴/眼/颌保护
    权重未接 op。AI：`decimate(mesh, faces=6000, protect=["mouth","eyes","jaw"])`
20. **雕刻 mask/face sets/multires**（半）：SDF 笔刷有，无 mask、
    face set、multires 层级、dyntopo、pose/cloth 笔刷。
    AI：`sculpt(mesh, brush="clay", mask="face", ...)`
21. **烘焙**（缺）：normal/AO/diffuse/cavity bake（高模→低模）。
    AI：`bake(high, low, maps=["normal","ao"], size=2048)`
22. **纹理绘制/顶点色**（缺）：texture paint 笔刷、vertex color
    属性、color attribute 导出。AI：`paint(mesh, colour=..., centre=..., radius=...)`
23. **NLA/动作混合**（半）：anim cycle 有，无 action 片段、NLA
    轨道混合、动作库。AI：`action(rig, name="wave", blend=0.5, at=1.2)`
24. **Morph 跟随附件锚点**（缺）：landmark 锚点表（眼/耳/鼻尖）
    随参数输出，供眼镜/耳环/头发定位。AI：
    `landmarks(character) -> {eye_l: (x,y,z), ...}` JSON

## P2 通用建模底层

25. **Modifier 栈（非破坏）**（缺）：mirror/array/screw/solidify/
    bevel/subdivision(+crease)/weighted normal/lattice/curve deform
    作为可叠加可调参栈，现多为一次性 op 或无。
    AI：`modifier(mesh, type="mirror", axis="x")` 链式
26. **Geometry Nodes 等价**（缺）：程序化节点图（实例化/散布/
    属性场）。现有 constraint_engine 是验证图非生成图。
    AI：JSON 节点图 spec 输入
27. **精确布尔/倒角**（半）：CSG 有，exact boolean（共面/退化
    鲁棒）与 bevel 权重边待验。AI：`boolean(a,b,mode="exact")`
28. **曲线/曲面**（半）：loft/lathe/tube 有，NURBS 曲面、曲线
    bevel/taper、文字转网格待盘。AI：`curve(points, bevel=...)`
29. **物理**（缺）：cloth/hair sim、刚体、软体、碰撞。
    AI：`cloth(mesh, pin="waist", wind=...)`
30. **粒子/散布**（半）：毛发 strand 有，通用 particle/instance
    scatter 无。AI：`scatter(mesh, count=1000, seed=1)`
31. **UDIM/多贴图集**（缺）。AI：`diffuse="skin.<UDIM>.png"`
32. **导入面**（半）：OBJ/PLY 等读入有（read.ml），glTF/FBX 导入
    （带骨骼/动画/shape key）待盘——资产互通关键。
    AI：`load(path)` 统一入口返回件+骨骼+材质

## P3 远期

33. Compositor/后期节点、视频序列、Grease Pencil、体积渲染
    参数面、物理烘焙缓存、资产浏览器（MPFB System and resources
    对应：资产索引/缩略图/许可元数据——demos/assets 已有雏形，
    缺索引 op `assets(query="hair") -> JSON`）。

## 顺序建议

P0 内部：4+5（贴图/材质槽）→ 1+2+3（眼/眉/齿资产）→ 6+7
（rig/pose）→ 8+9+10。P1 先 16（顶点组底座）→ 11+15+17。
每项落地标准：pipe op 注册 + JSON schema + 红探针（非法参数
响亮报错）+ 真跑示例 + 约束验证不过不算完。
