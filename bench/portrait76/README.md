# MPFB 头颈校形

从本项目的 `demos/assets/mpfb` 读取头部底网，使用 `demos/head/measured-76.json` 中的比例和角度拟合头颈，生成可用 bob 再次调整的封闭雕刻底网。工具生成皮肤和耳朵。眼球、眉毛、发型、贴图、衣服和饰品由外部造型工程负责。

## 生成与验证

在仓库根目录使用已编译的 bob、Python 3、NumPy 和 SciPy。输出目录必须是新目录。可用 `--bob` 选择其他可执行文件，用 `--measurements` 选择相同结构和尺度的参数文件。

```sh
python3 bench/portrait76/build.py build-portrait
python3 bench/portrait76/test_fit.py
cd build-portrait
../bob eval --out adjusted.obj controls.pipe
```

- `Sculpt.obj` 有 4,567 顶点，4,542 个四边面及 46 个颈底三角面。顶点已按皮肤子集重排，单位为米，模型面向 −Y，Z 向上。
- `neutral.obj` 和 `portrait.pipe` 生成开口四边面头颈，适合继续编辑。使用 `closed.obj` 与 `sculpt_base.pipe` 再建封底版本。
- `controls.pipe` 默认维持 portrait=1。nose、bridge、ala、chin、jaw、corners、mouth_width、cheeks 各有 plus 和 minus 两个方向。每组调一个方向，建议值为 0 至 1。nose_plus=0.5 对应鼻尖前移 1.5 mm。
- `landmark_check.json` 输出可在底网上直接测得的 18 项标志点距离和角度，提供初始值、拟合值与目标。其他项目包括用于拟合的比例、半宽容差、派生量和本工具未生成的眼表、眉发等部件。参考尺寸基于假定的 62 mm 瞳距。

## 适用范围

初始形态由项目正面及侧面参考图手工选点。头部与眼部索引针对当前 MPFB 皮肤拓扑，固定了本组参考的坐标系和量级。面部正中线使用稳健最小二乘，左右半宽只采用部分差异以减轻偏航影响。使用薄板样条平滑传播位移，按两次 Catmull–Clark 细分后的坐标再次校正残差。最后由 bob 回放形变并逐顶点验证。输出指标用于检查校形目标，不能作为独立验证视角的相似度。

与仓库 `bench/head2/validate_morph.py` 的前表面分格取样口径不同。鼻尖角采用 131、297、343 号皮肤顶点在细分后的矢状面投影。归档版本在同一参考上的鼻尖角为 101.56°，目标为 105.71°。保留原有检查器和验收条件。
