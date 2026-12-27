"""High-quality coloured floorplan (彩平图) 160 m2, reference-grade.

Layout 14400x10600 + south balcony 4600x1600, 4 bed / 2 living / 2 bath.
Renders identical geometry to SVG (vector) and PNG (PIL proof) via
furniture_assets dual canvas.  All walls have thickness; dimensions are
true millimetres of the drawn geometry.
"""
import math
import os

from furniture_assets import (INK, WALL, LINE, GREY, WHITE, GREEN_D, SvgCanvas,
                              PilCanvas, wood_floor, tile_floor, wet_floor,
                              bed, nightstand, wardrobe, desk, plant, sofa,
                              dining, tv_console, toilet, basin, shower,
                              kitchen_counter, stove, sink, balcony_set,
                              label_card)

OX, OY = 1500, 2550
W, H = 17000, 16800


class Off:
    """Offset proxy: plan mm -> canvas mm."""
    def __init__(self, D):
        self.D = D

    def rect(self, x, y, w, h, **kw):
        self.D.rect(x + OX, y + OY, w, h, **kw)

    def ellipse(self, x, y, w, h, **kw):
        self.D.ellipse(x + OX, y + OY, w, h, **kw)

    def line(self, x1, y1, x2, y2, **kw):
        self.D.line(x1 + OX, y1 + OY, x2 + OX, y2 + OY, **kw)

    def poly(self, pts, **kw):
        self.D.poly([(x + OX, y + OY) for x, y in pts], **kw)

    def arc(self, cx, cy, r, a0, a1, **kw):
        self.D.arc(cx + OX, cy + OY, r, a0, a1, **kw)

    def text(self, x, y, s, **kw):
        self.D.text(x + OX, y + OY, s, **kw)

    def text_rot(self, x, y, s, **kw):
        self.D.text_rot(x + OX, y + OY, s, **kw)


# Wall types (plan/3D sync with gen_2d_to_3d WALL_TYPES):
# exterior/load-bearing thick solid black, interior partition
# thin grey, non-load removable hatched warm (only removable may
# be demolished; load-bearing cannot be removed).
WALL_FILL = {"exterior": "#14181c", "load": "#14181c",
             "partition": "#9a9a94", "removable": "#e3c493"}
def wall(D, x1, y1, x2, y2, t=200, wtype="partition"):
    fill = WALL_FILL[wtype]
    if x1 == x2:
        D.rect(x1 - t / 2, min(y1, y2) - t / 2, t, abs(y2 - y1) + t, fill=fill)
        if wtype == "partition":  # white centreline reads thin
            D.line(x1, min(y1, y2), x1, max(y1, y2), stroke="#f4f2ec", sw=42)
        if wtype == "removable":  # diagonal hatch = removable
            yy = min(y1, y2) + 160
            while yy < max(y1, y2) - 60:
                D.line(x1 - t / 2, yy, x1 + t / 2, yy + 150,
                       stroke="#b3542e", sw=30)
                yy += 320
    else:
        D.rect(min(x1, x2) - t / 2, y1 - t / 2, abs(x2 - x1) + t, t, fill=fill)
        if wtype == "partition":
            D.line(min(x1, x2), y1, max(x1, x2), y1, stroke="#f4f2ec", sw=42)
        if wtype == "removable":
            xx = min(x1, x2) + 160
            while xx < max(x1, x2) - 60:
                D.line(xx, y1 + t / 2, xx + 150, y1 - t / 2,
                       stroke="#b3542e", sw=30)
                xx += 320


def window_h(D, cx, y, w):
    D.rect(cx - w / 2, y - 150, w, 300, fill=WHITE)
    for dy in (-95, 0, 95):
        D.line(cx - w / 2, y + dy, cx + w / 2, y + dy, stroke=INK, sw=26)
    for fx in (-0.5, -0.17, 0.17, 0.5):
        D.line(cx + fx * w, y - 150, cx + fx * w, y + 150, stroke=INK, sw=26)


def window_v(D, x, cy, h):
    D.rect(x - 150, cy - h / 2, 300, h, fill=WHITE)
    for dx in (-95, 0, 95):
        D.line(x + dx, cy - h / 2, x + dx, cy + h / 2, stroke=INK, sw=26)
    for fy in (-0.5, 0, 0.5):
        D.line(x - 150, cy + fy * h, x + 150, cy + fy * h, stroke=INK, sw=26)


def door(D, hx, hy, r, leaf_deg, arc_from, arc_to, gap=None):
    if gap:  # (x, y, w, h) white opening cut through wall
        D.rect(*gap, fill=WHITE)
    rad = math.radians(leaf_deg)
    D.line(hx, hy, hx + r * math.cos(rad), hy + r * math.sin(rad), stroke=INK, sw=34)
    D.arc(hx, hy, r, arc_from, arc_to, stroke="#7a6a58", sw=16)


def hdim(D, x1, x2, y, label):
    D.line(x1, y, x2, y, stroke="#6b7a76", sw=16)
    for x in (x1, x2):
        D.line(x - 90, y + 90, x + 90, y - 90, stroke="#6b7a76", sw=20)
    D.text((x1 + x2) / 2, y - 110, str(label), size=250, fill="#43524e")


def vdim(D, x, y1, y2, label, side=-1):
    D.line(x, y1, x, y2, stroke="#6b7a76", sw=16)
    for y in (y1, y2):
        D.line(x - 90, y + 90, x + 90, y - 90, stroke="#6b7a76", sw=20)
    D.text_rot(x + side * 210, (y1 + y2) / 2, str(label), size=250, fill="#43524e")


SCALE_RATIO = int(os.environ.get("PLAN_SCALE_RATIO", "50"))

def scene(raw, mark=None, scale_ratio=None):
    scale_ratio = scale_ratio or SCALE_RATIO
    mark = mark or (lambda name: None)
    D = Off(raw)
    mark("title")
    # ---- title block (absolute canvas coords) ----
    raw.text(500, 620, "南向四居 / 160 m²", size=640, bold=True, anchor="left")
    raw.text(500, 1080, "四房两厅两卫 · 独立厨房 · 景观阳台", size=310,
             fill=GREEN_D, anchor="left")
    raw.text(15400, 560, "住宅平面布置图", size=360, bold=True, anchor="right")
    raw.text(15400, 980, "尺寸单位 mm / 北向朝上", size=270, fill=GREY, anchor="right")
    raw.text(15400, 1260, f"比例 1:{scale_ratio}", size=300, bold=True,
             anchor="right")
    raw.line(500, 1350, 16500, 1350, stroke=GREEN_D, sw=22)
    # north arrow
    raw.poly([(16150, 300), (15980, 1150), (16150, 900), (16320, 1150)],
             fill=GREEN_D, stroke=GREEN_D, sw=10)
    raw.text(16150, 240, "N", size=300, bold=True)

    mark("floors")
    # ---- floors ----
    tile_floor(D, 0, 0, 14400, 10600)                       # living/entry base
    wood_floor(D, 0, 0, 3650, 4150)                         # 卧室02
    tile_floor(D, 3650, 0, 3150, 3550, fill="#d7e4e6", line="#b9cfd3", step=600)
    wet_floor(D, 8650, 0, 2100, 3900)                       # 公卫
    wood_floor(D, 10750, 0, 3650, 4650)                     # 卧室03
    wood_floor(D, 10750, 4650, 3650, 5950)                  # 卧室04
    wet_floor(D, 0, 4150, 2100, 2600)                       # 主卫
    wood_floor(D, 2100, 4150, 2900, 2600)                   # dressing
    wood_floor(D, 0, 6750, 5000, 3850)                      # 主卧
    wood_floor(D, 5750, 10600, 4600, 1600)                  # balcony

    mark("furniture")
    # ---- furniture ----
    # 卧室02
    desk(D, 1750, 130, 1400, 600)
    plant(D, 3380, 430, 240)
    bed(D, 170, 1180, 2100, 1600, head="left", blanket="#b7cdc0")
    nightstand(D, 170, 620)
    nightstand(D, 170, 2880)
    wardrobe(D, 170, 3650, 2300, 500)
    # 厨房
    kitchen_counter(D, 3820, 130, 2800, 640)
    sink(D, 4520, 190, 1150, 520)
    D.rect(5980, 130, 640, 900, fill="#c9d2d0", stroke=LINE, sw=18)   # fridge
    kitchen_counter(D, 3820, 770, 700, 2400)
    stove(D, 3860, 1050, 620, 1080)
    # 公卫
    shower(D, 9450, 130, 1180, 1450)
    basin(D, 8820, 1080, 760, 540)
    toilet(D, 9480, 1980, rot=90)
    # 卧室03
    desk(D, 11020, 130, 1400, 600)
    bed(D, 11880, 1280, 2150, 1600, head="right", blanket="#dcb894")
    nightstand(D, 13860, 700)
    nightstand(D, 13860, 2980)
    wardrobe(D, 12100, 4050, 2100, 600)
    # 卧室04
    wardrobe(D, 12100, 4650, 2100, 600)
    desk(D, 12580, 5680, 1500, 600)
    bed(D, 11880, 7920, 2150, 1600, head="right", blanket="#b9c9d6")
    nightstand(D, 13860, 7340)
    nightstand(D, 13860, 9620)
    plant(D, 11280, 10180, 260)
    # 主卫
    shower(D, 130, 4280, 1020, 1250)
    basin(D, 1240, 4420, 740, 520)
    toilet(D, 280, 5620, rot=0)
    # dressing wardrobes
    wardrobe(D, 2100, 4150, 600, 580)
    wardrobe(D, 2100, 4750, 600, 550)
    wardrobe(D, 4400, 4150, 600, 1200)
    # 主卧
    bed(D, 170, 7920, 2200, 1700, head="left", blanket="#aec6c9")
    nightstand(D, 170, 7340)
    nightstand(D, 170, 9720)
    plant(D, 4580, 10180, 280)
    # 玄关 shoe cabinet
    wardrobe(D, 8250, 2050, 400, 1650, doors=2)
    # 餐厅
    dining(D, 5900, 5050)
    # 客厅 rug + sofa + coffee table + TV
    D.rect(5520, 7320, 4350, 3150, fill="#e4e7da", stroke="#cfd4c2", sw=16, r=140)
    sofa(D, 5620, 7480, 1780, 2820)
    D.rect(7720, 7980, 820, 1820, fill="#c49a6c", stroke=LINE, sw=20, r=400)
    D.ellipse(7880, 8220, 500, 500, fill=WHITE, stroke=LINE, sw=12)
    D.rect(7930, 9200, 400, 400, fill=WHITE, stroke=LINE, sw=12, r=40)
    tv_console(D, 10180, 7620, 450, 3200)
    plant(D, 10320, 10180, 280)
    # 阳台
    balcony_set(D, 8650, 11400)
    plant(D, 6180, 11400, 300)
    plant(D, 10050, 11400, 230)

    mark("walls")
    # ---- walls (all thick) ----
    t_out, t_in = 260, 180
    wall(D, 0, 0, 14400, 0, t_out, "exterior")
    wall(D, 0, 10600, 14400, 10600, t_out, "exterior")
    wall(D, 0, 0, 0, 10600, t_out, "exterior")
    wall(D, 14400, 0, 14400, 10600, t_out, "exterior")
    wall(D, 3650, 0, 3650, 4150, t_in, "load")
    wall(D, 0, 4150, 5000, 4150, t_in, "load")
    wall(D, 3650, 3550, 6800, 3550, t_in, "removable")  # 厨房 south, 可拆
    wall(D, 6800, 0, 6800, 3550, t_in, "load")
    wall(D, 8650, 0, 8650, 3900, t_in, "partition")
    wall(D, 8650, 3900, 10750, 3900, t_in, "load")
    wall(D, 10750, 0, 10750, 10600, t_in, "load")
    wall(D, 10750, 4650, 14400, 4650, t_in, "load")
    wall(D, 2100, 4150, 2100, 6750, t_in, "load")
    wall(D, 0, 6750, 2100, 6750, t_in, "partition")
    wall(D, 5000, 5600, 5000, 10600, t_in, "load")
    # balcony railing walls
    wall(D, 5750, 10600, 5750, 12200, 160)
    wall(D, 10350, 10600, 10350, 12200, 160)
    wall(D, 5750, 12200, 10350, 12200, 160)

    mark("windows")
    # ---- windows (double-line symbols over wall) ----
    window_h(D, 1800, 0, 2400)
    window_h(D, 5100, 0, 1900)
    window_h(D, 9700, 0, 1400)
    window_h(D, 12600, 0, 2400)
    window_h(D, 1800, 10600, 2400)
    window_h(D, 12600, 10600, 2400)
    window_v(D, 0, 5450, 1200)
        # living -> balcony sliding door (wide)
    window_h(D, 8000, 10600, 3700)

    mark("doors")
    # ---- doors (gap + leaf + swing arc) ----
    door(D, 7450, 0, 950, 90, 0, 90, gap=(7450, -150, 950, 300))          # 入户
    D.text(7925, -300, "入户", size=300, bold=True)
    D.poly([(7825, -330), (8025, -330), (7925, -170)], fill=GREEN_D)
    door(D, 2750, 4150, 900, -90, -180, -90, gap=(2750, 4040, 900, 220))   # 卧02
    door(D, 9050, 3900, 850, -90, -180, -90, gap=(9050, 3790, 850, 220))   # 公卫
    door(D, 10750, 3750, 900, 180, 90, 180, gap=(10640, 3750, 220, 900))   # 卧03
    door(D, 10750, 5550, 900, 0, 0, 90, gap=(10640, 4650, 220, 900))       # 卧04
    door(D, 2100, 5850, 800, 90, 0, 90, gap=(1990, 5850, 220, 800))        # 主卫
    door(D, 5000, 6500, 950, 180, 90, 180, gap=(4890, 5600, 220, 950))     # 主卧
    door(D, 6800, 2700, 850, 0, -90, 0, gap=(6690, 2700, 220, 850))        # 厨房

    mark("labels")
    # ---- labels ----
    label_card(D, 2750, 2080, "卧室 02", "13.2 m²")
    label_card(D, 5225, 2280, "厨房", "8.3 m²")
    label_card(D, 9500, 3120, "公卫", "5.9 m²")
    label_card(D, 11620, 3300, "卧室 03", "14.9 m²")
    label_card(D, 11480, 8800, "卧室 04", "19.3 m²")
    label_card(D, 1350, 5550, "主卫", "4.8 m²")
    label_card(D, 3880, 8920, "主卧", "21.6 m²")
    label_card(D, 9020, 9000, "客餐厅", "49.6 m²", sub="含玄关及走道")
    label_card(D, 7120, 11400, "南阳台", "7.4 m²")
    D.text(7725, 3380, "玄关", size=320, bold=True)
    D.text(5900, 6280, "餐厅", size=320, bold=True)

    mark("dims")
    # ---- dimensions (true mm) ----
    hdim(D, 0, 14400, -880, 14400)
    x = 0
    for seg in (3650, 3150, 1850, 2100, 3650):
        hdim(D, x, x + seg, -620, seg)
        x += seg
    vdim(D, -780, 0, 10600, 10600)
    y = 0
    for seg in (4150, 2600, 3850):
        vdim(D, -430, y, y + seg, seg)
        y += seg
    vdim(D, 14980, 0, 4650, 4650, side=1)
    vdim(D, 14980, 4650, 10600, 5950, side=1)
    hdim(D, 5750, 10350, 12680, 4600)
    hdim(D, 0, 5000, 13060, 5000)
    hdim(D, 5000, 10750, 13060, 5750)
    hdim(D, 10750, 14400, 13060, 3650)
    vdim(D, 10850, 10600, 12200, 1600, side=1)

    mark("footer")
    # ---- footer (absolute) ----
    raw.line(500, 16050, 16500, 16050, stroke=GREEN_D, sw=22)
    raw.text(500, 16390, "设计面积 160.00 m² = 主体外轮廓 152.64 m² + 阳台投影 7.36 m²",
             size=300, anchor="left")
    raw.text(500, 16680, "室内净面积约 137.5 m² · 原创概念方案 · 房间标注为墙内净面积估算，"
             "阳台按投影面积标示 · 不作为产权测绘或施工依据",
             size=230, fill=GREY, anchor="left")
    # wall-type legend
    lx = 500
    for fill, label in (("#14181c", "外墙/承重墙"), ("#9a9a94", "隔墙"),
                        ("#e3c493", "非承重可拆")):
        raw.rect(lx, 15820, 700, 150, fill=fill, stroke=INK, sw=12)
        raw.text(lx + 780, 15955, label, size=250, anchor="left")
        lx += 2700
    # scale bar 0-3 m, each segment 1000mm true; ratio selectable
    raw.text(12800, 16180, f"比例尺 1:{scale_ratio} · 每格 1m",
             size=250, anchor="left")
    sx, sy = 12800, 16460
    for i in range(3):
        raw.rect(sx + i * 1000, sy, 1000, 90, fill=INK if i % 2 == 0 else WHITE,
                 stroke=INK, sw=12)
        raw.text(sx + i * 1000, sy - 90, str(i), size=230)
    raw.text(sx + 3000, sy - 90, "3 m", size=230)


def main():
    import sys
    ratio = SCALE_RATIO
    if "--scale" in sys.argv:
        ratio = int(sys.argv[sys.argv.index("--scale") + 1])
    here = os.path.dirname(os.path.abspath(__file__))
    svg = SvgCanvas(W, H)
    scene(svg, scale_ratio=ratio)
    svg.save(os.path.join(here, "floorplan_hq160.svg"))
    pil = PilCanvas(W, H, scale=0.14)
    scene(pil, scale_ratio=ratio)
    pil.save(os.path.join(here, "floorplan_hq160.png"))
    print("wrote floorplan_hq160.svg/.png")


if __name__ == "__main__":
    main()
