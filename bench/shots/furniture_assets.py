"""Parametric plan-view furniture vector assets + dual SVG/PIL canvas.

Units are millimetres in plan coordinates.  The same scene function renders
to SVG (vector deliverable) and to a PIL raster (PNG proof) so both outputs
show identical geometry.  Soft residential palette matching a coloured
sales-plan (彩平图) style.
"""
import math

INK = "#22303a"        # wall / outline dark slate
WALL = "#1f2a33"
LINE = "#8a7a68"       # furniture outline warm grey-brown
WOOD = "#e9d9c4"       # bedroom floor
WOOD_LINE = "#dcc7ab"
WARDROBE = "#cdb090"
WARDROBE_LINE = "#b08d63"
TILE = "#eef0ea"       # living tile
TILE_LINE = "#ddd8cc"
WET = "#cfe0e2"        # bathroom tile
WET_LINE = "#aec8cc"
KITCHEN_TILE = "#d7e4e6"
GREEN = "#7d9b8a"
GREEN_D = "#5d7f6e"
CREAM = "#f7f3ea"
WHITE = "#ffffff"
GREY = "#9aa5a3"


def _hex(c):
    c = c.lstrip("#")
    return tuple(int(c[i:i + 2], 16) for i in (0, 2, 4))


class SvgCanvas:
    def __init__(self, w, h, bg="#faf7f0"):
        self.w, self.h = w, h
        self.parts = [f'<rect x="0" y="0" width="{w}" height="{h}" fill="{bg}"/>']

    def rect(self, x, y, w, h, fill=None, stroke=None, sw=18, r=0):
        s = f'<rect x="{x:.0f}" y="{y:.0f}" width="{w:.0f}" height="{h:.0f}" rx="{r:.0f}"'
        s += f' fill="{fill}"' if fill else ' fill="none"'
        if stroke:
            s += f' stroke="{stroke}" stroke-width="{sw}"'
        self.parts.append(s + "/>")

    def ellipse(self, x, y, w, h, fill=None, stroke=None, sw=18):
        s = (f'<ellipse cx="{x + w / 2:.0f}" cy="{y + h / 2:.0f}" rx="{w / 2:.0f}" '
             f'ry="{h / 2:.0f}" fill="{fill or "none"}"')
        if stroke:
            s += f' stroke="{stroke}" stroke-width="{sw}"'
        self.parts.append(s + "/>")

    def line(self, x1, y1, x2, y2, stroke=INK, sw=20):
        self.parts.append(f'<line x1="{x1:.0f}" y1="{y1:.0f}" x2="{x2:.0f}" '
                          f'y2="{y2:.0f}" stroke="{stroke}" stroke-width="{sw}"/>')

    def poly(self, pts, fill=None, stroke=None, sw=18):
        p = " ".join(f"{x:.0f},{y:.0f}" for x, y in pts)
        s = f'<polygon points="{p}" fill="{fill or "none"}"'
        if stroke:
            s += f' stroke="{stroke}" stroke-width="{sw}" stroke-linejoin="round"'
        self.parts.append(s + "/>")

    def arc(self, cx, cy, r, a0, a1, stroke=INK, sw=16):
        # angles in degrees, 0=east, positive clockwise (screen coords)
        x0, y0 = cx + r * math.cos(math.radians(a0)), cy + r * math.sin(math.radians(a0))
        x1, y1 = cx + r * math.cos(math.radians(a1)), cy + r * math.sin(math.radians(a1))
        large = 1 if abs(a1 - a0) > 180 else 0
        sweep = 1 if a1 > a0 else 0
        self.parts.append(f'<path d="M{x0:.0f},{y0:.0f} A{r:.0f},{r:.0f} 0 {large} {sweep} '
                          f'{x1:.0f},{y1:.0f}" fill="none" stroke="{stroke}" stroke-width="{sw}"/>')

    def text(self, x, y, s, size=300, fill=INK, anchor="middle", bold=False):
        a = {"middle": "middle", "left": "start", "right": "end"}[anchor]
        w = ' font-weight="bold"' if bold else ""
        self.parts.append(f'<text x="{x:.0f}" y="{y:.0f}" font-size="{size}" fill="{fill}" '
                          f'text-anchor="{a}"{w} '
                          f'font-family="Noto Sans CJK SC, sans-serif">{s}</text>')

    def text_rot(self, x, y, s, size=250, fill=INK):
        self.parts.append(f'<text x="{x:.0f}" y="{y:.0f}" font-size="{size}" fill="{fill}" '
                          f'text-anchor="middle" transform="rotate(-90 {x:.0f} {y:.0f})" '
                          f'font-family="Noto Sans CJK SC, sans-serif">{s}</text>')

    def save(self, path):
        body = "\n".join(self.parts)
        svg = (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {self.w} {self.h}" '
               f'width="{self.w // 8}" height="{self.h // 8}">\n{body}\n</svg>\n')
        with open(path, "w", encoding="utf-8") as f:
            f.write(svg)


class PilCanvas:
    def __init__(self, w, h, scale=0.14, bg="#faf7f0"):
        from PIL import Image, ImageDraw, ImageFont
        self.scale = scale
        self.img = Image.new("RGB", (int(w * scale), int(h * scale)), _hex(bg))
        self.d = ImageDraw.Draw(self.img)
        self._font_cache = {}
        self._ImageFont = ImageFont

    def _p(self, x, y):
        return (x * self.scale, y * self.scale)

    def _font(self, size, bold):
        key = (int(size * self.scale), bold)
        if key not in self._font_cache:
            path = ("/usr/share/fonts/opentype/noto/NotoSansCJK-Bold.ttc" if bold
                    else "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc")
            try:
                self._font_cache[key] = self._ImageFont.truetype(path, max(8, key[0]))
            except Exception:
                self._font_cache[key] = self._ImageFont.truetype(
                    "/usr/share/fonts/opentype/noto/NotoSansCJK-Bold.ttc", max(8, key[0]))
        return self._font_cache[key]

    def rect(self, x, y, w, h, fill=None, stroke=None, sw=18, r=0):
        box = [self._p(x, y), self._p(x + w, y + h)]
        kw = {}
        if fill:
            kw["fill"] = _hex(fill)
        if stroke:
            kw["outline"] = _hex(stroke)
            kw["width"] = max(1, int(sw * self.scale))
        if r:
            self.d.rounded_rectangle(box, radius=r * self.scale, **kw)
        else:
            self.d.rectangle(box, **kw)

    def ellipse(self, x, y, w, h, fill=None, stroke=None, sw=18):
        kw = {}
        if fill:
            kw["fill"] = _hex(fill)
        if stroke:
            kw["outline"] = _hex(stroke)
            kw["width"] = max(1, int(sw * self.scale))
        self.d.ellipse([self._p(x, y), self._p(x + w, y + h)], **kw)

    def line(self, x1, y1, x2, y2, stroke=INK, sw=20):
        self.d.line([self._p(x1, y1), self._p(x2, y2)], fill=_hex(stroke),
                    width=max(1, int(sw * self.scale)))

    def poly(self, pts, fill=None, stroke=None, sw=18):
        pp = [self._p(x, y) for x, y in pts]
        if fill:
            self.d.polygon(pp, fill=_hex(fill))
        if stroke:
            self.d.line(pp + [pp[0]], fill=_hex(stroke),
                        width=max(1, int(sw * self.scale)), joint="curve")

    def arc(self, cx, cy, r, a0, a1, stroke=INK, sw=16):
        box = [self._p(cx - r, cy - r), self._p(cx + r, cy + r)]
        self.d.arc(box, start=a0, end=a1, fill=_hex(stroke),
                   width=max(1, int(sw * self.scale)))

    def text(self, x, y, s, size=300, fill=INK, anchor="middle", bold=False):
        f = self._font(size, bold)
        px, py = self._p(x, y)
        a = {"middle": "ms", "left": "ls", "right": "rs"}[anchor]
        self.d.text((px, py), s, font=f, fill=_hex(fill), anchor=a)

    def text_rot(self, x, y, s, size=250, fill=INK):
        from PIL import Image, ImageDraw
        f = self._font(size, False)
        tmp = Image.new("RGBA", (int(len(s) * size * self.scale * 0.8) + 20,
                                 int(size * self.scale * 1.6) + 10), (0, 0, 0, 0))
        ImageDraw.Draw(tmp).text((tmp.width / 2, tmp.height / 2), s, font=f,
                                 fill=_hex(fill), anchor="mm")
        rot = tmp.rotate(90, expand=True)
        px, py = self._p(x, y)
        self.img.paste(rot, (int(px - rot.width / 2), int(py - rot.height / 2)), rot)

    def save(self, path):
        self.img.save(path)


# ---------------------------------------------------------------- floors
def wood_floor(D, x, y, w, h):
    D.rect(x, y, w, h, fill=WOOD)
    step = 300
    yy = y + step
    while yy < y + h:
        D.line(x, yy, x + w, yy, stroke=WOOD_LINE, sw=10)
        # staggered plank joints
        off = 900 if int((yy - y) / step) % 2 else 0
        xx = x + off + 1200
        while xx < x + w:
            D.line(xx, yy - step, xx, yy, stroke=WOOD_LINE, sw=10)
            xx += 2400
        yy += step


def tile_floor(D, x, y, w, h, fill=TILE, line=TILE_LINE, step=900):
    D.rect(x, y, w, h, fill=fill)
    xx = x + step
    while xx < x + w:
        D.line(xx, y, xx, y + h, stroke=line, sw=10)
        xx += step
    yy = y + step
    while yy < y + h:
        D.line(x, yy, x + w, yy, stroke=line, sw=10)
        yy += step


def wet_floor(D, x, y, w, h):
    tile_floor(D, x, y, w, h, fill=WET, line=WET_LINE, step=600)


# ---------------------------------------------------------------- assets
def bed(D, x, y, w, h, head="left", blanket="#b7cdc0"):
    """Double bed; head side carries two pillows. w=length, h=width."""
    D.rect(x, y, w, h, fill=WHITE, stroke=LINE, sw=22, r=60)
    pw = 520  # pillow zone depth
    if head == "left":
        D.rect(x + w * 0.38, y + 30, w * 0.60, h - 60, fill=blanket, r=40)
        for i in range(2):
            py = y + 90 + i * (h / 2)
            D.rect(x + 90, py, pw - 140, h / 2 - 180, fill=WHITE, stroke=LINE, sw=16, r=70)
        D.line(x + w * 0.38, y + 30, x + w * 0.38, y + h - 30, stroke=LINE, sw=14)
    else:  # head right
        D.rect(x + 30, y + 30, w * 0.60, h - 60, fill=blanket, r=40)
        for i in range(2):
            py = y + 90 + i * (h / 2)
            D.rect(x + w - pw + 50, py, pw - 140, h / 2 - 180, fill=WHITE,
                   stroke=LINE, sw=16, r=70)
        D.line(x + w * 0.62, y + 30, x + w * 0.62, y + h - 30, stroke=LINE, sw=14)


def nightstand(D, x, y, s=450):
    D.rect(x, y, s, s, fill="#c8a87e", stroke=LINE, sw=16, r=30)
    D.ellipse(x + s / 2 - 110, y + s / 2 - 110, 220, 220, fill=WHITE, stroke=LINE, sw=12)


def wardrobe(D, x, y, w, h, doors=None):
    D.rect(x, y, w, h, fill=WARDROBE, stroke=WARDROBE_LINE, sw=20)
    if doors is None:
        doors = max(2, round(max(w, h) / 800))
    if w >= h:
        for i in range(1, doors):
            xx = x + w * i / doors
            D.line(xx, y, xx, y + h, stroke=WARDROBE_LINE, sw=14)
            D.line(xx - w / doors, y + h, xx, y, stroke=WARDROBE_LINE, sw=10)
    else:
        for i in range(1, doors):
            yy = y + h * i / doors
            D.line(x, yy, x + w, yy, stroke=WARDROBE_LINE, sw=14)
            D.line(x, yy - h / doors, x + w, yy, stroke=WARDROBE_LINE, sw=10)


def desk(D, x, y, w=1400, h=600, chair_side="south"):
    D.rect(x, y, w, h, fill="#d9bd97", stroke=LINE, sw=18)
    D.rect(x + w * 0.55, y + 70, w * 0.34, h - 160, fill="#5d6a66", r=30)  # monitor/laptop
    D.rect(x + 70, y + 90, 300, h - 180, fill=WHITE, stroke=LINE, sw=12)
    cx = x + w * 0.62
    if chair_side == "south":
        D.rect(cx - 260, y + h + 90, 520, 480, fill="#e6e1d4", stroke=LINE, sw=16, r=110)
    else:
        D.rect(cx - 260, y - 570, 520, 480, fill="#e6e1d4", stroke=LINE, sw=16, r=110)


def plant(D, cx, cy, r=300):
    for a in range(0, 360, 45):
        rad = math.radians(a)
        ex, ey = cx + r * 0.85 * math.cos(rad), cy + r * 0.85 * math.sin(rad)
        D.ellipse(ex - r * 0.34, ey - r * 0.34, r * 0.68, r * 0.68, fill=GREEN)
    D.ellipse(cx - r * 0.4, cy - r * 0.4, r * 0.8, r * 0.8, fill=GREEN_D)


def sofa(D, x, y, w, h):
    """L sofa facing east (+x): back on west, chaise to south."""
    D.rect(x, y, w, h, fill="#e8e2d2", stroke=LINE, sw=22, r=120)
    D.rect(x, y, 380, h, fill="#ded3bc", r=120)          # back
    seat_h = (h - 1100) / 3
    for i in range(3):
        sy = y + 60 + i * seat_h
        D.rect(x + 420, sy, w - 1020, seat_h - 60, fill="#f0ead9", stroke=LINE, sw=12, r=60)
    D.rect(x + 420, y + h - 1040, w - 480, 980, fill="#f0ead9", stroke=LINE, sw=12, r=60)  # chaise
    D.poly([(x + 520, y + 320), (x + 920, y + 200), (x + 1040, y + 600),
            (x + 640, y + 720)], fill="#8fae9f")          # cushion
    D.poly([(x + 520, y + h - 760), (x + 920, y + h - 880), (x + 1040, y + h - 480),
            (x + 640, y + h - 360)], fill="#8fae9f")


def dining(D, cx, cy):
    tw, th = 1900, 1050
    for i in range(3):
        for sgn in (-1, 1):
            chx = cx - tw / 2 + 180 + i * 620
            chy = cy + sgn * (th / 2 + 300) - 240
            D.rect(chx, chy, 480, 480, fill="#d9bd97", stroke=LINE, sw=16, r=50)
    D.rect(cx - tw / 2, cy - th / 2, tw, th, fill="#c49a6c", stroke=LINE, sw=22, r=140)
    for dx, dy in ((-600, -260), (600, -260), (-600, 260), (600, 260)):
        D.ellipse(cx + dx - 150, cy + dy - 150, 300, 300, fill=WHITE, stroke=LINE, sw=12)
    plant(D, cx, cy, 190)


def tv_console(D, x, y, w=450, h=3200):
    D.rect(x, y, w, h, fill="#c8a87e", stroke=LINE, sw=18, r=40)
    D.rect(x + w / 2 - 55, y + h * 0.22, 110, h * 0.56, fill=INK, r=40)


def toilet(D, x, y, rot=0):
    """rot 0: tank north, bowl south. rot 90: tank east."""
    if rot == 0:
        D.rect(x, y, 700, 260, fill=WHITE, stroke=GREY, sw=16, r=60)
        D.ellipse(x + 60, y + 240, 580, 720, fill=WHITE, stroke=GREY, sw=16)
        D.ellipse(x + 170, y + 380, 360, 440, fill="#eef3f3", stroke=GREY, sw=12)
    else:
        D.rect(x + 700, y, 260, 700, fill=WHITE, stroke=GREY, sw=16, r=60)
        D.ellipse(x, y + 60, 720, 580, fill=WHITE, stroke=GREY, sw=16)
        D.ellipse(x + 140, y + 170, 440, 360, fill="#eef3f3", stroke=GREY, sw=12)


def basin(D, x, y, w=900, h=560):
    D.rect(x, y, w, h, fill="#e8e2d2", stroke=LINE, sw=16)
    D.rect(x + w * 0.22, y + h * 0.18, w * 0.56, h * 0.64, fill=WHITE,
           stroke=GREY, sw=14, r=90)
    D.ellipse(x + w / 2 - 60, y + h / 2 - 60, 120, 120, fill=GREY)


def shower(D, x, y, w, h):
    D.rect(x, y, w, h, fill="#bcd4d8", stroke=GREY, sw=18)
    D.line(x, y, x + w, y + h, stroke=GREY, sw=10)
    D.line(x + w, y, x, y + h, stroke=GREY, sw=10)
    D.ellipse(x + w / 2 - 90, y + h / 2 - 90, 180, 180, fill=WHITE, stroke=GREY, sw=12)
    # shower head on north wall
    D.line(x + 220, y, x + 220, y + 260, stroke=GREY, sw=22)
    D.ellipse(x + 110, y + 240, 220, 110, fill=WHITE, stroke=GREY, sw=14)


def kitchen_counter(D, x, y, w, h):
    D.rect(x, y, w, h, fill="#e3ddd0", stroke=LINE, sw=18)


def stove(D, x, y, w=620, h=1050):
    D.rect(x, y, w, h, fill="#4c565c", stroke=INK, sw=16, r=50)
    D.ellipse(x + w / 2 - 190, y + 90, 380, 380, fill="#394147", stroke=GREY, sw=14)
    D.ellipse(x + w / 2 - 150, y + h - 470, 300, 300, fill="#394147", stroke=GREY, sw=14)


def sink(D, x, y, w=1100, h=520):
    D.rect(x, y, w, h, fill="#b9c8ca", stroke=GREY, sw=16, r=40)
    D.rect(x + 70, y + 60, w / 2 - 110, h - 120, fill="#d5e2e4", stroke=GREY, sw=12, r=40)
    D.rect(x + w / 2 + 40, y + 60, w / 2 - 110, h - 120, fill="#d5e2e4", stroke=GREY, sw=12, r=40)


def balcony_set(D, cx, cy):
    D.rect(cx - 1150, cy - 300, 520, 600, fill="#d9bd97", stroke=LINE, sw=16, r=60)
    D.rect(cx + 630, cy - 300, 520, 600, fill="#d9bd97", stroke=LINE, sw=16, r=60)
    D.ellipse(cx - 430, cy - 430, 860, 860, fill=WHITE, stroke=LINE, sw=18)


def label_card(D, cx, cy, name, area, sub=None):
    w = 1250 if len(name) <= 4 else 1450
    h = 620 if not sub else 980
    D.rect(cx - w / 2, cy - h / 2, w, h, fill=WHITE, r=90)
    if sub:
        D.text(cx, cy - 190, name, size=330, bold=True)
        D.text(cx, cy + 140, area, size=270, fill="#5d6a66")
        D.text(cx, cy + 420, sub, size=210, fill=GREY)
    else:
        D.text(cx, cy - 40, name, size=330, bold=True)
        D.text(cx, cy + 300, area, size=270, fill="#5d6a66")
