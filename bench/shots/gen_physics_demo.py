"""Physics demo: balls/boxes fall, stack, bounce in a room; SA letters spring.
Engine: physics2d (pymunk/Chipmunk if available). Exports animated SVG + GIF + MP4."""
import math, os, subprocess, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from physics2d import World, BACKEND
from PIL import Image, ImageDraw, ImageFont

W, H, FPS, DUR = 640, 360, 24, 8
OUT = os.path.dirname(os.path.abspath(__file__))
w = World(gravity=900)
# room: floor + walls (thick, floorplan style)
w.add_static_box(W/2, H-14, W, 28, "#34495e")
w.add_static_box(10, H/2, 20, H, "#34495e")
w.add_static_box(W-10, H/2, 20, H, "#34495e")
w.add_static_box(180, 250, 180, 16, "#7f8c8d")   # shelf
w.add_static_box(470, 190, 160, 16, "#7f8c8d")   # shelf
colors = ["#e74c3c","#f39c12","#27ae60","#3498db","#9b59b6","#e67e22","#1abc9c"]
for i in range(14):
    w.add_ball(70 + (i*37) % 500, 30 + (i%4)*8, 13 + (i%3)*4, colors[i%7])
for i in range(10):
    w.add_box(90 + (i*53) % 460, -30 - i*46, 34, 34, colors[(i+3)%7], label="SA"[i%2], angle=0.12*i)
# spring pair
a = w.add_ball(520, 60, 16, "#c0392b", label="S")
b = w.add_ball(580, 60, 16, "#2980b9", label="A")
w.add_spring(a, b, rest=60, stiffness=120, damping=2)

frames = []   # list of [(kind,x,y,angle,w,h,r,color,label)]
for f in range(FPS*DUR):
    w.step(1/FPS, substeps=4)
    frames.append([(b.kind,b.x,b.y,b.angle,b.w,b.h,b.r,b.color,b.label) for b in w.bodies])
statics = [(s.x,s.y,s.w,s.h,s.color) for s in w.statics]
print("backend:", BACKEND, "frames:", len(frames))

def font(sz):
    for p in ["/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"]:
        if os.path.exists(p): return ImageFont.truetype(p, sz)
    return ImageFont.load_default()

imgs = []
for fi, fr in enumerate(frames):
    im = Image.new("RGB", (W,H), (245,243,238)); d = ImageDraw.Draw(im)
    d.text((26,18), "2D Physics - Box2D-like (pymunk/Chipmunk)", fill=(44,62,80), font=font(17))
    for x,y,sw,sh,c in statics:
        d.rectangle([x-sw/2,y-sh/2,x+sw/2,y+sh/2], fill=c)
    for kind,x,y,ang,bw,bh,r,c,label in fr:
        if kind == "ball":
            d.ellipse([x-r,y-r,x+r,y+r], fill=c, outline=(44,62,80), width=2)
            d.line([x,y,x+r*math.cos(ang),y+r*math.sin(ang)], fill=(255,255,255), width=2)
        else:
            pts = []
            for dx,dy in [(-bw/2,-bh/2),(bw/2,-bh/2),(bw/2,bh/2),(-bw/2,bh/2)]:
                pts.append((x+dx*math.cos(ang)-dy*math.sin(ang), y+dx*math.sin(ang)+dy*math.cos(ang)))
            d.polygon(pts, fill=c, outline=(44,62,80))
        if label:
            d.text((x-6,y-8), label, fill=(255,255,255), font=font(15))
    imgs.append(im)
imgs[0].save(f"{OUT}/physics_demo.gif", save_all=True, append_images=imgs[1:], duration=int(1000/FPS), loop=0)
fd = f"{OUT}/physics_frames"; os.makedirs(fd, exist_ok=True)
for i,im in enumerate(imgs): im.save(f"{fd}/f{i:03d}.png")
subprocess.run(["ffmpeg","-y","-framerate",str(FPS),"-i",f"{fd}/f%03d.png",
                "-c:v","libx264","-pix_fmt","yuv420p",f"{OUT}/physics_demo.mp4"],
               check=True, capture_output=True)

# animated SVG (SMIL keyframes sampled every 4 frames)
parts = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">',
         f'<rect width="{W}" height="{H}" fill="#f5f3ee"/>',
         f'<text x="26" y="34" font-size="17" font-weight="bold" fill="#2c3e50">2D Physics - Box2D-like ({BACKEND})</text>']
for x,y,sw,sh,c in statics:
    parts.append(f'<rect x="{x-sw/2}" y="{y-sh/2}" width="{sw}" height="{sh}" fill="{c}"/>')
sample = frames[::4]
for bi in range(len(frames[0])):
    kind,_,_,_,bw,bh,r,c,label = frames[0][bi]
    vals = ";".join(f"{fr[bi][1]:.1f} {fr[bi][2]:.1f}" for fr in sample)
    rots = ";".join(f"{math.degrees(fr[bi][3]):.1f}" for fr in sample)
    shape = (f'<circle r="{r}" fill="{c}" stroke="#2c3e50" stroke-width="2"/>' if kind=="ball"
             else f'<rect x="{-bw/2}" y="{-bh/2}" width="{bw}" height="{bh}" fill="{c}" stroke="#2c3e50"/>')
    txt = f'<text x="-6" y="6" font-size="15" font-weight="bold" fill="#fff">{label}</text>' if label else ""
    parts.append(f'<g><animateTransform attributeName="transform" type="translate" values="{vals}" dur="{DUR}s" repeatCount="indefinite"/>'
                 f'<g><animateTransform attributeName="transform" type="rotate" values="{rots}" dur="{DUR}s" repeatCount="indefinite"/>{shape}{txt}</g></g>')
parts.append("</svg>")
open(f"{OUT}/physics_demo.svg","w").write("\n".join(parts))
for fn in ["physics_demo.svg","physics_demo.gif","physics_demo.mp4"]:
    print(fn, os.path.getsize(f"{OUT}/{fn}"))
