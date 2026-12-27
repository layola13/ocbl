#!/usr/bin/env python3
"""Procedural 2D animation demo (PIL drawing pipeline, CPU only).

Honest label: frames are drawn procedurally with PIL flat shapes --
this is the 2D pipeline demo, NOT the plugin 3D renderer. The plugin
itself renders PNG/GIF/Y4M (see README); MP4 here via ffmpeg.
640x360, 12fps, 60 frames = 5s. Walking/bouncing character with
squash-stretch, sun, clouds, parallax hills/trees, ground scroll.
"""
import math, os, subprocess
from PIL import Image, ImageDraw

W, H, FPS, N = 640, 360, 12, 60
OUT = os.path.dirname(os.path.abspath(__file__))
FRAMES = os.path.join(OUT, "2d_demo_frames")
os.makedirs(FRAMES, exist_ok=True)

def lerp(a, b, t): return a + (b - a) * t

def cloud(d, x, y, s, col):
    for dx, dy, r in [(0,0,22),(24,4,17),(-24,5,16),(8,-10,16)]:
        d.ellipse([x+(dx-r)*s, y+(dy-r*0.6)*s, x+(dx+r)*s, y+(dy+r*0.6)*s], fill=col)

def tree(d, x, base, s):
    d.rectangle([x-3*s, base-28*s, x+3*s, base], fill=(110,72,40))
    for dx, dy, r in [(0,-48,24),(-16,-34,17),(16,-34,17)]:
        d.ellipse([x+(dx-r)*s, base+(dy-r)*s, x+(dx+r)*s, base+(dy+r)*s], fill=(52,140,70))

def frame(i):
    t = i / FPS
    img = Image.new("RGB", (W, H))
    d = ImageDraw.Draw(img, "RGBA")
    # sky gradient
    for y in range(H):
        k = y / H
        d.line([(0,y),(W,y)], fill=(int(lerp(120,215,k)), int(lerp(190,240,k)), int(lerp(240,250,k))))
    # sun with rotating rays + pulse
    sx, sy, sr = 545, 62, 34 + 3*math.sin(t*2)
    for a in range(8):
        ang = a*math.pi/4 + t*0.5
        d.line([(sx+math.cos(ang)*(sr+6), sy+math.sin(ang)*(sr+6)),
                (sx+math.cos(ang)*(sr+20), sy+math.sin(ang)*(sr+20))], fill=(255,190,40), width=5)
    d.ellipse([sx-sr, sy-sr, sx+sr, sy+sr], fill=(255,214,64), outline=(240,170,30), width=3)
    # parallax clouds (slow) + hills (mid) + trees (fast)
    for j, (cx, cy, s) in enumerate([(80,55,1.0),(300,38,0.7),(480,80,0.85),(650,45,0.6)]):
        cloud(d, (cx - t*14*(j%2+1)) % (W+160) - 80, cy, s, (255,255,255,235))
    for layer, (base, amp, col, speed) in enumerate([(268,26,(140,200,140),22),(292,20,(95,175,105),45)]):
        pts = [(x, base - amp*math.sin((x + t*speed)*0.012 + layer*2)) for x in range(0, W+16, 16)]
        d.polygon(pts + [(W,H),(0,H)], fill=col)
    ground = 316
    d.rectangle([0, ground, W, H], fill=(86,160,84))
    d.rectangle([0, ground, W, ground+6], fill=(70,140,70))
    for j in range(9):  # scrolling ground dashes = walk speed cue
        x = (j*90 - t*150) % (W+90) - 45
        d.rounded_rectangle([x, ground+22, x+34, ground+28], 3, fill=(255,255,255,120))
    for j in range(6):
        tree(d, (j*150 + 60 - t*75) % (W+160) - 80, ground+2, 0.8 + (j%3)*0.18)
    # --- character: walks in place, world scrolls; bounce + squash-stretch
    cx = 320
    step = t * 2.4  # stride cycles/sec-ish
    bounce = abs(math.sin(step*math.pi)) * 14
    squash = 1 + 0.14*math.sin(step*math.pi*2)   # vertical squash
    wide = 1 - 0.10*math.sin(step*math.pi*2)
    feet = ground - bounce
    bw, bh = 54*wide, 78*squash
    by = feet - bh
    # shadow shrinks with bounce
    sw = 46 - bounce*1.2
    d.ellipse([cx-sw, ground+4, cx+sw, ground+16], fill=(0,0,0,70))
    # legs swing opposite, arms counter-swing
    for sgn, ph in [(1,0),(-1,math.pi)]:
        swing = math.sin(step*math.pi + ph) * 26
        lift = max(0, math.cos(step*math.pi + ph)) * 10
        hip = (cx + sgn*12*wide, feet - 26*squash)
        foot = (cx + swing, feet - lift)
        knee = ((hip[0]+foot[0])/2 + 6, (hip[1]+foot[1])/2)
        d.line([hip, knee, foot], fill=(45,60,120), width=11, joint="curve")
        d.ellipse([foot[0]-11, foot[1]-6, foot[0]+13, foot[1]+5], fill=(220,60,60))  # shoe
    for sgn, ph in [(1,math.pi),(-1,0)]:
        swing = math.sin(step*math.pi + ph) * 22
        sh = (cx + sgn*bw*0.42, by + 16*squash)
        hand = (cx + sgn*bw*0.42 + swing, by + 52*squash)
        d.line([sh, hand], fill=(245,180,90), width=10)
        d.ellipse([hand[0]-7, hand[1]-7, hand[0]+7, hand[1]+7], fill=(255,205,150))
    # body (rounded, belt, belly highlight)
    d.rounded_rectangle([cx-bw/2, by, cx+bw/2, feet-36*squash], 14, fill=(240,120,50))
    d.rectangle([cx-bw/2, feet-46*squash, cx+bw/2, feet-36*squash], fill=(160,70,30))
    d.ellipse([cx-bw*0.28, by+12*squash, cx+bw*0.05, by+42*squash], fill=(255,170,100,160))
    # head, cap, face; blink every ~2.5s
    hr = 27*wide
    hy = by - hr*0.82
    d.ellipse([cx-hr, hy-hr, cx+hr, hy+hr], fill=(255,205,150))
    d.pieslice([cx-hr-2, hy-hr-4, cx+hr+2, hy+hr*0.55], 180, 360, fill=(50,110,220))
    d.rounded_rectangle([cx+hr*0.2, hy-hr*0.42, cx+hr+16, hy-hr*0.42+8], 4, fill=(40,90,190))
    blink = (t % 2.5) > 2.38
    for sgn in (-1, 1):
        ex, ey = cx + sgn*10, hy + 1
        if blink: d.line([(ex-5,ey),(ex+5,ey)], fill=(40,30,20), width=3)
        else: d.ellipse([ex-4, ey-6, ex+4, ey+6], fill=(40,30,20))
    d.arc([cx-11, hy+5, cx+13, hy+22], 15, 165, fill=(150,70,40), width=3)  # smile
    d.ellipse([cx-22, hy+8, cx-11, hy+17], fill=(255,150,140,150))
    d.ellipse([cx+12, hy+8, cx+23, hy+17], fill=(255,150,140,150))
    # bouncing ball companion with squash on ground contact
    bx = 470 + 55*math.sin(t*1.7)
    bt = abs(math.sin(t*3.4))
    ball_y = ground - 18 - bt*85
    bs = 1 - 0.35*max(0, 1-bt*6)  # squash near ground
    d.ellipse([bx-20, ground+5, bx+20, ground+13], fill=(0,0,0,60))
    d.ellipse([bx-18/bs, ball_y-18*bs, bx+18/bs, ball_y+18*bs], fill=(90,80,220), outline=(60,50,170), width=3)
    d.arc([bx-18/bs, ball_y-18*bs, bx+18/bs, ball_y+18*bs], 200, 340, fill=(255,255,255), width=4)
    # birds
    for j in range(3):
        bx2 = (j*170 + t*55) % (W+80) - 40
        by2 = 70 + j*26 + 6*math.sin(t*3+j)
        flap = 6*math.sin(t*10 + j*2)
        d.arc([bx2-13, by2-flap, bx2, by2+7], 200, 340, fill=(60,70,90), width=3)
        d.arc([bx2, by2-flap, bx2+13, by2+7], 200, 340, fill=(60,70,90), width=3)
    return img

def main():
    imgs = []
    for i in range(N):
        im = frame(i)
        im.save(os.path.join(FRAMES, f"f{i:03d}.png"))
        imgs.append(im)
    gif = os.path.join(OUT, "2d_demo.gif")
    imgs[0].save(gif, save_all=True, append_images=imgs[1:],
                 duration=int(1000/FPS), loop=0, optimize=True)
    mp4 = os.path.join(OUT, "2d_demo.mp4")
    subprocess.run(["ffmpeg", "-y", "-framerate", str(FPS),
                    "-i", os.path.join(FRAMES, "f%03d.png"),
                    "-c:v", "libx264", "-pix_fmt", "yuv420p",
                    "-r", str(FPS), mp4],
                   check=True, capture_output=True, text=True)
    for p in (gif, mp4):
        print(p, os.path.getsize(p), "bytes")
    print(f"{W}x{H} {FPS}fps {N} frames {N/FPS:.1f}s")

if __name__ == "__main__":
    main()
