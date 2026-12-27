#!/usr/bin/env python3
"""SA/SLA intro: polished animated SVG (SMIL) + SVG frames -> MP4/GIF.
Direct SVG, no vector-engine research. Raster via PIL dual-canvas."""
import math, os, subprocess
from PIL import Image, ImageDraw, ImageFont, ImageFilter
HERE=os.path.dirname(os.path.abspath(__file__)); W,H,FPS,N=640,360,12,120
INK=(238,244,255); MUT=(150,175,210); CY=(56,214,255); AM=(255,196,64); GR=(74,230,160); VI=(167,139,250)
def ease(t): t=max(0,min(1,t)); return 1-(1-t)**3
def seg(f,a,b): return ease((f-a)/(b-a)) if b>a else 1
def fade(f,a,b,c,d): return seg(f,a,b)*(1-seg(f,c,d)) if d>c else seg(f,a,b)
def lerp(a,b,t): return a+(b-a)*t
F=lambda p,s: ImageFont.truetype(p,s)
SANS="/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"; REG="/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
MONO="/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"; CJK="/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc"
def hx(c): return "#%02x%02x%02x"%c
# scene elements per frame: list of dicts, rendered to both SVG and PIL
def scene(f):
    e=[]; t=f/FPS
    # glow orbs drifting
    for i,(x,y,r,c) in enumerate([(110,60,90,CY),(540,300,110,VI),(520,50,60,AM)]):
        e.append(dict(k='glow',x=x+18*math.sin(t*.5+i*2),y=y+12*math.cos(t*.4+i),r=r,c=c,a=.16))
    for gx in range(40,640,80):
        for gy in range(30,360,80): e.append(dict(k='dot',x=gx,y=gy,r=1.2,c=(90,130,190),a=.13))
    # Act1 title 0-36
    a=fade(f,0,10,30,38)
    if a>0:
        y=lerp(96,84,seg(f,0,12))
        e.append(dict(k='text',x=320,y=y,s='SA',size=92,c=INK,a=a,anchor='middle',bold=1,ls=2))
        e.append(dict(k='text',x=320,y=y+104,s='SAFE ASM',size=19,c=CY,a=a,anchor='middle',ls=4))
        w=150*seg(f,8,20); e.append(dict(k='line',x=320-w/2,y=y+140,x2=320+w/2,y2=y+140,c=AM,a=a,wd=3))
        e.append(dict(k='text',x=320,y=y+158,s='所有权 · 显式释放 · 底层坚守',size=16,c=MUT,a=a,anchor='middle',cjk=1))
    # Act2 code card 34-72
    a=fade(f,34,44,66,74)
    if a>0:
        x=lerp(70,90,seg(f,34,46))
        e.append(dict(k='card',x=x,y=64,w=300,h=232,c=(13,24,48),a=a,stroke=(56,90,150)))
        e.append(dict(k='text',x=x+22,y=84,s='SLA',size=26,c=AM,a=a,bold=1))
        e.append(dict(k='text',x=x+78,y=90,s='高级语言',size=15,c=MUT,a=a,cjk=1))
        code=[('fn main() {',INK),('  let v = Vec::new()',GR),('  spawn { chan.send(v) }',CY),('  select {',INK),('    x = chan.recv() => use(x)',VI),('  }',INK),('}',INK)]
        for i,(s,c) in enumerate(code):
            aa=a*seg(f,40+i*3,46+i*3)
            if aa>0: e.append(dict(k='text',x=x+22,y=124+i*24,s=s,size=14,c=c,a=aa,mono=1))
        # arrow + SA card
        aa=a*seg(f,52,60)
        if aa>0:
            e.append(dict(k='line',x=402,y=180,x2=448,y2=180,c=AM,a=aa,wd=3,arrow=1))
            e.append(dict(k='card',x=458,y=104,w=112,h=152,c=(16,34,64),a=aa,stroke=CY))
            e.append(dict(k='text',x=514,y=132,s='SA',size=40,c=INK,a=aa,anchor='middle',bold=1))
            e.append(dict(k='text',x=514,y=184,s='safe asm',size=13,c=CY,a=aa,anchor='middle'))
            e.append(dict(k='text',x=514,y=212,s='!v  释放',size=14,c=GR,a=aa,anchor='middle',cjk=1))
    # Act3 backends 70-100
    a=fade(f,70,80,94,102)
    if a>0:
        e.append(dict(k='text',x=320,y=52,s='一个 SA · 五路后端',size=24,c=INK,a=a,anchor='middle',cjk=1,bold=1))
        chips=[('ASM','BEAR',CY),('C','ruili',GR),('WASM','小火车',VI),('JS','Sunny',AM),('SLA','小猫',(255,140,170))]
        for i,(s,who,c) in enumerate(chips):
            aa=a*seg(f,76+i*4,84+i*4); x=52+i*112; y=lerp(190,160,seg(f,76+i*4,86+i*4))
            if aa>0:
                e.append(dict(k='card',x=x,y=y,w=96,h=96,c=(13,24,48),a=aa,stroke=c))
                e.append(dict(k='text',x=x+48,y=y+26,s=s,size=21,c=c,a=aa,anchor='middle',bold=1))
                e.append(dict(k='text',x=x+48,y=y+58,s=who,size=13,c=MUT,a=aa,anchor='middle',cjk=1))
        e.append(dict(k='text',x=320,y=306,s='协程 · chan · select · 契约 @capability',size=15,c=MUT,a=a,anchor='middle',cjk=1))
    # Act4 lockup 98-120
    a=seg(f,98,108)
    if a>0:
        e.append(dict(k='text',x=320,y=104,s='编译，快。',size=44,c=INK,a=a,anchor='middle',cjk=1,bold=1))
        e.append(dict(k='text',x=320,y=172,s='SLA  →  SA  →  asm / C / wasm / js',size=17,c=CY,a=a,anchor='middle'))
        w=190*seg(f,104,114); e.append(dict(k='line',x=320-w/2,y=208,x2=320+w/2,y2=208,c=AM,a=a,wd=3))
        e.append(dict(k='text',x=320,y=232,s='SA / SLA',size=20,c=MUT,a=a,anchor='middle',ls=2,bold=1))
    return e
def svg_frame(f):
    p=[f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">',
       '<defs><linearGradient id="bg" x1="0" y1="0" x2="1" y2="1">'
       '<stop offset="0" stop-color="#070b1a"/><stop offset=".55" stop-color="#0b1a38"/>'
       '<stop offset="1" stop-color="#10264d"/></linearGradient>'
       '<filter id="blur"><feGaussianBlur stdDeviation="34"/></filter></defs>',
       f'<rect width="{W}" height="{H}" fill="url(#bg)"/>']
    for e in scene(f):
        a=e.get('a',1)
        if e['k']=='glow': p.append(f'<circle cx="{e["x"]:.0f}" cy="{e["y"]:.0f}" r="{e["r"]}" fill="{hx(e["c"])}" opacity="{a}" filter="url(#blur)"/>')
        elif e['k']=='dot': p.append(f'<circle cx="{e["x"]}" cy="{e["y"]}" r="{e["r"]}" fill="{hx(e["c"])}" opacity="{a}"/>')
        elif e['k']=='card': p.append(f'<rect x="{e["x"]:.0f}" y="{e["y"]:.0f}" width="{e["w"]}" height="{e["h"]}" rx="14" fill="{hx(e["c"])}" fill-opacity="{.88*a:.2f}" stroke="{hx(e["stroke"])}" stroke-opacity="{a:.2f}"/>')
        elif e['k']=='line':
            p.append(f'<line x1="{e["x"]:.0f}" y1="{e["y"]:.0f}" x2="{e["x2"]:.0f}" y2="{e["y2"]:.0f}" stroke="{hx(e["c"])}" stroke-width="{e["wd"]}" stroke-linecap="round" opacity="{a:.2f}"/>')
            if e.get('arrow'): p.append(f'<path d="M{e["x2"]-2:.0f} {e["y2"]} l-11 -6 v12 z" fill="{hx(e["c"])}" opacity="{a:.2f}"/>')
        elif e['k']=='text':
            fam='monospace' if e.get('mono') else ('"Noto Sans CJK SC",sans-serif' if e.get('cjk') else 'DejaVu Sans,sans-serif')
            anch=e.get('anchor','start'); ls=e.get('ls',0)
            p.append(f'<text x="{e["x"]:.0f}" y="{e["y"]+e["size"]*0.82:.0f}" font-family=\'{fam}\' font-size="{e["size"]}" '
                     f'font-weight="{"700" if e.get("bold") else "400"}" letter-spacing="{ls}" fill="{hx(e["c"])}" '
                     f'opacity="{a:.2f}" text-anchor="{anch}">{e["s"]}</text>')
    p.append('</svg>'); return ''.join(p)
def pil_frame(f):
    img=Image.new('RGB',(W,H),(7,11,26)); d=ImageDraw.Draw(img,'RGBA')
    for y in range(H):
        t=y/H; d.line([(0,y),(W,y)],fill=(int(lerp(7,16,t)),int(lerp(11,38,t)),int(lerp(26,77,t))))
    glow=Image.new('RGBA',(W,H),(0,0,0,0)); gd=ImageDraw.Draw(glow)
    for e in scene(f):
        if e['k']=='glow': gd.ellipse([e['x']-e['r'],e['y']-e['r'],e['x']+e['r'],e['y']+e['r']],fill=e['c']+(int(255*e['a']),))
    img=Image.alpha_composite(img.convert('RGBA'),glow.filter(ImageFilter.GaussianBlur(34))); d=ImageDraw.Draw(img,'RGBA')
    for e in scene(f):
        a=int(255*max(0,min(1,e.get('a',1))))
        if e['k']=='dot': d.ellipse([e['x']-1,e['y']-1,e['x']+1,e['y']+1],fill=e['c']+(a//2,))
        elif e['k']=='card': d.rounded_rectangle([e['x'],e['y'],e['x']+e['w'],e['y']+e['h']],14,fill=e['c']+(int(a*.88),),outline=e['stroke']+(a,),width=1)
        elif e['k']=='line':
            d.line([(e['x'],e['y']),(e['x2'],e['y2'])],fill=e['c']+(a,),width=e['wd'])
            if e.get('arrow'): d.polygon([(e['x2'],e['y2']),(e['x2']-12,e['y2']-6),(e['x2']-12,e['y2']+6)],fill=e['c']+(a,))
        elif e['k']=='text':
            path=CJK if e.get('cjk') else (MONO if e.get('mono') else (SANS if e.get('bold') else REG))
            font=F(path,e['size']); s=e['s']; ls=e.get('ls',0)
            if ls>=6: s=(' '*max(1,ls//6)).join(list(s.replace(' ',''))) if ' ' not in s.strip() else s
            anch='ma' if e.get('anchor')=='middle' else 'la'
            d.text((e['x'],e['y']),s,font=font,fill=e['c']+(a,),anchor=anch)
    return img.convert('RGB')
if __name__=='__main__':
    frames=os.path.join(HERE,'sa_sla_svg_frames'); os.makedirs(frames,exist_ok=True)
    for f in range(N):
        open(os.path.join(frames,f'f{f:03d}.svg'),'w').write(svg_frame(f))
        pil_frame(f).save(os.path.join(frames,f'f{f:03d}.png'))
    # animated SVG: frame groups, CSS steps
    groups=''.join(f'<g class="f{f}">{svg_frame(f).split(">",2)[2].rsplit("</svg>",1)[0]}</g>' for f in range(N))
    css=''.join(f'@keyframes v{f}{{0%,{100*f/N:.2f}%{{opacity:0}}{100*f/N+.01:.2f}%,{100*(f+1)/N:.2f}%{{opacity:1}}{min(100,100*(f+1)/N+.01):.2f}%,100%{{opacity:0}}}}.f{f}{{opacity:0;animation:v{f} {N/FPS:.1f}s steps(1,end) infinite}}' for f in range(N))
    open(os.path.join(HERE,'sa_sla_intro_animated.svg'),'w').write(
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}"><style>{css}</style>{groups}</svg>')
    pil_frame(112).save(os.path.join(HERE,'sa_sla_intro_poster.png'))
    subprocess.run(['ffmpeg','-y','-framerate',str(FPS),'-i',os.path.join(frames,'f%03d.png'),
        '-c:v','libx264','-pix_fmt','yuv420p','-r',str(FPS),os.path.join(HERE,'sa_sla_intro.mp4')],check=True,capture_output=True)
    subprocess.run(['ffmpeg','-y','-framerate',str(FPS),'-i',os.path.join(frames,'f%03d.png'),
        '-vf','fps=12,scale=640:-1:flags=lanczos,split[s0][s1];[s0]palettegen=max_colors=128[p];[s1][p]paletteuse=dither=bayer',os.path.join(HERE,'sa_sla_intro.gif')],check=True,capture_output=True)
    print('done',N,'frames')
