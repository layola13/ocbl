#!/usr/bin/env python3
# Random 160 m2 floorplan -> plan PNG + 30s renovation pipe (round27).
import random, math
import home160_constraints as HC
ST,REP=HC.report()
print('constraints',REP['before_total'],'->',REP['after_total'],REP['solve_ms'],'ms inc',REP['incremental']['solve_ms'],'ms')
from PIL import Image, ImageDraw, ImageFont
random.seed(20261227)
W,H=16.0,10.0  # 160 m2
# rooms: name,x0,y0,x1,y1,color  (origin centre in 3D: x-8,y-5)
rooms=[
 ("客厅",0,0,6.4,5.2,(0.92,0.86,0.74)),("餐厅",0,5.2,4.2,7.6,(0.90,0.82,0.68)),
 ("厨房",0,7.6,4.2,10,(0.78,0.86,0.88)),("玄关",4.2,5.2,6.4,7.6,(0.88,0.84,0.78)),
 ("卫生间",4.2,7.6,6.4,10,(0.72,0.84,0.90)),("主卧",10.4,5.6,16,10,(0.86,0.78,0.72)),
 ("次卧",10.4,0,16,3.4,(0.80,0.84,0.76)),("儿童房",6.4,0,10.4,3.4,(0.84,0.88,0.94)),
 ("书房",6.4,3.4,10.4,6.4,(0.88,0.82,0.70)),("主卫",10.4,3.4,13.0,5.6,(0.72,0.84,0.90)),
 ("阳台",13.0,3.4,16,5.6,(0.76,0.88,0.78)),("走廊",6.4,6.4,10.4,10,(0.90,0.88,0.82)),
]
assert abs(W*H-160)<1e-9
# ---- plan PNG ----
S=90; img=Image.new("RGB",(int(W*S)+240,int(H*S)+220),"white"); d=ImageDraw.Draw(img)
F="/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc"
f1=ImageFont.truetype(F,34); f2=ImageFont.truetype(F,24); f3=ImageFont.truetype(F,20)
ox,oy=120,90
def px(x,y): return (ox+x*S, oy+(H-y)*S)
for n,x0,y0,x1,y1,c in rooms:
    a,b=px(x0,y1),px(x1,y0)
    d.rectangle([a,b],fill=tuple(int(v*255) for v in c),outline=(40,40,40),width=5)
    area=(x1-x0)*(y1-y0)
    d.text(((a[0]+b[0])/2,(a[1]+b[1])/2-16),n,fill=(20,20,20),font=f2,anchor="mm")
    d.text(((a[0]+b[0])/2,(a[1]+b[1])/2+18),f"{area:.1f}㎡",fill=(90,90,90),font=f3,anchor="mm")
# windows (blue), doors (gap+arc)
for x in (1,3,5,8,12,14.5):
    a,b=px(x-0.7,0),px(x+0.7,0); d.line([a,b],fill=(40,120,220),width=10)
    a,b=px(x-0.7,10),px(x+0.7,10); d.line([a,b],fill=(40,120,220),width=10)
for (x,y) in [(6.4,2.5),(6.4,6.4),(10.4,4.5),(10.4,7.5),(4.2,6.4),(8.4,6.4)]:
    a=px(x,y); d.ellipse([a[0]-8,a[1]-8,a[0]+8,a[1]+8],fill=(200,60,40))
# round28 constraints overlay: openings in walls, snapped sockets, furniture
for f in ST["furn"]:
    a,b=px(f[4]-f[1]/2,f[5]+f[2]/2),px(f[4]+f[1]/2,f[5]-f[2]/2)
    d.rectangle([a,b],outline=(150,110,60),width=2)
for o in ST["openings"]:
    cx,cy,ux,uy=o.centre()
    a,b=px(cx-ux*o.w/2,cy-uy*o.w/2),px(cx+ux*o.w/2,cy+uy*o.w/2)
    d.line([a,b],fill=(255,255,255),width=9)
    col=(40,120,220) if not o.is_door else (200,60,40)
    d.line([a,b],fill=col,width=4)
    if o.is_door and o.kind not in ("cased","sliding_door"):
        hx,hy=cx-ux*o.w/2,cy-uy*o.w/2; nx,ny=-uy*o.swing,ux*o.swing
        pts=[px(hx+o.w*(ux*math.cos(t)+nx*math.sin(t)),hy+o.w*(uy*math.cos(t)+ny*math.sin(t)))
             for t in [i*math.pi/24 for i in range(13)]]
        d.line(pts,fill=(200,60,40),width=2)
        d.line([px(hx,hy),pts[-1]],fill=(200,60,40),width=2)
for sock in ST["sockets"]:
    a=px(sock[0],sock[1]); d.rectangle([a[0]-6,a[1]-6,a[0]+6,a[1]+6],fill=(220,40,40))
d.text((ox,30),f"160㎡户型图 16.0m×10.0m 四室两厅两卫 极速约束{REP['before_total']}->{REP['after_total']}",fill=(0,0,0),font=f1)
# dimension lines
a,b=px(0,-0.45),px(16,-0.45); d.line([a,b],fill=(0,0,0),width=2)
d.text(((a[0]+b[0])/2,a[1]+8),"16000",fill=(0,0,0),font=f3,anchor="ma")
a,b=px(-0.5,0),px(-0.5,10); d.line([a,b],fill=(0,0,0),width=2)
d.text((a[0]-8,(a[1]+b[1])/2),"10000",fill=(0,0,0),font=f3,anchor="rm")
img.save("home160_plan.png")
print("plan ok",img.size)

# ---- pipe ----
L=[]; n=[0]
def nm(p): n[0]+=1; return f"{p}{n[0]}"
def C(x,y): return (x-8,y-5)
L.append("# home160: random 160m2 plan -> renovation -> acceptance, 30s")
L.append("t0 = 0")
L.append("def r(a,b) = min(1,max(0.001,(t+t0-a)/(b-a)))")
L.append("def drop(a,b) = (1-r(a,b))*2.5")
L.append("smooth(30)")
# slab + room floors (waterproof stage colour overlay)
L.append("slab = box(16,10,0.12,z0=-0.12) | mat(color=(0.62,0.62,0.60),roughness=0.95)")
for name,x0,y0,x1,y1,c in rooms:
    cx,cy=C((x0+x1)/2,(y0+y1)/2)
    L.append(f"{nm('floor')} = box({x1-x0-0.06:.2f},{y1-y0-0.06:.2f},0.03*r(9,12),at=({cx:.2f},{cy:.2f},0),z0=0) | mat(color={c},roughness=0.75)")
    if "卫" in name or name=="厨房":  # waterproof layer
        L.append(f"{nm('wp')} = box({x1-x0-0.1:.2f},{y1-y0-0.1:.2f},0.02*r(3,5),at=({cx:.2f},{cy:.2f},0),z0=0.005) | mat(color=(0.15,0.35,0.75),roughness=0.6)")
# walls: boolean difference wall-minus-openings (round28), rise 0-3s
for mx,my,sx,sy,z0,hh in HC.wall_pieces(ST):
    cx,cy=C(mx,my)
    L.append(f"{nm('wall')} = box({sx:.2f},{sy:.2f},{hh:.2f}*r(0,3),at=({cx:.2f},{cy:.2f},0),z0={z0:.2f}) | mat(color=(0.93,0.91,0.87),roughness=0.9)")
# floor heating: solver-trimmed pieces (keep-out around water/drain)
for hx0,hy0,hx1,hy1,hz in ST["heating"]:
    p=f"({hx0-8:.2f},{hy0-5:.2f},{hz}),({hx1-8:.2f},{hy1-5:.2f},{hz})"
    L.append(f"{nm('heat')} = tube([{p}],0.028*r(6,9)) | mat(color=(0.85,0.25,0.15),roughness=0.5)")
# plumbing: blue supply, grey drainage with slope, stage 5-8
def pipe(pts,rad,col,a,b,emis=0):
    p=",".join(f"({x-8:.2f},{y-5:.2f},{z:.2f})" for x,y,z in pts)
    e=f",emissive={col},emission={emis}" if emis else ""
    L.append(f"{nm('pipe')} = tube([{p}],{rad}*r({a},{b})) | mat(color={col},roughness=0.45{e})")
ROUTE_COL={"water":(0.15,0.4,0.9),"drain":(0.45,0.45,0.48),"electric":(0.95,0.75,0.15)}
for sys_,rad,pts in ST["routes"]:
    a,b=(6,9) if sys_=="electric" else (5,8)
    pipe(pts,rad,ROUTE_COL[sys_],a,b)
for bx,by in ST["bridges"]:  # electric bridge markers at crossings
    cx,cy=C(bx,by)
    L.append(f"{nm('bridge')} = box(0.16,0.16,0.05*r(6,9),at=({cx:.2f},{cy:.2f},0),z0=2.80) | mat(color=(0.95,0.6,0.1))")
for sock in ST["sockets"]:
    x,y,wid,sz=sock; cx,cy=C(x,y)
    _,wx0,wy0,wx1,wy1=HC.WALL[wid]; vert=(wx0==wx1)
    sx,sy=(0.05,0.14) if vert else (0.14,0.05)
    L.append(f"{nm('sock')} = box({sx},{sy},0.14*r(12,14),at=({cx:.2f},{cy:.2f},0),z0={sz:.2f}) | mat(color=(0.98,0.98,0.98))")
    L.append(f"{nm('sw')} = box({sx},{sy},0.1*r(12,14),at=({cx:.2f},{cy:.2f},0),z0={min(sz+1.0,2.2):.2f}) | mat(color=(0.95,0.95,0.95))")
# ceiling panels stage 10-13 (partial, keep view open: strips)
for yy in (0.35,9.65):
    cx,cy=C(8,yy)
    L.append(f"{nm('ceil')} = box(15.9,0.7,0.05*r(10,13),at=({cx:.2f},{cy:.2f},0),z0=HC.CEILING_UNDERSIDE_Z["客厅"]) | mat(color=(0.96,0.95,0.93))")

# ---- parametric doors/windows: type,w,h,profile,glass,opening ----
# types: casement/sliding/folding/floor/bay/security/interior/frosted
def window(kind,x,y,w,h,sill,ang=0):
    cx,cy=C(x,y); prof=(0.25,0.25,0.28); glass=(0.65,0.82,0.92)
    L.append(f"{nm('wframe')} = box({w},0.09,0.08*r(2,4),at=({cx:.2f},{cy:.2f},0),z0={sill}) | mat(color={prof})")
    L.append(f"{nm('wframe')} = box({w},0.09,0.08*r(2,4),at=({cx:.2f},{cy:.2f},0),z0={sill+h-0.08:.2f}) | mat(color={prof})")
    if kind in ("sliding","sliding_door"):
        for i,dx in enumerate((-w/4,w/4)):
            slide="0.35*r(20,23)" if i==0 else "-0.1*r(20,23)"
            L.append(f"{nm('wglass')} = box({w/2-0.04:.2f},0.04,{h-0.1:.2f},at=({cx+dx:.2f}+{slide}, {cy:.2f},0),z0={sill+0.05:.2f}) | mat(color={glass},roughness=0.15,alpha=0.35)")
    elif kind=="folding":
        for i in range(4):
            dx=-w/2+w/8+i*w/4; a=f"{28 if i%2 else -28}*r(20,23)"
            L.append(f"{nm('wglass')} = box({w/4-0.03:.2f},0.04,{h-0.1:.2f},at=({cx+dx:.2f},{cy:.2f},0),z0={sill+0.05:.2f}) | rot(0,0,{a}) | mat(color={glass},roughness=0.15,alpha=0.35)")
    elif kind=="bay":
        L.append(f"{nm('bay')} = box({w},0.55,0.1*r(2,4),at=({cx:.2f},{cy-0.28:.2f},0),z0={sill}) | mat(color=(0.9,0.88,0.84))")
        L.append(f"{nm('wglass')} = box({w-0.1:.2f},0.04,{h-0.1:.2f},at=({cx:.2f},{cy-0.52:.2f},0),z0={sill+0.05:.2f}) | mat(color={glass},roughness=0.15,alpha=0.35)")
    elif kind=="floor":  # fixed pane in boolean opening
        L.append(f"{nm('wglass')} = box({w-0.08:.2f},0.04,{h-0.1:.2f},at=({cx:.2f},{cy:.2f},0),z0={sill+0.05:.2f}) | mat(color={glass},roughness=0.15,alpha=0.35)")
        L.append(f"{nm('wmull')} = box(0.05,0.06,{h-0.1:.2f},at=({cx:.2f},{cy:.2f},0),z0={sill+0.05:.2f}) | mat(color={prof})")
    else:  # casement: hinge pivot at jamb
        sgn=1 if ang>=0 else -1; hx=cx-w/2
        ex=f"{hx:.2f}+{w/2:.3f}*cos(0.61*r(20,23))"
        ey=f"{cy:.2f}+{w/2:.3f}*({sgn}*sin(0.61*r(20,23)))"
        L.append(f"{nm('wglass')} = box({w-0.08:.2f},0.04,{h-0.1:.2f},at=({ex},{ey},0),z0={sill+0.05:.2f}) | rot(0,0,{sgn*35}*r(20,23)) | mat(color={glass},roughness=0.15,alpha=0.35)")
def door(kind,x,y,w=0.9,h=2.1,vertical=False,swing=1):
    cx,cy=C(x,y)
    col={"security":(0.35,0.18,0.12),"interior":(0.72,0.58,0.42),"frosted":(0.80,0.88,0.90)}[kind]
    sx,sy=(0.07,w) if vertical else (w,0.07)
    # hinge pivot: centre orbits hinge, angle 55deg*r(20,23) toward swing side
    if vertical:
        hx,hy=cx,cy-w/2; nx,ny=-swing,0
        ex=f"{hx:.2f}+{w/2:.3f}*({nx}*sin(0.96*r(20,23)))"
        ey=f"{hy:.2f}+{w/2:.3f}*cos(0.96*r(20,23))"
    else:
        hx,hy=cx-w/2,cy; nx,ny=0,swing
        ex=f"{hx:.2f}+{w/2:.3f}*cos(0.96*r(20,23))"
        ey=f"{hy:.2f}+{w/2:.3f}*({ny}*sin(0.96*r(20,23)))"
    L.append(f"{nm('door')} = box({sx},{sy},{h}*r(3,5),at=({ex},{ey},0),z0=0) | rot(0,0,{swing*55}*r(20,23)) | mat(color={col},roughness=0.6)")
    L.append(f"{nm('handle')} = sphere(0.045*r(3,5),at=({ex},{ey},1.05)) | mat(color=(0.85,0.72,0.3))")
def cased(x,y,w,vertical=False):
    cx,cy=C(x,y); trim=(0.72,0.58,0.42)
    for sgn in (-1,1):
        jx,jy=(cx,cy+sgn*w/2) if vertical else (cx+sgn*w/2,cy)
        sx,sy=(0.22,0.08) if vertical else (0.08,0.22)
        L.append(f"{nm('jamb')} = box({sx},{sy},2.1*r(3,5),at=({jx:.2f},{jy:.2f},0),z0=0) | mat(color={trim})")
    sx,sy=(0.22,w) if vertical else (w,0.22)
    L.append(f"{nm('jamb')} = box({sx},{sy},0.08*r(3,5),at=({cx:.2f},{cy:.2f},0),z0=2.1) | mat(color={trim})")
# openings from solver: every door/window sits in its wall boolean hole
for o in ST["openings"]:
    cx,cy,ux,uy=o.centre(); vert=(ux==0)
    if o.kind=="cased": cased(cx,cy,o.w,vert)
    elif o.is_door and o.kind!="sliding_door": door(o.kind,cx,cy,o.w,o.h,vert,o.swing)
    else: window(o.kind,cx,cy,o.w,o.h,o.sill,35*o.swing)
# furniture drop-in 14-19 (smart layout by room)
furn=[(f[1],f[2],f[3],f[4],f[5],f[6],HC.CABINETS.get(f[0],(None,0,0))[2]) for f in ST["furn"]]
for i,(sx,sy,sz,x,y,c,zcab) in enumerate(furn):
    cx,cy=C(x,y); a=14+i*0.25
    L.append(f"{nm('furn')} = box({sx},{sy},{sz}*r({a:.2f},{a+1.2:.2f}),at=({cx:.2f},{cy:.2f},drop({a:.2f},{a+1.2:.2f})+{zcab}),z0=0) | mat(color={c},roughness=0.85)")
# lamps + lights on 19-23, smart pulses 23-27
lamp_pts=[(3.2,2.6),(2.1,6.4),(2.1,8.8),(13.2,7.8),(13.2,1.7),(8.4,1.7),(8.4,4.9),(11.7,4.5),(14.5,4.5),(5.3,8.8)]
for i,(x,y) in enumerate(lamp_pts):
    cx,cy=C(x,y); a=19+i*0.35
    L.append(f"{nm('lamp')} = sphere(0.13*r({a:.2f},{a+0.6:.2f}),at=({cx:.2f},{cy:.2f},2.65)) | mat(color=(1,1,1),emissive=(1,0.9,0.72),emission=7)")
    L.append(f'light("point",at=({cx:.2f},{cy:.2f},2.55),power=keys(t+t0,[(0,0),({a:.2f},0),({a+0.6:.2f},55),(30,55)]),color=(1,0.9,0.72))')
# smart simulation: pulses along water (blue), power (yellow), heating (red)
def pulse(pts,col,off):
    ks=[]
    for i,(x,y,z) in enumerate(pts):
        ks.append(f"({23+off+i*0.9:.2f},({x-8:.2f},{y-5:.2f},{z:.2f}))")
    L.append(f"{nm('pulse')} = sphere(0.09*r(23,23.4),at=keys(t+t0,[{','.join(ks)}])) | mat(color={col},emissive={col},emission=9)")
pulse([(5.3,9.8,0.35),(5.3,8.6,0.35),(11.7,8.6,0.35),(11.7,4.6,0.35)],(0.2,0.5,1),0)
pulse([(0.3,2.6,2.75),(8.4,2.6,2.75),(8.4,8.8,2.75),(15.7,8.8,2.75)],(1,0.85,0.2),0.3)
pulse([(1,1,0.12),(5.5,1,0.12),(5.5,4.5,0.12),(11,4.5,0.12),(15,8,0.12)],(1,0.3,0.15),0.6)
# acceptance: green check spheres rise 27-29 in each room
for name,x0,y0,x1,y1,c in rooms:
    cx,cy=C((x0+x1)/2,(y0+y1)/2)
    L.append(f"{nm('ok')} = sphere(0.16*r(27,28.5),at=({cx:.2f},{cy:.2f},2.2)) | mat(color=(0.15,0.85,0.3),emissive=(0.15,0.85,0.3),emission=6)")
L.append("world(strength=0.35)")
L.append("camera(keys(t+t0,[(0,(0,-15,18)),(5,(-13,-11,15)),(10,(13,-11,15)),(15,(0,-14,17)),(20,(-11,-10,13)),(25,(11,-10,13)),(30,(0,-13,15))]),(0,0,0.6),fov=42)")
L.append("render(size=(640,360),spp=16,frames=360,fps=12)")
open("home160.pipe","w").write("\n".join(L)+"\n")
print("pipe lines",len(L))
