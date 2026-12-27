#!/usr/bin/env python3
"""SA/SLA intro animation made WITH the Blender plugin (bob).

Pipeline (honest label): every visual frame is a flat vector-like
scene in the plugin's .pipe language (thin boxes/cylinders +
text3d latin labels), rendered by ./bob --fast (CPU rasteriser)
to Y4M at 640x360 12fps. Chinese captions are burned afterwards
with ffmpeg drawtext (plugin text3d has no CJK glyphs yet);
ffmpeg also concats the six 5s scenes and encodes MP4/GIF.
No PIL drawing.
"""
import os, subprocess, sys
HERE = os.path.dirname(os.path.abspath(__file__))
PLUGIN = os.path.abspath(os.path.join(HERE, "..", ".."))
BOB = os.path.join(PLUGIN, "bob")
WORK = os.path.join(HERE, "sa_sla_intro_work")
os.makedirs(WORK, exist_ok=True)

HEAD = """
world(strength=0.65)
light("sun",dir=(0,1,-0.15),power=3)
camera((0,-22,0.3),(0,0,0.3),fov=24)
render(size=(640,360),frames=60,fps=12,spp=4)
bg = box(18,0.1,10,at=(0,0.3,0)) | mat(color=(0.07,0.09,0.17),roughness=1)
ground = box(18,0.1,0.12,at=(0,0.2,-2.35)) | mat(color=(0.25,0.8,0.9),roughness=1)
"""
def card(name,x,z,w,h,col,lab=None,ls=0.42,slide=0):
    s=f'{name} = box({w},0.1,{h},at=({x},0,{z})) | move({slide}*(1-ease(min(t/0.8,1),"out")),0,0) | mat(color={col},roughness=1)\n'
    if lab:
        s+=f'{name}_t = text3d("{lab}",size={ls},depth=0.04) | rot(90,0,0) | move({x}+{slide}*(1-ease(min(t/0.8,1),"out")),-0.15,{z}) | mat(color=(1,1,1),roughness=1)\n'
    return s
def ball(name,x,z,r,col,expr="0,0,0"):
    return f'{name} = sphere({r},at=({x},-0.2,{z})) | move({expr}) | mat(color={col},roughness=0.6)\n'
def title(txt,col="(0.4,0.9,1)"):
    return f'title = text3d("{txt}",size=0.75,depth=0.04) | rot(90,0,0) | move(0,-0.15,2.55) | mat(color={col},roughness=1)\n'

scenes=[]
# 1 SA ownership
s=HEAD+title("SA")
s+=card("r0",-3.6,0.4,2.2,1.5,"(0.15,0.55,0.85)","r0",0.55,-3)
s+=card("r1",0,0.4,2.2,1.5,"(0.9,0.55,0.15)","r1",0.55,0)
s+=card("r2",3.6,0.4,2.2,1.5,"(0.3,0.75,0.4)","!r2",0.55,3)
s+=ball("tok",-3.6,1.65,0.32,"(1,0.85,0.25)","keys(t,[(0,(0,0,0)),(1.6,(3.6,0,0.25)),(3.0,(7.2,0,0)),(4.2,(7.2,0,1.2))])")
s+=card("own",-3.6,-1.35,2.4,0.8,"(0.2,0.25,0.45)","OWN",0.4)
s+=card("mov",0,-1.35,2.4,0.8,"(0.2,0.25,0.45)","MOVE",0.4)
s+=card("rel",3.6,-1.35,2.4,0.8,"(0.55,0.2,0.3)","RELEASE",0.36)
scenes.append(s)
# 2 SLA -> SA -> backends
s=HEAD+title("SLA - SA")
s+=card("sla",-4.6,0.5,2.6,1.7,"(0.55,0.3,0.85)","SLA",0.6,-3)
s+=card("sa",-0.6,0.5,2.4,1.7,"(0.15,0.55,0.85)","SA",0.6,0)
for i,(lab,col,z) in enumerate([("ASM","(0.9,0.4,0.3)",1.75),("JS","(0.95,0.75,0.2)",0.65),("WASM","(0.3,0.75,0.4)",-0.45),("C","(0.3,0.6,0.95)",-1.55)]):
    s+=card(f"b{i}",3.9,z,2.6,0.85,col,lab,0.42,3)
s+=ball("flow",-3.1,0.5,0.26,"(1,0.85,0.25)","keys(t,[(0,(0,0,0)),(1.5,(2.5,0,0)),(2.2,(2.5,0,0)),(3.8,(6.2,0,1.1))])")
s+=ball("flow2",-3.1,0.5,0.2,"(0.5,0.95,1)","keys(t,[(0.7,(0,0,0)),(2.2,(2.5,0,0)),(3.0,(2.5,0,0)),(4.5,(6.2,0,-1.9))])")
scenes.append(s)
# 3 goroutine chan select
s=HEAD+title("CHAN SELECT")
for i,z in enumerate([1.5,0.3,-0.9]):
    s+=f'w{i} = cyl(0.62,0.12,axis=y,at=(-4.4,0,{z})) | move(0,0,0.12*sin(6*t+{i*2})) | mat(color=(0.2,0.7,0.9),roughness=1)\n'
    s+=f'w{i}_t = text3d("GO",size=0.4,depth=0.04) | rot(90,0,0) | move(-4.4,-0.15,{z}+0.12*sin(6*t+{i*2})) | mat(color=(1,1,1),roughness=1)\n'
s+=card("chan",0,0.3,3.4,0.9,"(0.9,0.55,0.15)","CHAN",0.5)
s+=card("sel",4.3,0.3,2.8,1.6,"(0.55,0.3,0.85)","SELECT",0.45,3)
for i,z in enumerate([1.5,0.3,-0.9]):
    s+=ball(f"m{i}",-3.5,z,0.2,"(1,0.85,0.25)",f"keys(t,[( {i*0.9},(0,0,0)),({1.6+i*0.9},(3.5,0,{0.3-z})),({2.6+i*0.9},(7.4,0,{0.3-z}))])")
scenes.append(s)
# 4 compile speed
s=HEAD+title("FAST COMPILE")
s+=f'clock = cyl(1.25,0.12,axis=y,at=(-3.4,0,0.4)) | mat(color=(0.95,0.95,0.95),roughness=1)\n'
s+=f'hand = box(0.14,0.1,1.0,at=(0,0,0.45)) | rot(0,-360*t/2,0,origin=(0,0,0)) | move(-3.4,-0.15,0.4) | mat(color=(0.9,0.3,0.25),roughness=1)\n'
s+=card("ms",1.8,1.15,4.6,1.5,"(0.15,0.55,0.85)","MS LEVEL",0.55,3)
s+=f'barbg = box(5.2,0.1,0.55,at=(1.8,0,-0.6)) | mat(color=(0.2,0.25,0.45),roughness=1)\n'
s+=f'bar = box(5.2,0.12,0.55,at=(0,0,0)) | scale(0.001+min(t/1.2,1),1,1) | move(-0.8+2.6*min(t/1.2,1),-0.05,-0.6) | mat(color=(0.3,0.85,0.45),roughness=1)\n'
s+=card("goal",1.8,-1.6,4.6,0.8,"(0.2,0.25,0.45)","GOAL: FAST",0.4)
scenes.append(s)
# 5 contract capability
s=HEAD+title("CONTRACT")
s+=card("cap",-2.6,0.5,5.2,1.7,"(0.55,0.3,0.85)","CAPABILITY",0.5,-3)
s+=card("req",-2.6,-1.25,5.2,0.9,"(0.2,0.25,0.45)","REQUIRES/ENSURES",0.32)
for i,z in enumerate([1.35,0.35,-0.65]):
    s+=f'chk{i} = box(0.75,0.1,0.2) | rot(0,35,0) | scale(0.001+min(max(t-{0.8+i*0.9},0),0.3)/0.3,1,1) | move(3.2,0,{z}) | mat(color=(0.3,0.85,0.45),roughness=1)\n'
    s+=f'chk{i}b = box(0.45,0.1,0.2) | rot(0,-35,0) | scale(0.001+min(max(t-{0.8+i*0.9},0),0.3)/0.3,1,1) | move(2.85,0,{z}-0.16) | mat(color=(0.3,0.85,0.45),roughness=1)\n'
s+=card("proof",3.4,-1.55,3.0,0.8,"(0.9,0.55,0.15)","PROVED",0.42,3)
scenes.append(s)
# 6 five backends
s=HEAD+title("5 BACKENDS")
data=[("BEAR","ASM","(0.9,0.4,0.3)"),("RUILI","C","(0.3,0.6,0.95)"),("TRAIN","WASM","(0.3,0.75,0.4)"),("SUNNY","JS","(0.95,0.75,0.2)"),("CAT","SLA","(0.55,0.3,0.85)")]
for i,(who,lab,col) in enumerate(data):
    x=-5.2+i*2.6
    s+=card(f"p{i}",x,0.75,2.3,1.5,col,lab,0.5,0)
    s+=card(f"q{i}",x,-0.85,2.3,0.85,"(0.2,0.25,0.45)",who,0.34)
    s+=ball(f"d{i}",x,1.95,0.18,"(1,0.85,0.25)",f"0,0,0.18*abs(sin(5*t+{i}))")
s+=card("wip",0,-1.95,5.4,0.65,"(0.2,0.25,0.45)","IN PROGRESS",0.36)
scenes.append(s)

captions=[
 "SA：安全汇编 · 所有权在寄存器 · ! 显式释放",
 "SLA 高级语言 → SA → asm / js / wasm / C 后端",
 "协程 · chan 通道 · select 多路等待",
 "编译速度：毫秒级目标，快",
 "契约：@capability 能力声明，写了就要证明",
 "五路推进中：BEAR asm · ruili C · 小火车 wasm · Sunny js · 小猫 SLA",
]
font="/usr/share/fonts/opentype/noto/NotoSansCJK-Bold.ttc"
parts=[]
for i,(sc,cap) in enumerate(zip(scenes,captions)):
    pipe=os.path.join(WORK,f"scene{i+1}.pipe"); y4m=os.path.join(WORK,f"scene{i+1}.y4m")
    open(pipe,"w").write(sc)
    r=None
    if os.path.exists(y4m) and i!=4:
        print(i+1,"cached",y4m)
    else:
        r=subprocess.run([BOB,"eval","--fast","--size","640x360","--frames","60","--fps","12","--render",y4m,pipe],cwd=PLUGIN,capture_output=True,text=True)
    print(i+1,r.stdout if r else "")
    if False: print(i+1,r.stdout.strip().splitlines()[-1] if r.stdout.strip() else r.stderr[-300:])
    if r and r.returncode: print(r.stdout[-500:],r.stderr[-500:]); sys.exit(r.returncode)
    capf=os.path.join(WORK,f"cap{i+1}.txt"); open(capf,"w").write(cap)
    mp4=os.path.join(WORK,f"part{i+1}.mp4"); parts.append(mp4)
    vf=(f"drawtext=fontfile={font}:textfile={capf}:fontsize=19:fontcolor=white:"
        "borderw=2:bordercolor=black:x=(w-text_w)/2:y=h-42:box=1:boxcolor=black@0.45:boxborderw=8")
    r=subprocess.run(["ffmpeg","-y","-i",y4m,"-vf",vf,"-r","12","-c:v","libx264","-pix_fmt","yuv420p","-crf","20",mp4],capture_output=True,text=True)
    if r.returncode: print(r.stderr[-2000:]); sys.exit(1)
lst=os.path.join(WORK,"list.txt"); open(lst,"w").write("".join(f"file '{p}'\n" for p in parts))
out_mp4=os.path.join(HERE,"sa_sla_intro.mp4"); out_gif=os.path.join(HERE,"sa_sla_intro.gif")
subprocess.run(["ffmpeg","-y","-f","concat","-safe","0","-i",lst,"-c","copy",out_mp4],check=True,capture_output=True)
subprocess.run(["ffmpeg","-y","-i",out_mp4,"-vf","fps=12,scale=640:360:flags=lanczos,split[a][b];[a]palettegen=max_colors=128[p];[b][p]paletteuse=dither=bayer",out_gif],check=True,capture_output=True)
for f in (out_mp4,out_gif):
    print(f,os.path.getsize(f))
