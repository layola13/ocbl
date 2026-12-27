#!/usr/bin/env python3
# Kujiale-gap docs for home160: drawings set + BOM/quote + cabinet cutlist + tile layout.
import csv, math
import home160_constraints as HC
ST,REP=HC.report()
from PIL import Image, ImageDraw, ImageFont
F="/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc"
f1=ImageFont.truetype(F,34); f2=ImageFont.truetype(F,24); f3=ImageFont.truetype(F,20)
rooms=[("客厅",0,0,6.4,5.2),("餐厅",0,5.2,4.2,7.6),("厨房",0,7.6,4.2,10),("玄关",4.2,5.2,6.4,7.6),
("卫生间",4.2,7.6,6.4,10),("主卧",10.4,5.6,16,10),("次卧",10.4,0,16,3.4),("儿童房",6.4,0,10.4,3.4),
("书房",6.4,3.4,10.4,6.4),("主卫",10.4,3.4,13.0,5.6),("阳台",13.0,3.4,16,5.6),("走廊",6.4,6.4,10.4,10)]
S=80; ox,oy=110,90
def base(title):
    img=Image.new("RGB",(16*S+220,10*S+200),"white"); d=ImageDraw.Draw(img)
    d.text((ox,28),title,fill=(0,0,0),font=f1)
    for n,x0,y0,x1,y1 in rooms:
        a=(ox+x0*S,oy+(10-y1)*S); b=(ox+x1*S,oy+(10-y0)*S)
        d.rectangle([a,b],outline=(50,50,50),width=4)
        d.text(((a[0]+b[0])/2,(a[1]+b[1])/2),n,fill=(120,120,120),font=f3,anchor="mm")
    return img,d
def P(x,y): return (ox+x*S,oy+(10-y)*S)
# water/electric drawing (round28 solved routes)
img,d=base(f"水电图 极速约束{REP['before_total']}->{REP['after_total']} 给水蓝 排水灰 强电黄(竖线桥架z2.84) 地暖红细 插座贴墙红框")
for hx0,hy0,hx1,hy1,hz in ST["heating"]:
    d.line([P(hx0,hy0),P(hx1,hy1)],fill=(240,170,160),width=1)
RC={"water":(30,100,220),"drain":(120,120,120),"electric":(230,180,30)}
for sys_,rad,pts in ST["routes"]:
    d.line([P(x,y) for x,y,z in pts],fill=RC[sys_],width=5 if sys_!="electric" else 3)
    mx,my=pts[len(pts)//2][0],pts[len(pts)//2][1]
    d.text(P(mx,my),f"z{pts[0][2]:.2f}",fill=RC[sys_],font=f3)
for bx,by in ST["bridges"]:
    a=P(bx,by); d.line([a[0]-8,a[1]-8,a[0]+8,a[1]+8],fill=(240,120,20),width=3)
    d.line([a[0]-8,a[1]+8,a[0]+8,a[1]-8],fill=(240,120,20),width=3)
for sock in ST["sockets"]:
    a=P(sock[0],sock[1]); d.rectangle([a[0]-9,a[1]-9,a[0]+9,a[1]+9],outline=(220,60,40),width=3)
    d.text((a[0]+12,a[1]-10),f"插座H{int(sock[3]*1000)}",fill=(220,60,40),font=f3)
img.save("home160_water_electric.png")
# ceiling drawing:造型/灯槽/检修口
img,d=base("吊顶图 造型边框 灯槽黄 检修口红 筒灯点位")
for n,x0,y0,x1,y1 in rooms:
    a=P(x0+0.35,y1-0.35); b=P(x1-0.35,y0+0.35)
    d.rectangle([a,b],outline=(150,110,60),width=3)
    d.rectangle([a[0]+14,a[1]+14,b[0]-14,b[1]-14],outline=(240,200,60),width=5)
    for fx in (0.25,0.75):
        for fy in (0.25,0.75):
            cx,cy=a[0]+(b[0]-a[0])*fx,a[1]+(b[1]-a[1])*fy
            d.ellipse([cx-7,cy-7,cx+7,cy+7],fill=(240,200,60))
for x,y in [(5.3,8.8),(11.7,4.5),(2.1,8.8)]:
    a=P(x,y); d.rectangle([a[0]-22,a[1]-22,a[0]+22,a[1]+22],outline=(220,40,40),width=4)
    d.text((a[0]+26,a[1]-10),"检修口",fill=(220,40,40),font=f3)
img.save("home160_ceiling.png")
# paving drawing: tile grid wet rooms, wood planks dry
img,d=base("铺装图 湿区瓷砖600x600 干区木地板 起铺点红 对缝线")
for n,x0,y0,x1,y1 in rooms:
    wet=n in ("厨房","卫生间","主卫","阳台")
    step=0.6 if wet else 1.2
    x=x0
    while x<x1: d.line([P(x,y0),P(x,y1)],fill=(170,170,170),width=1); x+=step
    y=y0
    while y<y1: d.line([P(x0,y),P(x1,y)],fill=(170,170,170),width=1); y+=(0.6 if wet else 0.19)
    a=P(x0+0.1,y0+0.1); d.ellipse([a[0]-8,a[1]-8,a[0]+8,a[1]+8],fill=(220,40,40))
img.save("home160_paving.png")
# elevation + section
img=Image.new("RGB",(1500,900),"white"); d=ImageDraw.Draw(img)
d.text((60,30),"立面图 客厅电视墙 / 剖面图 A-A 层高3000 吊顶净高2650(厨卫2400) 地暖+找平80",fill=(0,0,0),font=f1)
d.rectangle([80,150,1420,560],outline=(50,50,50),width=5)
d.rectangle([480,240,1020,470],fill=(30,30,35))  # TV
d.rectangle([380,500,1120,545],fill=(140,105,70)) # cabinet
for x in (200,1300): d.rectangle([x,200,x+70,500],fill=(240,220,170))
d.text((750,580),"电视墙 6400 插座H300 开关H1300 灯槽净高H2650",fill=(0,0,0),font=f2,anchor="ma")
# section layers
layers=[("楼板",0,(160,160,160)),("保温+地暖盘管",18,(240,140,120)),("找平层",38,(200,190,170)),
("地板/瓷砖",52,(170,135,95)),("吊顶龙骨+石膏板",300,(220,220,215)),("灯槽",282,(250,220,120))]
for name,yy,col in layers:
    y=820-yy; d.rectangle([80,y-14,1420,y],fill=col,outline=(90,90,90))
    d.text((1430,y-14),name,fill=(0,0,0),font=f3)
img.save("home160_elevation_section.png")

# ---- BOM + quote ----
items=[ # name,unit,qty,price,loss%
 ("墙面乳胶漆","㎡",286,38,5),("防水涂料","㎡",42,65,8),("瓷砖600x600","㎡",38.5,118,10),
 ("木地板","㎡",104,185,6),("石膏板吊顶","㎡",96,95,7),("地暖盘管+分水器","㎡",132,142,3),
 ("PPR给水管","m",86,28,5),("PVC排水管","m",54,32,5),("电线BV2.5","m",620,4.2,5),
 ("开关插座","个",68,36,2),("筒灯/灯带","套",46,88,2),("定制衣柜","㎡",18.6,1280,0),
 ("橱柜","延米",6.4,1850,0),("防盗门","樘",1,3280,0),("室内门","樘",5,1680,0),
 ("断桥铝窗","㎡",24.8,720,0),("卫浴洁具","套",2,6800,0),("厨房电器","套",1,15800,0),
]
labor=[("水电人工","㎡",160,118),("泥瓦人工","㎡",160,132),("木工人工","㎡",160,96),
("油漆人工","㎡",160,58),("安装人工","项",1,8600)]
rows=[]; total=0
for n,u,q,p,loss in items:
    amt=q*p*(1+loss/100); total+=amt; rows.append([n,u,q,p,f"{loss}%",round(amt)])
for n,u,q,p in labor:
    amt=q*p; total+=amt; rows.append([n,u,q,p,"-",round(amt)])
with open("home160_bom.csv","w",newline="") as fh:
    w=csv.writer(fh); w.writerow(["项目","单位","数量","单价元","损耗","金额元"]); w.writerows(rows)
    w.writerow(["总价","","","","",round(total)])
with open("home160_bom.md","w") as fh:
    fh.write("# 160㎡装修物料清单 BOM + 报价\n\n|项目|单位|数量|单价|损耗|金额|\n|---|---|---|---|---|---|\n")
    for r in rows: fh.write("|"+"|".join(map(str,r))+"|\n")
    fh.write(f"\n**总价 ¥{total:,.0f}（约 ¥{total/160:,.0f}/㎡，含人工损耗）**\n")
# cabinet cutlist: wardrobe 2.4x2.3 + kitchen 6.4m, hardware pricing
cuts=[("衣柜侧板",2300,600,4),("衣柜顶底板",1164,600,4),("衣柜层板",1164,550,8),
("衣柜门板",2280,596,4),("橱柜地柜侧板",720,560,9),("橱柜门板",700,396,16),("橱柜台面",3200,600,2)]
hw=[("铰链",36,18),("抽屉滑轨",12,65),("拉手",24,22),("衣通",4,45),("拉篮",2,380)]
with open("home160_cabinet_cutlist.md","w") as fh:
    fh.write("# 定制衣柜/橱柜开料单（18mm板）\n\n|板件|长mm|宽mm|数量|\n|---|---|---|---|\n")
    area=0
    for n,l,w,q in cuts:
        fh.write(f"|{n}|{l}|{w}|{q}|\n"); area+=l*w*q/1e6
    fh.write(f"\n板材净面积 {area:.2f}㎡，按1220x2440整板利用率82%需 {math.ceil(area/2.977/0.82)} 张。\n\n五金：\n")
    ht=0
    for n,q,p in hw: fh.write(f"- {n} x{q} @¥{p} = ¥{q*p}\n"); ht+=q*p
    fh.write(f"\n五金合计 ¥{ht}\n")
# tile layout calc
with open("home160_tile.md","w") as fh:
    fh.write("# 瓷砖铺贴排版\n\n规格600x600，湿区起铺点门口对缝，整砖优先、边砖≥1/3砖。\n\n")
    for n,x0,y0,x1,y1 in rooms:
        if n in ("厨房","卫生间","主卫","阳台"):
            a=(x1-x0)*(y1-y0); cnt=math.ceil(a/0.36*1.10)
            fh.write(f"- {n} {a:.1f}㎡ 需砖 {cnt} 片（含10%损耗）\n")
print("docs ok total",round(total))
