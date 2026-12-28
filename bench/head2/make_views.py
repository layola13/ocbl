from PIL import Image
import json, os
src='/home/hatch/workspace/ocbl-submit/demos/head/1000042428_0_bd3x.jpg'
im=Image.open(src).convert('L')
yaw_old=[0,40,72,148,180,-148,-90,-40,0,40,80,150,180,-150,-82,-40]
pitch=[11,11,11,11,0,0,0,0,-10,-10,-10,-10,-9,-9,-9,-9]
hold={2,7,13}
views=[]
for i in range(16):
    r,c=divmod(i,4)
    cell=im.crop((c*256,r*256,c*256+256,r*256+256))
    px=list(cell.getdata())
    mask=[1 if p>45 else 0 for p in px]
    # 3x3 closing
    dil=[0]*65536
    for y in range(256):
        for x in range(256):
            if mask[y*256+x]:
                for dy in(-1,0,1):
                    for dx in(-1,0,1):
                        xx,yy=x+dx,y+dy
                        if 0<=xx<256 and 0<=yy<256: dil[yy*256+xx]=1
    out=bytearray(65536)
    for y in range(256):
        for x in range(256):
            ok=1
            for dy in(-1,0,1):
                for dx in(-1,0,1):
                    xx,yy=min(255,max(0,x+dx)),min(255,max(0,y+dy))
                    if not dil[yy*256+xx]: ok=0
            # gray inside mask for shade, 0 outside
            out[y*256+x]=px[y*256+x] if ok else 0
    with open(f'views/m{i}.pgm','wb') as f:
        f.write(b'P5\n256 256\n255\n'); f.write(bytes(out))
    views.append({"yaw":-yaw_old[i],"pitch":pitch[i],"scale":1,"tx":0,"ty":0,"mask":f"m{i}.pgm","holdout":i in hold})
json.dump({"ortho_h":0.44,"center":[0,0,-0.01],"views":views},open('views/views.json','w'))
print('views done', [sum(1 for p in Image.open(f'views/m{i}.pgm').getdata() if p>45) for i in range(16)])
