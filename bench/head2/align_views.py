import json, numpy as np
from PIL import Image
verts=[]
for line in open('iter11.obj'):
    if line.startswith('v '): verts.append([float(x) for x in line.split()[1:4]])
V=np.array(verts); print('verts',len(V))
d=json.load(open('views/views.json')); views=d['views']; center=np.array(d['center'])
masks=[np.array(Image.open('views/'+v['mask']))>45 for v in views]
def raster(V,v,sy,sp,dyaw=0,dpitch=0,tx=0,ty=0,scale=1):
    P=V-center
    yaw=np.radians(sy*(v['yaw']+dyaw)); pitch=np.radians(sp*(v['pitch']+dpitch))
    cy,syy=np.cos(yaw),np.sin(yaw)
    x=P[:,0]*cy-P[:,1]*syy; y=P[:,0]*syy+P[:,1]*cy; z=P[:,2]
    cp,spp=np.cos(pitch),np.sin(pitch)
    z2=z*cp-y*spp
    u=(x*scale/0.44+0.5)*256+tx; w=(0.5-z2*scale/0.44)*256+ty
    img=np.zeros((256,256),bool)
    ui=np.clip(u.astype(int),0,255); wi=np.clip(w.astype(int),0,255)
    ok=(u>=0)&(u<256)&(w>=0)&(w<256)
    img[wi[ok],ui[ok]]=True
    # dilate 3x3 twice (vertex splat)
    for _ in range(2):
        img=img|np.roll(img,1,0)|np.roll(img,-1,0)|np.roll(img,1,1)|np.roll(img,-1,1)
    return img
for sy in (1,-1):
  for sp in (1,-1):
    ious=[]
    for i,v in enumerate(views):
        img=raster(V,v,sy,sp); m=masks[i]
        ious.append((img&m).sum()/(img|m).sum())
    print(sy,sp,np.mean(ious),np.round(ious,3))

# per-view coordinate descent, sy=-1 sp=+1
def iou(i,dyaw,dpitch,tx,ty,scale):
    img=raster(V,views[i],-1,1,dyaw,dpitch,tx,ty,scale); m=masks[i]
    return (img&m).sum()/(img|m).sum()
out=[]
for i in range(16):
    p=np.array([0.,0.,0.,0.,1.]); best=iou(i,*p)
    steps=np.array([4.,2.,4.,4.,0.02])
    for rnd in range(6):
        for k in range(5):
            for s in (1,-1):
                q=p.copy(); q[k]+=s*steps[k] if k<4 else s*steps[k]
                val=iou(i,*q)
                if val>best: best,p=val,q
        steps*=0.5
    print(i,'iou',round(float(best),4),'dyaw dpitch tx ty scale',np.round(p,4))
    v=dict(views[i]); v['yaw']+=float(p[0]); v['pitch']+=float(p[1])
    v['tx']=float(p[2])/256*0.44; v['ty']=-float(p[3])/256*0.44; v['scale']=float(p[4])
    out.append(v)
json.dump({"ortho_h":0.44,"center":d['center'],"views":out},open('views/views_aligned.json','w'))
print('aligned written')
