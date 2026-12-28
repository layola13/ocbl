import json, numpy as np
from PIL import Image
d=json.load(open('views/views.json')); views=d['views']; center=np.array(d['center'])
masks=[np.array(Image.open('views/'+v['mask']))>45 for v in views]
cell=0.003
xs=np.arange(-0.20,0.181,cell); ys=np.arange(-0.18,0.121,cell); zs=np.arange(-0.24,0.161,cell)
X,Y,Z=np.meshgrid(xs,ys,zs,indexing='ij')
P=np.stack([X.ravel(),Y.ravel(),Z.ravel()],1)-center
def proj(P,v,sy,sp):
    yaw=np.radians(sy*v['yaw']); pitch=np.radians(sp*v['pitch'])
    cy,syy=np.cos(yaw),np.sin(yaw)
    x=P[:,0]*cy-P[:,1]*syy; y=P[:,0]*syy+P[:,1]*cy; z=P[:,2]
    cp,spp=np.cos(pitch),np.sin(pitch)
    z2=z*cp-y*spp
    u=(x/0.44+0.5)*256; w=(0.5-z2/0.44)*256
    return u,w
for sy in (1,-1):
  for sp in (1,-1):
    inside=np.ones(len(P),bool)
    for i,v in enumerate(views):
        if v['holdout']: continue
        u,w=proj(P,v,sy,sp)
        ui=np.clip(u.astype(int),0,255); wi=np.clip(w.astype(int),0,255)
        inside &= masks[i][wi,ui] & (u>=0)&(u<256)&(w>=0)&(w<256)
    print(sy,sp,inside.sum())
    if sy==1 and sp==1: best=inside
# choose sign by count closest to expected ~385k at 3mm? print only; save all
np.save('hull_P.npy',P); 
for sy in (1,-1):
  for sp in (1,-1):
    inside=np.ones(len(P),bool)
    for i,v in enumerate(views):
        if v['holdout']: continue
        u,w=proj(P,v,sy,sp)
        ui=np.clip(u.astype(int),0,255); wi=np.clip(w.astype(int),0,255)
        inside &= masks[i][wi,ui] & (u>=0)&(u<256)&(w>=0)&(w<256)
    np.save(f'hull_{sy}_{sp}.npy',inside.reshape(len(xs),len(ys),len(zs)))
print('grid',len(xs),len(ys),len(zs))
