import json, numpy as np
from PIL import Image
d=json.load(open('views/views_aligned.json')); views=d['views']; center=np.array(d['center'])
masks=[np.array(Image.open('views/'+v['mask']))>45 for v in views]
cell=0.0025
xs=np.arange(-0.20,0.181,cell); ys=np.arange(-0.18,0.121,cell); zs=np.arange(-0.24,0.161,cell)
X,Y,Z=np.meshgrid(xs,ys,zs,indexing='ij')
P=np.stack([X.ravel(),Y.ravel(),Z.ravel()],1)-center
inside=np.ones(len(P),bool)
for i,v in enumerate(views):
    if v['holdout']: continue
    a=np.radians(-v['yaw']); b=np.radians(v['pitch'])
    ca,sa,cb,sb=np.cos(a),np.sin(a),np.cos(b),np.sin(b)
    x1=ca*P[:,0]-sa*P[:,1]; y1=sa*P[:,0]+ca*P[:,1]
    z2=sb*y1+cb*P[:,2]
    oh=0.44*v['scale']
    u=(x1+v['tx'])/oh*256+128; w=128-(z2+v['ty'])/oh*256
    ui=np.clip(u.astype(int),0,255); wi=np.clip(w.astype(int),0,255)
    inside &= masks[i][wi,ui] & (u>=0)&(u<256)&(w>=0)&(w<256)
    print(i,inside.sum())
occ=inside.reshape(len(xs),len(ys),len(zs))
from scipy import ndimage
lab,n=ndimage.label(occ); sizes=ndimage.sum(occ,lab,range(1,n+1)); occ=lab==(1+np.argmax(sizes))
print('kept',occ.sum(),'components',n)
np.save('hull_al.npy',occ)
# surface obj
verts={}; faces=[]
def vid(p):
    if p not in verts: verts[p]=len(verts)+1
    return verts[p]
dirs=[((1,0,0),[(1,0,0),(1,1,0),(1,1,1),(1,0,1)]),((-1,0,0),[(0,0,0),(0,0,1),(0,1,1),(0,1,0)]),
((0,1,0),[(0,1,0),(0,1,1),(1,1,1),(1,1,0)]),((0,-1,0),[(0,0,0),(1,0,0),(1,0,1),(0,0,1)]),
((0,0,1),[(0,0,1),(1,0,1),(1,1,1),(0,1,1)]),((0,0,-1),[(0,0,0),(0,1,0),(1,1,0),(1,0,0)])]
idx=np.argwhere(occ); occset=set(map(tuple,idx.tolist()))
for i,j,k in idx:
    for dd,corners in dirs:
        if (i+dd[0],j+dd[1],k+dd[2]) not in occset:
            faces.append([vid((round(xs[i]+(a-0.5)*cell,6),round(ys[j]+(b-0.5)*cell,6),round(zs[k]+(c-0.5)*cell,6))) for a,b,c in corners])
with open('hull_al.obj','w') as fo:
    for p in sorted(verts,key=verts.get): fo.write(f"v {p[0]} {p[1]} {p[2]}\n")
    for f in faces: fo.write(f"f {f[0]} {f[1]} {f[2]} {f[3]}\n")
print('verts',len(verts),'faces',len(faces))
