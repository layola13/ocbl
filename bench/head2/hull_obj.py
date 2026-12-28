import numpy as np
occ=np.load('hull_-1_1.npy'); cell=0.003
xs=np.arange(-0.20,0.181,cell); ys=np.arange(-0.18,0.121,cell); zs=np.arange(-0.24,0.161,cell)
# keep largest component via simple flood? use scipy if avail
try:
    from scipy import ndimage
    lab,n=ndimage.label(occ); sizes=ndimage.sum(occ,lab,range(1,n+1)); occ=lab==(1+np.argmax(sizes)); print('components',n,'kept',occ.sum())
except Exception as e: print(e)
verts={}; faces=[]
def vid(p):
    if p not in verts: verts[p]=len(verts)+1
    return verts[p]
dirs=[((1,0,0),[(1,0,0),(1,1,0),(1,1,1),(1,0,1)]),((-1,0,0),[(0,0,0),(0,0,1),(0,1,1),(0,1,0)]),
((0,1,0),[(0,1,0),(0,1,1),(1,1,1),(1,1,0)]),((0,-1,0),[(0,0,0),(1,0,0),(1,0,1),(0,0,1)]),
((0,0,1),[(0,0,1),(1,0,1),(1,1,1),(0,1,1)]),((0,0,-1),[(0,0,0),(0,1,0),(1,1,0),(1,0,0)])]
idx=np.argwhere(occ)
occset=set(map(tuple,idx.tolist()))
for i,j,k in idx:
    for d,corners in dirs:
        if (i+d[0],j+d[1],k+d[2]) not in occset:
            f=[]
            for a,b,c in corners:
                p=(round(xs[i]+(a-0.5)*cell,6),round(ys[j]+(b-0.5)*cell,6),round(zs[k]+(c-0.5)*cell,6))
                f.append(vid(p))
            faces.append(f)
with open('hull.obj','w') as fo:
    for p in sorted(verts,key=verts.get): fo.write(f"v {p[0]} {p[1]} {p[2]}\n")
    for f in faces: fo.write(f"f {f[0]} {f[1]} {f[2]} {f[3]}\n")
print('verts',len(verts),'faces',len(faces))
