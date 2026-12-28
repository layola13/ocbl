import numpy as np, sys
from PIL import Image, ImageDraw
verts=[]; faces=[]
for l in open(sys.argv[1]):
    if l.startswith('v '): verts.append([float(x) for x in l.split()[1:4]])
    elif l.startswith('f '):
        idx=[int(x.split('/')[0])-1 for x in l.split()[1:]]
        for i in range(1,len(idx)-1): faces.append([idx[0],idx[i],idx[i+1]])
V=np.array(verts); F=np.array(faces)
def render(yaw, W=480,H=600, centre=None, scale=None):
    c=np.cos(yaw); s=np.sin(yaw)
    R=np.array([[c,-s,0],[s,c,0],[0,0,1.]])
    P=V@R.T
    if centre is None: centre=np.array([0,0,-0.02])
    if scale is None: scale=H/0.55
    xy=np.stack([(P[:,0]-centre[0])*scale+W/2, H/2-(P[:,2]-centre[2])*scale],1)
    depth=P[:,1]
    tri=P[F]
    n=np.cross(tri[:,1]-tri[:,0],tri[:,2]-tri[:,0])
    ln=np.linalg.norm(n,axis=1,keepdims=True); n=n/np.maximum(ln,1e-12)
    light=np.array([-0.4,-0.8,0.45]); light/=np.linalg.norm(light)
    # view dir in rotated frame is -y front; flip normals facing away
    shade=np.clip(np.abs(n@light),0,1)
    img=np.zeros((H,W,3),dtype=np.float32)+18
    zbuf=np.full((H,W),1e9)
    order=np.argsort(-depth[F].mean(1))
    for fi in order:
        pts=xy[F[fi]]; d=depth[F[fi]].mean()
        x0,x1=int(max(0,pts[:,0].min())),int(min(W-1,pts[:,0].max()+1))
        y0,y1=int(max(0,pts[:,1].min())),int(min(H-1,pts[:,1].max()+1))
        if x1<x0 or y1<y0: continue
        xs,ys=np.meshgrid(np.arange(x0,x1+1),np.arange(y0,y1+1))
        (ax,ay),(bx,by),(cx,cy)=pts
        den=(by-cy)*(ax-cx)+(cx-bx)*(ay-cy)
        if abs(den)<1e-9: continue
        w0=((by-cy)*(xs-cx)+(cx-bx)*(ys-cy))/den
        w1=((cy-ay)*(xs-cx)+(ax-cx)*(ys-cy))/den
        w2=1-w0-w1
        m=(w0>=0)&(w1>=0)&(w2>=0)
        if not m.any(): continue
        dd=w0*depth[F[fi][0]]+w1*depth[F[fi][1]]+w2*depth[F[fi][2]]
        sub=zbuf[y0:y1+1,x0:x1+1]
        m&=dd<sub
        if not m.any(): continue
        sub[m]=dd[m]
        val=70+175*shade[fi]
        img[y0:y1+1,x0:x1+1][m]=[val,val*0.99,val*0.97]
    return Image.fromarray(np.clip(img,0,255).astype(np.uint8))
views=[("FRONT",0),("SIDE",np.pi/2),("3/4",0.6),("BACK",np.pi)]
sheet=Image.new('RGB',(1920,1200),(18,18,18)); dr=ImageDraw.Draw(sheet)
for i,(name,yaw) in enumerate(views):
    sheet.paste(render(yaw),(i*480,0)); dr.text((i*480+16,12),name,fill=(255,255,255))
eye=render(0,W=960,H=560,centre=np.array([0,0,0.035]),scale=560/0.16)
sheet.paste(eye,(480,620)); dr.text((496,632),"EYES / NOSE / MOUTH CLOSE-UP",fill=(255,255,255))
sheet.save(sys.argv[2]); print(sys.argv[2])
