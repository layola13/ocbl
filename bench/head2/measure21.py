import numpy as np, sys, math
v=[]
for l in open(sys.argv[1]):
    if l.startswith('v '): v.append([float(x) for x in l.split()[1:4]])
v=np.array(v); W=0.165
def front(z0,z1,xw=0.008):
    m=(np.abs(v[:,0])<xw)&(v[:,2]>=z0)&(v[:,2]<=z1)
    return v[m,1].min() if m.sum() else float('nan')
def prof(z): return front(z-0.0025,z+0.0025)
def angle(a,b,c): # at b, yz points
    u=np.array(a)-np.array(b); w=np.array(c)-np.array(b)
    return math.degrees(math.acos(np.clip(u@w/np.linalg.norm(u)/np.linalg.norm(w),-1,1)))
tip=(prof(0.0),0.0); sub=(prof(-0.010),-0.010); bridge=(prof(0.030),0.030)
ulip=(prof(-0.019),-0.019); llip=(prof(-0.031),-0.031); chin=(front(-0.075,-0.045),-0.058)
print(f"nose_protrusion_W {(sub[0]-tip[0])/W:.3f} target 0.088 tip_y {tip[0]:.4f} subnasale_y {sub[0]:.4f}")
print(f"nose_tip_angle {angle(bridge,tip,sub):.1f} target 105.7")
print(f"nasolabial_angle {angle(tip,sub,ulip):.1f} target 122.0")
zs=np.arange(0.040,-0.006,-0.004); ys=np.array([prof(z) for z in zs])
print(f"bridge_profile_y {' '.join(f'{y:.3f}' for y in ys)} max2nddiff_mm {np.abs(np.diff(ys,2)).max()*1000:.2f}")
def mirror_rms(x0,x1,y0,y1,z0,z1):
    # sample grid front-y both sides
    ds=[]
    for x in np.arange(x0,x1,0.003):
        for z in np.arange(z0,z1,0.003):
            def fy(xx):
                m=(np.abs(v[:,0]-xx)<0.002)&(np.abs(v[:,2]-z)<0.002)&(v[:,1]>y0)&(v[:,1]<y1)
                return v[m,1].min() if m.sum()>2 else None
            a,b=fy(x),fy(-x)
            if a is not None and b is not None: ds.append(a-b)
    return (float(np.sqrt(np.mean(np.square(ds)))) if ds else float('nan'), len(ds))
for name,box in [("alae_nose",(0.004,0.024,-0.16,-0.07,-0.012,0.008)),
                 ("mouth_corners",(0.010,0.032,-0.16,-0.07,-0.038,-0.014)),
                 ("eyes_lids",(0.012,0.056,-0.16,-0.06,0.028,0.064))]:
    r,n=mirror_rms(*box); print(f"{name}_mirror_rms_mm {r*1000:.2f} n {n}")
# nostril depressions: front y at nostril x vs columella
for s in (-1,1):
    m=(np.abs(v[:,0]-s*0.0078)<0.003)&(np.abs(v[:,2]+0.008)<0.004)
    print(f"nostril_{'l' if s<0 else 'r'}_front_y {v[m,1].min():.4f}")
print(f"lip_closure_recess_mm {(prof(-0.025)-min(ulip[0],llip[0]))*1000:.2f} mouth_y {prof(-0.025):.4f} ulip_y {ulip[0]:.4f} llip_y {llip[0]:.4f}")
print(f"philtrum_W {((-0.0045)-(-0.019))/W:.3f} target 0.088 (nose_base_z -0.0045 upper_lip_z -0.019)")
print(f"lip_heights_W upper {2*0.008*0.52/W:.3f} target 0.052 lower {2*0.008*0.68/W:.3f} target 0.067 (capsule diam)")
def eline(p):
    a=np.array(tip); b=np.array(chin); p=np.array(p)
    d=np.cross(b-a,p-a)/np.linalg.norm(b-a)  # signed, + = front of line?
    return -d/W
print(f"Eline_upper_W {eline(ulip):+.3f} target -0.022 lower_W {eline(llip):+.3f} target -0.014 chin {chin}")
chin_y=front(-0.085,-0.043); sub_y=front(-0.118,-0.092); neck_y=front(-0.155,-0.125)
# detector calibre: chin landmark z=-0.07 lip z=-0.025
cy=front(-0.085,-0.043); sy=front(-0.118,-0.092); ny=front(-0.155,-0.125)
print(f"chin_neck chin_y {cy:.4f} submental_y {sy:.4f} neck_y {ny:.4f} recess_mm {(sy-cy)*1000:.1f}")
# eye aperture: exposed ball vs lid: front y at eye centre vs lid above
for s in (-1,1):
    def fy(x,z):
        m=(np.abs(v[:,0]-x)<0.003)&(np.abs(v[:,2]-z)<0.003)
        return v[m,1].min() if m.sum() else float('nan')
    print(f"eye_{'l' if s<0 else 'r'} centre_y {fy(s*0.034,0.045):.4f} lid_above_y {fy(s*0.034,0.056):.4f} lid_below_y {fy(s*0.034,0.034):.4f} socket_rim_y {fy(s*0.052,0.045):.4f}")
