# Fixtures for Bob 1.3.2 geometry + read/write differential probes.
import json, struct, zipfile, os
os.chdir(os.path.dirname(os.path.abspath(__file__)))

def glb(path, prims, nodes=None):
    # prims: list of dict(pos bytes fmt, uv, indices, mode)
    binb=b""; views=[]; accs=[]; meshes=[]
    def add(data, comp, typ, count, normalized=False):
        nonlocal binb
        off=len(binb); binb+=data
        while len(binb)%4: binb+=b"\0"
        views.append({"buffer":0,"byteOffset":off,"byteLength":len(data)})
        a={"bufferView":len(views)-1,"componentType":comp,"count":count,"type":typ}
        if normalized: a["normalized"]=True
        accs.append(a); return len(accs)-1
    for pr in prims:
        attrs={"POSITION":add(pr["pos"],pr.get("pos_comp",5126),"VEC3",pr["n"],pr.get("pos_norm",False))}
        if "uv" in pr: attrs["TEXCOORD_0"]=add(pr["uv"],pr.get("uv_comp",5126),"VEC2",pr["n"],pr.get("uv_norm",False))
        prim={"attributes":attrs,"mode":pr.get("mode",4)}
        if "idx" in pr: prim["indices"]=add(pr["idx"],5123,"SCALAR",len(pr["idx"])//2)
        meshes.append({"name":pr.get("name","m"),"primitives":[prim]})
    if nodes is None: nodes=[{"mesh":i,"name":meshes[i]["name"]} for i in range(len(meshes))]
    js={"asset":{"version":"2.0"},"scene":0,"scenes":[{"nodes":list(range(len(nodes)))}],
        "nodes":nodes,"meshes":meshes,"accessors":accs,"bufferViews":views,
        "buffers":[{"byteLength":len(binb)}]}
    jb=json.dumps(js).encode()
    while len(jb)%4: jb+=b" "
    total=12+8+len(jb)+8+len(binb)
    open(path,"wb").write(struct.pack("<III",0x46546C67,2,total)
        +struct.pack("<II",len(jb),0x4E4F534A)+jb
        +struct.pack("<II",len(binb),0x004E4942)+binb)

# quad (two tris) with UVs, Y-up positions
pos=struct.pack("<12f",0,0,0, 1,0,0, 1,1,0, 0,1,0)
uv=struct.pack("<8f",0,1, 1,1, 1,0, 0,0)
idx=struct.pack("<6H",0,1,2,0,2,3)
glb("glb_uv.glb",[{"pos":pos,"uv":uv,"idx":idx,"n":4,"name":"quad"}])
# normalized int8 positions: -128 must clamp to -1 (not -1.00787)
pos8=bytes([128,0,0, 127,0,0, 127,127,0, 128,127,0])  # signed bytes
glb("glb_norm.glb",[{"pos":pos8,"pos_comp":5120,"pos_norm":True,"idx":idx,"n":4,"name":"nq"}])
# normalized uint8 UV
uv8=bytes([0,255,255,255,255,0,0,0])
glb("glb_uv_norm.glb",[{"pos":pos,"uv":uv8,"uv_comp":5121,"uv_norm":True,"idx":idx,"n":4,"name":"quad"}])

def model_xml(unit, obj_id, name, size, item=True, spaces=False):
    eq=" = " if spaces else "="
    s=size
    verts="".join(f'<vertex x{eq}"{x}" y{eq}"{y}" z{eq}"{z}"/>' for x,y,z in
        [(0,0,0),(s,0,0),(s,s,0),(0,s,0),(0,0,s),(s,0,s),(s,s,s),(0,s,s)])
    tris="".join(f'<triangle v1{eq}"{a}" v2{eq}"{b}" v3{eq}"{c}"/>' for a,b,c in
        [(0,2,1),(0,3,2),(4,5,6),(4,6,7),(0,1,5),(0,5,4),(2,3,7),(2,7,6),(0,4,7),(0,7,3),(1,2,6),(1,6,5)])
    build=f'<build><item objectid{eq}"{obj_id}"/></build>' if item else ""
    return (f'<?xml version="1.0"?><model unit{eq}"{unit}" '
      f'xmlns="http://schemas.microsoft.com/3dmanufacturing/core/2015/02">'
      f'<resources><object id{eq}"{obj_id}" name{eq}"{name}" type{eq}"model">'
      f'<mesh><vertices>{verts}</vertices><triangles>{tris}</triangles></mesh>'
      f'</object></resources>{build}</model>')

rels=('<?xml version="1.0"?><Relationships '
 'xmlns="http://schemas.openxmlformats.org/package/2006/relationships">'
 '<Relationship Target="/3D/root.model" Id="rel0" '
 'Type="http://schemas.microsoft.com/3dmanufacturing/2013/01/3dmodel"/>'
 '</Relationships>')
# root plate has small cube (mm), other file plate big cube (meter):
# only root counts, unit from root file
with zipfile.ZipFile("mf3_root.3mf","w") as z:
    z.writestr("3D/other.model", model_xml("meter",1,"other",2))
    z.writestr("_rels/.rels", rels)
    z.writestr("3D/root.model", model_xml("millimeter",1,"root",10))
# attr spaces around =
with zipfile.ZipFile("mf3_spaces.3mf","w") as z:
    z.writestr("_rels/.rels", rels.replace("/3D/root.model","/3D/3dmodel.model"))
    z.writestr("3D/3dmodel.model", model_xml("millimeter",1,"sp",10,spaces=True))
# no rels: first plate wins as before (both plates, no root known -> all items)
with zipfile.ZipFile("mf3_norels.3mf","w") as z:
    z.writestr("3D/a.model", model_xml("millimeter",1,"aa",10))
    z.writestr("3D/b.model", model_xml("millimeter",1,"bb",20))
print("fixtures written")
