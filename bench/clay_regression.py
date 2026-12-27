"""Focused CLI checks. Run from the repo root after building bob."""
import collections
import json
import os
from pathlib import Path
import struct
import subprocess
import tempfile
import zlib

BOB = os.environ.get("BOB", "./bob")


def chunk(kind, data):
    return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))


def png(path, n, depth, color_type, pixels):
    stride = len(pixels) // n
    rows = b"".join(b"\0" + pixels[i:i+stride] for i in range(0, len(pixels), stride))
    path.write_bytes(b"\x89PNG\r\n\x1a\n" +
                     chunk(b"IHDR", struct.pack(">IIBBBBB", n, n, depth, color_type, 0, 0, 0)) +
                     chunk(b"IDAT", zlib.compress(rows)) + chunk(b"IEND", b""))


def check_obj(data):
    edges = collections.Counter()
    for line in data.splitlines():
        if line.startswith(b"f "):
            face = [int(t.split(b"/")[0]) for t in line.split()[1:]]
            for a, b in zip(face, face[1:] + face[:1]):
                edges[tuple(sorted((a, b)))] += 1
    assert edges and set(edges.values()) == {2}, collections.Counter(edges.values())


with tempfile.TemporaryDirectory() as d:
    root = Path(d)

    def run(name, script, fmt="obj", embed=False):
        src, dst = root / (name + ".pipe"), root / (name + "." + fmt)
        src.write_text(script + "\n")
        proc = subprocess.run([BOB, "eval", "--scene",
                               "--render" if fmt == "png" else "--out", str(dst), str(src)],
                              env=dict(os.environ, BOB_GLB_EMBED=str(int(embed))),
                              stdout=subprocess.PIPE, stderr=subprocess.STDOUT, check=True)
        data = dst.read_bytes()
        if fmt == "obj":
            assert b"WT=NO" not in proc.stdout, proc.stdout
            check_obj(data)
        return data

    results = []
    for value in (32768, 33023, 33024, 65535):
        path = root / ("h%d.png" % value)
        png(path, 32, 16, 0, struct.pack(">H", value) * 1024)
        results.append(run(str(value), 'a=clay("sphere",r=0.48,cell=0.025)'
                           f' | heightmap("{path}",cell=0.025,amp=0.2,neutral=0.5)'))
    assert len(set(results)) == 4
    print("PASS 16-bit precision and outward displacement")

    stroke = 'part=clay("sphere",r=0.5,cell=0.025) | sculpt("subtract",at=(0,0.48,0),r=0.18,strength=0.45,cell=0.025'
    shapes = [run("mirror"+axis, stroke + (",mirror="+axis if axis else "") + ")")
              for axis in ("", "x", "z", "y", "xy")]
    assert shapes[0] == shapes[1] == shapes[2] != shapes[3] == shapes[4]
    print("PASS reflected stroke deduplication")

    refs = []
    for i, last in enumerate((b"\xff\0\0", b"\0\0\xff")):
        tex = root / ("pixel%d.png" % i)
        png(tex, 1024, 8, 2, b"\xff\0\0" * (1024*1024-1) + last)
        refs.append(run("sample"+str(i), f'''a=clay("ellipsoid",size=(1.0,1.0,1.2),cell=0.04)
 | texture("{tex}",subsurface=0,clearcoat=0,roughness=0.8)
light("area",at=(-1.8,-2.6,1.6),look=(0,0,-0.2),power=120,size=2.0)
camera((0,-2.7,0),(0,0,0),fov=38)
render(size=(160,160),spp=4,ground=false)''', "png"))
    assert refs[0] == refs[1], "off-screen final texel leaked into rendered image"
    print("PASS UV mip selection")

    script = '''a=clay("sphere",r=0.4,cell=0.05)
 | texture("examples/assets/PBR.png",normal="examples/assets/Head_Normal_GL.png",rough="examples/assets/Head_Roughness.png",sss_map="examples/assets/Head_SSS_Weight.png")
 | sculpt("add",at=(0,-0.37,0),r=0.10,cell=0.05)'''
    for embed in (False, True):
        glb = run("skin", script, "glb", embed)
        size, = struct.unpack_from("<I", glb, 12)
        obj = json.loads(glb[20:20+size])
        assert "TEXCOORD_0" in obj["meshes"][0]["primitives"][0]["attributes"]
        if not embed:
            assert not obj.get("images")
            continue
        mat = obj["materials"][0]
        pbr = mat["pbrMetallicRoughness"]
        assert len(obj["images"]) == len(obj["textures"]) == 4
        for slot, filename in [(pbr["baseColorTexture"]["index"], "PBR"),
                               (pbr["metallicRoughnessTexture"]["index"], "Head_Roughness"),
                               (mat["normalTexture"]["index"], "Head_Normal_GL"),
                               (mat["extras"]["bob_sss_texture"], "Head_SSS_Weight")]:
            img = obj["images"][obj["textures"][slot]["source"]]
            view = obj["bufferViews"][img["bufferView"]]
            pos = 28 + size + view["byteOffset"]
            assert glb[pos:pos+view["byteLength"]] == Path("examples/assets/"+filename+".png").read_bytes()
    print("PASS UV retention and embedded PNGs")

    mask = Path("examples/clay_mask.pipe").read_text()
    run("mask", mask)
    assert "amp=0.045" in mask
    run("resample", mask.replace("amp=0.045", "amp=0.0"))
    print("PASS clay head and both ears, with and without detail displacement")
