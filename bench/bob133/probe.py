#!/usr/bin/env python3
"""Bob 1.3.3 chase probes: --merge + COLOR_0. Run from repo root after build."""
import json, struct, subprocess, sys, tempfile, os, zlib
ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
BOB = os.path.join(ROOT, "bob")
fails = []
def check(name, cond, extra=""):
    print(("PASS " if cond else "FAIL ") + name, extra)
    if not cond: fails.append(name)
def run(args, **kw):
    return subprocess.run([BOB] + args, capture_output=True, text=True, **kw)
def glb_json(path):
    d = open(path, "rb").read()
    assert d[:4] == b"glTF"
    n = struct.unpack("<I", d[12:16])[0]
    return json.loads(d[20:20+n]), d
def png_pixels(data):
    # minimal PNG: IHDR + IDAT(s), Sub filter rows (our writer)
    pos = 8; w = h = ch = None; idat = b""
    while pos < len(data):
        ln = struct.unpack(">I", data[pos:pos+4])[0]
        typ = data[pos+4:pos+8]; body = data[pos+8:pos+8+ln]
        if typ == b"IHDR":
            w, h = struct.unpack(">II", body[:8]); ch = 4 if body[9] == 6 else 3
        elif typ == b"IDAT": idat += body
        pos += 12 + ln
    raw = zlib.decompress(idat)
    stride = w * ch; px = bytearray(); prev = bytearray(stride)
    for y in range(h):
        row = bytearray(raw[y*(stride+1)+1:(y+1)*(stride+1)])
        f = raw[y*(stride+1)]
        for x in range(stride):
            a = row[x-ch] if x >= ch else 0
            b = prev[x]; c = prev[x-ch] if x >= ch else 0
            if f == 1: row[x] = (row[x] + a) & 255
            elif f == 2: row[x] = (row[x] + b) & 255
            elif f == 3: row[x] = (row[x] + (a+b)//2) & 255
            elif f == 4:
                p = a + b - c; pa, pb, pc = abs(p-a), abs(p-b), abs(p-c)
                pr = a if (pa <= pb and pa <= pc) else (b if pb <= pc else c)
                row[x] = (row[x] + pr) & 255
        px += row; prev = row
    return w, h, ch, bytes(px)

with tempfile.TemporaryDirectory() as td:
    # --merge: two plain colours -> one mesh, one material, colour picture
    pipe = os.path.join(td, "s.pipe")
    open(pipe, "w").write(
        "red = box(1,1,1) | mat(color=(1,0,0))\n"
        "blue = box(1,1,1) | move(x=2) | mat(color=(0,0,1))\n")
    out = os.path.join(td, "m.glb")
    r = run(["eval", "--merge", "--out", out, pipe])
    check("merge rc", r.returncode == 0, r.stderr[-200:])
    j, d = glb_json(out)
    check("merge one mesh", len(j.get("meshes", [])) == 1, str([m.get("name") for m in j.get("meshes",[])]))
    check("merge one material", len(j.get("materials", [])) == 1)
    check("merge node named merged", [n.get("name") for n in j["nodes"]] == ["merged"])
    mat = j["materials"][0]
    check("merge baseColorTexture", "baseColorTexture" in mat["pbrMetallicRoughness"])
    check("merge metallicRoughnessTexture", "metallicRoughnessTexture" in mat["pbrMetallicRoughness"])
    check("merge images", len(j.get("images", [])) >= 2)
    # colour picture pixels contain red-ish and blue-ish squares
    views = j["bufferViews"]
    bin_off = 20 + struct.unpack("<I", d[12:16])[0] + 8
    found = set()
    for img in j["images"]:
        v = views[img["bufferView"]]
        png = d[bin_off+v["byteOffset"]:bin_off+v["byteOffset"]+v["byteLength"]]
        w, h, ch, px = png_pixels(png)
        for i in range(0, len(px), ch):
            found.add(tuple(px[i:i+3]))
    check("merge red square", any(p[0] > 200 and p[2] < 60 for p in found), str(sorted(found)[:6]))
    check("merge blue square", any(p[2] > 200 and p[0] < 60 for p in found))
    # TEXCOORD_0 present on merged primitive
    prim = j["meshes"][0]["primitives"][0]
    check("merge TEXCOORD_0", "TEXCOORD_0" in prim["attributes"])
    # without --merge: two meshes (regression)
    out2 = os.path.join(td, "p.glb")
    r = run(["eval", "--scene", "--out", out2, pipe])
    j2, _ = glb_json(out2)
    check("scene two meshes", len(j2.get("meshes", [])) == 2)

    # see-through part left apart + warning names it
    pipe2 = os.path.join(td, "g.pipe")
    open(pipe2, "w").write(
        "solid = box(1,1,1) | mat(color=(0,1,0))\n"
        "ghost = box(1,1,1) | move(x=2) | mat(color=(1,1,1), alpha=0.5)\n")
    out3 = os.path.join(td, "g.glb")
    r = run(["eval", "--merge", "--out", out3, pipe2])
    check("merge apart rc", r.returncode == 0, r.stderr[-200:])
    check("merge apart warning", "--merge left these parts on their own: ghost (see-through)" in (r.stdout + r.stderr), r.stdout + r.stderr)
    j3, _ = glb_json(out3)
    check("merge apart meshes", sorted(m.get("name") for m in j3["meshes"]) == ["ghost", "merged"])

    # COLOR_0: two triangles, red and blue vertex colours, VEC4 with alpha
    def make_glb(path, colors, vec4=True, mat_color=None):
        pos = [0,0,0, 1,0,0, 0,1,0,  2,0,0, 3,0,0, 2,1,0]
        idx = [0,1,2,3,4,5]
        binb = struct.pack("<18f", *pos)
        col = []
        for c in colors: col += list(c) + ([1.0] if vec4 else [])
        binb += struct.pack("<%df" % len(col), *col)
        binb += struct.pack("<6I", *idx)
        doc = {"asset": {"version": "2.0"}, "scene": 0, "scenes": [{"nodes": [0]}],
               "nodes": [{"name": "painted", "mesh": 0}],
               "meshes": [{"primitives": [{"attributes": {"POSITION": 0, "COLOR_0": 1},
                                           "indices": 2, **({"material": 0} if mat_color else {})}]}],
               "accessors": [
                   {"bufferView": 0, "componentType": 5126, "count": 6, "type": "VEC3",
                    "min": [0,0,0], "max": [3,1,0]},
                   {"bufferView": 1, "componentType": 5126, "count": 6,
                    "type": "VEC4" if vec4 else "VEC3"},
                   {"bufferView": 2, "componentType": 5125, "count": 6, "type": "SCALAR"}],
               "bufferViews": [
                   {"buffer": 0, "byteOffset": 0, "byteLength": 72},
                   {"buffer": 0, "byteOffset": 72, "byteLength": len(col)*4},
                   {"buffer": 0, "byteOffset": 72+len(col)*4, "byteLength": 24}],
               "buffers": [{"byteLength": len(binb)}]}
        if mat_color:
            doc["materials"] = [{"pbrMetallicRoughness": {"baseColorFactor": mat_color}}]
        js = json.dumps(doc).encode(); js += b" " * (-len(js) % 4)
        binb += b"\0" * (-len(binb) % 4)
        open(path, "wb").write(b"glTF" + struct.pack("<II", 2, 12+8+len(js)+8+len(binb))
                                + struct.pack("<I", len(js)) + b"JSON" + js
                                + struct.pack("<I", len(binb)) + b"BIN\0" + binb)
    painted = os.path.join(td, "painted.glb")
    make_glb(painted, [(1,0,0)]*3 + [(0,0,1)]*3)
    lp = os.path.join(td, "load.pipe")
    open(lp, "w").write('load("%s", parts=true)\n' % painted)
    r = run(["eval", lp])
    check("color0 parts rc", r.returncode == 0, r.stderr[-200:])
    check("color0 shade names", "painted_color1" in r.stdout and "painted_color2" in r.stdout, r.stdout)
    # mean colour on plain load: convert back to glb, base colour ~ (0.5,0,0.5)
    lp2 = os.path.join(td, "load2.pipe")
    open(lp2, "w").write('p = load("%s")\n' % painted)
    out4 = os.path.join(td, "back.glb")
    r = run(["eval", "--scene", "--out", out4, lp2])
    check("color0 mean rc", r.returncode == 0, r.stderr[-200:])
    j4, _ = glb_json(out4)
    fac = j4["materials"][0]["pbrMetallicRoughness"]["baseColorFactor"]
    check("color0 mean factor", abs(fac[0]-0.5) < 0.02 and fac[1] < 0.02 and abs(fac[2]-0.5) < 0.02, str(fac))
    # material colour multiplies vertex colours
    painted2 = os.path.join(td, "painted2.glb")
    make_glb(painted2, [(1,1,1)]*6, vec4=False, mat_color=[0.2,0.4,0.6,1])
    lp3 = os.path.join(td, "load3.pipe")
    open(lp3, "w").write('p = load("%s")\n' % painted2)
    out5 = os.path.join(td, "back2.glb")
    r = run(["eval", "--scene", "--out", out5, lp3])
    j5, _ = glb_json(out5)
    fac = j5["materials"][0]["pbrMetallicRoughness"]["baseColorFactor"]
    check("color0 material multiply", all(abs(a-b) < 0.02 for a, b in zip(fac, [0.2,0.4,0.6])), str(fac))

    r = run(["version"])
    check("version 1.3.3", "bob 1.3.3" in r.stdout, r.stdout)
    r = run(["spec", "cli"])
    check("spec merge", "--merge: --scene" in r.stdout)


    # tools/totex.py + HDR decode (incl. narrow flat scanlines)
    try:
        from PIL import Image
        Image.new("RGB", (4, 4), (200, 30, 30)).save(os.path.join(td, "t.png"))
        r = subprocess.run([sys.executable, os.path.join(ROOT, "tools/totex.py"),
                            os.path.join(td, "t.png"), os.path.join(td, "t.hdr")],
                           capture_output=True, text=True)
        check("totex rc", r.returncode == 0, r.stderr[-200:])
        hp = os.path.join(td, "h.pipe")
        open(hp, "w").write('a = box(1,1,1) | mat(texture="%s")\nrender(size=(16,16),spp=1)\n'
                            % os.path.join(td, "t.hdr"))
        r = run(["eval", "--render", os.path.join(td, "h.png"), hp])
        check("hdr narrow render", r.returncode == 0, r.stderr[-200:])
        # bad RLE packet crossing a channel is rejected, not read past
        bad = os.path.join(td, "bad.hdr")
        open(bad, "wb").write(b"#?RADIANCE\nFORMAT=32-bit_rle_rgbe\n\n-Y 2 +X 8\n"
                              + bytes([2,2,0,8, 200,9]) + b"\0"*64)
        open(hp, "w").write('a = box(1,1,1) | mat(texture="%s")\nrender(size=(16,16),spp=1)\n' % bad)
        r = run(["eval", "--render", os.path.join(td, "h2.png"), hp])
        check("hdr bad packet rejected", r.returncode != 0 and "not a whole Radiance" in (r.stdout+r.stderr),
              r.stdout + r.stderr)
    except ImportError:
        print("SKIP totex (no PIL)")
    # tools/srgb_convert.py positional + keyword channels
    cp = os.path.join(td, "c.pipe")
    open(cp, "w").write("a = box(1,1,1) | mat(color=(0.5,0.25,0.1))\n")
    r = subprocess.run([sys.executable, os.path.join(ROOT, "tools/srgb_convert.py"), cp],
                       capture_output=True, text=True)
    txt = open(cp).read()
    check("srgb_convert", r.returncode == 0 and "0.735" in txt and "# colours: sRGB" in txt, txt)

print("FAILURES", fails)
sys.exit(1 if fails else 0)
