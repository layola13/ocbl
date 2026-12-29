#!/usr/bin/env python3
"""Probe for tools/glb_uv.py, glb_shapes.py, glb_merge.py, glb_atlas.py
(copied from upstream Bndrwe/bob v1.3.3, MIT).

Builds synthetic GLBs, runs each tool, asserts output structure/values.
"""
import io
import json
import struct
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / 'tools'
fails = []


def check(name, cond, extra=''):
    print(('ok  ' if cond else 'FAIL'), name, extra)
    if not cond:
        fails.append(name)


class Glb:
    def __init__(self):
        self.buf = bytearray()
        self.doc = {'asset': {'version': '2.0'}, 'scene': 0, 'scenes': [{'nodes': []}],
                    'nodes': [], 'meshes': [], 'materials': [], 'accessors': [],
                    'bufferViews': [], 'buffers': [{'byteLength': 0}]}

    def acc(self, data, comp, typ, count, mn=None, mx=None):
        while len(self.buf) % 4:
            self.buf.append(0)
        off = len(self.buf)
        self.buf += data
        self.doc['bufferViews'].append({'buffer': 0, 'byteOffset': off, 'byteLength': len(data)})
        a = {'bufferView': len(self.doc['bufferViews']) - 1, 'componentType': comp,
             'type': typ, 'count': count}
        if mn is not None:
            a['min'], a['max'] = mn, mx
        self.doc['accessors'].append(a)
        return len(self.doc['accessors']) - 1

    def vec3(self, pts):
        flat = [c for p in pts for c in p]
        return self.acc(struct.pack('<%df' % len(flat), *flat), 5126, 'VEC3', len(pts),
                        [min(p[i] for p in pts) for i in range(3)],
                        [max(p[i] for p in pts) for i in range(3)])

    def vec2(self, pts):
        flat = [c for p in pts for c in p]
        return self.acc(struct.pack('<%df' % len(flat), *flat), 5126, 'VEC2', len(pts))

    def idx(self, ids):
        return self.acc(struct.pack('<%dI' % len(ids), *ids), 5125, 'SCALAR', len(ids))

    def tri(self, pts, mat, uv=None):
        prim = {'attributes': {'POSITION': self.vec3(pts),
                               'NORMAL': self.vec3([(0, 0, 1)] * len(pts))},
                'indices': self.idx(list(range(len(pts)))), 'material': mat}
        if uv:
            prim['attributes']['TEXCOORD_0'] = self.vec2(uv)
        self.doc['meshes'].append({'primitives': [prim]})
        return len(self.doc['meshes']) - 1

    def node(self, name, mesh=None, translation=None):
        n = {'name': name}
        if mesh is not None:
            n['mesh'] = mesh
        if translation:
            n['translation'] = translation
        self.doc['nodes'].append(n)
        self.doc['scenes'][0]['nodes'].append(len(self.doc['nodes']) - 1)
        return len(self.doc['nodes']) - 1

    def write(self, path):
        self.doc['buffers'][0]['byteLength'] = len(self.buf)
        js = json.dumps(self.doc).encode()
        js += b' ' * (-len(js) % 4)
        bin_ = bytes(self.buf) + b'\0' * (-len(self.buf) % 4)
        total = 12 + 8 + len(js) + 8 + len(bin_)
        with open(path, 'wb') as f:
            f.write(struct.pack('<III', 0x46546C67, 2, total))
            f.write(struct.pack('<II', len(js), 0x4E4F534A) + js)
            f.write(struct.pack('<II', len(bin_), 0x004E4942) + bin_)


def read_glb(path):
    data = Path(path).read_bytes()
    magic, ver, _ = struct.unpack_from('<III', data)
    assert magic == 0x46546C67 and ver == 2
    ln, typ = struct.unpack_from('<II', data, 12)
    doc = json.loads(data[20:20 + ln])
    off = 20 + ln
    bln, btyp = struct.unpack_from('<II', data, off)
    return doc, data[off + 8:off + 8 + bln]


def acc_values(doc, buf, ai):
    a = doc['accessors'][ai]
    bv = doc['bufferViews'][a['bufferView']]
    ncomp = {'SCALAR': 1, 'VEC2': 2, 'VEC3': 3, 'VEC4': 4}[a['type']]
    fmt = {5126: 'f', 5125: 'I', 5123: 'H'}[a['componentType']]
    size = struct.calcsize(fmt)
    start = bv.get('byteOffset', 0) + a.get('byteOffset', 0)
    stride = bv.get('byteStride', size * ncomp)
    out = []
    for i in range(a['count']):
        out.append(struct.unpack_from('<%d%s' % (ncomp, fmt), buf, start + i * stride))
    return out


def run(tool, *args):
    return subprocess.run([sys.executable, str(TOOLS / tool), *map(str, args)],
                          capture_output=True, text=True)


def scene_glb(path, textured=False):
    g = Glb()
    g.doc['materials'] = [
        {'name': 'red', 'pbrMetallicRoughness': {'baseColorFactor': [1, 0, 0, 1]}},
        {'name': 'blue', 'pbrMetallicRoughness': {'baseColorFactor': [0, 0, 1, 1]}}]
    if textured:
        from PIL import Image
        im = Image.new('RGB', (16, 16), (0, 200, 0))
        bio = io.BytesIO()
        im.save(bio, 'PNG')
        png = bio.getvalue()
        while len(g.buf) % 4:
            g.buf.append(0)
        off = len(g.buf)
        g.buf += png
        g.doc['bufferViews'].append({'buffer': 0, 'byteOffset': off, 'byteLength': len(png)})
        g.doc['images'] = [{'bufferView': len(g.doc['bufferViews']) - 1, 'mimeType': 'image/png'}]
        g.doc['samplers'] = [{}]
        g.doc['textures'] = [{'source': 0, 'sampler': 0}]
        g.doc['materials'][1]['pbrMetallicRoughness']['baseColorTexture'] = {'index': 0}
    uv = [(0, 0), (1, 0), (0, 1)] if textured else None
    g.node('a', g.tri([(0, 0, 0), (1, 0, 0), (0, 1, 0)], 0))
    g.node('b', g.tri([(2, 0, 0), (3, 0, 0), (2, 1, 0)], 0))
    g.node('c', g.tri([(0, 2, 0), (1, 2, 0), (0, 3, 0)], 1, uv=uv))
    g.write(path)
    return path


def main():
    with tempfile.TemporaryDirectory() as td:
        td = Path(td)
        base = scene_glb(td / 'base.glb')

        # glb_uv: box-projected TEXCOORD_0 on every primitive
        r = run('glb_uv.py', base, td / 'uv.glb', '--double-sided')
        check('glb_uv rc', r.returncode == 0, r.stderr.strip())
        doc, buf = read_glb(td / 'uv.glb')
        prims = [p for m in doc['meshes'] for p in m['primitives']]
        check('glb_uv TEXCOORD_0 everywhere',
              all('TEXCOORD_0' in p['attributes'] for p in prims))
        uvs = acc_values(doc, buf, prims[0]['attributes']['TEXCOORD_0'])
        check('glb_uv uv values finite', all(all(map(lambda v: v == v, u)) for u in uvs), str(uvs))
        check('glb_uv double-sided', all(m.get('doubleSided') for m in doc['materials']))

        # glb_merge: same-material parts join, nodes keep names w/o mesh
        r = run('glb_merge.py', base, td / 'merged.glb')
        check('glb_merge rc', r.returncode == 0, r.stderr.strip())
        doc, buf = read_glb(td / 'merged.glb')
        names = {n.get('name'): n for n in doc['nodes']}
        check('glb_merge part nodes meshless', 'mesh' not in names['a'] and 'mesh' not in names['b'])
        check('glb_merge other part kept', 'mesh' in names['c'])
        merged = [n for n in doc['nodes'] if n.get('name') == 'red' and 'mesh' in n]
        check('glb_merge one red node', len(merged) == 1, str([n.get('name') for n in doc['nodes']]))
        if merged:
            prim = doc['meshes'][merged[0]['mesh']]['primitives'][0]
            pos = acc_values(doc, buf, prim['attributes']['POSITION'])
            check('glb_merge 6 verts both tris', len(pos) == 6, str(len(pos)))

        # glb_shapes: morph target from moved version; topology change rejected
        ver = Glb()
        ver.doc['materials'] = [{'name': 'red', 'pbrMetallicRoughness': {'baseColorFactor': [1, 0, 0, 1]}},
                                {'name': 'blue', 'pbrMetallicRoughness': {'baseColorFactor': [0, 0, 1, 1]}}]
        ver.node('a', ver.tri([(0, 0, 0.5), (1, 0, 0.5), (0, 1, 0.5)], 0))
        ver.node('b', ver.tri([(2, 0, 0), (3, 0, 0), (2, 1, 0)], 0))
        ver.node('c', ver.tri([(0, 2, 0), (1, 2, 0), (0, 3, 0)], 1))
        ver.write(td / 'blink.glb')
        r = run('glb_shapes.py', base, td / 'shapes.glb', 'blink=%s' % (td / 'blink.glb'))
        check('glb_shapes rc', r.returncode == 0, r.stderr.strip())
        doc, buf = read_glb(td / 'shapes.glb')
        shaped = [m for m in doc['meshes'] if m.get('extras', {}).get('targetNames')]
        check('glb_shapes one shaped mesh', len(shaped) == 1)
        if shaped:
            m = shaped[0]
            check('glb_shapes target name/weights',
                  m['extras']['targetNames'] == ['blink'] and m.get('weights') == [0])
            tgt = m['primitives'][0]['targets'][0]
            deltas = acc_values(doc, buf, tgt['POSITION'])
            check('glb_shapes delta +0.5z', all(abs(d[2] - 0.5) < 1e-6 for d in deltas), str(deltas))
        bad = Glb()
        bad.doc['materials'] = ver.doc['materials']
        bad.node('a', bad.tri([(0, 0, 0), (1, 0, 0), (0, 1, 0), (1, 1, 0)], 0))
        bad.node('b', bad.tri([(2, 0, 0), (3, 0, 0), (2, 1, 0)], 0))
        bad.node('c', bad.tri([(0, 2, 0), (1, 2, 0), (0, 3, 0)], 1))
        bad.write(td / 'bad.glb')
        r = run('glb_shapes.py', base, td / 'bad_out.glb', 'x=%s' % (td / 'bad.glb'))
        check('glb_shapes topology change rejected', r.returncode != 0
              and not (td / 'bad_out.glb').exists(), r.stderr.strip()[:120])

        huge = Glb()
        huge.doc['materials'] = ver.doc['materials']
        huge.node('a', huge.tri([(0, 0, float('inf')), (1, 0, 0), (0, 1, 0)], 0))
        huge.node('b', huge.tri([(2, 0, 0), (3, 0, 0), (2, 1, 0)], 0))
        huge.node('c', huge.tri([(0, 2, 0), (1, 2, 0), (0, 3, 0)], 1))
        huge.write(td / 'huge.glb')
        r = run('glb_shapes.py', base, td / 'huge_out.glb', 'x=%s' % (td / 'huge.glb'))
        check('glb_shapes non-finite float32 rejected', r.returncode != 0
              and 'finite' in (r.stderr + r.stdout), (r.stderr + r.stdout).strip()[:120])

        # glb_atlas: textured + plain parts into one mesh/material, atlas image
        tex = scene_glb(td / 'tex.glb', textured=True)
        r = run('glb_atlas.py', tex, td / 'atlas.glb')
        check('glb_atlas rc', r.returncode == 0, r.stderr.strip() + r.stdout.strip())
        doc, buf = read_glb(td / 'atlas.glb')
        mesh_nodes = [n for n in doc['nodes'] if 'mesh' in n]
        check('glb_atlas one joined mesh node', len(mesh_nodes) == 1,
              str([(n.get('name'), 'mesh' in n) for n in doc['nodes']]))
        if mesh_nodes:
            prim = doc['meshes'][mesh_nodes[0]['mesh']]['primitives'][0]
            pos = acc_values(doc, buf, prim['attributes']['POSITION'])
            check('glb_atlas 9 verts all parts', len(pos) == 9, str(len(pos)))
            uvs = acc_values(doc, buf, prim['attributes']['TEXCOORD_0'])
            check('glb_atlas uvs in 0..1',
                  all(0 <= u[0] <= 1 and 0 <= u[1] <= 1 for u in uvs), str(uvs))
            mat = doc['materials'][prim['material']]
            check('glb_atlas material textured',
                  'baseColorTexture' in mat.get('pbrMetallicRoughness', {}))
        check('glb_atlas atlas image present', len(doc.get('images', [])) >= 1)

    print('FAILURES', len(fails), fails)
    return 1 if fails else 0


if __name__ == '__main__':
    sys.exit(main())
