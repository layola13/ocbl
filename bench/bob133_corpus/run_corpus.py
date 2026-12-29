#!/usr/bin/env python3
"""Differential runner for the imported Bob v1.3.3 bench corpus.

Cases (upstream/bench/cases/*.pipe): each file carries a
'# check: KIND PART' header written by upstream.  This runner
re-implements the check semantics of upstream bench/fuzz.py
check_file/check in its no-Sculta mode (watertightness, boolean
volume identities, translation/rotation invariance, crash, plus the
error/renders/y4m/luma/warns/glb/normals kinds) and runs them
against OUR bob binary.  No upstream binary and no upstream harness
code is executed; expectations come from the corpus headers.
Kind 'sculta' (expectation = agreement with the Sculta engine) and
the Sculta sub-check inside 'all' cannot run without Sculta: the
former is SKIP, the latter is skipped exactly as upstream's own
no-Sculta mode does, and both facts are stated in RESULT.md.
The 'glb' kind uses a basic structural GLB check here (magic, JSON
chunk, accessor bounds, node chain + centre), weaker than upstream
bench/check_glb.py; stated in RESULT.md.

Tests (upstream/bench/test_*.py): run as-is with BOB=<our bob>;
their assertions are the upstream expectations.  Tests needing
pieces we have not copied (tools/live, tools/metal, bob_cad) or
external packages (OCP) or the upstream fuzz harness are SKIP with
the reason recorded, never silently dropped.

Verdicts: SAME / DIFF / SKIP.  Output: results.tsv + summary.
Serial only (memory-tight machine).  Usage:
  python3 run_corpus.py [cases|tests|all]
"""
import json
import math
import os
import re
import resource
import struct
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, "..", ".."))
BOB = os.path.join(REPO, "bob")
UP = os.path.join(HERE, "upstream", "bench")
CASE_TIMEOUT = 15
TEST_TIMEOUT = 240
VOL_TOL_IDENT = 1e-5
VOL_TOL_INV = 1e-5


def limit():
    resource.setrlimit(resource.RLIMIT_AS, (900 << 20, 900 << 20))


def run_bob(args, timeout=CASE_TIMEOUT, **kw):
    return subprocess.run([BOB] + args, capture_output=True, text=True,
                          timeout=timeout, preexec_fn=limit, **kw)


def eval_full(path):
    """Returns (dict_or_None, crash_bool, detail)."""
    try:
        p = run_bob(["eval", "--full", path])
    except subprocess.TimeoutExpired:
        return None, True, "timeout %ds" % CASE_TIMEOUT
    try:
        d = json.loads(p.stdout)
    except ValueError:
        d = None
    if not isinstance(d, dict) or (p.returncode and d.get("ok")):
        return None, True, "exit %s: %s" % (p.returncode, (p.stderr or p.stdout)[-200:].strip())
    return d, False, ""


def check_parts(b, only=None):
    """fuzz.py check() without Sculta. Returns list of fail strings."""
    fails = []

    def want(kind, part):
        return only is None or (only[0] == kind and (only[1] is None or only[1] == part))

    if not b.get("ok"):
        if want("crash", "*"):
            fails.append("crash: %s" % str(b.get("error"))[:200])
        return fails
    bp = b.get("parts", {})
    for name, p in bp.items():
        if want("wt", name) and (not p["watertight"] or p.get("non_manifold_edges", 0)
                                 or p.get("boundary_edges", 0)):
            fails.append("wt %s: watertight=%s nm=%s b=%s" % (
                name, p["watertight"], p.get("non_manifold_edges"), p.get("boundary_edges")))
    for sfx in ("", "_t", "_r"):
        g = lambda k: bp.get(k + sfx, {}).get("volume")  # noqa: E731
        vA, vB, vU, vI, vD = g("A"), g("B"), g("U"), g("I"), g("D")
        if vA is None or vB is None:
            continue
        scale = abs(vA) + abs(vB) + 1e-300
        if vU is not None and vI is not None and want("iu", "U" + sfx):
            if abs(vU + vI - vA - vB) > VOL_TOL_IDENT * scale:
                fails.append("iu U%s: U+I=%.8g A+B=%.8g" % (sfx, vU + vI, vA + vB))
        if vD is not None and vI is not None and want("id", "D" + sfx):
            if abs(vD - (vA - vI)) > VOL_TOL_IDENT * scale:
                fails.append("id D%s: D=%.8g A-I=%.8g" % (sfx, vD, vA - vI))
    for name, p in bp.items():
        if "_" in name:
            continue
        for sfx, kind in (("_t", "inv_t"), ("_r", "inv_r")):
            q = bp.get(name + sfx)
            if q is None or not want(kind, name):
                continue
            dv = abs(p["volume"] - q["volume"]) / max(abs(p["volume"]), abs(q["volume"]), 1e-300)
            if (p["genus"], p["components"], p["watertight"]) != \
               (q["genus"], q["components"], q["watertight"]) or dv > VOL_TOL_INV:
                fails.append("%s %s: g %s/%s c %s/%s wt %s/%s v %.8g/%.8g" % (
                    kind, name, p["genus"], q["genus"], p["components"], q["components"],
                    p["watertight"], q["watertight"], p["volume"], q["volume"]))
    return fails


def check_cli(path, how, ok=False):
    cmd = [BOB, "inspect", path] if how == "inspect" else [BOB, "eval", "--json", path]
    if how == "render":
        cmd[2:2] = ["--render", path + ".png"]
    try:
        p = run_bob(cmd[1:])
        out = (p.returncode, (p.stderr + p.stdout).strip()[-200:])
    except subprocess.TimeoutExpired:
        out = ("timeout", "")
    finally:
        if os.path.exists(path + ".png"):
            os.unlink(path + ".png")
    if out[0] == (0 if ok else 1) and (ok or out[1]):
        return []
    return ["exit %s: %s" % out]


def check_warns(path, want):
    try:
        p = run_bob(["eval", "--json", path])
        try:
            warns = json.loads(p.stdout).get("warnings", [])
        except ValueError:
            warns = []
        got = [w for w in warns if "almost touch" in w]
        if p.returncode == 0 and len(got) == want:
            return []
        return ["exit %s, %d almost-touch warnings, want %d" % (p.returncode, len(got), want)]
    except subprocess.TimeoutExpired:
        return ["timeout"]


def render_y4m(path):
    out = path + ".y4m"
    try:
        p = run_bob(["render", "-q", "--out", out, path])
        raw = open(out, "rb").read() if os.path.exists(out) else b""
        return p.returncode, raw, (p.stderr + p.stdout).strip()[-200:]
    except subprocess.TimeoutExpired:
        return "timeout", b"", ""
    finally:
        if os.path.exists(out):
            os.unlink(out)


def check_glb_basic(path, want):
    """Node chain + centre (fuzz semantics) + basic GLB structure."""
    node_path, _, at = want.partition("@")
    with tempfile.TemporaryDirectory() as d:
        gf = os.path.join(d, "s.glb")
        try:
            p = run_bob(["eval", "--scene", "--out", gf, path])
        except subprocess.TimeoutExpired:
            return ["timeout"]
        if p.returncode != 0 or not os.path.exists(gf):
            return ["exit %s: %s" % (p.returncode, (p.stderr + p.stdout)[-200:])]
        data = open(gf, "rb").read()
    if data[:4] != b"glTF":
        return ["not a GLB"]
    jl = struct.unpack("<I", data[12:16])[0]
    g = json.loads(data[20:20 + jl])
    binlen = len(data) - (28 + jl)
    for i, bv in enumerate(g.get("bufferViews", [])):
        if bv.get("byteOffset", 0) + bv["byteLength"] > binlen:
            return ["bufferView %d out of bounds" % i]
    nodes, up = g.get("nodes", []), {}
    for i, n in enumerate(nodes):
        for k in n.get("children", []):
            up[k] = i
    names = node_path.split("/")
    for i, n in enumerate(nodes):
        if n.get("name") != names[-1] or "mesh" not in n:
            continue
        chain, j, off, m = [], i, [0.0, 0.0, 0.0], nodes[i].get("matrix")
        while True:
            off = [a + b for a, b in zip(off, nodes[j].get("translation", [0, 0, 0]))]
            if j not in up:
                break
            j = up[j]
            chain.insert(0, nodes[j].get("name"))
        if chain != names[:-1]:
            return ["%s is under %s" % (names[-1], "/".join(map(str, chain)) or "the scene")]
        if at:
            a = g["accessors"][g["meshes"][nodes[i]["mesh"]]["primitives"][0]["attributes"]["POSITION"]]
            c = [(lo + hi) / 2 for lo, hi in zip(a["min"], a["max"])]
            if m:
                c = [sum(m[4 * k + r] * c[k] for k in range(3)) + m[12 + r] for r in range(3)]
            c = [o + v for o, v in zip(off, c)]
            x, y, z = map(float, at.split(","))
            if max(abs(c[0] - x), abs(c[1] - z), abs(c[2] + y)) > 1e-4:
                return ["centre at %.4g,%.4g,%.4g (Z up)" % (c[0], -c[2], c[1])]
        return []
    return ["no mesh node named %s" % names[-1]]


def check_normals(path):
    with tempfile.TemporaryDirectory() as d:
        gf = os.path.join(d, "s.glb")
        try:
            p = run_bob(["eval", "--out", gf, path])
        except subprocess.TimeoutExpired:
            return ["timeout"]
        if p.returncode != 0:
            return ["exit %s" % p.returncode]
        data = open(gf, "rb").read()
    jl = struct.unpack_from("<I", data, 12)[0]
    j = json.loads(data[20:20 + jl])
    b = data[28 + jl:]

    def vec3(i):
        a = j["accessors"][i]
        v = j["bufferViews"][a["bufferView"]]
        o = v.get("byteOffset", 0) + a.get("byteOffset", 0)
        return [struct.unpack_from("<3f", b, o + 12 * k) for k in range(a["count"])]

    worst = 0.0
    for m in j["meshes"]:
        for pr in m["primitives"]:
            seen = {}
            for (x, y, z), n in zip(vec3(pr["attributes"]["POSITION"]),
                                    vec3(pr["attributes"]["NORMAL"])):
                r = math.hypot(x, z)
                if r > 1e-6:
                    worst = max(worst, abs(n[2] * x - n[0] * z) / r)
                for q in seen.setdefault((round(x, 5), round(y, 5), round(z, 5)), []):
                    c = sum(u * w for u, w in zip(n, q))
                    if 1e-6 < 1 - c < 1 - math.cos(math.radians(30)):
                        worst = max(worst, 1 - c)
                seen[(round(x, 5), round(y, 5), round(z, 5))].append(n)
    return [] if worst < 3e-3 else ["normal off by %.4f" % worst]


def run_case(path):
    src = open(path, encoding="utf-8", errors="replace").read()
    m = re.search(r"^# check: (\S+) (\S+)", src, re.M)
    if not m:
        return "SKIP", "no check header"
    kind, part = m.group(1), m.group(2)
    if kind == "sculta":
        return "SKIP", "expectation is agreement with Sculta engine; no Sculta here"
    if kind == "error":
        fails = check_cli(path, part)
    elif kind == "renders":
        fails = check_cli(path, "render", ok=True)
    elif kind == "warns":
        fails = check_warns(path, int(part))
    elif kind == "glb":
        fails = check_glb_basic(path, part)
    elif kind == "normals":
        fails = check_normals(path)
    elif kind == "y4m":
        rc, raw, tail = render_y4m(path)
        fails = [] if rc == 0 and len(raw) == int(part) else \
            ["exit %s, %d bytes want %s: %s" % (rc, len(raw), part, tail)]
    elif kind == "luma":
        lo, hi = (int(x) for x in part.split(".."))
        rc, raw, tail = render_y4m(path)
        mm = re.match(rb"YUV4MPEG2 W(\d+) H(\d+) [^\n]*\nFRAME\n", raw)
        if rc != 0 or not mm:
            fails = ["exit %s: %s" % (rc, tail)]
        else:
            n = int(mm.group(1)) * int(mm.group(2))
            ys = list(raw[mm.end():mm.end() + n])
            fails = [] if len(ys) == n and lo <= min(ys) and max(ys) <= hi else \
                ["luma %s..%s want %s" % (min(ys) if ys else -1, max(ys) if ys else -1, part)]
    elif kind in ("all", "wt", "iu", "id", "inv_t", "inv_r", "crash"):
        d, crash, detail = eval_full(path)
        if crash:
            fails = ["crash: " + detail]
        elif kind == "all":
            fails = check_parts(d)
        elif kind == "crash":
            fails = check_parts(d, only=("crash", None))
        else:
            fails = check_parts(d, only=(kind, part))
    else:
        return "SKIP", "unknown check kind %s" % kind
    return ("SAME", "") if not fails else ("DIFF", "; ".join(fails)[:300])


# Tests that cannot run here, with the reason.  feature = piece of Bob
# we have not copied (counts against the honest rate); env = external
# dependency absent (excluded from the rate denominator).
TEST_SKIP = {
    "test_cad_inspect.py": ("env", "needs OCP (OpenCascade) + tools/bob_cad.py, neither present"),
    "test_live.py": ("feature", "tools/live live-preview not copied yet"),
    "test_walk.py": ("feature", "tools/metal not copied yet"),
    "test_fuzz_retry.py": ("env", "imports upstream bench/fuzz.py harness, not imported"),
}


def run_test(path):
    name = os.path.basename(path)
    if name in TEST_SKIP:
        cls, why = TEST_SKIP[name]
        return "SKIP", "%s: %s" % (cls, why)
    env = dict(os.environ, BOB=BOB)
    env.pop("SCULTA", None)
    t0 = time.time()
    try:
        p = subprocess.run([sys.executable, path], capture_output=True, text=True,
                           timeout=TEST_TIMEOUT, env=env, cwd=REPO)
    except subprocess.TimeoutExpired:
        return "DIFF", "timeout %ds" % TEST_TIMEOUT
    dt = time.time() - t0
    if p.returncode == 0:
        return "SAME", "%.1fs" % dt
    tail = (p.stderr + p.stdout).strip().splitlines()
    detail = " | ".join(tail[-3:])[:300] if tail else "exit %s" % p.returncode
    return "DIFF", "exit %s %.1fs: %s" % (p.returncode, dt, detail)


def main():
    what = sys.argv[1] if len(sys.argv) > 1 else "all"
    rows = []
    # Tests resolve tools/, examples/ and src/ relative to the corpus root;
    # point them at our copies for the run, remove afterwards.
    links = []
    if what in ("tests", "all"):
        for name in ("tools", "examples", "src"):
            dst = os.path.join(HERE, "upstream", name)
            if not os.path.exists(dst):
                os.symlink(os.path.join(REPO, name), dst)
                links.append(dst)
    try:
        if what in ("cases", "all"):
            for f in sorted(os.listdir(os.path.join(UP, "cases"))):
                if not f.endswith(".pipe"):
                    continue
                v, detail = run_case(os.path.join(UP, "cases", f))
                rows.append(("case", f, v, detail))
                print(v, "case", f, detail[:120], flush=True)
        if what in ("tests", "all"):
            for f in sorted(os.listdir(UP)):
                if f.startswith("test_") and f.endswith(".py"):
                    v, detail = run_test(os.path.join(UP, f))
                    rows.append(("test", f, v, detail))
                    print(v, "test", f, detail[:120], flush=True)
    finally:
        for dst in links:
            os.unlink(dst)
    out = os.path.join(HERE, "results.tsv" if what == "all" else "results_%s.tsv" % what)
    with open(out, "w") as fh:
        fh.write("kind\tname\tverdict\tdetail\n")
        for r in rows:
            fh.write("\t".join(x.replace("\t", " ").replace("\n", " ") for x in r) + "\n")
    from collections import Counter
    print(Counter((r[0], r[2]) for r in rows))
    print("wrote", out)


if __name__ == "__main__":
    main()
