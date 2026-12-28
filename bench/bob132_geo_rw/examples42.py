#!/usr/bin/env python3
"""42 oracle examples: ours vs oracle eval --json, normalized.
Render-class scripts compared on log/counts only (eval, no pixels)."""
import json, os, subprocess, sys, glob
OURS=os.path.expanduser("~/workspace/cat-ococ-audit/plugins/blender/bob")
ORACLE=os.path.expanduser("~/workspace/bob-ocaml/bob-upstream/dist/bob-linux-x86_64")
EX=sorted(glob.glob(os.path.expanduser("~/workspace/bob-ocaml/bob-upstream/examples/*.pipe")))
def run(bin_, f):
    try:
        p=subprocess.run([bin_,"eval","--json",f],capture_output=True,text=True,timeout=180,
                         cwd=os.path.dirname(f))
        out=p.stdout.strip().splitlines()
        j=json.loads(out[-1]) if out else {}
        j.pop("elapsed_ms",None)
        return p.returncode,j,p.stderr.strip()
    except subprocess.TimeoutExpired:
        return "timeout",{},""
same=diff=0
for f in EX:
    a=run(OURS,f); b=run(ORACLE,f)
    name=os.path.basename(f)
    if a==b:
        same+=1; print(f"SAME {name}")
    else:
        diff+=1; print(f"DIFF {name}")
        # summarize differing keys
        ja,jb=a[1],b[1]
        for k in sorted(set(ja)|set(jb)):
            if ja.get(k)!=jb.get(k):
                va,vb=ja.get(k),jb.get(k)
                if k=="parts" and isinstance(va,dict) and isinstance(vb,dict):
                    for pn in sorted(set(va)|set(vb)):
                        if va.get(pn)!=vb.get(pn):
                            print(f"  part {pn}: ours={va.get(pn)} oracle={vb.get(pn)}")
                else:
                    print(f"  {k}: ours={str(va)[:300]} oracle={str(vb)[:300]}")
        if a[0]!=b[0]: print(f"  rc ours={a[0]} oracle={b[0]}")
        if a[2]!=b[2]: print(f"  stderr ours={a[2][:200]!r} oracle={b[2][:200]!r}")
print(f"total={len(EX)} same={same} diff={diff}")
