#!/usr/bin/env python3
"""Oracle comparison: Python constraint engine/checker vs OCaml port
(src/constraint_engine.ml).  Same rule names in order, same
PASS/FAIL/UNKNOWN/NA counts.  Python is oracle only."""
import json, os, subprocess, sys
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)

# 1. Python oracle: concealed checker 63 rules
r = subprocess.run([sys.executable,
                    os.path.join(HERE, "check_concealed_constraints.py")],
                   capture_output=True, text=True)
assert r.returncode == 0, r.stdout[-2000:] + r.stderr
report = json.load(open(os.path.join(
    HERE, "floorplan_concealed_constraints.json")))
py_rules = [(x["rule"], x["status"]) for x in report["rules"]]
py_pass = sum(1 for _, s in py_rules if s == "PASS")

# 2. Python oracle: registry 341, no checkers -> all UNKNOWN
from constraint_engine import build_registry, Engine, summarise
from home160_engine import MANUAL, SUPPLEMENT
rules, cats, meta = build_registry(MANUAL, SUPPLEMENT)
assert len(rules) == 341 and len(cats) == 23
res, _ = Engine(rules, {}).evaluate({})
s = summarise(res)
assert s["by_status"] == {"PASS": 0, "FAIL": 0, "UNKNOWN": 341, "NA": 0}, s

# 3. Export scene, compile + run OCaml
subprocess.run([sys.executable,
                os.path.join(HERE, "export_concealed_scene.py")],
               check=True, capture_output=True)
env = dict(os.environ)
env["PATH"] = os.path.expanduser(
    "~/workspace/local-tools/ocaml414/bin") + ":" + env["PATH"]
exe = "/tmp/constraint_ocaml_test"
subprocess.run(["ocamlopt", "-I", "src", "unix.cmxa",
                "src/constraint_engine.ml",
                "bench/shots/constraint_ocaml_test.ml", "-o", exe],
               cwd=ROOT, env=env, check=True)
r = subprocess.run([exe, MANUAL, SUPPLEMENT,
                    os.path.join(HERE, "concealed_scene.json"),
                    os.path.join(HERE, "constraint_pack.json")],
                   capture_output=True, text=True)
assert r.returncode == 0, r.stdout + r.stderr
oc_rules = []
for line in r.stdout.splitlines():
    if line.startswith(("PASS ", "FAIL ")):
        status, rest = line.split(" ", 1)
        oc_rules.append((rest.rsplit(" ", 1)[0]
                         if False else rest, status))
# OCaml lines are "PASS <rule> <measured>"; match by rule-name prefix
assert len(oc_rules) == len(py_rules), (len(oc_rules), len(py_rules))
for (py_name, py_status), (oc_rest, oc_status) in zip(py_rules, oc_rules):
    assert oc_rest.startswith(py_name), (py_name, oc_rest)
    assert oc_status == py_status, (py_name, py_status, oc_status)
assert f"CONCEALED {py_pass}/{len(py_rules)} PASS" in r.stdout
assert "REGISTRY total=341 pass=0 fail=0 unknown=341 na=0" in r.stdout
assert "OCAML_CONSTRAINT_OK" in r.stdout
assert "PACK floorplan-film-gates rules=6" in r.stdout, r.stdout[-2000:]
assert r.stdout.count("PACK pack.") == 6
print(f"ORACLE_MATCH concealed {py_pass}/{len(py_rules)} PASS, "
      f"registry 341 UNKNOWN(no checkers), rule order identical")
