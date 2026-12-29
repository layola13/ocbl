#!/usr/bin/env python3
"""Fetch the upstream Bob v1.3.3 bench corpus file by file (no clone).

Tree listing comes from the GitHub API (one recursive-tree call, saved
to /tmp/bob_tree.json); each file is then fetched individually and its
git blob sha1 verified against the tree entry, so the imported bytes
are provably the upstream bytes at the pinned commit.  Per-file API
content calls would need ~250 requests, over the unauthenticated
60/hour limit, hence raw per-file fetch + sha verification.

Usage: python3 fetch_corpus.py [tree.json]
"""
import hashlib
import json
import os
import sys
import time
import urllib.parse
import urllib.request

SHA = "1eb7333bbe6519fb262b0d6adef35cf2fdd2a074"
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(HERE, "upstream")


def wanted(path):
    return (
        path.startswith("bench/cases/")
        or (path.startswith("bench/test_") and path.endswith(".py"))
        or path.startswith("bench/fixtures/")
        or path in ("bench/check_glb.py", "bench/README.md", "bench/tests.sh", "LICENSE")
    )


def main():
    tree_path = sys.argv[1] if len(sys.argv) > 1 else "/tmp/bob_tree.json"
    tree = json.load(open(tree_path))["tree"]
    want = [e for e in tree if e["type"] == "blob" and wanted(e["path"])]
    print("want", len(want))
    bad = []
    for i, e in enumerate(want):
        p = e["path"]
        dest = os.path.join(ROOT, p)
        os.makedirs(os.path.dirname(dest), exist_ok=True)
        if os.path.exists(dest):
            data = open(dest, "rb").read()
            h = hashlib.sha1(b"blob " + str(len(data)).encode() + b"\0" + data).hexdigest()
            if h == e["sha"]:
                continue
            print("stale, refetch", p)
        url = "https://raw.githubusercontent.com/Bndrwe/bob/%s/" % SHA + urllib.parse.quote(p)
        data = None
        for _ in range(3):
            try:
                with urllib.request.urlopen(url, timeout=30) as r:
                    data = r.read()
                break
            except Exception as ex:  # noqa: BLE001 - report and retry
                print("retry", p, ex)
                time.sleep(2)
        if data is None:
            bad.append((p, "fetch failed"))
            continue
        open(dest, "wb").write(data)
        h = hashlib.sha1(b"blob " + str(len(data)).encode() + b"\0" + data).hexdigest()
        if h != e["sha"]:
            bad.append((p, "sha %s != %s" % (h, e["sha"])))
        if i % 50 == 0:
            print(i, p)
    print("done, bad:", bad)
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
