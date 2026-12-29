# Bob v1.3.3 bench corpus — provenance

Imported 2026-12-29 from upstream Bob (Bndrwe/bob, MIT, see
upstream/LICENSE) at commit 1eb7333bbe6519fb262b0d6adef35cf2fdd2a074
(v1.3.3), follow-up segment 2 of docs/BOB_UPSTREAM.md.

Contents (246 files, every blob sha1 verified against the GitHub
API recursive-tree listing; fetch_corpus.py reproduces the import,
file by file, no clone):

- upstream/bench/cases/ — 182 handmade .pipe cases, each with a
  '# check: KIND PART' expectation header.
- upstream/bench/test_*.py — 59 upstream test files.
- upstream/bench/check_glb.py, fixtures/, README.md, tests.sh —
  support files the corpus references.
- upstream/LICENSE — MIT licence text.
- examples/buildings.pipe (repo examples/) — upstream example the
  corpus test_buildings.py reads, same commit, sha verified.

Differential runner: run_corpus.py (ours).  It runs OUR bob binary
against the corpus expectations; no upstream binary or harness code
is executed.  Results: results.tsv, summary in RESULT.md and in
docs/BOB_UPSTREAM.md.
