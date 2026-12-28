#!/bin/bash
# csg_fit 900-sphere timing + parametric face smoke.
# Run from repo root with ./bob built. Views: bench/head2/views.
set -e
cd "$(dirname "$0")/../head2"
cat > /tmp/csgfit_probe.pipe <<'PIPE'
a = csg_fit("views/views.json", cell=0.0025, spheres=900, min_radius=0.0035)
b = a | mv_score("views/views.json")
PIPE
echo "== coarse preview (target <5s total)"
time BOB_CSG_TIMING=1 ../../../bob eval /tmp/csgfit_probe.pipe 2>/dev/null | grep -E "csg_fit|mv_score:|ellipse|symmetry" || true
cat > /tmp/face_probe.pipe <<'PIPE'
a = ellipsoid((0,0,0), (0.09,0.10,0.12)) | face(head_w=0.18, head_h=0.24, head_d=0.20, cell=0.003)
PIPE
echo "== parametric face smoke"
time ../../../bob eval /tmp/face_probe.pipe 2>/dev/null | tail -3 || true
