"""Small end-to-end regression for the OCBl measured portrait."""
import json
import os
from pathlib import Path
import tempfile
import unittest
from argparse import Namespace
from collections import Counter

import numpy as np

from build import ROOT, build, evaluate
from calibrate import read_measurements

SOURCE = ROOT / "demos/head/measured-76.json"
BOB = Path(os.environ.get("BOB", ROOT / "bob")).resolve()


def mesh(path):
    vertices, edges = [], Counter()
    with path.open() as src:
        for line in src:
            if line.startswith("v "):
                vertices.append([float(x) for x in line.split()[1:4]])
            if line.startswith("f "):
                face = [int(x.split("/")[0]) for x in line.split()[1:]]
                for a, b in zip(face, face[1:] + face[:1]):
                    edges[a, b] += 1
    return np.asarray(vertices) * 1000, edges


class TestFit(unittest.TestCase):
    def test_missing(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = json.loads(SOURCE.read_text())
            del data["items"]["front_eye_width_L"]
            path = Path(tmp) / "short.json"
            path.write_text(json.dumps(data))
            with self.assertRaises(ValueError):
                read_measurements(path)

    def test_fit_and_controls(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "fit"
            build(Namespace(measurements=SOURCE, bob=BOB, out=out))
            check = json.loads((out / "landmark_check.json").read_text())
            for k in ("front_intercanthal_width", "front_nose_base_to_mouth_center",
                      "front_jaw_width_bigonial", "side_nose_length"):
                r = check[k]
                error = abs(r["after"] - r["target"])
                self.assertLess(error, abs(r["before"] - r["target"]), k)
                self.assertLess(error, .5, k)
            v, edges = mesh(out / "Sculpt.obj")
            self.assertEqual(v.shape, (4567, 3))
            self.assertTrue(edges)
            self.assertTrue(all(edges[a, b] == edges[b, a] == 1 for a, b in edges))
            controls = (out / "controls.pipe").read_text()
            (out / "adjust.pipe").write_text(controls.replace("nose_plus=0", "nose_plus=0.5"))
            evaluate(BOB, out, "adjust.pipe", out / "test.obj")
            moved, edges2 = mesh(out / "test.obj")
            self.assertEqual(edges, edges2)
            np.testing.assert_allclose(moved[297] - v[297], [0, -1.5, 0], atol=1e-6)
            np.testing.assert_allclose(moved[953], v[953], atol=1e-6)
            with self.assertRaises(FileExistsError):
                build(Namespace(measurements=SOURCE, bob=BOB, out=out))


if __name__ == "__main__":
    unittest.main()
