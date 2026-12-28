"""Focused CLI checks. Run after ./build.sh. No external data or packages."""
import json
import math
import struct
import subprocess
import tempfile
import zlib
from pathlib import Path

BOB = Path(__file__).resolve().parents[2] / "bob"


def run(*args, error=None):
    p = subprocess.run([BOB, *args], text=True, capture_output=True)
    if error is not None:
        assert p.returncode != 0 and error in p.stderr, (args, p.stderr)
    else:
        assert p.returncode == 0, (args, p.stderr)
    return p.stdout


def png(path, w, h, pixel, bits=8, color=0):
    def chunk(name, data):
        return (struct.pack(">I", len(data)) + name + data +
                struct.pack(">I", zlib.crc32(name + data)))
    raw = b"".join(b"\0" + b"".join(pixel(x, y) for x in range(w))
                   for y in range(h))
    header = struct.pack(">IIBBBBB", w, h, bits, color, 0, 0, 0)
    path.write_bytes(b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", header) +
                     chunk(b"IDAT", zlib.compress(raw)) + chunk(b"IEND", b""))


def sheets(d):
    a, b = d/"mask.png", d/"depth.png"
    png(a, 16, 8, lambda x, y: bytes([255, 129 if (x % 8, y) == (2, 2)
                                      else 128, 255]), color=2)
    png(b, 16, 8, lambda x, y: bytes([31 if (x, y) in [(2, 2), (13, 6)]
                                      or y == 0 else 30]))
    result = json.loads(run("compare", a, b, "--grid", "2x1", "--roi", "1,1,6,6"))
    first, second = result["tiles"]
    assert first["iou"] == 1 and second["iou"] == 0 and result["mean_iou"] == 0.5
    assert second["chamfer_px"] == second["hausdorff_px"] == 5
    run("compare", a, b, "--grid", "3x1", error="divide")
    run("compare", a, b, "--roi", "0,1,16,8", error="ROI")
    run("compare", a, b, "--mask-threshold", "256", error="threshold")
    run("compare", a, b, "--mask-threshold", "255", "--depth-threshold", "255",
        error="empty union")
    png(b, 7, 7, lambda x, y: b"\xff")
    run("compare", a, b, error="mismatch")
    png(a, 7, 7, lambda x, y: bytes([255 if x == y == 3 else 0]))
    nested = json.loads(run("compare", a, b))["tiles"][0]
    assert math.isclose(nested["hausdorff_px"], math.sqrt(18))
    assert nested["chamfer_px"] > 3  # both directed distances matter
    print("PASS sheet thresholds, grid, ROI, exact and nested contours")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as tmp:
        sheets(Path(tmp))
