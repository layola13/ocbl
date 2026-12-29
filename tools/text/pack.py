#!/usr/bin/env python3
"""Pack src/spec.txt into spec_text.ml (upstream tools/text/pack.py
counterpart). --check verifies the packed text is the spec text."""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HEADER = ("(* Bob 1.3.3 spec text, synced from upstream src/spec.txt "
          "(1eb7333) plus ocbl extras. *)\n")


def packed():
    src = (ROOT / "spec_text.ml").read_text()
    m = re.search(r'let text = "((?:\\.|[^"\\])*)"', src, re.S)
    if not m:
        raise SystemExit("spec_text.ml: no text literal")
    body = m.group(1)
    out = []
    i = 0
    while i < len(body):
        c = body[i]
        if c != "\\":
            out.append(c)
            i += 1
            continue
        e = body[i + 1]
        if e == "n":
            out.append("\n"); i += 2
        elif e == "t":
            out.append("\t"); i += 2
        elif e == "r":
            out.append("\r"); i += 2
        elif e in '"\\':
            out.append(e); i += 2
        elif e == "x":
            out.append(chr(int(body[i + 2:i + 4], 16))); i += 4
        elif e.isdigit():
            out.append(chr(int(body[i + 1:i + 4]))); i += 4
        else:
            raise SystemExit(f"spec_text.ml: bad escape \\{e}")
    return "".join(out)


def main():
    spec = (ROOT / "src/spec.txt").read_text()
    if "--check" in sys.argv:
        if packed() != spec:
            raise SystemExit("spec_text.ml is not src/spec.txt packed; "
                             "run tools/text/pack.py")
        return
    esc = (spec.replace("\\", "\\\\").replace('"', '\\"')
           .replace("\n", "\\n"))
    (ROOT / "spec_text.ml").write_text(
        HEADER + f'let text = "{esc}"\n')


if __name__ == "__main__":
    main()
