"""Close-up proof: plates proud of wall face, yellow branch feed rising
vertically behind each plate into its back box, teal light wire leaving
the switch top.  No datum line crosses a plate face (side ticks only)."""
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gen_2d_to_3d as g
g.lines.clear(); g.n[0] = 0
g.lines.append("t0 = 14")
g.lines.append('def r(a,b) = ease(min(1,max(0.001,(t+t0-a)/(b-a))),"smooth")')
g.lines.append("smooth(30)")
# wall slab: face at y=5180 (plate centres y=5200, front +55mm proud)
g.box("wall", 6200, 5000, 2200, 180, 2.2, 0, "(0.72,0.70,0.66)", 0.9)
g.box("floor", 6200, 5180, 2200, 900, 0.035, 0, "(0.88,0.80,0.68)", 0.8)
for x, z, kind in [(6600, 0.30, "socket"), (7200, 1.15, "socket"),
                   (7800, 1.30, "switch")]:
    # yellow feed: screed run -> vertical 10mm behind wall face -> back box
    g.tube("feed", [(x, 5600, g.ELEC_Z), (x, 5170, g.ELEC_Z), (x, 5170, z)],
           0.020, g.ELEC, 11, 12)
    g.plate(x, 5200, z, "h", (0, 1), kind)
    # height tick at left edge only, clear of every plate
    g.box("tick", 6220, 5190, 120, 20, 0.02, z, "(0.9,0.2,0.2)", 0.5)
# teal light wire out of switch top, up wall face to ceiling layer
g.tube("lightwire", [(7800, 5170, 1.30), (7800, 5170, 2.20),
                     (7800, 5600, 2.20)], 0.020, g.LIGHT, 11, 12)
g.lines.append('world(top="#faf7f0",horizon="#faf7f0",bottom="#faf7f0",strength=0.9)')
g.lines.append('light("sun",at=(-8,-10,14),look=(0,0,0),power=4.2,color=(1,0.96,0.90))')
g.lines.append("camera((0,-6,1.0),(0,0,0.8),fov=30)")
g.lines.append("render(size=(900,600),spp=16,frames=1,fps=12,ground=false,exposure=1.05)")
out = os.path.join(os.path.dirname(os.path.abspath(__file__)), "plate_closeup.pipe")
open(out, "w").write("\n".join(g.lines) + "\n")
print(out, len(g.lines))
