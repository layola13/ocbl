"""Wall corners project to identical pixels in 2D plan and 3D top view."""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import camera2d3d as cam

# Exterior wall centreline corners + balcony corners (plan mm),
# same geometry gen_floorplan_hq.py draws and gen_2d_to_3d.py extrudes.
CORNERS = [(0, 0), (14400, 0), (14400, 10600), (0, 10600),
           (5750, 10600), (5750, 12200), (10350, 12200), (10350, 10600),
           (3650, 4150), (10750, 4650), (5000, 10600)]
# Outer wall faces (ext thickness 260): NW outer corner etc.
OUTER = [(-130, -130), (14530, -130), (14530, 10730), (-130, 10730)]


def main():
    worst = 0.0
    for x, y in CORNERS + OUTER:
        p2 = cam.plan_to_pixel(x, y)
        p3 = cam.world_to_pixel(*cam.plan_to_world(x, y))
        err = max(abs(p2[0] - p3[0]), abs(p2[1] - p3[1]))
        worst = max(worst, err)
        assert err < 1e-9, (x, y, p2, p3)
    assert abs(cam.ORTHO_EXTENT_M - 17.0) < 1e-12
    # Building outer bbox in pixels (the registration target).
    xs = [cam.plan_to_pixel(x, y)[0] for x, y in OUTER]
    ys = [cam.plan_to_pixel(x, y)[1] for x, y in OUTER]
    print(f"PASS {len(CORNERS)+len(OUTER)} corners identical, "
          f"worst err {worst:.2e} px")
    print(f"outer bbox x {min(xs):.1f}..{max(xs):.1f} "
          f"y {min(ys):.1f}..{max(ys):.1f}")
    print(f"ortho extent {cam.ORTHO_EXTENT_M} m, look {cam.LOOK}, "
          f"eye {cam.EYE_TOP}, pad_y {cam.PAD_Y:.2f}")


if __name__ == "__main__":
    main()
