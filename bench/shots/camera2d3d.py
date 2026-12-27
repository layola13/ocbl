"""Shared 2D/3D camera model: one projection for plan and 3D top view.

No manual calibration anywhere: every number below is derived from the
2D canvas definition, and both generators (2D stroke film, 3D scene)
import this module.

Coordinate systems
------------------
plan mm   : floorplan geometry, x east, y south, origin at the NW
            corner of the main rectangle (gen_floorplan_hq layout).
canvas mm : 2D drawing canvas, plan offset by (OX, OY); title block
            and dimensions live in the margins.  Canvas W x H mm.
pixel     : film frame, SIZE x SIZE.  The canvas is scaled by
            SIZE / W (width-driven) and padded vertically to square.
world m   : 3D scene, X east, Y north, Z up, origin at plan centre
            (CX, CY) mm.

Projection (the one function both sides use)
--------------------------------------------
    px = (x + OX) * SIZE / W
    py = (y + OY) * SIZE / W + PAD_Y
    X  = (x - CX) / 1000
    Y  = -(y - CY) / 1000

The 3D top camera is orthographic with vertical extent
    ORTHO_EXTENT_M = SIZE / (SIZE / W * 1000) = W / 1000   (= 17.0 m)
looking at the world point that projects to the frame centre.
With that, a wall corner at plan (x, y) lands on exactly the same
pixel in the 2D plan and in the 3D top view (test_camera2d3d.py).
"""
# 2D canvas definition (gen_floorplan_hq.py)
OX, OY = 1500.0, 2550.0          # plan -> canvas offset, mm
W, H = 17000.0, 16800.0          # canvas size, mm
# film frame
SIZE = 720
SCALE = SIZE / W                 # px per canvas mm
PAD_Y = (SIZE - H * SCALE) / 2   # vertical pad to square, px
# 3D world origin in plan mm (gen_2d_to_3d.py)
CX, CY = 7200.0, 5300.0


def plan_to_pixel(x, y):
    """Plan mm -> film pixel (2D engine projection)."""
    return ((x + OX) * SCALE, (y + OY) * SCALE + PAD_Y)


def plan_to_world(x, y):
    """Plan mm -> 3D world m (X east, Y north)."""
    return ((x - CX) / 1000.0, -(y - CY) / 1000.0)


def world_to_pixel(X, Y):
    """3D world m -> film pixel under the registered top camera.

    This is the 3D engine's orthographic projection with the shared
    parameters below, written out so tests can assert it equals
    plan_to_pixel for the same geometry.
    """
    px = SIZE / 2 + (X - LOOK[0]) * PX_PER_M
    py = SIZE / 2 - (Y - LOOK[1]) * PX_PER_M
    return (px, py)


PX_PER_M = SCALE * 1000.0                    # 42.3529... px per metre
ORTHO_EXTENT_M = SIZE / PX_PER_M             # = W/1000 = 17.0 m exactly

# World point at frame centre: invert plan_to_pixel(SIZE/2, SIZE/2).
_cx = (SIZE / 2) / SCALE - OX               # plan x at centre = 7000
_cy = (SIZE / 2 - PAD_Y) / SCALE - OY       # plan y at centre = 5855.9
LOOK = plan_to_world(_cx, _cy)               # (-0.2, -0.5559)
# Eye directly above LOOK, offset 0.5 m south so the camera up vector
# (cross of fwd with world Z in the engine) points north, matching
# the 2D plan orientation.  Orthographic: height does not affect
# scale or registration.
EYE_TOP = (LOOK[0], LOOK[1] - 0.5, 40.0)
LOOK_TOP = (LOOK[0], LOOK[1], 0.0)
