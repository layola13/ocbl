#!/usr/bin/env python3
"""Oracle exporter: dump the film generator's constraint scene as JSON
for the OCaml constraint engine (src/constraint_engine.ml).
Python remains the oracle; OCaml must reproduce the same counts."""
import json, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gen_2d_to_3d as g

NAMES = """ACCESS_PANELS BEAMS BEAM_BOTTOM CABINETS CAMERA_KEYS CEILING_BANDS
CEILING_BAND_Z CEILING_PANELS CEILING_PANEL_Z COLD CONSOLE_RECT CONSOLE_TOP
COUNTER_TOP COVE_STRIPS COVE_Z DB_FEED DOORS DOWNLIGHTS DRAIN_DROPS
DRAIN_GUARD_SLOT_MM DRAIN_ROUTES DRY_FIXTURES ELEC ELEC_ROUTES ELEC_Z
EXHAUST_DUCTS FLOOR_DRAINS FLUE_CHECK_VALVE FLUE_SHAFT FRIDGE_RECT
GAS_DETECTOR GAS_ROUTE_HEATER GAS_ROUTE_STOVE GAS_VALVES HEAT HEATING_ZONES
HOOD_RECT HOT IP44_SOCKETS IP44_SWITCHES KITCHEN_ZONE LAMPS LIGHT
LIGHT_ROUTES NETWORK_PLATES NETWORK_ROUTE PENETRATIONS PPR_ROUTES
RETURN_DUCTS SHOWER_ZONES SINK_RECT SOCKETS SOCKET_FEEDS SPARE_CONDUITS
STOVE_RECT SUPPLY_DUCTS SWITCHES SWITCH_FEEDS TOE_KICKS TV_RECT TV_Z VENTS
VENT_MESH VENT_MESH_APERTURE_MM WALLS WARDROBES WET_ZONES WP_UPTURNS
CEILING_SLABS CEILING_Z DUCT_BULKHEADS ROOMS REVEAL_S T_END WALL_TYPES
WALL_COLORS_3D WALL_FILL_PLAN DEMOLITION SCALE_RATIO SCALE_BAR_SEG_MM
UNDERLAY_OPACITY SCALE_ANIM_S WARDROBE_BUILD WARDROBE_FRONTS
WARDROBE_H DOOR_COLORS MAIN_BATH_DOOR AO_STRENGTH AO_TAPS
CEILING_OPAQUE CEILING_CUTAWAY FILM_PASSES CONCEALED_IN_FINISHED_PASS XRAY_OVERLAY SHIFT_KEYS""".split()

def conv(v):
    if isinstance(v, (set, frozenset)): return sorted(conv(x) for x in v)
    if isinstance(v, (list, tuple)): return [conv(x) for x in v]
    if isinstance(v, dict): return {str(k): conv(x) for k, x in v.items()}
    return v

scene = {n: conv(getattr(g, n)) for n in NAMES}
scene["COILS"] = conv([g.heating_coil(z) for z in g.HEATING_ZONES])
out = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                   "concealed_scene.json")
with open(out, "w") as f:
    json.dump(scene, f, ensure_ascii=False)
print(out, os.path.getsize(out), "keys", len(scene))
