# Scene display-list format （场景显示列表格式规范） v1

The 2D engine scene is a **recorded display list**: scene code calls
the canvas API (`vector_engine.Recorder`), each call becomes one op,
and the same op list replays to SVG (`SvgCanvas`), PNG (PIL raster,
same geometry) and animated SVG. This document specifies the JSON
serialisation of that list. Implementation:
`vector_engine.ops_to_scene_dict / scene_dict_to_ops /
export_scene_json / import_scene_json`; test `test_scene_format.py`;
example `floorplan_hq160.json` (673 ops).

## Top level

```json
{
  "format": "blender-plugin-scene-display-list",
  "version": 1,
  "name": "floorplan_hq160",
  "units": "mm",
  "coordinate": {
    "origin": "top-left", "x": "right", "y": "down",
    "angle_unit": "degree", "angle_zero": "east",
    "angle_positive": "clockwise"
  },
  "canvas": {"width": 17000, "height": 16800, "background": "#faf7f0"},
  "ops": [ ... ]
}
```

- `format` / `version`: required. Importers reject an unknown format
  or version loudly (`ValueError`); there is no silent fallback.
- `units`: scene user units. Floorplans use `"mm"` (true millimetres
  of the drawn geometry). Other scenes may declare `"px"`; the unit
  is a label for interpretation, geometry numbers are unitless.
- `coordinate.origin`: `"top-left"` of the canvas; `x` grows right,
  `y` grows **down** (screen/SVG convention). Angles are degrees,
  0 = east, positive clockwise (so a door swing arc from 0 to 90
  sweeps east -> south).
- `canvas.width/height`: canvas size in scene units.
  `canvas.background`: `#rrggbb` fill painted before op 0.
- Coordinates in ops are **canvas coordinates** (already offset).
  Example: in `gen_floorplan_hq.py` plan mm are offset by
  `OX=1500, OY=2550` before recording, so the plan's (0,0) corner is
  op coordinate (1500, 2550), not (0,0).

## Units: mm vs px

- SVG: `viewBox="0 0 width height"` in scene units (mm for plans);
  the `width/height` attributes written by `SvgCanvas.save` are
  `width//8` px display size only — geometry stays in mm.
- PNG: PIL raster at `scale` px per scene unit (HQ plan 0.14,
  i.e. 17000mm -> 2380px). Scale is a render parameter, not stored
  in the scene.
- Stroke widths and font sizes are in scene units (mm), so they
  scale with the drawing.

## Op object

```json
{
  "id": "op-0000",
  "seq": 0,
  "section": "title",
  "layer": "title",
  "kind": "text",
  "geometry": {"x": 500, "y": 620, "text": "南向四居 / 160 m²"},
  "style": {"font_size": 640, "anchor": "left", "bold": true}
}
```

- `id`: stable `"op-%04d"` from `seq`. `seq`: draw order (z-order);
  later ops paint over earlier ones. Replay order = array order.
- `section` / `layer`: same value; the Recorder section mark active
  when the op was recorded (e.g. `title`, `floors`, `furniture`,
  `walls`, `windows`, `doors`, `labels`, `dims`, `footer` in the HQ
  plan). Animation schedulers key off section; `layer` is the
  alias for layer-oriented consumers.
- `kind`, `geometry`, `style`: below. Unknown kinds or style keys
  are rejected loudly on import/export.

## Kinds and geometry

| kind | geometry fields | notes |
|---|---|---|
| `rect` | `x, y, width, height` | top-left corner; `style.radius` = corner radius |
| `ellipse` | `x, y, width, height` | bounding box |
| `circle` | `cx, cy, radius` | import alias -> ellipse `width=height=2*radius`; export always writes `ellipse` |
| `line` | `x1, y1, x2, y2` | |
| `polygon` | `points: [[x,y],...]` | closed, filled/stroked |
| `arc` | `cx, cy, radius, start_angle, end_angle` | degrees, 0=east, clockwise positive; stroke only |
| `text` | `x, y, text` | baseline anchor point, see `style.anchor` |
| `text_rot` | `x, y, text` | rotated -90 degrees about (x,y) (vertical dimension labels) |
| `path` | `commands: [["M",x,y],["L",x,y],["C",x1,y1,x2,y2,x,y],["Q",x1,y1,x,y],["Z"]]` | bezier path, flattened on replay |

Not serialisable in v1: `image` ops (they hold a raster object);
export raises `ValueError` rather than dropping them.

## Style fields

| field | applies to | meaning |
|---|---|---|
| `fill` | rect/ellipse/polygon/path/text | `#rrggbb`; absent = no fill (text defaults ink) |
| `stroke` | shapes/line/arc | `#rrggbb`; absent = no stroke |
| `stroke_width` | stroked kinds | scene units (mm) |
| `opacity` | all | 0..1; honoured by animation `alpha_fn`, stripped on plain replay |
| `radius` | rect | corner radius, scene units |
| `font_size` | text/text_rot | scene units (mm cap height scale) |
| `anchor` | text | `left` / `middle` / `right` (default middle) |
| `bold` | text | boolean |

Colours are lowercase `#rrggbb` strings as recorded.

## Round-trip guarantee

`test_scene_format.py`: records the HQ floorplan scene (673 ops),
exports `floorplan_hq160.json`, reimports it, and asserts
(1) re-exported JSON data is identical, (2) replayed SVG elements
are identical element-for-element to the direct replay, and
(3) every replayed element appears in the shipped
`floorplan_hq160.svg`. Numbers round-trip through JSON float/int
exactly for the values scenes produce (SVG emission rounds to
integers, so sub-mm float noise cannot change geometry).

## Versioning

`version: 1` is the first serialised form. A future incompatible
change increments `version`; importers must reject versions they do
not understand. Additive optional fields may appear within v1 only
if old importers ignoring them still render identical geometry.
