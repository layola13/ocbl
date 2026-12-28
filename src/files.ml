(* files.ml — 1:1 counterpart of upstream bob src/files.rt (954 lines).
   The file formats beside GLB, OBJ, STL and 3MF: what is fixed of
   each is a pattern (upstream files.txt, embedded below; 3MF's is
   lines.txt pattern 3) which [fill] goes through; the solids of a
   STEP file and the SVG drawing are made here. Material/pivot/UV
   surfaces upstream takes from export.rt are local records here;
   zip is upstream export.zip (3MF deflated, USDZ stored with the
   64-byte alignment gap in both headers). *)

open Math

type material = {
  mname : string;
  color : v3;
  color2 : v3;
  shader : string;
  metallic : float;
  roughness : float;
  alpha : float;
  transmission : float;
  emissive : v3;
  emission_strength : float;
}

let default_material =
  { mname = ""; color = v3 0.8 0.8 0.8; color2 = v3 0.8 0.8 0.8;
    shader = ""; metallic = 0.; roughness = 0.5; alpha = 1.;
    transmission = 0.; emissive = zero; emission_strength = 0. }

type part = { pname : string; mesh : Mesh.mesh; mat : material }

type shaded = {
  mutable pos : v3 array;
  mutable nrm : v3 array;
  mutable idx : int array;
}

let no_mesh () = { pos = [||]; nrm = [||]; idx = [||] }

(* pattern numbers, as upstream *)
let step_pat = 7
let vertex_pat = 12
let edge_pat = 13
let side_pat = 14
let loop_pat = 15
let plane_pat = 16
let face_pat = 17
let shell_pat = 18
let hollow_pat = 19
let solid_pat = 20
let voids_pat = 21
let styled_pat = 22
let mf3_pat = 3
let ply_pat = 23
let drawing_pat = 30
let end_pat = 33

(* lists in known *)
let twin_l = 0
let flat_l = 1
let edges_l = 6
let piece_l = 2
let made_l = 4
let leave_l = 5
let first_l = 3

let patterns : (int * string) list =
  [ (3, "[Content_Types].xml~f<?xml version=\"1.0\" encoding=\"UTF-8\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"model\" ContentType=\"application/vnd.ms-package.3dmanufacturing-3dmodel+xml\"/></Types>~f_rels/.rels~f<?xml version=\"1.0\" encoding=\"UTF-8\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"m\" Target=\"/3D/3dmodel.model\" Type=\"http://schemas.microsoft.com/3dmanufacturing/2013/01/3dmodel\"/></Relationships>~f3D/3dmodel.model~f<?xml version=\"1.0\" encoding=\"UTF-8\"?><model unit=\"millimeter\" xmlns=\"http://schemas.microsoft.com/3dmanufacturing/core/2015/02\"><resources><basematerials id=\"1\">~p<base name=\"~m\" displaycolor=\"#~H\"/>~)</basematerials>~p~h<object id=\"~J\" name=\"~N\" pid=\"1\" pindex=\"~i\"><mesh><vertices>~v<vertex x=\"~x\" y=\"~y\" z=\"~z\"/>~)</vertices><triangles>~t<triangle v1=\"~x\" v2=\"~y\" v3=\"~z\"/>~)</triangles></mesh></object>~)</resources><build>~p<item objectid=\"~J\"/>~)</build></model>");
    (7, "ISO-10303-21;~;HEADER;~;FILE_DESCRIPTION((''),'2;1');~;FILE_NAME('','1980-01-01T00:00:00',(''),(''),'bob','bob','');~;FILE_SCHEMA(('AUTOMOTIVE_DESIGN { 1 0 10303 214 1 1 1 1 }'));~;ENDSEC;~;DATA;~;#1=APPLICATION_CONTEXT('');~;#2=APPLICATION_PROTOCOL_DEFINITION('international standard','automotive_design',2000,#1);~;#3=PRODUCT_CONTEXT('',#1,'mechanical');~;#4=PRODUCT_DEFINITION_CONTEXT('part definition',#1,'design');~;#5=(LENGTH_UNIT()NAMED_UNIT(*)SI_UNIT(.MILLI.,.METRE.));~;#6=(NAMED_UNIT(*)PLANE_ANGLE_UNIT()SI_UNIT($,.RADIAN.));~;#7=(NAMED_UNIT(*)SI_UNIT($,.STERADIAN.)SOLID_ANGLE_UNIT());~;#8=UNCERTAINTY_MEASURE_WITH_UNIT(LENGTH_MEASURE(1.E-5),#5,'','');~;#9=(GEOMETRIC_REPRESENTATION_CONTEXT(3)GLOBAL_UNCERTAINTY_ASSIGNED_CONTEXT((#8))GLOBAL_UNIT_ASSIGNED_CONTEXT((#5,#6,#7))REPRESENTATION_CONTEXT('',''));~;#10=CARTESIAN_POINT('',(0.,0.,0.));~;#11=DIRECTION('',(0.,0.,1.));~;#12=DIRECTION('',(1.,0.,0.));~;#13=AXIS2_PLACEMENT_3D('',#10,#11,#12);~;");
    (8, "~#1=COLOUR_RGB('',~C~x,~y,~z);~;~#2=FILL_AREA_STYLE_COLOUR('',~#1);~;~#3=FILL_AREA_STYLE('',(~#2));~;~#4=SURFACE_STYLE_FILL_AREA(~#3);~;~#5=SURFACE_SIDE_STYLE('',(~#4));~;~#6=SURFACE_STYLE_USAGE(.BOTH.,~#5);~;~#7=PRESENTATION_STYLE_ASSIGNMENT((~#6));~;");
    (9, "~#1=PRODUCT(~S,~S,'',(#3));~;~#2=PRODUCT_DEFINITION_FORMATION('','',~#1);~;~#3=PRODUCT_DEFINITION('design','',~#2,#4);~;~#4=PRODUCT_DEFINITION_SHAPE('','',~#3);~;~#5=ADVANCED_BREP_SHAPE_REPRESENTATION('',(#13~A),#9);~;~#6=SHAPE_DEFINITION_REPRESENTATION(~#4,~#5);~;~#7=PRODUCT_RELATED_PRODUCT_CATEGORY('part','',(~#1));~;~#8=MECHANICAL_DESIGN_GEOMETRIC_PRESENTATION_REPRESENTATION('',(~B),#9);~;");
    (10, "#14=PRODUCT('assembly','assembly','',(#3));~;#15=PRODUCT_DEFINITION_FORMATION('','',#14);~;#16=PRODUCT_DEFINITION('design','',#15,#4);~;#17=PRODUCT_DEFINITION_SHAPE('','',#16);~;#18=SHAPE_REPRESENTATION('',(#13),#9);~;#19=SHAPE_DEFINITION_REPRESENTATION(#17,#18);~;#20=PRODUCT_RELATED_PRODUCT_CATEGORY('part','',(#14));~;");
    (11, "~#9=NEXT_ASSEMBLY_USAGE_OCCURRENCE('~i',~S,'',#16,~#3,$);~;~#10=PRODUCT_DEFINITION_SHAPE('','',~#9);~;~#11=ITEM_DEFINED_TRANSFORMATION('','',#13,#13);~;~#12=(REPRESENTATION_RELATIONSHIP('','',~#5,#18)REPRESENTATION_RELATIONSHIP_WITH_TRANSFORMATION(~#11)SHAPE_REPRESENTATION_RELATIONSHIP());~;~#13=CONTEXT_DEPENDENT_SHAPE_REPRESENTATION(~#12,~#10);~;");
    (12, "~=CARTESIAN_POINT('',(~x,~y,~z));~;~=VERTEX_POINT('',~-1);~;");
    (13, "~=DIRECTION('',(~x,~y,~z));~;~=VECTOR('',~-1,1.);~;~=LINE('',#~a,~-1);~;~=EDGE_CURVE('',#~b,#~c,~-1,.T.);~;");
    (14, "~=ORIENTED_EDGE('',*,*,#~a,.~q.);~;");
    (15, "~=EDGE_LOOP('',(~&));~;~=FACE_~qBOUND('',~-1,.T.);~;");
    (16, "~=DIRECTION('',(~x,~y,~z));~;~=AXIS2_PLACEMENT_3D('',#~a,~-1,$);~;~=PLANE('',~-1);~;");
    (17, "~=ADVANCED_FACE('',(~&),#~a,.T.);~;");
    (18, "~=CLOSED_SHELL('',(~&));~;");
    (19, "~=ORIENTED_CLOSED_SHELL('',*,#~a,.T.);~;");
    (20, "~=MANIFOLD_SOLID_BREP(~S,#~a);~;");
    (21, "~=BREP_WITH_VOIDS(~S,#~a,(~&));~;");
    (22, "~=STYLED_ITEM('',(#~b),~-1);~;");
    (23, "~p~h~)ply~;format ascii 1.0~;comment bob~;element vertex ~V~;property double x~;property double y~;property double z~;property uchar red~;property uchar green~;property uchar blue~;element face ~T~;property list uchar uint vertex_indices~;end_header~;~0~p~h~v~x ~y ~z ~D~x ~y ~z~;~)~)~0~p~h~t3 ~x ~y ~z~;~)~)");
    (24, "~p~h~)OFF~;~V ~T 0~;~0~p~h~v~x ~y ~z~;~)~)~0~p~h~t3 ~x ~y ~z~;~)~)");
    (25, "<?xml version=\"1.0\"?>~;<amf unit=\"millimeter\" version=\"1.1\">~;~p<material id=\"~j\"><metadata type=\"name\">~N</metadata><color><r>~C~x</r><g>~y</g><b>~z</b></color></material>~;~)~p~h<object id=\"~i\"><metadata type=\"name\">~N</metadata><mesh><vertices>~;~v<vertex><coordinates><x>~x</x><y>~y</y><z>~z</z></coordinates></vertex>~;~)</vertices><volume materialid=\"~j\">~;~t<triangle><v1>~x</v1><v2>~y</v2><v3>~z</v3></triangle>~;~)</volume></mesh></object>~;~)</amf>~;");
    (26, "<?xml version=\"1.0\"?>~;<COLLADA xmlns=\"http://www.collada.org/2005/11/COLLADASchema\" version=\"1.4.1\"><asset><created>1980-01-01T00:00:00Z</created><modified>1980-01-01T00:00:00Z</modified><unit name=\"meter\" meter=\"1\"/><up_axis>Y_UP</up_axis></asset>~;<library_effects>~p<effect id=\"e~i\"><profile_COMMON><technique sid=\"t\"><lambert><emission><color>~E~x ~y ~z 1</color></emission><diffuse><color>~C~x ~y ~z 1</color></diffuse><transparent opaque=\"A_ONE\"><color>1 1 1 1</color></transparent><transparency><float>~M~z</float></transparency></lambert></technique></profile_COMMON></effect>~;~)</library_effects>~;<library_materials>~p<material id=\"m~i\"><instance_effect url=\"#e~i\"/></material>~;~)</library_materials>~;<library_geometries>~p~h<geometry id=\"g~i\" name=\"~N\"><mesh>~;<source id=\"p~i\"><float_array id=\"pa~i\" count=\"~W\">~v~x ~y ~z ~)</float_array><technique_common><accessor source=\"#pa~i\" count=\"~V\" stride=\"3\"><param name=\"X\" type=\"float\"/><param name=\"Y\" type=\"float\"/><param name=\"Z\" type=\"float\"/></accessor></technique_common></source>~;<source id=\"n~i\"><float_array id=\"na~i\" count=\"~W\">~n~x ~y ~z ~)</float_array><technique_common><accessor source=\"#na~i\" count=\"~V\" stride=\"3\"><param name=\"X\" type=\"float\"/><param name=\"Y\" type=\"float\"/><param name=\"Z\" type=\"float\"/></accessor></technique_common></source>~;<vertices id=\"v~i\"><input semantic=\"POSITION\" source=\"#p~i\"/><input semantic=\"NORMAL\" source=\"#n~i\"/></vertices><triangles count=\"~T\" material=\"m\"><input semantic=\"VERTEX\" source=\"#v~i\" offset=\"0\"/><p>~t~x ~y ~z ~)</p></triangles></mesh></geometry>~;~)</library_geometries>~;<library_visual_scenes><visual_scene id=\"s\">~p<node id=\"~I\" name=\"~N\"><translate>~P~x ~y ~z</translate><instance_geometry url=\"#g~i\"><bind_material><technique_common><instance_material symbol=\"m\" target=\"#m~i\"/></technique_common></bind_material></instance_geometry></node>~;~)</visual_scene></library_visual_scenes><scene><instance_visual_scene url=\"#s\"/></scene></COLLADA>~;");
    (27, "<?xml version=\"1.0\"?>~;<X3D profile=\"Interchange\" version=\"3.3\"><Scene>~;~p~h<Transform DEF=\"~I\" translation=\"~P~x ~y ~z\"><Shape><Appearance><Material diffuseColor=\"~C~x ~y ~z\" emissiveColor=\"~E~x ~y ~z\" transparency=\"~U~z\" shininess=\"~y\"/></Appearance>~;<IndexedTriangleSet index=\"~t~x ~y ~z ~)\">~;<Coordinate point=\"~v~x ~y ~z ~)\"/>~;<Normal vector=\"~n~x ~y ~z ~)\"/></IndexedTriangleSet></Shape></Transform>~;~)</Scene></X3D>~;");
    (28, "#VRML V2.0 utf8~;~p~hDEF ~I Transform{translation ~P~x ~y ~z children Shape{appearance Appearance{material Material{diffuseColor ~C~x ~y ~z emissiveColor ~E~x ~y ~z transparency ~U~z shininess ~y}}~;geometry IndexedFaceSet{coord Coordinate{point[~v~x ~y ~z,~)]}~;normal Normal{vector[~n~x ~y ~z,~)]}~;coordIndex[~t~x ~y ~z -1,~)]}}}~;~)");
    (29, "#usda 1.0~;(~;defaultPrim=\"model\"~;metersPerUnit=1~;upAxis=\"Y\"~;)~;def Xform \"model\"(kind=\"component\"){~;~p~hdef Xform \"~I\"(displayName=~Q){~;double3 xformOp:translate=(~P~x,~y,~z)~;uniform token[] xformOpOrder=[\"xformOp:translate\"]~;def Mesh \"~I\"(prepend apiSchemas=[\"MaterialBindingAPI\"]){~;uniform token subdivisionScheme=\"none\"~;rel material:binding=</model/~I/look>~;float3[] extent=[(~l~x,~y,~z),(~u~x,~y,~z)]~;point3f[] points=[~v~,(~x,~y,~z)~)]~;normal3f[] normals=[~n~,(~x,~y,~z)~)](interpolation=\"vertex\")~;int[] faceVertexCounts=[~t~,3~)]~;int[] faceVertexIndices=[~t~,~x,~y,~z~)]~;}~;def Material \"look\"{~;token outputs:surface.connect=</model/~I/look/s.outputs:surface>~;def Shader \"s\"{~;uniform token info:id=\"UsdPreviewSurface\"~;color3f inputs:diffuseColor=(~L~x,~y,~z)~;color3f inputs:emissiveColor=(~E~x,~y,~z)~;float inputs:metallic=~M~x~;float inputs:roughness=~y~;float inputs:opacity=~z~;token outputs:surface~;}~;}~;}~;~)}~;");
    (30, "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~xmm\" height=\"~ymm\" viewBox=\"0 0 ~x ~y\" style=\"background:#fff\"><style>path{fill:none;stroke:#000;stroke-width:.35}.h{stroke-width:.18;stroke-dasharray:1.2 1}.d{stroke-width:.13;marker-start:url(#a);marker-end:url(#a)}text{font:3.5px sans-serif;text-anchor:middle}</style><marker id=\"a\" refX=\"18\" refY=\"6\" markerWidth=\"18\" markerHeight=\"12\" orient=\"auto-start-reverse\"><path d=\"M0 0L18 6L0 12z\" style=\"fill:#000;stroke:none\"/></marker>~;");
    (31, "<g transform=\"translate(~x ~y)\"><path class=\"h\" d=\"~A\"/>~;<path d=\"~B\"/></g>~;");
    (32, "<g transform=\"translate(~x ~y) rotate(~z)\"><path class=\"d\" d=\"M0 0H~A\"/><text x=\"~B\" y=\"-1\">~k</text></g>~;");
    (33, "ENDSEC;~;END-ISO-10303-21;~;") ]


let pattern k = List.assoc k patterns

(* ---- small helpers copied from export/text/render ---- *)
let clamp x lo hi = max lo (min hi x)
let srgb x =
  if x <= 0.0031308 then 12.92 *. x
  else 1.055 *. (x ** (1. /. 2.4)) -. 0.055
let srgb4 x = Float.round (clamp (srgb x) 0. 1. *. 1e4) /. 1e4
let srgb3 c = v3 (srgb4 c.x) (srgb4 c.y) (srgb4 c.z)
let yup p = v3 p.x p.z (-.p.y)
let mean_color mt =
  if mt.shader = "" then mt.color else mul (add mt.color mt.color2) 0.5

let put_hex buf v =
  let d = "0123456789ABCDEF" in
  Buffer.add_char buf d.[(v lsr 4) land 15];
  Buffer.add_char buf d.[v land 15]

let put_channel buf x =
  put_hex buf (int_of_float (Float.round (clamp (srgb x) 0. 1. *. 255.)))

let xml_escape s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;"
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let quoted s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* STEP quoted text: non-ASCII by code point *)
let step_quoted buf s =
  Buffer.add_char buf '\'';
  let i = ref 0 in
  while !i < String.length s do
    let c = Char.code s.[!i] in
    if c >= 0x20 && c < 0x7f then begin
      if s.[!i] = '\'' then Buffer.add_char buf '\'';
      if s.[!i] = '\\' then Buffer.add_char buf '\\';
      Buffer.add_char buf s.[!i];
      incr i
    end else begin
      (* decode one UTF-8 code point *)
      let cp, n =
        if c >= 0xf0 && !i + 3 < String.length s then
          ((c land 7) lsl 18 lor (Char.code s.[!i+1] land 63) lsl 12
           lor (Char.code s.[!i+2] land 63) lsl 6
           lor (Char.code s.[!i+3] land 63), 4)
        else if c >= 0xe0 && !i + 2 < String.length s then
          ((c land 15) lsl 12 lor (Char.code s.[!i+1] land 63) lsl 6
           lor (Char.code s.[!i+2] land 63), 3)
        else if c >= 0xc0 && !i + 1 < String.length s then
          ((c land 31) lsl 6 lor (Char.code s.[!i+1] land 63), 2)
        else (c, 1)
      in
      Buffer.add_string buf "\\X4\\";
      for k = 0 to 3 do
        put_hex buf ((cp lsr (24 - k * 8)) land 255)
      done;
      Buffer.add_string buf "\\X0\\";
      i := !i + n
    end
  done;
  Buffer.add_char buf '\''

(* Dot: number rounded to 1/fine, point forced if asked *)
let dot_num buf x fine force_point =
  let v = Float.round (x *. fine) /. fine +. 0. in
  let s =
    if v = Float.round v && abs_float v < 1e15 then
      Printf.sprintf "%.0f" v
    else begin
      let s = Printf.sprintf "%.9g" v in s
    end
  in
  Buffer.add_string buf s;
  if force_point && not (String.contains s '.')
     && not (String.contains s 'e') then Buffer.add_char buf '.'

let extent vs =
  let lo = ref (v3 1e300 1e300 1e300) and hi = ref (v3 (-1e300) (-1e300) (-1e300)) in
  Array.iter (fun p -> lo := vmin !lo p; hi := vmax !hi p) vs;
  (!lo, !hi)

let unit_mm unit =
  let u = String.lowercase_ascii (String.trim unit) in
  let at i = if i < String.length u then u.[i] else '\000' in
  match (at 0, at 1, at 2) with
  | 'u', _, _ | 'm', 'i', 'c' -> 0.001
  | 'm', ('m' | 'i'), _ -> 1.
  | 'c', _, _ -> 10.
  | 'i', _, _ -> 25.4
  | 'f', _, _ -> 304.8
  | _ -> 1000.

(* shade + weld: flat-shaded corners welded by position+normal *)
let shade_weld (m : Mesh.mesh) =
  let vs, ts = Mesh.tri_mesh m in
  let pos = ref [] and nrm = ref [] and idx = ref [] in
  let tbl = Hashtbl.create 1024 in
  let corner vi n =
    let p = vs.(vi) in
    let key = (p.x, p.y, p.z, n.x, n.y, n.z) in
    match Hashtbl.find_opt tbl key with
    | Some i -> i
    | None ->
      let i = List.length !pos in
      Hashtbl.add tbl key i;
      pos := p :: !pos; nrm := n :: !nrm; i
  in
  List.iter
    (fun (a, b, c) ->
      let n = norm (cross (sub vs.(b) vs.(a)) (sub vs.(c) vs.(a))) in
      idx := corner c n :: corner b n :: corner a n :: !idx)
    ts;
  { pos = Array.of_list (List.rev !pos);
    nrm = Array.of_list (List.rev !nrm);
    idx = Array.of_list (List.rev !idx) }

(* solid check, as export.solid *)
let solid_why kind name (m : Mesh.mesh) =
  let r = Mesh.report m in
  let v = r.Mesh.volume in
  let leaks = (not r.Mesh.watertight) && r.Mesh.tris > 0 in
  if leaks || not (Float.is_finite v) || v <= 0. then
    if leaks then
      Printf.sprintf
        "%s: part '%s' is not watertight (%d open and %d non-manifold edges)"
        kind name r.Mesh.boundary r.Mesh.nonmanifold
    else
      Printf.sprintf "%s: part '%s' is empty, flat or inside out"
        kind name
  else ""

(* upstream export.zip: deflated if small, else stored starting at
   a multiple of 64 bytes (USDZ), gap headed 0x86 0x19 in both the
   local and the central header *)
let crc_table = lazy (
  Array.init 256 (fun i ->
    let c = ref i in
    for _ = 1 to 8 do
      c := if !c land 1 <> 0 then 0xedb88320 lxor (!c lsr 1) else !c lsr 1
    done;
    !c))

let crc32 s =
  let c = ref 0xffffffff in
  String.iter
    (fun ch ->
      c := (Lazy.force crc_table).((!c lxor Char.code ch) land 255) lxor (!c lsr 8))
    s;
  !c lxor 0xffffffff

let zip files small =
  let out = Buffer.create 1024 and dir = Buffer.create 256 in
  let put16 b v =
    Buffer.add_char b (Char.chr (v land 255));
    Buffer.add_char b (Char.chr ((v lsr 8) land 255))
  in
  let put32 b v =
    put16 b (v land 0xffff); put16 b ((v lsr 16) land 0xffff)
  in
  let n = ref 0 in
  let items = String.split_on_char '\001' files in
  let rec go = function
    | name :: data :: rest ->
      incr n;
      let pad =
        if small then 0
        else (98 - ((Buffer.length out + String.length name) land 63)) land 63 lor 64
      in
      let packed = if small then Export.deflate data else data in
      let crc = crc32 data in
      let offset = Buffer.length out in
      put32 out 0x04034b50; put16 out 20; put16 out 0;
      put16 out (if small then 8 else 0);
      put16 out 0; put16 out 0x21;
      put32 out crc; put32 out (String.length packed);
      put32 out (String.length data);
      put16 out (String.length name); put16 out pad;
      Buffer.add_string out name;
      if pad > 0 then begin
        let gap = Bytes.make pad '\000' in
        Bytes.set gap 0 (Char.chr 0x86);
        Bytes.set gap 1 (Char.chr 0x19);
        Bytes.set gap 2 (Char.chr ((pad - 4) land 255));
        Buffer.add_bytes out gap
      end;
      Buffer.add_string out packed;
      put32 dir 0x02014b50; put16 dir 20; put16 dir 20; put16 dir 0;
      put16 dir (if small then 8 else 0); put16 dir 0; put16 dir 0x21;
      put32 dir crc; put32 dir (String.length packed);
      put32 dir (String.length data);
      put16 dir (String.length name);
      put16 dir pad; put16 dir 0; put16 dir 0; put16 dir 0;
      put32 dir 0; put32 dir offset;
      Buffer.add_string dir name;
      if pad > 0 then begin
        let gap = Bytes.make pad '\000' in
        Bytes.set gap 0 (Char.chr 0x86);
        Bytes.set gap 1 (Char.chr 0x19);
        Bytes.set gap 2 (Char.chr ((pad - 4) land 255));
        Buffer.add_bytes dir gap
      end;
      go rest
    | _ -> ()
  in
  go items;
  let dir_start = Buffer.length out in
  Buffer.add_buffer out dir;
  put32 out 0x06054b50; put16 out 0; put16 out 0;
  put16 out !n; put16 out !n;
  put32 out (Buffer.length dir); put32 out dir_start; put16 out 0;
  Buffer.contents out

(* ---- Fill ---- *)
type fill = {
  parts : part array;
  out : Buffer.t;
  mutable part : int;
  mutable at : v3;
  lists : Buffer.t array;
  mutable base : int;
  ids : int array;
  mutable list : int list;
  mutable word : string;
  mutable label : string;
  mutable work : int;
  mutable along : v3;
  mutable sh : shaded;
  mutable from : int;
  mutable known : int array;
  mutable wide : int;
  mutable lots : int list array;
  all : int array;
  mutable start : bool;
  mutable kind : int;
  mutable size : float;
  mutable mid : v3;
  mutable fine : float;
}

let new_fill parts =
  { parts; out = Buffer.create 4096; part = 0; at = zero;
    lists = [| Buffer.create 256; Buffer.create 256 |];
    base = 0; ids = [| 0; 0; 0 |]; list = []; word = ""; label = "";
    work = 0; along = zero; sh = no_mesh (); from = 0;
    known = [||]; wide = 0; lots = [||]; all = [| 0; 0 |];
    start = true; kind = 0; size = 1.; mid = zero; fine = 1e9 }

let place f v =
  mul (if f.kind = 1 then yup (sub v f.mid) else v) f.size

let load f (p : part) =
  f.from <- f.from + Array.length f.sh.pos;
  f.mid <- zero;
  f.sh <-
    (if f.kind = 1 then shade_weld p.mesh
     else
       let vs, ts = Mesh.tri_mesh p.mesh in
       let idx = Array.make (3 * List.length ts) 0 in
       List.iteri
         (fun i (a, b, c) ->
           idx.(3 * i) <- a; idx.(3 * i + 1) <- b; idx.(3 * i + 2) <- c)
         ts;
       { pos = vs; nrm = [||]; idx });
  let n = Array.length f.sh.idx / 3 in
  if f.kind = 0 then begin
    f.all.(0) <- f.from + Array.length f.sh.pos;
    f.all.(1) <- f.all.(1) + n
  end else begin
    f.from <- 0;
    f.all.(0) <- Array.length f.sh.pos;
    f.all.(1) <- n
  end

let ident f name =
  let b = Buffer.create (String.length name + 4) in
  String.iter
    (fun c ->
      if Buffer.length b = 0
         && not ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))
      then Buffer.add_char b 'p';
      Buffer.add_char b
        (if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
            || (c >= '0' && c <= '9') then c else '_'))
    name;
  let s = Buffer.contents b in
  if s <> name then begin
    Buffer.add_string b ("_" ^ string_of_int f.part);
    while Array.exists (fun p -> p.pname = Buffer.contents b) f.parts do
      Buffer.add_char b '_'
    done;
    Buffer.contents b
  end else s

let number f x = dot_num f.out x f.fine (f.base > 0)

let next f what k =
  f.start <- (k = 0);
  f.fine <- (if what = 'n' then 1e4 else if f.kind = 2 then 1e6 else 1e9);
  match what with
  | 'p' -> f.part <- k
  | 'v' -> f.at <- place f f.sh.pos.(k)
  | 'n' -> f.at <- yup f.sh.nrm.(k)
  | _ ->
    let g i = float_of_int (f.sh.idx.(k * 3 + i) + f.from) in
    f.at <- v3 (g 0) (g 1) (g 2)

let rec fill_pat f texts i0 end_ =
  let i = ref i0 in
  let stop = ref false in
  while !i < end_ && not !stop do
    let c = texts.[!i] in
    incr i;
    if c = '~' then begin
      let c = texts.[!i] in
      incr i;
      if c = ')' then stop := true
      else if c = 'p' || c = 'v' || c = 'n' || c = 't' then
        i := rounds f texts c !i end_
      else i := one f texts c !i
    end else Buffer.add_char f.out c
  done;
  !i

and rounds f texts what i end_ =
  let n =
    match what with
    | 'p' -> Array.length f.parts
    | 'v' -> Array.length f.sh.pos
    | 'n' -> Array.length f.sh.nrm
    | _ -> Array.length f.sh.idx / 3
  in
  for k = 0 to n - 1 do
    next f what k;
    ignore (fill_pat f texts i end_)
  done;
  let i = ref i and deep = ref 1 in
  while !deep > 0 && !i < end_ do
    if texts.[!i] = '~' then begin
      incr i;
      match texts.[!i] with
      | ')' -> decr deep
      | 'p' | 'v' | 'n' | 't' -> incr deep
      | _ -> ()
    end;
    incr i
  done;
  !i

and one f texts c i =
  let i = ref i in
  if f.part < Array.length f.parts then begin
    let p = f.parts.(f.part) in
    let mt = p.mat in
    let see =
      v3 mt.metallic mt.roughness (mt.alpha *. (1. -. 0.8 *. mt.transmission))
    in
    let axis = function 'x' -> f.at.x | 'y' -> f.at.y | _ -> f.at.z in
    (match c with
     | ';' -> Buffer.add_char f.out '\n'
     | 'f' -> Buffer.add_char f.out '\001'
     | 'x' | 'y' | 'z' -> number f (axis c)
     | 'i' -> Buffer.add_string f.out (string_of_int f.part)
     | 'j' -> Buffer.add_string f.out (string_of_int (f.part + 1))
     | 'J' -> Buffer.add_string f.out (string_of_int (f.part + 2))
     | 'm' -> Buffer.add_string f.out (xml_escape mt.mname)
     | 'H' ->
       let c = mean_color mt in
       put_channel f.out c.x; put_channel f.out c.y; put_channel f.out c.z
     | 'V' -> Buffer.add_string f.out (string_of_int f.all.(0))
     | 'T' -> Buffer.add_string f.out (string_of_int f.all.(1))
     | 'W' -> Buffer.add_string f.out (string_of_int (f.all.(0) * 3))
     | '0' -> f.sh.pos <- [||]; f.from <- 0
     | 'l' | 'u' ->
       let lo, hi = extent f.sh.pos in
       let a, b = place f lo, place f hi in
       f.at <- (if c = 'l' then vmin a b else vmax a b)
     | 'q' -> Buffer.add_string f.out f.word
     | 'k' -> Buffer.add_string f.out f.label
     | 'a' | 'b' | 'c' ->
       Buffer.add_string f.out
         (string_of_int f.ids.((Char.code c land 31) - 1))
     | '&' ->
       List.iteri
         (fun j k ->
           Buffer.add_string f.out
             ((if j > 0 then ",#" else "#") ^ string_of_int k))
         (List.rev f.list);
       f.list <- []
     | '=' ->
       f.base <- f.base + 1;
       Buffer.add_string f.out ("#" ^ string_of_int f.base ^ "=")
     | '-' ->
       Buffer.add_string f.out
         ("#" ^ string_of_int (f.base - (Char.code texts.[!i] land 15)));
       incr i
     | ',' -> if not f.start then Buffer.add_char f.out ','
     | 'C' -> f.at <- srgb3 (mean_color mt)
     | 'D' ->
       let c = mul (srgb3 (mean_color mt)) 255. in
       f.at <- v3 (Float.round c.x) (Float.round c.y) (Float.round c.z)
     | 'L' -> f.at <- mean_color mt
     | 'E' -> f.at <- mul mt.emissive mt.emission_strength
     | 'M' -> f.at <- see
     | 'U' -> f.at <- sub (v3 1. 1. 1.) see
     | 'P' -> f.at <- mul (yup f.mid) f.size
     | 'S' -> step_quoted f.out p.pname
     | 'N' -> Buffer.add_string f.out (xml_escape p.pname)
     | 'Q' -> Buffer.add_string f.out (quoted p.pname)
     | 'I' -> Buffer.add_string f.out (ident f p.pname)
     | 'h' -> load f p
     | 'A' -> Buffer.add_buffer f.out f.lists.(0)
     | 'B' -> Buffer.add_buffer f.out f.lists.(1)
     | '#' ->
       let n = ref 0 in
       while !i < String.length texts
             && texts.[!i] >= '0' && texts.[!i] <= '9' do
         n := !n * 10 + (Char.code texts.[!i] land 15);
         incr i
       done;
       Buffer.add_string f.out ("#" ^ string_of_int (f.base + !n))
     | _ -> ())
  end;
  !i

let add_pat f k =
  let texts = pattern k in
  ignore (fill_pat f texts 0 (String.length texts))

(* ---- flat faces ---- *)
let after s = if s mod 3 = 2 then s - 2 else s + 1
let under a b = a.x <= b.x && a.y <= b.y && a.z <= b.z

let of_ f k s = if s = max_int then s else f.known.(k * f.wide + s)
let set_ f k s v = f.known.(k * f.wide + s) <- v
let start_v f s = f.sh.idx.(s)
let corner f s = f.sh.pos.(start_v f s)
let way f s = sub (corner f (after s)) (corner f s)
let across f s = cross (way f s) (way f (after s))
let rim f s = of_ f flat_l (of_ f twin_l s) <> of_ f flat_l s

let flats f =
  let m = Array.length f.sh.idx in
  let keys =
    Array.init m (fun s ->
      let a, b = f.sh.idx.(s), f.sh.idx.(after s) in
      (min a b, max a b))
  in
  f.wide <- max m (Array.length f.sh.pos);
  f.known <- Array.make (f.wide * 7) max_int;
  let ord = Array.init m (fun i -> i) in
  (* upstream sort_order is stable: ties keep index order *)
  Array.stable_sort
    (fun a b ->
      let c = compare keys.(a) keys.(b) in
      if c <> 0 then c else compare a b) ord;
  for i = 1 to m - 1 do
    let a, b = ord.(i - 1), ord.(i) in
    let more j = j >= 0 && j < m && keys.(ord.(j)) = keys.(a) in
    if keys.(b) = keys.(a) && f.sh.idx.(a) <> f.sh.idx.(b)
       && not (more (i + 1)) && not (more (i - 2)) then begin
      set_ f twin_l a b; set_ f twin_l b a
    end
  done;
  let tkeys =
    Array.init (m / 3) (fun t -> -.len2 (across f (t * 3)))
  in
  let tord = Array.init (m / 3) (fun i -> i) in
  Array.stable_sort
    (fun a b ->
      let c = compare tkeys.(a) tkeys.(b) in
      if c <> 0 then c else compare a b) tord;
  let lo, hi = extent f.sh.pos in
  let tol = len (sub hi lo) *. 2e-8 in
  let normals = ref [] in
  let level s =
    let a = across f s in
    let wide = len a > tol *. len (way f s) in
    of_ f flat_l s = max_int
    && abs_float (dot (sub (corner f (after (after s))) f.at) f.along) <= tol
    && not (wide && dot a f.along <= 0.)
  in
  Array.iter
    (fun t ->
      let s = t * 3 in
      f.along <- norm (across f s);
      f.at <- corner f s;
      f.list <- [ s ];
      let g = List.length !normals in
      while f.list <> [] do
        let s = List.hd f.list in
        f.list <- List.tl f.list;
        if level s then begin
          let s = ref s in
          for _ = 1 to 3 do
            set_ f flat_l !s g;
            let b = of_ f twin_l !s in
            if b <> max_int then f.list <- b :: f.list;
            s := after !s
          done;
          if List.length !normals = g then normals := f.along :: !normals
        end
      done)
    tord;
  f.sh.nrm <- Array.of_list (List.rev !normals)

(* ---- STEP ---- *)
let put_pat f k a =
  f.ids.(0) <- a;
  add_pat f k;
  f.base

let vertex f v =
  if of_ f made_l v = 0 then begin
    f.at <- f.sh.pos.(v);
    let k = put_pat f vertex_pat 0 in
    set_ f made_l v k
  end;
  of_ f made_l v

let fresh f =
  Buffer.clear f.lists.(0); Buffer.clear f.lists.(1)

(* lots are cons-built (newest first) and ~& reverses, so opening
   one as-is gives upstream append order *)
let open_lot f k =
  let tmp = f.list in
  f.list <- f.lots.(k);
  f.lots.(k) <- tmp

let on_side f s =
  let s = ref (after s) in
  while not (rim f !s) do
    s := after (of_ f twin_l !s)
  done;
  !s

let bends f s t =
  let a, b = way f s, way f t in
  of_ f leave_l (start_v f t) <> 2 || dot a b <= 0.
  || len (cross a b) > 1e-6 *. len a *. len b

let edge f s t =
  let a = vertex f (start_v f s) in
  f.ids.(2) <- vertex f (start_v f t);
  f.ids.(1) <- a;
  f.at <- norm (sub (corner f t) (corner f s));
  put_pat f edge_pat (a - 1)

let outline f from =
  let g = of_ f flat_l from in
  let s = ref from and sum = ref zero in
  let done_ = ref false in
  while not !done_ do
    let e = ref (of_ f edges_l !s) in
    let first = !s in
    let inner = ref false in
    while not !inner do
      set_ f edges_l !s max_int;
      sum := add !sum (cross (corner f !s) (way f !s));
      let t = on_side f !s in
      let last = !s in
      s := t;
      if bends f last t then begin
        f.word <- "F";
        if !e = 0 then begin
          e := edge f first t;
          set_ f edges_l (of_ f twin_l last) !e;
          f.word <- "T"
        end;
        inner := true
      end
    done;
    let k = put_pat f side_pat !e in
    f.list <- k :: f.list;
    if !s = from then done_ := true
  done;
  set_ f first_l g from;
  f.word <- (if dot !sum f.sh.nrm.(g) > 0. then "OUTER_" else "");
  let k = put_pat f loop_pat 0 in
  f.lots.(g) <- k :: f.lots.(g)

let faces f =
  let n = Array.length f.sh.pos and m = Array.length f.sh.idx in
  for k = made_l * f.wide to Array.length f.known - 1 do
    f.known.(k) <- 0
  done;
  for s = 0 to m - 1 do
    if rim f s then begin
      let v = start_v f s in
      set_ f leave_l v (of_ f leave_l v + 1)
    end
  done;
  let g = Array.length f.sh.nrm in
  f.lots <- Array.make (g + n) [];
  for s = 0 to m - 1 do
    if rim f s then begin
      let t = on_side f s in
      if of_ f edges_l t <> max_int && bends f s t then outline f t
    end
  done;
  for i = 0 to g - 1 do
    let s = of_ f first_l i in
    f.at <- f.sh.nrm.(i);
    let v = start_v f s in
    let k = vertex f v - 1 in
    open_lot f i;
    let k = put_pat f plane_pat k in
    let k = put_pat f face_pat k in
    let r = of_ f piece_l v in
    f.lots.(g + r) <- k :: f.lots.(g + r)
  done

let shells_of idx n =
  let parent = Array.init n (fun i -> i) in
  let rec root x =
    if parent.(x) = x then x
    else begin
      let r = root parent.(x) in
      parent.(x) <- r; r
    end
  in
  for i = 1 to Array.length idx - 1 do
    if i mod 3 > 0 then begin
      let a, b = root idx.(i - 1), root idx.(i) in
      if a <> b then parent.(max a b) <- min a b
    end
  done;
  Array.map root parent

let solids f =
  let style = f.base in
  let piece = shells_of f.sh.idx (Array.length f.sh.pos) in
  Array.iteri (fun v r -> set_ f piece_l v r) piece;
  faces f;
  let g = Array.length f.sh.nrm in
  let np = Array.length f.sh.pos in
  f.sh.nrm <- Array.make (np * 2) (v3 1e300 1e300 1e300);
  let size = Array.make np 0. in
  for s = 0 to Array.length f.sh.idx - 1 do
    let v = start_v f s in
    let r = of_ f piece_l v in
    let p = corner f s in
    f.sh.nrm.(r * 2) <- vmin f.sh.nrm.(r * 2) p;
    f.sh.nrm.(r * 2 + 1) <- vmin f.sh.nrm.(r * 2 + 1) (neg p);
    if s mod 3 = 0 then size.(r) <- size.(r) +. dot p (across f s)
  done;
  let roots = ref [] in
  for r = 0 to np - 1 do
    open_lot f (g + r);
    if f.list <> [] then begin
      let k = put_pat f shell_pat 0 in
      set_ f made_l r k;
      roots := r :: !roots
    end
  done;
  let roots = List.rev !roots in
  let holds o r =
    under f.sh.nrm.(o) f.sh.nrm.(r)
    && under f.sh.nrm.(o + 1) f.sh.nrm.(r + 1)
  in
  List.iter
    (fun r ->
      if size.(r) <= 0. then begin
        let to_ = ref (-1) in
        List.iter
          (fun o ->
            let v = size.(o) in
            if v > 0. && (!to_ < 0 || v < size.(!to_))
               && holds (o * 2) (r * 2) then to_ := o)
          roots;
        if !to_ >= 0 then begin
          let k = put_pat f hollow_pat (of_ f made_l r) in
          f.lots.(g + !to_) <- k :: f.lots.(g + !to_);
          size.(r) <- 0.
        end
      end)
    roots;
  fresh f;
  List.iter
    (fun r ->
      if size.(r) <> 0. then begin
        open_lot f (g + r);
        let k =
          put_pat f (if f.list = [] then solid_pat else voids_pat)
            (of_ f made_l r)
        in
        Buffer.add_string f.lists.(0) (",#" ^ string_of_int k);
        f.ids.(1) <- style;
        let k = put_pat f styled_pat 0 in
        (* upstream Sep: a comma only between styled items *)
        if Buffer.length f.lists.(1) > 0 then
          Buffer.add_char f.lists.(1) ',';
        Buffer.add_string f.lists.(1) ("#" ^ string_of_int k)
      end)
    roots

let step f =
  add_pat f step_pat;
  f.base <- 20;
  let one = Array.length f.parts < 2 in
  if not one then add_pat f (step_pat + 3);
  Array.iteri
    (fun i p ->
      f.part <- i;
      load f p;
      add_pat f (step_pat + 1);
      f.base <- f.base + 7;
      f.sh.pos <- Array.map (fun q -> mul q f.size) f.sh.pos;
      flats f;
      solids f;
      add_pat f (step_pat + 2);
      if not one then add_pat f (step_pat + 4);
      f.base <- f.base + 13)
    f.parts;
  add_pat f end_pat

(* ---- drawing ---- *)
type view = {
  vpos : v3 array;
  mutable va : v3;
  mutable vway : v3;
  mutable voff : v3;
}

let turned v side =
  if side = 0 then v3 v.x v.z (-.v.y)
  else if side = 1 then v3 v.y v.z v.x
  else v

let paper buf x = dot_num buf x 100. false

let point_in_tri p a b c n =
  let left u v = dot (cross (sub v u) (sub p u)) n >= 0. in
  left c a && left a b && left b c

let seen f w t =
  if f.work > 1 lsl 27 then true
  else begin
    let p = add (add w.va (mul w.vway t)) w.voff in
    let found = ref false in
    let ntri = Array.length f.sh.idx / 3 in
    f.work <- f.work + ntri;
    for ti = 0 to ntri - 1 do
      if not !found then begin
        let at i = w.vpos.(f.sh.idx.(ti * 3 + i)) in
        let a, b, c = at 0, at 1, at 2 in
        let n = cross (sub b a) (sub c a) in
        if abs_float n.z > 1e-9
           && dot (sub a p) n /. n.z > 0.
           && point_in_tri p a b c (v3 0. 0. n.z)
        then found := true
      end
    done;
    not !found
  end

let line f w =
  let n = Float.ceil (len (v3 w.vway.x w.vway.y 0.) *. 2.) in
  let from = ref 0. and t = ref 0. and now = ref false in
  while !t <= n do
    let see = if !t < n then seen f w ((!t +. 0.5) /. n) else not !now in
    if see <> !now then begin
      let to_ = ref (!t /. n) and step_ = ref (0.25 /. n) in
      while !t > 0. && !t < n && !step_ > 1e-4 do
        to_ := !to_ +. (if seen f w !to_ = !now then !step_ else -. !step_);
        step_ := !step_ /. 2.
      done;
      if !to_ > !from then begin
        let p = add w.va (mul w.vway !from) in
        let q = add w.va (mul w.vway !to_) in
        let buf = f.lists.(if !now then 1 else 0) in
        Buffer.add_char buf 'M'; paper buf p.x;
        Buffer.add_char buf ' '; paper buf (-.p.y);
        Buffer.add_char buf 'L'; paper buf q.x;
        Buffer.add_char buf ' '; paper buf (-.q.y)
      end;
      from := !to_; now := see
    end;
    t := !t +. 1.
  done

let measure f x k unit at =
  f.at <- at;
  fresh f;
  paper f.lists.(0) (x *. k);
  paper f.lists.(1) (x *. k /. 2.);
  let b = Buffer.create 32 in
  dot_num b x 1000. false;
  Buffer.add_char b ' ';
  Buffer.add_string b unit;
  f.label <- Buffer.contents b;
  add_pat f (drawing_pat + 2)

let draw f unit =
  let all = no_mesh () in
  Array.iter
    (fun p ->
      load f p;
      let n = Array.length all.pos in
      all.pos <- Array.append all.pos f.sh.pos;
      all.idx <-
        Array.append all.idx (Array.map (fun i -> i + n) f.sh.idx))
    f.parts;
  f.sh <- all;
  flats f;
  let lo, hi = extent f.sh.pos in
  let size = sub hi lo in
  let k = 120. /. max size.x (max size.y size.z) in
  let s = mul size k in
  let x = s.x +. 35. and y = s.y +. s.z +. 35. in
  f.fine <- 100.;
  f.at <- v3 (x +. s.y +. 15.) (y +. 15.) 0.;
  add_pat f drawing_pat;
  for i = 0 to 2 do
    let pos =
      Array.map (fun p -> turned (mul (sub p lo) k) i) f.sh.pos
    in
    let w = { vpos = pos; va = zero; vway = zero; voff = zero } in
    fresh f;
    for s_ = 0 to Array.length f.sh.idx - 1 do
      let t = of_ f twin_l s_ in
      if t >= s_ && rim f s_ then begin
        let n = turned f.sh.nrm.(of_ f flat_l s_) i in
        let o =
          if t < max_int then turned f.sh.nrm.(of_ f flat_l t) i else zero
        in
        if dot n o < 0.8 || (n.z > 1e-6) <> (o.z > 1e-6) then begin
          w.va <- pos.(start_v f s_);
          w.vway <- turned (mul (way f s_) k) i;
          w.voff <- mul (add (add n o) (v3 0. 0. 1.)) 0.01;
          line f w
        end
      end
    done;
    f.at <-
      v3 (if i = 1 then x else 25.)
        (if i = 2 then s.y +. 10. else y -. 10.) 0.;
    add_pat f (drawing_pat + 1)
  done;
  measure f size.x k unit (v3 25. y 0.);
  measure f size.y k unit (v3 x y 0.);
  measure f size.z k unit (v3 15. (y -. 10.) (-90.));
  Buffer.add_string f.out "</svg>\n"

(* A file of kind [to], as cli WRITES has them, from 3 on:
   stl obj glb 3mf step stp ply off amf dae x3d wrl usda usdz svg *)
let write to_ parts unit =
  if to_ = 3 && parts = [] then Error "3MF: no parts to write"
  else begin
    let kind =
      match to_ with 3 -> "3MF" | 4 | 5 -> "STEP" | 8 -> "AMF" | _ -> ""
    in
    let why = ref "" in
    if kind <> "" then
      List.iter
        (fun p ->
          if !why = "" then why := solid_why kind p.pname p.mesh)
        parts;
    if !why <> "" then Error !why
    else begin
      let f = new_fill (Array.of_list parts) in
      let mm = unit_mm unit in
      if kind <> "" then begin f.kind <- 2; f.size <- mm end
      else if to_ > 7 && to_ < 14 then begin
        f.kind <- 1; f.size <- mm /. 1000.
      end;
      if to_ = 14
         && List.for_all (fun p -> p.mesh.Mesh.faces = []) parts
      then Error "nothing to draw"
      else begin
        if to_ = 13 then Buffer.add_string f.out "model.usda\001";
        if to_ = 4 || to_ = 5 then step f
        else if to_ = 14 then draw f unit
        else
          add_pat f
            (if to_ = 3 then mf3_pat
             else ply_pat + (min to_ 12 - 6));
        let out = Buffer.contents f.out in
        if max (String.length out) (f.work * 8) > 1 lsl 30 then
          Error "too large for this format"
        else Ok (if to_ = 3 || to_ = 13 then zip out (to_ = 3) else out)
      end
    end
  end
