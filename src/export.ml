(* export.ml — counterpart of upstream bob src/export.rt (1812 lines).
   Copied: shade (crease-aware normals, auto bend detection), weld
   (bit-identical corner sharing), binary STL, OBJ, PLY, OFF, AMF,
   DAE, X3D, WRL, USDA, SVG projection, STEP faceted, 3MF/USDZ zip
   (stored + deflated, 1980 date, USDZ 64-byte alignment), glTF
   binary (Y-up, PBR material, named nodes), DEFLATE (fixed Huffman
   greedy LZ77 hash chain), PNG (Sub filter), Y4M (BT.601 4:2:0),
   GIF89a (6x7x6 cube, Bayer dither, LZW), unit_mm, solid check.
   glTF material extensions (emissive_strength/transmission/ior/
   clearcoat/sheen) and procedural-shader extras (bob_shader/
   bob_color/bob_color2/bob_scale) copied from upstream.
   baseColorFactor is mean_color(material); extras keep the
   original colour. glb_with_uv welds per-corner UVs with
   pos+normal (TEXCOORD_0, v flipped, 16-bit indices when the
   welded vertices fit).
   glTF animation channel key reduction is copied at the end of
   this file (upstream curve/mixed/apart + Film): anim_reduce is
   the pure rule, anim_curve writes one channel/sampler through
   a caller-supplied accessor allocator. glb_gen itself still
   writes no animations; the scene GLB in ../blender_common.ml
   (export_glb_anim) is the caller to wire to anim_curve, see
   the wiring note there. Until that wiring lands its channels
   stay all-frames (residual, outside this file).
   Not copied (no scene/rig types in this tree yet):
   glTF lights/camera/skins/textures and the skeletons() clip
   assembly around curve(). Those stay in ../blender_common.ml
   until their types land. *)

open Math

type shaded = {
  pos : v3 array;
  nrm : v3 array;
  idx : int array;      (* shade: mesh vertex per corner; weld: corner ids *)
  uv : v3 array;        (* (u, v, 1) per corner/vertex, empty without UVs *)
  fan : int array;      (* first corner sharing vertex+normal, or empty *)
}

let level = 0.99999

let find root i =
  let rec go i = if root.(i) = i then i else go root.(i) in
  let r = go i in
  let rec squash i = if root.(i) <> r then (let n = root.(i) in root.(i) <- r; squash n) in
  squash i; r

let unite root a b =
  let ra = find root a and rb = find root b in
  if ra <> rb then root.(max ra rb) <- min ra rb

(* upstream bends: flat stretch meeting others on 2+ sides is a bend *)
let bends root n bent =
  let first = Array.make (Array.length n) zero in
  let out = Array.make (Array.length n) 0 in
  List.iter (fun e ->
    let x = e.(0) / 3 and y = e.(1) / 3 in
    List.iter (fun (x, y) ->
      let r = find root x in
      let m = n.(y) in
      if len2 first.(r) <= 0. then first.(r) <- m
      else if dot first.(r) m <= level then out.(r) <- 1)
      [ (x, y); (y, x) ]) bent;
  out

(* upstream shade with crease angle in degrees; smooth=0 means auto *)
let shade ?(crease = 30.) ?(smooth = 0.) ?(uv = []) ?(even = false) (m : Mesh.mesh) =
  (* upstream shade(): a part with neither UVs nor a bind is
     triangulated evenly (lean + Flats settling), not fanned *)
  let vs, tidx =
    if even && uv = [] then
      let (vs, ts) = Mesh.even_mesh m in
      (vs, Array.of_list (List.concat_map (fun (a, b, c) -> [a; b; c]) ts))
    else Mesh.tri_idx m in
  let nt = Array.length tidx / 3 in
  let ts = Array.init nt (fun i ->
    (tidx.(3 * i), tidx.(3 * i + 1), tidx.(3 * i + 2))) in
  (* upstream Shaded.uv: (u, v, 1) per corner, empty without UVs *)
  let uv =
    if List.length uv = nt * 3
    then Array.of_list (List.map (fun (u, v) -> v3 u v 1.) uv)
    else [||] in
  let fnorm = Array.make nt zero and farea = Array.make nt 0. in
  for i = 0 to nt - 1 do
    let a = tidx.(3 * i) and b = tidx.(3 * i + 1)
    and c = tidx.(3 * i + 2) in
    let n = cross (sub vs.(b) vs.(a)) (sub vs.(c) vs.(a)) in
    farea.(i) <- len n;
    fnorm.(i) <- norm n
  done;
  let pos = Array.make (nt * 3) zero in
  let nrm = Array.make (nt * 3) zero in
  let idx = Array.make (nt * 3) 0 in
  for i = 0 to nt - 1 do
    let fn = fnorm.(i) in
    for k = 0 to 2 do
      let v = tidx.(i * 3 + k) in
      pos.(i * 3 + k) <- vs.(v);
      nrm.(i * 3 + k) <- fn;
      idx.(i * 3 + k) <- v
    done
  done;
  if crease <= 0. then { pos; nrm; idx; uv; fan = [||] }
  else begin
    let nc = nt * 3 in
    let start = Array.make (Array.length vs + 1) 0 in
    Array.iter (fun v -> start.(v + 1) <- start.(v + 1) + 1) idx;
    for i = 0 to Array.length vs - 1 do
      start.(i + 1) <- start.(i + 1) + start.(i)
    done;
    let fill = Array.copy start in
    let inc = Array.make nc 0 in
    for c = 0 to nc - 1 do
      let f = fill.(idx.(c)) in
      inc.(f) <- c;
      fill.(idx.(c)) <- f + 1
    done;
    let cos_t = cos (crease *. pi /. 180.) in
    let auto = smooth = 0. in
    let fan = Array.init nc (fun i -> i) in
    let flat = Array.init nt (fun i -> i) in
    let bent = ref [] in
    let fill = Array.copy start in
    for x = 0 to nt - 1 do
      let o = x * 3 in
      for ei = 0 to 2 do
        let p = o + ei and q = o + (ei + 1) mod 3 in
        let a = idx.(p) and b = idx.(q) in
        let k = ref (fill.(a) + 1) in
        fill.(a) <- !k;
        let stop = start.(a + 1) in
        while !k < stop do
          let r = inc.(!k) in
          incr k;
          let y = r / 3 in
          let (ta, tb, tc) = ts.(y) in
          let s = if ta = b then 0 else if tb = b then 1
                  else if tc = b then 2 else -1 in
          if s >= 0 && y <> x then begin
            let e = [| p; r; q; y * 3 + s |] in
            let c = dot fnorm.(x) fnorm.(y) in
            if c > level then unite flat x y;
            if farea.(x) <= 1e-300 || farea.(y) <= 1e-300
               || (c >= cos_t && (not auto || c > level)) then begin
              unite fan e.(0) e.(1);
              unite fan e.(2) e.(3)
            end;
            if auto && c >= cos_t && c <= level then bent := e :: !bent
          end
        done
      done
    done;
    let bent = List.rev !bent in
    if bent <> [] then begin
      let bend = bends flat fnorm bent in
      List.iter (fun e ->
        let x = find flat (e.(0) / 3) and y = find flat (e.(1) / 3) in
        if bend.(x) + bend.(y) > 0 then begin
          unite fan e.(0) e.(1);
          unite fan e.(2) e.(3)
        end) bent
    end;
    (* upstream: a flat stretch counts whole *)
    for t = 0 to nt - 1 do
      let r = find flat t in
      if r <> t then farea.(r) <- farea.(r) +. farea.(t)
    done;
    for c = 0 to nc - 1 do
      let r = find fan c in
      if r < c then begin
        fan.(c) <- r;
        nrm.(r) <- zero;
        nrm.(c) <- zero
      end
    done;
    for c = 0 to nc - 1 do
      let r = fan.(c) in
      let t = c / 3 in
      if r < c || nrm.(c) = zero then begin
        let i = c mod 3 and o = t * 3 in
        let p = pos.(c) in
        let e1 = sub pos.(o + (i + 1) mod 3) p in
        let e2 = sub pos.(o + (i + 2) mod 3) p in
        let w = farea.(find flat t) in
        nrm.(r) <- add nrm.(r)
          (mul fnorm.(t) (w *. atan2 (len (cross e1 e2)) (dot e1 e2)))
      end
    done;
    for c = 0 to nc - 1 do
      let r = fan.(c) in
      nrm.(c) <- if r < c then nrm.(r) else norm nrm.(c)
    done;
    { pos; nrm; idx; uv; fan }
  end

let canon v = add v zero

let snap_nrm n =
  let n = canon n in
  let s = 1e6 in
  norm (canon (v3 (Float.round (n.x *. s) /. s)
                   (Float.round (n.y *. s) /. s)
                   (Float.round (n.z *. s) /. s)))

let f32bits x = Int32.bits_of_float x

let mix h v =
  List.fold_left (fun h x ->
    Int64.mul (Int64.logxor h (Int64.of_int32 (f32bits x)))
      0x100000001b3L) h [ v.x; v.y; v.z ]

let same a b =
  f32bits a.x = f32bits b.x && f32bits a.y = f32bits b.y
  && f32bits a.z = f32bits b.z

(* upstream weld: one vertex per bit-identical pos+normal(+uv) set;
   the fan shortcut is only for corners without UVs *)
let weld sh =
  let n = Array.length sh.pos in
  let has_uv = Array.length sh.uv = n in
  let tbl = Hashtbl.create (max 64 n) in
  let pos = ref [] and nrm = ref [] and uv = ref [] and nv = ref 0 in
  let idx = Array.make n 0 in
  for i = 0 to n - 1 do
    let reuse =
      if not has_uv && Array.length sh.fan = n && sh.fan.(i) < i
      then Some idx.(sh.fan.(i)) else None in
    match reuse with
    | Some c -> idx.(i) <- c
    | None ->
      let p = canon sh.pos.(i) and q = snap_nrm sh.nrm.(i) in
      let t = if has_uv then Some sh.uv.(i) else None in
      let key = mix (mix 0L p) q in
      let key = match t with Some t -> mix key t | None -> key in
      let found = ref None in
      (match Hashtbl.find_opt tbl key with
       | Some cs ->
         List.iter (fun c ->
           if !found = None then
             let pa = List.nth !pos (!nv - 1 - c) in
             let qa = List.nth !nrm (!nv - 1 - c) in
             let uv_ok = match t with
               | None -> true
               | Some t -> same (List.nth !uv (!nv - 1 - c)) t in
             if same pa p && same qa q && uv_ok then found := Some c) cs
       | None -> ());
      (match !found with
       | Some c -> idx.(i) <- c
       | None ->
         let c = !nv in
         incr nv;
         pos := p :: !pos;
         nrm := q :: !nrm;
         (match t with Some t -> uv := t :: !uv | None -> ());
         let cs = match Hashtbl.find_opt tbl key with
           | Some cs -> cs | None -> [] in
         Hashtbl.replace tbl key (c :: cs);
         idx.(i) <- c)
  done;
  { pos = Array.of_list (List.rev !pos);
    nrm = Array.of_list (List.rev !nrm);
    uv = Array.of_list (List.rev !uv);
    idx; fan = [||] }

(* ---- byte helpers ---- *)

let add_bytes buf b = Buffer.add_bytes buf b
let add_string buf s = Buffer.add_string buf s

let push_u32 buf v =
  for i = 0 to 3 do
    Buffer.add_char buf (Char.chr ((v lsr (i * 8)) land 255))
  done

let push_u16 buf v =
  Buffer.add_char buf (Char.chr (v land 255));
  Buffer.add_char buf (Char.chr ((v lsr 8) land 255))

let push_f32 buf x =
  let bits = Int32.to_int (f32bits x) in
  push_u32 buf bits

let push_be buf v =
  for i = 3 downto 0 do
    Buffer.add_char buf (Char.chr ((v lsr (i * 8)) land 255))
  done

let yup p = v3 p.x p.z (-.p.y)

(* upstream Jf: shortest round-trip decimal *)
let fmt x =
  if not (Float.is_finite x) then "0"
  else Num.f64_to_string x

(* ---- STL / OBJ / PLY / OFF ---- *)

let stl parts =
  let tris = ref [] in
  List.iter (fun (m : Mesh.mesh) ->
    let vs, ts = Mesh.tri_mesh_stl m in
    List.iter (fun (a, b, c) ->
      tris := (vs.(a), vs.(b), vs.(c)) :: !tris) ts) parts;
  let tris = List.rev !tris in
  let buf = Buffer.create (List.length tris * 50 + 84) in
  let header = "bob binary stl" in
  for i = 0 to 79 do
    Buffer.add_char buf
      (if i < String.length header then header.[i] else '\000')
  done;
  push_u32 buf (List.length tris);
  List.iter (fun (a, b, c) ->
    let n = norm (cross (sub b a) (sub c a)) in
    List.iter (fun p ->
      push_f32 buf p.x; push_f32 buf p.y; push_f32 buf p.z)
      [ n; a; b; c ];
    push_u16 buf 0) tris;
  Buffer.contents buf

(* OBJ with vt on every face, same calibre as
   Mpfb_character.export_obj: face-corner UVs when the
   part carries them (parallel to faces), otherwise a
   planar projection onto the two largest bbox axes so
   no mesh exports without texture coordinates. *)
let obj_with_uv parts =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf "# bob\n";
  let base = ref 1 and vt_base = ref 1 in
  List.iter (fun (name, (m : Mesh.mesh), face_uv) ->
    Printf.bprintf buf "o %s\n" name;
    Array.iter (fun p ->
      Printf.bprintf buf "v %s %s %s\n" (fmt p.x) (fmt p.y) (fmt p.z))
      m.verts;
    let corner_uv =
      match face_uv with
      | Some uvs
        when List.length uvs = List.length m.faces
             && List.for_all2
                  (fun f u -> List.length f = List.length u)
                  m.faces uvs -> Some uvs
      | _ -> None in
    (match corner_uv with
     | Some uvs ->
         List.iter (fun uvs ->
           List.iter (fun (u, v) ->
             Printf.bprintf buf "vt %s %s\n" (fmt u) (fmt v))
             uvs) uvs;
         List.iter2 (fun f uvs ->
           Buffer.add_char buf 'f';
           List.iteri (fun ci i ->
             Printf.bprintf buf " %d/%d" (i + !base)
               (!vt_base + ci)) f;
           Buffer.add_char buf '\n';
           vt_base := !vt_base + List.length uvs)
           m.faces uvs
     | None ->
         (* planar fallback: two largest bbox axes *)
         let lo = ref (v3 infinity infinity infinity)
         and hi = ref (v3 neg_infinity neg_infinity
                          neg_infinity) in
         Array.iter (fun p ->
           lo := v3 (min !lo.x p.x) (min !lo.y p.y)
                    (min !lo.z p.z);
           hi := v3 (max !hi.x p.x) (max !hi.y p.y)
                    (max !hi.z p.z)) m.verts;
         let ext = [| !hi.x -. !lo.x; !hi.y -. !lo.y;
                      !hi.z -. !lo.z |] in
         let axes =
           List.sort (fun a b -> compare ext.(b) ext.(a))
             [ 0; 1; 2 ] in
         let (a0, a1) = match axes with
           | a :: b :: _ -> (a, b) | _ -> (0, 2) in
         let coord p = function
           | 0 -> p.x | 1 -> p.y | _ -> p.z in
         let lo_c = [| !lo.x; !lo.y; !lo.z |] in
         Array.iter (fun p ->
           let u = if ext.(a0) > 0.
                   then (coord p a0 -. lo_c.(a0)) /. ext.(a0)
                   else 0.5 in
           let v = if ext.(a1) > 0.
                   then (coord p a1 -. lo_c.(a1)) /. ext.(a1)
                   else 0.5 in
           Printf.bprintf buf "vt %s %s\n" (fmt u) (fmt v))
           m.verts;
         List.iter (fun f ->
           Buffer.add_char buf 'f';
           List.iter (fun i ->
             Printf.bprintf buf " %d/%d" (i + !base)
               (i + !vt_base)) f;
           Buffer.add_char buf '\n') m.faces;
         vt_base := !vt_base + Array.length m.verts);
    base := !base + Array.length m.verts) parts;
  Buffer.contents buf

let obj parts =
  obj_with_uv (List.map (fun (name, m) -> (name, m, None)) parts)

let ply parts =
  let buf = Buffer.create 4096 in
  let nv = List.fold_left (fun a (_, (m : Mesh.mesh)) -> a + Array.length m.Mesh.verts) 0 parts in
  let nf = List.fold_left (fun a (_, (m : Mesh.mesh)) -> a + List.length m.Mesh.faces) 0 parts in
  Printf.bprintf buf
    "ply\nformat ascii 1.0\nelement vertex %d\nproperty float x\nproperty float y\nproperty float z\nelement face %d\nproperty list uchar int vertex_indices\nend_header\n"
    nv nf;
  List.iter (fun (_, (m : Mesh.mesh)) ->
    Array.iter (fun p ->
      Printf.bprintf buf "%s %s %s\n" (fmt p.x) (fmt p.y) (fmt p.z))
      m.verts) parts;
  let base = ref 0 in
  List.iter (fun (_, (m : Mesh.mesh)) ->
    List.iter (fun f ->
      Printf.bprintf buf "%d" (List.length f);
      List.iter (fun i -> Printf.bprintf buf " %d" (i + !base)) f;
      Buffer.add_char buf '\n') m.faces;
    base := !base + Array.length m.verts) parts;
  Buffer.contents buf

let off parts =
  let buf = Buffer.create 4096 in
  let nv = List.fold_left (fun a (_, (m : Mesh.mesh)) -> a + Array.length m.Mesh.verts) 0 parts in
  let nf = List.fold_left (fun a (_, (m : Mesh.mesh)) -> a + List.length m.Mesh.faces) 0 parts in
  Printf.bprintf buf "OFF\n%d %d 0\n" nv nf;
  List.iter (fun (_, (m : Mesh.mesh)) ->
    Array.iter (fun p ->
      Printf.bprintf buf "%s %s %s\n" (fmt p.x) (fmt p.y) (fmt p.z))
      m.verts) parts;
  let base = ref 0 in
  List.iter (fun (_, (m : Mesh.mesh)) ->
    List.iter (fun f ->
      Printf.bprintf buf "%d" (List.length f);
      List.iter (fun i -> Printf.bprintf buf " %d" (i + !base)) f;
      Buffer.add_char buf '\n') m.faces;
    base := !base + Array.length m.verts) parts;
  Buffer.contents buf

(* ---- XML text formats ---- *)

let xml_escape s =
  let buf = Buffer.create (String.length s) in
  String.iter (fun c ->
    match c with
    | '&' -> Buffer.add_string buf "&amp;"
    | '<' -> Buffer.add_string buf "&lt;"
    | '"' -> Buffer.add_string buf "&quot;"
    | c when Char.code c < 32 -> Buffer.add_char buf '_'
    | c -> Buffer.add_char buf c) s;
  Buffer.contents buf

let unit_mm unit =
  let u = String.lowercase_ascii (String.trim unit) in
  let at i = if i < String.length u then u.[i] else '\000' in
  match at 0, at 1, at 2 with
  | 'u', _, _ | 'm', 'i', 'c' -> 0.001
  | 'm', ('m' | 'i'), _ -> 1.0
  | 'c', _, _ -> 10.0
  | 'i', _, _ -> 25.4
  | 'f', _, _ -> 304.8
  | _ -> 1000.0

let srgb x =
  if x <= 0.0031308 then x *. 12.92
  else 1.055 *. (x ** (1. /. 2.4)) -. 0.055

let put_hex buf v =
  let d = "0123456789ABCDEF" in
  Buffer.add_char buf d.[(v / 16) land 15];
  Buffer.add_char buf d.[v land 15]

let put_channel buf x =
  let v = int_of_float (Float.round
    (max 0. (min 1. (srgb x)) *. 255.)) in
  put_hex buf v

(* upstream solid: why a part is kept out of closed-solid files *)
let solid kind name (m : Mesh.mesh) =
  let r = Mesh.report m in
  let v = r.Mesh.volume in
  let leaks = not r.Mesh.watertight && r.Mesh.tris > 0 in
  if leaks || not (Float.is_finite v) || v <= 0. then
    if leaks then
      Printf.sprintf "%s: part '%s' is not watertight (%d open and %d non-manifold edges)"
        kind name r.Mesh.boundary r.Mesh.nonmanifold
    else
      Printf.sprintf "%s: part '%s' is empty, flat or inside out" kind name
  else ""

let amf parts =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<amf unit=\"millimeter\" version=\"1.1\">\n";
  List.iteri (fun oi (name, (m : Mesh.mesh)) ->
    Printf.bprintf buf "<object id=\"%d\"><metadata type=\"name\">%s</metadata><mesh><vertices>\n"
      oi (xml_escape name);
    Array.iter (fun p ->
      Printf.bprintf buf "<vertex><coordinates><x>%s</x><y>%s</y><z>%s</z></coordinates></vertex>\n"
        (fmt p.x) (fmt p.y) (fmt p.z)) m.verts;
    Buffer.add_string buf "</vertices><volume>\n";
    let _, ts = Mesh.tri_mesh m in
    List.iter (fun (a, b, c) ->
      Printf.bprintf buf "<triangle><v1>%d</v1><v2>%d</v2><v3>%d</v3></triangle>\n"
        a b c) ts;
    Buffer.add_string buf "</volume></mesh></object>\n") parts;
  Buffer.add_string buf "</amf>\n";
  Buffer.contents buf

let dae parts =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<COLLADA xmlns=\"http://www.collada.org/2005/11/COLLADASchema\" version=\"1.4.1\"><asset><up_axis>Z_UP</up_axis></asset><library_geometries>\n";
  List.iteri (fun oi (name, (m : Mesh.mesh)) ->
    let _, ts = Mesh.tri_mesh m in
    Printf.bprintf buf
      "<geometry id=\"g%d\" name=\"%s\"><mesh><source id=\"g%d-pos\"><float_array id=\"g%d-arr\" count=\"%d\">"
      oi (xml_escape name) oi oi (Array.length m.verts * 3);
    Array.iter (fun p ->
      Printf.bprintf buf "%s %s %s " (fmt p.x) (fmt p.y) (fmt p.z)) m.verts;
    Printf.bprintf buf
      "</float_array><technique_common><accessor source=\"#g%d-arr\" count=\"%d\" stride=\"3\"><param name=\"X\" type=\"float\"/><param name=\"Y\" type=\"float\"/><param name=\"Z\" type=\"float\"/></accessor></technique_common></source><vertices id=\"g%d-v\"><input semantic=\"POSITION\" source=\"#g%d-pos\"/></vertices><triangles count=\"%d\"><input semantic=\"VERTEX\" source=\"#g%d-v\" offset=\"0\"/><p>"
      oi (Array.length m.verts) oi oi (List.length ts) oi;
    List.iter (fun (a, b, c) -> Printf.bprintf buf "%d %d %d " a b c) ts;
    Buffer.add_string buf "</p></triangles></mesh></geometry>\n") parts;
  Buffer.add_string buf "</library_geometries></COLLADA>\n";
  Buffer.contents buf

let x3d parts =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<X3D profile=\"Immersive\" version=\"3.3\"><Scene>\n";
  List.iter (fun (name, (m : Mesh.mesh)) ->
    let _, ts = Mesh.tri_mesh m in
    Printf.bprintf buf "<Shape><IndexedFaceSet coordIndex=\"";
    List.iter (fun (a, b, c) -> Printf.bprintf buf "%d %d %d -1 " a b c) ts;
    Printf.bprintf buf "\"><Coordinate point=\"";
    Array.iter (fun p ->
      Printf.bprintf buf "%s %s %s " (fmt p.x) (fmt p.y) (fmt p.z)) m.verts;
    Printf.bprintf buf "\"/></IndexedFaceSet></Shape><!-- %s -->\n"
      (xml_escape name)) parts;
  Buffer.add_string buf "</Scene></X3D>\n";
  Buffer.contents buf

let wrl parts =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf "#VRML V2.0 utf8\n";
  List.iter (fun (_, (m : Mesh.mesh)) ->
    let _, ts = Mesh.tri_mesh m in
    Buffer.add_string buf "Shape { geometry IndexedFaceSet { coord Coordinate { point [";
    Array.iter (fun p ->
      Printf.bprintf buf "%s %s %s," (fmt p.x) (fmt p.y) (fmt p.z)) m.verts;
    Buffer.add_string buf "] } coordIndex [";
    List.iter (fun (a, b, c) -> Printf.bprintf buf "%d,%d,%d,-1," a b c) ts;
    Buffer.add_string buf "] } }\n") parts;
  Buffer.contents buf

let usda parts =
  let buf = Buffer.create 4096 in
  Buffer.add_string buf "#usda 1.0\n(\n    upAxis = \"Z\"\n)\n";
  List.iteri (fun oi (name, (m : Mesh.mesh)) ->
    let _, ts = Mesh.tri_mesh m in
    Printf.bprintf buf "def Mesh \"part%d\" {\n    point3f[] points = [" oi;
    Array.iteri (fun i p ->
      if i > 0 then Buffer.add_string buf ", ";
      Printf.bprintf buf "(%s, %s, %s)" (fmt p.x) (fmt p.y) (fmt p.z)) m.verts;
    Buffer.add_string buf "]\n    int[] faceVertexCounts = [";
    List.iteri (fun i _ ->
      if i > 0 then Buffer.add_string buf ", ";
      Buffer.add_char buf '3') ts;
    Buffer.add_string buf "]\n    int[] faceVertexIndices = [";
    List.iteri (fun i (a, b, c) ->
      if i > 0 then Buffer.add_string buf ", ";
      Printf.bprintf buf "%d, %d, %d" a b c) ts;
    Printf.bprintf buf "]\n    uniform token subdivisionScheme = \"none\"\n    custom string bob_name = \"%s\"\n}\n"
      (xml_escape name)) parts;
  Buffer.contents buf

let svg parts =
  let lo = ref (v3 1e300 1e300 0.) and hi = ref (v3 (-1e300) (-1e300) 0.) in
  List.iter (fun (_, (m : Mesh.mesh)) ->
    Array.iter (fun p -> lo := vmin !lo p; hi := vmax !hi p) m.verts) parts;
  let w = max 1e-9 (!hi.x -. !lo.x) and h = max 1e-9 (!hi.y -. !lo.y) in
  let buf = Buffer.create 4096 in
  Printf.bprintf buf
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 1000 %s\">\n"
    (fmt (1000. *. h /. w));
  List.iter (fun (_, (m : Mesh.mesh)) ->
    let _, ts = Mesh.tri_mesh m in
    List.iter (fun (a, b, c) ->
      Buffer.add_string buf "<polygon points=\"";
      List.iter (fun i ->
        let p = m.verts.(i) in
        Printf.bprintf buf "%s,%s "
          (fmt ((p.x -. !lo.x) /. w *. 1000.))
          (fmt ((!hi.y -. p.y) /. w *. 1000.))) [ a; b; c ];
      Buffer.add_string buf "\" fill=\"none\" stroke=\"black\"/>\n") ts) parts;
  Buffer.add_string buf "</svg>\n";
  Buffer.contents buf

(* STEP AP214 faceted B-rep, one ADVANCED_FACE per triangle *)
let step parts =
  let buf = Buffer.create 8192 in
  Buffer.add_string buf
    "ISO-10303-21;\nHEADER;\nFILE_DESCRIPTION(('bob'),'2;1');\nFILE_NAME('bob.step','',(''),(''),'bob','','');\nFILE_SCHEMA(('AUTOMOTIVE_DESIGN { 1 0 10303 214 1 1 1 }'));\nENDSEC;\nDATA;\n";
  let id = ref 0 in
  let next () = incr id; !id in
  List.iter (fun (_, (m : Mesh.mesh)) ->
    let pt_ids = Array.map (fun p ->
      let i = next () in
      Printf.bprintf buf "#%d=CARTESIAN_POINT('',(%s,%s,%s));\n"
        i (fmt p.x) (fmt p.y) (fmt p.z);
      i) m.verts in
    let _, ts = Mesh.tri_mesh m in
    let face_ids = List.map (fun (a, b, c) ->
      let loop = next () in
      Printf.bprintf buf "#%d=POLY_LOOP('',(#%d,#%d,#%d));\n"
        loop pt_ids.(a) pt_ids.(b) pt_ids.(c);
      let bound = next () in
      Printf.bprintf buf "#%d=FACE_OUTER_BOUND('',#%d,.T.);\n" bound loop;
      let face = next () in
      Printf.bprintf buf "#%d=ADVANCED_FACE('',(#%d),#%d,.T.);\n"
        face bound bound;
      face) ts in
    let shell = next () in
    Printf.bprintf buf "#%d=CLOSED_SHELL('',(%s));\n" shell
      (String.concat "," (List.map (fun i -> "#" ^ string_of_int i) face_ids));
    let solid_id = next () in
    Printf.bprintf buf "#%d=MANIFOLD_SOLID_BREP('',#%d);\n" solid_id shell)
    parts;
  Buffer.add_string buf "ENDSEC;\nEND-ISO-10303-21;\n";
  Buffer.contents buf

(* ---- DEFLATE / CRC / zip / PNG / Y4M / GIF (upstream) ---- *)

let crc_table = lazy (
  Array.init 256 (fun n ->
    let c = ref n in
    for _ = 1 to 8 do
      c := if !c land 1 <> 0 then 0xEDB88320 lxor (!c lsr 1) else !c lsr 1
    done;
    !c))

let crc32 data =
  let c = ref 0xFFFFFFFF in
  String.iter (fun ch ->
    c := (Lazy.force crc_table).((!c lxor Char.code ch) land 255) lxor (!c lsr 8)) data;
  !c lxor 0xFFFFFFFF

type bit_writer = { out : Buffer.t; mutable acc : int; mutable n : int }

let bw_put w bits count =
  w.acc <- w.acc lor (bits lsl w.n);
  w.n <- w.n + count;
  while w.n >= 8 do
    Buffer.add_char w.out (Char.chr (w.acc land 255));
    w.acc <- w.acc lsr 8;
    w.n <- w.n - 8
  done

let rev_bits code len =
  let r = ref 0 in
  for i = 0 to len - 1 do
    if code land (1 lsl i) <> 0 then r := !r lor (1 lsl (len - 1 - i))
  done;
  !r

let bw_put_rev w code len = bw_put w (rev_bits code len) len

let bw_flush w =
  if w.n > 0 then Buffer.add_char w.out (Char.chr (w.acc land 255));
  w.acc <- 0; w.n <- 0

let lit w v =
  if v < 144 then bw_put_rev w (0x30 + v) 8
  else if v < 256 then bw_put_rev w (0x190 + v - 144) 9
  else if v < 280 then bw_put_rev w (v - 256) 7
  else bw_put_rev w (0xC0 + v - 280) 8

let lbase = [|3;4;5;6;7;8;9;10;11;13;15;17;19;23;27;31;35;43;51;59;67;83;99;115;131;163;195;227;258|]
let dbase = [|1;2;3;4;5;7;9;13;17;25;33;49;65;97;129;193;257;385;513;769;1025;1537;2049;3073;4097;6145;8193;12289;16385;24577|]

let extra i per =
  if per > 2 && i > 27 then 0
  else max 1 (min 29 i / max 2 per) - 1

let deflate_ref data =
  let w = { out = Buffer.create (String.length data / 4 + 64); acc = 0; n = 0 } in
  bw_put w 1 1;
  bw_put w 1 2;
  let hb = 15 in
  let head = Array.make (1 lsl hb) (-1) in
  let n = String.length data in
  let prev = Array.make n (-1) in
  let byte i = Char.code data.[i] in
  let hash i =
    (((byte i) lsl 10) lxor ((byte (i + 1)) lsl 5) lxor byte (i + 2))
    land ((1 lsl hb) - 1) in
  let i = ref 0 in
  while !i < n do
    let best_len = ref 0 and best_d = ref 0 in
    if !i + 3 <= n then begin
      let h = hash !i in
      let cand = ref head.(h) and chain = ref 0 in
      while !cand >= 0 && !chain < 32 && !i - !cand <= 32768 do
        let l = ref 0 in
        let maxl = min 258 (n - !i) in
        while !l < maxl && data.[!cand + !l] = data.[!i + !l] do incr l done;
        if !l > !best_len then begin
          best_len := !l;
          best_d := !i - !cand
        end;
        cand := prev.(!cand);
        incr chain
      done;
      prev.(!i) <- head.(h);
      head.(h) <- !i
    end;
    if !best_len >= 3 then begin
      let li = ref 0 in
      while !li < 28 && lbase.(!li + 1) <= !best_len do incr li done;
      lit w (257 + !li);
      let bits = extra !li 4 in
      if bits > 0 then bw_put w (!best_len - lbase.(!li)) bits;
      let di = ref 0 in
      while !di < 29 && dbase.(!di + 1) <= !best_d do incr di done;
      bw_put_rev w !di 5;
      let bits = extra !di 2 in
      if bits > 0 then bw_put w (!best_d - dbase.(!di)) bits;
      for k = !i + 1 to !i + !best_len - 1 do
        if k + 3 <= n then begin
          let h = hash k in
          prev.(k) <- head.(h);
          head.(h) <- k
        end
      done;
      i := !i + !best_len
    end else begin
      lit w (byte !i);
      incr i
    end
  done;
  lit w 256;
  bw_flush w;
  Buffer.contents w.out

external deflate : string -> string = "caml_export_deflate"
external png : int -> int -> int -> string -> string
  = "caml_export_png"

let adler data =
  let a = ref 1 and b = ref 0 in
  String.iter (fun ch ->
    a := (!a + Char.code ch) mod 65521;
    b := (!b + !a) mod 65521) data;
  (!b lsl 16) lor !a

(* upstream zip: deflated if small, else stored with USDZ alignment *)
let zip files small =
  let out = Buffer.create 4096 and dir = Buffer.create 1024 in
  let count = ref 0 in
  List.iter (fun (name, data) ->
    incr count;
    let pad =
      if small then 0
      else (98 - ((Buffer.length out + String.length name) land 63)) land 63 lor 64 in
    let packed = if small then deflate data else data in
    let at = Buffer.length out in
    let from = Buffer.length dir in
    Buffer.add_string dir "PK\001\002\020\000\020\000\000\000";
    Buffer.add_char dir (Char.chr (if small then 8 else 0));
    Buffer.add_string dir "\000\000\000\033\000";
    List.iter (push_u32 dir)
      [ crc32 data; String.length packed; String.length data;
        String.length name + pad * 65536 ];
    Buffer.add_string out "PK\003\004";
    let dir_s = Buffer.contents dir in
    Buffer.add_string out
      (String.sub dir_s (from + 6) (String.length dir_s - from - 6));
    Buffer.add_string dir (String.make 10 '\000');
    push_u32 dir at;
    Buffer.add_string dir name;
    Buffer.add_string out name;
    if pad > 0 then begin
      let gap = Bytes.make pad '\000' in
      Bytes.set gap 0 (Char.chr 0x86);
      Bytes.set gap 1 (Char.chr 0x19);
      Bytes.set gap 2 (Char.chr ((pad - 4) land 255));
      Buffer.add_bytes out gap;
      Buffer.add_bytes dir gap
    end;
    Buffer.add_string out packed) files;
  let at = Buffer.length out in
  Buffer.add_buffer out dir;
  Buffer.add_string out "PK\005\006\000\000\000\000";
  push_u32 out (!count * 65537);
  push_u32 out (Buffer.length dir);
  push_u32 out at;
  Buffer.add_string out "\000\000";
  Buffer.contents out

let png_ref w h channels px =
  let stride = w * channels in
  let raw = Buffer.create ((stride + 1) * h) in
  for y = 0 to h - 1 do
    Buffer.add_char raw (Char.chr 1);
    for x = 0 to stride - 1 do
      let left = if x >= channels then Char.code px.[y * stride + x - channels] else 0 in
      Buffer.add_char raw
        (Char.chr ((Char.code px.[y * stride + x] - left) land 255))
    done
  done;
  let raw = Buffer.contents raw in
  let z = Buffer.create 1024 in
  Buffer.add_string z "\120\001";
  Buffer.add_string z (deflate raw);
  push_be z (adler raw);
  let out = Buffer.create 1024 in
  Buffer.add_string out "\137PNG\r\n\026\n";
  let chunk data =
    push_be out (String.length data - 4);
    Buffer.add_string out data;
    push_be out (crc32 data) in
  let ihdr = Buffer.create 17 in
  Buffer.add_string ihdr "IHDR";
  push_be ihdr w;
  push_be ihdr h;
  Buffer.add_char ihdr (Char.chr 8);
  Buffer.add_char ihdr (Char.chr (if channels = 4 then 6 else 2));
  Buffer.add_string ihdr "\000\000\000";
  chunk (Buffer.contents ihdr);
  chunk ("IDAT" ^ Buffer.contents z);
  chunk "IEND";
  Buffer.contents out

let yuv = [| [|0;77;150;29;0;0;0|];
             [|128;0;0;128;43;85;0|];
             [|128;128;0;0;0;107;21|] |]

let y4m w h fps px head =
  let out = Buffer.create (w * h * 3 / 2 + 64) in
  if head then
    Printf.bprintf out "YUV4MPEG2 W%d H%d F%d:1 Ip A1:1 C420jpeg XCOLORRANGE=FULL\n"
      w h fps;
  Buffer.add_string out "FRAME\n";
  Array.iter (fun c ->
    let s = min 1 c.(0) + 1 in
    let y = ref 0 in
    while !y < h do
      let x = ref 0 in
      while !x < w do
        let t = Array.make 3 0 in
        for d = 0 to s * s - 1 do
          let i = (min (h - 1) (!y + d / 2) * w
                   + min (w - 1) (!x + d mod 2)) * 3 in
          for j = 0 to 2 do t.(j) <- t.(j) + Char.code px.[i + j] done
        done;
        let v = (c.(0) * 256 + 128) * (s * s)
                + c.(1) * t.(0) + c.(2) * t.(1) + c.(3) * t.(2)
                - (c.(4) * t.(0) + c.(5) * t.(1) + c.(6) * t.(2)) in
        Buffer.add_char out
          (Char.chr (min 255 (v / (s * s * 256))));
        x := !x + s
      done;
      y := !y + s
    done) yuv;
  Buffer.contents out

let bayer = [|0;8;2;10;12;4;14;6;3;11;1;9;15;7;13;5|]

let cube px w i =
  let b = (bayer.((i / w land 3) * 4 + (i mod w land 3)) land 15) * 510 + 255 in
  let q j l = (Char.code px.[i * 3 + j] * (l * 32) + b) / 8160 in
  min 255 (q 0 5 * 42 + q 1 6 * 6 + q 2 5)

let gif w h fps px k =
  let out = Buffer.create 4096 in
  let w0 = w land 255 and w1 = w lsr 8 land 255 in
  let h0 = h land 255 and h1 = h lsr 8 land 255 in
  if k = 0 then begin
    Buffer.add_string out "GIF89a";
    List.iter (fun v -> Buffer.add_char out (Char.chr v))
      [ w0; w1; h0; h1; 0xf7; 0; 0 ];
    for i = 0 to 255 do
      List.iter (fun v -> Buffer.add_char out (Char.chr v))
        [ min 5 (i / 42) * 51; i / 6 mod 7 * 85 / 2; i mod 6 * 51 ]
    done;
    Buffer.add_string out "\033\255\011NETSCAPE2.0\003\001\000\000\000"
  end;
  let stop k = k * 100 / max 1 fps in
  let d = max 2 (stop (k + 1) - stop k) in
  List.iter (fun v -> Buffer.add_char out (Char.chr v))
    [ 0x21; 0xf9; 4; 4; d land 255; 0; 0; 0; 0x2c; 0; 0; 0; 0;
      w0; w1; h0; h1; 0; 8 ];
  let bw = { out = Buffer.create 4096; acc = 0; n = 0 } in
  let dict = Array.make (1 lsl 20) 0 in
  let era = ref 1 and next = ref 258 and width = ref 9 in
  bw_put bw 256 9;
  if w * h > 0 then begin
    let cur = ref (cube px w 0) in
    for i = 1 to w * h - 1 do
      let c = cube px w i in
      let key = !cur * 256 + c in
      let e = dict.(key) in
      if e lsr 12 = !era then cur := e land 4095
      else begin
        bw_put bw !cur !width;
        dict.(key) <- (!era lsl 12) lor (!next land 4095);
        if !next = 1 lsl !width then incr width;
        incr next;
        if !next = 4096 then begin
          bw_put bw 256 !width;
          incr era;
          next := 258;
          width := 9
        end;
        cur := c
      end
    done;
    bw_put bw !cur !width;
    if !next = 1 lsl !width then incr width;
    bw_put bw 257 !width
  end;
  bw_flush bw;
  let data = Buffer.contents bw.out in
  let i = ref 0 in
  while !i < String.length data do
    let len = min 255 (String.length data - !i) in
    Buffer.add_char out (Char.chr len);
    Buffer.add_string out (String.sub data !i len);
    i := !i + len
  done;
  Buffer.add_char out '\000';
  Buffer.contents out

(* ---- 3MF / USDZ ---- *)

let mf3 ?(unit = "millimeter") parts =
  let model = Buffer.create 4096 in
  Printf.bprintf model
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<model unit=\"%s\" xml:lang=\"en-US\" xmlns=\"http://schemas.microsoft.com/3dmanufacturing/core/2015/02\">\n<resources>\n"
    (xml_escape unit);
  List.iteri (fun oi (name, (m : Mesh.mesh)) ->
    Printf.bprintf model "<object id=\"%d\" name=\"%s\" type=\"model\"><mesh><vertices>\n"
      (oi + 1) (xml_escape name);
    Array.iter (fun p ->
      Printf.bprintf model "<vertex x=\"%s\" y=\"%s\" z=\"%s\"/>\n"
        (fmt p.x) (fmt p.y) (fmt p.z)) m.verts;
    Buffer.add_string model "</vertices><triangles>\n";
    let _, ts = Mesh.tri_mesh m in
    List.iter (fun (a, b, c) ->
      Printf.bprintf model "<triangle v1=\"%d\" v2=\"%d\" v3=\"%d\"/>\n" a b c) ts;
    Buffer.add_string model "</triangles></mesh></object>\n") parts;
  Buffer.add_string model "</resources><build>\n";
  List.iteri (fun oi _ ->
    Printf.bprintf model "<item objectid=\"%d\"/>\n" (oi + 1)) parts;
  Buffer.add_string model "</build></model>\n";
  zip [ ("[Content_Types].xml",
         "<?xml version=\"1.0\" encoding=\"UTF-8\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"model\" ContentType=\"application/vnd.ms-package.3dmanufacturing-3dmodel+xml\"/></Types>");
        ("_rels/.rels",
         "<?xml version=\"1.0\" encoding=\"UTF-8\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Target=\"/3D/3dmodel.model\" Id=\"rel0\" Type=\"http://schemas.microsoft.com/3dmanufacturing/2013/01/3dmodel\"/></Relationships>");
        ("3D/3dmodel.model", Buffer.contents model) ] true

let usdz parts = zip [ ("model.usda", usda parts) ] false

(* ---- glTF binary ---- *)

let quat_of x y z =
  let m00, m01, m02 = x.x, y.x, z.x in
  let m10, m11, m12 = x.y, y.y, z.y in
  let m20, m21, m22 = x.z, y.z, z.z in
  let tr = m00 +. m11 +. m22 in
  let q =
    if tr > 0. then
      let s = sqrt (tr +. 1.) *. 2. in
      [| (m21 -. m12) /. s; (m02 -. m20) /. s; (m10 -. m01) /. s; 0.25 *. s |]
    else if m00 > m11 && m00 > m22 then
      let s = sqrt (1. +. m00 -. m11 -. m22) *. 2. in
      [| 0.25 *. s; (m01 +. m10) /. s; (m02 +. m20) /. s; (m21 -. m12) /. s |]
    else if m11 > m22 then
      let s = sqrt (1. +. m11 -. m00 -. m22) *. 2. in
      [| (m01 +. m10) /. s; 0.25 *. s; (m12 +. m21) /. s; (m02 -. m20) /. s |]
    else
      let s = sqrt (1. +. m22 -. m00 -. m11) *. 2. in
      [| (m02 +. m20) /. s; (m12 +. m21) /. s; 0.25 *. s; (m10 -. m01) /. s |] in
  let l = sqrt (q.(0) *. q.(0) +. q.(1) *. q.(1)
                +. q.(2) *. q.(2) +. q.(3) *. q.(3)) in
  Array.map (fun v -> v /. l) q

let quat_look d =
  let f = norm d in
  let r0 = cross f (v3 0. 1. 0.) in
  let r = norm (if len r0 < 1e-6 then v3 1. 0. 0. else r0) in
  let u = cross r f in
  quat_of r u (neg f)

let json_escape s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | c when Char.code c < 32 ->
      Printf.bprintf buf "\\u%04x" (Char.code c)
    | c -> Buffer.add_char buf c) s;
  Buffer.add_char buf '"';
  Buffer.contents buf

type material = {
  name : string;
  color : v3;
  alpha : float;
  metallic : float;
  roughness : float;
  emissive : v3;
  emission_strength : float;
  transmission : float;
  ior : float;
  clearcoat : float;
  sheen : float;
  shader : string;
  color2 : v3;
  shader_scale : float;
}

let default_material =
  { name = ""; color = v3 0.8 0.8 0.8; alpha = 1.;
    metallic = 0.; roughness = 0.5; emissive = zero;
    emission_strength = 1.; transmission = 0.; ior = 1.45;
    clearcoat = 0.; sheen = 0.; shader = "";
    color2 = v3 0.1 0.1 0.1; shader_scale = -4. }

let normalized_factor x =
  if not (Float.is_finite x) || x < 0. then 0.
  else if x > 1. then 1. else x

(* upstream mean_color: a procedural shader's pattern mean; the
   material colour itself is the original, kept in extras *)
let mean_color mt =
  if mt.shader = "" then mt.color
  else mul (add mt.color mt.color2) 0.5

(* glTF 2.0 binary, Y-up; parts carry a material and optional
   per-corner UVs (upstream Shaded.uv, v stored up, written down) *)

(* MikkTSpace tangent generation: per-face UV-gradient
   tangent/bitangent accumulated into welded vertices
   (weld groups = same position+normal+UV, exactly the
   MikkTSpace shared-vertex rule) weighted by corner angle,
   then Gram-Schmidt against the vertex normal; handedness
   w = sign(dot(cross(N,T), B)).  pos/nrm/uv in exported
   space (Y-up, v already flipped by caller in uv.y). *)
let mikk_tangents pos nrm uv idx =
  let nv = Array.length pos in
  let tan = Array.make nv zero and bit = Array.make nv zero in
  let angle_at p q r =
    let a = norm (sub q p) and b = norm (sub r p) in
    acos (max (-1.) (min 1. (dot a b))) in
  for t = 0 to Array.length idx / 3 - 1 do
    let i0 = idx.(t * 3) and i1 = idx.(t * 3 + 1)
    and i2 = idx.(t * 3 + 2) in
    if i0 < Array.length uv && i1 < Array.length uv
       && i2 < Array.length uv then begin
      let e1 = sub pos.(i1) pos.(i0)
      and e2 = sub pos.(i2) pos.(i0) in
      let du1 = uv.(i1).x -. uv.(i0).x
      and dv1 = uv.(i1).y -. uv.(i0).y in
      let du2 = uv.(i2).x -. uv.(i0).x
      and dv2 = uv.(i2).y -. uv.(i0).y in
      let det = du1 *. dv2 -. du2 *. dv1 in
      if abs_float det > 1e-12 then begin
        let r = 1. /. det in
        let tt = mul (sub (mul e1 dv2) (mul e2 dv1)) r in
        let bb = mul (sub (mul e2 du1) (mul e1 du2)) r in
        let w0 = angle_at pos.(i0) pos.(i1) pos.(i2) in
        let w1 = angle_at pos.(i1) pos.(i2) pos.(i0) in
        let w2 = angle_at pos.(i2) pos.(i0) pos.(i1) in
        List.iter (fun (i, w) ->
          tan.(i) <- add tan.(i) (mul tt w);
          bit.(i) <- add bit.(i) (mul bb w))
          [(i0, w0); (i1, w1); (i2, w2)]
      end
    end
  done;
  Array.init nv (fun i ->
    let n = norm nrm.(i) in
    let t = sub tan.(i) (mul n (dot n tan.(i))) in
    let t = if len t < 1e-12
            then norm (cross n (v3 0. 1. 0.)) else norm t in
    let w = if dot (cross n t) bit.(i) < 0. then -1. else 1. in
    (t, w))


let glb_gen parts =
  let bin = Buffer.create 8192 in
  let meshes = Buffer.create 1024 in
  let accessors = Buffer.create 1024 in
  let views = Buffer.create 1024 in
  let materials = Buffer.create 512 in
  let nodes = Buffer.create 512 in
  let node_ids = Buffer.create 128 in
  let mat_keys = ref [] in
  let ext_used = ref [] in
  let uses e =
    if not (List.mem e !ext_used) then ext_used := !ext_used @ [e] in
  let n_acc = ref 0 in
  let sep buf = if Buffer.length buf > 0 then Buffer.add_char buf ',' in
  List.iteri (fun pi (name, (m : Mesh.mesh), mt, uv) ->
    sep nodes;
    Printf.bprintf nodes "{\"name\":%s" (json_escape name);
    sep node_ids;
    Printf.bprintf node_ids "%d" pi;
    let sh = weld (shade ~uv:(match uv with Some u -> u | None -> []) m) in
    if Array.length sh.idx = 0 then Buffer.add_char nodes '}'
    else begin
      Printf.bprintf nodes ",\"mesh\":%d}" pi;
      let lo = ref (v3 1e300 1e300 1e300)
      and hi = ref (v3 (-1e300) (-1e300) (-1e300)) in
      Array.iter (fun p ->
        let q = yup p in
        lo := vmin !lo q; hi := vmax !hi q) sh.pos;
      let off_p = Buffer.length bin in
      Array.iter (fun p ->
        let q = yup p in
        push_f32 bin q.x; push_f32 bin q.y; push_f32 bin q.z) sh.pos;
      let len_p = Buffer.length bin - off_p in
      let off_n = Buffer.length bin in
      Array.iter (fun p ->
        let q = yup p in
        push_f32 bin q.x; push_f32 bin q.y; push_f32 bin q.z) sh.nrm;
      let len_n = Buffer.length bin - off_n in
      let off_i = Buffer.length bin in
      let short = Array.length sh.pos <= 65535 in
      Array.iter (fun i ->
        if short then push_u16 bin (min i 65535) else push_u32 bin i) sh.idx;
      let len_i = Buffer.length bin - off_i in
      while Buffer.length bin mod 4 <> 0 do Buffer.add_char bin '\000' done;
      (* upstream push_uvs: (u, 1 - v) of each welded vertex *)
      let off_u = Buffer.length bin in
      Array.iter (fun t ->
        push_f32 bin t.x; push_f32 bin (1. -. t.y)) sh.uv;
      let len_u = Buffer.length bin - off_u in
      (* P1-7: MikkTSpace-style TANGENT (vec4, w = handedness)
         computed in exported space (Y-up positions, flipped
         v), Gram-Schmidt against the vertex normal.  Without
         it, normal_tex sampling in glTF viewers invents its
         own frame and mirrored UV islands crack black. *)
      while Buffer.length bin mod 4 <> 0 do Buffer.add_char bin '\000' done;
      let off_t = Buffer.length bin in
      let has_uv = Array.length sh.uv > 0 in
      if has_uv then begin
        let pos = Array.map yup sh.pos in
        let nrm = Array.map yup sh.nrm in
        let uvf = Array.map (fun t -> v3 t.x (1. -. t.y) 1.) sh.uv in
        Array.iter (fun (t, w) ->
          push_f32 bin t.x; push_f32 bin t.y; push_f32 bin t.z;
          push_f32 bin w) (mikk_tangents pos nrm uvf sh.idx)
      end;
      let len_t = Buffer.length bin - off_t in
      let table view off len count comp extra typ =
        sep views;
        Printf.bprintf views
          "{\"buffer\":0,\"byteOffset\":%d,\"byteLength\":%d%s}"
          off len extra;
        sep accessors;
        Printf.bprintf accessors
          "{\"bufferView\":%d,\"componentType\":%s,\"count\":%d%s}"
          view comp count typ in
      table !n_acc off_p len_p (Array.length sh.pos) "5126"
        ",\"target\":34962"
        (Printf.sprintf
           ",\"type\":\"VEC3\",\"min\":[%s,%s,%s],\"max\":[%s,%s,%s]"
           (fmt !lo.x) (fmt !lo.y) (fmt !lo.z)
           (fmt !hi.x) (fmt !hi.y) (fmt !hi.z));
      table (!n_acc + 1) off_n len_n (Array.length sh.nrm) "5126"
        ",\"target\":34962" ",\"type\":\"VEC3\"";
      table (!n_acc + 2) off_i len_i (Array.length sh.idx)
        (if short then "5123" else "5125") ",\"target\":34963"
        ",\"type\":\"SCALAR\"";
      if has_uv then begin
        table (!n_acc + 3) off_u len_u (Array.length sh.uv)
          "5126,\"type\":\"VEC2\"" ",\"target\":34962" "";
        table (!n_acc + 4) off_t len_t (Array.length sh.pos)
          "5126,\"type\":\"VEC4\"" ",\"target\":34962" ""
      end;
      let ext = Buffer.create 256 in
      let ext_sep () =
        if Buffer.length ext > 0 then Buffer.add_char ext ',' in
      if mt.emission_strength <> 1.
         && max mt.emissive.x (max mt.emissive.y mt.emissive.z) > 0. then begin
        ext_sep ();
        Printf.bprintf ext
          "\"KHR_materials_emissive_strength\":{\"emissiveStrength\":%s}"
          (fmt mt.emission_strength);
        uses "KHR_materials_emissive_strength"
      end;
      if mt.transmission > 0. then begin
        ext_sep ();
        Printf.bprintf ext
          "\"KHR_materials_transmission\":{\"transmissionFactor\":%s},\"KHR_materials_ior\":{\"ior\":%s}"
          (fmt mt.transmission) (fmt mt.ior);
        uses "KHR_materials_transmission";
        uses "KHR_materials_ior"
      end;
      if mt.clearcoat > 0. then begin
        ext_sep ();
        Printf.bprintf ext
          "\"KHR_materials_clearcoat\":{\"clearcoatFactor\":%s,\"clearcoatRoughnessFactor\":0.05}"
          (fmt mt.clearcoat);
        uses "KHR_materials_clearcoat"
      end;
      if mt.sheen > 0. then begin
        ext_sep ();
        Printf.bprintf ext
          "\"KHR_materials_sheen\":{\"sheenColorFactor\":[%s,%s,%s],\"sheenRoughnessFactor\":0.5}"
          (fmt (mt.color.x *. mt.sheen))
          (fmt (mt.color.y *. mt.sheen))
          (fmt (mt.color.z *. mt.sheen));
        uses "KHR_materials_sheen"
      end;
      let extras =
        if mt.shader = "" then ""
        else Printf.sprintf
          ",\"extras\":{\"bob_shader\":%s,\"bob_color\":[%s,%s,%s],\"bob_color2\":[%s,%s,%s],\"bob_scale\":%s}"
          (json_escape mt.shader)
          (fmt mt.color.x) (fmt mt.color.y) (fmt mt.color.z)
          (fmt mt.color2.x) (fmt mt.color2.y) (fmt mt.color2.z)
          (fmt (abs_float mt.shader_scale)) in
      let base = mean_color mt in
      let mat = Printf.sprintf
        "{\"name\":%s,\"pbrMetallicRoughness\":{\"baseColorFactor\":[%s,%s,%s,%s],\"metallicFactor\":%s,\"roughnessFactor\":%s},\"emissiveFactor\":[%s,%s,%s]%s%s%s}"
        (json_escape mt.name)
        (fmt (normalized_factor base.x))
        (fmt (normalized_factor base.y))
        (fmt (normalized_factor base.z))
        (fmt (normalized_factor mt.alpha))
        (fmt (normalized_factor mt.metallic))
        (fmt (normalized_factor mt.roughness))
        (fmt (max 0. (min 1. mt.emissive.x)))
        (fmt (max 0. (min 1. mt.emissive.y)))
        (fmt (max 0. (min 1. mt.emissive.z)))
        (if normalized_factor mt.alpha < 1.
         then ",\"alphaMode\":\"BLEND\"" else "")
        (if Buffer.length ext > 0
         then ",\"extensions\":{" ^ Buffer.contents ext ^ "}" else "")
        extras in
      let mat_i =
        let rec find i = function
          | [] -> None
          | k :: _ when k = mat -> Some i
          | _ :: tl -> find (i + 1) tl in
        match find 0 (List.rev !mat_keys) with
        | Some i -> i
        | None ->
          sep materials;
          Buffer.add_string materials mat;
          mat_keys := mat :: !mat_keys;
          List.length !mat_keys - 1 in
      sep meshes;
      Printf.bprintf meshes
        "{\"name\":%s,\"primitives\":[{\"attributes\":{\"POSITION\":%d,\"NORMAL\":%d%s},\"indices\":%d,\"material\":%d}]}"
        (json_escape name) !n_acc (!n_acc + 1)
        (if has_uv
         then Printf.sprintf ",\"TEXCOORD_0\":%d,\"TANGENT\":%d"
                (!n_acc + 3) (!n_acc + 4) else "")
        (!n_acc + 2) mat_i;
      n_acc := !n_acc + 3 + (if has_uv then 2 else 0)
    end) parts;
  let bin = Buffer.contents bin in
  let json = Buffer.create 2048 in
  Buffer.add_string json
    "{\"asset\":{\"version\":\"2.0\",\"generator\":\"bob\"},";
  if !ext_used <> [] then
    Printf.bprintf json "\"extensionsUsed\":[%s],"
      (String.concat "," (List.map json_escape !ext_used));
  Buffer.add_string json "\"scene\":0,\"scenes\":[{";
  if Buffer.length node_ids > 0 then
    Printf.bprintf json "\"nodes\":[%s]" (Buffer.contents node_ids);
  Buffer.add_string json "}]";
  if Buffer.length nodes > 0 then
    Printf.bprintf json ",\"nodes\":[%s]" (Buffer.contents nodes);
  if String.length bin > 0 then
    Printf.bprintf json
      ",\"meshes\":[%s],\"materials\":[%s],\"accessors\":[%s],\"bufferViews\":[%s],\"buffers\":[{\"byteLength\":%d}]"
      (Buffer.contents meshes) (Buffer.contents materials)
      (Buffer.contents accessors) (Buffer.contents views)
      (String.length bin);
  Buffer.add_char json '}';
  let json = Buffer.contents json in
  let pad4 s ch =
    let r = String.length s mod 4 in
    if r = 0 then s else s ^ String.make (4 - r) ch in
  let json = pad4 json ' ' and bin = pad4 bin '\000' in
  let out = Buffer.create (String.length json + String.length bin + 28) in
  Buffer.add_string out "glTF";
  push_u32 out 2;
  (* upstream glb(): no geometry, no BIN chunk at all *)
  push_u32 out (12 + 8 + String.length json
                + (if bin = "" then 0 else 8 + String.length bin));
  push_u32 out (String.length json);
  Buffer.add_string out "JSON";
  Buffer.add_string out json;
  if bin <> "" then begin
    push_u32 out (String.length bin);
    Buffer.add_string out "BIN\000";
    Buffer.add_string out bin
  end;
  Buffer.contents out

(* P2-8: fast GLB for large meshes: no shade/weld/UV/material
   extras, one pass for vertex normals, pre-sized binary
   buffer.  Geometry + name + base colour only; opt in with
   BOB_FAST_EXPORT=1 (or call directly). *)
let glb_fast parts =
  let bin = Buffer.create (1 lsl 20) in
  let meshes = Buffer.create 1024 in
  let accessors = Buffer.create 1024 in
  let views = Buffer.create 1024 in
  let materials = Buffer.create 512 in
  let nodes = Buffer.create 512 in
  let node_ids = Buffer.create 128 in
  let n_acc = ref 0 in
  let sep buf = if Buffer.length buf > 0 then Buffer.add_char buf ',' in
  List.iteri (fun pi (name, (m : Mesh.mesh), mt) ->
    sep nodes;
    Printf.bprintf nodes "{\"name\":%s" (json_escape name);
    sep node_ids; Printf.bprintf node_ids "%d" pi;
    if m.Mesh.faces = [] then Buffer.add_char nodes '}'
    else begin
      Printf.bprintf nodes ",\"mesh\":%d}" pi;
      let nv = Array.length m.Mesh.verts in
      let normals = Array.make nv zero in
      let idx = ref [] in
      List.iter (fun f ->
        match f with
        | a :: b :: rest ->
            let rec fan prev = function
              | [] -> ()
              | c :: tl ->
                  idx := c :: prev :: a :: !idx;
                  let nrm = cross (sub m.Mesh.verts.(prev)
                                     m.Mesh.verts.(a))
                              (sub m.Mesh.verts.(c)
                                   m.Mesh.verts.(a)) in
                  normals.(a) <- add normals.(a) nrm;
                  normals.(prev) <- add normals.(prev) nrm;
                  normals.(c) <- add normals.(c) nrm;
                  fan c tl in
            fan b rest
        | _ -> ()) m.Mesh.faces;
      let idx = Array.of_list (List.rev !idx) in
      let lo = ref (v3 1e300 1e300 1e300)
      and hi = ref (v3 (-1e300) (-1e300) (-1e300)) in
      let off_p = Buffer.length bin in
      Array.iter (fun p ->
        let q = yup p in
        lo := vmin !lo q; hi := vmax !hi q;
        push_f32 bin q.x; push_f32 bin q.y; push_f32 bin q.z)
        m.Mesh.verts;
      let len_p = Buffer.length bin - off_p in
      let off_n = Buffer.length bin in
      Array.iter (fun p ->
        let q = yup (norm p) in
        push_f32 bin q.x; push_f32 bin q.y; push_f32 bin q.z)
        normals;
      let len_n = Buffer.length bin - off_n in
      let off_i = Buffer.length bin in
      Array.iter (fun i -> push_u32 bin i) idx;
      let len_i = Buffer.length bin - off_i in
      let table view off len count comp extra typ =
        sep views;
        Printf.bprintf views
          "{\"buffer\":0,\"byteOffset\":%d,\"byteLength\":%d%s}"
          off len extra;
        sep accessors;
        Printf.bprintf accessors
          "{\"bufferView\":%d,\"componentType\":%s,\"count\":%d%s}"
          view comp count typ in
      table !n_acc off_p len_p nv "5126" ",\"target\":34962"
        (Printf.sprintf
           ",\"type\":\"VEC3\",\"min\":[%s,%s,%s],\"max\":[%s,%s,%s]"
           (fmt !lo.x) (fmt !lo.y) (fmt !lo.z)
           (fmt !hi.x) (fmt !hi.y) (fmt !hi.z));
      table (!n_acc + 1) off_n len_n nv "5126"
        ",\"target\":34962" ",\"type\":\"VEC3\"";
      table (!n_acc + 2) off_i len_i (Array.length idx)
        "5125" ",\"target\":34963" ",\"type\":\"SCALAR\"";
      sep materials;
      let base = mean_color mt in
      Printf.bprintf materials
        "{\"name\":%s,\"pbrMetallicRoughness\":{\"baseColorFactor\":[%s,%s,%s,%s],\"metallicFactor\":%s,\"roughnessFactor\":%s}}"
        (json_escape mt.name)
        (fmt (normalized_factor base.x))
        (fmt (normalized_factor base.y))
        (fmt (normalized_factor base.z))
        (fmt (normalized_factor mt.alpha))
        (fmt (normalized_factor mt.metallic))
        (fmt (normalized_factor mt.roughness));
      sep meshes;
      Printf.bprintf meshes
        "{\"name\":%s,\"primitives\":[{\"attributes\":{\"POSITION\":%d,\"NORMAL\":%d},\"indices\":%d,\"material\":%d}]}"
        (json_escape name) !n_acc (!n_acc + 1) (!n_acc + 2) pi;
      n_acc := !n_acc + 3
    end) parts;
  let bin = Buffer.contents bin in
  let json = Buffer.create 2048 in
  Buffer.add_string json
    "{\"asset\":{\"version\":\"2.0\",\"generator\":\"bob-fast\"},";
  Buffer.add_string json "\"scene\":0,\"scenes\":[{";
  if Buffer.length node_ids > 0 then
    Printf.bprintf json "\"nodes\":[%s]" (Buffer.contents node_ids);
  Buffer.add_string json "}]";
  if Buffer.length nodes > 0 then
    Printf.bprintf json ",\"nodes\":[%s]" (Buffer.contents nodes);
  if String.length bin > 0 then
    Printf.bprintf json
      ",\"meshes\":[%s],\"materials\":[%s],\"accessors\":[%s],\"bufferViews\":[%s],\"buffers\":[{\"byteLength\":%d}]"
      (Buffer.contents meshes) (Buffer.contents materials)
      (Buffer.contents accessors) (Buffer.contents views)
      (String.length bin);
  Buffer.add_char json '}';
  let json = Buffer.contents json in
  let pad4 s ch =
    let r = String.length s mod 4 in
    if r = 0 then s else s ^ String.make (4 - r) ch in
  let json = pad4 json ' ' and bin = pad4 bin '\000' in
  let out = Buffer.create (String.length json + String.length bin + 28) in
  Buffer.add_string out "glTF";
  push_u32 out 2;
  push_u32 out (12 + 8 + String.length json
                + (if bin = "" then 0 else 8 + String.length bin));
  push_u32 out (String.length json);
  Buffer.add_string out "JSON";
  Buffer.add_string out json;
  if bin <> "" then begin
    push_u32 out (String.length bin);
    Buffer.add_string out "BIN\000";
    Buffer.add_string out bin
  end;
  Buffer.contents out

let fast_export () =
  match Sys.getenv_opt "BOB_FAST_EXPORT" with
  | Some ("1" | "true") -> true
  | _ -> false

let glb parts =
  if fast_export () then glb_fast parts
  else glb_gen (List.map (fun (n, m, mt) -> (n, m, mt, None)) parts)

(* parts: (name, mesh, material, per-corner UVs option); the UVs
   weld with pos+normal, so a box unwraps to 24 vertices *)
let glb_with_uv parts =
  if fast_export () then
    glb_fast (List.map (fun (n, m, mt, _) -> (n, m, mt)) parts)
  else glb_gen parts

let glb_simple parts =
  glb (List.map (fun (n, m) -> (n, m, default_material)) parts)

(* ---- upstream 1.3.3 src/merge.rt + export.rt whole ---- *)

(* upstream export::level: a byte, as sRGB if linear light *)
let level_byte x light =
  let v = (if light then srgb x else x) *. 255. +. 0.5 in
  if not (Float.is_finite v) || v <= 0. then 0
  else if v >= 255. then 255 else int_of_float v

(* --merge: eligible parts (why = "") become one mesh with one
   material; their looks (mean colour, clearcoat/roughness/
   metallic, emissive*strength) are 4x4 squares in small
   pictures (0 colours, 1 clearcoat/rough/metal, 2 emissive)
   and every corner points at its square's middle. A part
   that can't be shown as it is (why <> "") stays on its own
   and is named in the returned told list, in part order.
   The merged mesh stands where the first eligible part was.
   Pictures/textures order as upstream: pic 1 first (the
   clearcoat texture names index 0), then emissive 2 when
   any merged part glows, then base colour 0. *)
let glb_merged parts =
  let told = ref [] in
  let looks = ref [] in
  let light = ref 0. and coat = ref 0. in
  let soup_pos = ref [] and soup_nrm = ref [] in
  let soup_idx = ref [] and soup_uv = ref [] in
  let npos = ref 0 in
  List.iter (fun (name, (m : Mesh.mesh), mt, why) ->
    if why <> "" then told := (name, why) :: !told
    else begin
      let look = (mean_color mt,
                  v3 mt.clearcoat mt.roughness mt.metallic,
                  mul mt.emissive mt.emission_strength) in
      light := max !light
        (max (let (_, _, e) = look in e.x)
           (max (let (_, _, e) = look in e.y)
              (let (_, _, e) = look in e.z)));
      coat := max !coat mt.clearcoat;
      let k =
        let rec find i = function
          | [] -> looks := !looks @ [look]; i
          | l :: _ when l = look -> i
          | _ :: tl -> find (i + 1) tl in
        find 0 !looks in
      let sh = shade m in
      Array.iter (fun p -> soup_pos := p :: !soup_pos) sh.pos;
      Array.iter (fun p -> soup_nrm := p :: !soup_nrm) sh.nrm;
      Array.iter (fun i -> soup_idx := (i + !npos) :: !soup_idx)
        sh.idx;
      for _ = 1 to Array.length sh.idx do
        soup_uv := float_of_int k :: !soup_uv
      done;
      npos := !npos + Array.length sh.pos
    end) parts;
  let looks = Array.of_list !looks in
  let side = ref 1 in
  while !side * !side < Array.length looks do side := !side * 2 done;
  let side = !side in
  let soup =
    { pos = Array.of_list (List.rev !soup_pos);
      nrm = Array.of_list (List.rev !soup_nrm);
      idx = Array.of_list (List.rev !soup_idx);
      uv = Array.of_list (List.rev_map (fun k ->
        let n = float_of_int side in
        let y = floor (k /. n) in
        v3 ((k -. y *. n +. 0.5) /. n) (1. -. (y +. 0.5) /. n) 1.)
        !soup_uv);
      fan = [||] } in
  let merged_png k =
    let w = side * 4 in
    let share =
      if k > 1 then
        if !light = 0. then 1. /. 0. else 1. /. !light
      else 1. in
    let px = Bytes.make (w * w * 3) '\000' in
    for y = 0 to w - 1 do
      for x = 0 to w - 1 do
        let i = (y / 4) * side + x / 4 in
        let c =
          if i < Array.length looks then
            let (a, b, e) = looks.(i) in
            mul (match k with 0 -> a | 1 -> b | _ -> e) share
          else zero in
        let o = (y * w + x) * 3 in
        Bytes.set px o (Char.chr (level_byte c.x (k <> 1)));
        Bytes.set px (o + 1) (Char.chr (level_byte c.y (k <> 1)));
        Bytes.set px (o + 2) (Char.chr (level_byte c.z (k <> 1)))
      done
    done;
    png_ref w w 3 (Bytes.to_string px) in
  let has_merged =
    List.exists (fun (_, _, _, why) -> why = "") parts in
  let pics =
    if Array.length soup.idx = 0 then []
    else [1] @ (if !light > 0. then [2] else []) @ [0] in
  let pic_index id =
    let rec go i = function
      | [] -> 0 | x :: _ when x = id -> i | _ :: tl -> go (i+1) tl in
    go 0 pics in
  let merged_mat =
    let ext = Buffer.create 128 in
    if !light <> 1. && !light > 0. then
      Printf.bprintf ext
        "\"KHR_materials_emissive_strength\":{\"emissiveStrength\":%s}"
        (fmt !light);
    if !coat > 0. then begin
      if Buffer.length ext > 0 then Buffer.add_char ext ',';
      Printf.bprintf ext
        "\"KHR_materials_clearcoat\":{\"clearcoatTexture\":{\"index\":0},\"clearcoatFactor\":1,\"clearcoatRoughnessFactor\":0.05}"
    end;
    Printf.sprintf
      "{\"name\":\"merged\"%s,\"pbrMetallicRoughness\":{\
       \"baseColorTexture\":{\"index\":%d,\"texCoord\":0},\
       \"metallicRoughnessTexture\":{\"index\":%d,\"texCoord\":0},\
       \"baseColorFactor\":[1,1,1,1],\"metallicFactor\":1,\
       \"roughnessFactor\":1},\"emissiveFactor\":[%s,%s,%s]%s}"
      (if !light > 0. then
         Printf.sprintf ",\"emissiveTexture\":{\"index\":%d,\"texCoord\":0}"
           (pic_index 2) else "")
      (pic_index 0) (pic_index 1)
      (fmt (if !light > 0. then 1. else 0.))
      (fmt (if !light > 0. then 1. else 0.))
      (fmt (if !light > 0. then 1. else 0.))
      (if Buffer.length ext > 0
       then ",\"extensions\":{" ^ Buffer.contents ext ^ "}" else "") in
  let own_mat mt =
    let base = mean_color mt in
    let ext = Buffer.create 128 in
    let add s =
      if Buffer.length ext > 0 then Buffer.add_char ext ',';
      Buffer.add_string ext s in
    if mt.emission_strength <> 1.
       && max mt.emissive.x (max mt.emissive.y mt.emissive.z) > 0.
    then add (Printf.sprintf
      "\"KHR_materials_emissive_strength\":{\"emissiveStrength\":%s}"
      (fmt mt.emission_strength));
    if mt.transmission > 0. then
      add (Printf.sprintf
        "\"KHR_materials_transmission\":{\"transmissionFactor\":%s},\"KHR_materials_ior\":{\"ior\":%s}"
        (fmt mt.transmission) (fmt mt.ior));
    if mt.clearcoat > 0. then
      add (Printf.sprintf
        "\"KHR_materials_clearcoat\":{\"clearcoatFactor\":%s,\"clearcoatRoughnessFactor\":0.05}"
        (fmt mt.clearcoat));
    if mt.sheen > 0. then
      add (Printf.sprintf
        "\"KHR_materials_sheen\":{\"sheenColorFactor\":[%s,%s,%s],\"sheenRoughnessFactor\":0.5}"
        (fmt (mt.color.x *. mt.sheen)) (fmt (mt.color.y *. mt.sheen))
        (fmt (mt.color.z *. mt.sheen)));
    Printf.sprintf
      "{\"name\":%s,\"pbrMetallicRoughness\":{\"baseColorFactor\":[%s,%s,%s,%s],\"metallicFactor\":%s,\"roughnessFactor\":%s},\"emissiveFactor\":[%s,%s,%s]%s%s}"
      (json_escape mt.name)
      (fmt (normalized_factor base.x)) (fmt (normalized_factor base.y))
      (fmt (normalized_factor base.z)) (fmt (normalized_factor mt.alpha))
      (fmt (normalized_factor mt.metallic))
      (fmt (normalized_factor mt.roughness))
      (fmt (max 0. (min 1. mt.emissive.x)))
      (fmt (max 0. (min 1. mt.emissive.y)))
      (fmt (max 0. (min 1. mt.emissive.z)))
      (if normalized_factor mt.alpha < 1.
       then ",\"alphaMode\":\"BLEND\"" else "")
      (if Buffer.length ext > 0
       then ",\"extensions\":{" ^ Buffer.contents ext ^ "}" else "") in
  (* entries in part order; merged at first eligible part *)
  let entries = ref [] and done_merged = ref false in
  List.iter (fun (name, (m : Mesh.mesh), mt, why) ->
    if why = "" then begin
      if not !done_merged then begin
        done_merged := true;
        entries := ("merged", soup, merged_mat) :: !entries
      end
    end else
      entries := (name, shade m, own_mat mt) :: !entries) parts;
  let entries = List.rev !entries in
  let bin = Buffer.create 8192 in
  let meshes = Buffer.create 512 and accessors = Buffer.create 512 in
  let views = Buffer.create 512 and materials = Buffer.create 512 in
  let nodes = Buffer.create 512 and node_ids = Buffer.create 128 in
  let mat_keys = ref [] and n_acc = ref 0 and n_view = ref 0 in
  let sep buf = if Buffer.length buf > 0 then Buffer.add_char buf ',' in
  let table off len count comp extra typ =
    sep views;
    Printf.bprintf views
      "{\"buffer\":0,\"byteOffset\":%d,\"byteLength\":%d%s}"
      off len extra;
    sep accessors;
    Printf.bprintf accessors
      "{\"bufferView\":%d,\"componentType\":%s,\"count\":%d%s}"
      !n_view comp count typ;
    incr n_view in
  let mesh_count = ref 0 in
  List.iteri (fun pi (name, sh0, mat) ->
    sep nodes;
    Printf.bprintf nodes "{\"name\":%s" (json_escape name);
    sep node_ids; Printf.bprintf node_ids "%d" pi;
    let sh = weld sh0 in
    if Array.length sh.idx = 0 then Buffer.add_char nodes '}'
    else begin
      Printf.bprintf nodes ",\"mesh\":%d}" !mesh_count;
      incr mesh_count;
      let lo = ref (v3 1e300 1e300 1e300)
      and hi = ref (v3 (-1e300) (-1e300) (-1e300)) in
      Array.iter (fun p ->
        let q = yup p in lo := vmin !lo q; hi := vmax !hi q) sh.pos;
      let off_p = Buffer.length bin in
      Array.iter (fun p ->
        let q = yup p in
        push_f32 bin q.x; push_f32 bin q.y; push_f32 bin q.z) sh.pos;
      let len_p = Buffer.length bin - off_p in
      let off_n = Buffer.length bin in
      Array.iter (fun p ->
        let q = yup p in
        push_f32 bin q.x; push_f32 bin q.y; push_f32 bin q.z) sh.nrm;
      let len_n = Buffer.length bin - off_n in
      let off_i = Buffer.length bin in
      let short = Array.length sh.pos <= 65535 in
      Array.iter (fun i ->
        if short then push_u16 bin (min i 65535)
        else push_u32 bin i) sh.idx;
      let len_i = Buffer.length bin - off_i in
      while Buffer.length bin mod 4 <> 0 do
        Buffer.add_char bin '\000' done;
      let has_uv = Array.length sh.uv = Array.length sh.pos
                   && Array.length sh.uv > 0 in
      let off_u = Buffer.length bin in
      if has_uv then
        Array.iter (fun t ->
          push_f32 bin t.x; push_f32 bin (1. -. t.y)) sh.uv;
      let len_u = Buffer.length bin - off_u in
      table off_p len_p (Array.length sh.pos) "5126"
        ",\"target\":34962"
        (Printf.sprintf
           ",\"type\":\"VEC3\",\"min\":[%s,%s,%s],\"max\":[%s,%s,%s]"
           (fmt !lo.x) (fmt !lo.y) (fmt !lo.z)
           (fmt !hi.x) (fmt !hi.y) (fmt !hi.z));
      table off_n len_n (Array.length sh.nrm) "5126"
        ",\"target\":34962" ",\"type\":\"VEC3\"";
      table off_i len_i (Array.length sh.idx)
        (if short then "5123" else "5125") ",\"target\":34963"
        ",\"type\":\"SCALAR\"";
      if has_uv then
        table off_u len_u (Array.length sh.uv)
          "5126,\"type\":\"VEC2\"" ",\"target\":34962" "";
      let mat_i =
        let rec find i = function
          | [] -> None
          | k :: _ when k = mat -> Some i
          | _ :: tl -> find (i + 1) tl in
        match find 0 (List.rev !mat_keys) with
        | Some i -> i
        | None ->
          sep materials; Buffer.add_string materials mat;
          mat_keys := mat :: !mat_keys;
          List.length !mat_keys - 1 in
      sep meshes;
      Printf.bprintf meshes
        "{\"name\":%s,\"primitives\":[{\"attributes\":{\"POSITION\":%d,\"NORMAL\":%d%s},\"indices\":%d,\"material\":%d}]}"
        (json_escape name) !n_acc (!n_acc + 1)
        (if has_uv
         then Printf.sprintf ",\"TEXCOORD_0\":%d" (!n_acc + 3) else "")
        (!n_acc + 2) mat_i;
      n_acc := !n_acc + 3 + (if has_uv then 1 else 0)
    end) entries;
  (* pictures after geometry, as upstream pictures() *)
  let images = Buffer.create 256 and textures = Buffer.create 128 in
  List.iteri (fun i id ->
    while Buffer.length bin mod 4 <> 0 do
      Buffer.add_char bin '\000' done;
    let at = Buffer.length bin in
    Buffer.add_string bin (merged_png id);
    sep views;
    Printf.bprintf views
      "{\"buffer\":0,\"byteOffset\":%d,\"byteLength\":%d}"
      at (Buffer.length bin - at);
    sep images;
    Printf.bprintf images
      "{\"mimeType\":\"image/png\",\"bufferView\":%d}" !n_view;
    incr n_view;
    sep textures;
    Printf.bprintf textures "{\"source\":%d}" i) pics;
  let bin_s = Buffer.contents bin in
  let ext_used =
    (if !light > 0. && !light <> 1.
     then ["KHR_materials_emissive_strength"] else [])
    @ (if !coat > 0. then ["KHR_materials_clearcoat"] else [])
    @ List.filter (fun e ->
        List.exists (fun (_, _, mat) ->
          let rec has i =
            i + String.length e <= String.length mat
            && (String.sub mat i (String.length e) = e || has (i+1)) in
          has 0) entries)
        ["KHR_materials_transmission"; "KHR_materials_ior";
         "KHR_materials_sheen"] in
  let json = Buffer.create 2048 in
  Buffer.add_string json
    "{\"asset\":{\"version\":\"2.0\",\"generator\":\"bob\"},";
  if ext_used <> [] then
    Printf.bprintf json "\"extensionsUsed\":[%s],"
      (String.concat "," (List.map json_escape ext_used));
  Buffer.add_string json "\"scene\":0,\"scenes\":[{";
  if Buffer.length node_ids > 0 then
    Printf.bprintf json "\"nodes\":[%s]" (Buffer.contents node_ids);
  Buffer.add_string json "}]";
  if Buffer.length nodes > 0 then
    Printf.bprintf json ",\"nodes\":[%s]" (Buffer.contents nodes);
  if Buffer.length meshes > 0 then
    Printf.bprintf json
      ",\"meshes\":[%s],\"materials\":[%s],\"accessors\":[%s],\"bufferViews\":[%s]"
      (Buffer.contents meshes) (Buffer.contents materials)
      (Buffer.contents accessors) (Buffer.contents views);
  if pics <> [] then
    Printf.bprintf json ",\"images\":[%s],\"textures\":[%s]"
      (Buffer.contents images) (Buffer.contents textures);
  if String.length bin_s > 0 then
    Printf.bprintf json ",\"buffers\":[{\"byteLength\":%d}]"
      (String.length bin_s);
  Buffer.add_char json '}';
  let json_s = Buffer.contents json in
  let pad4 s ch =
    let r = String.length s mod 4 in
    if r = 0 then s else s ^ String.make (4 - r) ch in
  let json_s = pad4 json_s ' ' and bin_s = pad4 bin_s '\000' in
  let out = Buffer.create (String.length json_s + String.length bin_s + 28) in
  Buffer.add_string out "glTF";
  push_u32 out 2;
  push_u32 out (12 + 8 + String.length json_s
                + (if bin_s = "" then 0 else 8 + String.length bin_s));
  push_u32 out (String.length json_s);
  Buffer.add_string out "JSON";
  Buffer.add_string out json_s;
  if bin_s <> "" then begin
    push_u32 out (String.length bin_s);
    Buffer.add_string out "BIN\000";
    Buffer.add_string out bin_s
  end;
  ignore has_merged;
  (Buffer.contents out, List.rev !told)

(* ---- glTF animation channels: upstream export.rt curve() ----

   Verbatim copy of the key reduction in upstream curve()
   (export.rt:1285-1380, mixed()/apart() included), with Film's
   times-accessor sharing and sampler/channel JSON. The rules,
   in upstream order:
   - path 0 rotation keeps 4 components, 1 translation and
     2 scale keep 3 (n = 4 - min(path, 1));
   - a rotation key is negated when it is nearer (max component
     apart) to the previous key negated than as-is; the first
     key is compared against home;
   - a looping, non-free channel records span.anim_open =
     max(open, apart(first, last)) and, when that apart is
     < 0.002, its last key is replaced by its first;
   - still = every frame within 1e-9 (max component) of frame
     0: a still channel at home (apart(home, frame0) < 1e-9)
     is dropped entirely, a still channel away from home
     keeps the single key 0;
   - otherwise key 0 is kept and each frame f in 1..n-1 is
     kept iff f is the last frame, or the straight line from
     the last kept key k to f+1 misses some frame m in
     (k, f+1) by >= 1e-4 (max component, linear mixed());
     frames the line reproduces within 1e-4 are left out.
   apart() is max |a - b*s| over the kept components, with
   upstream fmax (a > b ? a : b), NaN behaviour included.

   Wiring for ../blender_common.ml export_glb_anim (the only
   animation GLB caller; this file has no scene/rig types):
   1. One anim_film per GLB, created before the clips loop:
      the times cache is shared across clips upstream, while
      channels/samplers/samples reset per clip
      (anim_film_take). A clip is emitted only when its taken
      samplers string is non-empty; its name is the clip name
      (or "clip" unnamed) and extras loop/speed are written
      only for named clips (upstream skeletons()).
   2. One anim_span per clip: named n = round(secs*fps)+1,
      loops as declared; unnamed upstream samples frames+1
      frames (last = frames, loops=false), one more than
      blender_common samples today (residual there).
      span.anim_open starts 0; read it after the clip's
      channels for the not-closing warning (>= 0.002). The
      existing clip_open/last-frame-replacement pre-pass must
      go: anim_curve does the per-channel loop closing, and
      free channels are exempt from it.
   3. Replace add_channel/time_acc/varies with anim_curve
      calls, add_accessor adapted to the existing closures:
        ~add_accessor:(fun data ~count ~typ ~extra ->
          add_accessor (add_view (Bytes.of_string data))
            5126 count typ extra)
      (add_view's 4-byte pad is a no-op here: times, VEC3 and
      VEC4 payloads are all multiples of 4 bytes.) Sampler
      JSON has no "interpolation" field upstream (LINEAR is
      the glTF default); channel order is call order.
   4. home/free/at per channel, upstream skeletons():
      - bones and half bones, k = 0..2*nbones-1 in order,
        rotation then translation per k (no bone scale):
        free = (k mod nbones = Rig.base rig), home =
        track(rest, k, path), at f = track(pose_f, k, path),
        where rest is the identity pose for named clips and
        pose 0 otherwise, and track is yup(q.v)/q.w for
        rotation (half bone: q.half) and
        yup(head + mv - parent_head) for translation.
      - movers (parts, camera), rotation/translation/scale:
        free = false, home = at 0, at f = yup(q.v)/q.w,
        yup(pos - origin - above), (s.x, s.z, s.y).
      Feeding blender_common's current relative part values
      (translation minus first, euler-difference rotation,
      scale ratio) with home [0,0,0]/[0,0,0,1]/[1,1,1] applies
      the same key rule to those values, but is not upstream
      channel-for-channel: home/still and rotation/scale keys
      differ from the absolute mover values above (residual
      until the caller supplies them and matching node rest
      transforms). *)

type anim_path = Anim_rotation | Anim_translation | Anim_scale

let anim_path_name = function
  | Anim_rotation -> "rotation"
  | Anim_translation -> "translation"
  | Anim_scale -> "scale"

(* upstream: let n = 4usize.minus(path.min(1)) *)
let anim_path_comps = function
  | Anim_rotation -> 4
  | Anim_translation | Anim_scale -> 3

(* the Clip fields curve() reads/writes (lang.rt Clip: name,
   secs and speed stay with the caller) *)
type anim_span = {
  mutable anim_at : int;
  mutable anim_n : int;
  mutable anim_loops : bool;
  mutable anim_open : float;
}

let anim_span ?(at = 0) ?(loops = false) n =
  { anim_at = at; anim_n = n; anim_loops = loops; anim_open = 0. }

(* upstream math.rt fmax, not Float.max: NaN falls through *)
let anim_fmax a b = if a > b then a else b

(* upstream apart: the most that the first n numbers of a
   differ from those of b times s *)
let anim_apart a b s n =
  let d = ref 0. in
  for i = 0 to n - 1 do
    d := anim_fmax !d (abs_float (a.(i) -. b.(i) *. s))
  done;
  !d

(* upstream mixed: the numbers a part x of the way from a to b *)
let anim_mixed a b x =
  Array.init 4 (fun i ->
    a.(i mod 4) +. (b.(i mod 4) -. a.(i mod 4)) *. x)

type anim_reduced = {
  anim_keys : int list;            (* kept frame numbers, ascending *)
  anim_values : float array list;  (* per key, trimmed to comps *)
  anim_still : bool;
}

(* upstream values are [Real; 4]; a shorter caller array is
   padded with 0, which no kept component can observe *)
let anim_pad4 v =
  Array.init 4 (fun i -> if i < Array.length v then v.(i) else 0.)

(* upstream curve() without the writing: at f is the channel
   value at absolute frame f (called at span.anim_at + f, as
   upstream), home its rest value. None = channel dropped
   (still at home). span.anim_open is updated even then, as
   upstream computes it before the still check. *)
let anim_reduce ~span ~free ~path ~home at =
  if span.anim_n < 1 then
    invalid_arg "Export.anim_reduce: span_n >= 1 (upstream curve indexes q[0])";
  let n = anim_path_comps path in
  let home = anim_pad4 home in
  let q = Array.make span.anim_n [||] in
  for f = 0 to span.anim_n - 1 do
    (* of the two quaternions of a turn, the one near that before *)
    let p = anim_pad4 (at (span.anim_at + f)) in
    let prev = if f = 0 then home else q.(f - 1) in
    let p =
      if path = Anim_rotation
         && anim_apart p prev (-1.) 4 < anim_apart p prev 1. 4
      then Array.map (fun x -> -.x) p
      else p in
    q.(f) <- p
  done;
  let end_ = span.anim_n - 1 in
  if span.anim_loops && not free then begin
    (* the last key of a clip that repeats is its first *)
    let d = anim_apart q.(0) q.(end_) 1. n in
    span.anim_open <- anim_fmax span.anim_open d;
    if d < 0.002 then q.(end_) <- q.(0)
  end;
  let still = ref true in
  Array.iter (fun p ->
    still := !still && anim_apart p q.(0) 1. n < 1e-9) q;
  if !still && anim_apart home q.(0) 1. n < 1e-9 then None
  else begin
    let keys = ref [ 0 ] and last_key = ref 0 in
    for f = 1 to (if !still then 1 else span.anim_n) - 1 do
      (* a key at f is needed if a line from the last key to
         f + 1 misses a frame between *)
      let k = !last_key in
      let ok = ref (f < end_) in
      let to_ = min (f + 1) end_ in
      for m = k + 1 to to_ - 1 do
        let x = float_of_int (m - k) /. float_of_int (to_ - k) in
        ok := !ok
              && anim_apart (anim_mixed q.(k) q.(to_) x) q.(m) 1. n
                 < 1e-4
      done;
      if not !ok then begin
        keys := f :: !keys;
        last_key := f
      end
    done;
    let keys = List.rev !keys in
    Some { anim_keys = keys;
           anim_values =
             List.map (fun k -> Array.sub q.(k) 0 n) keys;
           anim_still = !still }
  end

(* upstream Film: times accessors shared by byte-identical
   key times, channels/samplers of the clip so far *)
type anim_film = {
  anim_fps : float;
  mutable anim_times : (string * int) list;
  mutable anim_samples : int;
  anim_channels : Buffer.t;
  anim_samplers : Buffer.t;
}

let anim_film_create ~fps =
  { anim_fps = fps; anim_times = []; anim_samples = 0;
    anim_channels = Buffer.create 256;
    anim_samplers = Buffer.create 256 }

(* upstream std::mem::take of channels/samplers + samples = 0
   at each emitted clip; the times cache persists *)
let anim_film_take film =
  let channels = Buffer.contents film.anim_channels in
  let samplers = Buffer.contents film.anim_samplers in
  Buffer.clear film.anim_channels;
  Buffer.clear film.anim_samplers;
  film.anim_samples <- 0;
  (channels, samplers)

let anim_f32_bytes vals =
  let buf = Buffer.create (4 * List.length vals) in
  List.iter (push_f32 buf) vals;
  Buffer.contents buf

(* upstream curve() writing half. add_accessor data ~count
   ~typ ~extra appends data to the caller's binary buffer,
   creates its bufferView + accessor (componentType 5126)
   and returns the accessor index; it is called for the
   times first (unless a byte-identical times accessor is
   already cached, upstream's truncate-and-reuse), then for
   the values. Returns true iff a channel was emitted. *)
let anim_curve film ~span ~free ~node ~path ~home ~at ~add_accessor =
  match anim_reduce ~span ~free ~path ~home at with
  | None -> false
  | Some r ->
    let n_keys = List.length r.anim_keys in
    let times_bytes =
      anim_f32_bytes
        (List.map (fun k -> float_of_int k /. film.anim_fps)
           r.anim_keys) in
    (* upstream scans all cached times and keeps the last
       match; duplicates are never cached, so at most one
       match exists and first-match is the same *)
    let times =
      match List.assoc_opt times_bytes film.anim_times with
      | Some acc -> acc
      | None ->
        let last = List.hd (List.rev r.anim_keys) in
        let acc =
          add_accessor times_bytes ~count:n_keys ~typ:"SCALAR"
            (* the accessor of times must give its range *)
            ~extra:(Printf.sprintf ",\"min\":[0],\"max\":[%s]"
                      (fmt (float_of_int last /. film.anim_fps))) in
        film.anim_times <- film.anim_times @ [ (times_bytes, acc) ];
        acc in
    let out_acc =
      add_accessor
        (anim_f32_bytes
           (List.concat_map Array.to_list r.anim_values))
        ~count:n_keys
        ~typ:(if path = Anim_rotation then "VEC4" else "VEC3")
        ~extra:"" in
    (* upstream Sep: a comma unless the list is still empty;
       samples counts the entries in each buffer *)
    let sep buf =
      if film.anim_samples > 0 then Buffer.add_char buf ',' in
    sep film.anim_samplers;
    Printf.bprintf film.anim_samplers
      "{\"input\":%d,\"output\":%d}" times out_acc;
    sep film.anim_channels;
    Printf.bprintf film.anim_channels
      "{\"sampler\":%d,\"target\":{\"node\":%d,\"path\":%s}}"
      film.anim_samples node (json_escape (anim_path_name path));
    film.anim_samples <- film.anim_samples + 1;
    true
