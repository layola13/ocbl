(* fbx.ml — counterpart of upstream bob tools/fbx (fbx_bin.rt,
   fbx_anim.rt, fbx_shape.rt, fbx.rt, 1770 lines): FBX 7.4 binary,
   right-handed Z up, centimetres from units(), triangulated
   shaded corner normals, group()/pivot() hierarchy, shared inst()
   geometry, one Phong material per part with embedded PNG maps,
   cameras/lights sampled per frame, clips as separate animation
   stacks from zero, bind() skeletons with half bones and skin
   clusters, fixed-topology deformation and --shape variants as
   blend shapes applied before skinning. Write-only.
   Adaptation: upstream Mesh carries material/bind/uv; here the
   caller (blender_common export_fbx_anim) hands plain records.
   even_mesh (lean triangulate + Flats edge settling) is copied
   from mesh.rt because shade() uses it when a part has neither
   UVs nor a bind. *)

open Math

type moved = Anim.moved_rec

let position p = { Anim.mq = Rig.Quat.one; s = v3 1. 1. 1.; by = p }

type clip = { cname : string; mutable cn : int; mutable cat : int;
              cloops : bool; mutable cspeed : float;
              mutable copen : float }

type material = {
  mname : string; color : v3; color2 : v3; shader : string;
  roughness : float; metallic : float; alpha : float;
  emissive : v3; emission_strength : float; bump : float;
  clearcoat : float; transmission : float; ior : float;
  ti : int array; (* image ids per slot, 0 = none *)
}

type image = { iid : int; icolor : bool; iw : int; ih : int;
               ipx : v3 array }

type part_in = {
  pname : string;
  mesh : Mesh.mesh;
  uv : (float * float) list; (* per corner, [] = box projection *)
  smooth : float;
  pivot : v3;
  has_pivot : bool;
  group : string;
  mat : material;
  tscale : float;
  bound : bool;
  copy : (int * part_in * float array) option;
}

type take = {
  tname : string;
  rest : Mesh.mesh option;
  bind : Rig.bind option;
  mutable poses : Rig.rig list; (* reversed while sampling *)
  mutable path : moved list;    (* in frame order *)
}

type camera = { cpos : v3; ctarget : v3; cfov : float;
                caperture : float; cfocus : float; cortho : bool }

type light = { lkind : string; lty : int; lpos : v3; ldir : v3;
               lcolor : v3; lpower : float; langle : float;
               lblend : float; lsize : float; lsize2 : float }

type scene_in = {
  unit : string;
  groups : (string * string list * v3) list;
  cam : camera option;
  lights : light list;
  sun : light option;
  rw : int; rh : int;
}

(* A scene snapshot for the recording: camera/lights/sun of one
   frame against the first. *)
type snap = {
  scam : camera option;
  slights : light list;
  ssun : light;
  ssun_strength : float;
  sunit : string;
  srw : int; srh : int;
}

let axis p i = if i = 0 then p.x else if i = 1 then p.y else p.z
let splat x = v3 x x x
let hadamard a b = v3 (a.x *. b.x) (a.y *. b.y) (a.z *. b.z)

(* ---- blend shape tracks (fbx_shape.rt) ---- *)

type shape = { sname : string; offsets : (int * v3) list;
               hash : int64 }

type track = {
  mutable shapes : shape list;
  mutable frames_rev : int list; (* 0 neutral, else shape index+1 *)
  mutable frames_len : int;
  mutable changed_skin : bool;
  mutable held : bool;
  mutable turned : bool;
}

let max_offsets = 16000000

let track_new () =
  { shapes = []; frames_rev = []; frames_len = 0;
    changed_skin = false; held = false; turned = false }

let track_has_shapes t = t.shapes <> []
let track_active t = t.frames_len > 0

let matches_mesh (a : Mesh.mesh) (b : Mesh.mesh) =
  Array.length a.Mesh.verts = Array.length b.Mesh.verts
  && a.Mesh.faces = b.Mesh.faces

let mirrored (a : Mesh.mesh) (b : Mesh.mesh) =
  Array.length a.Mesh.verts = Array.length b.Mesh.verts
  && List.length a.Mesh.faces = List.length b.Mesh.faces
  && List.for_all2 (fun fa fb -> fa = List.rev fb)
       a.Mesh.faces b.Mesh.faces

(* The plugin's scale() does not turn faces over as upstream
   transform() does, so a mirrored shape frame is also told by
   its signed volume flipping against the base. *)
let volume_flipped (a : Mesh.mesh) (b : Mesh.mesh) =
  let va = Mesh.volume a and vb = Mesh.volume b in
  va <> 0. && vb <> 0. && (va < 0.) <> (vb < 0.)

let track_repeat t =
  let last = match t.frames_rev with x :: _ -> x | [] -> 0 in
  t.frames_rev <- last :: t.frames_rev;
  t.frames_len <- t.frames_len + 1

let track_add t name delta animated limit =
  if delta = [] then begin
    if animated then begin
      t.frames_rev <- 0 :: t.frames_rev;
      t.frames_len <- t.frames_len + 1
    end
  end else begin
    let h = ref 0L in
    if animated then begin
      List.iter (fun (i, v) ->
        h := Rig.mix (Int64.logxor !h (Int64.of_int i)) v) delta;
      let rec findi i = function
        | [] -> None
        | s :: rest ->
            if s.hash = !h && s.offsets = delta then Some i
            else findi (i + 1) rest in
      match findi 0 t.shapes with
      | Some i ->
          t.frames_rev <- (i + 1) :: t.frames_rev;
          t.frames_len <- t.frames_len + 1;
          raise Exit
      | None ->
          t.frames_rev <- (List.length t.shapes + 1) :: t.frames_rev;
          t.frames_len <- t.frames_len + 1
    end;
    if not animated
       && List.exists (fun s -> s.sname = name) t.shapes then
      failwith ("--shape " ^ name
                ^ ": name already used by the FBX animation");
    if List.length delta > !limit then
      failwith "FBX: too many blend shape offsets; reduce frames \
                or mesh resolution";
    limit := !limit - List.length delta;
    t.shapes <- t.shapes @ [{ sname = name; offsets = delta;
                              hash = !h }]
  end

let track_add t name delta animated limit =
  try track_add t name delta animated limit with Exit -> ()

let track_capture t (base : Mesh.mesh) base_bound
    (now : Mesh.mesh) now_bind name animated limit =
  let delta = ref [] in
  Array.iteri (fun i p ->
    if i < Array.length now.Mesh.verts then begin
      let q = now.Mesh.verts.(i) in
      let at =
        if base_bound then
          match now_bind with
          | Some b when i < Array.length b.Rig.rest ->
              b.Rig.rest.(i).Rig.p
          | _ -> q
        else q in
      let d = sub at p in
      if len2 d > 1e-24 then delta := (i, d) :: !delta
    end) base.Mesh.verts;
  track_add t name (List.rev !delta) animated limit

(* anim.rt motion: how [now] is [rest] moved without a change
   of shape, if it is (Anim.motion is shadowed by the ready-made
   motions later in anim.ml, so the rule lives here too) *)
let mesh_motion rest now =
  if Array.length rest = 0
     || Array.length rest <> Array.length now then None
  else begin
    let a = rest.(0) and fa = now.(0) in
    let (i, size) = Anim.farthest rest a 0 a in
    let c = sub rest.(i) a in
    let (j, far) = Anim.farthest rest a 1 (norm c) in
    let e1 = sub rest.(j) a in
    let normal = cross c e1 in
    let (k, deep) = Anim.farthest rest a 2 (norm normal) in
    let f0 = sub now.(i) fa and f1 = sub now.(j) fa in
    let f2 = ref (sub now.(k) fa) and e2 = ref (sub rest.(k) a) in
    if not (far > size *. 1e-6) then None
    else begin
      if not (deep > size *. 1e-6) then begin
        e2 := normal;
        f2 := mul (cross f0 f1) (size /. len f0)
      end;
      let vol = 1. /. dot !e2 normal in
      let g0 = mul (cross e1 !e2) vol in
      let g1 = mul (cross !e2 c) vol in
      let g2 = mul normal vol in
      let f = [| f0; f1; !f2 |] in
      let x = Anim.mixed f g0.x g1.x g2.x in
      let y = Anim.mixed f g0.y g1.y g2.y in
      let z = Anim.mixed f g0.z g1.z g2.z in
      let s = ref (v3 (len x) (len y) (len z)) in
      if dot (cross x y) z < 0. then s := { !s with z = -. !s.z };
      let q = Anim.quat_of (mul x (1. /. !s.x))
          (mul y (1. /. !s.y)) (mul z (1. /. !s.z)) in
      let quat = { Rig.w = q.(3); v = v3 q.(0) q.(1) q.(2) } in
      let m = { Anim.mq = quat; s = !s;
                by = sub fa (Rig.Quat.turn quat
                       (hadamard a !s)) } in
      let ok = ref true in
      Array.iteri (fun idx p ->
        if not (len (sub (Anim.moved_of m p) now.(idx))
                <= len f0 *. 1e-5)
        then ok := false) rest;
      if !ok then Some m else None
    end
  end

(* Use a transform while it explains every vertex. On the first
   non-rigid frame, convert earlier rigid frames into shapes. *)
let track_sample t (base : Mesh.mesh) part path end_ limit =
  match part with
  | Some now when matches_mesh base now || mirrored base now ->
      let rigid =
        if track_active t then None
        else mesh_motion base.Mesh.verts now.Mesh.verts in
      (match rigid with
       | Some m -> Some m
       | None ->
           if not (track_active t) then
             List.iter (fun m ->
               let delta = ref [] in
               Array.iteri (fun i p ->
                 let d = sub (Anim.moved_of m p) p in
                 if len2 d > 1e-24 then delta := (i, d) :: !delta)
                 base.Mesh.verts;
               track_add t
                 (Printf.sprintf "frame_%d" t.frames_len)
                 (List.rev !delta) true limit) path;
           if not (matches_mesh base now)
              || volume_flipped base now then t.turned <- true;
           track_capture t base false now None
             (Printf.sprintf "frame_%d" t.frames_len) true limit;
           Some (position zero))
  | _ ->
      if end_ then begin
        if part <> None then t.held <- true;
        if track_active t then track_repeat t;
        match List.rev path with m :: _ -> Some m | [] -> None
      end else begin
        let fresh = track_new () in
        t.shapes <- fresh.shapes; t.frames_rev <- [];
        t.frames_len <- 0; t.changed_skin <- false;
        t.held <- false; t.turned <- false;
        None
      end

(* A shape on a skin is applied in bind space, before the joints
   move. A normal pose reuses the same rest key, no vertex scan. *)
let track_skin_sample t (base : Mesh.mesh) base_bind part end_ limit =
  let done_ = ref false in
  (match base_bind, part with
   | Some a, Some (now, Some b) ->
       if a.Rig.key = b.Rig.key
          && Array.length a.Rig.rest = Array.length b.Rig.rest
       then begin
         t.frames_rev <- 0 :: t.frames_rev;
         t.frames_len <- t.frames_len + 1;
         done_ := true
       end else begin
         let turned = mirrored base now
                      || volume_flipped base now in
         if (turned || matches_mesh base now)
            && Array.length b.Rig.rest
               = Array.length base.Mesh.verts
            && Rig.alike a.Rig.rig b.Rig.rig then begin
           let changed = ref false in
           Array.iteri (fun i x ->
             if i < Array.length b.Rig.rest then begin
               let y = b.Rig.rest.(i) in
               if x.Rig.s.Rig.b <> y.Rig.s.Rig.b
                  || x.Rig.s.Rig.w <> y.Rig.s.Rig.w
               then changed := true
             end) a.Rig.rest;
           if !changed then t.changed_skin <- true;
           if turned then t.turned <- true;
           track_capture t base true now (Some b)
             (Printf.sprintf "frame_%d" t.frames_len) true limit;
           done_ := true
         end
       end
   | _ -> ());
  if not !done_ then begin
    if not end_ then t.changed_skin <- true;
    if end_ && part <> None then t.held <- true;
    track_repeat t
  end

(* ---- recording (fbx.rt Recording) ---- *)

type lamp = { mutable lpath : moved list;
              mutable lcolor : v3 list;
              mutable lintensity : v3 list }

type recording = {
  shapes : track array;
  limit : int ref;
  mutable changed_lights : bool;
  mutable lamps : lamp list;
  mutable lens : v3 list;
  mutable focus : v3 list;
  mutable fov : v3 list;
}

let recording_new nparts =
  { shapes = Array.init nparts (fun _ -> track_new ());
    limit = ref max_offsets; changed_lights = false; lamps = [];
    lens = []; focus = []; fov = [] }

let record samples k first now =
  if samples = [] then
    if first = now then []
    else List.init k (fun _ -> first) @ [now]
  else samples @ [now]

let aspect_of w h = float_of_int w /. float_of_int (max 1 h)

let focal c ratio =
  18. /. ratio /. tan (Rig.deg (c.cfov *. 0.5))

let focus_of c =
  if c.cfocus > 0. then c.cfocus else len (sub c.ctarget c.cpos)

let basis x y z =
  let q = Export.quat_of x y z in
  { Rig.w = q.(3); v = v3 q.(0) q.(1) q.(2) }

let lamp_pose l =
  let m = position l.lpos in
  if l.lty <> 0 && len2 l.ldir > 0. then begin
    let y = neg (norm l.ldir) in
    let x = Rig.perp y in
    { m with Anim.mq = basis x y (cross x y) }
  end else m

let rec_lamp rec_ i k first now =
  if k = 0 then
    rec_.lamps <- rec_.lamps
      @ [{ lpath = []; lcolor = []; lintensity = [] }]
  else begin
    let l = List.nth rec_.lamps i in
    l.lpath <- record l.lpath k (lamp_pose first) (lamp_pose now);
    l.lcolor <- record l.lcolor k first.lcolor now.lcolor;
    l.lintensity <- record l.lintensity k
      (splat (first.lpower *. 100.)) (splat (now.lpower *. 100.))
  end

let rec_sample rec_ base frame k =
  (match base.scam, frame.scam with
   | Some a, Some b ->
       let cm = Export.unit_mm base.sunit /. 10. in
       let ratio = aspect_of base.srw base.srh in
       rec_.lens <- record rec_.lens k
         (splat (focal a ratio)) (splat (focal b ratio));
       rec_.fov <- record rec_.fov k (splat a.cfov) (splat b.cfov);
       (* thousandths of a scene unit for the focus curve *)
       rec_.focus <- record rec_.focus k
         (splat (focus_of a *. cm *. 1000.))
         (splat (focus_of b *. cm *. 1000.))
   | Some a, None ->
       let cm = Export.unit_mm base.sunit /. 10. in
       let ratio = aspect_of base.srw base.srh in
       rec_.lens <- record rec_.lens k
         (splat (focal a ratio)) (splat (focal a ratio));
       rec_.fov <- record rec_.fov k (splat a.cfov) (splat a.cfov);
       rec_.focus <- record rec_.focus k
         (splat (focus_of a *. cm *. 1000.))
         (splat (focus_of a *. cm *. 1000.))
   | _ -> ());
  if List.length base.slights <> List.length frame.slights then
    rec_.changed_lights <- true;
  List.iteri (fun i l ->
    let other =
      match List.nth_opt frame.slights i with
      | Some v when v.lty = l.lty -> Some v
      | _ -> None in
    if other = None then rec_.changed_lights <- true;
    rec_lamp rec_ i k l (match other with Some v -> v | None -> l))
    base.slights;
  if base.ssun_strength > 0. then
    rec_lamp rec_ (List.length base.slights) k base.ssun frame.ssun
  else if frame.ssun_strength > 0. then
    rec_.changed_lights <- true

(* ---- FBX 7.4 binary records (fbx_bin.rt) ---- *)

let ticks frame fps =
  Int64.of_float
    (Float.round (float_of_int frame *. 46186158000.
                  /. float_of_int fps))

type file = {
  mutable buf : Bytes.t;
  mutable len : int;
  mutable invalid : bool;
  mutable next : int64;
  mutable links : (int64 * int64 * string) list; (* reversed *)
  counts : (string * int * int ref) list;
  mutable takes : (string * int64) list;
  mutable total_at : int;
  mutable objects_at : int;
}

let ensure f n =
  if f.len + n > Bytes.length f.buf then begin
    let cap = ref (max 65536 (Bytes.length f.buf)) in
    while f.len + n > !cap do cap := !cap * 2 done;
    let nb = Bytes.create !cap in
    Bytes.blit f.buf 0 nb 0 f.len;
    f.buf <- nb
  end

let put_byte f b =
  ensure f 1;
  Bytes.set_uint8 f.buf f.len b;
  f.len <- f.len + 1

let put_bytes f s =
  let n = String.length s in
  ensure f n;
  Bytes.blit_string s 0 f.buf f.len n;
  f.len <- f.len + n

let raw32 f v =
  ensure f 4;
  Bytes.set_int32_le f.buf f.len v;
  f.len <- f.len + 4

let raw64 f v =
  ensure f 8;
  Bytes.set_int64_le f.buf f.len v;
  f.len <- f.len + 8

let patch f pos v = Bytes.set_int32_le f.buf pos v

let sample f x =
  let bits = Int32.bits_of_float x in
  if Int32.logand bits 0x7f800000l = 0x7f800000l then
    f.invalid <- true;
  raw32 f bits

let real f x =
  if not (Float.is_finite x) then f.invalid <- true;
  raw64 f (Int64.bits_of_float x)

let point f p = real f p.x; real f p.y; real f p.z

let size f n =
  if n > 0xFFFFFFFF then begin f.invalid <- true; 0l end
  else Int32.of_int n

let null13 = String.make 13 '\000'

let begin_node f name =
  let start = f.len in
  put_bytes f null13;
  Bytes.set_uint8 f.buf (start + 12) (min 255 (String.length name));
  put_bytes f name;
  start

let props f start count =
  let first = start + 13 + Bytes.get_uint8 f.buf (start + 12) in
  let bytes = size f (f.len - first) in
  patch f (start + 4) (Int32.of_int count);
  patch f (start + 8) bytes

let leaf f start count =
  props f start count;
  let e = size f f.len in
  patch f start e

let end_node f start =
  put_bytes f null13;
  let e = size f f.len in
  patch f start e

let prop_int f x = put_byte f (Char.code 'I'); raw32 f x
let prop_long f x = put_byte f (Char.code 'L'); raw64 f x
let prop_double f x = put_byte f (Char.code 'D'); real f x

let prop_bytes f tag data =
  put_byte f (Char.code tag);
  raw32 f (size f (String.length data));
  put_bytes f data

let prop_string f s = prop_bytes f 'S' s

let blob f name data =
  let a = begin_node f name in
  prop_bytes f 'R' data;
  leaf f a 1

let text f name s =
  let a = begin_node f name in
  prop_string f s;
  leaf f a 1

let integer f name v =
  let a = begin_node f name in
  prop_int f (Int32.of_int v);
  leaf f a 1

let number f name v =
  let a = begin_node f name in
  prop_double f v;
  leaf f a 1

let id_node f name v =
  let a = begin_node f name in
  prop_long f v;
  leaf f a 1

let array_node f name kind n =
  let a = begin_node f name in
  put_byte f (Char.code kind);
  raw32 f (size f n);
  raw32 f 0l;
  raw32 f (size f (n * (if kind = 'd' || kind = 'l' then 8 else 4)));
  a

let property f name typ sub flags =
  let a = begin_node f "P" in
  prop_string f name;
  prop_string f typ;
  prop_string f sub;
  prop_string f flags;
  a

let p_int f name typ v =
  let a = property f name typ
      (if typ = "int" then "Integer" else "") "" in
  prop_int f v;
  leaf f a 5

let p_time f name v =
  let a = property f name "KTime" "Time" "" in
  prop_long f v;
  leaf f a 5

let p_real f name v =
  let a = property f name "double" "Number" "" in
  prop_double f v;
  leaf f a 5

let p_text f name v =
  let a = property f name "KString" "" "" in
  prop_string f v;
  leaf f a 5

let p_vec f name typ v =
  let a = property f name typ "" "A" in
  prop_double f v.x;
  prop_double f v.y;
  prop_double f v.z;
  leaf f a 7

let reserve f =
  let id = f.next in
  f.next <- Int64.succ id;
  id

let object_ f kind id name sub =
  List.iter (fun (k, _, n) -> if k = kind then incr n) f.counts;
  let class_ = match kind with
    | "AnimationStack" -> "AnimStack"
    | "AnimationLayer" -> "AnimLayer"
    | "AnimationCurveNode" -> "AnimCurveNode"
    | "AnimationCurve" -> "AnimCurve"
    | "Deformer" when sub = "Cluster" || sub = "BlendShapeChannel" ->
        "SubDeformer"
    | _ -> kind in
  let a = begin_node f kind in
  prop_long f id;
  prop_string f (name ^ "\000\001" ^ class_);
  prop_string f sub;
  props f a 3;
  a

let link f from to_ prop = f.links <- (from, to_, prop) :: f.links

let file_new fps last =
  let f = { buf = Bytes.create 65536; len = 0; invalid = false;
            next = 1000L; links = []; counts = []; takes = [];
            total_at = 0; objects_at = 0 } in
  put_bytes f "Kaydara FBX Binary  \000\026\000";
  raw32 f 7400l;
  let h = begin_node f "FBXHeaderExtension" in
  integer f "FBXHeaderVersion" 1003;
  integer f "FBXVersion" 7400;
  integer f "EncryptionType" 0;
  let stamp = begin_node f "CreationTimeStamp" in
  integer f "Version" 1000;
  integer f "Year" 1970;
  integer f "Month" 1;
  integer f "Day" 1;
  integer f "Hour" 10;
  integer f "Minute" 0;
  integer f "Second" 0;
  integer f "Millisecond" 0;
  end_node f stamp;
  text f "Creator" "Bob FBX";
  end_node f h;
  blob f "FileId"
    "\x28\xb3\x2a\xeb\xb6\x24\xcc\xc2\xbf\xc8\xb0\x2a\xa9\x2b\xfc\xf1";
  text f "CreationTime" "1970-01-01 10:00:00:000";
  text f "Creator" "Bob FBX";
  let g = begin_node f "GlobalSettings" in
  integer f "Version" 1000;
  let p = begin_node f "Properties70" in
  (* right handed, +Z up, +X right; lengths in centimetres *)
  p_int f "UpAxis" "int" 2l;
  p_int f "UpAxisSign" "int" 1l;
  p_int f "FrontAxis" "int" 1l;
  p_int f "FrontAxisSign" "int" (-1l);
  p_int f "CoordAxis" "int" 0l;
  p_int f "CoordAxisSign" "int" 1l;
  p_int f "OriginalUpAxis" "int" 2l;
  p_int f "OriginalUpAxisSign" "int" 1l;
  p_real f "UnitScaleFactor" 1.;
  p_real f "OriginalUnitScaleFactor" 1.;
  let mode = match fps with
    | 120 -> 1 | 100 -> 2 | 60 -> 3 | 50 -> 4 | 48 -> 5 | 30 -> 6
    | 25 -> 10 | 24 -> 11 | 96 -> 15 | 72 -> 16 | _ -> 14 in
  p_int f "TimeMode" "enum" (Int32.of_int mode);
  p_real f "CustomFrameRate" (float_of_int fps);
  p_time f "TimeSpanStart" 0L;
  p_time f "TimeSpanStop" (ticks last fps);
  end_node f p;
  end_node f g;
  let docs = begin_node f "Documents" in
  integer f "Count" 1;
  let doc = begin_node f "Document" in
  prop_long f 1L;
  prop_string f "Scene";
  prop_string f "Scene";
  props f doc 3;
  let p = begin_node f "Properties70" in
  p_text f "ActiveAnimStackName" "";
  end_node f p;
  id_node f "RootNode" 0L;
  end_node f doc;
  end_node f docs;
  let refs = begin_node f "References" in
  end_node f refs;
  let defs = begin_node f "Definitions" in
  integer f "Version" 100;
  integer f "Count" 0;
  f.total_at <- f.len - 4;
  let counts = ref [] in
  List.iter (fun kind ->
    let item = begin_node f "ObjectType" in
    prop_string f kind;
    props f item 1;
    integer f "Count" 0;
    counts := !counts
      @ [(kind, f.len - 4,
          ref (if kind = "GlobalSettings" then 1 else 0))];
    end_node f item)
    ["GlobalSettings"; "Model"; "NodeAttribute"; "Geometry";
     "Material"; "Texture"; "Video"; "Pose"; "Deformer";
     "AnimationStack"; "AnimationLayer"; "AnimationCurveNode";
     "AnimationCurve"];
  end_node f defs;
  let objects_at = begin_node f "Objects" in
  { f with counts = !counts; objects_at }

let take_index f name stop = f.takes <- f.takes @ [(name, stop)]

let file_finish f =
  end_node f f.objects_at;
  let total = ref 0 in
  List.iter (fun (_, at, n) ->
    patch f at (Int32.of_int !n);
    total := !total + !n) f.counts;
  patch f f.total_at (Int32.of_int !total);
  let links = begin_node f "Connections" in
  List.iter (fun (from, to_, prop) ->
    let a = begin_node f "C" in
    prop_string f (if prop = "" then "OO" else "OP");
    prop_long f from;
    prop_long f to_;
    if prop <> "" then prop_string f prop;
    leaf f a (if prop = "" then 3 else 4)) (List.rev f.links);
  end_node f links;
  if f.takes <> [] then begin
    let takes = begin_node f "Takes" in
    text f "Current" (fst (List.hd f.takes));
    List.iter (fun (name, stop) ->
      let take = begin_node f "Take" in
      prop_string f name;
      props f take 1;
      text f "FileName" (name ^ ".tak");
      List.iter (fun key ->
        let range = begin_node f key in
        prop_long f 0L;
        prop_long f stop;
        leaf f range 2) ["LocalTime"; "ReferenceTime"];
      end_node f take) f.takes;
    end_node f takes
  end;
  put_bytes f null13;
  put_bytes f "\xfa\xbc\xab\x09\xd0\xc8\xd4\x66\xb1\x76\xfb\x83\x1c\xf7\x26\x7e";
  raw32 f 0l;
  for _ = 1 to 16 - (f.len mod 16) do put_byte f 0 done;
  raw32 f 7400l;
  put_bytes f (String.make 120 '\000');
  put_bytes f "\xf8\x5a\x8c\x6a\xde\xf5\xd9\x7e\xec\xe9\x0c\xe3\x75\x8f\x29\x0b";
  if f.invalid || f.len > 0xFFFFFFFF then
    Error "FBX: non-finite value or file too large for FBX 7.4"
  else Ok (Bytes.sub_string f.buf 0 f.len)

(* ---- takes, joints, skin (fbx_anim.rt) ---- *)

(* XYZ Euler angles in degrees; at a pole keep Z at its previous
   value, and pick the closer of the two decompositions. *)
let angles q prev =
  let x = Rig.Quat.turn q (v3 1. 0. 0.) in
  let y = Rig.Quat.turn q (v3 0. 1. 0.) in
  let z = Rig.Quat.turn q (v3 0. 0. 1.) in
  let c = sqrt (x.x *. x.x +. x.y *. x.y) in
  let pitch = atan2 (-.x.z) c in
  let r =
    if c < 1e-8 then begin
      let yaw = Rig.deg prev.z in
      v3 (atan2 (-.z.y) y.y +. (if x.z < 0. then yaw else -.yaw))
        pitch yaw
    end else
      v3 (atan2 y.z z.z) pitch (atan2 x.y x.x) in
  let r = mul r (180. /. pi) in
  let near a b = a +. Float.round ((b -. a) /. 360.) *. 360. in
  let wrap v =
    v3 (near v.x prev.x) (near v.y prev.y) (near v.z prev.z) in
  let a = wrap r in
  let b = wrap (v3 (r.x +. 180.) (180. -. r.y) (r.z +. 180.)) in
  if len2 (sub a prev) <= len2 (sub b prev) then a else b

let model f id name kind parent (home : moved) cm =
  let a = object_ f "Model" id name kind in
  integer f "Version" 232;
  let p = begin_node f "Properties70" in
  p_vec f "Lcl Translation" "Lcl Translation" (mul home.Anim.by cm);
  p_vec f "Lcl Rotation" "Lcl Rotation" (angles home.Anim.mq zero);
  p_vec f "Lcl Scaling" "Lcl Scaling" home.Anim.s;
  if kind <> "Null" then p_int f "DefaultAttributeIndex" "int" 0l;
  p_int f "RotationOrder" "enum" 0l;
  p_int f "RotationActive" "bool" 1l;
  p_int f "InheritType" "enum" 1l;
  end_node f p;
  text f "Culling" "CullingOff";
  end_node f a;
  link f id parent ""

let layers f spans fps =
  List.map (fun span ->
    if span.cn < 2 then 0L
    else begin
      let name = if span.cname = "" then "clip" else span.cname in
      let stack = reserve f in
      let a = object_ f "AnimationStack" stack name "" in
      let p = begin_node f "Properties70" in
      let stop = ticks (span.cn - 1) fps in
      take_index f name stop;
      p_time f "LocalStart" 0L;
      p_time f "LocalStop" stop;
      p_time f "ReferenceStart" 0L;
      p_time f "ReferenceStop" stop;
      p_int f "BobLoop" "bool" (if span.cloops then 1l else 0l);
      p_real f "BobSpeed" span.cspeed;
      end_node f p;
      end_node f a;
      let id = reserve f in
      let layer = object_ f "AnimationLayer" id name "" in
      let p = begin_node f "Properties70" in
      p_real f "Weight" 100.;
      end_node f p;
      end_node f layer;
      link f id stack "";
      id
    end) spans

let channel i scalar =
  if scalar <> "" then scalar
  else if i = 0 then "d|X" else if i = 1 then "d|Y" else "d|Z"

let curve_node f layer target prop name home scalar =
  let id = reserve f in
  let a = object_ f "AnimationCurveNode" id name "" in
  let p = begin_node f "Properties70" in
  for i = 0 to (if scalar = "" then 2 else 0) do
    let k = property f (channel i scalar) "Number" "" "A" in
    prop_double f (axis home i);
    leaf f k 5
  done;
  end_node f p;
  end_node f a;
  link f id layer "";
  link f id target prop;
  id

let curve f node ax scalar home keys fps =
  let id = reserve f in
  let a = object_ f "AnimationCurve" id "" "" in
  number f "Default" home;
  integer f "KeyVer" 4008;
  let time = array_node f "KeyTime" 'l' (List.length keys) in
  List.iter (fun (frame, _) -> raw64 f (ticks frame fps)) keys;
  leaf f time 1;
  let values = array_node f "KeyValueFloat" 'f' (List.length keys) in
  List.iter (fun (_, v) -> sample f v) keys;
  leaf f values 1;
  let flags = array_node f "KeyAttrFlags" 'i' 1 in
  raw32 f 4l; (* linear interpolation *)
  leaf f flags 1;
  let data = array_node f "KeyAttrDataFloat" 'f' 4 in
  raw64 f 0L;
  raw64 f 0L;
  leaf f data 1;
  let count = array_node f "KeyAttrRefCount" 'i' 1 in
  raw32 f (Int32.of_int (List.length keys));
  leaf f count 1;
  end_node f a;
  link f id node (channel ax scalar)

let write_keys f layer target prop short scalar initial values scale fps =
  let node = curve_node f layer target prop short
      (mul initial scale) scalar in
  for ax = 0 to (if scalar = "" then 2 else 0) do
    let keys = ref [] in
    let n = Array.length values in
    for i = 0 to n - 1 do
      let x = axis values.(i) ax in
      if i = 0 || i + 1 = n
         || axis values.(i - 1) ax <> x
         || axis values.(i + 1) ax <> x
      then keys := (i, x *. scale) :: !keys
    done;
    curve f node ax scalar (axis initial ax *. scale)
      (List.rev !keys) fps
  done

let attribute f target prop scalar samples spans layer_ids fps =
  match samples with
  | [] -> ()
  | initial :: _ ->
      let arr = Array.of_list samples in
      List.iter2 (fun span layer ->
        if layer <> 0L then begin
          let values = Array.init span.cn
              (fun k -> arr.(span.cat + k)) in
          write_keys f layer target prop prop scalar initial
            values 1. fps
        end) spans layer_ids

let animate f target (home : moved) (samples : moved list) cm spans layer_ids fps free =
  if samples <> [] then begin
    let arr = Array.of_list samples in
    let base = angles home.Anim.mq zero in
    (* channels chosen across all takes; a still clip keys the
       rest pose too, so switching actions resets *)
    let moves = List.exists
        (fun (m : moved) -> len2 (sub m.Anim.by home.Anim.by) > 1e-18) samples in
    let turns = List.exists (fun (m : moved) ->
      len2 (Rig.Quat.mul m.Anim.mq
              (Rig.Quat.inv home.Anim.mq)).Rig.v > 1e-24) samples in
    let scales = List.exists
        (fun (m : moved) -> len2 (sub m.Anim.s home.Anim.s) > 1e-18) samples in
    List.iter2 (fun span layer ->
      if layer <> 0L then
        List.iter (fun (kind, prop, short, initial, used) ->
          if used then begin
            let prev = ref base in
            let values = Array.init span.cn (fun k ->
              let m = arr.(span.cat + k) in
              prev := (if kind = 0 then m.Anim.by
                       else if kind = 1 then angles m.Anim.mq !prev
                       else m.Anim.s);
              !prev) in
            if span.cloops && not free then begin
              let delta = sub !prev values.(0) in
              let gap =
                if kind = 1 then begin
                  let close v =
                    abs_float (Rig.deg
                      (v -. Float.round (v /. 360.) *. 360.)) in
                  max (close delta.x)
                    (max (close delta.y) (close delta.z))
                end else len delta in
              if gap > span.copen then span.copen <- gap
            end;
            write_keys f layer target prop short "" initial values
              (if kind = 0 then cm else 1.) fps
          end)
          [(0, "Lcl Translation", "T", home.Anim.by, moves);
           (1, "Lcl Rotation", "R", base, turns);
           (2, "Lcl Scaling", "S", home.Anim.s, scales)])
      spans layer_ids
  end

let joint rig i rest_ =
  let n = Rig.bone_count rig in
  let b = Rig.get rig (i mod n) in
  let parent =
    if b.Rig.up = Rig.root then zero
    else (Rig.get rig b.Rig.up).Rig.head in
  let m = position (sub b.Rig.head parent) in
  if rest_ then m
  else { Anim.by = add m.Anim.by b.Rig.mv;
         mq = (if i < n then b.Rig.q else Rig.Quat.half b.Rig.q);
         s = splat 1. }

(* Rest axes are world aligned; half bones are siblings of their
   full-rotation counterparts. *)
let skeleton f take cm spans layer_ids fps =
  let poses = Array.of_list (List.rev take.poses) in
  let rig = poses.(0) in
  let n = Rig.bone_count rig in
  let root = reserve f in
  model f root "skeleton" "Null" 0L (position zero) cm;
  let ids = Array.make (2 * n + 1) 0L in
  ids.(0) <- root;
  let named = match spans with s :: _ -> s.cname <> "" | [] -> false in
  for i = 0 to 2 * n - 1 do
    let k = i mod n in
    let bone = Rig.get rig k in
    let parent =
      if bone.Rig.up = Rig.root then root else ids.(bone.Rig.up + 1) in
    let id = reserve f in
    let name = Rig.alias rig k ^ (if i < n then "" else "_half") in
    let home = joint rig i named in
    model f id name "LimbNode" parent home cm;
    let attr = reserve f in
    let a = object_ f "NodeAttribute" attr name "LimbNode" in
    text f "TypeFlags" "Skeleton";
    let p = begin_node f "Properties70" in
    p_real f "Size" (len (sub bone.Rig.tail bone.Rig.head) *. cm);
    end_node f p;
    end_node f a;
    link f attr id "";
    let path = Array.to_list
        (Array.map (fun r -> joint r i false) poses) in
    animate f id home path cm spans layer_ids fps
      (k = Rig.base rig);
    ids.(i + 1) <- id
  done;
  ids

let matrix_node f name by =
  let a = array_node f name 'd' 16 in
  for i = 0 to 15 do
    real f (if i >= 12 && i < 15 then axis by (i - 12)
            else if i mod 5 = 0 then 1. else 0.)
  done;
  leaf f a 1

let bind_node f id by =
  let a = begin_node f "PoseNode" in
  id_node f "Node" id;
  matrix_node f "Matrix" by;
  end_node f a

let skin f model_id geo take ids cm fans =
  match take.bind with
  | None -> ()
  | Some bind ->
      let poses = Array.of_list (List.rev take.poses) in
      let rig = poses.(0) in
      let n = Rig.bone_count rig in
      let skin_id = reserve f in
      let a = object_ f "Deformer" skin_id take.tname "Skin" in
      integer f "Version" 101;
      number f "Link_DeformAcuracy" 50.;
      text f "SkinningType" "Linear";
      end_node f a;
      link f skin_id geo "";
      let pose = reserve f in
      let a = object_ f "Pose" pose take.tname "BindPose" in
      text f "Type" "BindPose";
      integer f "Version" 100;
      integer f "NbPoseNodes" (Array.length ids + 1);
      bind_node f model_id zero;
      bind_node f ids.(0) zero;
      let clusters = Array.make (Array.length ids - 1) [] in
      for i = 0 to Array.length ids - 2 do
        bind_node f ids.(i + 1)
          (mul (Rig.get rig (i mod n)).Rig.head cm)
      done;
      end_node f a;
      Array.iteri (fun i v ->
        for k = 0 to 3 do
          let w = v.Rig.s.Rig.w.(k) in
          if w > 0. then begin
            let b = v.Rig.s.Rig.b.(k) in
            if b < Array.length clusters then
              clusters.(b) <- (i, w) :: clusters.(b)
          end
        done) bind.Rig.rest;
      List.iter (fun (idx, ring) ->
        let sums = Array.make (Array.length clusters) 0. in
        List.iter (fun v ->
          if v < Array.length bind.Rig.rest then begin
            let s = bind.Rig.rest.(v).Rig.s in
            for k = 0 to 3 do
              if s.Rig.w.(k) > 0. && s.Rig.b.(k) < Array.length sums
              then sums.(s.Rig.b.(k)) <-
                     sums.(s.Rig.b.(k)) +. s.Rig.w.(k)
            done
          end) ring;
        Array.iteri (fun i value ->
          if value > 0. then
            clusters.(i) <-
              (idx, value /. float_of_int (List.length ring))
              :: clusters.(i)) sums) fans;
      Array.iteri (fun i weights ->
        let weights = List.rev weights in
        if weights <> [] then begin
          let head = mul (Rig.get rig (i mod n)).Rig.head cm in
          let id = reserve f in
          let a = object_ f "Deformer" id take.tname "Cluster" in
          integer f "Version" 100;
          let indexes = array_node f "Indexes" 'i'
              (List.length weights) in
          List.iter (fun (v, _) -> raw32 f (Int32.of_int v)) weights;
          leaf f indexes 1;
          let values = array_node f "Weights" 'd'
              (List.length weights) in
          List.iter (fun (_, w) -> real f w) weights;
          leaf f values 1;
          (* Transform in link space, TransformLink in world *)
          matrix_node f "Transform" (neg head);
          matrix_node f "TransformLink" head;
          matrix_node f "TransformAssociateModel" zero;
          end_node f a;
          link f id skin_id "";
          link f ids.(i + 1) id ""
        end) clusters

(* blend shapes write (fbx_shape.rt Track::write) *)
let track_write (t : track) f geo cm spans layer_ids fps fans =
  if t.shapes <> [] then begin
    let deformer = reserve f in
    let a = object_ f "Deformer" deformer "Shapes" "BlendShape" in
    integer f "Version" 100;
    end_node f a;
    link f deformer geo "";
    let frames = Array.of_list (List.rev t.frames_rev) in
    List.iteri (fun i shape ->
      let ch = reserve f in
      let a = object_ f "Deformer" ch shape.sname
          "BlendShapeChannel" in
      integer f "Version" 100;
      let p = begin_node f "Properties70" in
      let prop = property f "DeformPercent" "Number" "" "A" in
      prop_double f 0.;
      leaf f prop 5;
      end_node f p;
      number f "DeformPercent" 0.;
      let full = array_node f "FullWeights" 'd' 1 in
      real f 100.;
      leaf f full 1;
      end_node f a;
      link f ch deformer "";
      let id = reserve f in
      let a = object_ f "Geometry" id shape.sname "Shape" in
      integer f "Version" 100;
      (* triangulation centroids follow their original polygon *)
      let extra = ref [] in
      List.iter (fun (k, ring) ->
        let sum = ref zero in
        List.iter (fun j ->
          match List.assoc_opt j shape.offsets with
          | Some d -> sum := add !sum d
          | None -> ()) ring;
        if len2 !sum > 0. then
          extra := (k, mul !sum
                      (1. /. float_of_int (List.length ring)))
                   :: !extra) fans;
      let extra = List.rev !extra in
      let all = shape.offsets @ extra in
      let indices = array_node f "Indexes" 'i' (List.length all) in
      List.iter (fun (k, _) -> raw32 f (Int32.of_int k)) all;
      leaf f indices 1;
      let points = array_node f "Vertices" 'd'
          (3 * List.length all) in
      List.iter (fun (_, d) -> point f (mul d cm)) all;
      leaf f points 1;
      end_node f a;
      link f id ch "";
      (* explicit --shape sliders stay unkeyed; animated channels
         reset to zero in clips that never use the target *)
      if Array.exists (fun v -> v = i + 1) frames then
        List.iter2 (fun span layer ->
          if layer <> 0L then begin
            let keys = ref [] in
            let on = ref false in
            for k = 0 to span.cn - 1 do
              let value = frames.(span.cat + k) = i + 1 in
              if k = 0 || value <> !on then begin
                if k > 0
                   && (match !keys with
                       | (last, _) :: _ -> last < k - 1
                       | [] -> true)
                then keys := (k - 1, if !on then 100. else 0.)
                             :: !keys;
                keys := (k, if value then 100. else 0.) :: !keys;
                on := value
              end
            done;
            let last = span.cn - 1 in
            (match !keys with
             | (k, _) :: _ when k < last ->
                 keys := (last, if !on then 100. else 0.) :: !keys
             | _ -> ());
            let node = curve_node f layer ch "DeformPercent"
                "DeformPercent" zero "d|DeformPercent" in
            curve f node 0 "d|DeformPercent" 0.
              (List.rev !keys) fps
          end) spans layer_ids) t.shapes
  end

(* ---- even_mesh (mesh.rt): lean triangulate + Flats settling ---- *)

let tri_normal a b c = cross (sub b a) (sub c a)

let angle_at c a b =
  let a = sub a c and b = sub b c in
  (dot a b, len (cross a b))

type flats = {
  fvs : v3 array;
  fof : int array;   (* corner each half-edge starts at, -1 none *)
  ftwin : int array;
  fup : v3 array;
}

let next_h h = if h mod 3 = 2 then h - 2 else h + 1

let flats_at m h = m.fvs.(m.fof.(h))

let flats_wide m h p =
  let a = next_h h in
  tri_normal p (flats_at m a) (flats_at m (next_h a))

let flats_level m h g =
  dot m.fup.(h / 3) m.fup.(g / 3) > 1. -. 1e-11

let flats_join m x y =
  if x >= 0 then m.ftwin.(x) <- y;
  if y >= 0 then m.ftwin.(y) <- x

let flats_link m =
  let n = Array.length m.fof in
  let cap = ref 1 in
  while !cap < 2 * n do cap := !cap * 2 done;
  let tab = Array.make !cap (-1) in
  let mask = !cap - 1 in
  for h = 0 to n - 1 do
    let a = m.fof.(h) and b = m.fof.(next_h h) in
    List.iter (fun (a, b, back) ->
      let key = Int64.mul
          (Int64.logor (Int64.shift_left (Int64.of_int a) 32)
             (Int64.of_int b)) 0x9E3779B97F4A7C15L in
      let i = ref (Int64.to_int
                     (Int64.shift_right_logical key 32) land mask) in
      let g = ref tab.(!i) in
      while !g >= 0
            && (m.fof.(!g) <> a || m.fof.(next_h !g) <> b) do
        i := (!i + 1) land mask;
        g := tab.(!i)
      done;
      if not back then tab.(!i) <- h
      else if !g >= 0 && a <> b && m.ftwin.(!g) < 0 then
        flats_join m !g h)
      [(a, b, false); (b, a, true)]
  done

let flats_fan m g =
  let out = ref [] in
  let h = ref g in
  let ok = ref false in
  while !h >= 0 && not !ok do
    out := !h :: !out;
    h := m.ftwin.(next_h (next_h !h));
    if !h = g then ok := true
  done;
  if !ok then Some (List.rev !out) else None

let flats_drop m fan =
  let p = flats_at m (List.hd fan) in
  let ends = [| p; p |] in
  let n = ref 0 in
  List.iter (fun h ->
    if not (flats_level m h m.ftwin.(h)) then begin
      ends.(!n mod 2) <- flats_at m (next_h h);
      incr n
    end) fan;
  let (x, y) = angle_at p ends.(0) ends.(1) in
  if List.length fan >= 3
     && not (!n > 0 && (!n <> 2 || y > -1e-7 *. x)) then begin
    let done_ = ref false in
    List.iter (fun h ->
      if not !done_ then begin
        let g = m.ftwin.(h) in
        let w = flats_at m (next_h h) in
        if (!n = 0 || not (flats_level m h g))
           && List.for_all (fun f ->
                f = h || f = next_h g
                || dot (norm (flats_wide m f w)) m.fup.(f / 3) > 0.5)
                fan
        then begin
          let to_ = m.fof.(next_h h) in
          List.iter (fun f -> m.fof.(f) <- to_) fan;
          List.iter (fun h ->
            let a = next_h h and b = next_h (next_h h) in
            flats_join m m.ftwin.(a) m.ftwin.(b);
            List.iter (fun h -> m.fof.(h) <- -1) [h; a; b])
            [h; g];
          done_ := true
        end
      end) fan
  end

let flats_turn m h todo =
  let g = m.ftwin.(h) in
  if g >= 0 && m.fof.(h) >= 0 then begin
    let p = m.fup.(h / 3) and q = m.fup.(g / 3) in
    if flats_level m h g || p = zero || q = zero then begin
      let h1 = next_h h and g1 = next_h g in
      let h2 = next_h h1 and g2 = next_h g1 in
      let a = flats_at m h and b = flats_at m g in
      let c = flats_at m h2 and d = flats_at m g2 in
      let mm = if p = zero then q else p in
      let ((s, x), (t, y)) = (angle_at c a b, angle_at d a b) in
      let s = s *. y and t = t *. x in
      let e = 1e-6 *. (abs_float s +. abs_float t +. x *. y) in
      if s +. t <= e then begin
        let k = len (sub d c) in
        if (s +. t < -.e || k < len (sub b a) *. (1. -. 1e-6))
           && min (dot (flats_wide m h d) mm)
                (dot (flats_wide m g c) mm) > 1e-9 *. k *. k
        then begin
          m.fup.(h / 3) <- mm;
          m.fup.(g / 3) <- mm;
          let x = m.ftwin.(g1) and y = m.ftwin.(h1) in
          m.fof.(h1) <- m.fof.(g2);
          m.fof.(g1) <- m.fof.(h2);
          flats_join m h x;
          flats_join m g y;
          flats_join m h1 g1;
          List.iter (fun h -> todo := h :: !todo) [h; h2; g; g2]
        end
      end
    end
  end

let flats_settle m todo =
  let left = ref (16 * Array.length m.fof) in
  let rec go = function
    | [] -> ()
    | h :: rest ->
        if !left > 0 then begin
          decr left;
          let todo = ref rest in
          flats_turn m h todo;
          go !todo
        end in
  go todo

let even_tris vs ts near =
  let out = ref [] in
  let of_list = ref [] in
  let up_list = ref [] in
  let todo = ref [] in
  let of_len = ref 0 in
  List.iter (fun (a, b, c) ->
    if near.(a) || near.(b) || near.(c) then begin
      let (x, y) = angle_at vs.(a) vs.(b) vs.(c) in
      let flat = y <= 1e-6 *. (abs_float x +. y) in
      up_list := (if flat then zero
                  else norm (tri_normal vs.(a) vs.(b) vs.(c)))
                 :: !up_list;
      List.iter (fun v ->
        if flat then
          todo := !of_len :: !todo;
        incr of_len;
        of_list := v :: !of_list) [a; b; c]
    end else out := (a, b, c) :: !out) ts;
  let of_arr = Array.of_list (List.rev !of_list) in
  let m = { fvs = vs; fof = of_arr;
            ftwin = Array.make (Array.length of_arr) (-1);
            fup = Array.of_list (List.rev !up_list) } in
  flats_link m;
  (* todo half-edges were recorded against the growing list in
     reverse; upstream pushes them in order, settle pops *)
  flats_settle m !todo;
  for h = 0 to Array.length of_arr - 1 do
    let v = of_arr.(h) in
    if v >= 0 && near.(v) then begin
      near.(v) <- false;
      match flats_fan m h with
      | Some fan -> flats_drop m fan
      | None -> ()
    end
  done;
  let todo = ref [] in
  for h = 0 to Array.length of_arr - 1 do
    if h < m.ftwin.(h) then todo := h :: !todo
  done;
  flats_settle m !todo;
  let rest = ref [] in
  for i = 0 to Array.length of_arr / 3 - 1 do
    if of_arr.(3 * i) >= 0 then
      rest := (of_arr.(3 * i), of_arr.(3 * i + 1),
               of_arr.(3 * i + 2)) :: !rest
  done;
  List.rev !out @ List.rev !rest

let lean_triangulate (m : Mesh.mesh) =
  let ws = Mesh.splits m in
  let out = ref [] in
  List.iteri (fun fi f ->
    let w = ws.(fi) in
    let k = List.length f in
    if k < 3 then ()
    else if k = 3 then
      (match f with [a; b; c] -> out := (a, b, c) :: !out | _ -> ())
    else if w = 1 || w = 2 || w = Mesh.flat_split then begin
      let (t1, t2) = Mesh.quad_halves f
          (if w = Mesh.flat_split then 1 else w) in
      out := t1 :: !out;
      out := t2 :: !out
    end else begin
      let n = Mesh.face_normal m f in
      let (convex, _) = Mesh.convexity_in m f n in
      if convex then begin
        (* halved again and again: as even as can be *)
        let a = Array.of_list f in
        let todo = ref [(0, k - 1)] in
        while !todo <> [] do
          let (i, j) = List.hd !todo in
          todo := List.tl !todo;
          let mid = (i + j) / 2 in
          if mid > i then begin
            out := (a.(i), a.(mid), a.(j)) :: !out;
            todo := (i, mid) :: !todo;
            todo := (mid, j) :: !todo
          end
        done
      end else Mesh.ear_clip m f out
    end) m.Mesh.faces;
  (m.Mesh.verts, List.rev !out)

let even_mesh (m : Mesh.mesh) =
  let (vs, ts) = lean_triangulate m in
  let near = Array.make (Array.length vs) false in
  let i = ref 0 in
  let any = ref false in
  let before = ref None in
  let fan = ref 0 in
  let ts_arr = Array.of_list ts in
  List.iter (fun f ->
    let good = ref true in
    for _ = 2 to List.length f - 1 do
      (match (if !i < Array.length ts_arr
              then Some ts_arr.(!i) else None), !good with
       | Some (ta, tb, tc), true ->
           let a = vs.(ta) and b = vs.(tb) and c = vs.(tc) in
           let (_, y) = angle_at a b c in
           let far = max (len2 (sub b a)) (len2 (sub c a)) in
           let limit = ref
               (if List.length f > 4 then 0.015
                else if List.length f = 4 then 1e-6 else 0.) in
           if List.length f = 3 then begin
             match !before with
             | Some (pa, pb, pc)
               when pa = ta && pc = tb && y < far *. 0.02 ->
                 let u = tri_normal a b c in
                 let v = tri_normal a vs.(pb) vs.(pc) in
                 if dot u v
                    > (1. -. 1e-11) *. len u *. len v then begin
                   incr fan;
                   limit := (if !fan > 1 then 1. else 0.)
                 end
             | _ -> fan := 0
           end;
           if y < far *. !limit then begin
             good := false;
             any := true;
             List.iter (fun v -> near.(v) <- true) f
           end
       | _ -> ());
      before := (if !i < Array.length ts_arr
                 then Some ts_arr.(!i) else None);
      incr i
    done) m.Mesh.faces;
  if !any then (vs, even_tris vs ts near) else (vs, ts)

(* ---- geometry, materials, scene (fbx.rt) ---- *)

let layer_node f kind name mapping reference =
  let a = begin_node f kind in
  prop_int f 0l;
  props f a 1;
  integer f "Version" 101;
  text f "Name" name;
  text f "MappingInformationType" mapping;
  text f "ReferenceInformationType" reference;
  a

(* Explicit OBJ UVs survive; unwrapped corners take the dominant
   plane of their triangle, one box side for all three. *)
let coordinates f sh scale aspect =
  let a = layer_node f "LayerElementUV" "UVMap" "ByPolygonVertex"
      "IndexToDirect" in
  let n = Array.length sh.Export.idx in
  let uv = array_node f "UV" 'd' (2 * n) in
  let scale = if scale > 0. then scale else 1. in
  let plane = ref 0 in
  for i = 0 to n - 1 do
    let p = sh.Export.pos.(i) in
    if i mod 3 = 0 then begin
      let nrm = cross (sub sh.Export.pos.(i + 1) p)
          (sub sh.Export.pos.(i + 2) p) in
      let (x, y, z) = (abs_float nrm.x, abs_float nrm.y,
                        abs_float nrm.z) in
      plane := (if x >= y && x >= z then 0
                else if y >= z then 1 else 2)
    end;
    let t = if i < Array.length sh.Export.uv
            then sh.Export.uv.(i) else zero in
    if t.z <> 0. then begin real f t.x; real f t.y end
    else begin
      real f ((if !plane = 0 then p.y else p.x) /. scale);
      real f ((if !plane = 2 then p.y else p.z) *. aspect /. scale)
    end
  done;
  leaf f uv 1;
  let idx = array_node f "UVIndex" 'i' n in
  for i = 0 to n - 1 do raw32 f (Int32.of_int i) done;
  leaf f idx 1;
  end_node f a

let next_corner i = if i mod 3 = 2 then i - 2 else i + 1

(* One corner index per undirected edge; preserve shade() creases. *)
let smoothing f sh =
  let n = Array.length sh.Export.idx in
  let keys = Array.init n (fun i ->
    let a = sh.Export.idx.(i) in
    let b = sh.Export.idx.(next_corner i) in
    (min a b, max a b)) in
  let order = Array.init n (fun i -> i) in
  Array.sort (fun a b -> compare keys.(a) keys.(b)) order;
  let edges = ref [] in
  let i = ref 0 in
  while !i < n do
    let a = order.(!i) in
    let e = ref (!i + 1) in
    while !e < n && keys.(order.(!e)) = keys.(a) do incr e done;
    let smooth =
      if !e = !i + 2 then begin
        let b = order.(!i + 1) in
        let (c, d) =
          if sh.Export.idx.(a) = sh.Export.idx.(b)
          then (b, next_corner b) else (next_corner b, b) in
        len2 (sub sh.Export.nrm.(a) sh.Export.nrm.(c)) < 1e-12
        && len2 (sub sh.Export.nrm.(next_corner a)
                   sh.Export.nrm.(d)) < 1e-12
      end else false in
    edges := (a, smooth) :: !edges;
    i := !e
  done;
  let edges = List.rev !edges in
  let idx = array_node f "Edges" 'i' (List.length edges) in
  List.iter (fun (corner, _) -> raw32 f (Int32.of_int corner)) edges;
  leaf f idx 1;
  let a = layer_node f "LayerElementSmoothing" "" "ByEdge" "Direct" in
  let values = array_node f "Smoothing" 'i' (List.length edges) in
  List.iter (fun (_, s) -> raw32 f (if s then 1l else 0l)) edges;
  leaf f values 1;
  end_node f a

let geometry f id part pivot cm aspect =
  let mesh = part.mesh in
  let (vs, ts) =
    if part.uv = [] && not part.bound then even_mesh mesh
    else Mesh.tri_mesh mesh in
  let tmp = { Mesh.verts = vs;
              faces = List.map (fun (a, b, c) -> [a; b; c]) ts } in
  let sh = Export.shade
      ~crease:(if part.smooth = 0. then 35.
               else max part.smooth 0.)
      ~smooth:part.smooth ~uv:part.uv tmp in
  let a = object_ f "Geometry" id part.pname "Mesh" in
  integer f "GeometryVersion" 124;
  let nv = Array.length mesh.Mesh.verts in
  let fans = ref [] in
  let extra = ref [] in
  Array.iteri (fun i idx ->
    if idx >= nv then begin
      if idx = nv + List.length !fans then begin
        fans := !fans @ [(idx, ref [])];
        extra := sh.Export.pos.(i) :: !extra
      end;
      let (_, ring) = List.nth !fans (idx - nv) in
      if i + 1 < Array.length sh.Export.idx then
        ring := sh.Export.idx.(i + 1) :: !ring
    end) sh.Export.idx;
  let fans = List.map (fun (idx, ring) -> (idx, List.rev !ring))
      !fans in
  let extra = List.rev !extra in
  let coords = array_node f "Vertices" 'd'
      (3 * (nv + List.length extra)) in
  Array.iter (fun p -> point f (mul (sub p pivot) cm))
    mesh.Mesh.verts;
  List.iter (fun p -> point f (mul (sub p pivot) cm)) extra;
  leaf f coords 1;
  let index = array_node f "PolygonVertexIndex" 'i'
      (Array.length sh.Export.idx) in
  Array.iteri (fun i v ->
    raw32 f (Int32.of_int (if i mod 3 = 2 then -v - 1 else v)))
    sh.Export.idx;
  leaf f index 1;
  let normals = layer_node f "LayerElementNormal" ""
      "ByPolygonVertex" "Direct" in
  let ns = array_node f "Normals" 'd'
      (3 * Array.length sh.Export.nrm) in
  Array.iter (fun n -> point f n) sh.Export.nrm;
  leaf f ns 1;
  end_node f normals;
  smoothing f sh;
  coordinates f sh part.tscale aspect;
  let mat = layer_node f "LayerElementMaterial" "" "AllSame"
      "IndexToDirect" in
  let values = array_node f "Materials" 'i' 1 in
  raw32 f 0l;
  leaf f values 1;
  end_node f mat;
  let l = begin_node f "Layer" in
  prop_int f 0l;
  props f l 1;
  integer f "Version" 100;
  List.iter (fun kind ->
    let e = begin_node f "LayerElement" in
    text f "Type" kind;
    integer f "TypedIndex" 0;
    end_node f e)
    ["LayerElementNormal"; "LayerElementMaterial";
     "LayerElementUV"; "LayerElementSmoothing"];
  end_node f l;
  end_node f a;
  fans

let level_byte x color =
  let v = (if color then Export.srgb x else x) *. 255. +. 0.5 in
  max 0 (min 255 (int_of_float v))

let texture f im color =
  let pixels = Bytes.create (im.iw * im.ih * 3) in
  Array.iteri (fun i p ->
    Bytes.set_uint8 pixels (3 * i) (level_byte p.x color);
    Bytes.set_uint8 pixels (3 * i + 1) (level_byte p.y color);
    Bytes.set_uint8 pixels (3 * i + 2) (level_byte p.z color))
    im.ipx;
  let png = Export.png im.iw im.ih 3 (Bytes.to_string pixels) in
  let hash = ref 0L in
  String.iter (fun b ->
    hash := Int64.mul
        (Int64.logxor !hash (Int64.of_int (Char.code b)))
        1099511628211L) png;
  let name =
    let h = !hash in
    let dec =
      if h >= 0L then Int64.to_string h
      else begin
        (* unsigned decimal of a negative int64 *)
        let q = Int64.unsigned_div h 10L in
        let r = Int64.unsigned_rem h 10L in
        Int64.to_string q ^ Int64.to_string r
      end in
    "bob_" ^ dec ^ ".png" in
  let video = reserve f in
  let a = object_ f "Video" video name "Clip" in
  text f "Type" "Clip";
  let p = begin_node f "Properties70" in
  p_text f "Path" name;
  end_node f p;
  integer f "UseMipMap" 0;
  text f "Filename" name;
  text f "RelativeFilename" name;
  blob f "Content" png;
  end_node f a;
  let id = reserve f in
  let a = object_ f "Texture" id name "TextureVideoClip" in
  text f "Type" "TextureVideoClip";
  integer f "Version" 202;
  text f "TextureName" (name ^ "\000\001Texture");
  let p = begin_node f "Properties70" in
  p_text f "UVSet" "UVMap";
  end_node f p;
  text f "Media" (name ^ "\000\001Video");
  text f "FileName" name;
  text f "RelativeFilename" name;
  end_node f a;
  link f video id "";
  id

let material_node f node name m images textures =
  let id = reserve f in
  let a = object_ f "Material" id
      (if m.mname = "" then name else m.mname) "" in
  integer f "Version" 102;
  text f "ShadingModel" "phong";
  integer f "MultiLayer" 0;
  let p = begin_node f "Properties70" in
  let gloss = 1. -. m.roughness in
  p_vec f "DiffuseColor" "Color"
    (if m.shader = "" then m.color
     else mul (add m.color m.color2) 0.5);
  p_real f "DiffuseFactor" 1.;
  p_vec f "EmissiveColor" "Color" m.emissive;
  p_real f "EmissiveFactor" m.emission_strength;
  p_real f "SpecularFactor" 0.25;
  p_real f "Shininess" (gloss *. gloss *. 100.);
  p_real f "ShininessExponent" (gloss *. gloss *. 100.);
  p_real f "ReflectionFactor" m.metallic;
  p_real f "Metalness" m.metallic;
  p_real f "Roughness" m.roughness;
  p_real f "Opacity" m.alpha;
  p_real f "TransparencyFactor" (1. -. m.alpha);
  p_vec f "TransparentColor" "Color" (splat (1. -. m.alpha));
  p_real f "BumpFactor" (if m.bump > 0. then m.bump else 1.);
  p_real f "ClearCoat" m.clearcoat;
  p_real f "Transmission" m.transmission;
  p_real f "IndexOfRefraction" m.ior;
  if m.shader <> "" then p_text f "BobShader" m.shader;
  end_node f p;
  end_node f a;
  link f id node "";
  List.iteri (fun i prop ->
    let ti = if i < Array.length m.ti then m.ti.(i) else 0 in
    if ti <> 0 then begin
      let color = i = 0 in
      let tex =
        match List.find_opt
                (fun (t, c, _) -> t = ti && c = color) !textures with
        | Some (_, _, key) -> key
        | None ->
            let im = match List.find_opt
                (fun im -> im.iid = ti && im.icolor = color) images with
              | Some im -> im
              | None -> failwith "FBX: the selected map is loaded" in
            let key = texture f im color in
            textures := (ti, color, key) :: !textures;
            key in
      link f tex id prop;
      if color
         && max m.emissive.x (max m.emissive.y m.emissive.z) > 0.
      then link f tex id "EmissiveColor"
    end)
    ["DiffuseColor"; "ShininessExponent"; "Bump"; "ClearCoat";
     "NormalMap"];
  id

let parent_path g =
  match String.rindex_opt g '/' with
  | Some i -> String.sub g 0 i
  | None -> ""

(* Where group [g] has its origin: the last pivot= given to it or
   to the nearest group above it. A stored zero pivot reads as
   none given (the caller cannot tell the two apart). *)
let group_origin groups g =
  let best = ref (0, zero) in
  List.iter (fun (path, _, pv) ->
    let n = String.length path in
    if pv <> zero && n >= fst !best
       && (g = path
           || (String.length g > n
               && String.sub g 0 n = path && g.[n] = '/'))
    then best := (n, pv)) groups;
  snd !best

let group_node f sc groups g cm =
  let names = ref [] in
  let path = ref g in
  let parent = ref 0L in
  while !path <> "" && !parent = 0L do
    match List.assoc_opt !path !groups with
    | Some id -> parent := id
    | None ->
        names := !path :: !names;
        path := parent_path !path
  done;
  List.iter (fun path ->
    let above = parent_path path in
    let by = sub (group_origin sc.groups path)
        (group_origin sc.groups above) in
    let id = reserve f in
    let short =
      if above = "" then path
      else String.sub path (String.length above + 1)
          (String.length path - String.length above - 1) in
    model f id short "Null" !parent (position by) cm;
    groups := (path, id) :: !groups;
    parent := id) !names;
  !parent

let seen c =
  let d = norm (sub c.ctarget c.cpos) in
  let q = Export.quat_look (Export.yup d) in
  { Anim.mq = { Rig.w = q.(3); v = v3 q.(0) (-.q.(2)) q.(1) };
    s = splat 1.; by = c.cpos }

let camera_node f sc cm track rec_ spans layer_ids fps =
  match sc.cam with
  | None -> ()
  | Some c ->
      let id = reserve f in
      let home0 = seen c in
      (* FBX cameras look down +X with +Y up *)
      let turn = basis (v3 0. 1. 0.) (v3 0. 0. 1.) (v3 1. 0. 0.) in
      let home = { home0 with
                   Anim.mq = Rig.Quat.mul home0.Anim.mq turn } in
      model f id "Camera" "Camera" 0L home cm;
      let attr = reserve f in
      let a = object_ f "NodeAttribute" attr "Camera" "Camera" in
      text f "TypeFlags" "Camera";
      integer f "GeometryVersion" 124;
      let p = begin_node f "Properties70" in
      let aspect = aspect_of sc.rw sc.rh in
      let h = 36. /. aspect in
      let tan_ = tan (Rig.deg (c.cfov *. 0.5)) in
      p_real f "FilmWidth" (36. /. 25.4);
      p_real f "FilmHeight" (h /. 25.4);
      p_real f "FocalLength" (focal c aspect);
      p_int f "ApertureMode" "enum" 2l;
      p_real f "FieldOfView" c.cfov;
      p_real f "FieldOfViewX"
        (atan (tan_ *. aspect) *. 360. /. pi);
      p_real f "FieldOfViewY" c.cfov;
      p_real f "NearPlane" 0.1;
      p_real f "FarPlane" 1000000.;
      p_real f "AspectWidth" (float_of_int sc.rw);
      p_real f "AspectHeight" (float_of_int sc.rh);
      p_real f "FocusDistance" (focus_of c *. cm);
      p_int f "UseDepthOfField" "bool"
        (if c.caperture > 0. then 1l else 0l);
      p_int f "CameraProjectionType" "enum"
        (if c.cortho then 1l else 0l);
      p_real f "OrthoZoom"
        (len (sub c.ctarget c.cpos) *. tan_ *. 2. *. aspect
         *. cm /. 100.);
      end_node f p;
      end_node f a;
      link f attr id "";
      attribute f attr "FocalLength" "d|FocalLength" rec_.lens
        spans layer_ids fps;
      attribute f attr "FieldOfView" "d|FieldOfView" rec_.fov
        spans layer_ids fps;
      attribute f attr "FocusDistance" "d|FocusDistance" rec_.focus
        spans layer_ids fps;
      let path = List.map (fun m ->
        { m with Anim.mq = Rig.Quat.mul m.Anim.mq turn })
          track.path in
      animate f id home path cm spans layer_ids fps false

let light_node f l i cm lamp spans layer_ids fps =
  let name = l.lkind ^ "_" ^ string_of_int i in
  let home = lamp_pose l in
  let id = reserve f in
  model f id name "Light" 0L home cm;
  let attr = reserve f in
  let a = object_ f "NodeAttribute" attr name "Light" in
  text f "TypeFlags" "Light";
  let p = begin_node f "Properties70" in
  p_int f "LightType" "enum"
    (Int32.of_int (match l.lty with
       | 3 -> 1 | 2 -> 2 | 1 -> 3 | _ -> 0));
  p_vec f "Color" "Color" l.lcolor;
  p_real f "Intensity" (l.lpower *. 100.);
  p_real f "OuterAngle" l.langle;
  p_real f "InnerAngle" (l.langle *. (1. -. l.lblend));
  p_real f "Width" (l.lsize *. cm);
  p_real f "Height"
    ((if l.lsize2 > 0. then l.lsize2 else l.lsize) *. cm);
  end_node f p;
  end_node f a;
  link f attr id "";
  animate f id home lamp.lpath cm spans layer_ids fps false;
  attribute f attr "Intensity" "d|Intensity" lamp.lintensity
    spans layer_ids fps;
  attribute f attr "Color" "" lamp.lcolor spans layer_ids fps

let write parts sc takes spans rec_ fps images ngroups =
  let cm = Export.unit_mm sc.unit /. 10. in
  let last = List.fold_left (fun acc s -> max acc s.cn) 1 spans - 1 in
  let f = file_new fps last in
  let layer_ids = layers f spans fps in
  let shared = Array.make ngroups None in
  let groups = ref [] in
  let textures = ref [] in
  let rigs = ref [] in (* (names, joint ids) alike skeletons *)
  List.iteri (fun i part ->
    let take = List.nth takes i in
    let bound = take.poses <> [] in
    (* same safe-to-share placements as GLB; world-space geometry
       for animated parts, shape targets, box-projected maps *)
    let copy =
      if bound || take.path <> []
         || track_has_shapes rec_.shapes.(i)
         || (Array.exists (fun t -> t <> 0) part.mat.ti
             && part.uv = [])
      then None else part.copy in
    let mesh_part =
      if bound then
        { part with mesh = (match take.rest with
                            | Some m -> m | None -> part.mesh) }
      else match copy with
        | Some (_, source, _) -> source
        | None -> part in
    let g = if bound then "" else part.group in
    let parent = group_node f sc groups g cm in
    let above = group_origin sc.groups g in
    let pivot =
      if bound then zero
      else if copy <> None || g = "" || mesh_part.has_pivot
      then mesh_part.pivot
      else above in
    let id = reserve f in
    let home = ref (position (sub pivot above)) in
    (match copy with
     | Some (_, _, mat) ->
         let col j = v3 mat.(j) mat.(4 + j) mat.(8 + j) in
         let (x, y, z) = (col 0, col 1, col 2) in
         let by = sub
             (v3 (mat.(0) *. pivot.x +. mat.(1) *. pivot.y
                  +. mat.(2) *. pivot.z +. mat.(3))
                (mat.(4) *. pivot.x +. mat.(5) *. pivot.y
                 +. mat.(6) *. pivot.z +. mat.(7))
                (mat.(8) *. pivot.x +. mat.(9) *. pivot.y
                 +. mat.(10) *. pivot.z +. mat.(11))) above in
         home := { Anim.mq = basis (norm x) (norm y) (norm z);
                   s = v3 (len x) (len y) (len z); by }
     | None -> ());
    if mesh_part.mesh.Mesh.faces = [] then
      model f id part.pname "Null" parent !home cm
    else begin
      model f id part.pname "Mesh" parent !home cm;
      match copy with
      | Some (grp, _, _) when shared.(grp) <> None ->
          let (geo, mat) = match shared.(grp) with
            | Some x -> x | None -> assert false in
          link f geo id "";
          link f mat id ""
      | _ ->
          let geo = reserve f in
          let ti = ref 0 in
          Array.iter (fun t -> if !ti = 0 && t <> 0 then ti := t)
            mesh_part.mat.ti;
          let ti = !ti in
          let aspect =
            match List.find_opt (fun im -> im.iid = ti) images with
            | Some im ->
                float_of_int im.iw /. float_of_int (max 1 im.ih)
            | None -> 1. in
          let fans = geometry f geo
              { mesh_part with pname = part.pname } pivot cm aspect in
          link f geo id "";
          let mat = material_node f id part.pname mesh_part.mat
              images textures in
          (match copy with
           | Some (grp, _, _) -> shared.(grp) <- Some (geo, mat)
           | None -> ());
          if bound then begin
            let poses = Array.of_list (List.rev take.poses) in
            let names = poses.(0).Rig.names in
            let ids =
              match List.assoc_opt names !rigs with
              | Some ids -> ids
              | None ->
                  let ids = skeleton f take cm spans layer_ids fps in
                  rigs := (names, ids) :: !rigs;
                  ids in
            skin f id geo take ids cm fans
          end else if take.path <> [] then begin
            let path = List.map (fun m ->
              { m with Anim.by =
                  sub (Anim.moved_of m pivot) above }) take.path in
            animate f id !home path cm spans layer_ids fps false
          end;
          track_write rec_.shapes.(i) f geo cm spans layer_ids fps
            fans
    end) parts;
  camera_node f sc cm (List.nth takes (List.length parts)) rec_
    spans layer_ids fps;
  List.iteri (fun i l ->
    light_node f l i cm (List.nth rec_.lamps i) spans layer_ids fps)
    sc.lights;
  (match sc.sun with
   | Some sun ->
       light_node f sun (List.length sc.lights) cm
         (List.nth rec_.lamps (List.length sc.lights))
         spans layer_ids fps
   | None -> ());
  file_finish f
