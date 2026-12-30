(* bob-ocaml: a Bob-style 3D engine sketch in OCaml.
   Script (.pipe) -> SDF scene -> raymarched PNG + checks.
   Supports: box/cyl/sphere, | cut/add/bevel/mat/move/rot, light/camera/render. *)

type vec = float * float * float
let vadd (a,b,c) (d,e,f) = (a+.d, b+.e, c+.f)
let vsub (a,b,c) (d,e,f) = (a-.d, b-.e, c-.f)
let vscale s (a,b,c) = (s*.a, s*.b, s*.c)
let vdot (a,b,c) (d,e,f) = a*.d +. b*.e +. c*.f
let vcross (a,b,c) (d,e,f) = (b*.f-.c*.e, c*.d-.a*.f, a*.e-.b*.d)
let vlen v = sqrt (vdot v v)
let vnorm v = let l = vlen v in if l = 0. then v else vscale (1./.l) v
let clamp x lo hi = max lo (min hi x)
(* upstream lang.rt count_of: whole-number counts (segs/rings)
   outside lo..hi are clamped, not rejected, so segs=2 or
   segs=1e9 still build; non-finite is an error there, here it
   clamps to lo rather than allocating without bound *)
let count_clamp x lo hi =
  if Float.is_finite x then int_of_float (clamp x lo hi)
  else int_of_float lo
(* upstream lang.rt named(): part [name] is [w] or one of the
   inst() copies w_0, w_1, ... (group() takes those too) *)
let group_named w name =
  let n = String.length w and m = String.length name in
  m >= n && String.sub name 0 n = w
  && (m = n
      || (m > n + 1 && name.[n] = '_'
          && (let rec digits i =
                i = m || (name.[i] >= '0' && name.[i] <= '9'
                          && digits (i + 1)) in
              digits (n + 1))))

(* ---------- SDF scene ---------- *)
type sdf = vec -> float
type fur_params = { fur_num : float array; (* length density thick lift clump curl jitter export, upstream Fur.num *)
                    fur_lie : vec; fur_color : vec option; fur_tip : vec option }
type part = { sdf : sdf; color : vec (* linear, as upstream Material.color *);
              mat_name : string; metal : float; rough : float;
              emissive : vec; emit_str : float; transmission : float;
              alpha : float; color2 : vec; shader : string;
              shader_scale : float; bump : float; ior : float;
              depth : float; clearcoat : float; sheen : float;
              sss : float; sss_radius : vec; sss_color : vec;
              fur : fur_params option;
              (* upstream Material.rest > 0 in a file: strands
                 of the part before it (coat.rt tubes), written
                 as more primitives of that part's GLB mesh *)
              (* upstream Material render extras (lang.rt apply_material):
                 snow/lit, fx=(round_fx,wear,dirt), fin 0 unsaid
                 1 none 2 solid 3 cloth, rough_var/aniso/brush/vary/edge *)
              coat : bool;
              (* strand roots of a coat part, for FBX shape
                 following (upstream fbx_shape Root): each run
                 of tube vertices from [first] on grows on
                 shaded triangle [triangle] at barycentric
                 (u, v); empty on ordinary parts *)
              coat_roots : (int * int * float * float) list;
              snow : float; lit : float; fin : int; fin_k : float;
              wear : float; dirt : float; round_fx : float;
              rough_var : float; aniso : float; brush : int;
              vary : float; edge : vec;
              tpos : vec; trot : vec; tscale : vec;
              (* upstream Material.axes: where rot() turned the
                 pattern axes; move/scale/mirror/axis= do not
                 update it, only rot (pipe, rot=, inst) *)
              axes : vec * vec * vec;
              skin : (string * vec * vec) list;
              skin_bind : Rig.bind option;
              (* texture picture paths, upstream ti[0..4] slots:
                 colour, rough, bump, clearcoat, normal. Paths only;
                 pictures load at render time (cli.rt load_images),
                 so a bad .ppm errors on render, not on eval. *)
              tex : string option; tex_paths : string option list;
              tex_scale : float; use_uv : bool; pivot : vec;
              pivot_mode : string;
              uv : (float * float) list option;
              (* upstream More::uv soup (Mesh.uv_soup) with the
                 mesh it was taken on; uv list is its per-corner
                 projection for the current mesh. Booleans carry
                 the soup so the picture survives cuts/joins. *)
              uv_soup : (Mesh.mesh * Mesh.uv_soup) option;
              lod : float; smooth_angle : float;
              (* animation bake: an inst() copy shares the
                 source part's baked frame (posed mesh +
                 shading) under this 3x4 transform; eval/bind/
                 remesh run once for the source, copies only
                 transform tris in the fast renderer *)
              inst_src : (part * float array) option;
              mesh : Mesh.mesh option;
              (* OCBl gaussian appearance layer bound to this
                 part's mesh (src/gaussian.ml); None = plain part *)
              gauss : Gaussian.t option;
              (* upstream 1.4 Material.thin: one-layer part
                 (plane/sheet t=0, mesh()), doubleSided in GLB
                 while open *)
              thin : bool }

(* upstream lang.rt GlbPlacement: one inst() copy kept for a
   scene GLB -- the shared source part, its inst-call group and
   the copy transform (12 floats, row-major 3x4:
   translate(at) * euler_deg(rot) * scale(s)).  Collected only
   under --scene (cli.rt eval_at), parallel to scene.parts,
   following replacement and deletion. *)
type glb_placement = { g_group : int; g_source : part;
                       g_mat : float array }

(* upstream Scene::new ground_mat: default_mat named "ground",
   colour (0.6, 0.6, 0.62), roughness 0.6; ground() is
   apply_material on it, so it is kept as a full part *)
let default_ground_part : part =
  { sdf = (fun _ -> 1e9); color = (0.6, 0.6, 0.62);
    mat_name = "ground"; metal = 0.; rough = 0.6;
    emissive = (0.,0.,0.); emit_str = 1.; transmission = 0.;
    alpha = 1.; color2 = (0.1,0.1,0.1); shader = "";
    shader_scale = (-4.); bump = 0.; ior = 1.45; depth = 0.;
    clearcoat = 0.; sheen = 0.; sss = 0.;
    sss_radius = (0.003,0.0015,0.001); sss_color = (0.,0.,0.);
    fur = None; coat = false; coat_roots = [];
    snow = 0.; lit = 0.; fin = 0; fin_k = 0.;
    wear = 0.; dirt = 0.; round_fx = 0.; rough_var = 0.;
    aniso = 0.; brush = 0; vary = (-1.); edge = (0.,0.,0.);
    tpos = (0.,0.,0.); trot = (0.,0.,0.); tscale = (1.,1.,1.);
    axes = ((1.,0.,0.),(0.,1.,0.),(0.,0.,1.)); skin = [];
    skin_bind = None; tex = None;
    tex_paths = [None;None;None;None;None]; tex_scale = 1.;
    use_uv = true; pivot = (0.,0.,0.); pivot_mode = ""; uv = None; uv_soup = None;
    lod = 1.; smooth_angle = 0.; inst_src = None; mesh = Some Mesh.empty;
    gauss = None; thin = false }

let sd_box (hx,hy,hz) (x,y,z) =
  let dx = abs_float x -. hx and dy = abs_float y -. hy and dz = abs_float z -. hz in
  let ox = max dx 0. and oy = max dy 0. and oz = max dz 0. in
  sqrt (ox*.ox+.oy*.oy+.oz*.oz) +. min (max dx (max dy dz)) 0.
let sd_cyl r h (x,y,z) =
  let dx = sqrt (x*.x+.y*.y) -. r and dz = abs_float z -. h/.2. in
  let ox = max dx 0. and oz = max dz 0. in
  sqrt (ox*.ox+.oz*.oz) +. min (max dx dz) 0.
let sd_sphere r p = vlen p -. r
let sd_torus_xz big small (x,y,z) =
  let q = sqrt (x*.x+.z*.z) -. big in sqrt (q*.q+.y*.y) -. small
let sd_cone r0 r1 h (x,y,z) =
  (* capped cone along z, radii r0 at -h/2, r1 at +h/2 (iq) *)
  let qx = sqrt (x*.x+.y*.y) and qy = z in
  let k1x = r1 and k1y = h/.2. in
  let k2x = r1-.r0 and k2y = h in
  let cax = qx -. min qx (if qy < 0. then r0 else r1) in
  let cay = abs_float qy -. h/.2. in
  let t = clamp (((k1x-.qx)*.k2x +. (k1y-.qy)*.k2y) /. (k2x*.k2x+.k2y*.k2y)) 0. 1. in
  let cbx = qx -. k1x +. k2x*.t and cby = qy -. k1y +. k2y*.t in
  let sgn = if cbx < 0. && cay < 0. then -1. else 1. in
  sgn *. sqrt (min (cax*.cax+.cay*.cay) (cbx*.cbx+.cby*.cby))
let sd_pipe ro ri h p = max (sd_cyl ro h p) (-. sd_cyl ri (h+.2.) p)
let sd_polygon_prism n r h (x,y,z) =
  let pts = List.init n (fun i ->
    let a = 2.*.Float.pi*.float_of_int i/.float_of_int n in
    (r*.cos a, r*.sin a)) in
  let d = ref 1e9 and sign = ref 1. in
  for i = 0 to n-1 do
    let (ax,ay) = List.nth pts i in
    let (bx,by) = List.nth pts ((i+1) mod n) in
    let ex = bx-.ax and ey = by-.ay in
    let wx = x-.ax and wy = y-.ay in
    let t = clamp ((wx*.ex+.wy*.ey) /. (ex*.ex+.ey*.ey)) 0. 1. in
    let dx = wx-.ex*.t and dy = wy-.ey*.t in
    d := min !d (dx*.dx+.dy*.dy);
    let c1 = y >= ay and c2 = y < by and c3 = ex*.wy > ey*.wx in
    if (c1 && c2 && c3) || ((not c1) && (not c2) && (not c3))
    then sign := -. !sign
  done;
  let d2 = !sign *. sqrt !d in
  let dz = abs_float z -. h/.2. in
  let ox = max d2 0. and oz = max dz 0. in
  min (max d2 dz) 0. +. sqrt (ox*.ox+.oz*.oz)
let sd_segment a b r p =
  let pa = vsub p a and ba = vsub b a in
  let h = clamp (vdot pa ba /. vdot ba ba) 0. 1. in
  vlen (vsub pa (vscale h ba)) -. r
let sd_segments_indexed segs =
  (* segs: (a,b,r) list; spatial hash so SDF queries stay fast.
     The cell grows with the fattest segment: a fixed cell
     makes a fat tube fill (2r/cell)^3 buckets. *)
  let span = List.fold_left (fun acc ((ax,ay,az),(bx,by,bz),r) ->
    max acc (max (abs_float (bx-.ax) +. 2.*.r)
              (max (abs_float (by-.ay) +. 2.*.r)
                   (abs_float (bz-.az) +. 2.*.r)))) 0. segs in
  let cell = max 0.25 (span /. 64.) in
  let table : (int*int*int, (vec*vec*float) list) Hashtbl.t =
    Hashtbl.create 1024 in
  List.iter (fun ((ax,ay,az),(bx,by,bz),r) ->
    let lo_x = int_of_float (floor ((min ax bx -. r) /. cell)) in
    let hi_x = int_of_float (floor ((max ax bx +. r) /. cell)) in
    let lo_y = int_of_float (floor ((min ay by -. r) /. cell)) in
    let hi_y = int_of_float (floor ((max ay by +. r) /. cell)) in
    let lo_z = int_of_float (floor ((min az bz -. r) /. cell)) in
    let hi_z = int_of_float (floor ((max az bz +. r) /. cell)) in
    for i = lo_x to hi_x do for j = lo_y to hi_y do for k = lo_z to hi_z do
      let key = (i,j,k) in
      Hashtbl.replace table key
        (((ax,ay,az),(bx,by,bz),r) ::
         (match Hashtbl.find_opt table key with Some l -> l | None -> []))
    done done done) segs;
  fun (x,y,z) ->
    let cx = int_of_float (floor (x/.cell)) in
    let cy = int_of_float (floor (y/.cell)) in
    let cz = int_of_float (floor (z/.cell)) in
    let best = ref 1e9 in
    for i = cx-1 to cx+1 do for j = cy-1 to cy+1 do for k = cz-1 to cz+1 do
      match Hashtbl.find_opt table (i,j,k) with
      | None -> ()
      | Some l ->
          List.iter (fun (a,b,r) ->
            best := min !best (sd_segment a b r (x,y,z))) l
    done done done;
    if !best >= 1e8 then 0.3 else !best
let sd_round r f p = f p -. r
let sd_move off f p = f (vsub p off)
(* upstream math.rt sin_cos: quarter-turn residue cleared *)
let snap_trig x = if abs_float x < 1e-15 then 0. else x
let scos a = snap_trig (cos a)
let ssin a = snap_trig (sin a)
let sd_rotz a f (x,y,z) =
  let c = scos a and s = ssin a in f (c*.x+.s*.y, -.s*.x+.c*.y, z)
(* upstream Material::turn with euler_deg = Rz*Ry*Rx (x first):
   new axes = R applied to old axes; exact return to world
   axes keeps the old axes (upstream quirk: keep only when
   axes != AXES) *)
let turn_axes (a0, a1, a2) (rx, ry, rz) =
  let ax = rx *. Float.pi /. 180. and ay = ry *. Float.pi /. 180.
  and az = rz *. Float.pi /. 180. in
  let cax = scos ax and sax = ssin ax
  and cay = scos ay and say = ssin ay
  and caz = scos az and saz = ssin az in
  (* scalarised rot: same float operations in the same
     order per component, no intermediate vec tuples or
     closure per call (per-instance rot in comprehensions) *)
  let rot (x, y, z) =
    let y1 = cax *. y -. sax *. z in
    let z1 = sax *. y +. cax *. z in
    let x2 = cay *. x +. say *. z1 in
    let z2 = -.say *. x +. cay *. z1 in
    (caz *. x2 -. saz *. y1, saz *. x2 +. caz *. y1, z2) in
  let na = (rot a0, rot a1, rot a2) in
  if na = ((1.,0.,0.),(0.,1.,0.),(0.,0.,1.)) then (a0, a1, a2)
  else na
(* upstream mesh.rt warped_quad/quad_split: 0 unless f is a
   convex quad that is not planar; then 1 or 2 for the split
   from corner 0 or 1, whichever diagonal is shorter *)
let warped_quad (m : Mesh.mesh) (f : int list) =
  match f with
  | [i0; i1; i2; i3] ->
      let p0 = m.Mesh.verts.(i0) and p1 = m.Mesh.verts.(i1)
      and p2 = m.Mesh.verts.(i2) and p3 = m.Mesh.verts.(i3) in
      let term (a : Math.v3) (b : Math.v3) =
        Math.v3 ((a.Math.y -. b.Math.y) *. (a.Math.z +. b.Math.z))
          ((a.Math.z -. b.Math.z) *. (a.Math.x +. b.Math.x))
          ((a.Math.x -. b.Math.x) *. (a.Math.y +. b.Math.y)) in
      let n = Math.norm
        (Math.add (Math.add (Math.add (term p0 p1) (term p1 p2))
                      (term p2 p3)) (term p3 p0)) in
      let e0 = Math.sub p1 p0 and e1 = Math.sub p2 p1
      and e2 = Math.sub p3 p2 and e3 = Math.sub p0 p3 in
      let bends a b l = Math.dot (Math.cross a b) n <= 1e-9 *. l in
      if bends e0 e1 (Math.len e0 *. Math.len e1)
         || bends e1 e2 (Math.len e1 *. Math.len e2)
         || bends e2 e3 (Math.len e2 *. Math.len e3)
         || bends e3 e0 (Math.len e3 *. Math.len e0)
      then 0
      else begin
        let d02 = Math.sub p2 p0 and d13 = Math.sub p3 p1 in
        let e = Math.len d02 +. Math.len d13 in
        if abs_float (Math.dot (Math.sub p1 p0)
                        (Math.cross d02 (Math.sub p3 p0)))
           <= 1e-6 *. e *. e *. e
        then 0 (* FLAT *)
        else if Math.dot d13 d13 < Math.dot d02 d02 then 2 else 1
      end
  | _ -> 0
let sd_union a b p = min (a p) (b p)
let sd_cut a b p = max (a p) (-. b p)
let sd_inter a b p = max (a p) (b p)

(* ---------- lexer ---------- *)
type tok = Num of float | Str of string | Id of string | Sym of char | Eof
(* Token positions for oracle-shaped script errors:
   "line L col C: missing ')' for the '(' at line L col C" etc.
   (upstream lang.rt lex/parse; src/lang.ml is the same copy). *)
let tok_pos : (int * int) array ref = ref [||]
(* peek() newline-continuation jump table, built by lex:
   peek_jump.(i) = effective token index peek() lands on from i *)
let peek_jump : int array ref = ref [||]
let toks_len = ref 0
(* Per-token-index scan memo tables, rebuilt by lex for a new
   token stream and kept with the cached stream (AST cache):
   if_scan.(i) = -2 unknown, -1 no top-level if, else its index;
   comp_scan.(i) = -2 unknown, -1 not a comprehension, else the
   index of its top-level for. *)
let if_scan : int array ref = ref [||]
let comp_scan : int array ref = ref [||]
let cur_line = ref 0
let call_at = ref (0, 0)
let pos_str (l, c) = Printf.sprintf "line %d col %d" l c
let tok_text = function
  | Num v -> if v = floor v && abs_float v < 1e15
             then string_of_int (int_of_float v)
             else Printf.sprintf "%g" v
  | Str x -> "\"" ^ x ^ "\""
  | Id x -> "'" ^ x ^ "'"
  | Sym '\n' -> "end of line"
  | Sym c -> "'" ^ String.make 1 c ^ "'"
  | Eof -> "end of script"
let lex s =
  let n = String.length s in
  (* upstream: a cut/invalid UTF-8 character is an error
     naming valid UTF-8, wherever it sits *)
  begin
    let i = ref 0 and line = ref 1 and ls = ref 0 in
    while !i < n do
      let c = Char.code s.[!i] in
      if c = 10 then begin incr line; incr i; ls := !i end
      else if c < 128 then incr i
      else begin
        let len = if c >= 0xf0 then 4 else if c >= 0xe0 then 3
                  else if c >= 0xc2 then 2 else 0 in
        let ok = len > 0 && !i + len <= n
          && (let rec cont k =
                k >= len
                || (Char.code s.[!i + k] land 0xc0 = 0x80
                    && cont (k + 1)) in
              cont 1)
          && (len <> 3 || not (c = 0xe0
                && Char.code s.[!i+1] < 0xa0))
          && (len <> 3 || not (c = 0xed
                && Char.code s.[!i+1] >= 0xa0))
          && (len <> 4 || not (c = 0xf0
                && Char.code s.[!i+1] < 0x90))
          && (len <> 4 || not (c = 0xf4
                && Char.code s.[!i+1] >= 0x90))
          && c <= 0xf4 in
        if not ok then
          failwith (Printf.sprintf
            "line %d col %d: the script is not valid UTF-8"
            !line (!i - !ls + 1));
        i := !i + len
      end
    done
  end;
  let i = ref (if n >= 3 && s.[0] = '\xef' && s.[1] = '\xbb'
                && s.[2] = '\xbf' then 3 else 0) in
  let line = ref 1 and ls = ref !i and depth = ref 0 in
  let acc = ref [] in
  let endp = ref (1, 1) and openp = ref ('(', (1, 1)) in
  let push t col = acc := (t, !line, col) :: !acc in
  let prev_is_value () = match !acc with
    | (Num _, _, _) :: _ | (Str _, _, _) :: _ | (Id _, _, _) :: _
    | (Sym (')' | ']'), _, _) :: _ -> true | _ -> false in
  let digit c = c >= '0' && c <= '9' in
  let rec loop () =
    let col = !i - !ls + 1 in
    if !i > 0 && !i <= n && s.[!i - 1] > ' ' then endp := (!line, col);
    if !i < n then begin
      let c = s.[!i] in
      if c = '#' then
        (while !i < n && s.[!i] <> '\n' do incr i done)
      else if c = '\n' then begin
        (* indented next line = continuation, no statement break *)
        let indented = !i + 1 < n
                       && (s.[!i + 1] = ' ' || s.[!i + 1] = '\t') in
        if !depth <= 0 && not indented then push (Sym '\n') col;
        incr line; incr i; ls := !i
      end
      else if c = ' ' || c = '\t' || c = '\r' || c = ';' then begin
        if c = ';' && !depth <= 0 then push (Sym '\n') col;
        incr i
      end
      else if digit c
              || (c = '.' && !i + 1 < n && digit s.[!i + 1])
              || (c = '-' && not (prev_is_value ()) && !i + 1 < n
                  && (digit s.[!i + 1] || s.[!i + 1] = '.')) then begin
        let start = !i in
        if s.[!i] = '-' then incr i;
        let nstart = !i in
        while !i < n && (digit s.[!i] || s.[!i] = '.') do incr i done;
        if !i < n && (s.[!i] = 'e' || s.[!i] = 'E') then begin
          let save = !i in incr i;
          if !i < n && (s.[!i] = '-' || s.[!i] = '+') then incr i;
          if !i < n && digit s.[!i] then
            while !i < n && digit s.[!i] do incr i done
          else i := save
        end;
        let text = String.sub s start (!i - start) in
        (match float_of_string_opt text with
         | Some v -> push (Num v) col
         | None ->
             failwith (Printf.sprintf "%s: bad number '%s'"
                         (pos_str (!line, col + (nstart - start)))
                         (String.sub s nstart (!i - nstart))))
      end
      else if c = '"' || c = '\'' then begin
        let q = c and sl = !line in
        incr i; let start = !i in
        while !i < n && s.[!i] <> q do
          if s.[!i] = '\n' then begin incr line; ls := !i + 1 end;
          incr i
        done;
        if !i >= n then
          failwith (pos_str (sl, col) ^ ": unterminated string");
        acc := (Str (String.sub s start (!i - start)), sl, col) :: !acc;
        incr i
      end
      else if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
              || c = '_' then begin
        let start = !i in
        while !i < n && ((s.[!i] >= 'a' && s.[!i] <= 'z')
                         || (s.[!i] >= 'A' && s.[!i] <= 'Z')
                         || digit s.[!i] || s.[!i] = '_') do incr i done;
        push (Id (String.sub s start (!i - start))) col
      end
      else begin
        if c = '(' || c = '[' || c = '{' then begin
          if !depth = 0 then openp := (c, (!line, col));
          incr depth
        end;
        if c = ')' || c = ']' || c = '}' then decr depth;
        if String.contains "+-*/%()[]{},=|:<>.!" c
           && (c <> '!' || (!i + 1 < n && s.[!i + 1] = '=')) then begin
          push (Sym c) col; incr i
        end else begin
          let e = ref (!i + 1) in
          while !e < n && Char.code s.[!e] land 0xc0 = 0x80 do incr e done;
          failwith (Printf.sprintf "%s: unexpected character '%s'"
                      (pos_str (!line, col))
                      (String.sub s !i (!e - !i)))
        end
      end;
      loop ()
    end
  in
  loop ();
  if !depth > 0 then begin
    let (c, at) = !openp in
    let close = if c = '(' then ')' else if c = '[' then ']' else '}' in
    failwith (Printf.sprintf "%s: missing '%c' for the '%c' at %s"
                (pos_str !endp) close c (pos_str at))
  end;
  let toks = List.rev !acc @ [(Eof, fst !endp, snd !endp)] in
  tok_pos := Array.of_list (List.map (fun (_, l, c) -> (l, c)) toks);
  let arr = Array.of_list (List.map (fun (t, _, _) -> t) toks) in
  let n = Array.length arr in
  let jump = Array.init n (fun i -> i) in
  for i = n - 1 downto 0 do
    if arr.(i) = Sym '\n' then begin
      let j = ref (i + 1) in
      while arr.(!j) = Sym '\n' do incr j done;
      let prev = if i > 0 then arr.(i - 1) else Eof in
      let cont =
        arr.(!j) = Sym '|'
        || (match prev with
            | Sym ('('|'['|','|'='|'+'|'-'|'*'|'/'|'|'|'<'|'>') -> true
            | Id ("for"|"in"|"if"|"else") -> true
            | _ -> false) in
      if cont then jump.(i) <- jump.(!j)
    end
  done;
  peek_jump := jump;
  toks_len := n;
  if_scan := Array.make n (-2);
  comp_scan := Array.make n (-2);
  arr

(* ---------- parser / evaluator ---------- *)
type value = VNum of float | VStr of string | VVec of vec | VList of vec list
           | VItems of value list | VPart of part | VRig of Rig.rig | VNone

(* 2D sketches are Flat.loops: one loop is a VList of (x,y,0) points,
   several loops a VItems of VLists (a loop inside another is a hole,
   as upstream; Flat keeps holes clockwise). *)
let rec loops_of_value = function
  | VList pts -> Some [List.map (fun (x,y,_) -> (x,y)) pts]
  | VItems items when items <> [] ->
      let rec go acc = function
        | [] -> Some (List.concat (List.rev acc))
        | v :: rest ->
            (match loops_of_value v with
             | Some ls -> go (ls :: acc) rest
             | None -> None) in
      go [] items
  | _ -> None
let value_of_loops (ls : Flat.loops) : value =
  match ls with
  | [l] -> VList (List.map (fun (x,y) -> (x,y,0.)) l)
  | _ -> VItems (List.map (fun l ->
      VList (List.map (fun (x,y) -> (x,y,0.)) l)) ls)
let loops_sdf (ls : Flat.loops) z0 z1 : sdf =
  let segs = List.concat_map (fun l ->
    let a = Array.of_list l and n = List.length l in
    List.init n (fun i -> (a.(i), a.((i+1) mod n)))) ls in
  fun (x,y,z) ->
    let d = ref 1e9 and inside = ref false in
    List.iter (fun ((ax,ay),(bx,by)) ->
      let ex = bx-.ax and ey = by-.ay in
      let wx = x-.ax and wy = y-.ay in
      let t = clamp ((wx*.ex+.wy*.ey) /. max 1e-30 (ex*.ex+.ey*.ey)) 0. 1. in
      let dx = wx-.ex*.t and dy = wy-.ey*.t in
      d := min !d (dx*.dx+.dy*.dy);
      if (ay > y) <> (by > y)
         && x < (bx-.ax) *. (y-.ay) /. (by-.ay) +. ax
      then inside := not !inside) segs;
    let d2 = (if !inside then -1. else 1.) *. sqrt !d in
    let dz = abs_float (z -. (z0+.z1)/.2.) -. abs_float (z1-.z0)/.2. in
    let ox = max d2 0. and oz = max dz 0. in
    min (max d2 dz) 0. +. sqrt (ox*.ox+.oz*.oz)

(* Merge coplanar faces sharing an edge (Flat.extrude emits a quad
   per outline segment and triangulated caps; upstream reports the
   merged polygon faces). *)
let merge_coplanar ?(caps = true) (m : Mesh.mesh) : Mesh.mesh =
  if List.length m.Mesh.faces > 4000 then m
  else begin
    let normal f =
      let a = Array.of_list f and n = List.length f in
      let acc = ref (0.,0.,0.) in
      for i = 0 to n - 1 do
        let p = m.Mesh.verts.(a.(i))
        and q = m.Mesh.verts.(a.((i+1) mod n)) in
        let (x,y,z) = !acc in
        acc := (x +. (p.Math.y-.q.Math.y)*.(p.Math.z+.q.Math.z),
                y +. (p.Math.z-.q.Math.z)*.(p.Math.x+.q.Math.x),
                z +. (p.Math.x-.q.Math.x)*.(p.Math.y+.q.Math.y))
      done;
      vnorm !acc in
    let edges f =
      let a = Array.of_list f and n = List.length f in
      List.init n (fun i -> (a.(i), a.((i+1) mod n))) in
    let splice f g (u,v) =
      (* f contains u->v, g contains v->u; walk f from v to u,
         then g from u to v *)
      let rotate_to x l =
        let rec go acc = function
          | [] -> l
          | y :: rest when y = x -> (y :: rest) @ List.rev acc
          | y :: rest -> go (y :: acc) rest in
        go [] l in
      let f' = rotate_to v f and g' = rotate_to u g in
      (* f' = v ... u, g' = u ... v: drop duplicated ends *)
      let drop_last l = List.rev (List.tl (List.rev l)) in
      drop_last f' @ drop_last g' in
    let faces = ref m.Mesh.faces in
    let merged = ref true in
    while !merged do
      merged := false;
      let arr = Array.of_list !faces in
      let n = Array.length arr in
      let normals = Array.map normal arr in
      let i = ref 0 in
      while not !merged && !i < n do
        let j = ref (!i + 1) in
        while not !merged && !j < n do
          let (nx,ny,nz) = normals.(!i) and (mx,my,mz) = normals.(!j) in
          if nx*.mx +. ny*.my +. nz*.mz > 1. -. 1e-9
             && (caps || abs_float nz < 0.999) then begin
            let shared = List.filter (fun (u,v) ->
              List.mem (v,u) (edges arr.(!j))) (edges arr.(!i)) in
            match shared with
            | [(u,v)] ->
                (* coplanar: a vertex of j on i's plane *)
                let p0 = m.Mesh.verts.(List.hd arr.(!i)) in
                let q0 = m.Mesh.verts.(List.hd arr.(!j)) in
                let d = nx*.(q0.Math.x-.p0.Math.x)
                      +. ny*.(q0.Math.y-.p0.Math.y)
                      +. nz*.(q0.Math.z-.p0.Math.z) in
                if abs_float d < 1e-9 then begin
                  let poly = splice arr.(!i) arr.(!j) (u,v) in
                  let dup = List.length poly
                    <> List.length (List.sort_uniq compare poly) in
                  let convex =
                    if abs_float nz < 0.999 then true
                    else begin
                      let a = Array.of_list poly in
                      let n = Array.length a in
                      let sign = ref 0. and ok = ref true in
                      for k = 0 to n - 1 do
                        let p0 = m.Mesh.verts.(a.(k))
                        and p1 = m.Mesh.verts.(a.((k+1) mod n))
                        and p2 = m.Mesh.verts.(a.((k+2) mod n)) in
                        let cr = (p1.Math.x-.p0.Math.x)
                                   *. (p2.Math.y-.p1.Math.y)
                                 -. (p1.Math.y-.p0.Math.y)
                                   *. (p2.Math.x-.p1.Math.x) in
                        if abs_float cr > 1e-12 then begin
                          if !sign = 0. then sign := cr
                          else if cr *. !sign < 0. then ok := false
                        end
                      done;
                      !ok
                    end in
                  if List.length poly >= 3 && not dup && convex then begin
                    faces := poly :: List.filteri
                      (fun k _ -> k <> !i && k <> !j) !faces;
                    merged := true
                  end
                end
            | _ -> ()
          end;
          incr j
        done;
        incr i
      done
    done;
    { m with Mesh.faces = !faces }
  end

(* zlib inflate (RFC1951) for PNG decode *)
let inflate data start =
  let bitpos = ref (start * 8) in
  let getbit () =
    let byte = Bytes.get_uint8 data (!bitpos / 8) in
    let b = (byte lsr (!bitpos mod 8)) land 1 in
    incr bitpos; b in
  let getbits n =
    let v = ref 0 in
    for i = 0 to n-1 do v := !v lor (getbit () lsl i) done; !v in
  let out = Buffer.create 65536 in
  let build_huff lengths =
    let maxlen = Array.fold_left max 0 lengths in
    let bl_count = Array.make (maxlen+1) 0 in
    Array.iter (fun l -> if l > 0 then bl_count.(l) <- bl_count.(l)+1) lengths;
    let next_code = Array.make (maxlen+1) 0 in
    let code = ref 0 in
    for bits = 1 to maxlen do
      code := (!code + bl_count.(bits-1)) lsl 1;
      next_code.(bits) <- !code
    done;
    let table = Hashtbl.create 512 in
    Array.iteri (fun sym l ->
      if l > 0 then begin
        Hashtbl.replace table (l, next_code.(l)) sym;
        next_code.(l) <- next_code.(l) + 1
      end) lengths;
    (table, maxlen) in
  let decode (table, maxlen) =
    let code = ref 0 in
    let rec go len =
      code := (!code lsl 1) lor getbit ();
      match Hashtbl.find_opt table (len, !code) with
      | Some sym -> sym
      | None -> if len >= maxlen then failwith "inflate: bad code"
                else go (len+1) in
    go 1 in
  let length_base = [|3;4;5;6;7;8;9;10;11;13;15;17;19;23;27;31;35;43;51;
    59;67;83;99;115;131;163;195;227;258|] in
  let length_extra = [|0;0;0;0;0;0;0;0;1;1;1;1;2;2;2;2;3;3;3;3;4;4;4;
    4;5;5;5;5;0|] in
  let dist_base = [|1;2;3;4;5;7;9;13;17;25;33;49;65;97;129;193;257;385;
    513;769;1025;1537;2049;3073;4097;6145;8193;12289;16385;24577|] in
  let dist_extra = [|0;0;0;0;1;1;2;2;3;3;4;4;5;5;6;6;7;7;8;8;9;9;10;10;
    11;11;12;12;13;13|] in
  let rec block () =
    let bfinal = getbit () in
    let btype = getbits 2 in
    if btype = 0 then begin
      bitpos := ((!bitpos + 7) / 8) * 8;
      let len = Bytes.get_uint16_le data (!bitpos/8) in
      bitpos := !bitpos + 32;
      for _ = 1 to len do
        Buffer.add_char out (Bytes.get data (!bitpos/8));
        bitpos := !bitpos + 8
      done
    end else begin
      let (lit_huff, dist_huff) =
        if btype = 1 then begin
          let lit = Array.init 288 (fun i ->
            if i < 144 then 8 else if i < 256 then 9
            else if i < 280 then 7 else 8) in
          (build_huff lit, build_huff (Array.make 30 5))
        end else begin
          let hlit = getbits 5 + 257 in
          let hdist = getbits 5 + 1 in
          let hclen = getbits 4 + 4 in
          let order = [|16;17;18;0;8;7;9;6;10;5;11;4;12;3;13;2;14;1;15|] in
          let clen = Array.make 19 0 in
          for i = 0 to hclen-1 do clen.(order.(i)) <- getbits 3 done;
          let chuff = build_huff clen in
          let lengths = Array.make (hlit+hdist) 0 in
          let i = ref 0 in
          while !i < hlit + hdist do
            let sym = decode chuff in
            if sym < 16 then begin lengths.(!i) <- sym; incr i end
            else if sym = 16 then begin
              let prev = lengths.(!i-1) in
              let rep = 3 + getbits 2 in
              for _ = 1 to rep do lengths.(!i) <- prev; incr i done
            end else if sym = 17 then begin
              let rep = 3 + getbits 3 in
              for _ = 1 to rep do lengths.(!i) <- 0; incr i done
            end else begin
              let rep = 11 + getbits 7 in
              for _ = 1 to rep do lengths.(!i) <- 0; incr i done
            end
          done;
          (build_huff (Array.sub lengths 0 hlit),
           build_huff (Array.sub lengths hlit hdist))
        end in
      let rec symbols () =
        let sym = decode lit_huff in
        if sym < 256 then begin
          Buffer.add_char out (Char.chr sym); symbols ()
        end else if sym > 256 then begin
          let li = sym - 257 in
          let len = length_base.(li) + getbits length_extra.(li) in
          let dsym = decode dist_huff in
          let dist = dist_base.(dsym) + getbits dist_extra.(dsym) in
          let start = Buffer.length out - dist in
          for k = 0 to len-1 do
            Buffer.add_char out (Buffer.nth out (start+k))
          done;
          symbols ()
        end in
      symbols ()
    end;
    if bfinal = 0 then block () in
  block ();
  Buffer.to_bytes out
let load_png ?(height16=false) data =
  try
    let len = Bytes.length data in
    if len < 8 || Bytes.sub_string data 0 8 <> "\x89PNG\r\n\x1a\n"
    then None
    else begin
      (* upstream: a whole PNG of 8 or 16 bits -- chunks in
         bounds with good CRCs, IHDR first, IEND last, no
         interlace, inflate to exactly the scanlines *)
      let crc32_of off n =
        let table = Array.init 256 (fun i ->
          let c = ref i in
          for _ = 1 to 8 do
            c := if !c land 1 <> 0
                 then 0xEDB88320 lxor (!c lsr 1) else !c lsr 1
          done; !c) in
        let c = ref 0xFFFFFFFF in
        for i = off to off + n - 1 do
          c := table.((!c lxor Bytes.get_uint8 data i) land 255)
               lxor (!c lsr 8)
        done;
        !c lxor 0xFFFFFFFF in
      let pos = ref 8 in
      let w = ref 0 and h = ref 0 and depth = ref 8 and ctype = ref 2 in
      let pal = ref [||] in
      let idat = Buffer.create 65536 in
      let seen_ihdr = ref false and seen_iend = ref false in
      let bad = ref false in
      while not !bad && not !seen_iend && !pos + 8 <= len do
        let clen = Int32.to_int (Bytes.get_int32_be data !pos) in
        let typ = Bytes.sub_string data (!pos+4) 4 in
        if clen < 0 || !pos + 12 + clen > len then bad := true
        else begin
          let crc = Bytes.get_int32_be data (!pos + 8 + clen) in
          if Int32.of_int (crc32_of (!pos + 4) (4 + clen)) <> crc
          then bad := true
          else if not !seen_ihdr && typ <> "IHDR" then bad := true
          else if typ = "IHDR" then begin
            if !seen_ihdr || clen <> 13 then bad := true
            else begin
              seen_ihdr := true;
              w := Int32.to_int (Bytes.get_int32_be data (!pos+8));
              h := Int32.to_int (Bytes.get_int32_be data (!pos+12));
              depth := Bytes.get_uint8 data (!pos+16);
              ctype := Bytes.get_uint8 data (!pos+17);
              if Bytes.get_uint8 data (!pos+18) <> 0
                 || Bytes.get_uint8 data (!pos+19) <> 0
                 || Bytes.get_uint8 data (!pos+20) <> 0
              then bad := true
            end
          end else if typ = "PLTE" then begin
            if clen mod 3 <> 0 then bad := true
            else pal := Array.init (clen / 3) (fun i ->
              (Bytes.get_uint8 data (!pos + 8 + 3*i),
               Bytes.get_uint8 data (!pos + 9 + 3*i),
               Bytes.get_uint8 data (!pos + 10 + 3*i)))
          end else if typ = "IDAT" then
            Buffer.add_subbytes idat data (!pos+8) clen
          else if typ = "IEND" then begin
            if clen <> 0 then bad := true else seen_iend := true
          end;
          pos := !pos + 12 + clen
        end
      done;
      let channels = match !ctype with 0 -> 1 | 2 -> 3 | 3 -> 1
        | 4 -> 2 | 6 -> 4 | _ -> 0 in
      if !bad || not !seen_ihdr || not !seen_iend
         || !w <= 0 || !h <= 0 || channels = 0
         || (!depth <> 8 && !depth <> 16)
         || (!ctype = 3 && (!depth <> 8 || Array.length !pal = 0))
         || Buffer.length idat < 2
      then None
      else begin
        let bpp = channels * (!depth / 8) in
        let stride = !w * bpp in
        if stride / bpp <> !w || !h > (1 lsl 28) / max 1 stride
        then None
        else begin
          let raw = inflate (Buffer.to_bytes idat) 2 in
          if Bytes.length raw <> !h * (stride + 1) then None
          else begin
            let img = Bytes.create (!w * !h * (if height16 then 2 else 3)) in
            let prev = Bytes.make stride '\000' in
            let ok = ref true in
            for y = 0 to !h - 1 do
              let row_off = y * (stride + 1) in
              let filter = Bytes.get_uint8 raw row_off in
              if filter > 4 then ok := false;
              let row = Bytes.sub raw (row_off+1) stride in
              for x = 0 to stride - 1 do
                let a = if x >= bpp then Bytes.get_uint8 row (x-bpp) else 0 in
                let b = Bytes.get_uint8 prev x in
                let c = if x >= bpp then Bytes.get_uint8 prev (x-bpp) else 0 in
                let v = Bytes.get_uint8 row x in
                let recon = match filter with
                  | 0 -> v
                  | 1 -> (v + a) land 0xFF
                  | 2 -> (v + b) land 0xFF
                  | 3 -> (v + (a+b)/2) land 0xFF
                  | _ ->
                      let p = a + b - c in
                      let pa = abs (p-a) and pb = abs (p-b) and pc = abs (p-c) in
                      let pr = if pa <= pb && pa <= pc then a
                        else if pb <= pc then b else c in
                      (v + pr) land 0xFF in
                Bytes.set_uint8 row x recon
              done;
              Bytes.blit row 0 prev 0 stride;
              for x = 0 to !w - 1 do
                let si = x * bpp and di = (y * !w + x) * 3 in
                if height16 then begin
                  let sample = if !depth = 16
                    then Bytes.get_uint16_be row si
                    else Bytes.get_uint8 row si * 257 in
                  Bytes.set_uint16_be img ((y * !w + x) * 2) sample
                end else if !ctype = 3 then begin
                  let idx = Bytes.get_uint8 row si in
                  if idx >= Array.length !pal then ok := false
                  else begin
                    let (r, g, b) = !pal.(idx) in
                    Bytes.set_uint8 img di r;
                    Bytes.set_uint8 img (di+1) g;
                    Bytes.set_uint8 img (di+2) b
                  end
                end else if channels >= 3 then begin
                  let step = max 1 (!depth / 8) in
                  Bytes.set img di (Bytes.get row si);
                  Bytes.set img (di+1) (Bytes.get row (si+step));
                  Bytes.set img (di+2) (Bytes.get row (si+2*step))
                end else begin
                  let g = Bytes.get row si in
                  Bytes.set img di g; Bytes.set img (di+1) g;
                  Bytes.set img (di+2) g
                end
              done
            done;
            if !ok then Some (!w, !h, img) else None
          end
        end
      end
    end
  with _ -> None


(* Radiance .hdr in linear light, full dynamic range (upstream
   cli.rt decode_hdr): header to the blank line, resolution
   numbers h then w, run-length or flat scanlines, pixel =
   byte * 2^(e-136). No clamping to bytes. *)
let decode_hdr data =
  try
    let len = Bytes.length data in
    let g i = if i >= 0 && i < len then Bytes.get_uint8 data i else 0 in
    let i = ref 2 in
    while !i < len && (g !i <> 10 || g (!i+1) <> 10) do incr i done;
    let nums = [|0; 0|] and k = ref 0 in
    while !k < 2 && !i < len do
      let c = g !i in incr i;
      if c >= 48 && c <= 57 && nums.(!k) < 100000 then begin
        nums.(!k) <- nums.(!k) * 10 + c - 48;
        let d = g !i in
        if d < 48 || d > 57 then incr k
      end
    done;
    i := !i + 1;
    let (w, h) = (nums.(1), nums.(0)) in
    if g 0 <> 35 || min w h < 2 || w * h > len * 16 then None
    else begin
      let px = Array.make (w * h) Math.zero in
      let sl = Array.make (w * 4) 0 in
      let count = ref 0 in
      let bad = ref false in
      while !count < w * h && not !bad do
        if !i + 4 > len then bad := true
        else begin
          let j = ref 0 in
          if g !i <> 2 || g (!i+1) <> 2 || g (!i+2) > 127
             || (g (!i+2) lsl 8 lor g (!i+3)) <> w then begin
            let x = ref 0 in
            while !x < w && not !bad do
              if !i + 4 > len
                 || (g !i = 1 && g (!i+1) = 1 && g (!i+2) = 1)
              then bad := true
              else begin
                for kk = 0 to 3 do
                  sl.(w * kk + !x) <- g !i; incr i
                done;
                incr x
              end
            done;
            j := Array.length sl
          end else i := !i + 4;
          while !j < Array.length sl && not !bad do
            if !i >= len then bad := true
            else begin
              let c = g !i in incr i;
              let run = c > 128 in
              let n = if run then c - 128 else c in
              (* upstream 1.3.3: a packet fits in one channel;
                 code 128 is a literal of 128 bytes *)
              if n = 0 || !j mod w + n > w
                 || !i + (if run then 1 else n) > len
              then bad := true
              else begin
                let left = ref n in
                while !left > 0 do
                  sl.(!j) <- g !i;
                  if not run then incr i;
                  incr j; decr left
                done;
                if run then incr i
              end
            end
          done;
          for x = 0 to w - 1 do
            let e = sl.(w * 3 + x) in
            let f = if e = 0 then 0. else ldexp 1. (min e 255 - 136) in
            if !count < w * h then
              px.(!count) <- Math.v3 (f *. float_of_int sl.(x))
                (f *. float_of_int sl.(w + x))
                (f *. float_of_int sl.(w * 2 + x));
            incr count
          done
        end
      done;
      if !bad then None else Some (w, h, px)
    end
  with _ -> None

let lin_chan_early x =
  if x <= 0.04045 then x /. 12.92
  else ((x +. 0.055) /. 1.055) ** 2.4

(* upstream cli.rt load_images: a picture is a Radiance .hdr or a
   PNG of 8 or 16 bits; anything else (a .ppm included) is this
   error, raised when the picture is loaded for a render. Colour
   PNGs are sRGB and linearised; .hdr is already linear. *)
let load_picture ~srgb path =
  if path = "" then failwith "expected a non-empty texture path";
  let data =
    try
      let ic = open_in_bin path in
      let len = in_channel_length ic in
      let data = Bytes.create len in
      really_input ic data 0 len; close_in ic; data
    with Sys_error _ ->
      failwith (Printf.sprintf
        "can't read the picture %s: No such file or directory (os error 2)"
        path) in
  let is_png = Bytes.length data >= 4
               && Bytes.sub_string data 0 4 = "\x89PNG" in
  let got =
    if is_png then
      match load_png data with
      | None -> None
      | Some (w, h, bytes) ->
          Some (w, h, Array.init (w * h) (fun i ->
            let o = i * 3 in
            let c k = float_of_int (Bytes.get_uint8 bytes (o+k)) /. 255. in
            if srgb then Math.v3 (lin_chan_early (c 0))
                           (lin_chan_early (c 1)) (lin_chan_early (c 2))
            else Math.v3 (c 0) (c 1) (c 2)))
    else decode_hdr data in
  match got with
  | Some img -> img
  | None ->
      failwith (Printf.sprintf
        "can't read the picture %s: not a whole Radiance .hdr or PNG of 8 or 16 bits (tools/totex.py converts others)"
        path)

(* Byte form for the legacy raymarcher: linear float clamped to
   sRGB bytes (dynamic range is kept in load_picture itself). *)
let picture_bytes path =
  let (w, h, px) = load_picture ~srgb:true path in
  let srgb1 x =
    let x = clamp x 0. 1. in
    if x <= 0.0031308 then 12.92 *. x
    else 1.055 *. (x ** (1. /. 2.4)) -. 0.055 in
  let bytes = Bytes.create (w * h * 3) in
  Array.iteri (fun i c ->
    Bytes.set_uint8 bytes (i*3)
      (int_of_float (srgb1 c.Math.x *. 255. +. 0.5));
    Bytes.set_uint8 bytes (i*3+1)
      (int_of_float (srgb1 c.Math.y *. 255. +. 0.5));
    Bytes.set_uint8 bytes (i*3+2)
      (int_of_float (srgb1 c.Math.z *. 255. +. 0.5))) px;
  (w, h, bytes)

let sample_tex (w,h,data) u v =
  let x = int_of_float ((u -. floor u) *. float_of_int w) mod w in
  let y = int_of_float ((v -. floor v) *. float_of_int h) mod h in
  let o = (y*w + x)*3 in
  (float_of_int (Bytes.get_uint8 data o) /. 255.,
   float_of_int (Bytes.get_uint8 data (o+1)) /. 255.,
   float_of_int (Bytes.get_uint8 data (o+2)) /. 255.)

type scene = { mutable parts : (string * part) list;
               mutable light_at : vec; mutable light_power : float;
               mutable cam_at : vec; mutable cam_look : vec; mutable fov : float;
               mutable cam_set : bool; mutable cam_ortho : bool;
               mutable cam_ortho_h : float;
               mutable cam_shift_y : float;
               mutable transparent : bool; mutable view : int;
               mutable held_bbox : (Math.v3 * Math.v3) option;
               mutable held_view : Math.v3 option;
               mutable stats_spp_mul : int;
               mutable cam_aperture : float; mutable cam_focus : float;
               mutable render_size : int * int; mutable spp : int;
               mutable frames : int; mutable fps : float;
               mutable shutter : float;
               mutable clips : (string * float * bool) list;
               mutable speed : float; mutable warn : string list;
               mutable hdri : (int * int * Math.v3 array) option;
               mutable hdri_path : string;
               mutable air_much : float; mutable air_size : float;
               mutable air_rain : bool; mutable air_wind : vec;
               mutable air_gust : float; mutable air_lit : bool;
               mutable air_low : float; mutable air_wet : float;
               mutable air_t : float; mutable air_fps : float;
               mutable gain : float;
               mutable hdri_rot : float; mutable skybox_strength : float;
               mutable denoise : bool;
               mutable ground_shader : string; mutable ground_color2 : vec;
               mutable ground_scale : float; mutable ground_bump : float;
               mutable ground_clearcoat : float;
               mutable ground_snow : float; mutable ground_lit : float;
               mutable ground_wear : float; mutable ground_rough_var : float;
               mutable ground_aniso : float; mutable ground_brush : int;
               mutable ground_tex_paths : string option list;
               mutable ground_tex_scale : float;
               mutable lights_count : int; mutable render_stats : string;
               mutable rlights : Render.light list;
               mutable rworld : Render.world; mutable world_set : bool;
               mutable sun_color : vec; mutable sun_size : float;
               mutable ground_on : bool; mutable ground_color : vec;
               mutable ground_rough : float; mutable ground_z : float option;
               mutable bounces : int; mutable exposure : float;
               mutable exposure_set : bool; mutable tonemap : string;
               mutable clamp_indirect : float; mutable seed : int;
               mutable render_round : float; mutable fast : bool;
               mutable wire : string; mutable wire_hidden : bool;
               mutable wire_step : int; mutable gate_spec : string; mutable gate_ref : string; mutable gate_stage : string;
               mutable res_tier : int; mutable size_set : bool;
               mutable studio : bool; mutable photo : bool;
               mutable lens_k : float; mutable bloom_k : float;
               mutable groups : (string * string list * vec) list;
               mutable unit : string; mutable log : string list;
               mutable used : string list; mutable last : string option;
               mutable default_smooth : float;
               mutable placements : glb_placement option list;
               mutable glb_groups : int;
               mutable collect_inst : bool;
               mutable strict : bool; mutable scene_pivot : string;
               mutable ground_part : part }
let default_rworld : Render.world =
  { Render.top = Math.v3 0.35 0.5 0.85;
    horizon = Math.v3 0.85 0.88 0.95; bottom = Math.v3 0.25 0.23 0.22;
    strength = 1.; glow = Math.zero; glow_height = 0.12; physical = 0.;
    sun_dir = Math.norm (Math.v3 0.4 (-0.5) 0.75); sun_strength = 0.;
    fog = 0.; fog_color = Math.v3 0.8 0.85 0.9; fog_height = 0.;
    sweep = Math.zero; room = Math.zero }
let scene = { parts=[]; light_at=(-3.,-4.,5.); light_power=900.;
              cam_at=(4.,-6.,4.); cam_look=(0.,0.,0.); fov=40.; cam_set=false;
              cam_ortho=false; cam_ortho_h=0.; cam_shift_y=0.; transparent=false; view=0;
              held_bbox=None; held_view=None; stats_spp_mul=1;
              cam_aperture=0.; cam_focus=0.;
              render_size=(640,480); spp=32; frames=1; fps=30.; shutter=0.; clips=[];
              speed=0.; warn=[]; hdri=None;
              hdri_path=""; air_much=0.; air_size=1.; air_rain=false;
              air_wind=(0.,0.,0.); air_gust=0.4; air_lit=false; air_low=0.;
              air_wet=0.; air_t=0.; air_fps=30.; gain=0.;
              hdri_rot=0.; skybox_strength=1.; denoise=true; ground_shader="";
              ground_color2=(0.1,0.1,0.1); ground_scale=(-4.); ground_bump=0.;
              ground_clearcoat=0.; ground_snow=0.; ground_lit=0.;
              ground_wear=0.; ground_rough_var=0.;
              ground_aniso=0.; ground_brush=0;
              ground_tex_paths=[None;None;None;None;None];
              ground_tex_scale=1.; lights_count=0; render_stats="";
              rlights=[]; rworld=default_rworld; world_set=false;
              sun_color=(1.,0.95,0.88); sun_size=2.;
              ground_on=true; ground_color=(0.6,0.6,0.62); ground_rough=0.6;
              ground_z=None; bounces=6; exposure=0.; exposure_set=false;
              tonemap="aces"; clamp_indirect=10.; seed=1; render_round=0.; fast=false; wire=""; wire_hidden=true; wire_step=1; gate_spec=""; gate_ref=""; gate_stage="all"; res_tier=0; size_set=false; studio=false;
              photo=false; lens_k=0.; bloom_k=(-1.); groups=[]; unit="m"; log=[]; used=[]; last=None;
              default_smooth=0.; placements=[]; glb_groups=0;
              collect_inst=false; strict=true; scene_pivot=""; ground_part=default_ground_part }

let toks = ref [||] and pos = ref 0
let here () =
  if Array.length !tok_pos = 0 then (max 1 !cur_line, 1)
  else !tok_pos.(min !pos (Array.length !tok_pos - 1))
let dot_hint t =
  if t = Sym '.' then "; use a | move(0,0,1) and sin(x)" else ""
let explain_suffix () =
  (* upstream explain(): a line starting with a Python block word *)
  let i = ref (min !pos (Array.length !toks - 1)) in
  while !i > 0 && !toks.(!i - 1) <> Sym '\n' do decr i done;
  match !toks.(!i) with
  | Id ("for" | "if" | "while" | "import" | "from" | "return" | "def") ->
      "; there are no blocks or imports: use [f(i) for i in range(n)], a if c else b, def f(x) = expr"
  | _ -> ""
(* Unknown-call spelling hint, upstream lang.rt closest()/edits()
   over the names `bob spec` names (spec_names: words before '('
   in the spec text), threshold len/3 (at least 1), a transposed
   pair counting as one edit. *)
let spec_names = lazy (
  String.split_on_char ' '
    "shape op f range sin radians rand clamp spline box cyl cone sphere icosphere torus pipe polygon plane extrude2d revolve tube arc_tube sweep add cut intersect mirror array radial move rot scale align on align_z0 bevel fillet shell offset subsurf smooth flat units del rect2d fillet2d cut2d circle2d mat light camera render photo color fur bind building sun world snow rain fog wind ground terrain cos lerp ease keys follow skeleton print pose reach cycle clips decimate jiggle bone remesh join ellipse2d slot2d regpoly2d chamfer2d offset2d union2d intersect2d loft sheet gear thread text3d load resample bezier nurbs inst group pivot inset bisect smooth_add smooth_cut smooth_intersect unwrap deform noise scatter repair vcolor tangents decal_anchor intent flip mesh solidify volume bbox section clearance grounded connected size_x section_loops section_area swing_clear slide_clear clay sculpt carve isphere ibox icapsule iellipsoid smin smax csg_fit multiview mv_score mv_align fit_params face mpfb_face mpfb_rig mpfb_catalog mpfb_validate save_character load_character")
let known_names = lazy (
  Lazy.force spec_names @ String.split_on_char ' '
    "abs acos asin atan atan2 bbox chamfer2d check connected ease ellipse2d exp flick float floor keys len light linspace log max min noise offset2d photo pivot pow range rect2d regpoly2d round scale scatter section section_area section_loops size_x size_y size_z slot2d sqrt str subdivide sum tan union2d volume zip")
let edits a b =
  let n = String.length a and m = String.length b in
  let row = Array.init (m + 1) (fun j -> j) in
  let mix = ref 0 in
  for i = 0 to n - 1 do
    mix := !mix lxor Char.code a.[i];
    if i < m then mix := !mix lxor Char.code b.[i];
    let diag = ref row.(0) in
    row.(0) <- i + 1;
    for j = 0 to m - 1 do
      let up = row.(j + 1) in
      let d = if a.[i] = b.[j] then !diag else !diag + 1 in
      row.(j + 1) <- min d (min (up + 1) (row.(j) + 1));
      diag := up
    done
  done;
  match row.(m) with
  | 2 when n = m && !mix = 0 -> 1
  | d -> d
let closest_name w =
  let best = ref None in
  List.iter (fun x ->
    let d = edits w x in
    match !best with
    | Some (_, bd) when bd <= d -> ()
    | _ -> best := Some (x, d)) (Lazy.force spec_names);
  match !best with
  | Some (x, d) when d <= max 1 (String.length w / 3) -> Some x
  | _ -> None
let fail_unknown name =
  let hint =
    if name = "hole" then "; use cut(cyl(r, h))"
    else if name = "rounded_box" then "; use box(...) | fillet(all, r)"
    else match closest_name name with
      | Some c -> "; did you mean '" ^ c ^ "'?"
      | None -> " (see `bob spec`)" in
  failwith (Printf.sprintf "%s: unknown function '%s'%s"
              (pos_str !call_at) name hint)
let fail_bad_args name =
  failwith (Printf.sprintf "%s: %s: bad arguments (see `bob spec`)"
              (pos_str !call_at) name)
let peek () =
  (* newline is a statement break unless continuation: the
     jump table lex built encodes exactly that rule *)
  let p = !pos in
  let p = if p >= !toks_len then !toks_len - 1 else p in
  let j = Array.unsafe_get !peek_jump p in
  pos := j;
  Array.unsafe_get !toks j
let next () = let t = peek () in incr pos; t
let expect_sym c =
  match peek () with
  | Sym c' when c' = c -> ignore (next ())
  | t -> failwith (Printf.sprintf "%s: expected '%c', found %s%s"
                     (pos_str (here ())) c (tok_text t)
                     (explain_suffix ()))
let env : (string, value) Hashtbl.t = Hashtbl.create 32
let no_if = ref false
let no_pipe = ref false
let funcs : (string, string list * (string * int * int) list * int) Hashtbl.t = Hashtbl.create 16
(* Env/funcs interning cache: the fused parse/eval interpreter
   looks the same names up per def call (tree_real blade x90k);
   Hashtbl string hashing dominated. Direct-mapped write-through
   cache keyed by a cheap name hash; every mutation goes through
   env_set/env_remove/env_clear/funcs_set so slots stay coherent
   whatever string object the caller holds. Collisions evict. *)
let name_idx name =
  let n = String.length name in
  ((n * 131) + (if n > 0
                then Char.code name.[0] * 17 + Char.code name.[n-1]
                else 0)) land 1023
(* Parallel slot arrays: the tuple form allocated
   Some (name, Some v) (7 words) on every env_set, and
   comprehension/param binding sets per instance. *)
let env_cache_name : string array = Array.make 1024 ""
let env_cache_val : value option array = Array.make 1024 None
let env_cache_occ : bool array = Array.make 1024 false
(* The cache slot is authoritative: env_set/env_remove only
   touch the Hashtbl when evicting a different name (flush) or
   on env_flush (jiggle's whole-env snapshot).  Per-instance
   comprehension/param binding was paying a string hash per
   set even on cache hits. *)
let env_flush_slot i =
  if Array.unsafe_get env_cache_occ i then
    match Array.unsafe_get env_cache_val i with
    | Some v ->
        Hashtbl.replace env (Array.unsafe_get env_cache_name i) v
    | None ->
        Hashtbl.remove env (Array.unsafe_get env_cache_name i)
let env_flush () =
  for i = 0 to 1023 do env_flush_slot i done
let env_get name =
  let i = name_idx name in
  if Array.unsafe_get env_cache_occ i
     && (let n = Array.unsafe_get env_cache_name i in
         n == name || n = name)
  then Array.unsafe_get env_cache_val i
  else begin
    env_flush_slot i;
    let v = Hashtbl.find_opt env name in
    Array.unsafe_set env_cache_name i name;
    Array.unsafe_set env_cache_val i v;
    Array.unsafe_set env_cache_occ i true;
    v
  end
let env_set name v =
  let i = name_idx name in
  if not (Array.unsafe_get env_cache_occ i
          && (let n = Array.unsafe_get env_cache_name i in
              n == name || n = name))
  then env_flush_slot i;
  Array.unsafe_set env_cache_name i name;
  Array.unsafe_set env_cache_val i (Some v);
  Array.unsafe_set env_cache_occ i true
let env_remove name =
  let i = name_idx name in
  if not (Array.unsafe_get env_cache_occ i
          && (let n = Array.unsafe_get env_cache_name i in
              n == name || n = name))
  then env_flush_slot i;
  Array.unsafe_set env_cache_name i name;
  Array.unsafe_set env_cache_val i None;
  Array.unsafe_set env_cache_occ i true
let env_clear () =
  Hashtbl.clear env;
  Array.fill env_cache_name 0 1024 "";
  Array.fill env_cache_val 0 1024 None;
  Array.fill env_cache_occ 0 1024 false
let funcs_cache :
  (string * (string list * (string * int * int) list * int) option)
  option array = Array.make 1024 None
let funcs_get name =
  let i = name_idx name in
  match Array.unsafe_get funcs_cache i with
  | Some (n, v) when n == name || n = name -> v
  | _ ->
      let v = Hashtbl.find_opt funcs name in
      Array.unsafe_set funcs_cache i (Some (name, v));
      v
let funcs_mem name = funcs_get name <> None
let funcs_gen = ref 0
let funcs_set name v =
  incr funcs_gen;
  Hashtbl.replace funcs name v;
  Array.unsafe_set funcs_cache (name_idx name) (Some (name, Some v))

(* lang.rt Interp state for clips()/jiggle(): the clip that runs
   (0-based; pick = 0 counts through all of them, else pick-1 is
   the one an animated GLB samples), every assignment so far that
   made no part as (name, token index of its expression) for
   jiggle() to run again at earlier times, the again/asked/push
   handshake while such a statement reruns, the swing cache
   (kept across resets, as upstream reset() keeps swings), and
   the user-function call depth. *)
let clip_pick = ref 0
let clip_index = ref 0
let done_stmts : (string * int) list ref = ref []
let jiggle_again = ref 0
let jiggle_asked : value option ref = ref None
let jiggle_push = ref Math.zero
let call_depth = ref 0
exception Jiggle_asked
type jiggle_tip = { mutable does : int; mutable was : Math.v3;
                    mutable off : Math.v3; mutable v : Math.v3;
                    mutable pace : Math.v3 }
type jiggle_swing = { sw_line : int; sw_clip : int;
                      mutable sw_step : int;
                      mutable sw_b : jiggle_tip array }
let swings : jiggle_swing list ref = ref []
(* pose_then reruns done assignments per jiggle step; constant
   ones (skeleton(...)) cache by statement text + env fingerprint *)
let pose_then_cache :
  (string, value * (string * value) list) Hashtbl.t =
  Hashtbl.create 64
(* pose_then statement analysis memo: end/ids/cacheable/key are
   pure functions of token stream + start, but were rescanned
   (with a Digest over rendered token text) per jiggle step *)
let pose_then_memo :
  (tok array * (int, int * string list * bool * string) Hashtbl.t)
    option ref = ref None
(* Warnings (upstream Scene.warn): note() adds "line N: ..." once;
   warn_put() adds the bare line. Both print as "warning: ..." on
   stderr, the channel reach() already uses here; quiet_warn
   stands in for upstream truncating warn after a jiggle rerun
   and for the frame reruns of an animated export, whose first
   eval already warned. *)
let quiet_warn = ref false
let bounces_set = ref false
let assert_approx = ref false
(* GLB film sampling: after the first sampled frame, bind()
   reuses the first frame's bent mesh/weights/skin for the same
   rest mesh + only-list and only swaps in the current pose rig
   (channels read the rig; geometry is the base frame's). *)
let fast_bind = ref false
let bind_templates :
  (Mesh.mesh * string * (Mesh.mesh * Rig.bind *
     (string * vec * vec) list)) list ref = ref []
(* mirror() union mesh memo by input mesh identity + axis:
   both(m) in animated scripts re-mirrors the same rest mesh
   every sampled frame, and union_all is a CSG boolean --
   leaves/eyes/boots paid it 280x per GLB export, and the
   fresh mesh identity also defeated the bind template
   above.  Bounded like bind_templates. *)
let mirror_cache : (Mesh.mesh * string * Mesh.mesh) list ref =
  ref []
(* clay field memo by mesh identity: a sculpt chain reuses
   the SDF field instead of re-voxelising the mesh every
   step (that round trip was seconds per step and eroded
   thin relief a fraction of a cell each time) *)
let clay_field_cache : (Mesh.mesh * Sculpt.field) list ref =
  ref []
(* sparse narrow-band field memo by mesh identity + cell:
   a sculpt chain reuses the cached field (copy-on-write
   blocks, dirty-block extract) instead of re-voxelising
   the whole part every dab *)
let sparse_field_cache :
  (Mesh.mesh * float * Sculpt.sparse) list ref = ref []
(* sheet() mesh memo by rows identity + thickness + wrap:
   sheet(rows=_leaf) likewise rebuilds the same mesh per
   frame (its input list identity is stable via the static
   statement cache). *)
let sheet_cache :
  (vec list list * float * bool * Mesh.mesh) list ref = ref []
(* upstream Interp.loose: centres of one-piece add() tools
   that did not touch the part, told at the assignment
   (pieces()), each with its telling line (0 = this
   assignment) and shell count (0 = count the final mesh) *)
let loose : (vec * int * int) list ref = ref []
(* upstream Interp.owed/more (lang.rt:2378-2450, 2630): a pipe
   chain of add/cut steps on one base waits and settles once
   through Csg.at_once/settle_loose, so apart tools boolean in
   one round instead of sequentially.  [owed] holds the base
   mesh (physical identity) and the steps owed to it; the part
   value carrying it keeps mesh = base and an already-updated
   sdf until settle_part runs at the first non-step use
   (assignment, def return, another pipe op, tool/measurement
   read through part_of).  Deferral within a pipe chain is
   decided by the next pipe op being another add/cut (token
   lookahead on the fused/segment paths, the remaining ops
   list on the AST path -- def bodies and comprehensions
   batch exactly like statement chains).  Deferral across
   statements is upstream waits(): [stmt_more] is set by the
   assignment runner when the next statement touching the
   part is another step on it, and the first add/cut op of
   the statement consumes it (lang.rt Interp.more), so a
   chain of two or more steps still settles at its outermost
   step and only a lone step carries its owed steps into
   the next statement. *)
(* a stack: a tool argument may itself be an add/cut chain
   while the outer chain is owed *)
let owed : (Mesh.mesh * Csg.step list) list ref = ref []
let stmt_more = ref false
let chain_more = ref false
let is_step_name = function
  | "add" | "cut" | "union" | "subtract" | "difference" as n ->
      not (funcs_mem n)
  | _ -> false
(* the part's UV soup as it stands: the stored soup when it was
   taken on this very mesh, else a fresh soup from the aligned
   per-corner list (transforms keep the list aligned, so the
   picture moves with the part; a stored soup from an older mesh
   is the fallback when the list no longer aligns) *)
let soup_of_part p =
  match p.mesh with
  | None -> None
  | Some m ->
    (match p.uv_soup with
     | Some (m0, s) when m0 == m -> Some s
     | _ ->
       (match p.uv with
        | Some uvs ->
          (match Mesh.uv_soup_of_corners m (Array.of_list uvs) with
           | Some s -> Some s
           | None ->
             (match p.uv_soup with
              | Some (_, s) -> Some s | None -> None))
        | None ->
          (match p.uv_soup with
           | Some (_, s) -> Some s | None -> None)))
(* part with a new mesh and the soup that belongs to it: the uv
   list becomes the soup's per-corner projection on the new mesh
   (upstream uvs()), None when there is no soup *)
let part_with_mesh_soup p m soup =
  match soup with
  | Some s ->
    let corners = Mesh.uv_soup_corners m s in
    { p with mesh = Some m; uv_soup = Some (m, s);
             uv = Some (Array.to_list
                          (Array.map (fun q -> (q.Math.x, q.Math.y))
                             corners)) }
  | None -> { p with mesh = Some m; uv_soup = None; uv = None }
let settle_part p =
  match p.mesh with
  | Some m ->
      (match List.find_opt (fun (base, _) -> base == m) !owed with
       | Some (_, steps) ->
           owed := List.filter (fun (base, _) -> not (base == m)) !owed;
           let ((r, soup), lc) =
             Csg.settle_loose m (soup_of_part p) steps in
           loose := List.map (fun (c, line, n) ->
             ((c.Math.x, c.Math.y, c.Math.z), line, n)) lc;
           part_with_mesh_soup p r soup
       | None -> p)
  | None -> p
let settle_value = function
  | VPart p -> VPart (settle_part p) | v -> v
let next_is_step () =
  ignore (peek ());
  !pos + 1 < Array.length !toks && !toks.(!pos) = Sym '|'
  && (match !toks.(!pos + 1) with
      | Id n -> is_step_name n
      | _ -> false)
(* upstream Scene.warn / once() / Interp.note(): warnings only
   accumulate here; the CLI prints them on stderr before the OK
   line (JSON: the warnings array). note() prefixes the line,
   dedups, and insertion-sorts by line number so a warning about
   a step that waited goes before those about later lines. *)
let warn_put w =
  if not !quiet_warn && not (List.mem w scene.warn) then
    scene.warn <- scene.warn @ [w]
let note_warn w =
  if not !quiet_warn then begin
    let w = Printf.sprintf "line %d: %s" (fst !call_at) w in
    if not (List.mem w scene.warn) then begin
      let line_of x =
        if String.length x > 5 && String.sub x 0 5 = "line " then
          let i = ref 5 and n = ref 0 in
          while !i < String.length x
                && x.[!i] >= '0' && x.[!i] <= '9' do
            n := !n * 10 + (Char.code x.[!i] - 48); incr i
          done; !n
        else 0 in
      let rec insert = function
        | [] -> [w]
        | x :: rest ->
            if line_of x > line_of w then w :: x :: rest
            else x :: insert rest in
      scene.warn <- insert scene.warn
    end
  end
(* upstream shown()/note_read()/set_part() bookkeeping.
   Membership mirrors of scene.used / scene.parts names as hash
   sets: the list scans were O(n^2) on many-part scenes
   (1652-part floorplan eval).  Lists stay authoritative for
   order/snapshot; sets sync at reset/restore/del/import. *)
let used_set : (string, unit) Hashtbl.t = Hashtbl.create 1024
let parts_name_set : (string, unit) Hashtbl.t = Hashtbl.create 1024
let sync_name_sets () =
  Hashtbl.clear used_set; Hashtbl.clear parts_name_set;
  List.iter (fun u -> Hashtbl.replace used_set u ()) scene.used;
  List.iter (fun (n, _) -> Hashtbl.replace parts_name_set n ())
    scene.parts
let shown name = not (Hashtbl.mem used_set name)
(* upstream cli.rt render_image: a render shows the shown
   parts (helpers that only fed another part are left out),
   --scene shows everything, and when no part is shown all
   are.  Set per eval_script call; film reruns keep it. *)
let render_all = ref false
let render_parts () =
  if !render_all then scene.parts
  else match List.filter (fun (name, _) -> shown name) scene.parts with
    | [] -> scene.parts
    | xs -> xs
(* note_read runs per variable read (90k blade instances);
   cache name -> is-a-scene-part, invalidated by a generation
   bump whenever scene.parts changes identity-wise. *)
let parts_gen = ref 0
let part_name_cache : (string * int * bool) option array =
  Array.make 1024 None
let is_part_name name =
  let i = name_idx name in
  match Array.unsafe_get part_name_cache i with
  | Some (n, g, b) when g = !parts_gen && (n == name || n = name) -> b
  | _ ->
      let b = Hashtbl.mem parts_name_set name in
      Array.unsafe_set part_name_cache i (Some (name, !parts_gen, b));
      b
(* note_read actionable cache: shown() is a List.mem over
   scene.used per variable read (millions in tree_real).
   Entry valid while scene.used is the identical list object
   and parts_gen is unchanged; any append/filter/restore/reset
   replaces the list, so invalidation is exact. *)
let note_cache : (string * string list * int * bool) option array =
  Array.make 1024 None
let note_read name =
  let i = name_idx name in
  let actionable =
    match Array.unsafe_get note_cache i with
    | Some (n, u, g, b)
      when u == scene.used && g = !parts_gen
           && (n == name || n = name) -> b
    | _ ->
        let b = shown name && is_part_name name in
        Array.unsafe_set note_cache i
          (Some (name, scene.used, !parts_gen, b));
        b in
  if actionable then begin
    scene.used <- name :: scene.used;
    Hashtbl.replace used_set name ()
  end
let set_part ?placement name part =
  incr parts_gen;
  if Hashtbl.mem used_set name then begin
    scene.used <- List.filter (fun u -> u <> name) scene.used;
    Hashtbl.remove used_set name
  end;
  scene.last <- Some name;
  (* upstream Scene::set_part: the placement follows the slot,
     replacement included *)
  if Hashtbl.mem parts_name_set name then begin
    scene.parts <- List.map (fun (n, p) ->
      if n = name then (n, part) else (n, p)) scene.parts;
    scene.placements <- List.map2 (fun (n, _) pl ->
      if n = name then placement else pl)
      scene.parts scene.placements
  end else begin
    Hashtbl.replace parts_name_set name ();
    scene.parts <- scene.parts @ [(name, part)];
    scene.placements <- scene.placements @ [placement]
  end
(* measurement calls unuse what they read; checked per call,
   so direct-mapped cache instead of a 16-name List.mem *)
let measurement_cache : (string * bool) option array =
  Array.make 1024 None
let is_measurement name =
  let i = name_idx name in
  match Array.unsafe_get measurement_cache i with
  | Some (n, b) when n == name || n = name -> b
  | _ ->
      let b = List.mem name
        ["volume"; "bbox"; "section"; "clearance"; "print"; "drop";
         "assert"; "scatter"; "grounded"; "connected";
         "swing_clear"; "slide_clear"; "section_loops";
         "section_area"; "size_x"; "size_y"; "size_z"] in
      Array.unsafe_set measurement_cache i (Some (name, b));
      b

(* Colour space, upstream lang.rt: script colours are sRGB and are
   converted once to linear Material.color; presets and loaded
   material factors are already linear and must not be converted
   again on export. *)
let lin_chan x = if x <= 0.04045 then x /. 12.92
                 else ((x +. 0.055) /. 1.055) ** 2.4
let lin_color (r,g,b) = (lin_chan r, lin_chan g, lin_chan b)
let srgb_chan x =
  let x = clamp x 0. 1. in
  if x <= 0.0031308 then x *. 12.92
  else 1.055 *. (x ** (1. /. 2.4)) -. 0.055
let srgb_color (r,g,b) = (srgb_chan r, srgb_chan g, srgb_chan b)
let hex_color str =
  if String.length str = 7 && str.[0] = '#' then
    (try
       let v = int_of_string ("0x" ^ String.sub str 1 6) in
       Some (lin_color (float_of_int ((v lsr 16) land 255) /. 255.,
                        float_of_int ((v lsr 8) land 255) /. 255.,
                        float_of_int (v land 255) /. 255.))
     with _ -> None)
  else None
let str_contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh
    && (String.sub hay i ln = needle || go (i+1)) in
  ln = 0 || go 0

(* mat() name semantics, upstream lang.rt preset/look/hue, applied
   to the part's current material before explicit parameters.
   Shader-pattern fields (wood grain, brick, SSS, clearcoat, sheen,
   edge tint) have no slot in [part] yet; the exported fields
   (name/colour/metallic/roughness/emissive/transmission) follow
   upstream. *)
let mat_preset name color color2 shader metal rough emissive emit_str transmission edge aniso sheen =
  let n = String.lowercase_ascii name in
  let has w = str_contains n w in
  let color = ref color and metal = ref metal and rough = ref rough in
  let emissive = ref emissive and emit_str = ref emit_str in
  let transmission = ref transmission and sheen = ref sheen in
  let color2 = ref color2 and shader = ref shader and edge = ref edge in
  let aniso = ref aniso in
  let scale v k = let (r,g,b) = v in (r*.k, g*.k, b*.k) in
  let known = ref true in
  if has "tvimage" || has "tv_screen" then begin
    shader := "tvimage"; rough := 0.25;
    color := (0.05,0.03,0.02); color2 := (0.55,0.32,0.14);
    emissive := (0.45,0.26,0.11); emit_str := 0.8
  end else if has "art_paint" || has "artpaint" || has "stucco" then begin
    shader := "artpaint"; rough := 0.82;
    color := (0.52,0.24,0.17); color2 := (0.28,0.11,0.08)
  end else if has "steel" || has "chrome" || has "aluminum" || has "aluminium"
     || has "metal" then begin
    let al = has "aluminum" || has "aluminium" in
    metal := 1.;
    rough := if has "brushed" then 0.35
             else if has "chrome" then 0.05 else 0.2;
    color := if has "black" then (0.03,0.03,0.035)
             else if al then (0.91,0.92,0.92) else (0.75,0.76,0.78);
    if has "black" then rough := 0.42;
    edge := if al then (0.97,0.979,0.988)
            else if has "chrome" then (0.571,0.556,0.688)
            else (0.577,0.54,0.579);
    (* upstream preset: brushed metal is anisotropic *)
    if has "brushed" then (aniso := 0.8; shader := "brushed")
  end else if has "gold" || has "brass" then begin
    metal := 1.; rough := if has "brushed" then 0.34 else 0.2;
    if has "brushed" then (aniso := 0.8; shader := "brushed");
    color := if has "brass" then (0.89,0.72,0.42) else (1.0,0.78,0.34);
    edge := if has "brass" then (0.988,0.976,0.843)
            else (0.998,0.981,0.751)
  end else if has "copper" then begin
    metal := 1.; rough := 0.25; color := (0.95,0.64,0.54);
    edge := (0.996,0.957,0.823)
  end else if has "glass" then begin
    transmission := 1.; rough := if has "fluted" then 0.32 else 0.;
    color := (0.98,0.99,1.0);
    if has "fluted" || has "reeded" then shader := "fluted"
  end else if has "water" then begin
    transmission := 1.; rough := 0.; color := (0.45,0.8,0.85)
  end else if has "plastic" then
    rough := 0.35
  else if has "rubber" then begin
    rough := 0.9; color := (0.05,0.05,0.05)
  end else if has "bluewhite" || has "qinghua" || has "porcelain_blue" || has "dragon" then begin
    rough := 0.06; color := (0.88,0.87,0.82);
    shader := if has "dragon" then "dragon" else "bluewhite"; color2 := (0.003,0.025,0.20)
  end else if has "ceramic" || has "porcelain" || has "glaze" then begin
    rough := 0.06; color := (0.88,0.87,0.82);
    shader := "glaze"; color2 := (0.55,0.58,0.55)
  end else if has "wood" || has "oak" || has "walnut"
              || (String.length n >= 4 && String.sub n 0 4 = "pine") then begin
    rough := 0.55;
    shader := "wood";
    color := if has "walnut" then (0.15,0.075,0.038)
             else if String.length n >= 4 && String.sub n 0 4 = "pine"
             then (0.62,0.43,0.25) else (0.5,0.31,0.16);
    color2 := scale !color 0.5
  end else if has "marble" then begin
    shader := "marble";
    rough := 0.12;
    if has "green" then (color := (0.006,0.030,0.025);
                         color2 := (0.045,0.13,0.10))
    else (color := (0.93,0.92,0.9); color2 := (0.35,0.36,0.4))
  end else if has "concrete" || has "stone" then begin
    shader := "noise";
    rough := 0.85; color := (0.46,0.45,0.43);
    color2 := (0.27,0.265,0.255)
  end else if has "fabric" || has "velvet" || has "cloth" then begin
    rough := 0.95; sheen := 1.; shader := "fabric";
    color := (0.55,0.52,0.46); color2 := (0.30,0.28,0.24)
  end else if has "tile" then begin
    shader := "tile"; rough := 0.25;
    color := (0.88,0.90,0.90); color2 := (0.55,0.55,0.52)
  end else if has "carpet" || has "rug" then begin
    shader := if has "pattern" then "carpet_pattern" else "carpet";
    rough := 0.98; sheen := 0.6;
    color := (0.48,0.44,0.39); color2 := (0.22,0.20,0.17)
  end else if has "paint" || has "plaster" then begin
    shader := "paint"; rough := 0.85;
    color := (0.70,0.66,0.60); color2 := (0.50,0.47,0.42)
  end else if has "leather" then begin
    shader := "leather"; rough := 0.5;
    if has "black" then (color := (0.025,0.025,0.03);
                         color2 := (0.10,0.10,0.11))
    else (color := (0.17,0.075,0.035); color2 := (0.30,0.15,0.08))
  end
  else if has "herringbone" then begin
    shader := "herringbone"; rough := 0.5;
    color := (0.42,0.25,0.12); color2 := (0.16,0.08,0.035)
  end else if has "plank" || has "floorboard" then begin
    shader := "plank"; rough := 0.52;
    color := (0.45,0.30,0.16); color2 := (0.18,0.10,0.045)
  end else if has "rattan" || has "cane" then begin
    shader := "rattan"; rough := 0.8;
    color := (0.40,0.26,0.12); color2 := (0.10,0.06,0.03)
  end else if has "travertine" then begin
    shader := "travertine"; rough := 0.62;
    color := (0.62,0.54,0.42); color2 := (0.34,0.27,0.19)
  end else if has "microcement" then begin
    shader := "microcement"; rough := 0.72;
    color := (0.42,0.40,0.36); color2 := (0.22,0.21,0.19)
  end else if has "art_paint" || has "artpaint" || has "stucco" then begin
    shader := "artpaint"; rough := 0.82;
    color := (0.52,0.24,0.17); color2 := (0.28,0.11,0.08)
  end else if has "slab" || has "polished" then begin
    shader := "slab"; rough := 0.10;
    color := (0.72,0.71,0.68); color2 := (0.28,0.29,0.28)
  end else if has "linen" then begin
    shader := "linen"; rough := 0.94; sheen := 0.7;
    color := (0.62,0.56,0.46); color2 := (0.34,0.30,0.24)
  end else if has "sheer" || has "curtain" then begin
    shader := "sheer"; rough := 0.9; sheen := 0.8;
    transmission := 0.55;
    color := (0.94,0.93,0.90); color2 := (0.70,0.69,0.66)
  end else if has "blinds" then begin
    shader := "blinds"; rough := 0.6;
    color := (0.16,0.11,0.07); color2 := (0.04,0.03,0.02)
  end else if has "boucle" || has "cushion" then begin
    shader := "boucle"; rough := 0.96; sheen := 0.8;
    color := (0.66,0.62,0.55); color2 := (0.38,0.35,0.30)
  end else if has "mirror" then begin
    shader := "mirror"; metal := 1.; rough := 0.03;
    color := (0.92,0.94,0.95); color2 := (0.75,0.78,0.80)
  end else if has "leaf" || has "leaves" then begin
    shader := "leaf"; rough := 0.55;
    color := (0.006,0.028,0.005); color2 := (0.030,0.10,0.018)
  end else if has "dried" || has "paper" then begin
    shader := "paper"; rough := 0.92;
    color := (0.68,0.58,0.42); color2 := (0.40,0.31,0.21)
  end else if has "acrylic" then begin
    shader := "acrylic"; rough := 0.18; transmission := 0.35;
    color := (0.90,0.92,0.92); color2 := (0.60,0.68,0.70)
  end else if has "screen" || has "display" then begin
    shader := "screen"; rough := 0.22;
    color := (0.02,0.02,0.03); color2 := (0.25,0.30,0.38);
    emissive := (0.35,0.42,0.55); emit_str := 0.7
  end else if has "lacquer" then begin
    shader := "lacquer"; rough := 0.16;
    color := (0.08,0.07,0.07); color2 := (0.22,0.20,0.19)
  end else if has "wall_panel" || has "wallpanel" then begin
    shader := "wallpanel"; rough := 0.6;
    color := (0.55,0.48,0.39); color2 := (0.24,0.20,0.16)
  end else if has "shade" || has "strip" then begin
    shader := "linen"; rough := 0.85;
    color := (0.95,0.88,0.74); color2 := (0.72,0.62,0.48);
    emissive := (1.0,0.82,0.58); emit_str := 2.2
  end else if has "enamel" || has "appliance" then begin
    shader := "enamel"; rough := 0.18;
    color := (0.94,0.94,0.93); color2 := (0.80,0.80,0.79)
  end else if has "tvimage" || has "tv_screen" then begin
    shader := "tvimage"; rough := 0.25;
    color := (0.05,0.03,0.02); color2 := (0.55,0.32,0.14);
    emissive := (0.45,0.26,0.11); emit_str := 0.8
  end else if has "fruit" || has "food" then begin
    shader := "fruit"; rough := 0.38;
    color := (0.48,0.05,0.02); color2 := (0.85,0.30,0.05)
  end else if has "petal" || has "flower" then begin
    shader := "petal"; rough := 0.65; sheen := 0.6;
    color := (0.96,0.94,0.90); color2 := (0.82,0.70,0.62)
  end else if has "coffee" then begin
    shader := "brushed"; metal := 1.; rough := 0.32; aniso := 0.8;
    color := (0.72,0.73,0.75); color2 := (0.45,0.46,0.48)
  end else if has "alpine" then begin
    shader := "alpine";
    rough := 0.9; color := (0.14,0.19,0.07); color2 := (0.34,0.31,0.28)
  end else if has "windows" then begin
    shader := "windows";
    rough := 0.8; color := (0.42,0.41,0.4); color2 := (0.1,0.13,0.17);
    emissive := (1.0,0.85,0.62); emit_str := 2.5
  end else if has "emit" || has "neon" || has "lamp" then begin
    emissive := !color; emit_str := 5.0
  end else
    known := false;
  (!known, !color, !color2, !shader, !metal, !rough, !emissive,
   !emit_str, !transmission, !edge, !aniso, !sheen)

(* upstream mesh.rt Material::finish_kind on the material as it
   stands when preset()/look() runs (round 24): later kwargs
   (shader=/transmission=/emissive=/alpha=/sheen=) do not
   recompute fin; only wear= forces FN_NONE and a
   shader="alpine"/"windows" preset overwrites it. *)
let finish_kind_of shader transmission emissive alpha sheen =
  let (er,eg,eb) = emissive in
  ignore shader;
  if transmission > 0. || max er (max eg eb) > 0. || alpha < 1.
  then 0
  else if sheen >= 1. then 3 else 2

(* upstream look(): names that used to say nothing *)
let mat_look name color color2 shader rough =
  let n = String.lowercase_ascii name in
  let has w = str_contains n w in
  if has "skin" then (true, (0.66,0.37,0.25), color2, shader, 0.45)
  else if has "leaf" || has "leaves" then
    (true, (0.1,0.2,0.03), (0.05,0.12,0.02), "noise", 0.5)
  else if has "leather" then
    (true, (0.17,0.075,0.035), (0.30,0.15,0.08), "leather", 0.5)
  else if has "brick" then
    (true, (0.36,0.11,0.065), (0.42,0.39,0.35), "brick", 0.85)
  else if has "clay" then (true, (0.5,0.2,0.11), color2, shader, 0.85)
  else (false, color, color2, shader, rough)

(* upstream hue(): colour words in the name, dark/light shading *)
let mat_hue name color known =
  let n = String.lowercase_ascii name in
  let words = [("red",0xb3261e); ("orange",0xe0701a);
    ("yellow",0xf0bc1e); ("green",0x35803a); ("blue",0x2459b5);
    ("purple",0x6b3a9c); ("pink",0xe58aa6); ("white",0xeeeeec);
    ("black",0x18181a); ("gray",0x808284); ("grey",0x808284);
    ("brown",0x6b4226); ("beige",0xd9c7a3); ("navy",0x1c2b52);
    ("teal",0x1b7f7d)] in
  let out = ref color and k = ref 1. and hit = ref false in
  let flush w =
    match List.assoc_opt w words with
    | Some rgb ->
        let c = (float_of_int ((rgb lsr 16) land 255) /. 255.,
                 float_of_int ((rgb lsr 8) land 255) /. 255.,
                 float_of_int (rgb land 255) /. 255.) in
        let (r,g,b) = c in
        out := (r*.r, g*.g, b*.b); hit := true
    | None ->
        if w = "dark" then begin k := 0.35; hit := !hit || known end
        else if w = "light" then begin k := 1.6; hit := !hit || known end in
  let cur = Buffer.create 8 in
  String.iter (fun ch ->
    if (ch >= 'a' && ch <= 'z') || Char.code ch >= 128 then
      Buffer.add_char cur ch
    else begin flush (Buffer.contents cur); Buffer.clear cur end) n;
  flush (Buffer.contents cur);
  if !hit then
    let (r,g,b) = !out in
    Some (min 0.9 (r *. !k), min 0.9 (g *. !k), min 0.9 (b *. !k))
  else None

let num = function VNum x -> x | _ -> failwith "expected number"
let vec_of = function VVec v -> v | _ -> failwith "expected vec"
let part_of = function
  | VPart p -> settle_part p | _ -> failwith "expected part"
let kw args k d = match List.assoc_opt k args with Some v -> v | None -> d
let kwnum args k d = num (kw args k (VNum d))

(* upstream lang.rt drop()/fall() + fall.rt: drop() only notes
   the names of what falls, each with four vectors (speed m/s,
   spin deg/s, (bounce, friction, gravity), (density, mass,
   floor)); the world is worked out at the end of the script
   and kept across frame reruns for the clip, as upstream
   Interp::reset keeps world. Here the cache is keyed by the
   script digest too, so a fresh script never reuses another
   script's world. *)
let drop_names : string list ref = ref []
let drop_ways : Fall.four list ref = ref []
let drop_world : (string * int * Fall.tumble) option ref = ref None

let drop_vec kwargs name =
  match kw kwargs name VNone with
  | VNone -> (0., 0., 0.)
  | VVec v -> v
  | VItems [VNum x; VNum y; VNum z] -> (x, y, z)
  | _ -> failwith (Printf.sprintf
           "%s: drop: argument '%s' must be (x, y, z)"
           (pos_str !call_at) name)

let record_drop args kwargs =
  let (sx, sy, sz) = drop_vec kwargs "speed" in
  let (rx, ry, rz) = drop_vec kwargs "spin" in
  let bounce = kwnum kwargs "bounce" 0.2 in
  let friction = kwnum kwargs "friction" 0.5 in
  let gravity = kwnum kwargs "gravity" 9.81 in
  let density = kwnum kwargs "density" 1000. in
  let mass = kwnum kwargs "mass" 0. in
  let floor = kwnum kwargs "floor" 0. in
  if not (bounce <= 1.
          && min (min bounce friction) (min gravity mass) >= 0.
          && density > 0.) then
    failwith (Printf.sprintf
      "%s: drop: takes bounce= 0 to 1, friction=, gravity= and mass= from 0 and density= above 0"
      (pos_str !call_at));
  let v = match args with
    | x :: _ -> x
    | [] -> kw kwargs "parts" VNone in
  let items = match v with VItems l -> l | x -> [x] in
  List.iter (fun x ->
    let name = match x with
      | VPart p ->
          (* A part that has no name yet is the one that this
             statement makes. *)
          (match List.find_opt (fun (_, q) ->
             q.mesh <> None && q.mesh == p.mesh) scene.parts with
           | Some (n, _) -> n
           | None ->
               (match List.rev !done_stmts with
                | (n, _) :: _ -> n | [] -> ""))
      | VStr n -> n
      | _ -> "" in
    drop_names := !drop_names @ [name];
    drop_ways := !drop_ways @
      [[| Fall.wide (Math.v3 sx sy sz);
          Fall.wide (Math.v3 rx ry rz);
          Fall.wide (Math.v3 bounce friction gravity);
          Fall.wide (Math.v3 density mass floor) |]]) items;
  v

(* upstream Mesh::turn: the mesh, the pattern axes and the
   pivot take the turn; the sdf takes its inverse. *)
let turn_part (p : part) (m : float array) : part =
  let point (x, y, z) =
    (m.(0) *. x +. m.(1) *. y +. m.(2) *. z +. m.(3),
     m.(4) *. x +. m.(5) *. y +. m.(6) *. z +. m.(7),
     m.(8) *. x +. m.(9) *. y +. m.(10) *. z +. m.(11)) in
  let vector (x, y, z) =
    (m.(0) *. x +. m.(1) *. y +. m.(2) *. z,
     m.(4) *. x +. m.(5) *. y +. m.(6) *. z,
     m.(8) *. x +. m.(9) *. y +. m.(10) *. z) in
  let (a0, a1, a2) = p.axes in
  let f = p.sdf in
  let p = { p with
    axes = (vector a0, vector a1, vector a2);
    pivot = (if p.pivot_mode = "" then p.pivot else point p.pivot);
    inst_src = None;
    sdf = (fun (x, y, z) ->
      let (x, y, z) = (x -. m.(3), y -. m.(7), z -. m.(11)) in
      f (m.(0) *. x +. m.(4) *. y +. m.(8) *. z,
         m.(1) *. x +. m.(5) *. y +. m.(9) *. z,
         m.(2) *. x +. m.(6) *. y +. m.(10) *. z)) } in
  match p.mesh with
  | None -> p
  | Some mesh ->
      let tm = { mesh with Mesh.verts =
        Array.map (fun v ->
          let (x, y, z) = point (v.Math.x, v.Math.y, v.Math.z) in
          Math.v3 x y z) mesh.Mesh.verts } in
      (match soup_of_part p with
       | Some s0 ->
           part_with_mesh_soup p tm
             (Some (Mesh.uv_soup_xform mesh s0 tm))
       | None -> { p with mesh = Some tm })

let mat_mul (a : float array) (b : float array) : float array =
  Array.init 12 (fun i ->
    let r = i / 4 and c = i mod 4 in
    a.(r * 4) *. b.(c) +. a.(r * 4 + 1) *. b.(4 + c)
    +. a.(r * 4 + 2) *. b.(8 + c)
    +. (if c = 3 then a.(r * 4 + 3) else 0.))

(* upstream lang.rt fall(): at the end of the script, where
   the falling parts are at the time t, or in a still once
   they lie. *)
let fall_at_end digest =
  if !drop_names <> [] then begin
    let env_num name d = match env_get name with
      | Some (VNum x) -> x | _ -> d in
    let f = env_num "frame" 0. in
    let (n, fps) =
      let n = env_num "frames" 1. and fps = env_num "fps" 30. in
      if n <= 1. then (float_of_int scene.frames, scene.fps)
      else (n, fps) in
    let film = n > 1. in
    let end_t = if film then n /. fps else 30. in
    let world = match !drop_world with
      | Some (d, clip, w) when d = digest && clip = !clip_index -> w
      | _ ->
          let w = Fall.create
              ~unit_m:(Export.unit_mm scene.unit *. 0.001)
              ~n:(List.length scene.parts) ~ways:!drop_ways in
          w.Fall.clip <- !clip_index;
          List.iter (fun (name, p) ->
            if shown name then begin
              let p = settle_part p in
              let mesh = match p.mesh with
                | Some m -> m | None -> Mesh.empty in
              let line =
                let rec rpos i = function
                  | [] -> None
                  | x :: rest ->
                      (match rpos (i + 1) rest with
                       | Some _ as r -> r
                       | None ->
                           if group_named x name then Some i
                           else None) in
                rpos 0 !drop_names in
              Fall.add w name mesh line
            end) scene.parts;
          List.iter (fun x ->
            if not (List.exists (fun (name, _) ->
                      shown name && group_named x name)
                      scene.parts)
               || List.length w.Fall.who > 1000 then
              failwith (Printf.sprintf
                "drop: no part, as it is at the end and shown, is '%s', or more than 1000 fall"
                x)) !drop_names;
          Fall.run w end_t;
          scene.log <- scene.log @
            [Printf.sprintf "drop: %s after %.2f s"
               (if w.Fall.rest then "at rest" else "still moving")
               (Fall.time w)];
          drop_world := Some (digest, !clip_index, w);
          w in
    List.iteri (fun k name ->
      match List.find_opt (fun (n, _) -> n = name) scene.parts with
      | None -> ()
      | Some (_, p) ->
          let p = settle_part p in
          (* Its node turns about its middle, so that it goes
             straight from key to key. *)
          let p = if p.pivot_mode = "" then
              let mid = Fall.middle world k in
              { p with pivot = (mid.Math.x, mid.Math.y, mid.Math.z);
                       pivot_mode = "point" }
            else p in
          let m = Fall.moved world k
              (if film then f /. fps else end_t) in
          let p = turn_part p m in
          scene.parts <- List.map (fun (n, q) ->
            if n = name then (n, p) else (n, q)) scene.parts;
          scene.placements <- List.map2 (fun (n, _) pl ->
            if n = name then
              (match pl with
               | Some c ->
                   Some { c with g_mat = mat_mul m c.g_mat }
               | None -> None)
            else pl) scene.parts scene.placements)
      world.Fall.who
  end


(* vector2d (Flash-like) inside the plugin: scene is a
   Vector2d.symbol; export/render go through the plugin paths
   (Export.png/gif/y4m, SVG text), not standalone PIL. *)
let vector2d_export (sym : Vector2d.symbol) ~out_dir ~prefix =
  (try Unix.mkdir out_dir 0o755 with Unix.Unix_error _ -> ());
  let frames_dir = Filename.concat out_dir (prefix ^ "_frames") in
  (try Unix.mkdir frames_dir 0o755 with Unix.Unix_error _ -> ());
  let write path data =
    let oc = open_out_bin path in output_string oc data; close_out oc in
  for f = 0 to sym.Vector2d.duration - 1 do
    write (Filename.concat frames_dir
             (Printf.sprintf "frame_%03d.svg" f))
      (Vector2d.frame_svg sym f)
  done;
  let anim = Filename.concat out_dir (prefix ^ "_animated.svg") in
  write anim (Vector2d.animated_svg sym);
  let poster = Filename.concat out_dir (prefix ^ "_poster.png") in
  let mid = Vector2d.rasterise sym (sym.Vector2d.duration / 2) in
  write poster (Export.png 640 360 3 (Bytes.to_string mid));
  let gif = Filename.concat out_dir (prefix ^ "_demo.gif") in
  let oc = open_out_bin gif in
  for f = 0 to sym.Vector2d.duration - 1 do
    let img = Vector2d.rasterise sym f in
    output_string oc (Export.gif 640 360 sym.Vector2d.fps
                        (Bytes.to_string img) f);
    if f + 1 = sym.Vector2d.duration then output_string oc "\x3b"
  done;
  close_out oc;
  let y4m = Filename.concat out_dir (prefix ^ "_demo.y4m") in
  let oc = open_out_bin y4m in
  for f = 0 to sym.Vector2d.duration - 1 do
    let img = Vector2d.rasterise sym f in
    output_string oc (Export.y4m 640 360 sym.Vector2d.fps
                        (Bytes.to_string img) (f = 0))
  done;
  close_out oc;
  [frames_dir; anim; poster; gif; y4m]
(* script colour value -> linear vec (sRGB vec / #rrggbb) *)
let color_value v default = match v with
  | VVec c -> lin_color c
  | VStr str -> (match hex_color str with Some c -> c | None -> default)
  | VNum x -> lin_color (x, x, x)
  | _ -> default
let kwcolor args k default = color_value (kw args k VNone) default
let v3_of_vec (x,y,z) = Math.v3 x y z

let rec show_value = function
  | VNum x -> Printf.sprintf "%g" x
  | VStr s -> s
  | VVec (x,y,z) -> Printf.sprintf "[%g, %g, %g]" x y z
  | VList l -> "[" ^ String.concat ", "
      (List.map (fun (x,y,z) -> Printf.sprintf "[%g, %g, %g]" x y z) l) ^ "]"
  | VItems l -> "[" ^ String.concat ", " (List.map show_value l) ^ "]"
  | VPart _ -> "mesh"
  | VRig _ -> "skeleton"
  | VNone -> "none"

let rec arith op a b : value =
  match a, b with
  | VPart p, VPart q ->
      let p = settle_part p and q = settle_part q in
      let cop = match op with
        | '+' -> Csg.Union | '-' -> Csg.Subtract
        | '*' -> Csg.Intersect
        | _ -> failwith "cannot apply operator to meshes" in
      let p = match p.mesh, q.mesh with
        | Some m, Some qm when op = '+' && (p.thin || q.thin) ->
          let base = Array.length m.Mesh.verts in
          let r = { Mesh.verts = Array.append m.Mesh.verts qm.Mesh.verts;
                    Mesh.faces = m.Mesh.faces @ List.map
                      (List.map (fun i -> i + base)) qm.Mesh.faces } in
          let soup = match soup_of_part p, soup_of_part q with
            | Some a, Some b -> Some (Array.append a b)
            | Some a, None -> Some a
            | None, Some b -> Some b
            | None, None -> None in
          { p with mesh = Some r; thin = p.thin || q.thin;
                   uv = None;
                   uv_soup = (match soup with
                     | Some s0 -> Some (r, s0) | None -> None) }
        | Some m, Some qm ->
          let (r, soup) = Csg.boolean_uv (m, soup_of_part p)
                            (qm, soup_of_part q) cop in
          part_with_mesh_soup p r soup
        | _ -> { p with mesh = None } in
      (match op with
       | '+' -> VPart { p with sdf = sd_union p.sdf q.sdf }
       | '-' -> VPart { p with sdf = sd_cut p.sdf q.sdf }
       | '*' -> VPart { p with sdf = sd_inter p.sdf q.sdf }
       | _ -> failwith "cannot apply operator to meshes")
  | VItems l, VPart q ->
      let q = settle_part q in
      VItems (List.map (fun v -> arith op v (VPart q)) l)
  | VPart p, VItems l
    when List.for_all (function VPart _ -> true | _ -> false) l ->
      (* a part cut by a list of tools is cut by all of them *)
      List.fold_left (fun acc v -> arith op acc v) (VPart p) l
  | VPart p, VItems l ->
      let p = settle_part p in
      VItems (List.map (fun v -> arith op (VPart p) v) l)
  | VNum x, VNum y ->
      VNum (match op with
        | '+' -> x+.y | '-' -> x-.y | '*' -> x*.y
        | '/' -> if y = 0. then failwith "division by zero" else x/.y
        | '%' -> if y = 0. then failwith "modulo by zero"
                 else mod_float x y
        | '^' -> x ** y
        | _ -> failwith "bad operator")
  | VVec (x,y,z), VVec (a,b,c) when op = '+' ->
      (* upstream tuples are lists: + concatenates *)
      VItems [VNum x; VNum y; VNum z; VNum a; VNum b; VNum c]
  | VVec (x,y,z), VNum k when op = '*' || op = '/' ->
      let f = if op = '*' then (fun v -> v*.k) else (fun v -> v/.k) in
      VVec (f x, f y, f z)
  | VList l, VNum k when op = '*' || op = '/' ->
      let f = if op = '*' then (fun v -> v*.k) else (fun v -> v/.k) in
      VList (List.map (fun (x,y,z) -> (f x, f y, f z)) l)
  | VItems l, VNum k when op = '*' || op = '/' ->
      VItems (List.map (function
        | VNum v -> VNum (if op = '*' then v*.k else v/.k)
        | _ -> failwith "vector arithmetic needs numbers") l)
  | VStr a, b when op = '+' -> VStr (a ^ show_value b)
  | a, VStr b when op = '+' -> VStr (show_value a ^ b)
  | VPart p, VPart q when op = '-' -> VPart { p with sdf = sd_cut p.sdf q.sdf }
  | VPart p, VPart q when op = '+' -> VPart { p with sdf = sd_union p.sdf q.sdf }
  | VPart p, VPart q when op = '*' -> VPart { p with sdf = sd_inter p.sdf q.sdf }
  | VList a, VList b when op = '+' -> VList (a @ b)
  | VItems a, VItems b when op = '+' -> VItems (a @ b)
  | VList a, VItems b when op = '+' ->
      VItems (List.map (fun v -> VVec v) a @ b)
  | VItems a, VList b when op = '+' ->
      VItems (a @ List.map (fun v -> VVec v) b)
  | VStr a, VStr b when op = '+' -> VStr (a ^ b)
  | _ ->
      let tn = function VNum _ -> "number" | VStr _ -> "string"
        | VVec _ -> "list" | VList _ -> "list" | VItems _ -> "list"
        | VPart _ -> "mesh" | VRig _ -> "skeleton" | VNone -> "none" in
      failwith (Printf.sprintf "cannot apply '%c' to a %s and a %s"
                  op (tn a) (tn b))

(* ---- argument validation, upstream Args::unknown + typed getters ----
   Signature table for the core surface: positional (name, kind) and the
   keyword names each call asks for. Calls not in the table (rig/anim
   long tail) keep the existing dispatch behaviour. *)
type arg_kind = ANum | AStr | AVec | APart | AAny
let kind_name = function
  | VNum _ -> "number" | VStr _ -> "string" | VVec _ | VList _ | VItems _ -> "list"
  | VPart _ -> "mesh" | VRig _ -> "skeleton" | VNone -> "none"
(* upstream Args::xyz / vec3 / to_v3: a list of 2..4 numbers
   (first three used, missing z is 0), a tuple, or three
   numbers with keywords winning their slot *)
let to_v3_list op name items =
  let n = List.length items in
  if n < 2 || n > 4 then
    failwith (Printf.sprintf
      "%s: %s: argument '%s' must be (x, y, z)"
      (pos_str !call_at) op name);
  let get i = match List.nth_opt items i with
    | Some (VNum x) -> x
    | Some _ | None when i >= n -> 0.
    | _ -> failwith (Printf.sprintf
        "%s: %s: argument '%s' must be (x, y, z)"
        (pos_str !call_at) op name) in
  (get 0, get 1, get 2)
let xyz_of op (n1, n2, n3) dflt args kwargs =
  let bad_vec () = failwith (Printf.sprintf
    "%s: %s: argument '%s' must be (x, y, z)"
    (pos_str !call_at) op n1) in
  let num_slot name v = match v with
    | VNum x -> x
    | _ -> failwith (Printf.sprintf
        "%s: %s: argument '%s' must be a number, got a %s"
        (pos_str !call_at) op name (kind_name v)) in
  let kw_num name d = match List.assoc_opt name kwargs with
    | Some v -> num_slot name v | None -> d in
  match List.assoc_opt n1 kwargs with
  | Some (VVec t) -> t
  | Some (VItems items) -> to_v3_list op n1 items
  | Some (VList _) -> bad_vec ()
  | Some v -> (num_slot n1 v, kw_num n2 dflt, kw_num n3 dflt)
  | None -> (match args with
      | [VVec t] -> t
      | [VItems items] -> to_v3_list op n1 items
      | [VList _] -> bad_vec ()
      | _ ->
          let slot i name =
            match List.nth_opt args i with
            | Some v -> num_slot name v
            | None -> kw_num name dflt in
          (slot 0 n1, slot 1 n2, slot 2 n3))

let kind_ok k v = match k, v with
  | AAny, _ -> true
  | ANum, VNum _ -> true
  | ANum, VStr ("true" | "false" | "True" | "False") -> true
  | AStr, VStr _ -> true
  | AVec, (VVec _ | VList _) -> true
  | APart, (VPart _ | VItems _) -> true
  | _ -> false
let kind_want = function
  | ANum -> "a number" | AStr -> "a string" | AVec -> "(x, y, z)"
  | APart -> "a mesh" | AAny -> "a value"
let shape_kw = ["rot"; "z0"; "at"]
let mat_kw = ["name"; "color"; "color2"; "metallic"; "metal"; "roughness";
  "rough"; "transmission"; "ior"; "depth"; "clearcoat"; "clearcoat_tex";
  "sheen"; "emissive"; "emission"; "emission_strength"; "alpha"; "opacity";
  "shader"; "scale"; "bump"; "bump_tex"; "rough_tex"; "normal_tex";
  "texture"; "tscale"; "uv"; "round"; "wear"; "dirt"; "grime"; "aniso";
  "brush"; "rough_var"; "edge"; "plank"; "vary"; "bay"; "lit"; "snow";
  "subsurface"; "sss_radius"; "sss_color"; "preset"]
let signatures : (string * (string * arg_kind) list * string list) list =
  let n x = (x, ANum) and a x = (x, AAny) and s x = (x, AStr)
  and v x = (x, AVec) and p x = (x, APart) in
  [ ("box", [n "sx"; n "sy"; n "sz"], shape_kw @ ["sx"; "sy"; "sz"; "width"; "depth"; "height"]);
    ("cyl", [n "r"; n "h"; n "segs"], shape_kw @ ["axis"; "segs"; "d"; "diameter"; "r"; "h"; "radius"; "segments"]);
    ("cone", [n "r0"; n "r1"; n "h"; n "segs"], shape_kw @ ["axis"; "segs"; "d"; "diameter"; "segments"; "height"; "r0"; "r1"; "h"]);
    ("sphere", [n "r"; n "segs"], shape_kw @ ["segs"; "rings"; "d"; "diameter"; "radius"; "segments"]);
    ("icosphere", [n "r"; n "subdiv"], shape_kw @ ["seed"]);
    ("torus", [n "R"; n "r"; n "segs"], shape_kw @ ["axis"; "segs"; "rings"; "segments"; "major"; "minor"; "radius"]);
    ("pipe", [n "ro"; n "ri"; n "h"; n "segs"], shape_kw @ ["axis"; "segs"; "d"; "diameter"; "ro"; "ri"; "h"; "r"; "segments"]);
    ("polygon", [n "n"; n "r"; n "h"], shape_kw @ ["axis"; "segs"; "d"; "diameter"]);
    ("plane", [n "sx"; n "sy"], shape_kw @ ["t"]);
    ("mesh", [a "vertices"; a "faces"; a "uvs"], shape_kw @ ["vertices"; "faces"; "uvs"]);
    ("flip", [], []);
    ("drop", [a "parts"],
     ["parts"; "speed"; "spin"; "bounce"; "friction";
      "gravity"; "density"; "mass"; "floor"]);
    ("extrude2d", [a "profile"; n "z0"; n "z1"], shape_kw @ ["holes"; "h"]);
    ("revolve", [a "profile"; n "segs"], shape_kw @ ["segs"; "segments"; "smooth"]);
    ("tube", [a "pts"; a "r"], shape_kw @ ["r"; "segs"; "segments"; "closed"; "cap"; "scales"; "radius"; "d"; "diameter"; "scale"; "scale_end"; "taper"]);
    ("arc_tube", [v "center"; n "rx"; n "rz"; n "start"; n "end"; n "r"],
     shape_kw @ ["r"; "segs"; "center"; "rx"; "rz"; "start"; "end"]);
    ("sweep", [a "profile"; a "path"], shape_kw @ ["closed"; "scale"; "scales"; "scale_end"; "twist"; "segs"; "cap"; "up"]);
    ("loft", [a "rings"], shape_kw @ ["closed"; "segs"; "segments"; "t"; "align"; "thickness"; "wall"]);
    ("sheet", [a "rows"], shape_kw @ ["rows"; "grid"; "points"; "pts"; "t"; "thickness"; "wall"; "wrap_u"; "wrap_v"; "closed"]);
    ("terrain", [n "sx"; n "sy"; n "height"],
     shape_kw @ ["res"; "seed"; "octaves"; "ridged"; "falloff"; "scale"; "flat"]);
    ("text3d", [s "text"; n "size"; n "depth"],
     shape_kw @ ["h"; "d"; "t"; "lang"]);
    ("gear", [n "teeth"; n "module"; n "h"; n "pressure_angle"; n "bore"],
     shape_kw @ ["m"; "pa"; "height"]);
    ("thread", [n "r_minor"; n "r_major"; n "pitch"; n "turns"; n "segs"],
     shape_kw @ ["r_major"; "r_minor"; "pitch"; "turns";
      "r_maj"; "r_out"; "r1"; "r_min"; "r_in"; "r0"; "r"; "p"; "n"; "segs";
      "segments"]);
    ("helix", [n "r_minor"; n "r_major"; n "pitch"; n "turns"; n "segs"],
     shape_kw @ ["r_major"; "r_minor"; "pitch"; "turns";
      "r_maj"; "r_out"; "r1"; "r_min"; "r_in"; "r0"; "r"; "p"; "n"; "segs";
      "segments"; "wire"]);
    ("rect2d", [n "w"; n "h"], ["w"; "h"; "width"; "at"; "r"; "segs"; "rot"]);
    ("circle2d", [n "r"], ["at"; "segs"; "d"; "diameter"]);
    ("arch2d", [n "half_w"; n "spring"; n "top"],
     ["half_w"; "spring"; "top"; "segs"; "at"]);
    ("ellipse2d", [n "rx"; n "ry"], ["at"; "segs"]);
    ("slot2d", [n "length"; n "width"], ["at"; "segs"]);
    ("regpoly2d", [n "n"; n "r"], ["at"; "segs"; "d"; "diameter"; "rot"]);
    ("fillet2d", [a "points"; n "r"], ["segs"]);
    ("chamfer2d", [a "points"; n "d"], ["segs"]);
    ("offset2d", [a "points"; n "d"], ["join"; "segs"]);
    ("union2d", [a "a"; a "b"], []); ("cut2d", [a "a"; a "b"], []);
    ("intersect2d", [a "a"; a "b"], []);
    (* pipe ops: positional excludes the part before | *)
    ("add", [p "b"], ["at"]); ("cut", [p "b"], ["at"]);
    ("intersect", [p "b"], ["at"]); ("inter", [p "b"], ["at"]);

    ("move", [a "x"; n "y"; n "z"], ["x"; "y"; "z"]);
    ("rot", [a "rx"; n "ry"; n "rz"], ["origin"; "rx"; "ry"; "rz"]);
    ("scale", [a "sx"; n "sy"; n "sz"], ["sx"; "sy"; "sz"]);
    ("mirror", [s "axis"], ["axis"]);
    ("array", [n "n"; a "off"], ["n"; "off"; "count"; "step"]);
    ("radial", [a "part"; n "n"], ["r"; "axis"; "n"; "count"]);
    ("align", [s "axis"; s "mode"; n "val"], ["axis"; "mode"; "val"]);
    ("on", [a "base"], ["base"; "at"]);
    ("align_z0", [n "z"], ["z"]);
    ("bevel", [a "edges"; n "w"; n "segs"], ["edges"; "w"; "segs"]);
    ("fillet", [a "edges"; n "w"; n "segs"], ["edges"; "w"; "segs"]);
    ("shell", [n "t"; n "open_top"], ["t"; "open_top"; "thickness"; "wall"]);
    ("offset", [n "t"], ["t"]);
    ("solidify", [n "t"; n "offset"; n "open_top"],
     ["t"; "offset"; "open_top"; "thickness"; "wall"]);
    ("subsurf", [n "levels"], ["levels"; "level"; "crease"]);
    ("smooth", [n "angle"], ["angle"]);
    ("flat", [], []);
    ("mat", [a "part"; s "name"], mat_kw);
    ("color", [a "r"; n "g"; n "b"; n "a"], ["r"; "g"; "b"; "a"; "color"]);
    ("inset", [a "sel"; n "amt"; n "depth"], ["sel"; "amt"; "depth"; "amount"]);
    ("unwrap", [n "angle"; n "margin"], ["angle"; "margin"]);
    ("decimate", [n "ratio"], ["ratio"; "keep"; "faces"; "target_faces"]);
    ("lod", [n "ratio"], ["ratio"; "keep"; "faces"; "target_faces"]);
    ("repair", [], ["tol"; "fill"; "wind"; "weld_tol"]);
    ("bisect", [v "normal"; n "offset"; n "clear_inner"],
     ["normal"; "offset"; "clear_inner"]);
    ("pivot", [a "at"], ["at"]);
    ("smooth_add", [p "b"; n "r"], ["r"; "k"; "voxel_size"; "size"; "at"]);
    ("smooth_cut", [p "b"; n "r"], ["r"; "k"; "voxel_size"; "size"; "at"]);
    ("smooth_intersect", [p "b"; n "r"], ["r"; "k"; "voxel_size"; "size"; "at"]);
    ("deform", [s "kind"; a "axis"; n "angle"], ["kind"; "mode"; "angle"; "factor"; "axis";
      "dir"; "amount"; "amp"; "scale"; "seed"; "path"; "corners";
      "pts"; "points"; "subdivs"; "octaves"]);
    ("wrinkle", [s "kind"], ["kind"; "amp"; "amount"; "freq";
      "seed"; "subdivs"]);
    ("fur", [n "length"; n "density"; n "thick"; n "lift";
      n "clump"; n "curl"; n "jitter"; n "export"],
     ["length"; "density"; "thick"; "thickness"; "lift";
      "clump"; "curl"; "jitter"; "export"; "lie"; "color"; "tip"]);
    ("remesh", [n "size"], ["size"; "voxel_size"; "max_genus"]);
    ("clay", [s "shape"], shape_kw @ ["shape"; "size"; "r"; "cell"; "at"]);
    ("sculpt", [s "brush"],
     ["brush"; "at"; "to"; "r"; "radius"; "strength"; "blend"; "cell";
      "mirror"]);
    ("carve", [s "tool"],
     ["tool"; "at"; "a"; "b"; "normal"; "dir"; "width"; "length";
      "depth"; "r"; "radius"; "soft"; "cell"; "strength"; "mirror"]);
    ("gaussian", [], ["spacing"; "opacity"]);
    ("gaussian_save", [s "path"], ["path"]);
    ("gaussian_preview", [s "path"],
     ["path"; "mode"; "size"; "w"; "h"; "threads"; "tol"]);
    ("gaussian_lowpoly", [], ["cell"; "iso"]);
    ("gaussian_follow", [], []);
    ("gaussian_optimize", [s "path"],
     ["path"; "rounds"; "lr"; "threads"]);
    ("load_gaussian", [s "path"], ["path"]);
    ("isphere", [n "r"], ["r"; "at"; "cell"]);
    ("ibox", [a "size"], ["size"; "at"; "cell"]);
    ("icapsule", [a "a"; a "b"; n "r"], ["a"; "b"; "r"; "cell"]);
    ("iellipsoid", [a "size"], ["size"; "at"; "cell"]);
    ("smin", [p "b"; n "k"], ["k"; "cell"; "form"; "k_rel"]);
    ("smax", [p "b"; n "k"], ["k"; "cell"; "form"; "k_rel"]);
    ("fit_params", [s "path"],
     ["path"; "spheres"; "ellipsoids"; "capsules"; "boxes";
      "landmarks"; "k"; "iters"; "cell"]);
    ("csg_fit", [s "path"],
     ["path"; "cell"; "spheres"; "min_radius"; "mesh_cell"]);
    ("multiview", [s "path"], ["path"; "steps"; "align"; "shade"]);
    ("mv_score", [s "path"],
     ["path"; "shade"; "regions"; "heatmap"; "overlay";
      "landmarks"; "shared"; "composite"]);
    ("mv_align", [s "path"], ["path"]);
    ("morph", [], ["dir"; "weights"; "scale"; "at"]);
    ("face", [], ["head_w"; "head_h"; "head_d"; "eye_spacing";
      "eye_w"; "eye_h"; "eye_depth"; "eye_z"; "brow_h";
      "nose_len"; "nose_h"; "nose_w"; "mouth_w"; "mouth_arc";
      "mouth_depth"; "mouth_z"; "ear_h"; "ear_w"; "ear_z";
      "cheek_w"; "chin_h"; "hair_h"; "neck_r"; "at"; "k";
      "cell"]);
    ("mpfb_face", [], ["scale"; "at"; "preset"; "eyes"; "brows";
      "hair"; "teeth"; "tongue"; "cavity"; "mouth_open"; "pose";
      "jaw_open"; "gaze_yaw"; "gaze_pitch"; "lid_close";
      "units";
      "face"; "macro"; "expr"; "intensity"; "diffuse";
      "roughness"; "center"; "hairline"; "hair_density";
      "hair_noise"; "hair_subdiv"; "brow_width";
      "lash_length"]);
    ("mpfb_rig", [], ["path"; "scale"; "at"; "preset"; "eyes";
      "brows"; "hair"; "teeth"; "tongue"; "cavity";
      "mouth_open"; "jaw_open"; "gaze_yaw"; "gaze_pitch";
      "lid_close"; "hair_density"; "hair_noise";
      "hair_subdiv";
      "units"; "face"; "macro"; "expr"; "intensity"]);
    ("mpfb_catalog", [], ["path"]);
    ("mpfb_validate", [], []);
    ("save_character", [s "path"], ["path"; "preset"; "eyes";
      "brows"; "hair"; "teeth"; "tongue"; "cavity";
      "mouth_open"; "pose"; "jaw_open"; "gaze_yaw";
      "gaze_pitch"; "lid_close"; "units"; "face"; "macro";
      "expr";
      "intensity"; "diffuse"; "roughness"; "scale"; "at";
      "hairline"; "hair_density"; "hair_noise";
      "hair_subdiv"; "brow_width"; "lash_length"]);
    ("load_character", [s "path"], ["path"]);
    ("heightmap", [s "path"],
     ["path"; "amp"; "cell"; "neutral"; "projection"; "center";
      "scale"]);
    ("texture", [s "path"],
     ["path"; "normal"; "rough"; "bump"; "projection"; "center";
      "scale"; "roughness"; "subsurface"; "clearcoat"; "sss_radius";
      "sss_color"; "color"; "bump_strength"; "sss_map"]);
    ("group", [s "name"; a "parts"], ["name"; "pivot"; "tag"]);
    ("plant", [], ["at"; "height"; "leaves"; "leaf"; "spread";
      "seed"; "name"; "color"; "trunk"]);
    ("inst", [p "part"], ["part"; "at"; "rot"; "scale"; "name"; "_n"; "color";
      "roughness"; "metallic"; "vary"; "seed"]);
    ("units", [a "unit"], ["unit"]);
    ("del", [a "name"], ["name"; "tag"]);
    ("clearance", [p "a"; p "b"], ["a"; "b"]);
    ("swing_clear", [p "a"; p "b"],
     ["a"; "b"; "origin"; "axis"; "deg"; "steps"; "tol"; "angle"; "max_deg"]);
    ("slide_clear", [p "a"; p "b"],
     ["a"; "b"; "dir"; "dist"; "steps"; "tol"; "distance";
      "moving"; "obstacle"]);
    ("volume", [p "part"], ["part"]);
    ("bbox", [p "part"], ["part"]);
    ("section", [p "part"; n "z"], ["part"; "p"; "z"]);
    ("section_area", [p "part"; n "z"], ["part"; "z"]);
    ("section_loops", [p "part"; n "z"], ["part"; "z"]);
    ("grounded", [p "part"; n "z"; n "tol"], ["part"; "z"; "tol"]);
    ("connected", [p "part"; n "tol"], ["part"; "tol"]);
    ("size_x", [p "part"], ["part"]); ("size_y", [p "part"], ["part"]);
    ("size_z", [p "part"], ["part"]);
    ("light", [a "kind"], ["kind"; "at"; "dir"; "look"; "target"; "color";
      "power"; "energy"; "intensity"; "radius"; "angle"; "blend"; "size"]);
    ("sun", [v "dir"; n "strength"], ["dir"; "strength"; "angle"; "color"]);
    ("camera", [a "at"; a "look"], ["at"; "position"; "pos"; "look";
      "target"; "fov"; "aperture"; "focus"; "ortho"; "shift_y"]);
    ("world", [], ["top"; "horizon"; "bottom"; "color"; "strength"; "sun";
      "sun_strength"; "sun_color"; "sun_size"; "fog"; "fog_color";
      "fog_height"; "glow"; "glow_height"; "physical"; "hdri"; "rotation"]);
    ("skybox", [s "path"], ["path"; "rotation"; "strength"]);
    ("vector2d", [s "name"], ["out"; "prefix"]); ("gate", [], ["spec"; "ref"; "stage"]);
    ("render", [], ["size"; "spp"; "bounces"; "denoise"; "exposure";
      "ground"; "view"; "tonemap"; "studio"; "clamp"; "bloom"; "round";
      "lens"; "transparent"; "seed"; "threads"; "frames"; "fps";
      "shutter"; "color"; "roughness"; "shader"; "fast"; "res";
      "wire"; "hidden"; "wire_step"]);
    ("photo", [], ["size"; "spp"; "bounces"; "denoise"; "exposure";
      "ground"; "view"; "tonemap"; "studio"; "clamp"; "bloom"; "round";
      "lens"; "transparent"; "seed"; "threads"; "frames"; "fps"; "shutter"]);
    ("ground", [a "name"], mat_kw);
    ("snow", [n "amount"; n "size"], ["amount"; "size"; "wind"; "gust"; "fog"; "drift"]);
    ("rain", [n "amount"; n "size"], ["amount"; "size"; "wind"; "gust"; "fog"; "wet"; "drift"]);
    ("fog", [n "amount"; n "height"], ["amount"; "density"; "height"; "color"; "wind"; "gust"]);
    ("wind", [a "speed"], ["speed"; "dir"; "gust"]);
    ("sqrt", [n "x"], []); ("sin", [n "x"], []); ("cos", [n "x"], []);
    ("tan", [n "x"], []); ("asin", [n "x"], []); ("acos", [n "x"], []);
    ("atan", [n "x"], []); ("exp", [n "x"], []); ("log", [n "x"], []);
    ("abs", [n "x"], []); ("floor", [n "x"], []); ("ceil", [n "x"], []);
    ("round", [n "x"], []); ("radians", [n "x"], []);
    ("degrees", [n "x"], []); ("int", [a "x"], []); ("float", [a "x"], []);
    ("atan2", [n "y"; n "x"], []); ("pow", [n "x"; n "y"], []);
    ("clamp", [n "x"; n "lo"; n "hi"], []);
    ("lerp", [a "a"; a "b"; n "x"], []);
    ("rand", [n "i"; n "seed"], ["seed"]);
    ("len", [a "x"], []); ("str", [a "x"], []);
    ("spline", [a "pts"; n "n"], ["n"; "closed"]);
    ("resample", [a "pts"; n "n"], ["n"]);
    ("bezier", [a "pts"; n "n"], ["n"; "segs"; "segments"; "pts"; "points"]);
    ("nurbs", [a "pts"; n "degree"; n "segs"; a "weights"], ["pts"; "points"; "degree"; "deg"; "segs"; "segments"; "weights"]);
    ("bspline", [a "pts"; n "degree"; n "segs"; a "weights"], ["pts"; "points"; "degree"; "deg"; "segs"; "segments"; "weights"]);
    ("noise", [n "x"; n "y"; n "z"], ["seed"; "scale"]);
    ("keys", [n "t"; a "keys"], ["ease"; "loop"]);
    ("ease", [n "x"; a "kind"], ["kind"]);
  ]
let alias_of = function
  | "thickness" | "width" -> "thick" | "radius" -> "r"
  | "segments" | "sides" -> "segs" | "rotate" -> "rot"
  | "center" -> "at" | "height" | "len" | "length" -> "h"
  | "count" -> "n" | "major" -> "R" | "minor" -> "r"
  | "points" | "pts" -> "pts" | "r_out" | "outer" -> "ro"
  | "r_in" | "inner" -> "ri" | "r_bot" | "r_bottom" -> "r0"
  | "r_top" -> "r1" | "subdivisions" | "level" -> "subdiv"
  | "wall" -> "t" | "amount" -> "amt" | "target" -> "look"
  | "position" | "pos" -> "at" | "energy" | "intensity" -> "power"
  | "size" -> "voxel_size" | "tol" -> "weld_tol" | "amp" -> "amount"
  | "other" | "obstacle" -> "b" | "pivot" -> "origin"
  | "angle" | "max_deg" -> "deg" | "distance" -> "dist"
  | k -> k
let kw_kind name = match name with
  | "segs" | "rings" | "z0" | "spp" | "frames" | "fps" | "fov"
  | "aperture" | "focus" | "power" | "radius" | "angle" | "blend"
  | "strength" | "depth" | "bump" | "metallic"
  | "roughness" | "transmission" | "ior" | "clearcoat" | "sheen"
  | "alpha" | "emission" | "tol" | "steps" | "deg" | "dist"
  | "res" | "seed" | "height" | "falloff" | "ratio" | "margin"
  | "amt" | "amount" | "k" | "h" | "sx" | "sy" | "sz"
  | "density" | "length" | "thick" | "lift" | "clump" | "curl"
  | "jitter" | "vary" | "wear" | "dirt" | "grime" | "round"
  | "exposure" | "bounces" | "threads" | "shutter" | "lens"
  | "fog" | "fog_height" | "glow_height" | "physical" | "rotation"
  | "sun_strength" | "sun_size" | "subsurface" | "bay" | "lit" | "w"
  | "snow" | "rough_var" | "plank" | "aniso" | "offset" -> ANum
  | "axis" | "shader" | "texture" | "rough_tex" | "bump_tex"
  | "normal_tex" | "clearcoat_tex" | "hdri" | "name" | "kind"
  | "view" | "tonemap" | "join" | "brush" | "font" -> AStr
  | _ -> AAny
(* Precomputed signature lookup: validate_args runs on every
   call (tree_real makes ~720k), so no linear scan of the
   signature list and no rebuilding the valid-keyword list. *)
let signature_table :
    (string, (string * arg_kind) array * string list * string list)
    Hashtbl.t Lazy.t = lazy (
  let t = Hashtbl.create 256 in
  List.iter (fun (name, pos_specs, kw_names) ->
    let valid =
      let seen = ref [] in
      List.filter (fun k ->
        if List.mem k !seen then false
        else (seen := k :: !seen; true))
        (List.map fst pos_specs @ kw_names) in
    let valid_pipe =
      if List.mem "part" valid then valid else "part" :: valid in
    Hashtbl.replace t name
      (Array.of_list pos_specs, valid, valid_pipe)) signatures;
  t)
let validate_args ~pipe name (args, kwargs) =
  let name = match name with
    | "cube" -> "box" | "cylinder" -> "cyl" | "uvsphere" -> "sphere"
    | "tube_cyl" -> "pipe" | "lathe" -> "revolve"
    | "prism" ->
        (match args with VNum _ :: _ -> "polygon" | _ -> "extrude2d")
    | "ngon" -> "polygon" | "text" -> "text3d"
    | "translate" -> "move" | "rotate" -> "rot" | "chamfer" -> "bevel"
    | "hollow" -> "solidify" | "subdivide" -> "subsurf" | "union" -> "add"
    | "subtract" | "difference" -> "cut" | "material" -> "mat"
    | "instance" -> "inst" | "remove" -> "del" | "unit" -> "units"
    | "lamp" -> "light" | "sky" -> "world" | "settings" -> "render"
    | other -> other in
  if funcs_mem name then (args, kwargs)
  else if List.mem name ["add"; "cut"; "intersect"; "inter"] then begin
    (* upstream tools(): a step takes every tool argument
       (cut(b, c) = cut([b, c])), in call form with the base
       first as in pipe form; the signature table's single
       positional is the pipe form's first tool only *)
    List.iter (fun (k, v) ->
      if k <> "at" then
        failwith (Printf.sprintf
          "%s: %s: unknown keyword '%s' (valid: base at tool)"
          (pos_str !call_at) name k);
      match v with
      | VVec _ | VList _ | VItems _ -> ()
      | _ -> failwith (Printf.sprintf
               "%s: %s: at= must be (x,y,z) or a list of them"
               (pos_str !call_at) name)) kwargs;
    (args, kwargs)
  end
  else if name = "join" then begin
    (* upstream join takes no keywords at all *)
    List.iter (fun (k, _) ->
      failwith (Printf.sprintf
        "%s: join: unknown keyword '%s' (valid:)"
        (pos_str !call_at) k)) kwargs;
    (args, kwargs)
  end
  else if name = "mat" || name = "ground" then begin
    (* upstream Args::unknown over apply_material's asked
       list: keywords are looked up in a fixed order (color
       before shader only when a name is given), each lookup
       marks the first matching entry used -- aliases count
       for their canonical name -- and the first unused entry
       is the unknown keyword, with a closest() hint and the
       asked list when there is no hint (or it is short) *)
    let fail fmt = Printf.ksprintf (fun m ->
      failwith (Printf.sprintf "%s: %s" (pos_str !call_at) m)) fmt in
    let aliases = [("m", "metallic"); ("r", "roughness");
                   ("rough", "roughness"); ("opacity", "alpha");
                   ("a", "alpha");
                   ("emissive_strength", "emission_strength");
                   ("tag", "name"); ("p", "part")] in
    let canon k = match List.assoc_opt k aliases with
      | Some c -> c | None -> k in
    (* positional slots: mat part+name, ground name; in pipe
       form the part is before | and not in args *)
    let (npos_written, name_pos) =
      if name = "ground" then (List.length args, List.nth_opt args 0)
      else if pipe then (List.length args, List.nth_opt args 0)
      else (max 0 (List.length args - 1), List.nth_opt args 1) in
    if npos_written > 1 then
      fail "%s: takes 1 positional arguments, got %d; name the others"
        name npos_written;
    let name_kw = List.find_opt (fun (k, _) -> canon k = "name")
                    kwargs in
    if name_pos <> None && name_kw <> None then
      fail "%s: 'name' is given both by position and by keyword" name;
    let name_present =
      (match name_pos with Some (VStr _) -> true | _ -> false)
      || (match name_kw with Some (_, VStr _) -> true | _ -> false) in
    let rest = ["metallic"; "roughness"; "alpha"; "transmission";
      "ior"; "depth"; "clearcoat"; "sheen"; "emission_strength";
      "double_sided"; "emissive"; "emission"; "color2"; "scale";
      "bump"; "snow"; "lit"; "round"; "wear"; "dirt"; "aniso";
      "rough_var"; "brush"; "plank"; "grime"; "bay"; "vary";
      "edge"; "subsurface"; "sss_radius"; "sss_color"; "texture";
      "rough_tex"; "bump_tex"; "clearcoat_tex"; "normal_tex";
      "tscale"; "uv"] in
    let asked =
      (if name = "mat" then ["part"] else [])
      @ ["name"]
      @ (if name_present then ["color"; "shader"]
         else ["shader"; "color"])
      @ rest
      @ (if name = "mat" then ["faces"] else []) in
    let used = Array.make (List.length kwargs) false in
    List.iter (fun canonical ->
      let rec mark i = function
        | [] -> ()
        | (k, _) :: _ when canon k = canonical -> used.(i) <- true
        | _ :: tl -> mark (i + 1) tl in
      mark 0 kwargs) asked;
    List.iteri (fun i (k, v) ->
      if not used.(i) then begin
        let best = List.fold_left (fun (bd, bw) w ->
          let d = edits k w in
          if d < bd then (d, w) else (bd, bw))
          (max_int, "") asked in
        let hint = if fst best <= max (String.length k / 3) 1
                   then Printf.sprintf "; did you mean '%s'?"
                          (snd best)
                   else "" in
        let asked_str = " " ^ String.concat " " asked in
        let valid = if hint = "" || String.length asked_str < 99
                    then " (valid:" ^ asked_str ^ ")" else "" in
        fail "%s: unknown keyword '%s'%s%s" name k hint valid
      end;
      (* type checks under the canonical name, as upstream
         num() names the argument it asked for; word/colour
         arguments accept anything here and are read loosely
         by apply_material *)
      if List.mem (canon k)
           ["metallic"; "roughness"; "alpha"; "transmission";
            "ior"; "depth"; "clearcoat"; "sheen";
            "emission_strength"; "emission"; "scale"; "bump";
            "snow"; "lit"; "round"; "wear"; "dirt"; "aniso";
            "rough_var"; "plank"; "grime"; "bay"; "vary";
            "subsurface"; "tscale"]
         && not (kind_ok ANum v) then
        fail "%s: argument '%s' must be a number, got a %s"
          name (canon k) (kind_name v)) kwargs;
    (args, kwargs)
  end
  else match Hashtbl.find_opt (Lazy.force signature_table) name with
  | None -> (args, kwargs)
  | Some (pos_specs, valid_kw, valid_pipe) ->
      let fail fmt = Printf.ksprintf (fun m ->
        failwith (Printf.sprintf "%s: %s" (pos_str !call_at) m)) fmt in
      let (eff_args, part_first) =
        if not pipe
           && List.mem name ["bevel"; "fillet"; "smooth"; "flat";
                             "array"; "radial"; "mirror"; "align";
                             "on"; "align_z0"; "shell"; "solidify";
                             "hollow"; "offset"; "subsurf";
                             "subdivide"; "inset"; "unwrap";
                             "decimate"; "lod"; "repair"; "bisect";
                             "deform"; "wrinkle"; "fur"; "hair";
                             "remesh"; "follow"; "shader";
                             "sculpt"; "carve"; "clay";
                             "heightmap"; "texture";
                             "gaussian"; "gaussian_save";
                             "gaussian_preview"; "gaussian_lowpoly";
                             "gaussian_follow";
                             "gaussian_optimize";
                             "fillet2d"; "chamfer2d"; "offset2d";
                             "union2d"; "cut2d"; "intersect2d"]
        then match args with
          | (VPart _ | VItems _ | VList _) :: rest -> (rest, true)
          | _ -> (args, false)
        else (args, false) in
      let npos = Array.length pos_specs in
      let nargs = List.length eff_args in
      if nargs > npos then
        fail "%s: takes %d positional arguments, got %d; name the others"
          name npos nargs;
      List.iteri (fun i v ->
        let (pname, k) = pos_specs.(i) in
        if not (kind_ok k v) then
          fail "%s: argument '%s' must be %s, got a %s"
            name pname (kind_want k) (kind_name v)) eff_args;
      let valid = if pipe || part_first then valid_pipe
                  else valid_kw in
      List.iter (fun (k, v) ->
        let rec idx i =
          if i >= npos then 999
          else if fst pos_specs.(i) = k then i else idx (i+1) in
        if nargs > idx 0
        then fail "%s: '%s' is given both by position and by keyword" name k;
        if not (List.mem k valid)
           && not (List.mem (alias_of k) valid)
           && not (List.mem name ["bevel"; "fillet"]
                   && (k = "r" || k = "radius")) then begin
          let best = List.fold_left (fun (bd, bw) w ->
            let d = edits k w in
            if d < bd then (d, w) else (bd, bw))
            (max_int, "") valid in
          let hint = if fst best <= max (String.length k / 3) 1
                     then Printf.sprintf "; did you mean '%s'?"
                            (snd best)
                     else "" in
          fail "%s: unknown keyword '%s'%s (valid: %s)"
            name k hint (String.concat " " valid)
        end;
        let kk = kw_kind k in
        if kk <> AAny && not (kind_ok kk v) then
          if k = "axis" then
            fail "%s: axis must be x, y or z, not a %s (quote it if a variable has that name)"
              name (kind_name v)
          else
            fail "%s: argument '%s' must be %s, got a %s"
              name k (kind_want kk) (kind_name v);
        if k = "axis" then (match v with
          | VStr ("x" | "y" | "z" | "X" | "Y" | "Z" | "-x" | "-y" | "-z") -> ()
          | VStr _ ->
              fail "%s: axis must be x, y or z, not a string (quote it if a variable has that name)" name
          | _ -> ());
        if k = "segs" then (match v with
          | VNum x when not (Float.is_finite x) ->
              fail "%s: segs must be a finite number" name
          | _ -> ());
        if k = "at" then (match v with
          | VVec _ | VList _ | VItems _ -> ()
          | _ -> fail "%s: at= must be (x,y,z) or a list of them" name))
        kwargs;
      (args, kwargs)

(* Fused pipe transform chain: consecutive move/rot/scale pipe
   ops on a part (blade/leaf/forest instances in tree_real)
   apply as one record copy + one Eval_kernel.transform_chain
   over the verts, instead of a copy + kernel call + sdf wrap
   per op. Per-vertex formulas and tpos/trot/tscale updates run
   in chain order, bit-exact vs sequential apply_pipe. Only
   numeric shapes with no kwargs fuse; anything else takes the
   general path. *)
let fuseable_args op = function
  | ([VNum _; VNum _; VNum _], []) ->
      op = "move" || op = "rot" || op = "scale"
  | ([VNum _], []) -> op = "rot" || op = "scale"
  | ([VVec _], []) -> op = "move" || op = "scale"
  | _ -> false
(* Spec form: stride-4 float array, code/a/b/c per op
   (0 move xyz, 1 scale xyz, 4 scale k, 2 rot deg,
   3 rot gx gy gz).  The AST pipe path fills it directly
   from eval_num, with no args lists, VNum boxes or chain
   list per instance. *)
let apply_fused_spec (p0 : part) spec n : value =
  let p = settle_part p0 in
  let (px, py, pz) = p.tpos and (rx, ry, rz) = p.trot
  and (sx, sy, sz) = p.tscale in
  let px = ref px and py = ref py and pz = ref pz in
  let rx = ref rx and ry = ref ry and rz = ref rz in
  let sx = ref sx and sy = ref sy and sz = ref sz in
  let axes = ref p.axes in
  let moved = ref false and rotated = ref false
  and scaled = ref false in
  (* exact ops size: 7*len + Array.sub copy was an extra
     allocation per instance (blade/leaf) *)
  let ops_len = ref 0 in
  for i = 0 to n - 1 do
    ops_len := !ops_len + (match spec.(4 * i) with
                           | 2. -> 3 | 3. -> 7 | _ -> 4)
  done;
  let ops = Array.make !ops_len 0. in
  let at = ref 0 in
  let push x = ops.(!at) <- x; incr at in
  for i = 0 to n - 1 do
    let a = spec.(4 * i + 1) and b = spec.(4 * i + 2)
    and c = spec.(4 * i + 3) in
    match spec.(4 * i) with
    | 0. ->
        moved := true;
        px := !px +. a; py := !py +. b; pz := !pz +. c;
        push 0.; push a; push b; push c
    | 4. ->
        scaled := true;
        sx := !sx *. a; sy := !sy *. a; sz := !sz *. a;
        push 1.; push a; push a; push a
    | 1. ->
        scaled := true;
        sx := !sx *. a; sy := !sy *. b; sz := !sz *. c;
        push 1.; push a; push b; push c
    | 2. ->
        (* rot(deg): one number is rx (upstream xyz) *)
        rotated := true;
        let ang = a *. Float.pi /. 180. in
        rx := !rx +. a;
        axes := turn_axes !axes (a, 0., 0.);
        push 2.; push (scos ang); push (ssin ang)
    | _ ->
        rotated := true;
        let ax = a*.Float.pi/.180. and ay = b*.Float.pi/.180.
        and az = c*.Float.pi/.180. in
        let cax = scos ax and sax = ssin ax
        and cay = scos ay and say = ssin ay
        and caz = scos az and saz = ssin az in
        rx := !rx +. a; ry := !ry +. b; rz := !rz +. c;
        axes := turn_axes !axes (a, b, c);
        push 3.; push cax; push sax; push cay; push say;
        push caz; push saz
  done;
  (* One SDF closure over the ops array instead of a nested
     closure per op (90k instances): inverse transforms walk
     the chain backwards, scale factors then multiply in
     chain order -- same float ops/order as the nested form. *)
  let sdf0 = p.sdf in
  let sdf (x, y, z) =
    let x = ref x and y = ref y and z = ref z in
    let i = ref (Array.length ops) in
    while !i > 0 do
      (* find this op's start: codes are 0/1 (4 floats),
         2 (3 floats), 3 (7 floats); scan from the front
         is avoided by storing starts implicitly -- instead
         walk backwards using the code at candidate starts *)
      let starts = ref [] in
      let j = ref 0 in
      while !j < !i do
        starts := !j :: !starts;
        j := !j + (match ops.(!j) with
                   | 2. -> 3 | 3. -> 7 | _ -> 4)
      done;
      List.iter (fun st ->
        match ops.(st) with
        | 0. ->
            x := !x -. ops.(st + 1);
            y := !y -. ops.(st + 2);
            z := !z -. ops.(st + 3)
        | 1. ->
            x := !x /. ops.(st + 1);
            y := !y /. ops.(st + 2);
            z := !z /. ops.(st + 3)
        | 2. ->
            let c = ops.(st + 1) and s = ops.(st + 2) in
            let y' = c *. !y +. s *. !z in
            z := -.s *. !y +. c *. !z; y := y'
        | _ ->
            let cax = ops.(st + 1) and sax = ops.(st + 2)
            and cay = ops.(st + 3) and say = ops.(st + 4)
            and caz = ops.(st + 5) and saz = ops.(st + 6) in
            let x' = caz *. !x +. saz *. !y in
            y := -.saz *. !x +. caz *. !y; x := x';
            let x' = cay *. !x -. say *. !z in
            z := say *. !x +. cay *. !z; x := x';
            let y' = cax *. !y +. sax *. !z in
            z := -.sax *. !y +. cax *. !z; y := y')
        !starts;
      i := 0
    done;
    let d = ref (sdf0 (!x, !y, !z)) in
    let j = ref 0 in
    while !j < Array.length ops do
      (match ops.(!j) with
       | 1. ->
           d := min ops.(!j + 1)
                  (min ops.(!j + 2) ops.(!j + 3)) *. !d;
           j := !j + 4
       | 2. -> j := !j + 3
       | 3. -> j := !j + 7
       | _ -> j := !j + 4)
    done;
    !d in
  VPart { p with tpos = (if !moved then (!px, !py, !pz)
                         else p.tpos);
                 trot = (if !rotated then (!rx, !ry, !rz)
                         else p.trot);
                 tscale = (if !scaled then (!sx, !sy, !sz)
                           else p.tscale);
                 axes = !axes; sdf;
                 mesh = (match p.mesh with
                   | None -> None
                   | Some m -> Some { m with Mesh.verts =
                       Eval_kernel.transform_chain m.Mesh.verts
                         ops }) }
let apply_fused_transforms (p0 : part) chain : value =
  let n = List.length chain in
  let spec = Array.make (4 * n) 0. in
  let i = ref 0 in
  List.iter (fun (op, args) ->
    let slot code a b c =
      spec.(4 * !i) <- code; spec.(4 * !i + 1) <- a;
      spec.(4 * !i + 2) <- b; spec.(4 * !i + 3) <- c in
    (match op, args with
     | "move", ([VNum x; VNum y; VNum z], [])
     | "move", ([VVec (x,y,z)], []) -> slot 0. x y z
     | "scale", ([VNum k], []) -> slot 4. k 0. 0.
     | "scale", ([VVec (a,b,c)], [])
     | "scale", ([VNum a; VNum b; VNum c], []) -> slot 1. a b c
     | "rot", ([VNum deg], []) -> slot 2. deg 0. 0.
     | "rot", ([VNum a; VNum b; VNum c], []) -> slot 3. a b c
     | _ -> slot 0. 0. 0. 0.);
    incr i) chain;
  apply_fused_spec p0 spec n

(* The top-level "if" scan below depends only on the token
   stream and the start index; comprehensions and user calls
   reparse the same expression tens of thousands of times
   (tree_real grass), so memoise it. Cleared when run_script
   replaces the token stream. *)
let rec parse_expr () : value =
  (* lazy if-else: scan for top-level "if" before evaluating,
     so recursive defs terminate (limbs d>0 else []) *)
  let start = !pos in
  let if_pos =
    if !no_if then None
    else match Array.unsafe_get !if_scan start with
    | -1 -> None
    | ip when ip >= 0 -> Some ip
    | _ -> begin
      let depth = ref 0 and i = ref start and found = ref None in
      while !found = None && !toks.(!i) <> Eof
            && not (!depth = 0 && (match !toks.(!i) with
                      | Sym ('\n'|','|')'|']') -> true
                      | Id "for" -> true | _ -> false)) do
        (match !toks.(!i) with
         | Sym ('('|'[') -> incr depth
         | Sym (')'|']') -> decr depth
         | Id "if" when !depth = 0 -> found := Some !i
         | _ -> ());
        incr i
      done;
      Array.unsafe_set !if_scan start
        (match !found with Some ip -> ip | None -> -1);
      !found
    end in
  match if_pos with
  | None -> parse_cmp ()
  | Some ip ->
      pos := ip + 1;
      let cond = parse_cmp () in
      let else_at = here () in
      (match next () with
       | Id "else" ->
           let alt_start = !pos in
           (* scan alt end *)
           let depth = ref 0 and i = ref alt_start in
           while !toks.(!i) <> Eof
                 && not (!depth = 0 && (match !toks.(!i) with
                           | Sym ('\n'|','|')'|']') -> true | _ -> false)) do
             (match !toks.(!i) with
              | Sym ('('|'[') -> incr depth
              | Sym (')'|']') -> decr depth
              | _ -> ());
             incr i
           done;
           let end_pos = !i in
           (match cond with
            | VNum x when x <> 0. ->
                pos := start;
                no_if := true;
                let v = parse_cmp () in
                no_if := false;
                pos := end_pos; v
            | VNum _ ->
                pos := alt_start;
                let r = parse_expr () in
                pos := end_pos; r
            | _ -> failwith "if condition not number")
       | _ -> failwith (pos_str else_at ^ ": expected else"))

and parse_cmp () : value =
  if peek () = Id "not" then begin
    ignore (next ());
    match parse_cmp () with
    | VNum x -> VNum (if x = 0. then 1. else 0.)
    | VNone -> VNum 1.
    | _ -> VNum 0.
  end else
  let v = parse_pipe_expr () in
  match peek () with
  | Id "or" ->
      ignore (next ());
      let rhs = parse_cmp () in
      (match v, rhs with
       | VNum a, VNum b -> VNum (if a <> 0. || b <> 0. then 1. else 0.)
       | _ -> if v <> VNum 0. then v else rhs)
  | Id "and" ->
      ignore (next ());
      let rhs = parse_cmp () in
      (match v, rhs with
       | VNum a, VNum b -> VNum (if a <> 0. && b <> 0. then 1. else 0.)
       | _ -> rhs)
  | _ ->
  let v = v in
  let op =
    match peek () with
    | Sym '<' -> ignore (next ());
        if peek () = Sym '=' then (ignore (next ()); Some "<=") else Some "<"
    | Sym '>' -> ignore (next ());
        if peek () = Sym '=' then (ignore (next ()); Some ">=") else Some ">"
    | Sym '=' -> ignore (next ());
        if peek () = Sym '=' then (ignore (next ()); Some "==") else None
    | Sym '!' -> ignore (next ());
        if peek () = Sym '=' then (ignore (next ()); Some "!=") else None
    | _ -> None
  in
  let v = match op with
  | None -> v
  | Some op ->
      let rhs = parse_pipe_expr () in
      (match v, rhs with
       | VNum a, VNum b ->
           let eq =
             if !assert_approx
             then abs_float (a -. b)
                  <= 1e-9 *. max 1. (max (abs_float a) (abs_float b))
             else a = b in
           VNum (if (match op with
                     | "<" -> a < b | "<=" -> a <= b | ">" -> a > b
                     | ">=" -> a >= b | "==" -> eq | _ -> not eq)
                 then 1. else 0.)
       | VStr a, VStr b ->
           VNum (if (match op with "==" -> a = b | "!=" -> a <> b | _ -> false)
                 then 1. else 0.)
       | _ -> failwith "bad comparison") in
  match peek () with
  | Id "or" ->
      ignore (next ());
      let rhs = parse_cmp () in
      (match v, rhs with
       | VNum a, VNum b -> VNum (if a <> 0. || b <> 0. then 1. else 0.)
       | _ -> if v <> VNum 0. then v else rhs)
  | Id "and" ->
      ignore (next ());
      let rhs = parse_cmp () in
      (match v, rhs with
       | VNum a, VNum b -> VNum (if a <> 0. && b <> 0. then 1. else 0.)
       | _ -> rhs)
  | _ -> v

and parse_pipe_expr () : value =
  let v = parse_add () in
  if !no_pipe then v else
  let rec loop v =
    match peek () with
    | Sym '|' -> ignore (next ());
        let at = here () in
        (match next () with
         | Id op ->
             let args = if peek () = Sym '(' then parse_args ()
                        else ([], []) in
             call_at := at;
             let validate op args = match op, args with
               | ("move" | "rot"), ([VNum _; VNum _; VNum _], [])
               | "scale", ([VNum _], [])
               | "scale", ([VVec _], [])
               | "scale", ([VNum _; VNum _; VNum _], []) -> args
               | _ -> validate_args ~pipe:true op args in
             let args = validate op args in
             (match v with
              | VPart p0 when fuseable_args op args
                              && not (funcs_mem op) ->
                  (* collect a consecutive transform chain;
                     arg expressions still evaluate in order *)
                  let chain = ref [(op, args)] in
                  let pending = ref None in
                  let rec collect () =
                    ignore (peek ());
                    if !pos + 1 < !toks_len
                       && !toks.(!pos) = Sym '|'
                       && (match !toks.(!pos + 1) with
                           | Id ("move" | "rot" | "scale" as op2) ->
                               not (funcs_mem op2)
                           | _ -> false) then begin
                      ignore (next ());
                      let at2 = here () in
                      (match next () with
                       | Id op2 ->
                           let args2 =
                             if peek () = Sym '(' then parse_args ()
                             else ([], []) in
                           call_at := at2;
                           let args2 = validate op2 args2 in
                           if fuseable_args op2 args2 then begin
                             chain := (op2, args2) :: !chain;
                             collect ()
                           end else pending := Some (op2, args2)
                       | _ -> ())
                    end in
                  collect ();
                  let chain = List.rev !chain in
                  let v = if List.length chain >= 2
                          then apply_fused_transforms p0 chain
                          else apply_pipe op v args in
                  (match !pending with
                   | Some (op2, args2) ->
                       loop (apply_pipe op2 v args2)
                   | None -> loop v)
              | _ -> loop (apply_pipe op v args))
         | t -> failwith (Printf.sprintf
                   "%s: expected an operation after '|', found %s"
                   (pos_str (here ())) (tok_text t)))
    | _ -> v
  in loop v

and parse_add () : value =
  let rec loop v =
    match peek () with
    | Sym ('+' as op) | Sym ('-' as op) ->
        ignore (next ()); loop (arith op v (parse_mul ()))
    | _ -> v
  in loop (parse_mul ())

and parse_pow () : value =
  (* upstream OP_POW: binds tighter than * /, right-associative,
     and a leading - applies after it (-2 ** 2 = -4) *)
  match peek () with
  | Sym '-' -> ignore (next ());
      (match parse_pow () with
       | VNum x -> VNum (-.x)
       | VVec (x,y,z) -> VVec (-.x,-.y,-.z)
       | VStr ("x" | "y" | "z" as a) -> VStr ("-" ^ a)
       | _ -> failwith "bad unary -")
  | _ ->
      let v = parse_unary () in
      (match peek () with
       | Sym '*' when !pos + 1 < Array.length !toks
                      && !toks.(!pos + 1) = Sym '*' ->
           ignore (next ()); ignore (next ());
           arith '^' v (parse_pow ())
       | _ -> v)
and parse_mul () : value =
  let rec loop v =
    match peek () with
    | Sym ('*' as op) ->
        ignore (next ());
        loop (arith op v (parse_pow ()))
    | Sym ('/' as op) ->
        ignore (next ());
        (match peek () with
         | Sym '/' -> ignore (next ());
             (match v, parse_pow () with
              | VItems l, VPart q ->
      VItems (List.map (fun v -> arith op v (VPart q)) l)
  | VPart p, VItems l ->
      VItems (List.map (fun v -> arith op (VPart p) v) l)
  | VNum x, VNum y ->
                  if y = 0. then failwith "division by zero"
                  else loop (VNum (floor (x/.y)))
              | _ -> failwith "bad // operands")
         | _ -> loop (arith op v (parse_pow ())))
    | Sym ('%' as op) ->
        ignore (next ()); loop (arith op v (parse_pow ()))
    | _ -> v
  in loop (parse_pow ())

and parse_unary () : value =
  match peek () with
  | Sym '-' -> ignore (next ());
      (match parse_unary () with
       | VNum x -> VNum (-.x)
       | VVec (x,y,z) -> VVec (-.x,-.y,-.z)
       | VStr ("x" | "y" | "z" as a) -> VStr ("-" ^ a)
       | _ -> failwith "bad unary -")
  | _ ->
      let v = parse_primary () in
      let rec loop v =
        match peek () with
        | Sym '[' ->
            ignore (next ());
            let lo_v = if peek () = Sym ':' then 0.
                       else (match parse_expr () with
                             | VNum x -> x
                             | _ -> failwith
                                      "cannot index a list with that") in
            if peek () = Sym ':' then begin
              ignore (next ());
              let hi_v = if peek () = Sym ']' then Float.max_float
                         else num (parse_expr ()) in
              expect_sym ']';
              let slice l =
                let n = float_of_int (List.length l) in
                let clamp_end e =
                  let e = if e < 0. then e +. n else e in
                  int_of_float (max 0. (min n e)) in
                let i0 = clamp_end lo_v and i1 = clamp_end hi_v in
                List.filteri (fun i _ -> i >= i0 && i < i1) l in
              loop (match v with
                | VItems l -> VItems (slice l)
                | VList l -> VList (slice l)
                | VVec (x, y, z) ->
                    VItems (slice [VNum x; VNum y; VNum z])
                | _ -> failwith "cannot index that value")
            end else begin
            expect_sym ']';
            let i = int_of_float lo_v in
            let nth l =
              let len = List.length l in
              let j = if i < 0 then len + i else i in
              if j < 0 || j >= len then
                failwith (Printf.sprintf
                            "index %d out of range (length %d)" i len)
              else List.nth l j in
            loop (match v with
              | VVec (x,y,z) -> VNum (nth [x;y;z])
              | VList l -> VVec (nth l)
              | VItems l -> nth l
              | VStr str ->
                  let len = String.length str in
                  let j = if i < 0 then len + i else i in
                  if j < 0 || j >= len then
                    failwith (Printf.sprintf
                                "index %d out of range (length %d)" i len)
                  else VStr (String.make 1 str.[j])
              | _ -> failwith "cannot index that value")
            end
        | _ -> v
      in loop v

and parse_args () : value list * (string * value) list =
  expect_sym '(';
  let saved_no_if = !no_if in no_if := false;
  let saved_no_pipe = !no_pipe in no_pipe := false;
  let pos_args = ref [] and kw_args = ref [] in
  let rec loop () =
    match peek () with
    | Sym ')' -> ignore (next ())
    | Sym ',' -> ignore (next ()); loop ()
    | Id "assert" ->
        ignore (next ());
        ignore (parse_expr ());
        (match peek () with
         | Sym ',' -> ignore (next ()); ignore (parse_expr ())
         | _ -> ())
    | Id name ->
        let save = !pos in ignore (next ());
        (match peek () with
         | Sym '=' -> ignore (next ()); kw_args := (name, parse_expr ()) :: !kw_args
         | _ -> pos := save; pos_args := parse_expr () :: !pos_args;
               (match peek () with
                | Sym (',' | ')') -> ()
                | t -> failwith (Printf.sprintf
                          "%s: expected ',' or ')' in call, found %s%s"
                          (pos_str (here ())) (tok_text t)
                          (dot_hint t))));
        loop ()
    | _ -> pos_args := parse_expr () :: !pos_args;
           (match peek () with
            | Sym (',' | ')') -> ()
            | t -> failwith (Printf.sprintf
                      "%s: expected ',' or ')' in call, found %s%s"
                      (pos_str (here ())) (tok_text t) (dot_hint t)));
           loop ()
  in loop (); no_if := saved_no_if; no_pipe := saved_no_pipe;
  (List.rev !pos_args, List.rev !kw_args)

and parse_primary () : value =
  match next () with
  | Num x -> VNum x
  | Str s -> VStr s
  | Sym '(' ->
      let saved_no_if = !no_if in no_if := false;
      let saved_no_pipe = !no_pipe in no_pipe := false;
      let a = parse_expr () in
      no_if := saved_no_if; no_pipe := saved_no_pipe;
      (match peek () with
       | Sym ',' ->
           let items = ref [a] in
           while peek () = Sym ',' do
             ignore (next ());
             if peek () <> Sym ')' then items := parse_expr () :: !items
           done;
           expect_sym ')';
           (match List.rev !items with
            | [VNum x; VNum y] -> VVec (x, y, 0.)
            | [VNum x; VNum y; VNum z] -> VVec (x, y, z)
            | l -> VItems l)
       | _ -> expect_sym ')'; a)
  | Sym '[' ->
      let saved_no_pipe = !no_pipe in no_pipe := false;
      let bracket_result =
      if peek () = Sym ']' then (ignore (next ()); VItems [])
      else begin
        let expr_start = !pos in
        let comp_line = fst (here ()) in
        (* scan for top-level "for" without evaluating the expr;
           memoised per token index (comprehensions inside defs
           re-execute per call) *)
        let for_pos =
          match Array.unsafe_get !comp_scan expr_start with
          | -1 -> None
          | fp when fp >= 0 -> Some fp
          | _ ->
              let depth = ref 0 and i = ref expr_start
              and found = ref (-1) in
              while !found < 0 && !toks.(!i) <> Eof
                    && not (!toks.(!i) = Sym ']' && !depth = 0) do
                (match !toks.(!i) with
                 | Sym ('('|'[') -> incr depth
                 | Sym (')'|']') -> decr depth
                 | Id "for" when !depth = 0 -> found := !i
                 | _ -> ());
                incr i
              done;
              Array.unsafe_set !comp_scan expr_start !found;
              if !found < 0 then None else Some !found in
        if for_pos <> None then begin
          pos := (match for_pos with Some fp -> fp | None -> !pos);
          match peek () with
          | Id "for" ->
            (* comprehension: collect clauses, reparse expr per binding *)
            let clauses = ref [] in
            let rec read_clauses () =
              match peek () with
              | Id "for" ->
                  ignore (next ());
                  (match next () with
                   | Id var ->
                       let var2 = match peek () with
                         | Sym ',' -> ignore (next ());
                             (match next () with Id v -> Some v
                              | _ -> failwith (Printf.sprintf "line %d: bad loop variable %s" comp_line (tok_text !toks.(!pos - 1))))
                         | _ -> None in
                       (match next () with
                        | Id "in" ->
                            let iter_start = !pos in
                            let depth = ref 0 in
                            while (match !toks.(!pos) with
                                   | Eof -> false
                                   | Sym ']' when !depth = 0 -> false
                                   | Id ("for"|"if") when !depth = 0 -> false
                                   | Sym ('('|'[') -> incr depth; true
                                   | Sym (')'|']') -> decr depth; true
                                   | _ -> true) do incr pos done;
                            clauses := (var, var2, iter_start, !pos) :: !clauses;
                            read_clauses ()
                        | _ -> failwith (Printf.sprintf
                                  "line %d: expected 'in'" comp_line))
                   | _ -> failwith (Printf.sprintf "line %d: bad loop variable %s" comp_line (tok_text !toks.(!pos - 1))))
              | Id "if" ->
                  ignore (next ());
                  let cond_start = !pos in
                  let depth = ref 0 in
                  while (match !toks.(!pos) with
                         | Eof -> false
                         | Sym ']' when !depth = 0 -> false
                         | Id ("for"|"if") when !depth = 0 -> false
                         | Sym ('('|'[') -> incr depth; true
                         | Sym (')'|']') -> decr depth; true
                         | _ -> true) do incr pos done;
                  clauses := ("", None, cond_start, !pos) :: !clauses;
                  read_clauses ()
              | _ -> ()
            in
            read_clauses ();
            expect_sym ']';
            let end_pos = !pos in
            let clauses = List.rev !clauses in
            let results = ref [] in
            let rec run = function
              | [] ->
                  pos := expr_start;
                  results := parse_expr () :: !results
              | (var, var2, st, en) :: rest when var <> "" ->
                  pos := st;
                  no_if := true;
                  let iter = parse_expr () in
                  no_if := false;
                  (* a parenthesised 2-tuple is a 2-item iterable,
                     not a 3-vector: count top-level commas *)
                  let pair = !toks.(st) = Sym '(' &&
                    (let depth = ref 0 and commas = ref 0 in
                     for i = st to en - 1 do
                       match !toks.(i) with
                       | Sym ('('|'[') -> incr depth
                       | Sym (')'|']') -> decr depth
                       | Sym ',' when !depth = 1 -> incr commas
                       | _ -> ()
                     done; !commas = 1) in
                  let items = match iter with
                    | VItems l -> l
                    | VList l -> List.map (fun v -> VVec v) l
                    | VVec (x,y,_) when pair -> [VNum x; VNum y]
                    | VVec (x,y,z) -> [VNum x; VNum y; VNum z]
                    | _ -> failwith "not iterable" in
                  let old = env_get var in
                  List.iter (fun item ->
                    (match var2, item with
                     | Some v2, VItems [a;b] ->
                         env_set var a;
                         env_set v2 b
                     | Some v2, VVec (x,y,_) ->
                         env_set var (VNum x);
                         env_set v2 (VNum y)
                     | _ -> env_set var item);
                    run rest) items;
                  (match old with
                   | Some v -> env_set var v
                   | None -> env_remove var)
              | (_, _, st, _) :: rest ->
                  pos := st;
                  no_if := true;
                  let cond_v = parse_expr () in
                  no_if := false;
                  (match cond_v with
                   | VNum x when x <> 0. -> run rest
                   | VNum _ -> ()
                   | _ -> failwith "if condition not number")
            in
            run clauses;
            pos := end_pos;
            (match List.rev !results with
             | l when List.for_all (function VVec _ -> true | _ -> false) l ->
                 VList (List.map vec_of l)
             | l -> VItems l)
        | _ -> failwith "comp"
        end else begin
            let first = parse_expr () in
            let items = ref [first] in
            while peek () = Sym ',' do
              ignore (next ());
              if peek () <> Sym ']' then items := parse_expr () :: !items
            done;
            expect_sym ']';
            (match List.rev !items with
             | l when List.for_all (function VVec _ -> true | _ -> false) l ->
                 VList (List.map vec_of l)
             | l -> VItems l)
        end
      end in
      no_pipe := saved_no_pipe; bracket_result
  | Id name ->
      (match peek () with
       | Sym '(' ->
           let at = !tok_pos.(max 0 (!pos - 1)) in
           (* upstream inst(): a bare first argument name gives
              the copies their base name (_n, underscores cut) *)
           let inst_src =
             if (name = "inst" || name = "instance")
                && !pos + 1 < Array.length !toks then
               (match !toks.(!pos + 1) with
                | Id src ->
                    let i = ref 0 in
                    while !i < String.length src && src.[!i] = '_' do
                      incr i
                    done;
                    if !i < String.length src then
                      Some (String.sub src !i (String.length src - !i))
                    else None
                | _ -> None)
             else None in
           let used_before = scene.used in
           let args = parse_args () in
           let args = match inst_src, args with
             | Some src, (pos_args, kw_args) ->
                 (pos_args, kw_args @ [("_n", VStr src)])
             | None, a -> a in
           (* upstream: measurement calls unuse what they read *)
           if is_measurement name
           then begin scene.used <- used_before; sync_name_sets () end;
           call_at := at;
           (* Scalar builtins a comprehension calls per instance
              (rand/sin/cos in tree_real): the exact shapes below
              always pass validate_args and dispatch to the same
              expressions in call; a user def of the same name
              still wins, and every other shape takes the
              general path with its errors. *)
           if funcs_mem name then
             call name (validate_args ~pipe:false name args)
           else (match name, args with
             | "rand", ([VNum a], []) -> VNum (rand01 a 0.)
             | "rand", ([VNum a], [("seed", VNum seed)]) ->
                 VNum (rand01 a seed)
             | "rand", ([VNum a; VNum b], []) -> VNum (rand01 a b)
             | "sin", ([VNum a], []) -> VNum (sin a)
             | "cos", ([VNum a], []) -> VNum (cos a)
             | "tan", ([VNum a], []) -> VNum (tan a)
             | "asin", ([VNum a], []) -> VNum (asin a)
             | "acos", ([VNum a], []) -> VNum (acos a)
             | "atan", ([VNum a], []) -> VNum (atan a)
             | "exp", ([VNum a], []) -> VNum (exp a)
             | "log", ([VNum a], []) -> VNum (log a)
             | "sqrt", ([VNum a], []) -> VNum (sqrt a)
             | "abs", ([VNum a], []) -> VNum (abs_float a)
             | "floor", ([VNum a], []) -> VNum (floor a)
             | "ceil", ([VNum a], []) -> VNum (ceil a)
             | "round", ([VNum a], []) -> VNum (floor (a +. 0.5))
             | "radians", ([VNum a], []) ->
                 VNum (a *. Float.pi /. 180.)
             | "degrees", ([VNum a], []) ->
                 VNum (a *. 180. /. Float.pi)
             | "atan2", ([VNum a; VNum b], []) -> VNum (atan2 a b)
             | "pow", ([VNum a; VNum b], []) -> VNum (a ** b)
             | "clamp", ([VNum a; VNum lo; VNum hi], []) ->
                 VNum (clamp a lo hi)
             | _ -> call name (validate_args ~pipe:false name args))
       | _ -> note_read name;
              (match env_get name with
               | Some v -> v
               | None -> VStr name (* bare word: vertical, area, steel... *)))
  | t ->
      let at = !tok_pos.(max 0 (!pos - 1)) in
      failwith (Printf.sprintf "%s: unexpected %s%s%s"
                  (pos_str at) (tok_text t) (explain_suffix ())
                  (dot_hint t))

and mk_part sdf = VPart { sdf; color=(0.8,0.8,0.8); mat_name="default";
                          metal=0.; rough=0.5; emissive=(0.,0.,0.);
                          emit_str=1.; transmission=0.; alpha=1.;
                          color2=(0.1,0.1,0.1); shader=""; shader_scale=(-4.); bump=0.;
                          ior=1.45; depth=0.; clearcoat=0.; sheen=0.; sss=0.;
                          sss_radius=(0.003,0.0015,0.001); sss_color=(0.,0.,0.);
                          fur=None; coat=false; coat_roots=[];
                          snow=0.; lit=0.; fin=0; fin_k=0.; wear=0.; dirt=0.;
                          round_fx=0.; rough_var=0.; aniso=0.; brush=0;
                          vary=(-1.); edge=(0.,0.,0.);
                          tpos=(0.,0.,0.); trot=(0.,0.,0.); tscale=(1.,1.,1.);
                          axes=((1.,0.,0.),(0.,1.,0.),(0.,0.,1.)); skin=[]; skin_bind=None;
                          tex=None; tex_paths=[None;None;None;None;None];
                          tex_scale=1.; use_uv=true; pivot=(0.,0.,0.); pivot_mode=""; uv=None; uv_soup=None; lod=1.; smooth_angle=0.; inst_src=None; mesh=Some Mesh.empty; gauss=None; thin=false }

and mk_mesh_part sdf mesh =
  match mk_part sdf with
  | VPart p -> VPart { p with mesh = Some mesh }
  | v -> v
(* upstream 1.4 one-layer part: thin flag + UV soup on the mesh *)
and mk_thin_part sdf (mesh, soup) =
  match mk_part sdf with
  | VPart p ->
    let uv_list =
      if Array.length soup = 0 then None
      else begin
        let vs, tidx = Mesh.tri_idx mesh in
        let nt = Array.length tidx / 3 in
        if Array.length soup <> nt * 6 then None
        else begin
          let ok = ref true in
          for ti = 0 to nt - 1 do
            for k = 0 to 2 do
              if soup.(ti * 6 + k) <> vs.(tidx.(ti * 3 + k))
              then ok := false
            done
          done;
          if not !ok then None
          else Some (List.init (nt * 3) (fun i ->
            let q = soup.(i / 3 * 6 + 3 + i mod 3) in
            (q.Math.x, q.Math.y)))
        end
      end in
    let p = { p with mesh = Some mesh; uv = uv_list;
                     uv_soup = (if Array.length soup > 0
                                then Some (mesh, soup) else None) } in
    VPart { p with thin = true }
  | v -> v
(* ---- clay sculpting + knife carving (src/sculpt.ml) ----
   Any part enters clay mode by voxelising its mesh into an
   SDF field; brushes (add/subtract/smooth/pinch, dab or
   stroke) and subtractive tools (knife V-groove, gouge
   U-channel, chisel flat-bottom cut, facet plane, sharp
   crease) edit the field; the isosurface comes back as a
   welded mesh and the part SDF becomes the field sample,
   so render/export/booleans keep working unchanged.
   Coordinates are part-local (the mesh as stored, before
   move/rot/scale pipes), like bisect. *)
and clay_tris_of_mesh (m : Mesh.mesh) =
  let tris = ref [] in
  List.iter (fun f ->
    match f with
    | a :: b :: rest ->
        let rec fan prev = function
          | [] -> ()
          | c :: tl ->
              tris := (a, prev, c) :: !tris; fan c tl in
        fan b rest
    | _ -> ()) m.Mesh.faces;
  let flat = Array.make (List.length !tris * 9) 0. in
  List.iteri (fun i (a, b, c) ->
    List.iteri (fun j idx ->
      let q = m.Mesh.verts.(idx) in
      flat.(i * 9 + j * 3) <- q.Math.x;
      flat.(i * 9 + j * 3 + 1) <- q.Math.y;
      flat.(i * 9 + j * 3 + 2) <- q.Math.z) [a; b; c])
    (List.rev !tris);
  flat
and clay_mesh_of_field f =
  let tris = Sculpt.extract_mesh f in
  let n = Array.length tris / 9 in
  let verts = Array.init (n * 3) (fun i ->
    Math.v3 tris.(i * 3) tris.(i * 3 + 1) tris.(i * 3 + 2)) in
  let faces = List.init n (fun i -> [i * 3; i * 3 + 1; i * 3 + 2]) in
  Mesh.weld { Mesh.verts; faces } (f.Sculpt.cell *. 0.01)
and clay_part_of_field p f =
  let m = clay_mesh_of_field f in
  if m.Mesh.faces = [] then
    failwith (pos_str !call_at
              ^ ": clay: the tool removed the whole part");
  clay_field_cache := (m, f)
    :: List.filter (fun (m0, _) -> not (m0 == m))
         !clay_field_cache;
  if List.length !clay_field_cache > 64 then
    clay_field_cache := List.filteri (fun i _ -> i < 64)
      !clay_field_cache;
  part_with_mesh_soup
    { p with sdf = (fun pt -> Sculpt.sample f pt);
             inst_src = None; skin = []; skin_bind = None }
    m None
and clay_field_of_part ?expand ?brush_radius op p kwargs =
  match p.mesh with
  | None | Some { Mesh.faces = []; _ } ->
      failwith (Printf.sprintf
        "%s: %s: needs a nonempty part" (pos_str !call_at) op)
  | Some m ->
      let (lo, hi) = Mesh.bbox m in
      let diag = Math.len (Math.sub hi lo) in
      (* P0-A: sculpt/carve edits inherit the existing clay
         cell; diag/72 is only the first-conversion default.
         An explicit cell= still wins. *)
      let prior = List.find_opt
          (fun (m0, _) -> m0 == m) !clay_field_cache in
      (* P0-1: first-conversion default cell follows the
         brush (r/4), not the whole part size; an existing
         clay cell is still inherited (P0-A) and explicit
         cell= still wins. *)
      let default_cell = match op, prior with
        | ("sculpt" | "carve"), Some (_, f) -> f.Sculpt.cell
        | ("sculpt" | "carve"), None ->
            (match brush_radius with
             | Some r when r > 0. -> min (diag /. 72.) (r /. 4.)
             | _ -> diag /. 72.)
        | _ -> diag /. 72. in
      let cell = kwnum kwargs "cell" default_cell in
      if not (cell > 0. && Float.is_finite cell) then
        failwith (Printf.sprintf
          "%s: %s: cell must be above 0" (pos_str !call_at) op);
      let cached = match prior with
        | Some (_, f) when abs_float (f.Sculpt.cell -. cell)
                           < cell *. 0.001 ->
            let (ox, oy, oz) = f.Sculpt.origin in
            let hi = (ox +. float_of_int (f.Sculpt.nx - 1) *. cell,
                      oy +. float_of_int (f.Sculpt.ny - 1) *. cell,
                      oz +. float_of_int (f.Sculpt.nz - 1) *. cell) in
            (match expand with
             | None -> Some f
             | Some ((ax, ay, az), (bx, by, bz)) ->
                 let (hx, hy, hz) = hi in
                 if ax >= ox && ay >= oy && az >= oz
                    && bx <= hx && by <= hy && bz <= hz
                 then Some f else None)
        | _ -> None in
      (match cached with
       | Some f -> Sculpt.copy f
       | None ->
      (try Sculpt.field_of_tris (clay_tris_of_mesh m)
             ~cell ~pad:(cell *. 3.) ?expand ()
       with Invalid_argument msg ->
         failwith (pos_str !call_at ^ ": " ^ msg)))
and clay_vec kwargs name default =
  match kw kwargs name VNone with
  | VVec v -> v
  | VNone -> default
  | _ -> failwith (Printf.sprintf
             "%s: %s must be (x,y,z)" (pos_str !call_at) name)
and clay_apply op p args kwargs =
  let tool = match args with
    | VStr t :: _ -> t
    | _ -> (match kw kwargs (if op = "sculpt" then "brush"
                             else "tool") VNone with
            | VStr t -> t
            | _ -> if op = "sculpt" then "add" else "knife") in
  let at = clay_vec kwargs "at" (0., 0., 0.) in
  let radius = kwnum kwargs "radius" (kwnum kwargs "r" 0.25) in
  let strength = kwnum kwargs "strength" 0.9 in
  let blend = kwnum kwargs "blend" 0.08 in
  let soft = kwnum kwargs "soft" 0. in
  let depth = kwnum kwargs "depth" (radius *. 0.6) in
  let width = kwnum kwargs "width" radius in
  let normal = clay_vec kwargs "normal" (0., 0., 1.) in
  let a = clay_vec kwargs "a" at in
  let b = clay_vec kwargs "b"
      (clay_vec kwargs "to" at) in
  (* mirror=x|y|z (combos like mirror=xy too): sculpt one
     side, the same tool lands reflected through the part-
     local origin plane(s) -- points and direction vectors
     (normal/dir) flip that component.  A variant identical
     to the original (tool centred on the plane) is not
     applied twice, so centre strokes keep single strength. *)
  let mirror_axes = match kw kwargs "mirror" VNone with
    | VNone | VStr ("false" | "none" | "") -> []
    | VStr m ->
        let axes = ref [] in
        String.iter (fun c -> match c with
          | 'x' | 'y' | 'z' ->
              if not (List.mem c !axes) then axes := c :: !axes
          | _ -> failwith (Printf.sprintf
                   "%s: %s: mirror must be x, y, z or a combo like xy"
                   (pos_str !call_at) op)) m;
        !axes
    | _ -> failwith (Printf.sprintf
             "%s: %s: mirror must be x, y, z or a combo like xy"
             (pos_str !call_at) op) in
  let variants =
    List.fold_left (fun acc axis ->
      acc @ List.map (fun (sx, sy, sz) -> match axis with
        | 'x' -> (-. sx, sy, sz)
        | 'y' -> (sx, -. sy, sz)
        | _ -> (sx, sy, -. sz)) acc)
      [(1., 1., 1.)] mirror_axes in
  let refl (sx, sy, sz) (x, y, z) = (sx *. x, sy *. y, sz *. z) in
  let dir0 = clay_vec kwargs "dir" (1., 0., 0.) in
  let variants = List.filter (fun sgn ->
    sgn = (1., 1., 1.)
    || not (refl sgn at = at
            && ((refl sgn a = a && refl sgn b = b)
                || (refl sgn a = b && refl sgn b = a))
            && refl sgn normal = normal)) variants in
  (* P0-B: a zero-strength sculpt dab is the identity on the
     whole part (mesh, UV, skin, sdf) -- but only after the
     tool/params/mirror/cell are validated, and an explicit
     cell= that differs from the current clay cell keeps its
     resampling meaning. *)
  let zero_identity =
    op = "sculpt" && strength = 0.
    && (match tool with
        | "add" | "subtract" | "sub" | "smooth" | "pinch" -> true
        | _ -> failwith (Printf.sprintf
                 "%s: sculpt: brush must be add, subtract, smooth or pinch"
                 (pos_str !call_at)))
    && (let finite (x, y, z) =
          Float.is_finite x && Float.is_finite y
          && Float.is_finite z in
        if finite at && finite a && finite b
           && Float.is_finite radius && Float.is_finite blend
        then true
        else failwith (Printf.sprintf
               "%s: sculpt: at/to/radius/blend must be finite"
               (pos_str !call_at)))
    && (match kw kwargs "cell" VNone with
        | VNone -> true
        | VNum c ->
            if not (c > 0. && Float.is_finite c) then
              failwith (Printf.sprintf
                "%s: sculpt: cell must be above 0"
                (pos_str !call_at));
            (match p.mesh with
             | Some m ->
                 (match List.find_opt
                    (fun (m0, _) -> m0 == m) !clay_field_cache with
                  | Some (_, f) ->
                      abs_float (f.Sculpt.cell -. c) < c *. 0.001
                  | None -> false)
             | None -> false)
        | _ -> failwith (Printf.sprintf
                 "%s: sculpt: cell must be a number"
                 (pos_str !call_at))) in
  if zero_identity then VPart p else begin
  (* grid must cover the whole tool, not just the part bbox:
     a dab outside the grid clips into an open shell *)
  let reach = max radius
      (max width (max depth (kwnum kwargs "length" 0.))) +. 0.05 in
  let pts = List.concat_map (fun sgn ->
    [refl sgn at; refl sgn a; refl sgn b]) variants in
  let comp i (x, y, z) = [|x; y; z|].(i) in
  let expand =
    (Array.init 3 (fun i ->
       List.fold_left (fun m q -> min m (comp i q)) 1e30 pts -. reach)
     |> fun v -> (v.(0), v.(1), v.(2))),
    (Array.init 3 (fun i ->
       List.fold_left (fun m q -> max m (comp i q)) (-1e30) pts +. reach)
     |> fun v -> (v.(0), v.(1), v.(2))) in
  let brush_r = if op = "sculpt" then radius
                else max width (max depth radius) in
  (* P0-1: when the whole-part grid at this cell would be
     too large, edit a narrow-band local field over the
     brush bbox (+margin) and stitch the extracted patch
     back into the original mesh. *)
  let cell_req = match kw kwargs "cell" VNone with
    | VNum c -> Some c | _ -> None in
  let local_cell =
    match p.mesh, cell_req with
    | Some m, Some c when c > 0. ->
        let (lo, hi) = Mesh.bbox m in
        let span = Math.sub hi lo in
        let cells = (span.Math.x /. c) *. (span.Math.y /. c)
                    *. (span.Math.z /. c) in
        if cells > 2_000_000. then Some c else None
    | _ -> None in
  let apply_tools f =
  (try
     List.iter (fun sgn ->
     let at = refl sgn at and a = refl sgn a and b = refl sgn b
     and normal = refl sgn normal in
     if op = "sculpt" then begin
       let brush = match tool with
         | "add" -> Sculpt.Add blend
         | "subtract" | "sub" -> Sculpt.Subtract blend
         | "smooth" -> Sculpt.Smooth strength
         | "pinch" -> Sculpt.Pinch strength
         | _ -> failwith (Printf.sprintf
                  "%s: sculpt: brush must be add, subtract, smooth or pinch"
                  (pos_str !call_at)) in
       if kw kwargs "to" VNone <> VNone
          || kw kwargs "b" VNone <> VNone
       then Sculpt.apply_stroke f brush ~a ~b ~radius ~strength
       else Sculpt.apply_brush f brush ~centre:at ~radius ~strength
     end else begin
       match tool with
       | "knife" ->
           Sculpt.carve_knife f ~a ~b ~normal ~width ~depth
             ~soft ()
       | "gouge" ->
           Sculpt.carve_gouge f ~a ~b ~normal ~radius ~depth
             ~soft ()
       | "chisel" ->
           Sculpt.carve_chisel f ~point:at ~normal
             ~dir:(refl sgn dir0)
             ~width ~length:(kwnum kwargs "length" (width *. 2.))
             ~depth ~soft ()
       | "facet" ->
           let radius =
             if kw kwargs "radius" VNone <> VNone
                || kw kwargs "r" VNone <> VNone
             then Some radius else None in
           Sculpt.carve_facet f ~point:at ~normal ?radius ~soft ()
       | "crease" ->
           Sculpt.carve_crease f ~a ~b ~width ~strength
       | _ -> failwith (Printf.sprintf
                "%s: carve: tool must be knife, gouge, chisel, facet or crease"
                (pos_str !call_at))
     end) variants
   with Invalid_argument msg ->
     failwith (pos_str !call_at ^ ": " ^ msg)) in
  let apply_tools_sparse f =
  (try
     List.iter (fun sgn ->
     let at = refl sgn at and a = refl sgn a and b = refl sgn b
     and normal = refl sgn normal in
     if op = "sculpt" then begin
       let brush = match tool with
         | "add" -> Sculpt.Add blend
         | "subtract" | "sub" -> Sculpt.Subtract blend
         | "smooth" -> Sculpt.Smooth strength
         | "pinch" -> Sculpt.Pinch strength
         | _ -> failwith (Printf.sprintf
                  "%s: sculpt: brush must be add, subtract, smooth or pinch"
                  (pos_str !call_at)) in
       if kw kwargs "to" VNone <> VNone
          || kw kwargs "b" VNone <> VNone
       then Sculpt.sparse_stroke f brush ~a ~b ~radius ~strength
       else Sculpt.sparse_brush f brush ~centre:at ~radius ~strength
     end else begin
       match tool with
       | "knife" ->
           Sculpt.sparse_carve_knife f ~a ~b ~normal ~width ~depth
             ~soft ()
       | "gouge" ->
           Sculpt.sparse_carve_gouge f ~a ~b ~normal ~radius ~depth
             ~soft ()
       | "chisel" ->
           Sculpt.sparse_carve_chisel f ~point:at ~normal
             ~dir:(refl sgn dir0)
             ~width ~length:(kwnum kwargs "length" (width *. 2.))
             ~depth ~soft ()
       | "facet" ->
           let radius =
             if kw kwargs "radius" VNone <> VNone
                || kw kwargs "r" VNone <> VNone
             then Some radius else None in
           Sculpt.sparse_carve_facet f ~point:at ~normal ?radius ~soft ()
       | "crease" ->
           Sculpt.sparse_carve_crease f ~a ~b ~width ~strength
       | _ -> failwith (Printf.sprintf
                "%s: carve: tool must be knife, gouge, chisel, facet or crease"
                (pos_str !call_at))
     end) variants
   with Invalid_argument msg ->
     failwith (pos_str !call_at ^ ": " ^ msg)) in
  (match local_cell, p.mesh with
   | Some cell, Some m ->
       (* sparse narrow-band shared grid over the whole part:
          only surface blocks stored, extraction is one shell,
          no weld seam *)
       let (f, cache_hit) =
         match List.find_opt (fun (m0, c0, _) ->
                 m0 == m && abs_float (c0 -. cell) < cell *. 0.001)
                 !sparse_field_cache with
         | Some (_, _, f0) -> (Sculpt.sparse_copy f0, true)
         | None ->
             ((try Sculpt.sparse_of_tris (clay_tris_of_mesh m) ~cell
               with Invalid_argument msg ->
                 failwith (pos_str !call_at ^ ": " ^ msg)), false) in
       apply_tools_sparse f;
       let (vflat, fidx) = Sculpt.sparse_extract_indexed f in
       let nv = Array.length vflat / 3 in
       let verts = Array.init nv (fun i ->
         Math.v3 vflat.(i * 3) vflat.(i * 3 + 1)
           vflat.(i * 3 + 2)) in
       let faces = List.init (Array.length fidx / 3) (fun i ->
         [fidx.(i * 3); fidx.(i * 3 + 1); fidx.(i * 3 + 2)]) in
       let merged = { Mesh.verts; faces } in
       if merged.Mesh.faces = [] then
         failwith (pos_str !call_at
                   ^ ": clay: the tool removed the whole part");
       sparse_field_cache := (merged, cell, f)
         :: List.filter (fun (m0, _, _) -> not (m0 == merged))
              !sparse_field_cache;
       if List.length !sparse_field_cache > 1 then
         sparse_field_cache := List.filteri (fun i _ -> i < 1)
           !sparse_field_cache;
       Gc.major ();
       scene.log <- scene.log @ [Printf.sprintf
         "%s sparse: cell %.4g blocks %d cache %s (whole part too large)"
         op cell (Sculpt.sparse_block_count f)
         (if cache_hit then "hit" else "miss")];
       VPart (part_with_mesh_soup
                { p with sdf = (fun pt -> Sculpt.sparse_sample f pt);
                         inst_src = None; skin = [];
                         skin_bind = None }
                merged None)
   | _ ->
       let f = clay_field_of_part ~expand ~brush_radius:brush_r
           op p kwargs in
       apply_tools f;
       VPart (clay_part_of_field p f))
  end
(* ---- implicit CSG + multiview (src/implicit.ml) ---- *)
and implicit_part_of_tree tree cell =
  let (lo, hi) = Implicit.bbox tree in
  let diag = Math.len (Math.sub hi lo) in
  let cell = if cell > 0. then cell else diag /. 96. in
  let compiled = Implicit.compile tree in
  let t_mesh0 = Sys.time () in
  let mesh = (try Implicit.to_mesh tree ~cell
              with Invalid_argument msg ->
                failwith (pos_str !call_at ^ ": " ^ msg)) in
  if Sys.getenv_opt "BOB_CSG_TIMING" <> None then
    Printf.printf "implicit to_mesh timing: %.2fs (mesh_cell %.4f)\n%!"
      (Sys.time () -. t_mesh0) cell;
  match mk_part (fun (x, y, z) ->
          Implicit.eval_c compiled (Math.v3 x y z)) with
  | VPart p -> VPart { p with mesh = Some mesh }
  | v -> v
and implicit_prim op args kwargs =
  let at = clay_vec kwargs "at" (0., 0., 0.) in
  let (ax, ay, az) = at in
  let centre = Math.v3 ax ay az in
  let cell = kwnum kwargs "cell" 0. in
  let tree = match op with
    | "isphere" ->
        let r = match args with VNum r :: _ -> r
          | _ -> kwnum kwargs "r" 0.1 in
        Implicit.Prim (Implicit.Sphere (centre, r))
    | "ibox" ->
        let (sx, sy, sz) = match args with
          | VVec v :: _ -> v
          | _ -> clay_vec kwargs "size" (0.2, 0.2, 0.2) in
        Implicit.Prim (Implicit.Box (centre,
          Math.v3 (sx *. 0.5) (sy *. 0.5) (sz *. 0.5)))
    | "icapsule" ->
        let (ax2, ay2, az2) = clay_vec kwargs "a" (0., 0., -0.1) in
        let (bx, by, bz) = clay_vec kwargs "b" (0., 0., 0.1) in
        let r = kwnum kwargs "r" 0.05 in
        Implicit.Prim (Implicit.Capsule
          (Math.v3 ax2 ay2 az2, Math.v3 bx by bz, r))
    | _ ->
        let (sx, sy, sz) = match args with
          | VVec v :: _ -> v
          | _ -> clay_vec kwargs "size" (0.2, 0.2, 0.2) in
        Implicit.Prim (Implicit.Ellipsoid (centre,
          Math.v3 (sx *. 0.5) (sy *. 0.5) (sz *. 0.5))) in
  implicit_part_of_tree tree cell
and mpfb_character_of_kwargs kwargs =
  let str name = match kw kwargs name VNone with
    | VStr s -> Some s | VNone -> None
    | _ -> failwith (pos_str !call_at ^ ": mpfb: " ^ name
                     ^ " must be a string") in
  let flag name = match kw kwargs name VNone with
    | VNum v -> v <> 0. | VStr "true" -> true | _ -> false in
  let (ax, ay, az) = clay_vec kwargs "at" (0., 0., 0.) in
  { Mpfb_character.default with
    preset = str "preset";
    macro = (match str "macro" with Some s -> s | None -> "");
    face = (match str "face" with
            | Some s -> Mpfb_character.parse_face_spec s
            | None -> []);
    expr = (match str "expr" with Some s -> s | None -> "");
    intensity = kwnum kwargs "intensity" 1.;
    eyes = flag "eyes"; brows = flag "brows";
    teeth = flag "teeth"; tongue = flag "tongue";
    cavity = flag "cavity";
    mouth_open = kwnum kwargs "mouth_open" 0.;
    jaw_open = kwnum kwargs "jaw_open" 0.;
    gaze_yaw = kwnum kwargs "gaze_yaw" 0.;
    gaze_pitch = kwnum kwargs "gaze_pitch" 0.;
    lid_close = kwnum kwargs "lid_close" 0.;
    units = (match str "units" with Some s -> s | None -> "");
    pose = (match str "pose" with Some s -> s | None -> "neutral");
    hair = (match str "hair" with Some s -> s | None -> "none");
    hairline = kwnum kwargs "hairline" 0.;
    hair_density = kwnum kwargs "hair_density" 1.;
    hair_noise = kwnum kwargs "hair_noise" 0.3;
    hair_subdiv = int_of_float (kwnum kwargs "hair_subdiv" 2.);
    brow_width = kwnum kwargs "brow_width" 1.;
    lash_length = kwnum kwargs "lash_length" 1.;
    diffuse = str "diffuse";
    roughness = kwnum kwargs "roughness" 0.6;
    scale = kwnum kwargs "scale" 0.1;
    at = Math.v3 ax ay az }
and mpfb_part p (c : Mpfb_character.character) kwargs =
  let ((mesh, face_uv_list), warnings) =
    try Mpfb_character.build_with_uv c
    with Invalid_argument e ->
      failwith (pos_str !call_at ^ ": " ^ e) in
  List.iter (fun w -> Printf.eprintf "warning: %s\n%!" w) warnings;
  let part = { p with mesh = Some mesh } in
  (* UV soup always attached (TRUE MakeHuman UVs on
     skin faces, parametric UV on assemblies) so the
     generic OBJ/GLB exporters carry vt even without a
     diffuse; the diffuse slot only adds material. *)
      let face_uv = Array.of_list face_uv_list in
      let soup = ref [] in
      List.iteri (fun fi face ->
        match face with
        | a :: b :: rest ->
            let rec fan prev = function
              | [] -> ()
              | cc :: tl ->
                  let idx = [a; prev; cc] in
                  let pts = List.map (fun i ->
                    let q = mesh.Mesh.verts.(i) in
                    (q.Math.x, q.Math.y, q.Math.z)) idx in
                  let uvs =
                    if fi < Array.length face_uv then
                      (* corner positions of a/prev/cc in face *)
                      let pos_of v =
                        let rec go k = function
                          | [] -> 0
                          | x :: _ when x = v -> k
                          | _ :: tl -> go (k + 1) tl in
                        go 0 face in
                      List.map (fun i ->
                        List.nth face_uv.(fi) (pos_of i)) idx
                    else List.map (fun _ -> (0.5, 0.5)) pts in
                  List.iter (fun (x, y, z) ->
                    soup := Math.v3 x y z :: !soup) pts;
                  List.iter (fun (u, v) ->
                    soup := Math.v3 u v 1. :: !soup) uvs;
                  fan cc tl in
            fan b rest
        | _ -> ()) mesh.Mesh.faces;
      let soup = Array.of_list (List.rev !soup) in
      let p = part_with_mesh_soup part mesh (Some soup) in
      (match c.diffuse with
       | None -> VPart p
       | Some path ->
           VPart { p with
             mat_name = "skin"; shader = "";
             color = (1., 1., 1.);
             tex = Some path;
             tex_paths =
               [Some path; None; None; None; None; None];
             use_uv = true;
             rough = c.roughness;
             metal = 0.; clearcoat = 0.35; sss = 0.85;
             sss_radius = (0.012, 0.006, 0.004);
             sss_color = (0.85, 0.35, 0.25);
             bump = 0.6; wear = 0.; dirt = 0. })
and morph_apply p kwargs =
  (* MPFB CC0 morph: base mesh from input part (load
     assets/mpfb/base_head.obj), weights="name=w,..."
     resolved in dir (default demos/assets/mpfb/targets) *)
  let dir = match kw kwargs "dir" VNone with
    | VStr d -> d | _ -> "demos/assets/mpfb/targets" in
  let spec = match kw kwargs "weights" VNone with
    | VStr w -> w | _ -> "" in
  let scale = kwnum kwargs "scale" 1. in
  let (ax, ay, az) = clay_vec kwargs "at" (0., 0., 0.) in
  match p.mesh with
  | None -> failwith "morph: needs a base mesh part (load base_head.obj)"
  | Some m ->
      let reg = Morph.load_dir dir in
      let base = Morph.base_of_v3 m.Mesh.verts in
      let (_, out) =
        if String.trim spec = "" then (Obj.magic (), base)
        else Morph.eval_spec reg ~base spec in
      let verts = Morph.to_v3 out in
      let verts = Array.map (fun (v : Math.v3) ->
        Math.v3 (v.x *. scale +. ax) (v.y *. scale +. ay)
                (v.z *. scale +. az)) verts in
      VPart { p with mesh = Some { m with Mesh.verts } }
and face_apply p kwargs =
  let d = Implicit.face_defaults in
  let num name def = kwnum kwargs name def in
  let fp : Implicit.face_params =
    { head_w = num "head_w" d.head_w;
      head_h = num "head_h" d.head_h;
      head_d = num "head_d" d.head_d;
      eye_spacing = num "eye_spacing" d.eye_spacing;
      eye_w = num "eye_w" d.eye_w;
      eye_h = num "eye_h" d.eye_h;
      eye_depth = num "eye_depth" d.eye_depth;
      eye_z = num "eye_z" d.eye_z;
      brow_h = num "brow_h" d.brow_h;
      nose_len = num "nose_len" d.nose_len;
      nose_h = num "nose_h" d.nose_h;
      nose_w = num "nose_w" d.nose_w;
      mouth_w = num "mouth_w" d.mouth_w;
      mouth_arc = num "mouth_arc" d.mouth_arc;
      mouth_depth = num "mouth_depth" d.mouth_depth;
      mouth_z = num "mouth_z" d.mouth_z;
      ear_h = num "ear_h" d.ear_h;
      ear_w = num "ear_w" d.ear_w;
      ear_z = num "ear_z" d.ear_z;
      cheek_w = num "cheek_w" d.cheek_w;
      chin_h = num "chin_h" d.chin_h;
      hair_h = num "hair_h" d.hair_h;
      neck_r = num "neck_r" d.neck_r;
      centre = (let (cx, cy, cz) =
                  clay_vec kwargs "at" (0., 0., 0.) in
                Math.v3 cx cy cz);
      k = num "k" d.k } in
  (* base field via the fast clay voxeliser; feature ops
     only evaluated inside the head box (narrow band) *)
  let f = clay_field_of_part "face" p kwargs in
  let ops = Implicit.face_ops_compiled fp in
  let (ox, oy, oz) = f.Sculpt.origin in
  let cell = f.Sculpt.cell in
  let c = fp.centre in
  let x0 = c.Math.x -. fp.head_w *. 0.75
  and x1 = c.Math.x +. fp.head_w *. 0.75
  and y0 = c.Math.y -. fp.head_d *. 0.85
  and y1 = c.Math.y +. fp.head_d *. 0.65
  and z0 = c.Math.z -. fp.head_h *. 0.75
  and z1 = c.Math.z +. fp.head_h *. 0.75 in
  for z = 0 to f.Sculpt.nz - 1 do
    let wz = oz +. float_of_int z *. cell in
    if wz >= z0 && wz <= z1 then
      for y = 0 to f.Sculpt.ny - 1 do
        let wy = oy +. float_of_int y *. cell in
        if wy >= y0 && wy <= y1 then
          for x = 0 to f.Sculpt.nx - 1 do
            let wx = ox +. float_of_int x *. cell in
            if wx >= x0 && wx <= x1 then begin
              let i = Sculpt.index f x y z in
              f.Sculpt.d.(i) <-
                Implicit.face_eval_ops fp ops f.Sculpt.d.(i)
                  (wx, wy, wz)
            end
          done
      done
  done;
  VPart (clay_part_of_field p f)
and implicit_apply op p args kwargs =
  let path = match args with
    | VStr s :: _ -> s
    | _ -> (match kw kwargs "path" VNone with
            | VStr s -> s
            | _ -> failwith (Printf.sprintf
                "%s: %s: needs a views.json path"
                (pos_str !call_at) op)) in
  let views = (try Implicit.load_views path
               with Invalid_argument msg ->
                 failwith (pos_str !call_at ^ ": " ^ msg)) in
  match p.mesh with
  | None -> failwith (pos_str !call_at ^ ": " ^ op
                      ^ ": needs a nonempty part")
  | Some m ->
      let tris = clay_tris_of_mesh m in
      if op = "mv_score" then begin
        let (tr, ho) = Implicit.score_tris views tris () in
        let srmse = Implicit.shading_rmse views m in
        scene.log <- scene.log @ [Printf.sprintf
          "mv_score: train IoU %.4f holdout %.4f shading RMSE %s"
          tr ho
          (if srmse = srmse then Printf.sprintf "%.4f" srmse
           else "INVALID (no valid shading samples)")];
        scene.log <- scene.log
          @ Implicit.ellipse_symmetry_report views tris;
        let lm_path = match kw kwargs "regions" VNone with
          | VStr s -> Some s
          | _ -> (match kw kwargs "landmarks" VNone with
                  | VStr s -> Some s | _ -> None) in
        let landmarks = Option.map (fun lp ->
          try Implicit.load_landmarks lp
          with Invalid_argument msg ->
            failwith (pos_str !call_at ^ ": " ^ msg)) lm_path in
        (match landmarks with
         | Some lm ->
             scene.log <- scene.log
                          @ Implicit.landmark_report views lm
         | None -> ());
        scene.log <- scene.log
          @ Implicit.face_check_report views tris landmarks;
        let shade = match kw kwargs "shade" VNone with
          | VNum v -> v <> 0. | VStr "true" -> true | _ -> false in
        let heatmap = match kw kwargs "heatmap" VNone with
          | VStr s -> Some s | _ -> None in
        let overlay = match kw kwargs "overlay" VNone with
          | VStr s -> Some s | _ -> None in
        let shared = match kw kwargs "shared" VNone with
          | VNum v -> v <> 0. | VStr "false" -> false
          | _ -> true in
        if shade || heatmap <> None || overlay <> None then begin
          let met = Implicit.shade_score ?landmarks ?heatmap
              ?overlay ~shared_light:shared views m in
          scene.log <- scene.log @ Implicit.shade_report met
        end;
        (match landmarks with
         | Some lm ->
             scene.log <- scene.log
               @ snd (Implicit.landmark_score views lm)
         | None -> ());
        let composite = shade || landmarks <> None
          || (match kw kwargs "composite" VNone with
              | VNum v -> v <> 0. | VStr "true" -> true
              | _ -> false) in
        if composite then
          scene.log <- scene.log
            @ Implicit.composite_report views tris m landmarks;
        VPart p
      end else if op = "mv_align" then begin
        let ((dyaw, dpitch, dscale, dtx, dty), s) =
          Implicit.align views tris in
        scene.log <- scene.log @ [Printf.sprintf
          "mv_align: dyaw %.2f dpitch %.2f dscale %.4f \
           dtx %.4f dty %.4f train IoU %.4f"
          dyaw dpitch dscale dtx dty s];
        VPart p
      end else begin
        let steps = int_of_float (kwnum kwargs "steps" 30.) in
        let do_align = match kw kwargs "align" VNone with
          | VNum v -> v <> 0. | VStr "true" -> true | _ -> false in
        let m = if do_align then begin
            let ((dyaw, dpitch, dscale, dtx, dty), s) =
              Implicit.align views tris in
            scene.log <- scene.log @ [Printf.sprintf
              "multiview align: dyaw %.2f dpitch %.2f dscale %.4f \
               train IoU %.4f" dyaw dpitch dscale s];
            (* apply inverse camera offset to the mesh *)
            { m with Mesh.verts = Array.map (fun q ->
                let q = Math.sub q views.Implicit.center in
                let (ix, iy, dep) = Implicit.project
                    ~yaw:(-. dyaw) ~pitch:(-. dpitch) q in
                Math.add views.Implicit.center
                  (Math.v3 (ix /. dscale -. dtx) dep
                     (iy /. dscale -. dty))) m.Mesh.verts }
          end else m in
        let shade = kwnum kwargs "shade" 0.5 in
        let (m', report) = Implicit.tighten ~shade views m ~steps in
        scene.log <- scene.log @ [report];
        VPart (part_with_mesh_soup
                 { p with inst_src = None; skin = [];
                          skin_bind = None } m' None)
      end
(* ---- gaussian appearance layer (src/gaussian.ml) ----
   part | gaussian(spacing=, opacity=) samples the settled
   mesh into a bound gaussian layer (UV texture colour when
   the part has one, else part colour).  gaussian_save /
   gaussian_preview / gaussian_lowpoly operate on the layer;
   load_gaussian("x.ply") makes a layer-only part.
   Preview modes: "mesh" | "gaussian" | "hybrid", same scene
   camera, PNG out.  Lowpoly extracts the density iso-surface
   into a clay field, so sculpt/carve work on it directly. *)
and gauss_colour_fn p (m : Mesh.mesh) =
  let base =
    let (r, g, b) = p.color in Math.v3 r g b in
  match p.tex, p.uv with
  | Some path, Some uv ->
      let (w, h, px) = load_picture ~srgb:true path in
      let uv_arr = Array.of_list uv in
      let tri_uv = ref [] and corner = ref 0 in
      List.iter (fun f ->
        let n = List.length f in
        if n >= 3 && !corner + n <= Array.length uv_arr then begin
          let a = uv_arr.(!corner) in
          for k = 1 to n - 2 do
            tri_uv := (a, uv_arr.(!corner + k),
                       uv_arr.(!corner + k + 1)) :: !tri_uv
          done
        end;
        corner := !corner + n) m.Mesh.faces;
      let tri_uv = Array.of_list (List.rev !tri_uv) in
      (fun ti (w0, w1, w2) ->
        if ti >= Array.length tri_uv then base
        else begin
          let ((u0, v0), (u1, v1), (u2, v2)) = tri_uv.(ti) in
          let u = w0 *. u0 +. w1 *. u1 +. w2 *. u2 in
          let v = w0 *. v0 +. w1 *. v1 +. w2 *. v2 in
          let x = int_of_float ((u -. floor u) *. float_of_int w)
                  mod w in
          let y = int_of_float
              ((1. -. (v -. floor v)) *. float_of_int h) mod h in
          px.(y * w + x)
        end)
  | _ -> (fun _ _ -> base)
and gauss_apply op p args kwargs =
  let need_gauss () =
    match p.gauss with
    | Some g -> g
    | None -> failwith (Printf.sprintf
        "%s: %s: part has no gaussian layer (run gaussian() or \
         load_gaussian() first)" (pos_str !call_at) op) in
  let str_arg name =
    match args with
    | VStr s :: _ -> s
    | _ -> (match kw kwargs name VNone with
            | VStr s -> s
            | _ -> failwith (Printf.sprintf
                "%s: %s: needs a path string" (pos_str !call_at) op)) in
  try
    match op with
    | "gaussian" ->
        let p = settle_part p in
        (match p.mesh with
         | None | Some { Mesh.faces = []; _ } ->
             failwith (Printf.sprintf
               "%s: gaussian: needs a nonempty part"
               (pos_str !call_at))
         | Some m ->
             let (lo, hi) = Mesh.bbox m in
             let diag = Math.len (Math.sub hi lo) in
             let spacing = kwnum kwargs "spacing" (diag /. 160.) in
             let opacity = kwnum kwargs "opacity" 0.9 in
             let g = Gaussian.sample_mesh m ~spacing ~opacity
                 ~colour_fn:(gauss_colour_fn p m)
                 ~bind_version:(List.length m.Mesh.faces) in
             scene.log <- scene.log @ [Printf.sprintf
               "gaussian: %s" (Gaussian.report g)];
             VPart { p with gauss = Some g })
    | "gaussian_save" ->
        let g = need_gauss () in
        let path = str_arg "path" in
        Gaussian.save_ply g path;
        scene.log <- scene.log @ [Printf.sprintf
          "gaussian_save: %s (%s)" path (Gaussian.report g)];
        VPart p
    | "gaussian_preview" ->
        let g = need_gauss () in
        let path = str_arg "path" in
        let mode = match kw kwargs "mode" VNone with
          | VStr s -> s | _ -> "gaussian" in
        if not (List.mem mode ["mesh"; "gaussian"; "hybrid"]) then
          failwith (Printf.sprintf
            "%s: gaussian_preview: mode must be mesh, gaussian or hybrid"
            (pos_str !call_at));
        let (w, h) = match kw kwargs "size" VNone with
          | VVec (w, h, _) -> (int_of_float w, int_of_float h)
          | _ -> (int_of_float (kwnum kwargs "w" 640.),
                  int_of_float (kwnum kwargs "h" 480.)) in
        if w < 1 || h < 1 || w > 8192 || h > 8192 then
          failwith (Printf.sprintf
            "%s: gaussian_preview: size out of range"
            (pos_str !call_at));
        let threads = int_of_float (kwnum kwargs "threads" 8.) in
        let cam = Gaussian.camera_of
            ~pos:(let (x, y, z) = scene.cam_at in Math.v3 x y z)
            ~look:(let (x, y, z) = scene.cam_look in Math.v3 x y z)
            ~fov_deg:scene.fov
            ~ortho_h:(if scene.cam_ortho then scene.cam_ortho_h
                      else 0.)
            ~h in
        let bg = Math.v3 0.12 0.12 0.14 in
        let t0 = Unix.gettimeofday () in
        let img =
          if mode = "gaussian" then
            Gaussian.render g cam ~w ~h ~bg ~threads
          else begin
            let p = settle_part p in
            match p.mesh with
            | None | Some { Mesh.faces = []; _ } ->
                failwith (Printf.sprintf
                  "%s: gaussian_preview: %s mode needs a mesh"
                  (pos_str !call_at) mode)
            | Some m ->
                let colour_fn = gauss_colour_fn p m in
                let (img, depth) = Gaussian.raster_mesh m cam ~w ~h
                    ~bg ~colour_fn:(fun ti -> colour_fn ti
                                      (1. /. 3., 1. /. 3., 1. /. 3.)) in
                if mode = "hybrid" then begin
                  let tol = kwnum kwargs "tol" 0. in
                  Gaussian.render_into g cam ~w ~h ~bg ~threads
                    ~img ~depth ~tol
                end;
                img
          end in
        (* linear -> sRGB bytes for the PNG (C LUT loop) *)
        Gaussian.srgb_bytes img;
        let oc = open_out_bin path in
        output_bytes oc
          (Bytes.of_string (Export.png w h 4 (Bytes.to_string img)));
        close_out oc;
        scene.log <- scene.log @ [Printf.sprintf
          "gaussian_preview: %s mode=%s %dx%d %.1fms" path mode w h
          ((Unix.gettimeofday () -. t0) *. 1000.)];
        VPart p
    | "gaussian_follow" ->
        (* reproject the layer onto the part's current mesh
           after sculpt/carve/remesh changed its topology:
           binding, orientation and tangent scale follow *)
        let g = need_gauss () in
        let p = settle_part p in
        (match p.mesh with
         | None | Some { Mesh.faces = []; _ } ->
             failwith (Printf.sprintf
               "%s: gaussian_follow: needs a nonempty part"
               (pos_str !call_at))
         | Some m ->
             let (g, st) = Gaussian.reproject g m
                 ~bind_version:(List.length m.Mesh.faces) in
             scene.log <- scene.log @ [Printf.sprintf
               "gaussian_follow: bound=%d/%d mean_dist=%.6g \
                max_dist=%.6g"
               st.Gaussian.bound g.Gaussian.n
               st.Gaussian.mean_dist st.Gaussian.max_dist];
             VPart { p with gauss = Some g })
    | "gaussian_optimize" ->
        (* multi-view colour fit, known geometry/cameras.
           Manifest lines:
             [holdout] image cx cy cz lx ly lz fov [ortho_h]
           image paths resolve beside the manifest.  SH
           coefficients of the layer's degree are fitted;
           geometry/opacity/cameras are not. *)
        let g = need_gauss () in
        let path = str_arg "path" in
        let lines =
          try
            let ic = open_in path in
            let acc = ref [] in
            (try while true do
               acc := input_line ic :: !acc
             done with End_of_file -> ());
            close_in ic; List.rev !acc
          with Sys_error _ ->
            failwith (Printf.sprintf
              "%s: gaussian_optimize: can't read manifest %s"
              (pos_str !call_at) path) in
        let dir = Filename.dirname path in
        let views = ref [] in
        List.iteri (fun ln line ->
          let line = String.trim line in
          if line <> "" && line.[0] <> '#' then begin
            let toks = String.split_on_char ' ' line
              |> List.filter (fun t -> t <> "") in
            let (holdout, toks) = match toks with
              | "holdout" :: rest -> (true, rest)
              | _ -> (false, toks) in
            let bad () = failwith (Printf.sprintf
              "%s: gaussian_optimize: manifest line %d: \
               expected [holdout] image cx cy cz lx ly lz \
               fov [ortho_h]" (pos_str !call_at) (ln + 1)) in
            match toks with
            | img :: nums when List.length nums = 7
                               || List.length nums = 8 ->
                let f = List.map (fun t ->
                  match float_of_string_opt t with
                  | Some x when Float.is_finite x -> x
                  | _ -> bad ()) nums in
                let (cx, cy, cz, lx, ly, lz, fov, ortho) =
                  match f with
                  | [a;b;c;d;e;h;i] -> (a,b,c,d,e,h,i,0.)
                  | [a;b;c;d;e;h;i;j] -> (a,b,c,d,e,h,i,j)
                  | _ -> bad () in
                if fov <= 0. || fov >= 180. then bad ();
                if cx = lx && cy = ly && cz = lz then
                  failwith (Printf.sprintf
                    "%s: gaussian_optimize: manifest line %d: \
                     camera position equals look target"
                    (pos_str !call_at) (ln + 1));
                let img_path =
                  if Sys.file_exists img then img
                  else Filename.concat dir img in
                if not (Sys.file_exists img_path) then
                  failwith (Printf.sprintf
                    "%s: gaussian_optimize: reference image \
                     not found: %s" (pos_str !call_at) img);
                let (w, h, px) = load_picture ~srgb:true img_path in
                let ref_img = Array.make (w * h * 3) 0. in
                Array.iteri (fun i c ->
                  ref_img.(i * 3) <- c.Math.x;
                  ref_img.(i * 3 + 1) <- c.Math.y;
                  ref_img.(i * 3 + 2) <- c.Math.z) px;
                views := { Gaussian.cam = Gaussian.camera_of
                             ~pos:(Math.v3 cx cy cz)
                             ~look:(Math.v3 lx ly lz)
                             ~fov_deg:fov ~ortho_h:ortho ~h;
                           ref_img; w; h; holdout } :: !views
            | _ -> bad ()
          end) lines;
        let views = List.rev !views in
        if views = [] then
          failwith (Printf.sprintf
            "%s: gaussian_optimize: manifest %s has no views"
            (pos_str !call_at) path);
        let rounds = int_of_float (kwnum kwargs "rounds" 50.) in
        let lr = kwnum kwargs "lr" 0.1 in
        let threads = int_of_float (kwnum kwargs "threads" 8.) in
        let (g, st) = Gaussian.optimize g views ~rounds ~lr
            ~threads ~bg:(Math.v3 0.12 0.12 0.14) in
        scene.log <- scene.log @ [Printf.sprintf
          "gaussian_optimize: views=%d train=%d holdout=%d \
           rounds=%d train_psnr=%.2f->%.2f \
           holdout_psnr=%.2f->%.2f %.2fs"
          st.Gaussian.views st.Gaussian.train_views
          st.Gaussian.holdout_views st.Gaussian.rounds
          st.Gaussian.train_psnr_before
          st.Gaussian.train_psnr_after
          st.Gaussian.holdout_psnr_before
          st.Gaussian.holdout_psnr_after
          st.Gaussian.seconds];
        VPart { p with gauss = Some g }
    | "gaussian_lowpoly" ->
        let g = need_gauss () in
        let (lo, hi) = Gaussian.bbox g in
        let diag = Math.len (Math.sub hi lo) in
        let cell = kwnum kwargs "cell" (diag /. 72.) in
        let iso = kwnum kwargs "iso" 0. in
        let (m, f, before, chk, iso_used) =
          Gaussian.lowpoly g ~cell ~iso in
        scene.log <- scene.log @ [Printf.sprintf
          "gaussian_lowpoly: cell=%g iso=%g before[%s] after[%s]"
          cell iso_used (Gaussian.check_string before)
          (Gaussian.check_string chk)];
        (* register the clay field so sculpt inherits this
           cell (P0-A) and zero-strength stays identity *)
        clay_field_cache := (m, f)
          :: List.filter (fun (m0, _) -> not (m0 == m))
               !clay_field_cache;
        VPart (part_with_mesh_soup
                 { p with sdf = (fun pt -> Sculpt.sample f pt);
                          inst_src = None; skin = [];
                          skin_bind = None }
                 m None)
    | _ -> failwith ("gaussian: unknown op " ^ op)
  with Invalid_argument msg ->
    failwith (pos_str !call_at ^ ": " ^ msg)
(* ---- head unwrap maps: heightmap() / texture() ----
   True cylindrical unwrap around the head axis (face -y,
   z up), not front projection: azimuth theta = atan2(x,-y)
   wraps the whole head -- front 0, ears +-90deg, back
   +-180deg -- and piecewise anchors land theta/z on the
   reference face-unwrap map features (eyes u .39/.61,
   ears u .085/.915, nose/mouth/chin/crown v anchors).
   Sides and back sample the map edges (hair/neck), so the
   whole head is covered; the back seam is unwrapped per
   triangle (u shifted by +-1) so interpolation never
   smears across the map.  center=/scale= move/resize the
   anchor frame for a differently placed/sized head. *)
and head_piecewise anchors x =
  let rec go = function
    | (x0, y0) :: ((x1, y1) :: _ as rest) ->
        if x <= x1 then y0 +. (y1 -. y0) *. (x -. x0) /. (x1 -. x0)
        else go rest
    | [(_, y)] -> y
    | [] -> 0.5 in
  match anchors with
  | (x0, y0) :: _ when x <= x0 -> y0
  | _ -> go anchors
and head_uv kwargs (x, y, z) =
  let (cx, cy, cz) = clay_vec kwargs "center" (0., 0., 0.) in
  let sc = kwnum kwargs "scale" 1. in
  let sc = if sc > 0. then sc else 1. in
  let x = (x -. cx) /. sc and y = (y -. cy) /. sc
  and z = (z -. cz) /. sc in
  let proj = match kw kwargs "projection" VNone with
    | VStr s -> s | _ -> "head" in
  let vtop = head_piecewise
      [(-1.02, 0.99); (-0.62, 0.775); (-0.425, 0.665);
       (-0.20, 0.58); (-0.01, 0.435); (0.10, 0.375);
       (0.55, 0.03)] z in
  let u =
    if proj = "front" then begin
      let ax = abs_float x in
      let u = head_piecewise
          [(0., 0.5); (0.175, 0.61); (0.32, 0.74);
           (0.48, 0.905); (0.60, 0.97)] ax in
      if x < 0. then 1. -. u else u
    end else if proj = "head" || proj = "unwrap"
                || proj = "cylindrical" then begin
      (* azimuth about the head axis, degrees, front = 0 *)
      let th = atan2 x (-. y) *. 180. /. Float.pi in
      let ath = abs_float th in
      let u = head_piecewise
          [(0., 0.5); (19., 0.61); (38., 0.74); (62., 0.845);
           (90., 0.915); (130., 0.965); (180., 1.0)] ath in
      if th < 0. then 1. -. u else u
    end else
      failwith (Printf.sprintf
        "%s: projection must be head (cylindrical unwrap) or front"
        (pos_str !call_at)) in
  (u, vtop)
and map_path op args kwargs key =
  match args, kw kwargs key VNone with
  | VStr path :: _, _ -> path
  | _, VStr path -> path
  | _ -> failwith (Printf.sprintf
           "%s: %s: give the map path, %s(\"file.png\")"
           (pos_str !call_at) op op)
(* heightmap("h.png", amp=, cell=, neutral=): displace the
   clay SDF by the grayscale height map through the head
   unwrap -- bright pushes out, dark pulls in -- sculpting
   nose/ears/lips relief into a plain ellipsoid. *)
and heightmap_apply p args kwargs =
  let path = map_path "heightmap" args kwargs "path" in
  let amp = kwnum kwargs "amp" 0.16 in
  let neutral = kwnum kwargs "neutral" 0.52 in
  (* height is linear: keep both bytes of 16-bit PNGs *)
  let (w, h, read) =
    let data =
      try
        let ic = open_in_bin path in
        let len = in_channel_length ic in
        let data = Bytes.create len in
        really_input ic data 0 len; close_in ic; data
      with Sys_error _ ->
        failwith (Printf.sprintf
          "can't read the picture %s: No such file or directory (os error 2)"
          path) in
    match load_png ~height16:true data with
    | Some (w, h, red) ->
        (w, h, fun i ->
          float_of_int (Bytes.get_uint16_be red (2 * i)) /. 65535.)
    | None ->
        let (w, h, px) = load_picture ~srgb:false path in
        (w, h, fun i -> px.(i).Math.x) in
  let sample u v =
    let fx = (u -. floor u) *. float_of_int w -. 0.5 in
    let fy = v *. float_of_int h -. 0.5 in
    let x0 = int_of_float (floor fx) and y0 = int_of_float (floor fy) in
    let tx = fx -. floor fx and ty = fy -. floor fy in
    let at xx yy =
      let xx = ((xx mod w) + w) mod w in
      let yy = max 0 (min (h - 1) yy) in
      read (yy * w + xx) in
    (at x0 y0 *. (1. -. tx) +. at (x0+1) y0 *. tx) *. (1. -. ty)
    +. (at x0 (y0+1) *. (1. -. tx) +. at (x0+1) (y0+1) *. tx) *. ty in
  let f = clay_field_of_part "heightmap" p kwargs in
  for gz = 0 to f.Sculpt.nz - 1 do
    for gy = 0 to f.Sculpt.ny - 1 do
      for gx = 0 to f.Sculpt.nx - 1 do
        let i = Sculpt.index f gx gy gz in
        let d = f.Sculpt.d.(i) in
        if abs_float d < 0.14 then begin
          let pt = Sculpt.world f gx gy gz in
          let (u, v) = head_uv kwargs pt in
          f.Sculpt.d.(i) <- d -. amp *. (sample u v -. neutral)
        end
      done
    done
  done;
  VPart (clay_part_of_field p f)
(* texture("skin.png", normal="n.png"): assign head-unwrap
   UVs (per-corner soup, back seam unwrapped) and skin
   material -- subsurface scattering, oily clearcoat sheen,
   low roughness -- so it reads skin, not wood/clay.  Eyes
   in the colour map get the same gloss coat. *)
and texture_apply p args kwargs =
  let path = map_path "texture" args kwargs "path" in
  let opt_path key = match kw kwargs key VNone with
    | VStr s -> Some s | _ -> None in
  (match p.mesh with
   | None | Some { Mesh.faces = []; _ } ->
       failwith (Printf.sprintf
         "%s: texture: needs a nonempty part" (pos_str !call_at))
   | Some m ->
  let soup = ref [] in
  List.iter (fun face ->
    match face with
    | a :: b :: rest ->
        let rec fan prev = function
          | [] -> ()
          | c :: tl ->
              let idx = [a; prev; c] in
              let pts = List.map (fun i ->
                let q = m.Mesh.verts.(i) in
                (q.Math.x, q.Math.y, q.Math.z)) idx in
              let uvs = List.map (head_uv kwargs) pts in
              (* unwrap the back seam: shift u by +-1 so the
                 triangle's u span is the short way round *)
              let us = List.map fst uvs in
              let umin = List.fold_left min 2. us
              and umax = List.fold_left max (-1.) us in
              let uvs =
                if umax -. umin > 0.5 then
                  List.map (fun (u, v) ->
                    ((if u < 0.5 then u +. 1. else u), v)) uvs
                else uvs in
              List.iter (fun (x, y, z) ->
                soup := Math.v3 x y z :: !soup) pts;
              List.iter (fun (u, vtop) ->
                (* renderer v: 1 = top of image *)
                soup := Math.v3 u (1. -. vtop) 1. :: !soup) uvs;
              fan c tl in
        fan b rest
    | _ -> ()) m.Mesh.faces;
  let soup = Array.of_list (List.rev !soup) in
  let tex_paths =
    [Some path; opt_path "rough"; opt_path "bump"; None;
     opt_path "normal"; opt_path "sss_map"] in
  let p = part_with_mesh_soup p m (Some soup) in
  VPart { p with
    mat_name = "skin"; shader = "";
    color = kwcolor kwargs "color" (1., 1., 1.);
    tex = Some path; tex_paths; use_uv = true;
    rough = kwnum kwargs "roughness" 0.38;
    metal = 0.;
    clearcoat = kwnum kwargs "clearcoat" 0.35;
    sss = kwnum kwargs "subsurface" 0.85;
    sss_radius = (match kw kwargs "sss_radius" VNone with
      | VVec v -> v | VNum r -> (r, r, r)
      | _ -> (0.012, 0.006, 0.004));
    sss_color = kwcolor kwargs "sss_color" (0.85, 0.35, 0.25);
    bump = kwnum kwargs "bump_strength" 0.6;
    wear = 0.; dirt = 0. })
and clay_primitive args kwargs =
  let shape_name = match args with
    | VStr t :: _ -> t
    | _ -> (match kw kwargs "shape" VNone with
            | VStr t -> t | _ -> "box") in
  let size = clay_vec kwargs "size" (1., 1., 1.) in
  let centre = clay_vec kwargs "at" (0., 0., 0.) in
  let (cx, cy, cz) = centre in
  let (sx, sy, sz) = size in
  let r = kwnum kwargs "r" 0.5 in
  let (sdf, extent) = match shape_name with
    | "box" ->
        ((fun p -> Sculpt.sdf_box centre
                     (sx *. 0.5, sy *. 0.5, sz *. 0.5) p),
         max sx (max sy sz))
    | "sphere" ->
        ((fun p -> Sculpt.sdf_sphere centre r p), r *. 2.)
    | "ellipsoid" ->
        ((fun p -> Sculpt.sdf_ellipsoid centre
                     (sx *. 0.5, sy *. 0.5, sz *. 0.5) p),
         max sx (max sy sz))
    | _ -> failwith (Printf.sprintf
             "%s: clay: shape must be box, sphere or ellipsoid"
             (pos_str !call_at)) in
  let cell = kwnum kwargs "cell" (extent /. 56.) in
  if not (cell > 0.) then
    failwith (pos_str !call_at ^ ": clay: cell must be above 0");
  let half = extent *. 0.5 +. cell *. 3. in
  let n = int_of_float (ceil (2. *. half /. cell)) + 1 in
  if n * n * n > 2_000_000 then
    failwith (pos_str !call_at
              ^ ": clay: grid too large, raise cell");
  let f = Sculpt.make ~nx:n ~ny:n ~nz:n
      ~origin:(cx -. half, cy -. half, cz -. half) ~cell in
  Sculpt.init_sdf f sdf;
  match mk_part (fun pt -> Sculpt.sample f pt) with
  | VPart p -> VPart (clay_part_of_field p f)
  | v -> v
and mesh_map p f =
  match p.mesh with
  | None -> None
  | Some m -> Some { m with Mesh.verts =
      Array.map (fun q -> let (x,y,z) = f (q.Math.x, q.Math.y, q.Math.z) in
        Math.v3 x y z) m.Mesh.verts }
(* Direct vertex transforms for the pipe ops a comprehension
   applies per instance (move/scale in tree_real): same float
   operations as mesh_map with vadd/vscale, without the tuple
   round-trip per vertex. *)
and mesh_move p (dx,dy,dz) =
  match p.mesh with
  | None -> None
  | Some m -> Some { m with Mesh.verts =
      Eval_kernel.transform m.Mesh.verts 0 [| dx; dy; dz |] }
and mesh_scale p (sx,sy,sz) =
  match p.mesh with
  | None -> None
  | Some m -> Some { m with Mesh.verts =
      Eval_kernel.transform m.Mesh.verts 1 [| sx; sy; sz |] }
(* ---- stale-mesh repair: mesh algorithms copied from upstream
   ops.rt / csg.rt / mend.rt / inset.rt / render.rt (value noise),
   wired into the pipe ops below so part.mesh always matches the
   semantics; the SDF is kept in sync alongside. ---- *)
and mesh_xform (m : Mesh.mesh) f =
  { m with Mesh.verts = Array.map f m.Mesh.verts }
and mesh_flip_faces (m : Mesh.mesh) =
  { m with Mesh.faces = List.map List.rev m.Mesh.faces }
and mesh_watertight m = (Mesh.report m).Mesh.watertight
and boxes_overlap (alo, ahi) (blo, bhi) pad =
  alo.Math.x <= bhi.Math.x +. pad && blo.Math.x <= ahi.Math.x +. pad
  && alo.Math.y <= bhi.Math.y +. pad && blo.Math.y <= ahi.Math.y +. pad
  && alo.Math.z <= bhi.Math.z +. pad && blo.Math.z <= ahi.Math.z +. pad
(* csg.rt union_all / all_apart *)
and union_all parts =
  match parts with
  | [] -> Mesh.empty
  | [p] -> p
  | _ ->
      let apart =
        List.length parts > 2
        && (let boxes = ref [] and ok = ref true in
            List.iter (fun p ->
              if !ok then begin
                let (l, h) = Mesh.bbox p in
                List.iter (fun (a, b) ->
                  let pad = 1e-6 *. (1. +. Math.len (Math.sub h l)
                                     +. Math.len (Math.sub b a)) in
                  if boxes_overlap (l, h) (a, b) pad then ok := false)
                  !boxes;
                if List.length !boxes > 1023 || p.Mesh.faces = []
                then ok := false;
                boxes := (l, h) :: !boxes
              end) parts;
            !ok) in
      if apart then Mesh.append_many parts
      else begin
        let rec round = function
          | [] -> []
          | [a] -> [a]
          | a :: b :: rest ->
              Csg.boolean a b Csg.Union :: round rest in
        let rec go = function
          | [p] -> p
          | ps -> go (round ps) in
        go parts
      end
(* union_all with UV soups (Csg.union_all_uv: all_apart refuses
   UV parts, pairwise unions uv_with) *)
and union_all_uv parts = Csg.union_all_uv parts
(* upstream 1.4: copies of an open (thin) part stay whole:
   concatenated, never boolean-unioned *)
and join_copies_uv parts =
  let verts = ref [] and faces = ref [] and soup = ref [] in
  List.iter (fun ((m : Mesh.mesh), s0) ->
    let base = List.length !verts in
    verts := !verts @ Array.to_list m.Mesh.verts;
    faces := !faces @ List.map (List.map (fun i -> i + base)) m.Mesh.faces;
    match s0 with
    | Some s1 -> soup := !soup @ Array.to_list s1
    | None -> ()) parts;
  ({ Mesh.verts = Array.of_list !verts; Mesh.faces = !faces },
   if !soup = [] then None else Some (Array.of_list !soup))
and copies_uv p parts =
  if p.thin then join_copies_uv parts else union_all_uv parts
and mesh_axis_comp p = function
  | 0 -> p.Math.x | 1 -> p.Math.y | _ -> p.Math.z
and mesh_put_axis p a x =
  match a with
  | 0 -> Math.v3 x p.Math.y p.Math.z
  | 1 -> Math.v3 p.Math.x x p.Math.z
  | _ -> Math.v3 p.Math.x p.Math.y x
(* ops.rt align *)
and mesh_align (m : Mesh.mesh) axis mode val_ =
  let (lo, hi) = Mesh.bbox m in
  let cur = match mode with
    | 0 -> mesh_axis_comp lo axis
    | 2 -> mesh_axis_comp hi axis
    | _ -> (mesh_axis_comp lo axis +. mesh_axis_comp hi axis) *. 0.5 in
  let d = val_ -. cur in
  Mesh.translate m (mesh_put_axis Math.zero axis d)
(* mesh.rt split_warped (Mesh.splits / quad_halves already copied) *)
and split_warped (m : Mesh.mesh) =
  let ws = Mesh.splits m in
  let faces = ref [] in
  List.iteri (fun i f ->
    let w = ws.(i) in
    if w = 1 || w = 2 then begin
      let ((a1,a2,a3), (b1,b2,b3)) = Mesh.quad_halves f w in
      faces := [b1;b2;b3] :: [a1;a2;a3] :: !faces
    end else faces := f :: !faces) m.Mesh.faces;
  { m with Mesh.faces = List.rev !faces }
(* ops.rt solve3 / turned / offset_raw / offset_inward *)
and solve3 a r =
  let det = a.(0).(0) *. (a.(1).(1) *. a.(2).(2) -. a.(1).(2) *. a.(2).(1))
    -. a.(0).(1) *. (a.(1).(0) *. a.(2).(2) -. a.(1).(2) *. a.(2).(0))
    +. a.(0).(2) *. (a.(1).(0) *. a.(2).(1) -. a.(1).(1) *. a.(2).(0)) in
  if abs_float det < 1e-12 then None
  else
    let dx = r.(0) *. (a.(1).(1) *. a.(2).(2) -. a.(1).(2) *. a.(2).(1))
      -. a.(0).(1) *. (r.(1) *. a.(2).(2) -. a.(1).(2) *. r.(2))
      +. a.(0).(2) *. (r.(1) *. a.(2).(1) -. a.(1).(1) *. r.(2)) in
    let dy = a.(0).(0) *. (r.(1) *. a.(2).(2) -. a.(1).(2) *. r.(2))
      -. r.(0) *. (a.(1).(0) *. a.(2).(2) -. a.(1).(2) *. a.(2).(0))
      +. a.(0).(2) *. (a.(1).(0) *. r.(2) -. r.(1) *. a.(2).(0)) in
    let dz = a.(0).(0) *. (a.(1).(1) *. r.(2) -. r.(1) *. a.(2).(1))
      -. a.(0).(1) *. (a.(1).(0) *. r.(2) -. r.(1) *. a.(2).(0))
      +. r.(0) *. (a.(1).(0) *. a.(2).(1) -. a.(1).(1) *. a.(2).(0)) in
    Some (Math.v3 (dx /. det) (dy /. det) (dz /. det))
and turned (m : Mesh.mesh) (o : Mesh.mesh) tol =
  if Mesh.volume m *. Mesh.volume o < 0. then 1.
  else begin
    let bad = ref 0. and all = ref 1e-300 in
    List.iter (fun f ->
      let n = Mesh.face_normal m f in
      match f with
      | [] -> ()
      | i0 :: rest ->
          let p = o.Mesh.verts.(i0) in
          let s = ref 0. in
          let rec go = function
            | a :: (b :: _ as tl) ->
                s := !s +. Math.dot
                  (Math.cross (Math.sub o.Mesh.verts.(a) p)
                     (Math.sub o.Mesh.verts.(b) p)) n;
                go tl
            | _ -> () in
          go rest;
          all := !all +. abs_float !s;
          if !s < -. tol *. tol then bad := !bad -. !s) m.Mesh.faces;
    !bad /. !all
  end
and offset_raw (m : Mesh.mesh) t top tol =
  let n = Array.length m.Mesh.verts in
  let vn = Array.make n [] in
  List.iter (fun f ->
    let fnrm = Mesh.face_normal m f in
    List.iter (fun vi ->
      if not (List.exists (fun q -> Math.dot q fnrm > 0.9999) vn.(vi))
      then vn.(vi) <- fnrm :: vn.(vi)) f) m.Mesh.faces;
  let out_verts = Array.copy m.Mesh.verts in
  for i = 0 to n - 1 do
    let p = m.Mesh.verts.(i) and ns = vn.(i) in
    if ns <> [] then begin
      let avg = List.fold_left Math.add Math.zero ns in
      (* upstream: regularized toward the average-normal offset,
         reg x100 until the move is within far or reg > most *)
      let far = 4. *. t *. t
                *. float (List.length ns * List.length ns)
                /. max (Math.len2 avg) 0.01 in
      let guess = Math.sub p (Math.mul (Math.norm avg) t) in
      let reg = ref 1e-10 and done_ = ref false in
      while not !done_ do
        let a = Array.make_matrix 3 3 0. and r = Array.make 3 0. in
        List.iter (fun q ->
          let d = if q.Math.z > 0.999 && abs_float (p.Math.z -. top) < tol
                  then Math.dot q p +. t else Math.dot q p -. t in
          let qa = [| q.Math.x; q.Math.y; q.Math.z |] in
          for u = 0 to 2 do
            for v = 0 to 2 do
              a.(u).(v) <- a.(u).(v) +. qa.(u) *. qa.(v)
            done;
            r.(u) <- r.(u) +. qa.(u) *. d
          done) ns;
        let ga = [| guess.Math.x; guess.Math.y; guess.Math.z |] in
        for u = 0 to 2 do
          a.(u).(u) <- a.(u).(u) +. !reg;
          r.(u) <- r.(u) +. !reg *. ga.(u)
        done;
        let x = match solve3 a r with Some q -> q | None -> guess in
        out_verts.(i) <- x;
        if !reg > 0.1 || Math.len2 (Math.sub x p) <= far
        then done_ := true
        else reg := !reg *. 100.
      done
    end
  done;
  let adj = Array.make n [] in
  List.iter (fun f ->
    let fa = Array.of_list f and k = List.length f in
    for j = 0 to k - 1 do
      let a = fa.(j) and b = fa.((j + 1) mod k) in
      adj.(a) <- b :: adj.(a);
      adj.(b) <- a :: adj.(b)
    done) m.Mesh.faces;
  let moved = ref [] in
  for i = 0 to n - 1 do
    match vn.(i) with
    | [n0; n1] ->
        let e = Math.norm (Math.cross n0 n1) in
        let corner d =
          let cur = ref i and steps = ref 0 and result = ref None in
          while !result = None && !steps < n do
            incr steps;
            let pc = m.Mesh.verts.(!cur) in
            let nxt = ref (-1) in
            List.iter (fun b ->
              if Math.dot (Math.norm (Math.sub m.Mesh.verts.(b) pc)) d
                 > 1. -. 1e-9 then nxt := b) adj.(!cur);
            if !nxt < 0 then result := Some (-1)
            else begin
              let nb = vn.(!nxt) in
              if List.length nb <> 2
                 || List.exists (fun q -> Math.dot q n0 < 0.9999
                                          && Math.dot q n1 < 0.9999) nb
              then result := Some !nxt
              else cur := !nxt
            end
          done;
          (match !result with Some k when k >= 0 -> Some k | _ -> None) in
        (match corner (Math.neg e), corner e with
         | Some ca, Some cb ->
             let pa = m.Mesh.verts.(ca) in
             let ab = Math.sub m.Mesh.verts.(cb) pa in
             let l2 = Math.len2 ab in
             if l2 > 1e-24 then begin
               let s = Math.dot (Math.sub m.Mesh.verts.(i) pa) ab /. l2 in
               let qa = out_verts.(ca) in
               moved := (i, Math.add qa
                           (Math.mul (Math.sub out_verts.(cb) qa) s))
                        :: !moved
             end
         | _ -> ())
    | _ -> ()
  done;
  List.iter (fun (vi, q) -> out_verts.(vi) <- q) !moved;
  { m with Mesh.verts = out_verts }
and offset_inward (m : Mesh.mesh) t =
  let out = offset_raw m t 0. (-1.) in
  let (lo, hi) = Mesh.bbox out in
  let tol = 1e-6 *. max 1. (Math.len (Math.sub hi lo)) in
  let ok = turned m out tol < 0.02 in
  (Mesh.weld out tol, ok)
(* ops.rt catmull_clark / subsurf *)
and catmull_clark (m : Mesh.mesh) crease =
  let nv = Array.length m.Mesh.verts in
  let ct = if crease > 0. then cos (crease *. Float.pi /. 180.) else -2. in
  let sides = ref [] in
  List.iteri (fun fi f ->
    let fa = Array.of_list f and k = List.length f in
    for j = 0 to k - 1 do
      let a = fa.(j) and b = fa.((j + 1) mod k) in
      sides := (min a b, max a b, fi) :: !sides
    done) m.Mesh.faces;
  let sides = Array.of_list (List.sort compare !sides) in
  let ekeys = ref [] and efaces = ref [] in
  let i = ref 0 in
  while !i < Array.length sides do
    let (a, b, f0) = sides.(!i) in
    if !i + 1 < Array.length sides
       && (let (a2, b2, _) = sides.(!i + 1) in a2 = a && b2 = b) then begin
      ekeys := (a, b) :: !ekeys;
      efaces := (f0, (let (_, _, f1) = sides.(!i + 1) in f1)) :: !efaces;
      i := !i + 2
    end else begin
      ekeys := (a, b) :: !ekeys;
      efaces := (f0, -1) :: !efaces;
      incr i
    end
  done;
  let ekeys = Array.of_list (List.rev !ekeys) in
  let efaces = Array.of_list (List.rev !efaces) in
  let faces_arr = Array.of_list m.Mesh.faces in
  let fpts = Array.map (fun f ->
    Math.mul (List.fold_left (fun acc i ->
                Math.add acc m.Mesh.verts.(i)) Math.zero f)
      (1. /. float (List.length f))) faces_arr in
  let epts = Array.mapi (fun e (a, b) ->
    let (f0, f1) = efaces.(e) in
    let pa = m.Mesh.verts.(a) and pb = m.Mesh.verts.(b) in
    if f1 < 0
       || (crease > 0.
           && Math.dot (Mesh.face_normal m faces_arr.(f0))
                (Mesh.face_normal m faces_arr.(f1)) < ct) then begin
      efaces.(e) <- (f0, -1);
      Math.mul (Math.add pa pb) 0.5
    end else
      Math.mul (Math.add (Math.add pa pb)
                  (Math.add fpts.(f0) fpts.(f1))) 0.25) ekeys in
  let fsum = Array.make nv Math.zero and fcount = Array.make nv 0 in
  List.iteri (fun fi f ->
    List.iter (fun i ->
      fsum.(i) <- Math.add fsum.(i) fpts.(fi);
      fcount.(i) <- fcount.(i) + 1) f) m.Mesh.faces;
  let esum = Array.make nv Math.zero and ecount = Array.make nv 0 in
  let bsum = Array.make nv Math.zero and boundary = Array.make nv 0 in
  Array.iteri (fun e (a, b) ->
    let mid = Math.mul (Math.add m.Mesh.verts.(a) m.Mesh.verts.(b)) 0.5 in
    esum.(a) <- Math.add esum.(a) mid;
    esum.(b) <- Math.add esum.(b) mid;
    ecount.(a) <- ecount.(a) + 1;
    ecount.(b) <- ecount.(b) + 1;
    if snd efaces.(e) < 0 then
      List.iter (fun v ->
        boundary.(v) <- boundary.(v) + 1;
        bsum.(v) <- Math.add bsum.(v) mid) [a; b]) ekeys;
  let verts = ref [] and nv2 = ref 0 in
  let add_vert p = verts := p :: !verts; incr nv2; !nv2 - 1 in
  for i = 0 to nv - 1 do
    let p = m.Mesh.verts.(i) in
    let n = float fcount.(i) and k = boundary.(i) in
    ignore (add_vert
      (if fcount.(i) = 0 || k > 2 || (k > 0 && crease <= 0.) then p
       else if k = 2 then Math.add (Math.mul bsum.(i) 0.25)
                            (Math.mul p 0.5)
       else if k = 1 then Math.mul (Math.add bsum.(i) p) 0.5
       else
         let fa = Math.mul fsum.(i) (1. /. n) in
         let r = Math.mul esum.(i) (1. /. float ecount.(i)) in
         Math.mul (Math.add (Math.add fa (Math.mul r 2.))
                     (Math.mul p (n -. 3.))) (1. /. n)))
  done;
  let fbase = !nv2 in
  Array.iter (fun p -> ignore (add_vert p)) fpts;
  let ebase = !nv2 in
  Array.iter (fun p -> ignore (add_vert p)) epts;
  let find_edge a b =
    let key = (min a b, max a b) in
    let lo = ref 0 and hi = ref (Array.length ekeys) in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if ekeys.(mid) < key then lo := mid + 1 else hi := mid
    done;
    !lo in
  let faces = ref [] in
  List.iteri (fun fi f ->
    let fa = Array.of_list f and k = List.length f in
    for j = 0 to k - 1 do
      let prev = fa.((j + k - 1) mod k) and cur = fa.(j)
      and next = fa.((j + 1) mod k) in
      faces := [cur; ebase + find_edge cur next; fbase + fi;
                ebase + find_edge prev cur] :: !faces
    done) m.Mesh.faces;
  { Mesh.verts = Array.of_list (List.rev !verts);
    faces = List.rev !faces }
and subsurf_mesh (m : Mesh.mesh) levels crease =
  let cur = ref m in
  for _ = 1 to levels do cur := catmull_clark !cur crease done;
  !cur
(* ops.rt deform_grid / longest_edge / deform / deform_curve;
   mend.rt roughen with render.rt value-noise fbm *)
and deform_grid (m : Mesh.mesh) tv ts n tol =
  let verts = ref [] and nv = ref 0 and faces = ref [] in
  let add_vert p = verts := p :: !verts; incr nv; !nv - 1 in
  let grid a b c i j =
    Math.add a (Math.add
      (Math.mul (Math.sub b a) (float i /. float n))
      (Math.mul (Math.sub c a) (float j /. float n))) in
  List.iter (fun (ta, tb, tc) ->
    let a = tv.(ta) and b = tv.(tb) and c = tv.(tc) in
    let ids = Array.make ((n + 1) * (n + 1)) (-1) in
    let id i j =
      let k = i * (n + 1) + j in
      if ids.(k) < 0 then ids.(k) <- add_vert (grid a b c i j);
      ids.(k) in
    for i = 0 to n - 1 do
      for j = 0 to n - 1 - i do
        let p = id i j and q = id (i + 1) j and r = id i (j + 1) in
        faces := [p; q; r] :: !faces;
        if j + i + 1 < n then faces := [q; id (i + 1) (j + 1); r] :: !faces
      done
    done) ts;
  ignore m;
  Mesh.weld { Mesh.verts = Array.of_list (List.rev !verts);
              faces = List.rev !faces } tol
and longest_edge tv ts =
  List.fold_left (fun acc (a, b, c) ->
    max acc (max (Math.len (Math.sub tv.(b) tv.(a)))
               (max (Math.len (Math.sub tv.(c) tv.(b)))
                  (Math.len (Math.sub tv.(a) tv.(c)))))) 0. ts
and deform_steps ntri longest len st =
  let n = ref 1 and longest = ref longest in
  while !n < 16
        && !longest > max (len /. float st) 1e-4 *. 1.15
        && ntri * !n * !n * 4 <= 40000 do
    n := !n * 2;
    longest := !longest *. 0.5
  done;
  !n
and deform_mesh (m : Mesh.mesh) md ax ang k steps c8 =
  let (tv, ts) = Mesh.tri_mesh m in
  let (lo, hi) = Mesh.bbox m in
  let sz = Math.sub hi lo in
  let ax = if md = 4 then 2 else ax mod 3 in
  let l0 = mesh_axis_comp lo ax and len = mesh_axis_comp sz ax in
  let st = if md = 4 then 6
    else if steps > 0 then max steps 2
    else if md = 2 then 12
    else int_of_float (clamp (ceil (abs_float ang *. 2.)) 16. 360.) in
  let st = if md < 3 && steps = 0 && md <> 2
    then min st (max 16 (6000 / max 1 (List.length ts)))
    else st in
  let other = max (mesh_axis_comp sz ((ax + 1) mod 3))
                  (mesh_axis_comp sz ((ax + 2) mod 3)) in
  let o =
    if md < 3 && steps = 0 && len < 0.99 *. other
         && List.length ts <= 50 then begin
      (* Twisting or bending about a short axis: band slices
         leave long faces chorded across the turn and the
         volume drifts, so cut an even grid instead, sized
         to stay under the face budget. *)
      let ntri = max 1 (List.length ts) in
      let n = ref 1 in
      while !n < 16 && ntri * (!n * 2) * (!n * 2) <= 7000 do
        n := !n * 2
      done;
      deform_grid m tv ts !n
        (1e-9 *. (Math.len lo +. Math.len hi +. 1.))
    end else if md = 4 then begin
      let n = deform_steps (List.length ts) (longest_edge tv ts)
                len st in
      deform_grid m tv ts n
        (1e-9 *. (Math.len lo +. Math.len hi +. 1.))
    end else begin
      (* Faces are cut across the axis only: slice every
         triangle by the band planes perpendicular to the
         axis, so a long part twisted about a short axis
         does not explode into a grid. *)
      let verts = ref [] and nv = ref 0 and faces = ref [] in
      let add_vert p = verts := p :: !verts; incr nv; !nv - 1 in
      let clip cax poly plane keep_above =
        let inside p =
          let d = mesh_axis_comp p cax -. plane in
          if keep_above then d >= -1e-12 else d <= 1e-12 in
        let cross p q =
          let dp = mesh_axis_comp p cax -. plane in
          let dq = mesh_axis_comp q cax -. plane in
          let t = if dp = dq then 0. else dp /. (dp -. dq) in
          Math.lerp p q t in
        match poly with
        | [] -> []
        | first :: _ ->
            let out = ref [] in
            let rec go prev = function
              | [] -> ()
              | cur :: rest ->
                  (match inside prev, inside cur with
                   | true, true -> out := cur :: !out
                   | true, false -> out := cross prev cur :: !out
                   | false, true ->
                       out := cur :: cross prev cur :: !out
                   | false, false -> ());
                  go cur rest in
            go first (List.tl poly @ [first]);
            List.rev !out in
      (* About a short axis, also cut across the long axis:
         long faces chorded over the whole length lose
         volume no matter how fine the axis bands are. *)
      let sets =
        if md < 3 && steps = 0 && len < 0.99 *. other then
          let lax = if mesh_axis_comp sz ((ax + 1) mod 3)
                       >= mesh_axis_comp sz ((ax + 2) mod 3)
                    then (ax + 1) mod 3 else (ax + 2) mod 3 in
          let sta = int_of_float
            (clamp (ceil (abs_float ang /. 3.)) 16. 48.) in
          [(ax, sta, l0, len);
           (lax, 8, mesh_axis_comp lo lax,
            mesh_axis_comp sz lax)]
        else [(ax, st, l0, len)] in
      List.iter (fun (ta, tb, tc) ->
        let pieces = ref [[tv.(ta); tv.(tb); tv.(tc)]] in
        List.iter (fun (cax, cst, cl0, clen) ->
          let out = ref [] in
          List.iter (fun poly ->
            for j = 0 to cst - 1 do
              let b0 = cl0 +. clen *. float j /. float cst in
              let b1 = cl0 +. clen *. float (j + 1) /. float cst in
              let q = clip cax (clip cax poly b0 true) b1 false in
              if List.length q >= 3 then out := q :: !out
            done) !pieces;
          pieces := !out) sets;
        List.iter (fun poly ->
          match poly with
          | p0 :: rest when List.length rest >= 2 ->
              let i0 = add_vert p0 in
              let rec fan prev = function
                | [] -> ()
                | q :: tl ->
                    let iq = add_vert q in
                    faces := [i0; prev; iq] :: !faces;
                    fan iq tl in
              fan (add_vert (List.hd rest)) (List.tl rest)
          | _ -> ()) !pieces) ts;
      Mesh.weld { Mesh.verts = Array.of_list (List.rev !verts);
                  faces = List.rev !faces }
        (1e-9 *. (Math.len lo +. Math.len hi +. 1.))
    end in
  let c = Math.lerp lo hi 0.5 in
  let span = max len 1e-6 in
  let g = ang *. Float.pi /. 180. in
  let ia = (ax + 1) mod 3 and ja = (ax + 2) mod 3
  and bx = if ax = 2 then 0 else 2 in
  let verts = Array.map (fun p ->
    let r = Math.sub p c in
    let u = (mesh_axis_comp p ax -. l0) /. span in
    if md = 0 then
      if abs_float g <= 1e-5 then p
      else
        let rad = span /. g in
        let th = mesh_axis_comp r ax /. rad
        and q = rad -. mesh_axis_comp r bx in
        mesh_put_axis
          (mesh_put_axis p ax
             (mesh_axis_comp c ax +. q *. sin th))
          bx (mesh_axis_comp c bx +. rad -. q *. cos th)
    else if md < 3 then
      let (s, cs, sc) =
        if md = 1 then (sin (g *. (u -. 0.5)), cos (g *. (u -. 0.5)), 1.)
        else (0., 1., max (1. +. clamp k (-0.95) 4. *. u) 0.05) in
      let x = mesh_axis_comp r ia and y = mesh_axis_comp r ja in
      mesh_put_axis
        (mesh_put_axis p ia
           (mesh_axis_comp c ia +. (x *. cs -. y *. s) *. sc))
        ja (mesh_axis_comp c ja +. (x *. s +. y *. cs) *. sc)
    else
      let h a = clamp (mesh_axis_comp r a
                       /. max (mesh_axis_comp sz a) 1e-6 +. 0.5) 0. 1. in
      let e a =
        Math.lerp
          (Math.lerp c8.(a) c8.(a + 1) (h 0))
          (Math.lerp c8.(a + 2) c8.(a + 3) (h 0)) (h 1) in
      Math.lerp (e 0) (e 4) (h 2)) o.Mesh.verts in
  Mesh.orient { o with Mesh.verts = verts }
and deform_curve_mesh (m : Mesh.mesh) path ax steps =
  let cln = ref [] and last = ref Math.zero in
  List.iter (fun q ->
    if !cln = [] || Math.len (Math.sub q !last) > 1e-12 then begin
      cln := q :: !cln; last := q
    end) path;
  let cln = Array.of_list (List.rev !cln) in
  let np = Array.length cln in
  if np < 2 then failwith "deform: curve path needs at least 2 points";
  let (tv, ts) = Mesh.tri_mesh m in
  let (lo, hi) = Mesh.bbox m in
  let sz = Math.sub hi lo in
  let ax = ax mod 3 in
  let l0 = mesh_axis_comp lo ax and len = mesh_axis_comp sz ax in
  let st = if steps > 0 then max steps 2
    else if np < 8 then 8 else if np > 24 then 24 else np in
  let n = deform_steps (List.length ts) (longest_edge tv ts) len st in
  let o = deform_grid m tv ts n (1e-9 *. (Math.len sz +. 1.)) in
  let cum = Array.make np 0. in
  for i = 1 to np - 1 do
    cum.(i) <- cum.(i - 1) +. Math.len (Math.sub cln.(i) cln.(i - 1))
  done;
  let total = cum.(np - 1) in
  if total < 1e-6 then failwith "deform: curve path has zero length";
  let turn v a b =
    (* rig.rt Quat::about(axis, angle).turn, via Rodrigues *)
    let axis = Math.cross a b in
    let s = Math.len axis and c = Math.dot a b in
    if s < 1e-12 then v
    else
      let axis = Math.mul axis (1. /. s) in
      let ang = atan2 s c in
      Math.add (Math.add (Math.mul v (cos ang))
                  (Math.mul (Math.cross axis v) (sin ang)))
        (Math.mul axis (Math.dot axis v *. (1. -. cos ang))) in
  let frames = Array.make np (Math.zero, Math.zero) in
  let t0 = Math.norm (Math.sub cln.(1) cln.(0)) in
  let cur_n = ref (Math.norm (Math.cross t0
    (if abs_float t0.Math.z < 0.9 then Math.v3 0. 0. 1.
     else Math.v3 0. 1. 0.))) in
  let cur_b = ref (Math.norm (Math.cross t0 !cur_n)) in
  frames.(0) <- (!cur_n, !cur_b);
  let prev_t = ref t0 in
  for i = 1 to np - 1 do
    let next_t = Math.norm (Math.sub
      cln.(if i + 1 = np then np - 1 else i + 1)
      cln.(if i + 1 = np then np - 2 else i - 1)) in
    cur_n := turn !cur_n !prev_t next_t;
    cur_b := Math.norm (Math.cross next_t !cur_n);
    prev_t := next_t;
    frames.(i) <- (!cur_n, !cur_b)
  done;
  let c = Math.lerp lo hi 0.5 in
  let span_t = max len 1e-6 in
  let (b1, b2) = match ax with
    | 0 -> (Math.v3 0. 1. 0., Math.v3 0. 0. 1.)
    | 1 -> (Math.v3 1. 0. 0., Math.v3 0. 0. 1.)
    | _ -> (Math.v3 1. 0. 0., Math.v3 0. 1. 0.) in
  let verts = Array.map (fun p ->
    let rel = Math.sub p c in
    let u = (mesh_axis_comp p ax -. l0) /. span_t in
    let lx = Math.dot rel b1 and ly = Math.dot rel b2 in
    let target = clamp u 0. 1. *. total in
    let idx = ref 0 in
    while !idx + 2 < np && cum.(!idx + 1) < target do incr idx done;
    let seg = max (cum.(!idx + 1) -. cum.(!idx)) 1e-9 in
    let frac = clamp ((target -. cum.(!idx)) /. seg) 0. 1. in
    let pp = Math.lerp cln.(!idx) cln.(!idx + 1) frac in
    let (n0, bb0) = frames.(!idx) and (n1, bb1) = frames.(!idx + 1) in
    let nn = Math.norm (Math.lerp n0 n1 frac) in
    let nb = Math.norm (Math.lerp bb0 bb1 frac) in
    Math.add pp (Math.add (Math.mul nn lx) (Math.mul nb ly)))
    o.Mesh.verts in
  Mesh.orient { o with Mesh.verts = verts }
and hash3 x y z =
  let open Int64 in
  let h = logxor (logxor (mul x 73856093L) (mul y 19349663L))
            (mul z 83492791L) in
  let h = logxor h (shift_right_logical h 33) in
  let h = mul h 0xff51afd7ed558ccdL in
  let h = logxor h (shift_right_logical h 33) in
  let h = mul h 0xc4ceb9fe1a85ec53L in
  let h = logxor h (shift_right_logical h 33) in
  float_of_int (to_int (logand h 0xFFFFFFL)) /. 16777216.
and value_noise (p : Math.v3) =
  let xi = floor p.Math.x and yi = floor p.Math.y
  and zi = floor p.Math.z in
  let tx = p.Math.x -. xi and ty = p.Math.y -. yi
  and tz = p.Math.z -. zi in
  let smooth t = t *. t *. (3. -. 2. *. t) in
  let fx = smooth tx and fy = smooth ty and fz = smooth tz in
  let x = Int64.of_float xi and y = Int64.of_float yi
  and z = Int64.of_float zi in
  let c000 = hash3 x y z in
  let c100 = hash3 (Int64.add x 1L) y z in
  let c010 = hash3 x (Int64.add y 1L) z in
  let c110 = hash3 (Int64.add x 1L) (Int64.add y 1L) z in
  let c001 = hash3 x y (Int64.add z 1L) in
  let c101 = hash3 (Int64.add x 1L) y (Int64.add z 1L) in
  let c011 = hash3 x (Int64.add y 1L) (Int64.add z 1L) in
  let c111 = hash3 (Int64.add x 1L) (Int64.add y 1L) (Int64.add z 1L) in
  let k1 = c100 -. c000 and k2 = c010 -. c000 and k3 = c001 -. c000 in
  let k4 = c110 -. c010 -. k1 and k5 = c011 -. c001 -. k2 in
  let k6 = c101 -. c001 -. k1 in
  let k7 = c111 -. c011 -. c101 +. c001 -. k4 in
  c000 +. k1 *. fx +. k2 *. fy +. k3 *. fz +. k4 *. fx *. fy
  +. k5 *. fy *. fz +. k6 *. fz *. fx +. k7 *. fx *. fy *. fz
and fbm p oct =
  let s = ref 0. and a = ref 0.5 and q = ref p in
  for _ = 1 to oct do
    s := !s +. !a *. value_noise !q;
    q := Math.add (Math.mul !q 2.03) (Math.v3 1.7 9.2 3.1);
    a := !a *. 0.5
  done;
  !s *. (1. /. (1. -. 2. *. !a))
and roughen_mesh (m : Mesh.mesh) by scale seed octaves n =
  let (tv, ts) = Mesh.tri_mesh m in
  let (lo, hi) = Mesh.bbox m in
  let o =
    if n > 0 then begin
      let long = longest_edge tv ts in
      let k = ceil (long *. float n
                    /. max (Math.len (Math.sub hi lo)) 1e-300) in
      let most = sqrt (200000. /. float (List.length ts)) in
      deform_grid m tv ts
        (int_of_float (clamp k 1. (max most 1.)))
        (Math.len (Math.sub hi lo) *. 1e-9)
    end else m in
  let normals = Array.make (Array.length o.Mesh.verts) Math.zero in
  List.iter (fun f ->
    let d = Mesh.face_normal o f in
    List.iter (fun v -> normals.(v) <- Math.add normals.(v) d) f)
    o.Mesh.faces;
  mesh_xform o (fun p -> p) |> ignore;
  { o with Mesh.verts = Array.mapi (fun i p ->
      let nz = fbm (Math.add (Math.mul p scale)
                      (Math.mul (Math.v3 17.17 31.31 7.77) seed))
                 octaves in
      Math.add p (Math.mul (Math.norm normals.(i))
                    (by *. (nz *. 2. -. 1.)))) o.Mesh.verts }
(* Procedural cloth/leather wrinkles: real geometry displacement
   (subdivided, along vertex normals + drape/pinch tangents),
   not a bump fake. kind: duvet|drape, curtain, cushion (seam
   groove + centre puff), pillow (pinch corners), leather
   (crease lines), fabric (directional folds). amp in metres,
   freq folds per metre, seed varies phase. *)
and wrinkle_mesh (m : Mesh.mesh) kind amp freq seed subdivs =
  let (tv, ts) = Mesh.tri_mesh m in
  let (lo, hi) = Mesh.bbox m in
  let span = Math.sub hi lo in
  let diag = max (Math.len span) 1e-9 in
  let o =
    if subdivs > 0 then begin
      let long = longest_edge tv ts in
      let k = ceil (long *. float subdivs /. diag) in
      let most = sqrt (260000. /. float (max 1 (List.length ts))) in
      deform_grid m tv ts
        (int_of_float (clamp k 1. (max most 1.)))
        (diag *. 1e-9)
    end else m in
  let normals = Array.make (Array.length o.Mesh.verts) Math.zero in
  List.iter (fun f ->
    let d = Mesh.face_normal o f in
    List.iter (fun v -> normals.(v) <- Math.add normals.(v) d) f)
    o.Mesh.faces;
  let ctr = Math.mul (Math.add lo hi) 0.5 in
  let thin = (* thinnest axis index *)
    if span.Math.x <= span.Math.y && span.Math.x <= span.Math.z then 0
    else if span.Math.y <= span.Math.z then 1 else 2 in
  let comp (q : Math.v3) i =
    if i = 0 then q.Math.x else if i = 1 then q.Math.y else q.Math.z in
  let gauss x = exp (-. x *. x) in
  let sharp s = if s >= 0. then s ** 0.65 else -. ((-.s) ** 0.65) in
  { o with Mesh.verts = Array.mapi (fun i q ->
      let n = Math.norm normals.(i) in
      let u = (q.Math.x -. lo.Math.x) /. max span.Math.x 1e-9
      and v = (q.Math.y -. lo.Math.y) /. max span.Math.y 1e-9
      and w = (q.Math.z -. lo.Math.z) /. max span.Math.z 1e-9 in
      let nz a b c = fbm (Math.v3 (a +. seed *. 13.7)
                                  (b +. seed *. 7.1)
                                  (c +. seed *. 3.3)) 3 in
      let (d, tang) = match kind with
        | "duvet" | "drape" ->
            let phase = q.Math.x *. freq
                        +. 1.6 *. nz (q.Math.x*.1.8) (q.Math.y*.1.8) 0. in
            let fold = sharp (sin (2. *. Float.pi *. phase)) in
            let side = sharp (sin (2. *. Float.pi
                                   *. (q.Math.x *. freq *. 1.15
                                       +. 0.8 *. nz q.Math.x 0. q.Math.z))) in
            let mask_top = clamp ((n.Math.z -. 0.1) /. 0.6) 0. 1. in
            let mask_side = clamp ((abs_float n.Math.y -. 0.2) /. 0.6)
                              0. 1. in
            let d = amp *. (mask_top *. (0.8 *. fold
                              +. 0.7 *. (nz (q.Math.x*.3.2)
                                            (q.Math.y*.3.2) 1. -. 0.5))
                            +. mask_side *. 0.9 *. side
                            +. 0.25 *. (nz (q.Math.x*.5.) (q.Math.y*.5.)
                                           q.Math.z -. 0.5)) in
            (* hem sag at the front edge *)
            let sag = if v < 0.14
                      then amp *. 1.6 *. (0.14 -. v) /. 0.14
                           *. (0.6 +. 0.4 *. fold) else 0. in
            (d, Math.v3 0. 0. (-.sag))
        | "curtain" ->
            let ph = q.Math.x *. freq
                     +. 0.35 *. sin (q.Math.z *. 1.7 +. seed) in
            let fold = sharp (sin (2. *. Float.pi *. ph)) in
            let hang = 0.45 +. 0.55 *. (1. -. w) in
            (amp *. fold *. hang
             +. amp *. 0.3 *. (nz (q.Math.x*.4.) 0. q.Math.z -. 0.5),
             Math.v3 (amp *. 0.35 *. cos (2. *. Float.pi *. ph)
                      *. hang) 0. 0.)
        | "cushion" ->
            (* seam groove inset from the perimeter of the two
               wide axes + centre puff + corner pull wrinkles *)
            let (ua, ub) = if thin = 2 then (u, v)
                           else if thin = 1 then (u, w) else (v, w) in
            let e = min (min ua (1. -. ua)) (min ub (1. -. ub)) in
            let seam = gauss ((e -. 0.075) /. 0.028) in
            let puff = sin (Float.pi *. ua) *. sin (Float.pi *. ub) in
            let corner = gauss ((ua -. ub) /. 0.07)
                         +. gauss ((ua +. ub -. 1.) /. 0.07) in
            (amp *. (0.9 *. puff -. 1.15 *. seam
                     -. 0.35 *. corner *. puff
                     +. 0.3 *. (nz (q.Math.x*.6.) (q.Math.y*.6.)
                                   q.Math.z -. 0.5)),
             Math.zero)
        | "pillow" ->
            let (ua, ub) = if thin = 2 then (u, v)
                           else if thin = 1 then (u, w) else (v, w) in
            let pa = abs_float (2. *. ua -. 1.)
            and pb = abs_float (2. *. ub -. 1.) in
            let pinch = min 1. (pa ** 8. +. pb ** 8.) in
            let puff = sin (Float.pi *. ua) *. sin (Float.pi *. ub) in
            let crease = gauss ((ua -. ub) /. 0.055)
                         +. gauss ((ua +. ub -. 1.) /. 0.055) in
            let d = amp *. (1.1 *. puff -. 0.5 *. crease *. pinch
                            +. 0.35 *. (nz (q.Math.x*.5.) (q.Math.y*.5.)
                                           q.Math.z -. 0.5)) in
            (* pull pinched corners toward the mid-plane *)
            let tc = comp ctr thin and qc = comp q thin in
            let pull = (tc -. qc) *. 0.62 *. pinch in
            let tang = if thin = 0 then Math.v3 pull 0. 0.
                       else if thin = 1 then Math.v3 0. pull 0.
                       else Math.v3 0. 0. pull in
            (d, tang)
        | "leather" | "crease" ->
            let creases = ref 0. in
            for k = 0 to 4 do
              let th = (hash3 (Int64.of_int k)
                              (Int64.of_float (seed *. 10.)) 3L)
                       *. Float.pi in
              let off = hash3 (Int64.of_int (k + 9))
                              (Int64.of_float (seed *. 10.)) 5L in
              let s = (q.Math.x *. cos th +. q.Math.z *. sin th)
                      *. freq -. off *. 2. in
              creases := !creases +. gauss (s /. 0.16)
            done;
            (-. amp *. min 1.2 !creases
             +. amp *. 0.35 *. (nz (q.Math.x*.7.) (q.Math.y*.7.)
                                   q.Math.z -. 0.5),
             Math.zero)
        | _ -> (* fabric directional folds *)
            let ph = q.Math.x *. freq
                     +. 1.2 *. nz (q.Math.x*.2.5) (q.Math.y*.2.5) 0. in
            (amp *. (0.8 *. sharp (sin (2. *. Float.pi *. ph))
                     +. 0.5 *. (nz (q.Math.x*.4.) (q.Math.y*.4.)
                                   q.Math.z -. 0.5)),
             Math.zero)
      in
      Math.add (Math.add q (Math.mul n d)) tang) o.Mesh.verts }
(* ops.rt remesh, on Blend's copied voxel_sweep/separate_cells/
   surface_net and Ops.cap_openings (csg.rt): an open part's
   boundary loops are capped with centroid fans before voting,
   so it remeshes as the solid those caps close. Warnings are
   upstream's: a voxel size raised to the 1/128 cap, and parts
   thinner than a voxel (sampled()). *)
and remesh_mesh ?max_genus (m : Mesh.mesh) size =
  let (lo, hi) = Mesh.bbox m in
  let span = Math.sub hi lo in
  let diag = Math.len span in
  if not (Float.is_finite size) || size < 0. then
    failwith "remesh: voxel_size must be finite and nonnegative";
  if not (Float.is_finite diag) || diag <= 0. || m.Mesh.faces = [] then
    failwith "remesh: needs a nonempty part";
  let max_comp = max span.Math.x (max span.Math.y span.Math.z) in
  let h = if size = 0. then diag /. 28.
          else max size (max_comp /. 128.) in
  if not (Float.is_finite (1. /. h)) || h > diag then
    failwith "remesh: voxel size out of range";
  let count d = max 1 (int_of_float (floor (d /. h +. 0.499999999))) + 4 in
  let dims = [| count span.Math.x; count span.Math.y; count span.Math.z |] in
  let step = [| 1; dims.(0); dims.(0) * dims.(1) |] in
  let n = step.(2) * dims.(2) in
  let votes = Array.make n 0 and dist = Array.make n 1. in
  let center = Math.add lo (Math.mul span 0.5) in
  let origin = Math.mul
      (Math.sub (Blend.grid_point dims.(0) dims.(1) dims.(2))
         (Math.v3 1. 1. 1.)) 0.5 in
  let shift = Math.add origin (Math.v3 1.13e-8 2.79e-8 3.71e-8) in
  let grid p =
    Math.add (Math.mul (Math.sub (Math.sub p lo)
                          (Math.mul span 0.5)) (1. /. h)) shift in
  let raw_tris = Array.to_list (Blend.tri_list m) in
  let (closed, raw_tris) =
    if mesh_watertight m then (true, raw_tris)
    else Ops.cap_openings m raw_tris in
  let tris = Array.of_list
      (List.map (fun (a, b, c) -> (grid a, grid b, grid c)) raw_tris) in
  let simple = ref true in
  for a = 0 to 2 do
    if not (Blend.voxel_sweep tris dims step a votes dist)
    then simple := false
  done;
  if not (Blend.separate_cells step votes dist) then
    failwith "remesh: ambiguous cells, try a smaller voxel_size";
  (* ops.rt sampled(): every triangle has a sample inside the
     solid within two voxels of its second corner *)
  let sampled =
    Array.for_all (fun (_, b, _) ->
      let rec go i =
        if i >= 125 then false
        else begin
          let q = Math.sub
              (Math.add b (Blend.grid_point (i mod 5) (i / 5 mod 5)
                             (i / 25)))
              (Math.v3 1.5 1.5 1.5) in
          let sat x = max 0 (int_of_float x) in
          let at = sat q.Math.x + sat q.Math.y * step.(1)
                   + sat q.Math.z * step.(2) in
          (at < Array.length votes && votes.(at) > 1) || go (i + 1)
        end in
      go 0) tris in
  let thin = ref (closed && not sampled) in
  let out = Blend.surface_net dims step votes dist 0.2 in
  if out.Mesh.faces = [] || not (mesh_watertight out) then
    failwith
      "remesh: no closed surface at this voxel size, try a smaller voxel_size";
  let out = mesh_xform out (fun p -> Math.sub p shift) in
  let out =
    if !simple && closed then begin
      let target = abs_float (Array.fold_left (fun acc (a, b, c) ->
        acc +. Math.dot (Math.sub a shift)
                 (Math.cross (Math.sub b shift) (Math.sub c shift)))
        0. tris) /. 6. in
      let normals = Array.make (Array.length out.Mesh.verts) Math.zero in
      List.iter (fun f ->
        let unit = Mesh.face_normal out f in
        List.iter (fun i ->
          normals.(i) <- Math.add normals.(i) unit) f) out.Mesh.faces;
      let verts = ref out.Mesh.verts in
      let budget = ref 0.45 and iter = ref 0 in
      while !iter < 4 && !budget > 1e-7 do
        let cur = { out with Mesh.verts = !verts } in
        let (vs, ts) = Mesh.tri_mesh cur in
        let volume = Mesh.tri_volume vs ts in
        if !iter = 0 && volume > target *. 2. then thin := true;
        let delta = clamp ((target -. volume) /. Mesh.tri_area vs ts)
                      (-. !budget) !budget in
        if abs_float delta < 1e-7 then budget := 0.
        else begin
          verts := Array.mapi (fun i p ->
            Math.add p (Math.mul (Math.norm normals.(i)) delta)) !verts;
          budget := !budget -. abs_float delta;
          incr iter
        end
      done;
      { out with Mesh.verts = !verts }
    end else out in
  if size > 0. && size < h then
    warn_put "remesh: voxel_size is too fine, 1/128 of the part is used";
  if !thin then
    warn_put "remesh: what is thinner than a voxel is lost or swollen";
  let out = mesh_xform out (fun p -> Math.add (Math.mul p h) center) in
  (* P1-4: fragment + internal cavity shell removal *)
  let (out, cleanup_report) =
    Implicit.cleanup ?max_genus ~drop_cavity:false out in
  ignore cleanup_report;
  out
(* mend.rt scatter + inset.rt picked + lang.rt rand *)
and rand01 i seed = Eval_kernel.rand01 i seed
and scatter_pts (m : Mesh.mesh) n sel seed =
  let picked (nv : Math.v3) =
    if sel = "" then true
    else
      let along = match sel with
        | "all" -> 1. | "top" -> nv.Math.z | "bottom" -> -.nv.Math.z
        | "left" -> -.nv.Math.x | "right" -> nv.Math.x
        | "front" -> -.nv.Math.y | "back" -> nv.Math.y
        | "sides" | "side" -> 1. -. abs_float nv.Math.z
        | _ -> 0. in
      along > 0.7 && Math.len2 nv > 0. in
  let ts = Blend.tri_list m in
  let ends = Array.make (Array.length ts) 0. in
  let area = ref 0. and last = ref 0 in
  Array.iteri (fun i (a, b, c) ->
    let d = Math.cross (Math.sub b a) (Math.sub c a) in
    if picked (Math.norm d) && Math.len d > 0. then begin
      area := !area +. Math.len d;
      last := i
    end;
    ends.(i) <- !area) ts;
  if !area <= 0. then []
  else begin
    let out = ref [] and k = ref 0 in
    for i = 0 to n - 1 do
      let at = !area *. (float i +. rand01 (float (i * 3)) seed)
               /. float n in
      while !k < !last && ends.(!k) <= at do incr k done;
      let (a, b, c) = ts.(!k) in
      let r = sqrt (rand01 (float (i * 3 + 1)) seed)
      and s = rand01 (float (i * 3 + 2)) seed in
      out := Math.add (Math.mul a (1. -. r))
               (Math.add (Math.mul b (r *. (1. -. s)))
                  (Math.mul c (r *. s))) :: !out
    done;
    List.rev !out
  end

and shape_transform kwargs (v : value) : value =
  let p = part_of v in
  let p = p in
  let p = match kw kwargs "rot" VNone with
    | VVec (rx,ry,rz) ->
        let ax = rx*.Float.pi/.180. and ay = ry*.Float.pi/.180.
        and az = rz*.Float.pi/.180. in
        let f = p.sdf in
        let (orx,ory,orz) = p.trot in
        let cax = scos ax and sax = ssin ax
        and cay = scos ay and say = ssin ay
        and caz = scos az and saz = ssin az in
        { p with trot = (orx+.rx, ory+.ry, orz+.rz);
                 axes = turn_axes p.axes (rx, ry, rz);
                 mesh = (match p.mesh with
                   | None -> None
                   | Some m -> Some { m with Mesh.verts =
                       Eval_kernel.transform m.Mesh.verts 2
                         [| cax; sax; cay; say; caz; saz |] });
                 sdf = (fun (x,y,z) ->
            let (x,y,z) = (caz*.x+.saz*.y, -.saz*.x+.caz*.y, z) in
            let (x,y,z) = (cay*.x-.say*.z, y, say*.x+.cay*.z) in
            let (x,y,z) = (x, cax*.y+.sax*.z, -.sax*.y+.cax*.z) in
            f (x,y,z)) }
    | _ -> p in
  let p = match kw kwargs "axis" VNone with
    | VStr "y" ->
        (* upstream orient_axis: rot_x(-90) (x,z,-y), a rotation not a swap *)
        let f = p.sdf in { p with mesh = (match p.mesh with
          | None -> None
          | Some m -> Some { m with Mesh.verts =
              Eval_kernel.transform m.Mesh.verts 3 [||] });
                                  sdf = (fun (x,y,z) -> f (x,-.z,y)) }
    | VStr "x" ->
        (* upstream orient_axis: rot_y(90) (z,y,-x) *)
        let f = p.sdf in { p with mesh = (match p.mesh with
          | None -> None
          | Some m -> Some { m with Mesh.verts =
              Eval_kernel.transform m.Mesh.verts 4 [||] });
                                  sdf = (fun (x,y,z) -> f (-.z,y,x)) }
    | _ -> p in
  (* upstream place(): rot, then z0 (bottom at z0), then at *)
  let p = match kw kwargs "z0" VNone, p.mesh with
    | VNum z0, Some m ->
        let (lo, _) = Mesh.bbox m in
        let dz = z0 -. lo.Math.z in
        let (tx,ty,tz) = p.tpos in
        { p with tpos = (tx, ty, tz +. dz);
                 mesh = Some (Mesh.translate m (Math.v3 0. 0. dz));
                 sdf = sd_move (0.,0.,dz) p.sdf }
    | _ -> p in
  match kw kwargs "at" VNone with
  | VVec off ->
      let (ox,oy,oz) = p.tpos and (dx,dy,dz) = off in
      VPart { p with tpos = (ox+.dx, oy+.dy, oz+.dz);
                     mesh = mesh_move p off;
                     sdf = sd_move off p.sdf }
  | VList offs when p.thin ->
      (* upstream 1.4: copies of an open part stay whole *)
      let p = match p.mesh with
        | None -> p
        | Some m ->
          let verts = ref [] and faces = ref [] and soup = ref [] in
          List.iter (fun (dx,dy,dz) ->
            let tm = Mesh.translate m (Math.v3 dx dy dz) in
            let base = List.length !verts in
            verts := !verts @ Array.to_list tm.Mesh.verts;
            faces := !faces @ List.map
              (List.map (fun i -> i + base)) tm.Mesh.faces;
            (match soup_of_part p with
             | Some s0 -> soup := !soup @ Array.to_list
                 (Mesh.uv_soup_xform m s0 tm)
             | None -> ())) offs;
          let r = { Mesh.verts = Array.of_list !verts;
                    Mesh.faces = !faces } in
          if !soup = [] then { p with mesh = Some r }
          else part_with_mesh_soup p r
                 (Some (Array.of_list !soup)) in
      VPart { p with
        sdf =
        List.fold_left (fun acc off -> sd_union acc (sd_move off p.sdf))
          (fun _ -> 1e9) offs }
  | VList offs ->
      let p = match p.mesh with
        | None -> p
        | Some m ->
          let (r, soup) = union_all_uv (List.map (fun (dx,dy,dz) ->
            let tm = Mesh.translate m (Math.v3 dx dy dz) in
            (tm, (match soup_of_part p with
                  | Some s -> Some (Mesh.uv_soup_xform m s tm)
                  | None -> None))) offs) in
          part_with_mesh_soup p r soup in
      VPart { p with
        sdf =
        List.fold_left (fun acc off -> sd_union acc (sd_move off p.sdf))
          (fun _ -> 1e9) offs }
  | _ -> VPart p

and part_stats (p : part) =
  (* upstream volume/bbox: exact mesh values (1.3.2 volume
     about a mesh vertex); SDF octree only mesh-less *)
  let p = settle_part p in
  match p.mesh with
  | Some m when m.Mesh.faces <> [] ->
    let (lo, hi) = Mesh.bbox m in
    (Mesh.volume m,
     (lo.Math.x, lo.Math.y, lo.Math.z),
     (hi.Math.x, hi.Math.y, hi.Math.z))
  | _ ->
  let vol = ref 0. in
  let mn = ref (1e9,1e9,1e9) and mx = ref (-1e9,-1e9,-1e9) in
  let calls = ref 0 in
  let rec cell cx cy cz half depth =
    incr calls;
    let depth = if !calls > 20000 && half < 0.5 then 0 else depth in
    let d = p.sdf (cx,cy,cz) in
    let diag = half *. 1.7320508 in
    if d > diag then ()
    else if d < -.diag || depth = 0 then begin
      if d < diag then begin
        let frac = if d < -.diag then 1.
          else clamp (0.5 -. d /. (4.*.half)) 0. 1. in
        vol := !vol +. frac *. (2.*.half) ** 3.;
        let (a,b,c) = !mn and (e,f,g) = !mx in
        mn := (min a (cx-.half), min b (cy-.half), min c (cz-.half));
        mx := (max e (cx+.half), max f (cy+.half), max g (cz+.half))
      end
    end else begin
      let h = half /. 2. in
      for dx = -1 to 1 do if dx <> 0 then
        for dy = -1 to 1 do if dy <> 0 then
          for dz = -1 to 1 do if dz <> 0 then
            cell (cx+.float_of_int dx*.h) (cy+.float_of_int dy*.h)
                 (cz+.float_of_int dz*.h) h (depth-1)
          done
        done
      done
    end in
  cell 0. 0. 0. 4. 7;
  (!vol, !mn, !mx)
and section_of_part (p : part) z =
  (* upstream ops::section: cross-section at height z, total
     enclosed area and loop count. At a flat face this is the cut
     just below it: a box has full area at the top, none at the
     bottom. Segments are directed by winding, ridge segments
     appearing both ways cancel, endpoints union by mesh-edge key
     (no distance test), signed area about a contour point.
     Mesh-less parts have no section (0, 0). *)
  match p.mesh with
  | None -> (0., 0)
  | Some m ->
    let (vs, ts) = Mesh.tri_mesh m in
    (* corners left on the plane but for rounding count as
       on it (upstream section tolerance) *)
    let zlo = ref 1e300 and zhi = ref (-1e300) in
    Array.iter (fun v ->
      zlo := min !zlo v.Math.z; zhi := max !zhi v.Math.z) vs;
    let eps = 1e-9 *. (1. +. abs_float z +. (!zhi -. !zlo)) in
    let below vz = vz < z -. eps in
    let on_plane vz = abs_float (vz -. z) <= eps in
    let pts = ref [] and keys = ref [] in
    let flat = ref [] in (* (edge key, segment index) *)
    let pkey u v =
      let (a, b) = if u < v then (u, v) else (v, u) in
      (a, b) in
    List.iter (fun (i0, i1, i2) ->
      let t = [| i0; i1; i2 |] in
      begin
        let ends = Array.make 2 ((0.,0.,0.), 0, 0) in
        for i = 0 to 2 do
          let a = t.(i) and b = t.((i + 1) mod 3) in
          let up = below vs.(a).Math.z in
          if up <> below vs.(b).Math.z then begin
            let (low, high) = if up then (a, b) else (b, a) in
            let lo = vs.(low) and hi = vs.(high) in
            ends.(if up then 1 else 0) <-
              if on_plane hi.Math.z then
                ((hi.Math.x, hi.Math.y, hi.Math.z), high, high)
              else
                let f = (z -. lo.Math.z) /. (hi.Math.z -. lo.Math.z) in
                ((lo.Math.x +. (hi.Math.x -. lo.Math.x) *. f,
                  lo.Math.y +. (hi.Math.y -. lo.Math.y) *. f,
                  lo.Math.z +. (hi.Math.z -. lo.Math.z) *. f), low, high)
          end
        done;
        let ((pa, u, v), (pb, x, y)) = (ends.(0), ends.(1)) in
        if not (u = x && v = y) then begin
          if u = v && x = y then
            flat := (pkey u x, List.length !pts / 2) :: !flat;
          pts := pb :: pa :: !pts;
          keys := pkey x y :: pkey u v :: !keys
        end
      end) ts;
    let pts = Array.of_list (List.rev !pts) in
    let keys = Array.of_list (List.rev !keys) in
    let n = Array.length pts / 2 in
    let skip = Array.make n false in
    (* cancel ridge segments appearing in both directions *)
    let flat = List.sort (fun (a, _) (b, _) -> compare a b) !flat in
    let rec cancel = function
      | (ka, j) :: ((kb, k) :: _ as rest) ->
          if ka = kb && keys.(j * 2) <> keys.(k * 2) then begin
            skip.(j) <- true; skip.(k) <- true
          end;
          cancel rest
      | _ -> () in
    cancel flat;
    (* union segments sharing an endpoint key *)
    let parent = Array.init n (fun i -> i) in
    let rec find i =
      if parent.(i) = i then i
      else (parent.(i) <- find parent.(i); parent.(i)) in
    let order = Array.init (Array.length keys) (fun i -> i) in
    Array.sort (fun a b -> compare keys.(a) keys.(b)) order;
    let prev = ref None in
    Array.iter (fun j ->
      let k = j / 2 in
      if not skip.(k) then begin
        (match !prev with
         | Some (last, pj) when keys.(j) = last ->
             parent.(find (pj / 2)) <- find k
         | _ -> ());
        prev := Some (keys.(j), j)
      end) order;
    let area = ref 0. and loops = ref 0 in
    for i = 0 to n - 1 do
      if not skip.(i) then begin
        let r = find i in
        if r = i then incr loops;
        let (px, py, _) = pts.(r * 2) in
        let (ax, ay, _) = pts.(i * 2) in
        let (bx, by, _) = pts.(i * 2 + 1) in
        area := !area +. (ax -. px) *. (by -. py)
                        -. (ay -. py) *. (bx -. px)
      end
    done;
    (abs_float (!area *. 0.5), !loops)
and gap_fast (a : Mesh.mesh) (b : Mesh.mesh) =
  (* upstream gauge.rt gap(): -1e-6 where the parts share
     room (boolean intersect volume), else the least surface
     distance.  A heuristic containment test false-positives
     on concave parts: a pin inside its clearance hole read
     as overlap (examples/sketch_hinge). *)
  Gauge.gap a b
and gap_on_way_fast (a : Mesh.mesh) (b : Mesh.mesh) end_ steps more to_ =
  let more = if end_ < 0. then -.more else more in
  let best = ref (1e300, 0.) in
  let i = ref 0 and stop = ref false in
  while !i < steps + 3 && not !stop do
    let t =
      if !i = 0 then -.more
      else if !i > steps + 1 then end_ +. more
      else end_ *. float_of_int (!i - 1) /. float_of_int steps in
    let m = { a with Mesh.verts = Array.map (fun p -> to_ p t) a.Mesh.verts } in
    let d = gap_fast m b in
    if d < fst !best then best := (d, t);
    if d <= 0. then stop := true;
    incr i
  done;
  !best

(* ---- rig wiring: skeleton/pose/cycle/reach/bone/bind go through
   Rig/Anim (src/rig.ml, src/anim.ml, copied from upstream rig.rt /
   anim.txt + the lang.rt driver), exact weights and motions. ---- *)
and rig_fail (msg : string) : 'a =
  failwith (Printf.sprintf "%s: %s" (pos_str !call_at) msg)
and env_num name d =
  match env_get name with Some (VNum x) -> x | _ -> d
and bone_spec_of_value v =
  match v with
  | VItems (VStr n :: rest) ->
      let pt = function
        | VVec (x,y,z) -> Some (Math.v3 x y z)
        | _ -> None in
      let head = match rest with h :: _ -> pt h | [] -> None in
      let tail = match rest with _ :: t :: _ -> pt t | _ -> None in
      let parent = match rest with
        | _ :: _ :: VStr u :: _ -> if u = "" then None else Some u
        | _ :: _ :: VNum 0. :: _ -> None
        | _ :: _ :: _ :: _ -> Some "not a parent"
        | _ -> None in
      let socket = match rest with
        | _ :: _ :: _ :: VStr "socket" :: _ -> true | _ -> false in
      Some (n, head, tail, parent, socket)
  | _ -> None
and bone_specs_of_value = function
  | VItems items ->
      List.map (fun v ->
        match bone_spec_of_value v with
        | Some spec -> spec
        | None -> ("", None, None, None, false)) items
  | _ -> []
and turn_of_value = function
  | VNum d -> Rig.Deg d
  | VVec (x,y,z) -> Rig.Euler (Math.v3 x y z)
  | _ -> failwith (Printf.sprintf "%s: pose: a turn is degrees or (rx, ry, rz)" (pos_str !call_at))

(* anim.rt Spring::swing: exact for a spring whose rest moves
   evenly. [sag] is where the bone ends come to rest, bones to
   avoid are [radius] thick, [bend] caps the shown bend softly,
   [slide] shifts rather than turns. With [jump] the pose is the
   one a loop starts over with, and goes on as fast as before. *)
and spring_swing ~hz ~damp ~sag ~radius ~bend ~slide
    (r : Rig.rig) (sw : jiggle_swing) h jump last =
  let w = hz *. 2. *. Float.pi in
  let a = damp *. w in
  let wd = w *. sqrt (1. -. damp *. damp) in
  let e = exp (-. a *. h) and c = cos (wd *. h)
  and sn = sin (wd *. h) in
  let avoid = ref [] in
  Array.iteri (fun o b -> if b.does = 2 then avoid := o :: !avoid)
    sw.sw_b;
  let avoid = List.rev !avoid in
  for i = 0 to Rig.bone_count r - 1 do
    let tip = { sw.sw_b.(i) with does = sw.sw_b.(i).does } in
    let up = (Rig.get r i).Rig.up in
    let does =
      if tip.does = 1 then true
      else if up = Rig.root || up >= Array.length sw.sw_b
              || sw.sw_b.(up).does <> 1 then false
      else (tip.does <- 1; true) in
    if does then begin
      let head = Rig.posed r i 0. and to_ = Rig.posed r i 1. in
      if sw.sw_step > 0 && not jump && h > 0. then
        tip.pace <- Math.mul (Math.sub to_ tip.was) (1. /. h);
      (* the first step starts in the motion that is under way *)
      let v = if sw.sw_step = 1 then Math.zero
              else Math.sub tip.v tip.pace in
      let y = Math.sub tip.off sag in
      let q = Math.mul (Math.add v (Math.mul y a)) (1. /. wd) in
      let y1 = Math.mul (Math.add (Math.mul y c) (Math.mul q sn)) e in
      tip.v <- Math.add
          (Math.sub (Math.mul (Math.sub (Math.mul q c)
                                 (Math.mul y sn)) (e *. wd))
             (Math.mul y1 a)) tip.pace;
      let x = ref (Math.add (Math.add to_ y1) sag) in
      List.iter (fun o ->
        begin
          (* out of a capsule around the bone *)
          let p0 = Rig.posed r o 0. in
          let l = Math.sub (Rig.posed r o 1.) p0 in
          let near = Math.add p0
              (Math.mul l (clamp
                 (Math.dot (Math.sub !x p0) l /. Math.len2 l)
                 0. 1.)) in
          let d = Math.sub !x near in
          if Math.len d < radius then
            x := Math.add near (Math.mul (Math.norm d) radius)
        end) avoid;
      if not slide then
        x := Math.add head
            (Math.mul (Math.norm (Math.sub !x head))
               (Math.len (Math.sub to_ head)));
      tip.was <- to_;
      tip.off <- Math.sub !x to_;
      if not last then sw.sw_b.(i) <- tip
      else sw.sw_b.(i).does <- tip.does;
      if not slide then begin
        (* the spring goes on freely; what shows of it nears
           the limit softly *)
        let n = Math.norm (Math.sub to_ head)
        and d = Math.norm (Math.sub !x head) in
        let side = Math.sub d (Math.mul n (Math.dot d n)) in
        let f = atan2 (Math.len side) (Math.dot d n) in
        let f1 = f /. sqrt (1. +. (f /. bend) *. (f /. bend)) in
        x := Math.add head
            (Math.mul (Math.add (Math.mul n (cos f1))
                          (Math.mul (Math.norm side) (sin f1)))
               (Math.len (Math.sub to_ head)))
      end;
      Rig.aim r i !x slide;
      ignore (Rig.settle_from r i)
    end
  done;
  if not last then sw.sw_step <- sw.sw_step + 1
(* lang.rt pose_then: the pose the jiggle statement gives at the
   time set now, by running every assignment that led to it
   again; jiggle() itself is passed by (again=1) until the last
   statement, where it stops and leaves its rig in asked. *)
and pose_then () : value =
  let done_list = !done_stmts in
  let saved_pos = !pos and saved_at = !call_at
  and saved_line = !cur_line and saved_quiet = !quiet_warn in
  quiet_warn := true;
  jiggle_again := 1;
  let result = ref None in
  (try
     let n = List.length done_list in
     List.iteri (fun i (name, at) ->
       if i + 1 = n then jiggle_again := 2;
       pos := at;
       let v =
         let memo_tbl =
           match !pose_then_memo with
           | Some (t, tbl) when t == !toks -> tbl
           | _ ->
               let tbl = Hashtbl.create 64 in
               pose_then_memo := Some (!toks, tbl); tbl in
         let (_e, ids, cacheable, key) =
           match Hashtbl.find_opt memo_tbl at with
           | Some hit -> hit
           | None ->
               let depth = ref 0 and e = ref at in
               while (match !toks.(!e) with
                      | Eof -> false
                      | Sym '\n' when !depth = 0 -> false
                      | Sym ('('|'[') -> incr depth; true
                      | Sym (')'|']') -> decr depth; true
                      | _ -> true) do incr e done;
               let ids = ref [] in
               for k = at to !e - 1 do
                 match !toks.(k) with
                 | Id nm when not (List.mem nm !ids) ->
                     ids := nm :: !ids
                 | _ -> ()
               done;
               let timed = ["cycle";"pose";"jiggle";"reach";"rand";
                 "time";"frame";"fps";"frames";"clip";"t";
                 "light";"camera";"render";"world";"ground";"sun";"skybox";
                 "inst";"group";"del";"clips";"print";"load";"drop"] in
               let cacheable =
                 not (List.exists (fun nm -> List.mem nm timed) !ids)
                 && not (List.exists (fun nm -> funcs_mem nm) !ids) in
               let key =
                 Digest.string (String.concat " "
                   (List.init (!e - at)
                      (fun k -> tok_text !toks.(at + k)))) in
               let hit = (!e, !ids, cacheable, key) in
               Hashtbl.replace memo_tbl at hit;
               hit in
         let ids = ref ids in
         let fingerprint =
           if cacheable then
             List.filter_map (fun nm ->
               match env_get nm with
               | Some v -> Some (nm, v) | None -> None) !ids
           else [] in
         let eq a b = match a, b with
           | VNum x, VNum y -> x = y
           | VStr x, VStr y -> x = y
           | VVec (x1,y1,z1), VVec (x2,y2,z2) ->
               x1=x2 && y1=y2 && z1=z2
           | VPart x, VPart y -> x == y
           | VRig x, VRig y -> x == y
           | VItems l1, VItems l2 ->
               List.length l1 = List.length l2
               && List.for_all2 (fun a b -> a == b) l1 l2
           | VList l1, VList l2 -> l1 = l2
           | VNone, VNone -> true
           | _ -> false in
         match (if cacheable
                then Hashtbl.find_opt pose_then_cache key
                else None) with
         | Some (v, fp)
           when List.length fp = List.length fingerprint
                && List.for_all2 (fun (n1,v1) (n2,v2) ->
                     n1 = n2 && eq v1 v2) fp fingerprint -> v
         | _ ->
             pos := at;
             let v = parse_expr () in
             if cacheable then
               Hashtbl.replace pose_then_cache key (v, fingerprint);
             v in
       env_set name v;
       result := Some v) done_list
   with Jiggle_asked -> ());
  pos := saved_pos; call_at := saved_at; cur_line := saved_line;
  quiet_warn := saved_quiet;
  match !jiggle_asked with
  | Some v -> jiggle_asked := None; v
  | None ->
      (match !result with
       | Some _ ->
           rig_fail "jiggle: call it as p = jiggle(p, ...)"
       | None ->
           rig_fail "jiggle: call it as p = jiggle(p, ...)")
(* lang.rt jiggle: the pose, with those bones swinging after it.
   The statements that led to the pose run again for every step
   from the start, so a frame does not depend on those rendered
   before; swings only saves the time to work them out twice. *)
and jiggle_op (r : Rig.rig) rest kwargs : value =
  let push =
    let wind = match kw kwargs "wind" VNone with
      | VVec (x,y,z) -> Math.v3 x y z | _ -> Math.zero in
    Math.sub wind (Math.v3 0. 0. (kwnum kwargs "gravity" 0.)) in
  if !jiggle_again = 2 then begin
    jiggle_asked := Some (VRig r);
    jiggle_push := push;
    raise Jiggle_asked
  end;
  let hz = clamp (kwnum kwargs "stiffness" 3.) 0.05 1000. in
  let give = 1. /. (hz *. hz *. 4. *. Float.pi *. Float.pi) in
  let damp = clamp (kwnum kwargs "damping" 0.2) 0. 0.99 in
  let radius = kwnum kwargs "radius" 0.05 in
  let bend = clamp (kwnum kwargs "bend" 60.) 0.1 180.
             *. Float.pi /. 180. in
  let slide = match kw kwargs "slide" VNone with
    | VNum x -> x <> 0. | VStr "true" -> true | _ -> false in
  let every = ref (kwnum kwargs "loop" 0.) in
  let names_of v = match v with
    | VStr n -> [n]
    | VItems l -> List.filter_map
                    (function VStr n -> Some n | _ -> None) l
    | _ -> [] in
  let bones = match rest with
    | b :: _ -> names_of b
    | [] -> names_of (kw kwargs "bones" VNone) in
  let avoid = names_of (kw kwargs "avoid" VNone) in
  if bones = [] || !call_depth > 0
     || not (Float.is_finite (Math.len push +. radius +. !every))
  then ignore (rig_fail
      "jiggle: name the bones that swing, in a statement of its own: p = jiggle(p, [\"tail\"], stiffness=3, damping=0.2)");
  let frame = env_num "frame" 0. in
  let frames = env_num "frames" (float_of_int scene.frames) in
  let fps = env_num "fps" scene.fps in
  let line = fst !call_at and clip = !clip_index in
  (* in a clip that repeats, the swing does too *)
  if !every = 0. then
    (match List.nth_opt scene.clips clip with
     | Some (_, _, true) -> every := frames /. fps
     | _ -> ());
  let t = ref (frame /. fps) in
  let h = ref (1. /. 120.) in
  let round = ref max_int in
  if !every > 0. then begin
    (* whole rounds before the first settle the swing, so that
       the last frame meets the first *)
    round := max 1 (int_of_float (ceil (!every *. 120.)));
    h := !every /. float_of_int !round;
    t := !t -. floor (!t /. !every) *. !every
         +. ceil (4. /. !every) *. !every
  end;
  let last = int_of_float (floor (!t /. !h)) + 1 in
  let sw =
    match List.find_opt (fun w -> w.sw_line = line
                                   && w.sw_clip = clip) !swings with
    | Some w -> w
    | None ->
        let w = { sw_line = line; sw_clip = clip; sw_step = 0;
                  sw_b = [||] } in
        swings := !swings @ [w]; w in
  if sw.sw_step > last
     || Array.length sw.sw_b <> Rig.bone_count r then begin
    sw.sw_step <- 0;
    sw.sw_b <- Array.init (Rig.bone_count r) (fun _ ->
      { does = 0; was = Math.zero; off = Math.zero;
        v = Math.zero; pace = Math.zero })
  end;
  List.iteri (fun k name ->
    match Rig.find r name false with
    | Some i -> sw.sw_b.(i).does <- (if k < List.length avoid
                                     then 2 else 1)
    | None -> ignore (rig_fail (Rig.bone_error "jiggle" r name)))
    (avoid @ bones);
  if sw.sw_step < last then begin
    env_flush ();
    let keep = Hashtbl.fold (fun k v acc -> (k, v) :: acc) env [] in
    (try
       while sw.sw_step < last do
         let k = sw.sw_step mod !round in
         env_set "frame"
           (VNum (!h *. float_of_int k *. fps));
         (* upstream sets time[0] = h*k*fps and reads t back as
            time[0]/fps; mirror that rounding, not h*k directly *)
         env_set "t" (VNum (!h *. float_of_int k *. fps /. fps));
         let got = pose_then () in
         jiggle_again := 0;
         (match got with
          | VRig r2 when Rig.bone_count r2 = Rig.bone_count r ->
              (* the wind of that moment, which may change with t *)
              spring_swing ~hz ~damp
                ~sag:(Math.mul !jiggle_push give) ~radius ~bend
                ~slide r2 sw
                (if sw.sw_step = 0 then 0. else !h)
                (k = 0) false
          | _ -> ())
       done
     with e -> jiggle_again := 0; raise e);
    env_clear ();
    List.iter (fun (k, v) -> env_set k v) keep
  end;
  (* the rest of the way is one shorter step *)
  spring_swing ~hz ~damp ~sag:(Math.mul push give) ~radius ~bend
    ~slide r sw
    (max (!t -. !h *. float_of_int (last - 1)) 0.) false true;
  VRig r

and ast_eval_hook : (string -> int -> value option) ref =
  ref (fun _ _ -> None)
and call_user_body name body_start saved_pos : value =
  pos := body_start;
  let saved_no_if = !no_if in no_if := false;
  let saved_no_pipe = !no_pipe in no_pipe := false;
  incr call_depth;
  let result =
    try (match !ast_eval_hook name body_start with
         | Some v -> v
         | None -> parse_expr ())
    with e -> decr call_depth; raise e in
  decr call_depth;
  no_if := saved_no_if; no_pipe := saved_no_pipe;
  pos := saved_pos;
  result
and call name (args, kwargs) : value =
  let name = match name with
    | "cube" -> "box" | "cylinder" -> "cyl" | "uvsphere" -> "sphere"
    | "tube_cyl" -> "pipe" | "lathe" -> "revolve"
    | "prism" ->
        (match args with VNum _ :: _ -> "polygon" | _ -> "extrude2d")
    | "ngon" -> "polygon" | "text" -> "text3d"
    | "translate" -> "move" | "rotate" -> "rot"
    | "chamfer" -> "bevel" | "hollow" -> "solidify"
    | "subdivide" -> "subsurf" | "union" -> "add"
    | "subtract" | "difference" -> "cut"
    | "material" -> "mat" | "instance" -> "inst"
    | "remove" -> "del" | "unit" -> "units"
    | "lamp" -> "light" | "sky" -> "world"
    | "settings" -> "render" | other -> other in
  (* d=/diameter= is the diameter where r= is the radius *)
  let (args, kwargs) =
    let dia = match List.assoc_opt "d" kwargs,
                    List.assoc_opt "diameter" kwargs with
      | Some v, _ -> Some v
      | None, Some v -> Some v
      | None, None -> None in
    match dia with
    | None -> (args, kwargs)
    | Some dv when List.mem name
                     ["cyl"; "sphere"; "cone"; "pipe"; "tube"] ->
        let kwargs = List.filter
          (fun (k, _) -> k <> "d" && k <> "diameter") kwargs in
        let both () = failwith (Printf.sprintf
          "%s: both r and d are given; give one" name) in
        (match name, dv with
         | "tube", VItems ds ->
             if List.length args > 1
                || List.mem_assoc "r" kwargs then both ();
             (args, ("r", VItems
                       (List.map (fun x -> VNum (num x /. 2.)) ds))
                    :: kwargs)
         | "tube", _ ->
             if List.length args > 1
                || List.mem_assoc "r" kwargs then both ();
             (args, ("r", VNum (num dv /. 2.)) :: kwargs)
         | "cone", _ ->
             if args <> [] || List.mem_assoc "r0" kwargs then both ();
             ([VNum (num dv /. 2.);
               VNum (kwnum kwargs "r1" 0.5);
               VNum (kwnum kwargs "h" 1.)], kwargs)
         | "pipe", _ ->
             if args <> [] || List.mem_assoc "ro" kwargs
                || List.mem_assoc "r" kwargs then both ();
             ([VNum (num dv /. 2.);
               VNum (kwnum kwargs "ri" 0.25);
               VNum (kwnum kwargs "h" 1.)], kwargs)
         | _, _ ->
             if args <> [] || List.mem_assoc "r" kwargs
                || List.mem_assoc "radius" kwargs then both ();
             ([VNum (num dv /. 2.)], kwargs))
    | Some _ -> (args, kwargs) in
  let shape v = shape_transform kwargs v in
  (let dims = match name, args with
     | "box", ([VNum _] | [VNum _; VNum _] | [VNum _; VNum _; VNum _]) ->
         Some (List.map (fun a -> ("size", num a)) args)
     | "cyl", [VNum r; VNum h] -> Some [("r", r); ("h", h)]
     | "cyl", [VNum r] -> Some [("r", r)]
     | "sphere", [VNum r] -> Some [("r", r)]
     | "icosphere", [VNum r] -> Some [("r", r)]
     | "torus", [VNum big; VNum small] ->
         Some [("R", big); ("r", small)]
     | "pipe", [VNum ro; VNum ri; VNum h] ->
         Some [("ro", ro); ("h", h)]
     | "cone", [VNum r0; VNum r1; VNum h] ->
         if r0 < 0. || r1 < 0. || (r0 = 0. && r1 = 0.) then
           failwith (Printf.sprintf
             "%s: cone: a radius must be above 0"
             (pos_str !call_at));
         Some [("h", h)]
     | "polygon", [VNum n; VNum r; VNum h] ->
         Some [("n", n -. 2.); ("r", r); ("h", h)]
     | "plane", [VNum a; VNum b] -> Some [("sx", a); ("sy", b)]
     | _ -> None in
   match dims with
   | Some ds ->
       List.iter (fun (nm, x) ->
         if not (x > 0.) then
           failwith (Printf.sprintf
             "%s: %s: argument '%s' must be above 0"
             (pos_str !call_at) name nm)) ds
   | None -> ());
  match funcs_get name with
  | Some (params, defaults, body_start) ->
      let saved_pos = !pos in
      (* per-instance def calls (blade/leaf/wave): 1/2-param
         binds restore directly, no olds list or iter closure *)
      (match kwargs, params, args with
       | [], [p], [v] ->
           let old = env_get p in
           env_set p v;
           let result = call_user_body name body_start saved_pos in
           (match old with
            | Some v -> env_set p v
            | None -> env_remove p);
           settle_value result
       | [], [p1; p2], [v1; v2] ->
           let old1 = env_get p1 in
           env_set p1 v1;
           let old2 = env_get p2 in
           env_set p2 v2;
           let result = call_user_body name body_start saved_pos in
           (match old2 with
            | Some v -> env_set p2 v
            | None -> env_remove p2);
           (match old1 with
            | Some v -> env_set p1 v
            | None -> env_remove p1);
           settle_value result
       | _ ->
      let olds =
        if kwargs = [] && List.length params = List.length args
        then begin
          let rec bind ps vs acc =
            match ps, vs with
            | p :: ps, v :: vs ->
                let old = env_get p in
                env_set p v;
                bind ps vs ((p, old) :: acc)
            | _ -> acc in
          bind params args []
        end else begin
          let olds = List.map (fun p -> (p, env_get p)) params in
          List.iteri (fun i p ->
            match List.nth_opt args i, List.assoc_opt p kwargs with
            | Some v, _ -> env_set p v
            | None, Some v -> env_set p v
            | None, None ->
                (match List.find_opt (fun (n,_,_) -> n = p) defaults with
                 | Some (_, st, _) ->
                     pos := st; env_set p (parse_expr ())
                 | None -> failwith (Printf.sprintf
                               "%s: %s: missing argument '%s'"
                               (pos_str !call_at) name p))) params;
          olds
        end in
      let result = call_user_body name body_start saved_pos in
      List.iter (fun (p, old) ->
        match old with Some v -> env_set p v
        | None -> env_remove p) olds;
      settle_value result)
  | None ->
  match name, args with
  | "sqrt", [a] -> VNum (sqrt (num a))
  | "sin", [a] -> VNum (sin (num a))
  | "cos", [a] -> VNum (cos (num a))
  | "tan", [a] -> VNum (tan (num a))
  | "asin", [a] -> VNum (asin (num a))
  | "acos", [a] -> VNum (acos (num a))
  | "atan", [a] -> VNum (atan (num a))
  | "atan2", [a;b] -> VNum (atan2 (num a) (num b))
  | "exp", [a] -> VNum (exp (num a))
  | "log", [a] -> VNum (log (num a))
  | "pow", [a;b] -> VNum (num a ** num b)
  | "abs", [a] -> VNum (abs_float (num a))
  | "floor", [a] -> VNum (floor (num a))
  | "ceil", [a] -> VNum (ceil (num a))
  | "round", [a] -> VNum (floor (num a +. 0.5))
  | "min", (_ :: _ as l) ->
      let flat = List.concat_map
        (function VItems xs -> xs | v -> [v]) l in
      VNum (List.fold_left (fun acc v -> min acc (num v)) infinity flat)
  | "max", (_ :: _ as l) ->
      let flat = List.concat_map
        (function VItems xs -> xs | v -> [v]) l in
      VNum (List.fold_left (fun acc v -> max acc (num v))
              neg_infinity flat)
  | "clamp", [a;lo;hi] -> VNum (clamp (num a) (num lo) (num hi))
  | "radians", [a] -> VNum (num a *. Float.pi /. 180.)
  | "degrees", [a] -> VNum (num a *. 180. /. Float.pi)
  | "int", [a] -> VNum (float_of_int (int_of_float (num a)))
  | "float", [a] -> VNum (num a)
  | "zip", [VItems a; VItems b] ->
      VItems (List.map2 (fun x y -> VItems [x;y]) a b)
  | "zip", [VList a; VList b] ->
      VItems (List.map2 (fun x y -> VItems [VVec x; VVec y]) a b)
  | "zip", [VItems a; VList b] ->
      VItems (List.map2 (fun x y -> VItems [x; VVec y]) a b)
  | "zip", [VList a; VItems b] ->
      VItems (List.map2 (fun x y -> VItems [VVec x; y]) a b)
  | "follow", [VList path; VNum u] ->
      let pts = Array.of_list (List.map v3_of_vec path) in
      (match Anim.path_new pts with
       | None ->
           failwith (Printf.sprintf
             "%s: follow: path points must be apart"
             (pos_str !call_at))
       | Some path ->
           let u = if path.Anim.closed then u else clamp u 0. 1. in
           let (q, by) = Anim.path_place path (path.Anim.len *. u)
                           (kwnum kwargs "bank" 0.) false in
           let x = Rig.Quat.turn q (Math.v3 1. 0. 0.)
           and y = Rig.Quat.turn q (Math.v3 0. 1. 0.)
           and z = Rig.Quat.turn q (Math.v3 0. 0. 1.) in
           let turn = (atan2 y.Math.z z.Math.z *. 180. /. Float.pi,
                       -. asin (clamp x.Math.z (-1.) 1.)
                          *. 180. /. Float.pi,
                       atan2 x.Math.y x.Math.x *. 180. /. Float.pi) in
           VItems [VVec (by.Math.x, by.Math.y, by.Math.z);
                   VVec turn; VNum path.Anim.len])
  | "text3d", targs ->
      let text = match targs with
        | VStr t :: _ -> t
        | _ -> (match kw kwargs "text" VNone with
                | VStr t -> t | _ -> "") in
      let arg_num i names default =
        match List.nth_opt targs i with
        | Some v -> num v
        | None ->
            let rec go = function
              | [] -> default
              | k :: rest ->
                  (match List.assoc_opt k kwargs with
                   | Some v -> num v | None -> go rest) in
            go names in
      let size = arg_num 1 ["size"; "h"] 0.5 in
      let depth = arg_num 2 ["depth"; "d"; "t"] 0.1 in
      let tr = (match kw kwargs "lang" VNone with
                | VStr "tr" -> true | _ -> false) in
      let n = Mesh.text_len text tr in
      if n = 0 || n > 64 || not (size > 1e-5 && depth > 1e-5) then
        failwith (Printf.sprintf
          "%s: text3d: needs 1 to 64 characters of A-Z, Turkish letters, 0-9, space and -._:&!?',/+() and size and depth above 0"
          (pos_str !call_at));
      let runs = Array.of_list (Mesh.text3d_runs text size tr) in
      shape (mk_mesh_part (fun (x, y, z) ->
        let dz = abs_float (z -. depth *. 0.5) -. depth *. 0.5 in
        let best = ref infinity in
        Array.iter (fun (cx, cy, hx, hy) ->
          let dx = abs_float (x -. cx) -. hx in
          let dy = abs_float (y -. cy) -. hy in
          let ox = max dx 0. and oy = max dy 0. and oz = max dz 0. in
          let d = sqrt (ox *. ox +. oy *. oy +. oz *. oz)
                  +. min (max dx (max dy dz)) 0. in
          if d < !best then best := d) runs;
        !best)
        (Mesh.text3d text size depth tr))
  | "int", [a] -> VNum (float_of_int (int_of_float (num a)))
  | "range", [a] ->
      VItems (List.init (int_of_float (num a)) (fun i -> VNum (float_of_int i)))
  | "range", [a;b] ->
      let lo = int_of_float (num a) and hi = int_of_float (num b) in
      VItems (List.init (max 0 (hi-lo)) (fun i -> VNum (float_of_int (lo+i))))
  | "range", [a;b;c] ->
      let lo = num a and hi = num b and step = num c in
      let rec go x acc =
        if (step > 0. && x < hi) || (step < 0. && x > hi)
        then go (x+.step) (VNum x :: acc) else List.rev acc in
      VItems (go lo [])
  | "len", [VItems l] -> VNum (float_of_int (List.length l))
  | "len", [VList l] -> VNum (float_of_int (List.length l))
  | "sum", [VItems l] ->
      VNum (List.fold_left (fun acc v -> acc +. num v) 0. l)
  | "linspace", [a;b;n] ->
      let a = num a and b = num b and n = int_of_float (num n) in
      VItems (List.init n (fun i ->
        VNum (if n <= 1 then a
              else a +. (b-.a) *. float_of_int i /. float_of_int (n-1))))
  | "clay", (VPart _ as part) :: rest ->
      apply_pipe "clay" part (rest, kwargs)
  | "clay", _ -> shape (clay_primitive args kwargs)
  | ("sculpt" | "carve" | "heightmap" | "texture" as op),
      (VPart _ as part) :: rest ->
      apply_pipe op part (rest, kwargs)
  | ("gaussian" | "gaussian_save" | "gaussian_preview"
     | "gaussian_lowpoly" | "gaussian_follow"
     | "gaussian_optimize" as op),
      (VPart _ as part) :: rest ->
      apply_pipe op part (rest, kwargs)
  | ("gaussian" | "gaussian_save" | "gaussian_preview"
     | "gaussian_lowpoly" | "gaussian_follow"
     | "gaussian_optimize" as op), _ ->
      failwith (Printf.sprintf
        "%s: %s: missing mesh argument 'part' (use part | %s(...))"
        (pos_str !call_at) op op)
  | "load_gaussian", [VStr path] ->
      (match Gaussian.load_ply path with
       | Error msg -> failwith (pos_str !call_at ^ ": " ^ msg)
       | Ok g ->
           scene.log <- scene.log @ [Printf.sprintf
             "load_gaussian: %s (%s)" path (Gaussian.report g)];
           (match mk_part (fun _ -> 1e9) with
            | VPart p -> VPart { p with gauss = Some g }
            | v -> v))
  | ("sculpt" | "carve" | "heightmap" | "texture" as op), _ ->
      failwith (Printf.sprintf
        "%s: %s: missing mesh argument 'part' (use part | %s(...))"
        (pos_str !call_at) op op)
  | ("isphere" | "ibox" | "icapsule" | "iellipsoid" as op), _ ->
      implicit_prim op args kwargs
  | "csg_fit", _ ->
      let path = match args with
        | VStr s :: _ -> s
        | _ -> (match kw kwargs "path" VNone with
                | VStr s -> s
                | _ -> failwith (pos_str !call_at
                          ^ ": csg_fit: needs a views.json path")) in
      let views = (try Implicit.load_views path
                   with Invalid_argument msg ->
                     failwith (pos_str !call_at ^ ": " ^ msg)) in
      let cell = kwnum kwargs "cell" 0.003 in
      let spheres = int_of_float (kwnum kwargs "spheres" 300.) in
      let min_r = kwnum kwargs "min_radius" 0.0045 in
      let (tree, report) = (try Implicit.csg_fit views ~cell
                              ~max_spheres:spheres ~min_radius:min_r
                            with Invalid_argument msg ->
                              failwith (pos_str !call_at ^ ": " ^ msg)) in
      scene.log <- scene.log @ [report];
      (* spheres are analytic SDF: face count is set by the
         meshing cell, not the fit.  Coarse preview by
         default (mesh_cell=0: max(2*cell, diag/128));
         mesh_cell=cell for full-resolution acceptance. *)
      let mesh_cell = kwnum kwargs "mesh_cell" 0. in
      let mesh_cell =
        if mesh_cell > 0. then mesh_cell
        else begin
          let (lo, hi) = Implicit.bbox tree in
          max (2. *. cell) (Math.len (Math.sub hi lo) /. 128.)
        end in
      implicit_part_of_tree tree mesh_cell
  | "fit_params", _ ->
      let path = match args with
        | VStr s :: _ -> s
        | _ -> (match kw kwargs "path" VNone with
                | VStr s -> s
                | _ -> failwith (pos_str !call_at
                          ^ ": fit_params: needs a views.json path")) in
      let views = (try Implicit.load_views path
                   with Invalid_argument msg ->
                     failwith (pos_str !call_at ^ ": " ^ msg)) in
      let tuples name =
        let nums_of = function
          | VVec (x, y, z) -> Some [x; y; z]
          | VItems nums ->
              let ns = List.filter_map (function
                | VNum v -> Some v | _ -> None) nums in
              if ns = [] then None else Some ns
          | _ -> None in
        match kw kwargs name VNone with
        | VList pts ->
            List.map (fun (x, y, z) -> [x; y; z]) pts
        | VItems items -> List.filter_map nums_of items
        | _ -> [] in
      let prims =
        List.map (fun ns -> match ns with
          | [x; y; z; r] ->
              { Implicit.fp_kind = 0; fp_c = Math.v3 x y z;
                fp_r = Math.v3 r r r; fp_b = Math.v3 x y z;
                fp_sign = 1. }
          | [x; y; z; r; sgn] ->
              { Implicit.fp_kind = 0; fp_c = Math.v3 x y z;
                fp_r = Math.v3 r r r; fp_b = Math.v3 x y z;
                fp_sign = sgn }
          | _ -> failwith (pos_str !call_at
                    ^ ": fit_params: spheres entries (x,y,z,r)"))
          (tuples "spheres")
        @ List.map (fun ns -> match ns with
          | [x; y; z; rx; ry; rz] ->
              { Implicit.fp_kind = 1; fp_c = Math.v3 x y z;
                fp_r = Math.v3 rx ry rz; fp_b = Math.v3 x y z;
                fp_sign = 1. }
          | _ -> failwith (pos_str !call_at
                    ^ ": fit_params: ellipsoids (x,y,z,rx,ry,rz)"))
          (tuples "ellipsoids")
        @ List.map (fun ns -> match ns with
          | [ax; ay; az; bx; by; bz; r] ->
              { Implicit.fp_kind = 2; fp_c = Math.v3 ax ay az;
                fp_r = Math.v3 r r r; fp_b = Math.v3 bx by bz;
                fp_sign = 1. }
          | _ -> failwith (pos_str !call_at
                    ^ ": fit_params: capsules (ax,ay,az,bx,by,bz,r)"))
          (tuples "capsules")
        @ List.map (fun ns -> match ns with
          | [x; y; z; hx; hy; hz] ->
              { Implicit.fp_kind = 3; fp_c = Math.v3 x y z;
                fp_r = Math.v3 hx hy hz; fp_b = Math.v3 x y z;
                fp_sign = 1. }
          | _ -> failwith (pos_str !call_at
                    ^ ": fit_params: boxes (x,y,z,hx,hy,hz)"))
          (tuples "boxes") in
      if prims = [] then
        failwith (pos_str !call_at
          ^ ": fit_params: needs spheres=/ellipsoids=/capsules=/boxes=");
      let landmarks = match kw kwargs "landmarks" VNone with
        | VStr lp -> Some (try Implicit.load_landmarks lp
                           with Invalid_argument msg ->
                             failwith (pos_str !call_at
                                       ^ ": " ^ msg))
        | _ -> None in
      let (fitted, k, report) =
        try Implicit.fit_params ?landmarks
              ~k0:(kwnum kwargs "k" 0.02)
              ~iters:(int_of_float (kwnum kwargs "iters" 25.))
              views prims
        with Invalid_argument msg ->
          failwith (pos_str !call_at ^ ": " ^ msg) in
      scene.log <- scene.log @ [report];
      let cell = kwnum kwargs "cell" 0.003 in
      implicit_part_of_tree (Implicit.tree_of_fit_prims fitted k)
        cell
  | ("multiview" | "mv_score" | "mv_align" as op),
      (VPart _ as part) :: rest ->
      apply_pipe op part (rest, kwargs)
  | "mat", [VPart _ as part; name] ->
      apply_pipe "mat" part ([name], kwargs)
  | "mat", [VPart _ as part] ->
      apply_pipe "mat" part ([], kwargs)
  | ("array" | "move" | "rot" | "scale" as op), (VPart _ as part) :: rest ->
      apply_pipe op part (rest, kwargs)
  | ("array" | "radial" | "mirror" | "align" | "on" | "align_z0"
     | "shell" | "solidify" | "hollow" | "offset" | "subsurf"
     | "subdivide" | "smooth" | "flat" | "inset" | "unwrap"
     | "decimate" | "lod" | "repair" | "bisect" | "deform" | "flip"
     | "wrinkle" | "fur" | "hair" | "remesh" | "follow" | "shader"
     as op), (VPart _ as part) :: rest ->
      (* upstream: a pipe op called directly takes the part first *)
      apply_pipe op part (rest, kwargs)
  | ("mat" | "move" | "rot" | "scale" as op), [] ->
      failwith (Printf.sprintf
        "%s: %s: missing mesh argument 'part'"
        (pos_str !call_at) op)
  | ("mat" | "move" | "rot" | "scale" as op), _ :: _ ->
      failwith (Printf.sprintf
        "%s: %s: argument 'part' must be a mesh"
        (pos_str !call_at) op)
  | "bind", (VPart _ as part :: rest) ->
      apply_pipe "bind" part (rest, kwargs)
  | "pivot", [VStr ("base" | "center" | "origin" as mode)] ->
      scene.scene_pivot <- mode; VNone
  | "pivot", [VStr other] ->
      failwith (Printf.sprintf "%s: pivot: unknown pivot '%s'"
                  (pos_str !call_at) other)
  | "pivot", [VVec _] ->
      failwith (Printf.sprintf
        "%s: pivot: a point pivot applies to one part: part | pivot((x,y,z))"
        (pos_str !call_at))
  | "group", [VStr path; VItems items] ->
      let names = List.filter_map
        (function VStr s -> Some s | _ -> None) items in
      List.iter (fun nm ->
        let known = List.exists (fun (pn, _) ->
          pn = nm
          || (String.length pn > String.length nm + 1
              && String.sub pn 0 (String.length nm + 1)
                 = nm ^ "_")) scene.parts in
        if not known then
          failwith (Printf.sprintf
            "%s: group: no part named '%s'" (pos_str !call_at) nm))
        names;
      let pivot = match kw kwargs "pivot" VNone with
        | VVec v -> v | _ -> (0.,0.,0.) in
      scene.groups <- scene.groups @ [(path, names, pivot)];
      VNone
  | "add", [v] when kwargs = [] ->
      (* upstream add with one argument and no at= is
         to_mesh: the part itself, a list unioned, [] empty *)
      (match v with
       | VPart _ -> v
       | VList [] -> mk_part (fun _ -> 1e9)
       | VItems l ->
           if not (List.for_all
                     (function VPart _ -> true | _ -> false) l)
           then failwith (Printf.sprintf
             "%s: add: argument 'parts' must be a mesh"
             (pos_str !call_at));
           let parts = List.map
             (function VPart p -> settle_part p | _ -> assert false)
             l in
           (match parts with
            | p :: _ ->
                let p =
                  if List.for_all (fun q -> q.mesh <> None) parts
                  then
                    let (r, soup) = union_all_uv
                      (List.filter_map (fun q ->
                         match q.mesh with
                         | Some m -> Some (m, soup_of_part q)
                         | None -> None) parts) in
                    part_with_mesh_soup p r soup
                  else { p with mesh = None } in
                VPart { p with
                  sdf = List.fold_left
                          (fun acc q -> sd_union acc q.sdf)
                          (fun _ -> 1e9) parts }
            | [] -> mk_part (fun _ -> 1e9))
       | _ -> failwith (Printf.sprintf
                "%s: add: argument 'parts' must be a mesh"
                (pos_str !call_at)))
  | "add", ((VPart _ | VItems _ | VList []) as part
            :: (_ :: _ as tools)) ->
      apply_pipe "add" part (tools, kwargs)
  | "cut", ((VPart _ | VItems _ | VList []) as part
            :: (_ :: _ as tools)) ->
      apply_pipe "cut" part (tools, kwargs)
  | ("intersect" | "inter"),
    ((VPart _ | VItems _ | VList []) as part
     :: (_ :: _ as tools)) ->
      apply_pipe "intersect" part (tools, kwargs)
  | ("add" | "cut" | "intersect" | "inter" as op), args ->
      (* upstream missing base/tool diagnostics *)
      let op = if op = "inter" then "intersect" else op in
      (match args with
       | _ :: _ :: _ ->
           failwith (Printf.sprintf
             "%s: %s: argument 'base' must be a mesh"
             (pos_str !call_at) op)
       | _ ->
           failwith (Printf.sprintf
             "%s: %s: missing mesh argument '%s'"
             (pos_str !call_at) op
             (if args = [] then "base" else "tool")))
  | ("bevel" | "fillet" | "chamfer" as op), args ->
      let op = if op = "chamfer" then "bevel" else op in
      (match args with
       | [] -> failwith (Printf.sprintf
                 "%s: %s: missing mesh argument 'part'"
                 (pos_str !call_at) op)
       | (VPart _ | VItems _ | VList []) as base :: rest ->
           apply_pipe op base (rest, kwargs)
       | _ -> failwith (Printf.sprintf
                "%s: %s: argument 'part' must be a mesh"
                (pos_str !call_at) op))
  | ("join" | "group" as join_name), args ->
      let acc = ref [] in
      let rec collect = function
        | VPart p -> acc := settle_part p :: !acc
        | VItems l -> List.iter collect l
        | _ -> () in
      List.iter collect args;
      let parts = List.rev !acc in
      let sdf =
        if List.length parts > 64 then
          (* spatial hash by tracked position: query 27 neighbour
             cells; unpositioned parts always tested. Built on
             first query: join() of tens of thousands of blades
             usually never asks the SDF (mesh path renders). *)
          let cell = 0.5 in
          let key (x,y,z) =
            (int_of_float (floor (x/.cell)),
             int_of_float (floor (y/.cell)),
             int_of_float (floor (z/.cell))) in
          let built = ref None in
          let build () =
            match !built with
            | Some v -> v
            | None ->
                let table = Hashtbl.create 4096 in
                let always = ref [] in
                List.iter (fun p ->
                  if p.tpos = (0.,0.,0.)
                  then always := p.sdf :: !always
                  else
                    let k = key p.tpos in
                    Hashtbl.replace table k
                      (p.sdf :: (try Hashtbl.find table k
                                 with Not_found -> [])))
                  parts;
                let v = (table, Array.of_list !always) in
                built := Some v; v in
          fun pt ->
            let (table, always) = build () in
            let best = ref 1e9 in
            let i = ref 0 in
            while !i < Array.length always && !best > -0.05 do
              best := min !best (always.(!i) pt); incr i
            done;
            let (cx,cy,cz) = key pt in
            for dx = -1 to 1 do for dy = -1 to 1 do for dz = -1 to 1 do
              match Hashtbl.find_opt table (cx+dx, cy+dy, cz+dz) with
              | None -> ()
              | Some fs ->
                  List.iter (fun f ->
                    if !best > -0.05 then best := min !best (f pt)) fs
            done done done;
            if !best > 1e8 then cell else !best
        else
          List.fold_left (fun acc p -> sd_union acc p.sdf)
            (fun _ -> 1e9) parts in
      let mesh =
        if parts <> []
           && List.for_all (fun q -> q.mesh <> None) parts then
          (* one-pass gather: fold of Mesh.append is quadratic
             on the tens of thousands of parts join() takes *)
          let (meshes : Mesh.mesh list) =
              List.filter_map (fun q -> q.mesh) parts in
          (* presize flat form + verts with a counting pass
             (no alloc; single-entry topology memo: instances
             share the identical faces list), then fill in one
             pass with no grow checks or per-index closures;
             report/twice/splits share the registered flat
             form, no face-list rewalk *)
          let nf_total = ref 0 and ni_total = ref 0
          and nv_total = ref 0 in
          let last_faces = ref [] and last_counts = ref (0, 0) in
          let n_meshes = ref 0 in
          let run_faces = ref [] and run_stride = ref (-1) in
          let single_run = ref true in
          List.iter (fun (m : Mesh.mesh) ->
            incr n_meshes;
            if !n_meshes = 1 then begin
              run_faces := m.Mesh.faces;
              run_stride := Array.length m.Mesh.verts
            end else if not (m.Mesh.faces == !run_faces
                             && Array.length m.Mesh.verts
                                = !run_stride)
            then single_run := false;
            nv_total := !nv_total + Array.length m.Mesh.verts;
            if m.Mesh.faces == !last_faces then begin
              let (nf, ni) = !last_counts in
              nf_total := !nf_total + nf;
              ni_total := !ni_total + ni
            end else begin
              let nf = ref 0 and ni = ref 0 in
              List.iter (fun f ->
                incr nf; ni := !ni + List.length f) m.Mesh.faces;
              last_faces := m.Mesh.faces;
              last_counts := (!nf, !ni);
              nf_total := !nf_total + !nf;
              ni_total := !ni_total + !ni
            end) meshes;
          let foff = Array.make (!nf_total + 1) 0 in
          let fidx = Array.make !ni_total 0 in
          let verts = Array.make !nv_total Math.zero in
          (* Gather in reverse run order, consing faces onto
             the tail: consecutive instances share the
             identical faces list (blades/leaves/trees), and
             a run of >=4 fills from the shared flat pattern
             instead of per-face closures + List.rev.  Singleton
             runs keep the direct fill.  Face order and flat
             form are exactly the forward gather's. *)
          (* a single run (grass/leaves/forest instances) needs
             no per-instance run tuple: one reversed list *)
          let runs =
            if !single_run && !n_meshes >= 4 then
              [(!n_meshes, !run_stride, !run_faces,
                List.rev meshes)]
            else begin
              let runs = ref [] in
              List.iter (fun (m : Mesh.mesh) ->
                match !runs with
                | (count, stride, faces_pat, ms) :: rest
                  when faces_pat == m.Mesh.faces
                       && stride = Array.length m.Mesh.verts ->
                    runs := (count + 1, stride, faces_pat, m :: ms)
                            :: rest
                | _ ->
                    runs := (1, Array.length m.Mesh.verts,
                             m.Mesh.faces, [m]) :: !runs) meshes;
              !runs
            end in
          let faces = ref [] in
          let end_nv = ref !nv_total and end_nf = ref !nf_total
          and end_ni = ref !ni_total in
          List.iter (fun (count, stride, _faces_pat, ms) ->
            if count >= 4 then begin
              let (pat_fidx, pat_foff) =
                Mesh.flat_faces (List.hd ms) in
              let nf_pat = Array.length pat_foff - 1 in
              let ni_pat = Array.length pat_fidx in
              let voff = !end_nv - count * stride in
              let nf_at = !end_nf - count * nf_pat in
              let ni_at = !end_ni - count * ni_pat in
              List.iteri (fun p (m : Mesh.mesh) ->
                Array.blit m.Mesh.verts 0 verts
                  (voff + (count - 1 - p) * stride) stride) ms;
              for r = count - 1 downto 0 do
                let base = voff + r * stride in
                for f = nf_pat - 1 downto 0 do
                  let s = pat_foff.(f) and e = pat_foff.(f + 1) in
                  foff.(nf_at + r * nf_pat + f) <-
                    ni_at + r * ni_pat + s;
                  let face = ref [] in
                  for j = e - 1 downto s do
                    let idx = pat_fidx.(j) + base in
                    fidx.(ni_at + r * ni_pat + j) <- idx;
                    face := idx :: !face
                  done;
                  faces := !face :: !faces
                done
              done;
              end_nv := voff; end_nf := nf_at; end_ni := ni_at
            end else
              List.iter (fun (m : Mesh.mesh) ->
                let voff = !end_nv - stride in
                Array.blit m.Mesh.verts 0 verts voff stride;
                List.iter (fun f ->
                  end_nf := !end_nf - 1;
                  end_ni := !end_ni - List.length f;
                  foff.(!end_nf) <- !end_ni;
                  let f' = match f with
                    | [a;b;c] ->
                        fidx.(!end_ni) <- a + voff;
                        fidx.(!end_ni + 1) <- b + voff;
                        fidx.(!end_ni + 2) <- c + voff;
                        [a+voff; b+voff; c+voff]
                    | [a;b;c;d] ->
                        fidx.(!end_ni) <- a + voff;
                        fidx.(!end_ni + 1) <- b + voff;
                        fidx.(!end_ni + 2) <- c + voff;
                        fidx.(!end_ni + 3) <- d + voff;
                        [a+voff; b+voff; c+voff; d+voff]
                    | _ ->
                        let f' = List.map (fun i -> i + voff) f in
                        List.iteri (fun j i ->
                          fidx.(!end_ni + j) <- i) f';
                        f' in
                  faces := f' :: !faces)
                  (List.rev m.Mesh.faces);
                end_nv := voff) ms) runs;
          let faces = !faces in
          if !nf_total >= 256 then begin
            foff.(!nf_total) <- !ni_total;
            Mesh.register_flat faces (fidx, foff)
          end;
          Some { Mesh.verts; faces }
        else None in
      (* upstream gather: uv_with each part as it joins (zero
         corners where a part had none); only when some part
         carries a soup, so plain joins pay nothing *)
      let soup =
        if List.exists (fun q -> q.mesh <> None
                                 && (q.uv_soup <> None
                                     || q.uv <> None)) parts
           && List.exists (fun q -> soup_of_part q <> None) parts
        then Some (Array.concat (List.filter_map (fun q ->
               match q.mesh with
               | Some m -> Some (Mesh.uv_soup_regen m
                                   (match soup_of_part q with
                                    | Some s -> s | None -> [||]))
               | None -> None) parts))
        else None in
      let gathered_verts =
        List.fold_left (fun acc q ->
          acc + (match q.mesh with
                 | Some m -> Array.length m.Mesh.verts
                 | None -> 0)) 0 parts in
      if join_name = "join" && gathered_verts = 0 then
        failwith (Printf.sprintf
          "%s: join: takes parts or lists of parts"
          (pos_str !call_at));
      (match parts, mesh with
       | p :: _, Some m -> VPart { (part_with_mesh_soup p m soup)
                                   with sdf }
       | p :: _, None -> VPart { p with sdf; mesh }
       | [], _ -> failwith (Printf.sprintf
                    "%s: join: takes parts or lists of parts"
                    (pos_str !call_at)))
  | "ease", a :: rest ->
      let how = match rest, kw kwargs "how" VNone,
                      kw kwargs "kind" VNone with
        | VStr h :: _, _, _ -> h
        | _, VStr h, _ -> h
        | _, _, VStr h -> h
        | _ -> "smooth" in
      (match Anim.shape how (num a) with
       | Some v -> VNum v
       | None -> failwith (Printf.sprintf
           "%s: easing '%s' is not one of smooth, linear, hold, in, out, bounce, spring"
           (pos_str !call_at) how))
  | "lerp", [a;b;x] ->
      let t = num x in
      let rec go a b = match a, b with
        | VNum a, VNum b -> VNum (a+.(b-.a)*.t)
        | VVec (ax,ay,az), VVec (bx,by,bz) ->
            if az = 0. && bz = 0.
            then VItems [VNum (ax+.(bx-.ax)*.t);
                         VNum (ay+.(by-.ay)*.t)]
            else VVec (ax+.(bx-.ax)*.t, ay+.(by-.ay)*.t,
                       az+.(bz-.az)*.t)
        | VItems xs, VItems ys
          when List.length xs = List.length ys ->
            VItems (List.map2 go xs ys)
        | VStr a, VStr b
          when String.length a = 7 && a.[0] = '#'
               && String.length b = 7 && b.[0] = '#' ->
            let rgb s =
              let v = int_of_string ("0x" ^ String.sub s 1 6) in
              (float_of_int ((v lsr 16) land 255) /. 255.,
               float_of_int ((v lsr 8) land 255) /. 255.,
               float_of_int (v land 255) /. 255.) in
            let (ar,ag,ab) = rgb a and (br,bg,bb) = rgb b in
            VItems [VNum (ar+.(br-.ar)*.t);
                    VNum (ag+.(bg-.ag)*.t);
                    VNum (ab+.(bb-.ab)*.t)]
        | VRig ra, VRig rb
          when Array.length !(ra.Rig.bones)
               = Array.length !(rb.Rig.bones) ->
            let r = Rig.clone ra in
            Rig.toward r rb t;
            VRig r
        | _ -> failwith (Printf.sprintf
                 "%s: lerp: cannot go between those values"
                 (pos_str !call_at)) in
      go a b
  | "keys", [VNum t; VList keys] ->
      call "keys" ([VNum t; VItems (List.map (fun v -> VVec v) keys)], kwargs)
  | "keys", [VNum t; VItems keys] ->
      (* upstream lang.rt keys(): default ease smooth, per-key
         easing on the destination key, loop/there-and-back *)
      let keys = List.map (function
        | VVec (kt,v,_) -> (kt, VNum v, None)
        | VItems [VNum kt; v] -> (kt, v, None)
        | VItems [VNum kt; v; VStr how] -> (kt, v, Some how)
        | _ -> failwith (Printf.sprintf
            "%s: keys: key is not (time, value) or (time, value, \"easing\") with a time no less than the last"
            (pos_str !call_at))) keys in
      let kind = function
        | VNum _ -> 0 | VVec _ -> 1 | VItems _ -> 2
        | VStr _ -> 3 | VRig _ -> 4 | _ -> 5 in
      (match keys with
       | (_, v0, _) :: rest
         when List.exists (fun (_, v, _) -> kind v <> kind v0) rest ->
           failwith (Printf.sprintf
             "%s: keys: cannot go between those values"
             (pos_str !call_at))
       | _ -> ());
      (match keys with
       | [] -> failwith (Printf.sprintf
           "%s: keys: key 1 is missing: keys(t, [(0, 1), (2, 5)])"
           (pos_str !call_at))
       | _ ->
           let arr = Array.of_list keys in
           let end_ = Array.length arr - 1 in
           let at i = let (kt,_,_) = arr.(i) in kt in
           for i = 0 to end_ do
             if at i < at (max 0 (i - 1)) then
               failwith (Printf.sprintf
                 "%s: keys: key %d is not (time, value) or (time, value, \"easing\") with a time no less than the last"
                 (pos_str !call_at) (i + 1))
           done;
           let how0 = match kw kwargs "ease" VNone with
             | VStr h -> h | _ -> "smooth" in
           let loop_v = kw kwargs "loop" VNone in
           let there_and_back = match loop_v with
             | VStr _ -> true | _ -> false in
           let looping = there_and_back || match loop_v with
             | VNum x -> x <> 0. | _ -> false in
           let t0 = at 0 and len = at end_ -. at 0 in
           let t = ref (t -. t0) in
           if looping && len > 0. then begin
             let all = if there_and_back then len *. 2. else len in
             t := !t -. floor (!t /. all) *. all;
             if !t > len then t := all -. !t
           end;
           let t = !t +. t0 in
           let i = ref 0 in
           while !i + 1 < end_ && at (!i + 1) <= t do incr i done;
           let j = min (!i + 1) end_ in
           let (_, v1, _) = arr.(!i) and (_, v2, how2) = arr.(j) in
           let how = match how2 with Some h -> h | None -> how0 in
           let k = match Anim.shape how
                     ((t -. at !i) /. max (at j -. at !i) 1e-12) with
             | Some k -> k
             | None -> failwith (Printf.sprintf
                 "%s: easing '%s' is not one of smooth, linear, hold, in, out, bounce, spring"
                 (pos_str !call_at) how) in
           if k = 1. then v2
           else call "lerp" ([v1; v2; VNum k], []))
  | "keys", _ ->
      failwith (Printf.sprintf
        "%s: keys: key 1 is missing: keys(t, [(0, 1), (2, 5)])"
        (pos_str !call_at))
  | "resample", [VList pts] | "resample", [VList pts; VNum _] ->
      (* upstream mesh.rt sample_path: intervals total, cubic *)
      let n = match args with
        | [_; VNum n] -> int_of_float n
        | _ -> int_of_float (kwnum kwargs "segs" 64.) in
      let path = Array.of_list
        (List.map (fun (x,y,z) -> Math.v3 x y z) pts) in
      let last = Array.length path - 1 in
      if last < 1 || n = 0 then VList []
      else
        let cubic = match kw kwargs "cubic" VNone with
          | VNum x -> x <> 0. | _ -> true in
        VList (List.init (n + 1) (fun j ->
          let u = float_of_int j /. float_of_int n
                  *. float_of_int last in
          let i = min (int_of_float (floor u)) (last - 1) in
          let t = u -. float_of_int i in
          let a = path.(i) and b = path.(i + 1) in
          let q =
            if cubic then
              let before = if i = 0
                then Math.sub (Math.mul a 2.) b else path.(i - 1) in
              let after = if i + 1 = last
                then Math.sub (Math.mul b 2.) a else path.(i + 2) in
              Anim.span_at before a b after t 1.
            else Math.lerp a b t in
          (q.Math.x, q.Math.y, q.Math.z)))
  | "skeleton", args ->
      (* upstream lang.rt skeleton(): biped/bird/quadruped or a
         custom bone list, size (default 1), add= unscaled bones,
         NAME=(x,y,z) joint places (an _l joint mirrors),
         root=true, names=bob/humanoid/mixamo/unreal *)
      let size = match args with
        | _ :: VNum n :: _ -> n
        | _ -> kwnum kwargs "size" 1. in
      let add = match kw kwargs "add" VNone with
        | VNone -> []
        | VItems _ as v -> bone_specs_of_value v
        | _ -> failwith (Printf.sprintf "%s: skeleton: takes biped, bird, quadruped or a list of bones, and add= a list of bones" (pos_str !call_at)) in
      let root_bone = match kw kwargs "root" VNone with
        | VNum x -> x <> 0. | VStr "true" -> true | _ -> false in
      let like = match kw kwargs "names" VNone with
        | VStr "humanoid" -> 1 | VStr "mixamo" -> 2
        | VStr "unreal" -> 3 | VStr "bob" -> 0
        | VStr other -> failwith (Printf.sprintf
            "%s: skeleton: names='%s' is not humanoid, mixamo or unreal"
            (pos_str !call_at) other)
        | _ -> 0 in
      let joints = List.filter_map (fun (k, v) ->
        match v with
        | VVec (x,y,z)
          when not (List.mem k ["size"; "add"; "root"; "names"]) ->
            Some (k, Math.v3 x y z)
        | _ -> None) kwargs in
      let result = match args with
        | VStr kind :: _ ->
            Rig.skeleton_named ~size ~root_bone ~add ~joints ~like kind
        | VItems _ as bones :: _ ->
            Rig.skeleton_of ~size ~root_bone ~add ~joints ~like
              (bone_specs_of_value bones)
        | _ ->
            Error (Printf.sprintf
              "skeleton: takes biped, bird, quadruped or 1 to %d bones [(name, head, tail, parent), ...]"
              Rig.most) in
      (match result with
       | Ok r -> VRig r
       | Error msg -> rig_fail msg)
  | "drop", _ -> record_drop args kwargs
  | "clips", args ->
      (* lang.rt clips(): motions a GLB has under their names,
         frames go through one after the other; clip is the one
         that runs and t starts at 0 in each. A clip repeats
         unless its motion is one of Anim.once on, or once=
         names it; a name cycle() does not know needs seconds. *)
      let once = match kw kwargs "once" VNone with
        | VStr n -> [n]
        | VItems l -> List.filter_map
            (function VStr n -> Some n | _ -> None) l
        | _ -> [] in
      let entries =
        List.map (fun v -> ((match v with VStr n -> n | _ -> ""),
                            None)) args
        @ List.filter_map (fun (n, v) ->
            if n = "once" then None else Some (n, Some v)) kwargs in
      let bad = ref (if scene.clips = [] then ""
                     else "a second call") in
      List.iter (fun (w, v) ->
        if !bad = "" then begin
          let kind = Anim.kind_of w in
          let secs = match v, kind with
            | Some (VNum d), _ -> d
            | Some _, _ -> 0.
            | None, Some k -> (let (_, life, _) = Anim.moves.(k)
                               in life)
            | None, None -> 0. in
          if not (secs > 0. && secs <= 300.)
             || List.exists (fun (n, _, _) -> n = w) scene.clips
          then bad := w
          else scene.clips <- scene.clips @
              [(w, secs,
                (match kind with Some k -> k | None -> 0)
                < Anim.once && not (List.mem w once))]
        end) entries;
      if !bad <> "" || scene.clips = [] then
        ignore (rig_fail (Printf.sprintf
          "clips: takes the names of all clips, each once, in one call before what moves, with the seconds of those that cycle() does not know: clips(\"idle\", \"walk\", spin=1.5), not '%s'"
          !bad));
      let clip_frames secs fps =
        max (Float.round (secs *. fps)) 1. in
      let fps = env_num "fps" scene.fps in
      let f = ref (env_num "frame" 0.) in
      let i = ref (max (!clip_pick - 1) 0) in
      if !clip_pick = 0 then begin
        (* the frames of all, one clip after the other *)
        let all = List.fold_left (fun acc (_, secs, _) ->
          acc +. clip_frames secs fps) 0. scene.clips in
        f := !f *. all /. env_num "frames" 1.;
        while !i + 1 < List.length scene.clips
              && !f >= clip_frames
                   (let (_, secs, _) = List.nth scene.clips !i
                    in secs) fps do
          f := !f -. clip_frames
              (let (_, secs, _) = List.nth scene.clips !i in secs)
              fps;
          incr i
        done
      end;
      clip_index := !i;
      let (name, secs, _) = List.nth scene.clips !i in
      env_set "frame" (VNum !f);
      env_set "frames" (VNum (clip_frames secs fps));
      env_set "t" (VNum (!f /. fps));
      env_set "clip" (VStr name);
      VNone
  | "pose", (VRig r :: rest) ->
      (* pose turns: kwargs NAME=(rx,ry,rz)|deg, or a positional
         list of (name, turn); move=(x,y,z) shifts the skeleton.
         Exact Rig.pose_turns on a clone. *)
      let turns = ref [] in
      (match rest with
       | VItems l :: _ ->
           List.iter (function
             | VItems [VStr n; v] ->
                 turns := (n, turn_of_value v) :: !turns
             | _ -> ()) l
       | _ -> ());
      List.iter (fun (name, v) ->
        if name <> "move" then
          turns := (name, turn_of_value v) :: !turns) kwargs;
      let move = match List.assoc_opt "move" kwargs with
        | Some (VVec (x,y,z)) -> Math.v3 x y z | _ -> Math.zero in
      (match Rig.pose_turns ~move r (List.rev !turns) with
       | Ok r -> VRig r
       | Error msg -> rig_fail msg)
  | "pose", _ ->
      rig_fail "pose: takes a skeleton (or pose) first"
  | "cycle", (VRig r :: rest) ->
      (* exact Anim.cycle: ready-made motions from anim.txt;
         time is (frame, frames, fps) from the script env, as
         upstream Interp.time; clips() named any -> whole cycles *)
      let kind = match rest with VStr s :: _ -> s | _ -> "" in
      let n = match rest with
        | _ :: VNum n :: _ -> Some n | _ -> None in
      let style = kwnum kwargs "style" 1. in
      let stride = kwnum kwargs "stride" 0. in
      let bank = kwnum kwargs "bank" 0. in
      let travel = match kw kwargs "travel" VNone with
        | VNum x -> x <> 0. | VStr "true" -> true | _ -> false in
      let path_pts = match kw kwargs "path" VNone with
        | VList pts ->
            Array.of_list (List.map (fun (x,y,z) -> Math.v3 x y z) pts)
        | VItems items ->
            Array.of_list (List.filter_map (function
              | VVec (x,y,z) -> Some (Math.v3 x y z) | _ -> None) items)
        | _ -> [||] in
      let fps = env_num "fps" scene.fps in
      let time = (env_num "frame" 0.,
                  env_num "frames" (float_of_int scene.frames), fps) in
      (match Anim.cycle ?n ~style ~stride ~path_pts ~bank ~travel
               ~clips:(scene.clips <> []) ~time r kind with
       | Ok (r, speed) -> scene.speed <- speed; VRig r
       | Error msg -> rig_fail msg)
  | "cycle", (rig :: _) -> rig
  | "reach", (VRig r :: VStr bone :: VVec (tx,ty,tz) :: _) ->
      let bend = match kw kwargs "bend" VNone with
        | VVec (x,y,z) -> Math.v3 x y z
        | _ -> Math.v3 nan nan nan in
      let turn = match kw kwargs "turn" VNone with
        | VVec (x,y,z) -> Math.v3 x y z
        | _ -> Math.v3 nan nan nan in
      (match Rig.reach_to r bone (Math.v3 tx ty tz) bend turn with
       | Ok (r, short) ->
           if short > 0. then
             note_warn (Printf.sprintf
               "reach: %s is %.3f short of its target" bone short);
           VRig r
       | Error msg -> rig_fail msg)
  | "reach", _ ->
      rig_fail "reach: takes a pose, a bone and a point"
  | "jiggle", (VRig r :: rest) ->
      if !jiggle_again = 1 then VRig r
      else jiggle_op r rest kwargs
  | "jiggle", (rig :: _) ->
      if !jiggle_again = 1 then rig
      else if !jiggle_again = 2 then begin
        (* push is worked out in jiggle_op for a rig; a non-rig
           here still stops the rerun with what it was given *)
        jiggle_asked := Some rig;
        raise Jiggle_asked
      end
      else rig_fail "jiggle: argument 'rig' must be a pose"
  | "bone", (VRig r :: VStr name :: rest) ->
      let along = match rest with VNum a :: _ -> a | _ -> 0. in
      (match Rig.bone_pos ~along r name with
       | Some p -> VVec (p.Math.x, p.Math.y, p.Math.z)
       | None -> rig_fail (Rig.bone_error "bone" r name))
  | "bone", _ -> VVec (0.,0.,0.)
  | "loft", [VItems rings] ->
      (* upstream: loft([(z, [(x,y),...]),...], segs=24, t=0,
         align=true) skins z sections, counts may differ, t>0
         an open wall; loft([[(x,y,z),...],...], closed=)
         skins 3D sections of one count, a one-point tip *)
      let zform = rings <> [] && List.for_all (function
        | VItems [VNum _; VList _] -> true | _ -> false) rings in
      if zform then begin
        let zs = List.map (function
          | VItems [VNum z; VList pts] ->
              (z, List.map (fun (x,y,_) -> (x, y)) pts)
          | _ -> assert false) rings in
        let segs = int_of_float
          (kwnum kwargs "segs" (kwnum kwargs "segments" 24.)) in
        let t = kwnum kwargs "t"
          (kwnum kwargs "thickness" (kwnum kwargs "wall" 0.)) in
        let align = match kw kwargs "align" VNone with
          | VNum x -> x <> 0. | _ -> true in
        shape (mk_mesh_part (fun _ -> 0.)
                 (Mesh.loft_z_prim zs segs t align))
      end else begin
      let rings = List.map (function
        | VList pts -> pts
        | VItems [VNum z; VList pts] ->
            List.map (fun (x,y,_) -> (x,y,z)) pts
        | VItems l -> List.filter_map (function VVec v -> Some v | _ -> None) l
        | _ -> []) rings in
      let segs = ref [] in
      let rec pairs = function
        | a :: (b :: _ as rest) ->
            List.iter2 (fun p q -> segs := sd_segment p q 0.01 :: !segs)
              (List.filteri (fun i _ -> i < List.length b) a)
              (List.filteri (fun i _ -> i < List.length a) b);
            pairs rest
        | _ -> () in
      pairs rings;
      let fs = Array.of_list !segs in
      let allpts = List.concat rings in
      let (mnx,mny,mnz,mxx,mxy,mxz) =
        List.fold_left (fun (a,b,c,d,e,f) (x,y,z) ->
          (min a x, min b y, min c z, max d x, max e y, max f z))
          (1e9,1e9,1e9,-1e9,-1e9,-1e9) allpts in
      shape (mk_mesh_part (fun (x,y,z) ->
        let dx = max (mnx-.x) (x-.mxx) in
        let dy = max (mny-.y) (y-.mxy) in
        let dz = max (mnz-.z) (z-.mxz) in
        let outside = sqrt (max 0. dx ** 2. +. max 0. dy ** 2.
                            +. max 0. dz ** 2.) in
        if outside > 0.05 then outside
        else Array.fold_left (fun acc f -> min acc (f (x,y,z))) 1e9 fs)
        (Mesh.loft_gen (List.map (List.map (fun (x,y,z) -> Math.v3 x y z)) rings)
           (match kw kwargs "closed" VNone with VNum x -> x <> 0. | _ -> false)))
      end
  | "sweep", [VList profile; VList path] ->
      let prof = List.map (fun (x,y,_) -> (x,y)) profile in
      let scale = match kw kwargs "scale" (kw kwargs "scales" VNone) with
        | VNum x -> [x]
        | VItems l -> List.map num l
        | _ -> (match kw kwargs "scale_end" VNone with
                | VNum x -> [1.; x] | _ -> [1.]) in
      let closed = match kw kwargs "closed" VNone with
        | VNum x -> x <> 0. | _ -> false in
      let top = match kw kwargs "top" (kw kwargs "up" VNone) with
        | VVec (x,y,z) -> Math.v3 x y z
        | VStr "x" -> Math.v3 1. 0. 0.
        | VStr "y" -> Math.v3 0. 1. 0.
        | VStr "z" -> Math.v3 0. 0. 1.
        | VStr other ->
            failwith (Printf.sprintf
              "%s: sweep: up must be a direction (x, y, z), not '%s'"
              (pos_str !call_at) other)
        | _ -> Math.zero in
      let cap = match kw kwargs "cap" VNone with
        | VStr "flat" -> 0
        | VStr "round" -> 1
        | VStr "round_tip" -> 2
        | VStr other ->
            failwith (Printf.sprintf
              "%s: sweep: unknown cap '%s' (valid: flat round round_tip)"
              (pos_str !call_at) other)
        | _ -> 0 in
      List.iteri (fun i x ->
        if x < 0. || (x = 0. && i > 0
                      && i < List.length scale - 1) then
          failwith (pos_str !call_at
            ^ ": sweep: scales must be above 0 except at an end"))
        scale;
      (match path with
       | (ax,ay,az) :: (bx,by,bz) :: _
         when Math.len top > 0. ->
           let d = Math.norm (Math.v3 (bx-.ax) (by-.ay) (bz-.az)) in
           let u = Math.norm top in
           if abs_float (Math.dot d u) > 0.999999 then
             failwith (pos_str !call_at
               ^ ": sweep: up= must not run along the path")
       | _ -> ());
      if closed then begin
        let clean =
          let rec go = function
            | a :: (b :: _ as rest) when a = b -> go rest
            | a :: rest -> a :: go rest
            | [] -> [] in
          let c = go path in
          match c with
          | first :: _ ->
              (match List.rev c with
               | last :: rest when last = first && rest <> [] ->
                   List.rev rest
               | _ -> c)
          | [] -> c in
        let scale =
          List.fold_left (fun acc (x,y,z) ->
            max acc (max (abs_float x)
                       (max (abs_float y) (abs_float z))))
            1. clean in
        let distinct =
          List.fold_left (fun acc ((x,y,z) as q) ->
            if List.exists (fun (a,b,c) ->
                 abs_float (x-.a) < 1e-9 *. scale
                 && abs_float (y-.b) < 1e-9 *. scale
                 && abs_float (z-.c) < 1e-9 *. scale) acc
            then acc else q :: acc) [] clean in
        if List.length distinct < 3 then
          failwith
            "sweep: closed path of 3 or more distinct points";
        let n = List.length clean in
        if n >= 3 then begin
          let a = Array.of_list clean in
          for i = 0 to n - 1 do
            let (px,py,pz) = a.((i + n - 1) mod n) in
            let (cx,cy,cz) = a.(i) in
            let (nx,ny,nz) = a.((i + 1) mod n) in
            let ux, uy, uz = cx-.px, cy-.py, cz-.pz in
            let vx, vy, vz = nx-.cx, ny-.cy, nz-.cz in
            let lu = sqrt (ux*.ux+.uy*.uy+.uz*.uz) in
            let lv = sqrt (vx*.vx+.vy*.vy+.vz*.vz) in
            if lu > 0. && lv > 0. then begin
              let sx = ux/.lu +. vx/.lv in
              let sy = uy/.lu +. vy/.lv in
              let sz = uz/.lu +. vz/.lv in
              if sx*.sx +. sy*.sy +. sz*.sz < 1e-18 then
                failwith
                  "sweep: a closed path does not double back on itself"
            end
          done
        end
      end;
      let m = Mesh.sweep
        (List.map (fun (x,y,z) -> Math.v3 x y z) path) prof scale
        (kwnum kwargs "twist" 0.) closed true top cap in
      shape (mk_mesh_part (fun _ -> 1e9) m)
  | "radial", [VPart _ as part; VNum n] ->
      apply_pipe "radial" part ([VNum n], kwargs)
  | "str", [a] ->
      VStr (match a with VNum x ->
              if x = floor x then string_of_int (int_of_float x)
              else string_of_float x
            | VStr str -> str | _ -> "")
  | "volume", [VPart p] -> let (v,_,_) = part_stats p in VNum v
  | "bbox", [VPart p] ->
      let (_,mn,mx) = part_stats p in VList [mn; mx]
  | "size_x", [VPart p] ->
      let (_,(a,_,_),(e,_,_)) = part_stats p in VNum (e-.a)
  | "size_y", [VPart p] ->
      let (_,(_,b,_),(_,f,_)) = part_stats p in VNum (f-.b)
  | "size_z", [VPart p] ->
      let (_,(_,_,c),(_,_,g)) = part_stats p in VNum (g-.c)
  | "grounded", [VPart p] ->
      let (_,(_,_,c),_) = part_stats p in
      VNum (if abs_float (c -. kwnum kwargs "z" 0.) < 0.2 then 1. else 0.)
  | "connected", [] -> failwith "connected: expected a part"
  | "connected", [VPart p] ->
      (match p.mesh with
       | Some m when m.Mesh.faces <> [] ->
           let nf = List.length m.Mesh.faces in
           let parent = Array.init nf (fun i -> i) in
           let rec find i =
             if parent.(i) = i then i
             else (parent.(i) <- find parent.(i); parent.(i)) in
           let by_vert = Hashtbl.create 1024 in
           List.iteri (fun fi f ->
             List.iter (fun vi ->
               match Hashtbl.find_opt by_vert vi with
               | Some fj ->
                   let a = find fi and b = find fj in
                   if a <> b then parent.(a) <- b
               | None -> Hashtbl.replace by_vert vi fi) f)
             m.Mesh.faces;
           let roots = Hashtbl.create 16 in
           for i = 0 to nf - 1 do
             Hashtbl.replace roots (find i) ()
           done;
           VNum (if Hashtbl.length roots <= 1 then 1. else 0.)
       | _ -> VNum 0.)
  | "section_area", [VPart p; VNum z] ->
      VNum (fst (section_of_part p z))
  | "section", sargs when
      (match sargs with [VPart _; VNum _] -> true
       | _ -> (match kw kwargs "p" VNone, kw kwargs "z" VNone with
               | VPart _, VNum _ -> true | _ -> false)) ->
      let (p, z) = match sargs with
        | [VPart p; VNum z] -> (p, z)
        | _ -> (match kw kwargs "p" VNone, kw kwargs "z" VNone with
                | VPart p, VNum z -> (p, z)
                | _ -> assert false) in
      let (area, loops) = section_of_part p z in
      let line = Printf.sprintf "section z=%s: area=%.4f loops=%d"
                   (Num.f64_to_string z) area loops in
      scene.log <- scene.log @ [line];
      VItems [VNum area; VNum (float_of_int loops)]
  | "section_loops", [VPart p; VNum z] ->
      VNum (float_of_int (snd (section_of_part p z)))
  | "clearance", [VPart a; VPart b] when a.mesh <> None && b.mesh <> None ->
      (match a.mesh, b.mesh with
       | Some ma, Some mb ->
           let d = gap_fast ma mb in
           scene.log <- scene.log @ [Printf.sprintf "clearance: %.4f" d];
           VNum d
       | _ -> VNum 0.)
  | "clearance", [VPart a; VPart b] ->
      (* min over grid of a.sdf+b.sdf approx: sample surface of a *)
      let best = ref 1e9 in
      let n = 24 in
      for i = 0 to n-1 do
        for j = 0 to n-1 do
          for k = 0 to n-1 do
            let pt = (-3. +. 6.*.float_of_int i/.float_of_int n,
                      -3. +. 6.*.float_of_int j/.float_of_int n,
                      -3. +. 6.*.float_of_int k/.float_of_int n) in
            let da = a.sdf pt in
            if abs_float da < 0.3 then
              best := min !best (b.sdf pt)
          done
        done
      done;
      VNum !best
  | ("swing_clear" | "slide_clear") as nm, [] ->
      let part_kw names =
        let rec go = function
          | [] -> VNone
          | k :: rest -> (match kw kwargs k VNone with
                          | VNone -> go rest | v -> v) in
        go names in
      (match part_kw ["a"; "moving"], part_kw ["b"; "obstacle"] with
       | VPart _ as a, (VPart _ as b) -> call nm ([a; b], kwargs)
       | _ -> failwith (nm ^ ": expected a part"))
  | ("swing_clear" | "slide_clear") as nm, [VPart a; VPart b] ->
      let turns = nm = "swing_clear" in
      (match a.mesh, b.mesh with
       | Some ma, Some mb ->
           let origin = match kw kwargs "origin" VNone with
             | VVec o -> o | _ -> (0.,0.,0.) in
           let dirv = match kw kwargs (if turns then "axis" else "dir") VNone with
             | VStr "x" -> (1.,0.,0.) | VStr "-x" -> (-1.,0.,0.)
             | VStr "y" -> (0.,1.,0.) | VStr "-y" -> (0.,-1.,0.)
             | VStr "z" -> (0.,0.,1.)
             | VStr "-z" -> (0.,0.,-1.) | VVec d -> d
             | VStr other ->
                 failwith (Printf.sprintf
                   "%s: %s must be x, y or z, not '%s'"
                   nm (if turns then "axis" else "dir") other)
             | _ -> if turns then (0.,0.,1.) else (1.,0.,0.) in
           let dl = sqrt (let (x,y,z)=dirv in x*.x+.y*.y+.z*.z) in
           let (dx,dy,dz) = if dl > 0. then
             let (x,y,z)=dirv in (x/.dl,y/.dl,z/.dl) else dirv in
           let end_ = kwnum kwargs (if turns then "deg" else "dist")
                        (if turns then 90. else 1.) in
           let steps = int_of_float (kwnum kwargs "steps" 24.) in
           let tol = kwnum kwargs "tol" 0. in
           if tol < 0. then
             failwith (nm ^ ": tol must not be negative");
           let to_ (p : Math.v3) t =
             if turns then begin
               (* upstream lang.rt about(): quaternion turn, whose
                  rounding decides ties in the least gap *)
               let (ox,oy,oz) = origin in
               let o = Math.v3 ox oy oz in
               Math.add o
                 (Rig.Quat.turn
                    (Rig.Quat.about (Math.v3 dx dy dz) t)
                    (Math.sub p o))
             end else
               Math.v3 (p.Math.x+.dx*.t) (p.Math.y+.dy*.t) (p.Math.z+.dz*.t) in
           let (g, at) = Gauge.gap_on_way ma mb end_ steps tol to_ in
           let g = max g 0. in
           scene.log <- scene.log @
             [Printf.sprintf "%s: %.4f at %g" nm g at];
           VNum g
       | _ -> VNum 1.)
  | ("swing_clear" | "slide_clear"), _ -> VNum 1.
  | "print", args ->
      let rec show = function
        | VNum x -> Num.f64_to_string x
        | VStr s -> s
        | VVec (x,y,z) ->
            "[" ^ Num.f64_to_string x ^ ", " ^ Num.f64_to_string y
            ^ ", " ^ Num.f64_to_string z ^ "]"
        | VList l ->
            "[" ^ String.concat ", "
                    (List.map (fun v -> show (VVec v)) l) ^ "]"
        | VItems l ->
            "[" ^ String.concat ", " (List.map show l) ^ "]"
        | VPart _ -> "<mesh>"
        | VRig r ->
            String.concat "; " (List.init (Rig.bone_count r)
              (fun i ->
                let b = Rig.get r i in
                Printf.sprintf "%s (%s, %s, %s)%s"
                  (Rig.name r i)
                  (Num.f64_to_string b.Rig.head.Math.x)
                  (Num.f64_to_string b.Rig.head.Math.y)
                  (Num.f64_to_string b.Rig.head.Math.z)
                  (if b.Rig.up >= 0 && b.Rig.up < Rig.bone_count r
                      && b.Rig.up <> i
                   then " <- " ^ Rig.name r b.Rig.up else "")))
        | VNone -> "none" in
      scene.log <- scene.log @
        [String.concat "" (List.map (fun v -> show v ^ " ") args)];
      VNone
  | "check", _ -> VNone
  | "flick", [a] ->
      let h = sin (num a*.91.7) *. 43758.5453 in
      VNum (0.85 +. 0.3*.(h-.floor h))
  | "rand", [a; b] -> VNum (rand01 (num a) (num b))
  | "len", [VItems l] -> VNum (float_of_int (List.length l))
  | "len", [VList l] -> VNum (float_of_int (List.length l))
  | "len", [VStr str] -> VNum (float_of_int (String.length str))
  | "rand", [a] ->
      VNum (rand01 (num a) (kwnum kwargs "seed" 0.))
  | "skybox", _ ->
      (* equirectangular panorama backdrop: PNG (sRGB) or .hdr.
         skybox(path, rotation=deg, strength=0..1): strength
         blends the picture over the world gradient (0 = plain
         gradient, 1 = full picture), so a film can fade the
         sky in.  Sampled by the fast rasteriser, the path
         tracer (env) and the legacy raymarcher alike. *)
      let path = match args with
        | VStr p :: _ -> p
        | _ -> (match kw kwargs "path" VNone with
                | VStr p -> p
                | _ -> (match kw kwargs "hdri" VNone with
                        | VStr p -> p
                        | _ -> failwith (Printf.sprintf
                            "%s: skybox: give the panorama path in quotes, skybox(\"sky.png\")"
                            (pos_str !call_at)))) in
      if path = "" then failwith (Printf.sprintf
        "%s: skybox: empty panorama path" (pos_str !call_at));
      scene.hdri_path <- path; scene.hdri <- None;
      scene.hdri_rot <- kwnum kwargs "rotation" scene.hdri_rot;
      scene.skybox_strength <-
        clamp (kwnum kwargs "strength" 1.) 0. 1.;
      scene.world_set <- true;
      VNone
  | "world", _ ->
      (* upstream lang.rt world: sky=false, colours sRGB->linear *)
      let w = scene.rworld in
      let (top, horizon, bottom) =
        match kw kwargs "color" VNone with
        | VNone -> (w.Render.top, w.Render.horizon, w.Render.bottom)
        | v -> let c = v3_of_vec (color_value v (0.,0.,0.)) in (c, c, c) in
      let col k cur =
        let (x,y,z) = (cur.Math.x, cur.Math.y, cur.Math.z) in
        v3_of_vec (kwcolor kwargs k (x,y,z)) in
      let physical = kwnum kwargs "physical" w.Render.physical in
      let sun_strength = ref w.Render.sun_strength in
      if physical > 0. && !sun_strength = 0. then sun_strength := 3.;
      let sun_dir = match kw kwargs "sun" VNone with
        | VVec d ->
            if !sun_strength = 0. then sun_strength := 3.;
            Math.norm (v3_of_vec d)
        | _ -> w.Render.sun_dir in
      scene.rworld <- { Render.top = col "top" top;
        horizon = col "horizon" horizon; bottom = col "bottom" bottom;
        strength = kwnum kwargs "strength" w.Render.strength;
        glow = col "glow" w.Render.glow;
        glow_height = kwnum kwargs "glow_height" w.Render.glow_height;
        physical; sun_dir;
        sun_strength = kwnum kwargs "sun_strength" !sun_strength;
        fog = kwnum kwargs "fog" w.Render.fog;
        fog_color = col "fog_color" w.Render.fog_color;
        fog_height = kwnum kwargs "fog_height" w.Render.fog_height;
        sweep = w.Render.sweep; room = w.Render.room };
      scene.sun_color <- kwcolor kwargs "sun_color" scene.sun_color;
      scene.sun_size <- kwnum kwargs "sun_size" scene.sun_size;
      scene.world_set <- true;
      (match kw kwargs "hdri" VNone with
       | VStr path -> scene.hdri_path <- path; scene.hdri <- None
       | _ -> ());
      scene.hdri_rot <- kwnum kwargs "rotation" scene.hdri_rot;
      VNone
  | "sun", _ ->
      (* upstream: dir is the direction the rays travel *)
      let dir = match args with
        | VVec d :: _ -> d
        | _ -> (match kw kwargs "dir" VNone with
                | VVec d -> d | _ -> (-0.4, 0.5, -0.75)) in
      let power = kwnum kwargs "power" (kwnum kwargs "strength" 3.) in
      let l = { (Render.mk_light Render.Sun Math.zero
                   (v3_of_vec dir)
                   (v3_of_vec (kwcolor kwargs "color" (1.,0.96,0.9)))
                   power)
                with Render.radius = kwnum kwargs "angle" 0.5 } in
      scene.rlights <- scene.rlights @ [l]; VNone
  | "ground", _ ->
      (* upstream ground() is apply_material on ground_mat,
         kept here as a full part; legacy ground_* fields are
         mirrors for the studio/sweep checks *)
      (match args with
       | [] -> ()
       | VStr _ :: _ -> ()
       | _ -> failwith (Printf.sprintf
           "%s: ground: argument 'name' must be a preset in quotes (or give color=); render(ground=false) hides the ground"
           (pos_str !call_at)));
      (match kw kwargs "name" VNone, kw kwargs "tag" VNone with
       | VNone, VNone | VStr _, _ | VNone, VStr _ -> ()
       | _ -> failwith (Printf.sprintf
           "%s: ground: argument 'name' must be a preset in quotes (or give color=); render(ground=false) hides the ground"
           (pos_str !call_at)));
      let z_kw = kw kwargs "z" VNone in
      let kwargs = List.filter (fun (k, _) -> k <> "z") kwargs in
      (match apply_pipe "mat" (VPart scene.ground_part)
               (args, kwargs) with
       | VPart gp ->
           scene.ground_part <- gp;
           scene.ground_color <- gp.color;
           scene.ground_rough <- gp.rough;
           scene.ground_shader <- gp.shader;
           scene.ground_color2 <- gp.color2;
           scene.ground_scale <- gp.shader_scale;
           scene.ground_bump <- gp.bump;
           scene.ground_clearcoat <- gp.clearcoat;
           scene.ground_snow <- gp.snow;
           scene.ground_lit <- gp.lit;
           scene.ground_wear <- gp.wear;
           scene.ground_rough_var <- gp.rough_var;
           scene.ground_aniso <- gp.aniso;
           scene.ground_brush <- gp.brush;
           scene.ground_tex_paths <- gp.tex_paths;
           scene.ground_tex_scale <- gp.tex_scale
       | _ -> ());
      (match z_kw with
       | VNum z -> scene.ground_z <- Some z | _ -> ());
      scene.ground_on <- true; VNone
  | "snow", _ | "rain", _ | "fog", _ | "wind", _ ->
      (* upstream lang.rt snow/rain/fog/wind -> scene.air + world
         fog. unit = metres per scene unit; fog is per metre. *)
      let unit = Export.unit_mm scene.unit /. 1000. in
      scene.air_t <- env_num "frame" 0. /. env_num "fps" 30.;
      scene.air_fps <- env_num "fps" 30.;
      List.iter (fun k ->
        match kw kwargs k VNone with
        | VNum _ | VNone -> ()
        | _ -> failwith (Printf.sprintf
                 "%s: %s: argument '%s' must be a number"
                 (pos_str !call_at) name k))
        ["amount"; "size"; "gust"; "fog"; "wet"; "drift";
         "height"; "density"];
      let wind_of at_name =
        (* upstream: only wind() takes speed by position *)
        match (if name = "wind" then List.nth_opt args 0 else None) with
        | Some (VNum x) -> (x, 0., 0.)
        | Some (VVec v) -> v
        | _ -> (match kw kwargs at_name VNone with
                | VNum x -> (x, 0., 0.)
                | VVec v -> v
                | _ -> scene.air_wind) in
      if name = "wind" then begin
        (match List.nth_opt args 0, kw kwargs "speed" VNone with
         | Some (VNum _ | VVec _), _ | None, (VNum _ | VVec _ | VNone) -> ()
         | _ -> failwith (Printf.sprintf
                  "%s: wind: argument 'speed' must be a number or (x,y,z)"
                  (pos_str !call_at)));
        scene.air_wind <- wind_of "speed"
      end
      else begin
        scene.air_wind <- wind_of "wind";
        let much = match args with
          | VNum d :: _ -> d
          | _ -> kwnum kwargs "amount"
                   (if name = "fog" then 0.02 else 1.) in
        scene.air_lit <- true;
        if name = "fog" then begin
          let w = scene.rworld in
          scene.rworld <- { w with Render.fog = much *. unit;
            fog_height = kwnum kwargs "height" w.Render.fog_height;
            fog_color = v3_of_vec (kwcolor kwargs "color"
              (w.Render.fog_color.Math.x, w.Render.fog_color.Math.y,
               w.Render.fog_color.Math.z)) }
        end else begin
          scene.air_much <- much;
          scene.air_rain <- name = "rain";
          scene.air_size <- (match args with
            | _ :: VNum z :: _ -> z
            | _ -> kwnum kwargs "size" scene.air_size);
          scene.air_wet <- if scene.air_rain
            then kwnum kwargs "wet" 0.8 else 0.;
          let w = scene.rworld in
          let fog = kwnum kwargs "fog"
            (if w.Render.fog = 0. then much *. 0.008
             else w.Render.fog /. unit) *. unit in
          scene.rworld <- { w with Render.fog = fog };
          let (wx,wy,wz) = scene.air_wind in
          let wlen = sqrt (wx*.wx +. wy*.wy +. wz*.wz) in
          scene.air_low <- kwnum kwargs "drift"
            (if scene.air_rain then 0.
             else much *. 0.015 *. min wlen 10.) *. unit
        end
      end;
      scene.air_gust <- kwnum kwargs "gust" scene.air_gust;
      VNone
  | "photo", _ ->
      if not scene.photo then begin
        scene.photo <- true; scene.tonemap <- "film"; scene.lens_k <- 0.5;
        scene.spp <- max scene.spp 96
      end;
      ignore (call "render" (args, kwargs)); VNone
  | "rect2d", [] ->
      call "rect2d" ([VNum (kwnum kwargs "w"
                              (kwnum kwargs "width" 1.));
                      VNum (kwnum kwargs "h" 1.)], kwargs)
  | "rect2d", [VNum w] ->
      call "rect2d" ([VNum w; VNum (kwnum kwargs "h" w)], kwargs)
  | "rect2d", [VNum w; VNum h] ->
      let at2 = match kw kwargs "at" VNone with
        | VVec (x,y,_) -> (x,y) | _ -> (0.,0.) in
      value_of_loops (Flat.rect2d ~at:at2
        ~r:(kwnum kwargs "r" 0.) ~segs:(int_of_float (kwnum kwargs "segs" 8.)) w h)
  | "circle2d", [] ->
      call "circle2d" ([VNum (kwnum kwargs "r"
                               (kwnum kwargs "d"
                                  (kwnum kwargs "diameter" 2.) /. 2.))],
                       kwargs)
  | "circle2d", [VNum r] ->
      let at2 = match kw kwargs "at" VNone with
        | VVec (x,y,_) -> (x,y) | _ -> (0.,0.) in
      value_of_loops (Flat.circle2d ~at:at2 ~segs:(int_of_float (kwnum kwargs "segs" 32.)) r)
  | "smooth", _ ->
      (match args with
       | (VPart _ | VItems _ | VList []) as base :: rest ->
           (* upstream: a mesh/list first argument is the part,
              the angle follows; otherwise smooth() sets the
              scene default *)
           apply_pipe "smooth" base (rest, kwargs)
       | _ ->
           let a = match args with
             | [VNum a] -> a | _ -> kwnum kwargs "angle" 35. in
           scene.default_smooth <- (if a > 0. then a else -1.);
           VNone)
  | "flat", _ ->
      (match args with
       | [] -> scene.default_smooth <- -1.; VNone
       | (VPart _ | VItems _ | VList []) as base :: rest ->
           apply_pipe "flat" base (rest, kwargs)
       | _ -> failwith (Printf.sprintf
                "%s: flat: argument 'part' must be a mesh"
                (pos_str !call_at)))
  | "units", _ ->
      let u = match args with
        | [VStr u] -> Some u
        | _ -> (match kw kwargs "unit" VNone with
                | VStr u -> Some u | _ -> None) in
      (match u with
       | Some u ->
           let known = ["m";"meter";"meters";"metre";"metres";"mm";
             "millimeter";"millimeters";"millimetre";"millimetres";"cm";
             "centimeter";"centimeters";"centimetre";"centimetres";"um";
             "micron";"microns";"micrometer";"micrometers";"micrometre";
             "micrometres";"in";"inch";"inches";"ft";"foot";"feet"] in
           let u_norm =
             let t = String.trim u |> String.lowercase_ascii in
             match t with
             | "m" | "meter" | "meters" | "metre" | "metres" -> "m"
             | "cm" | "centimeter" | "centimeters" | "centimetre"
             | "centimetres" -> "cm"
             | "mm" | "millimeter" | "millimeters" | "millimetre"
             | "millimetres" -> "mm"
             | "um" | "micron" | "microns" | "micrometer"
             | "micrometers" | "micrometre" | "micrometres" -> "um"
             | "in" | "inch" | "inches" -> "in"
             | "ft" | "foot" | "feet" -> "ft"
             | _ -> "" in
           if u_norm = "" then
             failwith (Printf.sprintf
               "%s: units: unknown unit '%s' (valid: m, cm, mm, um, in, ft)"
               (pos_str !call_at) u);
           ignore known;
           scene.unit <- u_norm
       | None -> ());
      VNone
  | "del", _ ->
      let name = match args, kw kwargs "name" (kw kwargs "tag" VNone) with
        | [VStr n], _ -> n
        | _, VStr n -> n
        | _ -> "" in
      if name <> "" then begin
        incr parts_gen;
        let keep = List.map (fun (n,_) -> n <> name) scene.parts in
        scene.parts <- List.filter (fun (n,_) -> n <> name) scene.parts;
        scene.placements <- List.filter_map (fun (k, pl) ->
          if k then Some pl else None)
          (List.combine keep scene.placements);
        Hashtbl.remove parts_name_set name;
        env_remove name
      end;
      VNone
  | "fillet2d", [sketch; VNum r] ->
      (match loops_of_value sketch with
       | Some ls -> value_of_loops
           (Flat.fillet2d ~segs:(int_of_float (kwnum kwargs "segs" 6.)) r ls)
       | None -> failwith "fillet2d: 'points' must be a sketch")
  | "chamfer2d", [sketch; VNum d] ->
      (match loops_of_value sketch with
       | Some ls -> value_of_loops (Flat.chamfer2d d ls)
       | None -> failwith "chamfer2d: 'points' must be a sketch")
  | "offset2d", [sketch; VNum d] ->
      (match loops_of_value sketch with
       | Some ls ->
           let join = match kw kwargs "join" VNone with
             | VStr "round" -> `Round
             | VStr "miter" | VNone -> `Miter
             | _ -> failwith "offset2d: join must be miter or round" in
           value_of_loops (Flat.offset2d ~join
             ~segs:(int_of_float (kwnum kwargs "segs" 6.)) d ls)
       | None -> failwith "offset2d: 'points' must be a sketch")
  | "union2d", [a; b] ->
      (match loops_of_value a, loops_of_value b with
       | Some la, Some lb -> value_of_loops (Flat.union2d la lb)
       | _ -> failwith "union2d: 'a'/'b' must be sketches")
  | "cut2d", [a; b] ->
      (match loops_of_value a, loops_of_value b with
       | Some la, Some lb -> value_of_loops (Flat.cut2d la lb)
       | _ -> failwith "cut2d: 'a'/'b' must be sketches")
  | "intersect2d", [a; b] ->
      (match loops_of_value a, loops_of_value b with
       | Some la, Some lb -> value_of_loops (Flat.intersect2d la lb)
       | _ -> failwith "intersect2d: 'a'/'b' must be sketches")
  | "noise", [VNum x; VNum y; VNum z] ->
      let seed = kwnum kwargs "seed" 0. in
      let h a b c =
        let s = sin (a*.127.1 +. b*.311.7 +. c*.74.7 +. seed*.17.3)
          *. 43758.5453 in
        s -. floor s in
      let xi = floor x and yi = floor y and zi = floor z in
      let xf = x-.xi and yf = y-.yi and zf = z-.zi in
      let u = xf*.xf*.(3.-.2.*.xf) and v = yf*.yf*.(3.-.2.*.yf)
      and w = zf*.zf*.(3.-.2.*.zf) in
      let lerp a b t = a +. (b-.a)*.t in
      VNum (lerp
        (lerp (lerp (h xi yi zi) (h (xi+.1.) yi zi) u)
              (lerp (h xi (yi+.1.) zi) (h (xi+.1.) (yi+.1.) zi) u) v)
        (lerp (lerp (h xi yi (zi+.1.)) (h (xi+.1.) yi (zi+.1.)) u)
              (lerp (h xi (yi+.1.) (zi+.1.))
                    (h (xi+.1.) (yi+.1.) (zi+.1.)) u) v) w)
  | "ellipse2d", [VNum rx; VNum ry] ->
      let at2 = match kw kwargs "at" VNone with
        | VVec (x,y,_) -> (x,y) | _ -> (0.,0.) in
      value_of_loops (Flat.ellipse2d ~at:at2 ~segs:(int_of_float (kwnum kwargs "segs" 32.)) rx ry)
  | "slot2d", [VNum l; VNum w] ->
      let at2 = match kw kwargs "at" VNone with
        | VVec (x,y,_) -> (x,y) | _ -> (0.,0.) in
      value_of_loops (Flat.slot2d ~at:at2 ~segs:(int_of_float (kwnum kwargs "segs" 16.)) l w)
  | "arch2d", [VNum hw; VNum spring; VNum top] ->
      (* arch opening loop: straight legs + elliptical arc,
         72 segments by default (was 5 hand points = polygon) *)
      let segs = max 8 (int_of_float (kwnum kwargs "segs" 72.)) in
      if hw <= 0. || top <= spring || spring < 0. then
        failwith "arch2d: need half_w > 0 and top > spring >= 0";
      let rise = top -. spring in
      let arc = List.init (segs + 1) (fun i ->
        let a = Float.pi *. float_of_int i /. float_of_int segs in
        (-. hw *. cos a, spring +. rise *. sin a, 0.)) in
      VList ((-.hw, 0., 0.) :: arc @ [(hw, 0., 0.)])
  | "regpoly2d", [VNum n; VNum rad] ->
      if not (Float.is_finite n) || n <> floor n then
        failwith "regpoly2d: n must be a whole number of at least 3";
      let at2 = match kw kwargs "at" VNone with
        | VVec (x,y,_) -> (x,y) | _ -> (0.,0.) in
      value_of_loops (Flat.regpoly2d ~at:at2
        ~rot:(kwnum kwargs "rot" 0.) (int_of_float n) rad)
  | "bezier", bargs ->
      let pts = match bargs with
        | VList pts :: _ -> pts
        | _ -> (match kw kwargs "pts" (kw kwargs "points" VNone) with
                | VList pts -> pts
                | _ -> fail_bad_args "bezier") in
      let segs = int_of_float
        (match bargs with
         | _ :: VNum n :: _ -> n
         | _ -> kwnum kwargs "segs"
                  (kwnum kwargs "segments" (kwnum kwargs "n" 24.))) in
      let pts = Array.of_list pts in
      let m = Array.length pts in
      if m < 4 then VList (Array.to_list pts)
      else begin
        let out = ref [] in
        let i = ref 0 in
        while !i + 3 < m do
          let (x0,y0,z0) = pts.(!i) and (x1,y1,z1) = pts.(!i+1) in
          let (x2,y2,z2) = pts.(!i+2) and (x3,y3,z3) = pts.(!i+3) in
          for k = 0 to segs-1 do
            let t = float_of_int k /. float_of_int segs in
            let u = 1. -. t in
            let b a b c d =
              u*.u*.u*.a +. 3.*.u*.u*.t*.b +. 3.*.u*.t*.t*.c +. t*.t*.t*.d in
            out := (b x0 x1 x2 x3, b y0 y1 y2 y3, b z0 z1 z2 z3) :: !out
          done;
          i := !i + 3
        done;
        VList (List.rev (pts.(m-1) :: !out))
      end
  | ("nurbs" | "bspline" as nurbs_name), nargs_ ->
      (* upstream nurbs(pts, degree=3, segs=32, weights=);
         degree clamped 1..5, weights one per point, all
         above 0, at least two points *)
      let pts = match nargs_ with
        | VList pts :: _ -> pts
        | _ -> (match kw kwargs "pts" (kw kwargs "points" VNone) with
                | VList pts -> pts
                | _ -> fail_bad_args nurbs_name) in
      if List.length pts < 2 then
        failwith (Printf.sprintf
          "%s: %s: needs at least two points" (pos_str !call_at)
          nurbs_name);
      let degree_f = match nargs_ with
        | _ :: VNum d :: _ -> d
        | _ -> kwnum kwargs "degree" (kwnum kwargs "deg" 3.) in
      let degree = max 1 (min 5 (int_of_float degree_f)) in
      let degree = min degree (List.length pts - 1) in
      let segs = int_of_float
        (match nargs_ with
         | _ :: _ :: VNum n :: _ -> n
         | _ -> kwnum kwargs "segs" (kwnum kwargs "segments" 32.)) in
      let weights = match nargs_ with
        | _ :: _ :: _ :: VItems l :: _ -> List.map num l
        | _ -> (match kw kwargs "weights" VNone with
                | VItems l -> List.map num l | _ -> []) in
      if weights <> [] && List.length weights <> List.length pts then
        failwith (Printf.sprintf
          "%s: %s: weights must be one for each point (%d weights, %d points)"
          (pos_str !call_at) nurbs_name (List.length weights)
          (List.length pts));
      if List.exists (fun w -> not (w > 0.)) weights then
        failwith (Printf.sprintf
          "%s: %s: weights must be above 0" (pos_str !call_at)
          nurbs_name);
      let pts = Array.of_list pts in
      let m = Array.length pts in
      let w i = match List.nth_opt weights i with
        | Some x -> x | None -> 1. in
      (* clamped uniform knots, de Boor *)
      let knots = Array.init (m + degree + 1) (fun i ->
        if i <= degree then 0.
        else if i >= m then 1.
        else float_of_int (i - degree) /. float_of_int (m - degree)) in
      let eval u =
        let u = clamp u 0. 0.999999 in
        let span = ref degree in
        while !span < m - 1 && knots.(!span+1) <= u do incr span done;
        let d = Array.init (degree+1) (fun j ->
          let idx = !span - degree + j in
          let (x,y,z) = pts.(idx) in
          let wi = w idx in (x*.wi, y*.wi, z*.wi, wi)) in
        for r = 1 to degree do
          for j = degree downto r do
            let idx = !span - degree + j in
            let denom = knots.(idx + degree - r + 1) -. knots.(idx) in
            let alpha = if denom = 0. then 0.
              else (u -. knots.(idx)) /. denom in
            let (ax,ay,az,aw) = d.(j-1) and (bx,by,bz,bw) = d.(j) in
            d.(j) <- ((1.-.alpha)*.ax +. alpha*.bx,
                      (1.-.alpha)*.ay +. alpha*.by,
                      (1.-.alpha)*.az +. alpha*.bz,
                      (1.-.alpha)*.aw +. alpha*.bw)
          done
        done;
        let (x,y,z,wi) = d.(degree) in
        (x/.wi, y/.wi, z/.wi) in
      VList (List.init (segs+1) (fun i ->
        eval (float_of_int i /. float_of_int segs)))
  | "mpfb_face", [] ->
      mpfb_part (part_of (mk_mesh_part (sd_box (0.1, 0.1, 0.1))
                   (Mesh.make_box 0.01 0.01 0.01)))
        (mpfb_character_of_kwargs kwargs) kwargs
  | "load_character", [VStr path] ->
      let c = try Mpfb_character.load path
        with Invalid_argument e ->
          failwith (pos_str !call_at ^ ": " ^ e) in
      mpfb_part (part_of (mk_mesh_part (sd_box (0.1, 0.1, 0.1))
                   (Mesh.make_box 0.01 0.01 0.01))) c kwargs
  | "save_character", [VStr path] ->
      let c = mpfb_character_of_kwargs kwargs in
      (try Mpfb_character.save path c
       with Invalid_argument e ->
         failwith (pos_str !call_at ^ ": " ^ e));
      VStr path
  | "mpfb_rig", [] ->
      let c = mpfb_character_of_kwargs kwargs in
      let json = try Mpfb_character.rig_json c
        with Invalid_argument e ->
          failwith (pos_str !call_at ^ ": " ^ e) in
      (match kw kwargs "path" VNone with
       | VStr path ->
           let oc = open_out path in
           output_string oc json; output_char oc '\n';
           close_out oc; VStr path
       | _ -> print_endline json; VStr json)
  | "mpfb_catalog", [] ->
      let json = try Mpfb_character.catalog_json ()
        with Invalid_argument e ->
          failwith (pos_str !call_at ^ ": " ^ e) in
      (match kw kwargs "path" VNone with
       | VStr path ->
           let oc = open_out path in
           output_string oc json; output_char oc '\n';
           close_out oc; VStr path
       | _ -> print_endline json; VStr json)
  | "load", [VStr path] | "import", [VStr path] ->
      (* upstream cli load_file error wording *)
      let lower = String.lowercase_ascii path in
      let supported =
        List.exists (fun suf -> Filename.check_suffix lower suf)
          [".stl"; ".obj"; ".ply"; ".off"; ".3mf"; ".glb";
           ".gltf"] in
      if not supported then
        failwith ("unsupported mesh format: " ^ path);
      let loaded =
        try Read.load_file path
        with Sys_error msg ->
          let detail =
            if String.length msg >= 18
               && (let i = ref 0 in
                   while !i + 18 <= String.length msg
                         && String.sub msg !i 18
                            <> "No such file or di" do
                     incr i
                   done;
                   !i + 18 <= String.length msg)
            then "No such file or directory (os error 2)"
            else msg in
          failwith ("reading " ^ path ^ ": " ^ detail) in
      if loaded.Read.bad || loaded.Read.parts = [] then
        failwith (path
          ^ (if loaded.Read.why = "" then
               ": the file is empty, broken or cut short"
             else if String.length loaded.Read.why > 0
                     && loaded.Read.why.[0] = ':'
             then loaded.Read.why
             else ": " ^ loaded.Read.why));
      (* Read.part carries no material name yet; recover glTF
         material names (upstream read.rt m.name) from the file *)
      let mat_names =
        let lower = String.lowercase_ascii path in
        if Filename.check_suffix lower ".glb"
           || Filename.check_suffix lower ".gltf" then
          (try
             let ic = open_in_bin path in
             let data = really_input_string ic (in_channel_length ic) in
             close_in ic;
             let find_from pat start =
               let lp = String.length pat and ld = String.length data in
               let rec go i = if i + lp > ld then None
                 else if String.sub data i lp = pat then Some i
                 else go (i+1) in
               go start in
             match find_from "\"materials\"" 0 with
             | None -> []
             | Some at ->
                 let names = ref [] and pos = ref at in
                 let rec scan () =
                   match find_from "\"name\"" !pos with
                   | None -> ()
                   | Some i ->
                       let j = ref (i + 6) in
                       while !j < String.length data
                             && (data.[!j] = ' ' || data.[!j] = ':') do
                         incr j done;
                       if !j < String.length data && data.[!j] = '"' then begin
                         let buf = Buffer.create 16 in
                         incr j;
                         while !j < String.length data
                               && data.[!j] <> '"' do
                           if data.[!j] = '\\'
                              && !j + 1 < String.length data then
                             incr j;
                           Buffer.add_char buf data.[!j]; incr j
                         done;
                         names := Buffer.contents buf :: !names;
                         pos := !j; scan ()
                       end in
                 scan (); List.rev !names
           with _ -> [])
        else [] in
      let mat_name_of i =
        match List.nth_opt mat_names i with
        | Some n when n <> "" -> n
        | _ -> (match mat_names with n :: _ when n <> "" -> n
                | _ -> "default") in
      let yup = kw kwargs "yup" (VNum 0.) <> VNum 0. in
      let turn (m : Mesh.mesh) : Mesh.mesh =
        if not yup then m
        else { m with Mesh.verts = Array.map (fun q ->
          Math.v3 q.Math.x (-. q.Math.z) q.Math.y) m.Mesh.verts } in
      (* OBJ vt corners as a uv soup over the loaded triangles,
         so exports keep the picture (upstream read.rt) *)
      let soup_of_read rps scale =
        let entries = ref [] in
        List.iter (fun (rp : Read.part) ->
          if rp.Read.uv <> [] then begin
            let m = turn rp.Read.mesh in
            List.iter2 (fun f fuv ->
              let boxed = List.length fuv <> List.length f in
              let fuv = if boxed
                        then List.map (fun _ -> (0., 0.)) f
                        else fuv in
              let corners = List.combine f fuv in
              (* upstream 1.3.2 uv::face: warped quad fan
                 rotated as tri_mesh cuts it *)
              let corners =
                match corners with
                | a :: rest
                  when List.length corners = 4
                       && Mesh.quad_split m f = 2 ->
                  rest @ [a]
                | _ -> corners in
              match corners with
              | (a, ua) :: rest ->
                  let rec fan = function
                    | (b, ub) :: ((c, uc) :: _ as tl) ->
                        let pos i =
                          Math.mul m.Mesh.verts.(i) scale in
                        let z = if boxed then 0. else 1. in
                        entries := Math.v3 (fst uc) (snd uc) z
                          :: Math.v3 (fst ub) (snd ub) z
                          :: Math.v3 (fst ua) (snd ua) z
                          :: pos c :: pos b :: pos a :: !entries;
                        fan tl
                    | _ -> () in
                  fan rest
              | [] -> ()) m.Mesh.faces rp.Read.uv
          end) rps;
        match !entries with
        | [] -> None
        | _ -> Some (Array.of_list (List.rev !entries)) in
      let with_soup part m soup =
        match soup with
        | None -> part
        | Some s ->
            let corners = Mesh.uv_soup_corners m s in
            { part with uv_soup = Some (m, s);
                        uv = Some (Array.to_list
                          (Array.map
                             (fun q -> (q.Math.x, q.Math.y))
                             corners)) } in
      if kw kwargs "parts" VNone <> VNone
         && kw kwargs "parts" (VNum 0.) <> VNum 0. then begin
        (* statement form: every part under its own name, scaled
           from the file unit to the scene unit (upstream) *)
        let from = match kw kwargs "from" VNone with
          | VStr u -> u
          | _ -> if loaded.Read.unit <> "" then loaded.Read.unit
                 else if Filename.check_suffix lower ".glb"
                         || Filename.check_suffix lower ".gltf"
                 then "m" else "mm" in
        let to_ = match kw kwargs "to" VNone with
          | VStr u -> u | _ -> from in
        let k = Export.unit_mm from /. Export.unit_mm to_ in
        (* scene.parts is newest-first; insert in reverse so
           report order is file order, as upstream *)
        (* upstream 1.3.3: a part split by vertex colours
           enters as its name_colorN shades instead *)
        let expanded = List.concat_map (fun (rp : Read.part) ->
          if rp.Read.shades = [] then [rp] else rp.Read.shades)
          loaded.Read.parts in
        List.iteri (fun ri (rp : Read.part) ->
          let pi = List.length expanded - 1 - ri in
          let m = Mesh.cleanup (turn rp.Read.mesh) in
          let m = if k = 1. then m else
            { m with Mesh.verts = Array.map (fun q ->
              Math.v3 (q.Math.x*.k) (q.Math.y*.k) (q.Math.z*.k))
              m.Mesh.verts } in
          let (r,g,b) = (rp.Read.color.Math.x, rp.Read.color.Math.y,
                         rp.Read.color.Math.z) in
          match mk_mesh_part (fun _ -> 1.) m with
          | VPart part ->
              incr parts_gen;
              scene.parts <- (rp.Read.name,
                { (with_soup part m (soup_of_read [rp] k))
                  with color = (r,g,b); mat_name = mat_name_of pi;
                            emissive = (rp.Read.emissive.Math.x,
                                        rp.Read.emissive.Math.y,
                                        rp.Read.emissive.Math.z);
                            alpha = rp.Read.alpha;
                            metal = rp.Read.metallic;
                            rough = rp.Read.roughness })
                :: scene.parts;
              Hashtbl.replace parts_name_set rp.Read.name ();
              scene.placements <- None :: scene.placements
          | _ -> ()) (List.rev expanded);
        scene.unit <- to_;
        VNone
      end else begin
      let want = match kw kwargs "part" VNone with
        | VStr n -> n | _ -> "" in
      let chosen =
        if want = "" then loaded.Read.parts
        else List.filter (fun (rp : Read.part) ->
          rp.Read.name = want) loaded.Read.parts in
      if want <> "" && chosen = [] then
        failwith ("load: the file has no part '" ^ want ^ "', only"
          ^ String.concat "" (List.map (fun (rp : Read.part) ->
              " " ^ rp.Read.name)
              (List.filteri (fun i _ -> i < 30) loaded.Read.parts)));
      let loaded_mesh =
        Mesh.cleanup (turn (Mesh.append_many
          (List.map (fun (rp : Read.part) -> rp.Read.mesh) chosen))) in
      let loaded_color = match chosen with
        | rp :: _ -> (rp.Read.color.Math.x, rp.Read.color.Math.y,
                      rp.Read.color.Math.z)
        | [] -> (0.7,0.7,0.7) in
      let loaded_metal = match chosen with
        | rp :: _ -> rp.Read.metallic | [] -> 0. in
      let loaded_rough = match chosen with
        | rp :: _ -> rp.Read.roughness | [] -> 0.5 in
      let loaded_emissive = match chosen with
        | rp :: _ -> (rp.Read.emissive.Math.x, rp.Read.emissive.Math.y,
                      rp.Read.emissive.Math.z)
        | [] -> (0.,0.,0.) in
      let loaded_alpha = match chosen with
        | rp :: _ -> rp.Read.alpha | [] -> 1. in
      let tris = ref [] in
      List.iter (fun f ->
        let vs = List.map (fun i ->
          let q = loaded_mesh.Mesh.verts.(i) in
          (q.Math.x, q.Math.y, q.Math.z)) f in
        let rec fan = function
          | a :: b :: (c :: _ as tl) ->
              tris := (a,b,c) :: !tris; fan (a :: tl)
          | _ -> () in
        fan vs) loaded_mesh.Mesh.faces;
      let tris_list = List.filter (fun (a,b,c) ->
        vlen (vcross (vsub b a) (vsub c a)) > 1e-9) !tris in
      tris := tris_list;
      let signed_vol =
        let o = match !tris with (a,_,_) :: _ -> a
                | [] -> (0.,0.,0.) in
        List.fold_left (fun acc (a,b,c) ->
          acc +. vdot (vsub a o) (vcross (vsub b a) (vsub c a))
                 /. 6.) 0. !tris in
      let flip = if signed_vol < 0. then -1. else 1. in
      let tris = Array.of_list !tris in
      if Array.length tris = 0 then
        failwith ("load: no triangles in " ^ path);
      (* spatial hash of triangles by centroid, signed distance via
         nearest triangle normal *)
      let cell = 0.5 in
      let table = Hashtbl.create 4096 in
      Array.iteri (fun i ((ax,ay,az),(bx,by,bz),(cx,cy,cz)) ->
        let k = (int_of_float (floor ((ax+.bx+.cx)/.3./.cell)),
                 int_of_float (floor ((ay+.by+.cy)/.3./.cell)),
                 int_of_float (floor ((az+.bz+.cz)/.3./.cell))) in
        Hashtbl.replace table k
          (i :: (try Hashtbl.find table k with Not_found -> []))) tris;
      let tri_dist p (a,b,c) =
        (* distance to triangle, sign by face normal *)
        let ab = vsub b a and ac = vsub c a and ap = vsub p a in
        let d1 = vdot ab ap and d2 = vdot ac ap in
        let bp = vsub p b in
        let d3 = vdot ab bp and d4 = vdot ac bp in
        let cp = vsub p c in
        let d5 = vdot ab cp and d6 = vdot ac cp in
        let vc = d1*.d4 -. d3*.d2 in
        let vb = d5*.d2 -. d1*.d6 in
        let va = d3*.d6 -. d5*.d4 in
        let closest =
          if d1 <= 0. && d2 <= 0. then a
          else if d3 >= 0. && d4 <= d3 then b
          else if d6 >= 0. && d5 <= d6 then c
          else if vc <= 0. && d1 >= 0. && d3 <= 0. then
            vadd a (vscale (d1/.(d1-.d3)) ab)
          else if vb <= 0. && d2 >= 0. && d6 <= 0. then
            vadd a (vscale (d2/.(d2-.d6)) ac)
          else if va <= 0. && (d4-.d3) >= 0. && (d5-.d6) >= 0. then
            vadd b (vscale ((d4-.d3)/.((d4-.d3)+.(d5-.d6))) (vsub c b))
          else
            let denom = 1. /. (va+.vb+.vc) in
            vadd a (vadd (vscale (vb*.denom) ab) (vscale (vc*.denom) ac)) in
        let dist = vlen (vsub p closest) in
        let n = vcross ab ac in
        if flip *. vdot n (vsub p closest) < 0. then -.dist else dist in
      let inside p =
        let dir = (1.,0.1234567,0.0456789) in
        let count = ref 0 in
        Array.iter (fun (a,b,c) ->
          let e1 = vsub b a and e2 = vsub c a in
          let h = vcross dir e2 in
          let det = vdot e1 h in
          if abs_float det > 1e-12 then begin
            let inv = 1. /. det in
            let s = vsub p a in
            let u = inv *. vdot s h in
            if u >= 0. && u <= 1. then begin
              let q = vcross s e1 in
              let v = inv *. vdot dir q in
              if v >= 0. && u +. v <= 1. then begin
                let t = inv *. vdot e2 q in
                if t > 1e-9 then incr count
              end
            end
          end) tris;
        !count mod 2 = 1 in
      (match mk_mesh_part (fun p ->
        let (x,y,z) = p in
        let cx = int_of_float (floor (x/.cell)) in
        let cy = int_of_float (floor (y/.cell)) in
        let cz = int_of_float (floor (z/.cell)) in
        let best = ref 1e9 in
        for dx = -2 to 2 do for dy = -2 to 2 do for dz = -2 to 2 do
          match Hashtbl.find_opt table (cx+dx,cy+dy,cz+dz) with
          | None -> ()
          | Some idxs -> List.iter (fun i ->
              let d = tri_dist p tris.(i) in
              if abs_float d < abs_float !best then best := d) idxs
        done done done;
        if !best > 1e8 then 1.
        else if inside p then -. abs_float !best
        else abs_float !best) loaded_mesh with
       | VPart part -> shape (VPart {
           (with_soup part loaded_mesh (soup_of_read chosen 1.))
           with
           color = loaded_color; mat_name = mat_name_of 0;
           emissive = loaded_emissive;
           alpha = loaded_alpha; metal = loaded_metal;
           rough = loaded_rough })
       | v -> shape v)
      end
  | "gear", gargs ->
      let arg_num i name default =
        match List.nth_opt gargs i with
        | Some v -> num v
        | None -> kwnum kwargs name default in
      let teeth = arg_num 0 "teeth" nan in
      if not (teeth >= 4. && teeth <= 200.)
         || teeth <> floor teeth then
        failwith (Printf.sprintf
          "%s: gear: teeth must be a whole number from 4 to 200, not %s"
          (pos_str !call_at) (Num.f64_to_string teeth));
      let module_ = arg_num 1 "module" (kwnum kwargs "m" 1.) in
      let h = arg_num 2 "h" (kwnum kwargs "height" 1.) in
      let pressure_angle =
        arg_num 3 "pressure_angle" (kwnum kwargs "pa" 20.) in
      let bore = arg_num 4 "bore" 0. in
      (match Mesh.gear ~teeth:(int_of_float teeth) ~module_ ~h
               ~pressure_angle ~bore with
       | Error e ->
           failwith (Printf.sprintf "%s: %s" (pos_str !call_at) e)
       | Ok gear_mesh ->
           let outline = Array.of_list
             (Mesh.gear_outline (int_of_float teeth) module_
                pressure_angle) in
           shape (mk_mesh_part (fun (x, y, z) ->
             let n = Array.length outline in
             let best = ref infinity and inside = ref false in
             for i = 0 to n - 1 do
               let (ax, ay) = outline.(i) in
               let (bx, by) = outline.((i + 1) mod n) in
               let ex = bx -. ax and ey = by -. ay in
               let len2 = ex *. ex +. ey *. ey in
               let t = if len2 = 0. then 0.
                       else max 0. (min 1.
                         (((x -. ax) *. ex +. (y -. ay) *. ey) /. len2)) in
               let dx = x -. (ax +. t *. ex) in
               let dy = y -. (ay +. t *. ey) in
               let d = sqrt (dx *. dx +. dy *. dy) in
               if d < !best then best := d;
               if (ay > y) <> (by > y)
                  && x < (bx -. ax) *. (y -. ay) /. (by -. ay) +. ax
               then inside := not !inside
             done;
             let d_outline = if !inside then -. !best else !best in
             let r = sqrt (x *. x +. y *. y) in
             let d2 = max d_outline (bore -. r) in
             let dz = abs_float z -. h *. 0.5 in
             if d2 > 0. || dz > 0. then
               sqrt (max 0. d2 *. max 0. d2
                     +. max 0. dz *. max 0. dz)
             else max d2 dz) gear_mesh))
  | ("thread" | "helix" as thread_name), targs ->
      (* upstream thread(r_minor, r_major=1.15*r_minor,
         pitch=0.3*r_minor, turns=4, segs=28); Sculta names
         r0/r_min/r_in/r, r1/r_out/r_maj, p, n, segments;
         helix is the Sculta name for the same primitive.
         segs clamped 12..96, a fractional count an error;
         r_major must exceed r_minor, turns over a quarter. *)
      let tnum i names default =
        match List.nth_opt targs i with
        | Some v -> num v
        | None ->
            let rec go = function
              | [] -> default
              | nm :: rest ->
                  (match kw kwargs nm VNone with
                   | VNum x -> x | _ -> go rest) in
            go names in
      let r_minor = tnum 0 ["r_minor"; "r_min"; "r_in"; "r0"; "r"] nan in
      if not (r_minor > 0.) then
        failwith (Printf.sprintf
          "%s: %s: r_minor must be above 0" (pos_str !call_at)
          thread_name);
      let r_major = tnum 1 ["r_major"; "r_maj"; "r_out"; "r1"]
                      (1.15 *. r_minor) in
      if not (r_major > r_minor) then
        failwith (Printf.sprintf
          "%s: %s: r_major must be more than r_minor"
          (pos_str !call_at) thread_name);
      let pitch = tnum 2 ["pitch"; "p"] (0.3 *. r_minor) in
      let turns = tnum 3 ["turns"; "n"] 4. in
      if not (turns > 0.25) then
        failwith (Printf.sprintf
          "%s: %s: turns must be more than a quarter turn"
          (pos_str !call_at) thread_name);
      let segs_f = tnum 4 ["segs"; "segments"] 28. in
      if segs_f <> floor segs_f then
        failwith (Printf.sprintf
          "%s: %s: segs must be a whole number, not %s"
          (pos_str !call_at) thread_name
          (Num.f64_to_string segs_f));
      let segs = max 12 (min 96 (int_of_float segs_f)) in
      let rings = max 8 (min 2048
                    (int_of_float (ceil (turns *. 8.)))) in
      let h = pitch *. turns in
      let clamp x = max 0. (min 1. x) in
      shape (mk_mesh_part (fun pt ->
        let (x,y,z) = pt in
        let rad = sqrt (x *. x +. y *. y) in
        let f = atan2 y x /. (2. *. Float.pi) in
        let ph0 = z /. pitch -. f in
        let ph = ph0 -. floor ph0 in
        let w = clamp (min (ph -. 0.12) (0.88 -. ph) /. 0.32) in
        let fade = clamp (min z (h -. z) /. (pitch *. 0.35)) in
        let r = r_minor +. (r_major -. r_minor) *. w *. fade in
        max (rad -. r) (max (-. z) (z -. h)))
        (Mesh.make_thread r_minor r_major pitch h segs rings))
  | "scatter", [VPart p; VNum count] ->
      let seed = kwnum kwargs "seed" 0. in
      let sel = match kw kwargs "faces" VNone with
        | VStr f -> f | _ -> "" in
      if not (count >= 1.) then
        failwith (pos_str !call_at
                  ^ ": scatter: count must be at least 1");
      let n = max 1 (min 65536 (int_of_float count)) in
      (match p.mesh with
       | Some m ->
           let pts = scatter_pts m n sel seed in
           if pts = [] then
             failwith
               "scatter: faces= must be what some face of the part is: top bottom left right front back sides all";
           VList (List.map (fun q -> (q.Math.x, q.Math.y, q.Math.z)) pts)
       | None ->
           failwith
             "scatter: faces= must be what some face of the part is: top bottom left right front back sides all")
  | "spline", [VList pts] | "spline", [VList pts; VNum _] ->
      let n = match args with [_; VNum n] -> int_of_float n | _ -> 8 in
      let closed = match kw kwargs "closed" VNone with
        | VNum x -> x <> 0. | _ -> false in
      let arr = Anim.spline
        (Array.of_list (List.map (fun (x,y,z) -> Math.v3 x y z) pts))
        n closed in
      VList (Array.to_list
               (Array.map (fun q -> (q.Math.x, q.Math.y, q.Math.z)) arr))
  | "arc_tube", [] ->
      let (cx,cy,cz) = match kw kwargs "center" VNone with
        | VVec c -> c | _ -> (0.,0.,0.) in
      call "arc_tube" ([VVec (cx,cy,cz); VNum (kwnum kwargs "rx" 0.1)], kwargs)
  | "arc_tube", [VVec (cx,cy,cz); VNum rx] ->
      let rz = kwnum kwargs "rz" rx in
      let start = kwnum kwargs "start" (-90.) *. Float.pi/.180. in
      let finish = kwnum kwargs "end" 90. *. Float.pi/.180. in
      let r = kwnum kwargs "r" 0.08 in
      let n = int_of_float (kwnum kwargs "segs" 24.) in
      let pts = List.init (n+1) (fun i ->
        let a = start +. (finish-.start)*.float_of_int i/.float_of_int n in
        (cx+.rx*.cos a, cy, cz+.rz*.sin a)) in
      let rec segs = function
        | a :: (b :: _ as rest) -> sd_segment a b r :: segs rest
        | _ -> [] in
      let fs = segs pts in
      shape (mk_mesh_part (fun pt -> List.fold_left (fun acc f -> min acc (f pt)) 1e9 fs)
        (Mesh.tube (List.map (fun (x,y,z) -> Math.v3 x y z) pts)
           (List.map (fun _ -> r) pts) 12))
  | "terrain", [VNum sx; VNum sy; VNum height] ->
      (* upstream mesh.rt make_terrain/terrain_h verbatim *)
      let res = kwnum kwargs "res" 128. in
      if sx <= 0. || sy <= 0. || height <= 0.
         || res < 2. || res > 2048. then
        failwith "terrain: sizes and height must be positive, res 2..2048";
      let seed = kwnum kwargs "seed" 0. in
      let oct = int_of_float (clamp (kwnum kwargs "octaves" 6.) 1. 12.) in
      let ridged = kwnum kwargs "ridged" 0. in
      let falloff = kwnum kwargs "falloff" 0. in
      let feature = kwnum kwargs "scale" 0. in
      let flat = match kw kwargs "flat" VNone with
        | VVec v -> v | _ -> (0., 0., 0.) in
      (* height grid via KERNEL (C landed, OCaml reference,
         SA loud): value_noise fbm per vertex was boxed-Int64
         hash3 x8 x octaves in OCaml (hills ~3x oracle) *)
      let long = max sx sy in
      let nx = max 2 (int_of_float (Float.round (res *. sx /. long))) in
      let ny = max 2 (int_of_float (Float.round (res *. sy /. long))) in
      let f = if feature > 0. then feature else long *. 0.3 in
      let (fx, fy, fr) = flat in
      let dip = if fr > 0. then height *. 0.03 else 0. in
      let zb = -.dip -. height *. 0.005 in
      let w = nx + 3 in
      let zs = Array.make (w * (ny + 1)) 0. in
      Eval_kernel.terrain_grid nx ny
        [| sx; sy; height; f; seed; float_of_int oct; ridged;
           falloff; long; fx; fy; fr; dip; zb |] zs;
      let verts = Array.init (w * (ny + 1)) (fun k ->
        let i = k mod w in
        let ix = if i > nx then (nx + 2 - i) * nx else i in
        Math.v3 (sx *. (float_of_int ix /. float_of_int nx -. 0.5))
                (sy *. (float_of_int (k / w) /. float_of_int ny -. 0.5))
                zs.(k)) in
      let faces = ref [] in
      let first = List.init w (fun k -> w - 1 - k) in
      let last = List.init w (fun k -> ny * w + k) in
      (* reverse iteration conses in final order: no List.rev
         pass over 40k faces *)
      for k = w - 1 downto 0 do
        for j = ny - 1 downto 0 do
          let a = j * w + k in
          let b = j * w + ((k + 1) mod w) in
          faces := [a; b; b + w; a + w] :: !faces
        done
      done;
      let mesh = { Mesh.verts; faces = first :: last :: !faces } in
      (* upstream make_terrain ends m.smooth = 70 (round 24:
         sunset horizon); assignment stamps the scene default
         only over smooth=0, explicit smooth()/flat() after
         still override *)
      (match shape (mk_mesh_part (fun (_, _, z) -> z) mesh) with
       | VPart p -> VPart { p with smooth_angle = 70. }
       | v -> v)
  | "box", [] ->
      let sx = kwnum kwargs "sx" (kwnum kwargs "width" 1.) in
      let sy = kwnum kwargs "sy" (kwnum kwargs "depth" sx) in
      let sz = kwnum kwargs "sz" (kwnum kwargs "height" sy) in
      shape (mk_mesh_part (sd_box (sx/.2., sy/.2., sz/.2.))
               (Mesh.make_box sx sy sz))
  | "cyl", [] ->
      call "cyl" ([VNum (kwnum kwargs "r" 0.5);
                   VNum (kwnum kwargs "h" 1.)], kwargs)
  | "sphere", [] ->
      call "sphere" ([VNum (kwnum kwargs "r"
                       (kwnum kwargs "radius" 0.5))], kwargs)
  | "cone", [] ->
      call "cone" ([VNum (kwnum kwargs "r0" 0.);
                    VNum (kwnum kwargs "r1" 0.5);
                    VNum (kwnum kwargs "h" 1.)], kwargs)
  | "torus", [] ->
      call "torus" ([VNum (kwnum kwargs "R" 1.);
                     VNum (kwnum kwargs "r" 0.25)], kwargs)
  | "plane", [] ->
      let sx = kwnum kwargs "sx" 1. in
      call "plane" ([VNum sx; VNum (kwnum kwargs "sy" sx)], kwargs)
  | "plane", [a] ->
      call "plane" ([a; a], kwargs)
  | "box", [a;b;c] ->
      let v = mk_mesh_part (sd_box (num a/.2., num b/.2., num c/.2.))
                (Mesh.make_box (num a) (num b) (num c)) in
      shape v
  | "box", [a] -> shape (mk_mesh_part (let s = num a/.2. in sd_box (s,s,s))
                (Mesh.make_box (num a) (num a) (num a)))
  | "box", [a;b] -> shape (mk_mesh_part (sd_box (num a/.2., num b/.2., num b/.2.))
                (Mesh.make_box (num a) (num b) (num b)))
  | "cyl", [r] -> call "cyl" ([r; VNum (kwnum kwargs "h" 1.)], kwargs)
  | "cyl", [r;h;VNum sg] ->
      call "cyl" ([r;h], ("segs", VNum sg) :: kwargs)
  | "cyl", [r;h] ->
      let segs = count_clamp (kwnum kwargs "segs" 32.) 3. 4096. in
      let v = mk_mesh_part (sd_cyl (num r) (num h))
                (Mesh.make_cyl (num r) (num h) segs) in
      shape v
  | "cone", [r0;r1;h;VNum sg] ->
      call "cone" ([r0;r1;h], ("segs", VNum sg) :: kwargs)
  | "cone", [r0;r1;h] ->
      let segs = count_clamp
        (kwnum kwargs "segs" (kwnum kwargs "segments" 32.)) 3. 4096. in
      shape (mk_mesh_part (sd_cone (num r0) (num r1) (num h))
                (Mesh.make_cone (num r0) (num r1) (num h) segs))
  | "pipe", [ro;ri;h;VNum sg] ->
      call "pipe" ([ro;ri;h], ("segs", VNum sg) :: kwargs)
  | "pipe", [ro;ri;h] -> shape (mk_mesh_part (sd_pipe (num ro) (num ri) (num h)) (Mesh.make_pipe (num ro) (num ri) (num h) (count_clamp (kwnum kwargs "segs" (kwnum kwargs "segments" 32.)) 3. 4096.)))
  | "sphere", [r; VNum sg] ->
      call "sphere" ([r], ("segs", VNum sg) :: kwargs)
  | "sphere", [r] ->
      let segs = count_clamp
        (kwnum kwargs "segs" (kwnum kwargs "segments" 32.)) 4. 4096. in
      let rings = count_clamp
        (kwnum kwargs "rings" (float_of_int (Mesh.default_rings segs)))
        3. 2048. in
      shape (mk_mesh_part (sd_sphere (num r))
                (Mesh.make_sphere (num r) segs rings))
  | "torus", [big;small;VNum sg] ->
      call "torus" ([big;small], ("segs", VNum sg) :: kwargs)
  | "torus", [big;small] ->
      let segs = count_clamp
        (kwnum kwargs "segs" (kwnum kwargs "segments" 32.)) 3. 4096. in
      let rings = count_clamp
        (kwnum kwargs "rings" (float_of_int (Mesh.default_rings segs)))
        3. 2048. in
      shape (mk_mesh_part (sd_torus_xz (num big) (num small))
                (Mesh.make_torus (num big) (num small) segs rings))
  | "plane", [a;b] ->
      let t = kwnum kwargs "t" 0.001 in
      if t = 0. && Float.is_finite (num a *. num b) then
        shape (mk_thin_part (fun (_, _, z) -> z)
                 (Mesh.plane_thin (num a) (num b)))
      else
        shape (mk_mesh_part (sd_box (num a/.2., num b/.2., t/.2.))
                  (Mesh.make_box (num a) (num b) t))
  | "polygon", [n;r;h] ->
      shape (mk_mesh_part (sd_polygon_prism (count_clamp (num n) 3. 4096.) (num r) (num h))
                (Mesh.make_polygon (count_clamp (num n) 3. 4096.) (num r) (num h)))
  | "icosphere", [r] ->
      shape (mk_mesh_part (sd_sphere (num r))
                (Mesh.make_icosphere (num r) 1))
  | "icosphere", [r; sd] ->
      shape (mk_mesh_part (sd_sphere (num r))
                (Mesh.make_icosphere (num r)
                   (max 0 (min 6 (int_of_float (num sd))))))
  | "sheet", sheet_args ->
      (* upstream sheet(rows, t=0.02, wrap_u=false); Sculta
         names grid/points/pts, thickness/wall, closed *)
      let rows = match sheet_args with
        | [VItems rows] -> rows
        | _ -> (match kw kwargs "rows"
                      (kw kwargs "grid"
                         (kw kwargs "points" (kw kwargs "pts" VNone))) with
                | VItems rows -> rows
                | _ -> failwith "sheet rows") in
      let rows = List.map (function
        | VList pts -> pts | _ -> failwith "sheet row") rows in
      let t = kwnum kwargs "t"
        (kwnum kwargs "thickness" (kwnum kwargs "wall" 0.02)) in
      let segs = ref [] in
      List.iter (fun row ->
        let rec go = function
          | a :: (b :: _ as rest) -> segs := (a,b,t/.2.) :: !segs; go rest
          | _ -> () in go row) rows;
      let wrap = match kw kwargs "wrap_u"
                       (kw kwargs "closed" VNone) with
        | VNum x -> x <> 0. | _ -> false in
      let grid = List.map (List.map (fun (x,y,z) -> Math.v3 x y z)) rows in
      if t = 0. then begin
        let (mesh, soup) = Mesh.sheet_thin grid wrap in
        if mesh.Mesh.faces = []
           || not (Float.is_finite (Mesh.area mesh)) then
          failwith (pos_str !call_at
            ^ ": sheet: needs 2 or more rows of as many finite (x,y,z) points (2 or more, 3 with wrap_u) and t from 0 on");
        shape (mk_thin_part (sd_segments_indexed !segs) (mesh, soup))
      end else begin
        if not (t > 1e-6) then
          failwith (pos_str !call_at
            ^ ": sheet: needs 2 or more rows of as many finite (x,y,z) points (2 or more, 3 with wrap_u) and t from 0 on");
        let mesh =
          match List.find_map (fun (r0, t0, w0, m) ->
            if r0 == rows && t0 = t && w0 = wrap then Some m
            else None) !sheet_cache with
          | Some m -> m
          | None ->
            let m = Mesh.sheet grid t wrap in
            if List.length !sheet_cache < 256 then
              sheet_cache := (rows, t, wrap, m) :: !sheet_cache;
            m in
        shape (mk_mesh_part (sd_segments_indexed !segs) mesh)
      end
  | "mesh", mesh_args ->
      (* upstream 1.4 mesh(vertices, faces, uvs=): polygons by
         corner numbers from 0, a (u,v) for each vertex *)
      let arg k name = match List.nth_opt mesh_args k with
        | Some v -> v | None -> kw kwargs name VNone in
      let fail_mesh name i what =
        failwith (Printf.sprintf "%s: mesh: %s[%d] must be %s"
                    (pos_str !call_at) name i what) in
      let verts = match arg 0 "vertices" with
        | VList pts when pts <> [] ->
          List.mapi (fun i (x, y, z) ->
            if not (Float.is_finite (x*.x +. y*.y +. z*.z)) then
              fail_mesh "vertices" i "a finite (x,y,z)";
            Math.v3 x y z) pts
        | _ -> fail_mesh "vertices" 0 "a finite (x,y,z)" in
      let nv = List.length verts in
      let face_of i v =
        let nums = match v with
          | VItems xs -> List.map (function
              | VNum x -> x | _ -> nan) xs
          | VVec (x, y, z) -> [x; y; z]
          | _ -> [] in
        let idx = List.filter_map (fun x ->
          if x >= 0. && x < float nv && x = floor x
          then Some (int_of_float x) else None) nums in
        if List.length idx < 3 || List.length idx <> List.length nums
        then fail_mesh "faces" i
               "3 or more vertices by number from 0";
        idx in
      let faces = match arg 1 "faces" with
        | VItems fs when fs <> [] -> List.mapi face_of fs
        | VList pts when pts <> [] ->
          List.mapi (fun i (x, y, z) -> face_of i (VVec (x, y, z))) pts
        | VList _ -> fail_mesh "faces" 0
                       "3 or more vertices by number from 0"
        | _ -> fail_mesh "faces" 0
                 "3 or more vertices by number from 0" in
      let uvs = match arg 2 "uvs" with
        | VNone -> None
        | VList pts ->
          if List.length pts <> nv then
            fail_mesh "uvs" (min (List.length pts) nv)
              "a (u,v) for each vertex";
          Some (Array.of_list (List.mapi (fun i (x, y, _) ->
            if not (Float.is_finite (x*.x +. y*.y)) then
              fail_mesh "uvs" i "a (u,v) for each vertex";
            (x, y)) pts))
        | _ -> fail_mesh "uvs" 0 "a (u,v) for each vertex" in
      shape (mk_thin_part (fun _ -> 1e9)
               (Mesh.indexed (Array.of_list verts) faces uvs))
  | "plant", _ ->
      (* Procedural plant: recursive branch skeleton (one merged
         tube mesh) + ONE leaf geometry instanced hundreds of
         times via inst_src (shared tris, per-copy transform +
         4 colour variants). No balloon spheres. *)
      let (ax, ay, az) = match kw kwargs "at" VNone with
        | VVec v -> v | _ -> (0., 0., 0.) in
      let height = kwnum kwargs "height" 1.6 in
      let nleaf = int_of_float (kwnum kwargs "leaves" 500.) in
      let leaf_len = kwnum kwargs "leaf" 0.15 in
      let spread = kwnum kwargs "spread" 0.5 in
      let seed = kwnum kwargs "seed" 1. in
      if height <= 0. || leaf_len <= 0. || spread <= 0.
         || nleaf < 1 || nleaf > 20000 then
        failwith (pos_str !call_at
          ^ ": plant needs height/leaf/spread > 0, leaves 1..20000");
      let base = match kw kwargs "name" VNone with
        | VStr nm -> nm
        | _ -> (match kw kwargs "_n" VNone with
                | VStr nm -> nm | _ -> "plant") in
      let rng = ref (Int64.of_float (seed *. 2654435761. +. 97.)) in
      let rnd () =
        rng := Int64.mul !rng 6364136223846793005L;
        rng := Int64.add !rng 1442695040888963407L;
        float_of_int (Int64.to_int
          (Int64.shift_right_logical !rng 40)) /. 16777216. in
      (* branch skeleton: recursive, collect leaf anchors *)
      let anchors = ref [] in
      let branches = ref [] in
      let rec grow pos dir len rad depth =
        let bend = Math.v3 (rnd () -. 0.5) (rnd () -. 0.5)
                           (rnd () -. 0.3) in
        let dir2 = Math.norm (Math.add dir
                                (Math.mul bend (0.35 +. 0.1 *. float depth))) in
        let mid = Math.add pos (Math.mul dir2 (len *. 0.55)) in
        let tip = Math.add pos (Math.mul dir2 len) in
        branches := (pos, mid, tip, rad) :: !branches;
        if depth >= 4 || len < height *. 0.06 then
          anchors := (tip, dir2) :: !anchors
        else begin
          let kids = if depth = 0 then 3
                     else 2 + (if rnd () < 0.4 then 1 else 0) in
          for _ = 1 to kids do
            let a = rnd () *. 2. *. Float.pi in
            let tilt = (0.35 +. 0.45 *. rnd ()) *. spread *. 2. in
            let side = Math.norm (Math.cross dir2
                                    (Math.v3 (cos a) (sin a) 0.3)) in
            let nd = Math.norm (Math.add
                       (Math.mul dir2 (cos tilt))
                       (Math.mul side (sin tilt))) in
            grow tip nd (len *. (0.62 +. 0.18 *. rnd ()))
                 (rad *. 0.62) (depth + 1)
          done;
          if depth >= 2 then
            anchors := (mid, dir2) :: !anchors
        end in
      grow (Math.v3 ax ay az) (Math.v3 0.02 0. 1.)
           (height *. 0.42) (height *. 0.016) 0;
      let trunk_mesh = Mesh.append_many (List.map
        (fun (a, b, c, rad) ->
           Mesh.tube [a; b; c] [rad; rad *. 0.8; rad *. 0.55] 6)
        !branches) in
      let trunk_col = match kw kwargs "trunk" VNone with
        | VVec v -> v | _ -> (0.30, 0.24, 0.19) in
      let mk_part mesh col col2 shader =
        let src = mk_mesh_part (fun _ -> 1e9) mesh in
        match src with
        | VPart pp -> { pp with color = col; color2 = col2;
                                shader; shader_scale = 9.;
                                bump = 0.45; rough = 0.55;
                                smooth_angle = 55. }
        | _ -> assert false in
      set_part (base ^ "_trunk")
        (mk_part trunk_mesh trunk_col (0.18, 0.14, 0.11) "wood");
      (* one leaf geometry: pointed oval, folded midrib, curled
         tip, double-sided (both windings) *)
      let leaf_mesh =
        let rows = 6 in
        let verts = ref [] in
        for i = 0 to rows do
          let s = float i /. float rows in
          let wdt = leaf_len *. 0.34 *. sin (Float.pi *. (0.12 +. 0.8 *. s))
                    *. (1. -. 0.55 *. s *. s) in
          let y = leaf_len *. s in
          let curl = leaf_len *. (0.16 *. s -. 0.30 *. s *. s) in
          verts := Math.v3 (-.wdt) y curl
                   :: Math.v3 0. y (curl +. leaf_len *. 0.05)
                   :: Math.v3 wdt y curl :: !verts
        done;
        let verts = Array.of_list (List.rev !verts) in
        let faces = ref [] in
        for i = 0 to rows - 1 do
          let a = i * 3 in
          faces := [a; a+1; a+4; a+3] :: [a+1; a+2; a+5; a+4]
                   :: [a+3; a+4; a+1; a] :: [a+4; a+5; a+2; a+1]
                   :: !faces
        done;
        { Mesh.verts; faces = !faces } in
      let leaf_cols = match kw kwargs "color" VNone with
        | VVec (r, g, b) ->
            [| (r,g,b); (r*.0.8,g*.0.85,b*.0.8);
               (r*.1.25,g*.1.2,b); (r*.0.65,g*.0.7,b*.0.65) |]
        | _ -> [| (0.13,0.30,0.11); (0.10,0.24,0.09);
                  (0.18,0.38,0.14); (0.08,0.19,0.07) |] in
      let srcs = Array.map (fun c ->
        mk_part leaf_mesh c (0.05, 0.13, 0.05) "leaf") leaf_cols in
      let anchors = Array.of_list !anchors in
      let na = Array.length anchors in
      for i = 0 to nleaf - 1 do
        let (pos, bdir) = anchors.(i mod na) in
        let jitter = Math.v3 ((rnd () -. 0.5) *. spread *. 0.55)
                             ((rnd () -. 0.5) *. spread *. 0.55)
                             ((rnd () -. 0.5) *. spread *. 0.4) in
        let at = Math.add pos jitter in
        let out = Math.norm (Math.add bdir
                  (Math.v3 (rnd () -. 0.5) (rnd () -. 0.5)
                           (rnd () *. 0.7 -. 0.15))) in
        let droop = Math.norm (Math.add out
                                (Math.v3 0. 0. (-. (0.25 +. 0.5 *. rnd ())))) in
        let side0 = Math.cross droop (Math.v3 0. 0. 1.) in
        let side = if Math.len side0 < 1e-6 then Math.v3 1. 0. 0.
                   else Math.norm side0 in
        let roll = (rnd () -. 0.5) *. 1.6 in
        let nrm0 = Math.cross side droop in
        let side2 = Math.norm (Math.add (Math.mul side (cos roll))
                                        (Math.mul nrm0 (sin roll))) in
        let nrm = Math.cross side2 droop in
        let sc = 0.7 +. 0.65 *. rnd () in
        let m = [| side2.Math.x *. sc; droop.Math.x *. sc;
                   nrm.Math.x *. sc; at.Math.x;
                   side2.Math.y *. sc; droop.Math.y *. sc;
                   nrm.Math.y *. sc; at.Math.y;
                   side2.Math.z *. sc; droop.Math.z *. sc;
                   nrm.Math.z *. sc; at.Math.z |] in
        let src = srcs.(i mod 4) in
        let mesh = mesh_xform leaf_mesh (fun q ->
          Math.v3 (m.(0)*.q.Math.x +. m.(1)*.q.Math.y
                   +. m.(2)*.q.Math.z +. m.(3))
                  (m.(4)*.q.Math.x +. m.(5)*.q.Math.y
                   +. m.(6)*.q.Math.z +. m.(7))
                  (m.(8)*.q.Math.x +. m.(9)*.q.Math.y
                   +. m.(10)*.q.Math.z +. m.(11))) in
        set_part (base ^ "_leaf_" ^ string_of_int i)
          { src with mesh = Some mesh; inst_src = Some (src, m) }
      done;
      VNum (float_of_int nleaf)
  | "inst", [VPart p] ->
      let ats = match kw kwargs "at" VNone with
        | VList l when l <> [] -> l
        | VVec x -> [x]
        | _ -> failwith
                 "inst: at= must be a point or a list of points" in
      let n = List.length ats in
      let each name default =
        match kw kwargs name VNone with
        | VNone -> List.init n (fun _ -> default)
        | VNum x -> List.init n (fun _ -> (x,x,x))
        | VVec v -> List.init n (fun _ -> v)
        | VList l ->
            if List.length l = 1 then
              List.init n (fun _ -> List.hd l)
            else if List.length l = n then l
            else failwith
              "inst: rot= and scale= need one value or one for each at= point, scales above 0 (for 3 copies write scale=[(sx, sy, sz)] or [(s, s, s), ...])"
        | VItems l ->
            (* upstream placements: a flat list of 2-4 numbers is
               one vector; otherwise each number splats *)
            let nums = List.map (function
              | VNum x -> Some x | VVec v -> Some (let (a,_,_) = v in a)
              | _ -> None) l in
            if List.for_all (function VNum _ -> true | _ -> false) l
               && List.length l >= 2 && List.length l <= 4 then
              let a = Array.of_list
                  (List.map (function VNum x -> x | _ -> 0.) l) in
              let v = (a.(0), a.(1),
                       if Array.length a > 2 then a.(2) else 0.) in
              List.init n (fun _ -> v)
            else
              let l = List.map2 (fun v num -> match v, num with
                | VVec x, _ -> x
                | VNum x, _ -> (x,x,x)
                | _ -> failwith
                    "inst: rot= and scale= need one value or one for each at= point, scales above 0 (for 3 copies write scale=[(sx, sy, sz)] or [(s, s, s), ...])")
                l nums in
              if List.length l = 1 then
                List.init n (fun _ -> List.hd l)
              else if List.length l = n then l
              else failwith
                "inst: rot= and scale= need one value or one for each at= point, scales above 0 (for 3 copies write scale=[(sx, sy, sz)] or [(s, s, s), ...])"
        | _ -> failwith
              "inst: rot= and scale= need one value or one for each at= point, scales above 0 (for 3 copies write scale=[(sx, sy, sz)] or [(s, s, s), ...])" in
      (match kw kwargs "scale" VNone with
       | VVec (a, b, c) when n = 3 && not (a = b && b = c) ->
           failwith
             "inst: scale= is a flat triple of unequal numbers for 3 copies, which is ambiguous: write scale=[(sx, sy, sz)] for one scale or [(s, s, s), ...] for one per copy"
       | _ -> ());
      let rots = each "rot" (0.,0.,0.) in
      let scales = each "scale" (1.,1.,1.) in
      if List.exists (fun (sx,sy,sz) ->
           min sx (min sy sz) <= 1e-9) scales then
        failwith
          "inst: rot= and scale= need one value or one for each at= point, scales above 0 (for 3 copies write scale=[(sx, sy, sz)] or [(s, s, s), ...])";
      let base = match kw kwargs "name" VNone with
        | VStr nm -> nm
        | _ -> (match kw kwargs "_n" VNone with
                | VStr nm -> nm | _ -> "inst") in
      let first = ref 0 in
      if kw kwargs "name" VNone = VNone then
        while List.exists (fun (nm, _) ->
                 nm = base ^ "_" ^ string_of_int !first)
                scene.parts do
          incr first
        done;
      (* upstream lang.rt inst: the source takes the scene
         default smooth; under --scene a multi-copy call is one
         GLB group sharing the source mesh, except stretch
         copies that must be shaded in world space (smooth
         creases or a warped quad's shorter diagonal) *)
      let p = if p.smooth_angle = 0.
              then { p with smooth_angle = scene.default_smooth }
              else p in
      let group =
        if scene.collect_inst && n > 1 then begin
          let id = scene.glb_groups in
          scene.glb_groups <- id + 1; Some id
        end else None in
      let stretch (sx,sy,sz) = sx <> sy || sy <> sz in
      let bake = group <> None && List.exists stretch scales
        && (p.smooth_angle > 0.
            || (match p.mesh with
                | Some m -> List.exists
                      (fun f -> warped_quad m f <> 0) m.Mesh.faces
                | None -> false)) in
      let copies = List.mapi (fun i ((ax,ay,az), ((rx,ry,rz), (sx,sy,sz))) ->
        let name = base ^ "_" ^ string_of_int (!first + i) in
        let part =
          let v = VPart p in
          let v = if (sx,sy,sz) <> (1.,1.,1.) then
                    apply_pipe "scale" v ([VVec (sx,sy,sz)], [])
                  else v in
          let v = if (rx,ry,rz) <> (0.,0.,0.) then
                    apply_pipe "rot" v ([VNum rx; VNum ry; VNum rz], [])
                  else v in
          let v = apply_pipe "move" v
                    ([VNum ax; VNum ay; VNum az], []) in
          part_of v in
        let inst_mat =
              let axr = rx *. Float.pi /. 180.
              and ayr = ry *. Float.pi /. 180.
              and azr = rz *. Float.pi /. 180. in
              let cx = scos axr and sxn = ssin axr
              and cy = scos ayr and syn = ssin ayr
              and cz = scos azr and szn = ssin azr in
              let mul a b =
                Array.init 12 (fun k ->
                  let i = k / 4 and j = k mod 4 in
                  let s = a.(i*4) *. b.(j)
                    +. a.(i*4+1) *. b.(4+j)
                    +. a.(i*4+2) *. b.(8+j) in
                  if j = 3 then s +. a.(i*4+3) else s) in
              let rot_x = [| 1.;0.;0.;0.; 0.;cx;-.sxn;0.;
                             0.;sxn;cx;0. |]
              and rot_y = [| cy;0.;syn;0.; 0.;1.;0.;0.;
                             -.syn;0.;cy;0. |]
              and rot_z = [| cz;-.szn;0.;0.; szn;cz;0.;0.;
                             0.;0.;1.;0. |] in
              let euler = mul rot_z (mul rot_y rot_x) in
              let scaled = mul euler
                [| sx;0.;0.;0.; 0.;sy;0.;0.; 0.;0.;sz;0. |] in
              mul [| 1.;0.;0.;ax; 0.;1.;0.;ay;
                     0.;0.;1.;az |] scaled in
        let part = { part with inst_src = Some (p, inst_mat) } in
        let placement = match group with
          | Some id when not (bake && stretch (sx,sy,sz)) ->
              (* translate(at) * euler_deg(rot) * scale(s),
                 upstream math.rt Mat (Rz*Ry*Rx, x first) *)
              let axr = rx *. Float.pi /. 180.
              and ayr = ry *. Float.pi /. 180.
              and azr = rz *. Float.pi /. 180. in
              let cx = scos axr and sxn = ssin axr
              and cy = scos ayr and syn = ssin ayr
              and cz = scos azr and szn = ssin azr in
              (* literal upstream Mat::mul chain, same float
                 order: translate * (rot_z * (rot_y * rot_x))
                 * scale *)
              let mul a b =
                Array.init 12 (fun k ->
                  let i = k / 4 and j = k mod 4 in
                  let s = a.(i*4) *. b.(j)
                    +. a.(i*4+1) *. b.(4+j)
                    +. a.(i*4+2) *. b.(8+j) in
                  if j = 3 then s +. a.(i*4+3) else s) in
              let rot_x = [| 1.;0.;0.;0.; 0.;cx;-.sxn;0.;
                             0.;sxn;cx;0. |]
              and rot_y = [| cy;0.;syn;0.; 0.;1.;0.;0.;
                             -.syn;0.;cy;0. |]
              and rot_z = [| cz;-.szn;0.;0.; szn;cz;0.;0.;
                             0.;0.;1.;0. |] in
              let euler = mul rot_z (mul rot_y rot_x) in
              let scaled = mul euler
                [| sx;0.;0.;0.; 0.;sy;0.;0.; 0.;0.;sz;0. |] in
              Some { g_group = id; g_source = p;
                     g_mat = mul
                       [| 1.;0.;0.;ax; 0.;1.;0.;ay;
                          0.;0.;1.;az |] scaled }
          | _ -> None in
        (name, part, placement))
        (List.combine ats (List.combine rots scales)) in
      List.iter (fun (nm, part, placement) ->
        set_part ?placement nm part) copies;
      VNum (float_of_int n)
  | "extrude2d", sketch :: rest ->
      let (z0, z1) =
        let h_kw = match kw kwargs "h" VNone with
          | VNum h -> Some h | _ -> None in
        let z0_kw = match kw kwargs "z0" VNone with
          | VNum z -> Some z | _ -> None in
        match rest, h_kw, z0_kw with
        | [VNum a; VNum b], _, _ -> (a, b)
        | [VNum a], Some h, _ -> (a, a +. h)
        | [VNum h], None, Some z0 -> (z0, z0 +. h)
        | [VNum h], None, None -> (0., h)
        | [], Some h, Some z0 -> (z0, z0 +. h)
        | [], Some h, None -> (0., h)
        | [], None, Some z0 -> (z0, 1.)
        | [], None, None -> (0., 1.)
        | _ -> failwith "extrude2d: expected (sketch, z0, z1)" in
      if z0 = z1 then failwith "extrude2d: z0 and z1 must differ";
      let ls = match loops_of_value sketch with
        | Some ls -> ls
        | None -> failwith "extrude2d: points must be [(x, y), ...]" in
      let ls = match kw kwargs "holes" VNone with
        | VNone -> ls
        | hv -> (match loops_of_value hv with
                 | Some holes ->
                     ls @ List.map (fun l ->
                       if Flat.area2 l > 0. then List.rev l else l) holes
                 | None -> failwith "extrude2d: bad hole") in
      (* a point given twice (or the first repeated at the end)
         is one corner, not a degenerate wall *)
      let ls = List.map (fun l ->
        let rec dd = function
          | a :: (b :: _ as rest) when a = b -> dd rest
          | a :: rest -> a :: dd rest
          | [] -> [] in
        match dd l with
        | first :: _ as l' ->
            (match List.rev l' with
             | last :: rest when last = first && rest <> [] ->
                 List.rev rest
             | _ -> l')
        | [] -> []) ls in
      (* orient by nesting depth: even depth CCW (outer), odd CW
         (hole), whatever winding the script wrote *)
      let ls = List.mapi (fun i l ->
        let depth = List.fold_left (fun acc (j, other) ->
          if i <> j && (match l with
                        | q :: _ -> Flat.point_in_loop q other
                        | [] -> false)
          then acc + 1 else acc) 0
          (List.mapi (fun j o -> (j, o)) ls) in
        let ccw = Flat.area2 l > 0. in
        if (depth mod 2 = 0) = ccw then l else List.rev l) ls in
      (* upstream strict: a self-crossing outline is an error;
         --no-strict builds it with a warning *)
      let crosses l =
        let a = Array.of_list l in
        let n = Array.length a in
        let cross (ax,ay) (bx,by) (cx,cy) =
          (bx-.ax)*.(cy-.ay) -. (by-.ay)*.(cx-.ax) in
        let seg i j =
          let p1 = a.(i) and p2 = a.((i+1) mod n)
          and p3 = a.(j) and p4 = a.((j+1) mod n) in
          let d1 = cross p3 p4 p1 and d2 = cross p3 p4 p2
          and d3 = cross p1 p2 p3 and d4 = cross p1 p2 p4 in
          ((d1 > 0. && d2 < 0.) || (d1 < 0. && d2 > 0.))
          && ((d3 > 0. && d4 < 0.) || (d3 < 0. && d4 > 0.)) in
        let found = ref false in
        for i = 0 to n - 1 do
          for j = i + 2 to n - 1 do
            if not (i = 0 && j = n - 1) && seg i j then found := true
          done
        done;
        !found in
      if List.exists crosses ls then
        if scene.strict then
          failwith "extrude2d: outline crosses itself (use --no-strict to build it anyway)"
        else
          scene.warn <- scene.warn
            @ ["extrude2d: outline crosses itself"];
      let mesh = Flat.extrude ls (min z0 z1) (max z0 z1) in
      if mesh.Mesh.faces = [] then
        failwith "extrude2d: nothing is inside these loops";
      shape (mk_mesh_part (loops_sdf ls z0 z1) mesh)
  | "revolve", revolve_args ->
      let pts = match revolve_args with
        | VList pts :: _ -> pts
        | _ -> fail_bad_args "revolve" in
      let segs_kw = match revolve_args with
        | _ :: VNum sg :: _ -> sg
        | _ -> kwnum kwargs "segs" (kwnum kwargs "segments" 32.) in
      (* lathe profile smoothed with Catmull-Rom (8 subdivisions
         per span): vase foot/belly/shoulder/neck/lip read as
         continuous curves, not straight facets. smooth=0 keeps
         the raw polyline. *)
      let raw0 = List.map (fun (r,z,_) -> (r,z)) pts in
      (* drop repeated points; a last point within 1e-7 of the
         first closes the profile (a ring) *)
      let raw =
        let rec dedup = function
          | a :: (b :: _ as rest) when a = b -> dedup rest
          | a :: rest -> a :: dedup rest
          | [] -> [] in
        let raw = dedup raw0 in
        match raw with
        | (fx,fy) :: _ ->
            let rec snap = function
              | [(lx,ly)] when abs_float (lx-.fx) < 1e-7
                               && abs_float (ly-.fy) < 1e-7
                               && (lx,ly) <> (fx,fy) -> [(fx,fy)]
              | x :: rest -> x :: snap rest
              | [] -> [] in
            snap raw
        | [] -> raw in
      let closed_profile = match raw with
        | first :: _ :: _ ->
            List.hd (List.rev raw) = first
        | _ -> false in
      (* upstream strict: a self-crossing profile is an error *)
      let crosses =
        let a = Array.of_list raw in
        let n = Array.length a in
        let cross (ax,ay) (bx,by) (cx,cy) =
          (bx-.ax)*.(cy-.ay) -. (by-.ay)*.(cx-.ax) in
        let seg i j =
          let p1 = a.(i) and p2 = a.(i+1)
          and p3 = a.(j) and p4 = a.(j+1) in
          let d1 = cross p3 p4 p1 and d2 = cross p3 p4 p2
          and d3 = cross p1 p2 p3 and d4 = cross p1 p2 p4 in
          ((d1 > 0. && d2 < 0.) || (d1 < 0. && d2 > 0.))
          && ((d3 > 0. && d4 < 0.) || (d3 < 0. && d4 > 0.)) in
        let found = ref false in
        for i = 0 to n - 2 do
          for j = i + 2 to n - 2 do
            if seg i j then found := true
          done
        done;
        !found in
      if crosses then
        if scene.strict then
          failwith "revolve: profile crosses itself (use --no-strict to build it anyway)"
        else
          scene.warn <- scene.warn
            @ ["revolve: profile crosses itself"];
      let pts =
        if closed_profile || kwnum kwargs "smooth" 0. = 0.
           || List.length raw < 3
        then raw
        else
          let a = Array.of_list raw in
          let n = Array.length a in
          let get i = a.(max 0 (min (n-1) i)) in
          let out = ref [a.(n-1)] in
          for i = n - 2 downto 0 do
            let (x0,y0) = get (i-1) and (x1,y1) = get i
            and (x2,y2) = get (i+1) and (x3,y3) = get (i+2) in
            for k = 7 downto 0 do
              let s = float_of_int k /. 8. in
              let cr p0 p1 p2 p3 =
                0.5 *. (2. *. p1
                        +. (-.p0 +. p2) *. s
                        +. (2.*.p0 -. 5.*.p1 +. 4.*.p2 -. p3) *. s *. s
                        +. (-.p0 +. 3.*.p1 -. 3.*.p2 +. p3)
                           *. s *. s *. s) in
              out := (max 0.0005 (cr x0 x1 x2 x3),
                      cr y0 y1 y2 y3) :: !out
            done
          done;
          !out in
      let sdf (x,y,z) =
        let q = (sqrt (x*.x+.y*.y), z) in
        let n = List.length pts in
        let d = ref 1e9 and sign = ref 1. in
        for i = 0 to n-2 do
          let (ax,ay) = List.nth pts i in
          let (bx,by) = List.nth pts (i+1) in
          let ex = bx-.ax and ey = by-.ay in
          let wx = fst q-.ax and wy = snd q-.ay in
          let t = clamp ((wx*.ex+.wy*.ey) /. (ex*.ex+.ey*.ey)) 0. 1. in
          let dx = wx-.ex*.t and dy = wy-.ey*.t in
          d := min !d (dx*.dx+.dy*.dy);
          let c1 = snd q >= ay and c2 = snd q < by and c3 = ex*.wy > ey*.wx in
          if (c1 && c2 && c3) || ((not c1) && (not c2) && (not c3))
          then sign := -. !sign
        done;
        !sign *. sqrt !d
      in
      shape (mk_mesh_part sdf
                (Mesh.revolve pts (count_clamp segs_kw 3. 4096.) 0.))
  | "tube", [VList pts; VNum r] ->
      call "tube" ([VList pts], ("r", VNum r) :: kwargs)
  | "tube", [VList pts; VItems radii] ->
      let radii = List.map num radii in
      let rec segs pts radii = match pts, radii with
        | a :: (b :: _ as rest), r :: (r2 :: _ as rrest) ->
            (fun pt ->
               let pa = vsub pt a and ba = vsub b a in
               let h = clamp (vdot pa ba /. vdot ba ba) 0. 1. in
               vlen (vsub pa (vscale h ba)) -. (r+.(r2-.r)*.h))
            :: segs rest rrest
        | a :: (b :: _ as rest), [r] -> sd_segment a b r :: segs rest [r]
        | _ -> [] in
      let fs = segs pts radii in
      let mid = match pts with
        | [] -> (0.,0.,0.)
        | _ -> let n = float_of_int (List.length pts) in
          let (sx,sy,sz) = List.fold_left
            (fun (a,b,c) (x,y,z) -> (a+.x,b+.y,c+.z)) (0.,0.,0.) pts in
          (sx/.n, sy/.n, sz/.n) in
      let p = part_of (mk_mesh_part (fun pt ->
        List.fold_left (fun acc f -> min acc (f pt)) 1e9 fs)
        (Mesh.tube_gen (List.map (fun (x,y,z) -> Math.v3 x y z) pts) radii
           (count_clamp (kwnum kwargs "segs" (kwnum kwargs "segments" 12.))
              6. 4096.)
           (match kw kwargs "closed" VNone with VNum x -> x <> 0. | _ -> false)
           (match kw kwargs "cap" VNone with
            | VStr "round" -> 1 | VStr "round_tip" -> 2 | _ -> 0)
           (match kw kwargs "scales" VNone with
            | VItems l -> List.map num l | _ -> [1.]))) in
      shape (VPart { p with tpos = mid })
  | "tube", [VList pts] ->
      (match kw kwargs "r" VNone with
       | VItems radii -> call "tube" ([VList pts; VItems radii], kwargs)
       | _ ->
      let r = kwnum kwargs "r" 0.08 in
      let rec segs = function
        | a :: (b :: _ as rest) -> (a,b,r) :: segs rest
        | _ -> [] in
      let mid = match pts with
        | [] -> (0.,0.,0.)
        | _ -> let n = float_of_int (List.length pts) in
          let (sx,sy,sz) = List.fold_left
            (fun (a,b,c) (x,y,z) -> (a+.x,b+.y,c+.z)) (0.,0.,0.) pts in
          (sx/.n, sy/.n, sz/.n) in
      let closed = match kw kwargs "closed" VNone with
        | VNum x -> x <> 0. | _ -> false in
      if closed then begin
        let distinct =
          List.fold_left (fun acc p ->
            if List.mem p acc then acc else p :: acc) [] pts in
        if List.length distinct < 3 then
          failwith
            "tube: path needs at least 2 distinct points (3 if closed)"
      end;
      let cap = match kw kwargs "cap" VNone with
        | VStr "round" -> 1 | VStr "round_tip" -> 2
        | VStr "flat" -> 0
        | VStr other ->
            failwith (Printf.sprintf
              "%s: tube: unknown cap '%s' (valid: flat round round_tip)"
              (pos_str !call_at) other)
        | _ -> 0 in
      let scales = match kw kwargs "scales" VNone with
        | VItems l -> List.map num l | _ -> [1.] in
      let p = part_of (mk_mesh_part (sd_segments_indexed (segs pts))
        (Mesh.tube_gen (List.map (fun (x,y,z) -> Math.v3 x y z) pts)
           [r] (count_clamp
                  (kwnum kwargs "segs" (kwnum kwargs "segments" 12.))
                  6. 4096.)
           closed cap scales)) in
      shape (VPart { p with tpos = mid }))
  | "light", _ ->
      (* upstream lang.rt light: kind/at=[points]/dir|look/color/
         power/radius/angle/blend/size; defaults point at (3,-3,5),
         power 800 (sun 3), radius 0.1 (sun 0.5), angle 45, blend 0.15 *)
      let kind = match args with
        | VStr k :: _ -> k
        | _ -> (match kw kwargs "kind" VNone with
                | VStr k -> k | _ -> "point") in
      let ats = match kw kwargs "at" VNone with
        | VVec at -> [at]
        | VList (_ :: _ as l) -> l
        | _ -> (match args with
                | VVec at :: _ -> [at]
                | VList (_ :: _ as l) :: _ -> l
                | _ -> [(3.,-3.,5.)]) in
      let (size, size2) = match kw kwargs "size" VNone with
        | VVec (w,h,_) -> (w, h)
        | VNum x -> (x, 0.)
        | _ -> (1., 0.) in
      let dir0 = match kw kwargs "dir" VNone with
        | VVec d -> d | _ -> (-0.3, 0.4, -1.) in
      let look = match kw kwargs "look" VNone with
        | VVec t -> Some t
        | _ -> (match kw kwargs "target" VNone with
                | VVec t -> Some t | _ -> None) in
      let is_sun = kind = "sun" || kind = "directional" in
      let power = kwnum kwargs "strength"
        (kwnum kwargs "power" (if is_sun then 3. else 800.)) in
      let rkind = match kind with
        | "sun" | "directional" -> Render.Sun
        | "area" -> Render.Area
        | "spot" -> Render.Spot
        | _ -> Render.Point in
      List.iter (fun pos ->
        (* upstream norms the direction once; mk_light norms
           it, so pass it raw (a second norm moved the GLB
           light-node quaternion by ulps) *)
        let dir = match look with
          | Some t -> vsub t pos | None -> dir0 in
        let l = { (Render.mk_light rkind (v3_of_vec pos) (v3_of_vec dir)
                     (v3_of_vec (kwcolor kwargs "color" (1.,1.,1.))) power)
                  with Render.radius =
                         kwnum kwargs "radius" (if is_sun then 0.5 else 0.1);
                       angle = kwnum kwargs "angle" 45.;
                       blend = kwnum kwargs "blend" 0.15;
                       size; size2 } in
        scene.rlights <- scene.rlights @ [l];
        scene.light_at <- pos; scene.light_power <- power) ats;
      VNone
  | "camera", _ ->
      (match args with
       | at :: look :: _ ->
           scene.cam_at <- vec_of at; scene.cam_look <- vec_of look
       | [at] -> scene.cam_at <- vec_of at
       | _ -> ());
      (match kw kwargs "at" VNone with
       | VVec at -> scene.cam_at <- at | _ -> ());
      (match kw kwargs "look" VNone with
       | VVec t -> scene.cam_look <- t | _ -> ());
      scene.fov <- kwnum kwargs "fov" scene.fov;
      (match kw kwargs "aperture" VNone with
       | VNum a -> scene.cam_aperture <- (if a <= 0. then -1. else a)
       | _ -> ());
      scene.cam_focus <- kwnum kwargs "focus" scene.cam_focus;
      (* shift_y: architectural shift lens (principal-point
         offset, fraction of half-height; + looks up without
         pitching, verticals stay vertical).  --fast path. *)
      scene.cam_shift_y <- kwnum kwargs "shift_y" scene.cam_shift_y;
      (match kw kwargs "ortho" VNone with
       | VNum g -> scene.cam_ortho <- g <> 0.;
           (* ortho=<extent m> (>1): explicit vertical extent, for
              pixel-registered plan->3D; ortho=true: auto radius*1.1 *)
           scene.cam_ortho_h <- (if g > 1. then g /. 2. else 0.)
       | _ -> ());
      scene.cam_set <- true;
      VNone
  | "vector2d", targs ->
      let name = match targs with
        | VStr t :: _ -> t
        | _ -> (match kw kwargs "name" VNone with
                | VStr t -> t | _ -> "sa_sla_intro") in
      let out = match kw kwargs "out" VNone with
        | VStr t -> t | _ -> "bench/shots" in
      let prefix = match kw kwargs "prefix" VNone with
        | VStr t -> t | _ -> name in
      let sym = match name with
        | "sa_sla_intro" | "intro" -> Vector2d.intro_scene ()
        | _ -> failwith ("vector2d: unknown scene " ^ name) in
      let paths = vector2d_export sym ~out_dir:out ~prefix in
      scene.log <- scene.log @
        [Printf.sprintf "vector2d %s: %s" name
           (String.concat " " paths)];
      VNone
  | "gate", _ ->
      (match kw kwargs "spec" VNone with
       | VStr v -> scene.gate_spec <- v
       | _ -> failwith "gate: spec=\"ref.txt\" required");
      (match kw kwargs "ref" VNone with
       | VStr v -> scene.gate_ref <- v | _ -> ());
      (match kw kwargs "stage" VNone with
       | VStr v ->
           if Gate.stage_of_string v = None then
             failwith ("gate: stage= expects sketch|coarse|detail|material|all, not " ^ v);
           scene.gate_stage <- v
       | _ -> ());
      VNone
  | "render", _ ->
      (match kw kwargs "view" VNone with
       | VStr v when not (List.mem v
             ["iso"; "front"; "back"; "left"; "right"; "top"]) ->
           failwith (Printf.sprintf
             "%s: render: unknown view '%s' (valid: iso front back left right top)"
             (pos_str !call_at) v)
       | _ -> ());
      (match kw kwargs "tonemap" VNone with
       | VStr t when not (List.mem t
             ["aces"; "filmic"; "agx"; "none"; "film"]) ->
           failwith (Printf.sprintf
             "%s: render: unknown tonemap '%s' (valid: aces filmic agx none)"
             (pos_str !call_at) t)
       | _ -> ());
      (match kw kwargs "spp" VNone with
       | VNum x when not (x <= 65536.) ->
           failwith (Printf.sprintf
             "%s: render: spp must be at most 65536, not %s"
             (pos_str !call_at) (Num.f64_to_string x))
       | _ -> ());
      (match kw kwargs "size" VNone with
       | VVec (w,h,_) ->
           (* upstream to_usize saturates; a huge size then
              fails the prepare check, not the allocator *)
           let sat x =
             if not (Float.is_finite x) || x > 1e9 then 1000000001
             else if x < 0. then 0 else int_of_float x in
           scene.render_size <- (sat w, sat h);
           scene.size_set <- true
       | VNum w ->
           let sat x =
             if not (Float.is_finite x) || x > 1e9 then 1000000001
             else if x < 0. then 0 else int_of_float x in
           scene.render_size <- (sat w, sat w);
           scene.size_set <- true
       | _ -> ());
      (match kw kwargs "res" VNone with
       | VNum r -> scene.res_tier <- int_of_float r
       | _ -> ());
      (* absent kwargs keep current settings (photo() presets spp) *)
      scene.spp <- int_of_float (kwnum kwargs "spp" (float_of_int scene.spp));
      scene.frames <- int_of_float
        (kwnum kwargs "frames" (float_of_int scene.frames));
      scene.fps <- kwnum kwargs "fps" scene.fps;
      scene.shutter <- kwnum kwargs "shutter" scene.shutter;
      (match kw kwargs "bounces" VNone with
       | VNum b -> scene.bounces <- int_of_float b;
           bounces_set := true
       | _ -> ());
      (match kw kwargs "exposure" VNone with
       | VNum e -> scene.exposure <- e; scene.exposure_set <- true
       | _ -> ());
      (match kw kwargs "tonemap" VNone with
       | VStr t -> scene.tonemap <- t | _ -> ());
      (match kw kwargs "ground" VNone with
       | VNum g -> scene.ground_on <- g <> 0. | _ -> ());
      (match kw kwargs "studio" VNone with
       | VNum g -> scene.studio <- g <> 0. | _ -> ());
      (match kw kwargs "transparent" VNone with
       | VNum g -> scene.transparent <- g <> 0. | _ -> ());
      (match kw kwargs "view" VNone with
       | VStr v ->
         scene.view <- (match v with
           | "front" -> 1 | "back" -> 2 | "left" -> 3
           | "right" -> 4 | "top" -> 5 | _ -> 0)
       | _ -> ());
      scene.clamp_indirect <- kwnum kwargs "clamp" scene.clamp_indirect;
      scene.render_round <- kwnum kwargs "round" scene.render_round;
      scene.lens_k <- kwnum kwargs "lens" scene.lens_k;
      scene.bloom_k <- kwnum kwargs "bloom" scene.bloom_k;
      scene.seed <- int_of_float (kwnum kwargs "seed" (float_of_int scene.seed));
      (match kw kwargs "fast" VNone with
       | VNum d -> scene.fast <- d <> 0.;
           if d <> 0. then scene.wire <- ""
       | VStr ("false" | "False") -> scene.fast <- false
       | VStr ("true" | "True") -> scene.fast <- true; scene.wire <- ""
       | _ -> ());
      (match kw kwargs "wire" VNone with
       | VStr v ->
           if v = "" || v = "off" || v = "false" then scene.wire <- ""
           else if Wireframe.mode_of_string v <> None then
             (scene.wire <- v; scene.fast <- false)
           else failwith ("render: wire= expects wire|overlay|solid|off, not " ^ v)
       | VNum d -> scene.wire <- (if d <> 0. then "overlay" else "")
       | _ -> ());
      (match kw kwargs "hidden" VNone with
       | VNum d -> scene.wire_hidden <- d <> 0.
       | VStr ("false" | "False") -> scene.wire_hidden <- false
       | VStr ("true" | "True") -> scene.wire_hidden <- true
       | _ -> ());
      scene.wire_step <- max 1 (int_of_float
        (kwnum kwargs "wire_step" (float_of_int scene.wire_step)));
      (match kw kwargs "denoise" VNone with
       | VNum d -> scene.denoise <- d <> 0.
       | VStr ("false" | "False") -> scene.denoise <- false
       | VStr ("true" | "True") -> scene.denoise <- true
       | _ -> ());
      VNone
  | _ -> if List.mem name (Lazy.force known_names) then fail_bad_args name
         else fail_unknown name

(* lang.rt shell/solidify (k 8/9) on Ops.shell (ops.rt shell,
   complete with pierced/untangle/no_wall): a wall thicker than
   the solid has room for folds the inner surface through
   itself, so the part is left solid with upstream's warning. *)
and shell_op name (p : part) args kwargs default_open : value =
  let t = match args with
    | VNum t :: _ -> t
    | _ -> (match kw kwargs "t" VNone with
            | VNum t -> t
            | _ -> kwnum kwargs "thickness"
                     (kwnum kwargs "wall" 0.1)) in
  if not (t > 0.) then
    failwith (Printf.sprintf
      "%s: %s: argument 't' must be above 0, not %s"
      (pos_str !call_at) name (Num.f64_to_string t));
  if name = "solidify"
     && (match args with
         | _ :: VNum off :: _ -> off
         | _ -> kwnum kwargs "offset" (-1.)) <> -1. then
    failwith (Printf.sprintf
      "%s: solidify: only offset=-1 (walls inside the surface) is supported"
      (pos_str !call_at));
  let open_top =
    let given = match name, args with
      | "solidify", _ :: _ :: VNum x :: _ -> Some x
      | "shell", _ :: VNum x :: _ -> Some x
      | _ -> (match kw kwargs "open_top" VNone with
              | VNum x -> Some x | _ -> None) in
    match given with Some x -> x <> 0. | None -> default_open in
  let f = p.sdf in
  let mesh = match p.mesh with
    | Some m ->
        (match Ops.shell m t open_top with
         | Some r when not (mesh_watertight m)
                       || mesh_watertight r -> Some r
         | _ ->
             note_warn (Printf.sprintf
               "%s: thickness %s is more than the walls have room for (the inner surface folds through itself); part left solid"
               name (Num.f64_to_string t));
             Some m)
    | None -> None in
  VPart { p with mesh; sdf = (fun pt ->
    let d = f pt in max d (-. (d +. t))) }
and bevel_part op (p : part) args kwargs : value =
  (* upstream lang.rt part_op bevel/fillet: edges first
     (default all), then w (default 0.1, r=/radius= alias),
     then segs (bevel 1, fillet 4, clamped 1..64); a bevel
     that changes no vertex count warns *)
  let fail fmt = Printf.ksprintf (fun m ->
    failwith (Printf.sprintf "%s: %s" (pos_str !call_at) m)) fmt in
  let edges_v = match args with
    | e :: _ -> Some e
    | [] -> List.assoc_opt "edges" kwargs in
  let sel = match edges_v with
    | None -> "all"
    | Some (VStr s) ->
        if List.mem s ["vertical"; "horizontal"; "top_rim"; "top";
                       "bottom_rim"; "bottom"; "outer_rim";
                       "rims"; "rim"; "sharp"; "all"; "convex";
                       "concave"] then s
        else fail
          "%s: unknown edge selector '%s' (vertical horizontal top_rim bottom_rim outer_rim rim sharp convex concave all)"
          op s
    | Some _ ->
        fail "%s: the edges come first, then the width: %s(all, 0.1)"
          op op in
  let w_pos = match args with _ :: VNum r :: _ -> Some r | _ -> None in
  let w_kw = List.assoc_opt "w" kwargs in
  let r_kw = match List.assoc_opt "r" kwargs with
    | Some _ as v -> Some ("r", v)
    | None -> (match List.assoc_opt "radius" kwargs with
               | Some _ as v -> Some ("radius", v) | None -> None) in
  let r_both = List.assoc_opt "r" kwargs <> None
               && List.assoc_opt "radius" kwargs <> None in
  let width =
    match w_pos, w_kw, r_kw with
    | Some _, _, Some _ ->
        fail "%s: 'w' is given both by position and by keyword" op
    | Some r, _, None -> r
    | None, Some (VNum r), Some (k, _) ->
        fail "%s: unknown keyword '%s'; did you mean 'w'? (valid: part edges w segs)"
          op (if k = "r" then "r" else "w")
    | None, Some (VNum r), None -> r
    | None, None, Some (_, Some (VNum r)) ->
        if r_both then
          fail "%s: unknown keyword 'radius' (valid: part edges w segs)"
            op
        else r
    | None, None, Some (_, Some v) ->
        fail "%s: argument 'w' must be a number, got a %s"
          op (kind_name v)
    | _ -> 0.1 in
  if not (width >= 0.) || width = infinity then
    fail "%s: argument 'w' must be 0 or more" op;
  let segs_v = match args with
    | _ :: _ :: VNum s :: _ -> Some s
    | _ -> (match List.assoc_opt "segs" kwargs with
            | Some (VNum s) -> Some s | _ -> None) in
  let segs = match segs_v with
    | None -> if op = "fillet" then 4 else 1
    | Some s ->
        if s <> s || s = infinity || s = neg_infinity then
          fail "%s: segs must be a finite number" op
        else int_of_float (max 1. (min 64. s)) in
  let before = match p.mesh with
    | Some m -> Array.length m.Mesh.verts | None -> 0 in
  let mesh = match p.mesh with
    | Some m -> Ops.bevel m sel width segs
    | None -> None in
  let after = match mesh with
    | Some m -> Array.length m.Mesh.verts | None -> 0 in
  if after = before then
    note_warn (Printf.sprintf
      "%s changed nothing: no such edges (rims face z), or no width"
      op);
  VPart { p with mesh; sdf = sd_round (width *. 0.15) p.sdf }
and apply_pipe op v (args, kwargs) : value =
  let op = match op with
    | "translate" -> "move" | "rotate" -> "rot"
    | "chamfer" -> "bevel" | "hollow" -> "solidify"
    | "subdivide" -> "subsurf" | "union" -> "add"
    | "subtract" | "difference" -> "cut"
    | "material" -> "mat" | "instance" -> "inst"
    | other -> other in
  (match v with
   | VPart p when p.skin_bind <> None
       && (op <> "decimate"
           || match p.skin_bind, p.mesh with
              | Some b, Some m -> b.Rig.mark <> Rig.mark m.Mesh.verts 0L
              | _ -> true)
       && List.mem op ["move"; "rot"; "scale"; "mirror"; "array";
                       "radial"; "deform"; "sculpt"; "carve"; "clay";
                       "bevel"; "fillet"; "cut"; "add"; "intersect";
                       "remesh"; "bisect"; "inset";
                       "offset"; "shell"; "solidify"; "subsurf"] ->
       note_warn "changed after bind(), so the GLB has it as a still; bind last"
   | _ -> ());
  if op = "drop" then call "drop" (v :: args, kwargs)
  else if List.mem op ["pose"; "cycle"; "reach"; "jiggle"; "bone"] then
    call op (v :: args, kwargs)
  else if op = "color" then
    (* upstream color(r,g,b,a): sets only the colour (and alpha) *)
    let num_at i name =
      match List.nth_opt args i with
      | Some (VNum x) -> Some x
      | _ -> (match kw kwargs name VNone with
              | VNum x -> Some x | _ -> None) in
    let kwargs =
      match args, kw kwargs "color" VNone with
      | [VVec _ as c], _ -> ("color", c) :: kwargs
      | [VStr _ as c], _ -> ("color", c) :: kwargs
      | _, (VVec _ | VStr _ | VItems _) -> kwargs
      | _ ->
          (match num_at 0 "r", num_at 1 "g", num_at 2 "b" with
           | Some r, Some g, Some b ->
               ("color", VVec (r, g, b)) :: kwargs
           | _ -> failwith (Printf.sprintf
                    "%s: color: bad arguments (see `bob spec`)"
                    (pos_str !call_at))) in
    let kwargs = match num_at 3 "a" with
      | Some a -> ("alpha", VNum a) :: kwargs | None -> kwargs in
    apply_pipe "mat" v ([], kwargs)
  else if funcs_mem op then call op (v :: args, kwargs)
  else if op = "join" then
    (* upstream pipe is call with the base first: a | join(b)
       is join(a, b), gather-append of every part/list as it
       stands (lang.rt gather), never a union_all boolean --
       and a list base gathers its parts, it does not first
       union them the way to_mesh does for other ops *)
    call "join" (v :: args, kwargs)
  else if (match v with VItems l ->
             List.for_all (function VPart _ -> true | _ -> false) l
           | VList [] -> true
           | _ -> false) then
    let parts = match v with VItems l -> List.map part_of l | _ -> [] in
    let union = List.fold_left (fun acc p -> sd_union acc p.sdf)
        (fun _ -> 1e9) parts in
    let base = match parts with
      | p :: _ ->
          let p =
            if List.for_all (fun q -> q.mesh <> None) parts then
              let (r, soup) = union_all_uv
                (List.filter_map (fun q ->
                   match q.mesh with
                   | Some m -> Some (m, soup_of_part q)
                   | None -> None) parts) in
              part_with_mesh_soup p r soup
            else { p with mesh = None } in
          { p with sdf = union }
               | [] -> (* upstream to_mesh of an empty list is an
                          empty mesh, not a mesh-less part: it
                          renders/exports/reports as empty and
                          booleans against it are the CSG empty
                          cases, never the legacy SDF marcher *)
                 { sdf = union; color=(0.8,0.8,0.8);
                 mat_name="default"; metal=0.; rough=0.5;
                 emissive=(0.,0.,0.); emit_str=1.; transmission=0.;
                 alpha=1.; color2=(0.1,0.1,0.1); shader=""; shader_scale=(-4.); bump=0.;
                          ior=1.45; depth=0.; clearcoat=0.; sheen=0.; sss=0.;
                          sss_radius=(0.003,0.0015,0.001); sss_color=(0.,0.,0.);
                          fur=None; coat=false; coat_roots=[];
                          snow=0.; lit=0.; fin=0; fin_k=0.; wear=0.;
                          dirt=0.; round_fx=0.; rough_var=0.; aniso=0.; brush=0;
                          vary=(-1.); edge=(0.,0.,0.);
                 tpos=(0.,0.,0.); trot=(0.,0.,0.); tscale=(1.,1.,1.);
                 axes=((1.,0.,0.),(0.,1.,0.),(0.,0.,1.)); skin=[]; skin_bind=None;
                 tex=None; tex_paths=[None;None;None;None;None]; tex_scale=1.;
                 use_uv=true; pivot=(0.,0.,0.); pivot_mode=""; uv=None; uv_soup=None; lod=1.; smooth_angle=0.; inst_src=None; mesh=Some Mesh.empty; gauss=None; thin=false } in
    apply_pipe op (VPart base) (args, kwargs)
  else if loops_of_value v <> None then
    (* 2D sketch pipe via Flat (fillet/chamfer/offset/booleans) *)
    let ls = match loops_of_value v with Some ls -> ls | None -> [] in
    (match op, args with
     | "fillet2d", [VNum r] -> value_of_loops
         (Flat.fillet2d ~segs:(int_of_float (kwnum kwargs "segs" 6.)) r ls)
     | "chamfer2d", [VNum d] -> value_of_loops (Flat.chamfer2d d ls)
     | "offset2d", [VNum d] ->
         let join = match kw kwargs "join" VNone with
           | VStr "round" -> `Round
           | VStr "miter" | VNone -> `Miter
           | _ -> failwith "offset2d: join must be miter or round" in
         value_of_loops (Flat.offset2d ~join
           ~segs:(int_of_float (kwnum kwargs "segs" 6.)) d ls)
     | "union2d", [other] ->
         (match loops_of_value other with
          | Some lb -> value_of_loops (Flat.union2d ls lb)
          | None -> failwith "union2d: 'b' must be a sketch")
     | "cut2d", [other] ->
         (match loops_of_value other with
          | Some lb -> value_of_loops (Flat.cut2d ls lb)
          | None -> failwith "cut2d: 'b' must be a sketch")
     | "intersect2d", [other] ->
         (match loops_of_value other with
          | Some lb -> value_of_loops (Flat.intersect2d ls lb)
          | None -> failwith "intersect2d: 'b' must be a sketch")
     | _ -> if List.mem op (Lazy.force known_names) then fail_bad_args op
            else fail_unknown op)
  else
  (* upstream add/cut/intersect argument diagnostics *)
  let () = if List.mem op ["add"; "cut"; "intersect"; "inter"]
           then begin
     let opname = if op = "inter" then "intersect" else op in
     (match v with
      | VPart _ -> ()
      | _ -> failwith (Printf.sprintf
               "%s: %s: argument 'base' must be a mesh"
               (pos_str !call_at) opname));
     if args = [] && op <> "add" then
       failwith (Printf.sprintf
         "%s: %s: missing mesh argument 'tool'"
         (pos_str !call_at) opname);
     List.iter (function
       | VPart _ | VList [] -> ()
       | VItems l ->
           if not (List.for_all
                     (function VPart _ -> true | _ -> false) l)
           then failwith (Printf.sprintf
             "%s: %s: argument 'tool' must be a mesh"
             (pos_str !call_at) opname)
       | _ -> failwith (Printf.sprintf
                "%s: %s: argument 'tool' must be a mesh"
                (pos_str !call_at) opname)) args
   end in
  (* add/cut keep an owed base unsettled so the chain batches;
     every other op settles first (upstream settle on read) *)
  let p = match v with
    | VPart p when op = "add" || op = "cut" -> p
    | _ -> part_of v in
  (* one owed step: tools are every tool part at every at=
     offset, argument-then-offset (lang.rt tools()); defer
     while the next pipe op is another step, else settle *)
  let step_part cop tool_parts sdf =
    (* upstream op() consumes Interp.more at the first add/cut
       of the statement, tool chains included *)
    let more = !stmt_more in stmt_more := false;
    let chain = !chain_more in chain_more := false;
    let ats = match kw kwargs "at" VNone with
      | VList l -> l | VVec x -> [x] | _ -> [(0.,0.,0.)] in
    (* a joined tool's pieces cross: hand the boolean each
       piece on its own, as with a list of tools *)
    let split_components (m : Mesh.mesh) =
      let nf = List.length m.Mesh.faces in
      if nf = 0 then [m]
      else begin
        let parent = Array.init nf (fun i -> i) in
        let rec find i =
          if parent.(i) = i then i
          else (parent.(i) <- find parent.(i); parent.(i)) in
        let by_vert = Hashtbl.create 1024 in
        List.iteri (fun fi f ->
          List.iter (fun vi ->
            match Hashtbl.find_opt by_vert vi with
            | Some fj ->
                let a = find fi and b = find fj in
                if a <> b then parent.(a) <- b
            | None -> Hashtbl.replace by_vert vi fi) f)
          m.Mesh.faces;
        let groups = Hashtbl.create 16 in
        List.iteri (fun fi f ->
          let r = find fi in
          Hashtbl.replace groups r
            (f :: (try Hashtbl.find groups r with Not_found -> [])))
          m.Mesh.faces;
        if Hashtbl.length groups <= 1 then [m]
        else
          Hashtbl.fold (fun _ fs acc ->
            { m with Mesh.faces = List.rev fs } :: acc) groups []
      end in
    let tool_meshes =
      if List.for_all (fun q -> q.mesh <> None) tool_parts then
        Some (List.concat_map (fun q ->
          match q.mesh with
          | Some qm -> List.concat_map (fun qm ->
              List.map (fun (dx,dy,dz) ->
              (* a zero offset is upstream take(): the tool mesh
                 and its soup move as they are, no translated
                 copy of every vertex *)
              if dx = 0. && dy = 0. && dz = 0.
              then (qm, soup_of_part q)
              else
              let tm = Mesh.translate qm (Math.v3 dx dy dz) in
              (tm, (match soup_of_part q with
                    | Some s -> Some (Mesh.uv_soup_xform qm s tm)
                    | None -> None))) ats)
              (split_components qm)
          | None -> []) tool_parts)
      else None in
    match p.mesh, tool_meshes with
    | Some m, Some ts ->
        (* upstream warnings verbatim (lang.rt add/cut) *)
        (match cop, tool_parts with
         | Csg.Union, q :: _ ->
           if q.mat_name <> "default" && q.mat_name <> p.mat_name
           then note_warn (Printf.sprintf
                  "add: mat \"%s\" lost, the union keeps \"%s\""
                  q.mat_name p.mat_name)
         | Csg.Subtract, _ ->
           let (bl, bh) = Mesh.bbox m in
           let bl = ref bl and bh = ref bh in
           (match List.find_opt (fun (base, _) -> base == m)
                    !owed with
            | Some (_, steps) ->
              List.iter (fun (sop, us, _) ->
                if sop = Csg.Union then
                  List.iter (fun (u, _) ->
                    let (l, h) = Mesh.bbox u in
                    bl := Math.vmin !bl l;
                    bh := Math.vmax !bh h) us) steps
            | None -> ());
           let hit = Array.length m.Mesh.verts = 0
             || List.exists (fun (t, _) ->
                  let (l, h) = Mesh.bbox t in
                  boxes_overlap (!bl, !bh) (l, h) 0.) ts in
           if not hit then note_warn "cut misses the part"
         | _ -> ());
        let step = (cop, ts, fst !call_at) in
        (match List.find_opt (fun (base, _) -> base == m) !owed with
         | Some (_, steps) ->
             owed := List.map (fun (base, ss) ->
               if base == m then (base, ss @ [step]) else (base, ss))
               !owed
         | None -> owed := (m, [step]) :: !owed);
        if more || chain || next_is_step ()
        then VPart { p with sdf }
        else VPart (settle_part { p with sdf })
    | _ -> VPart { (settle_part p) with mesh = None; sdf } in
  let tool_parts_of = function
    | VItems l -> List.map part_of l
    | VList [] -> []
    | other -> [part_of other] in
  let ats_of () = match kw kwargs "at" VNone with
    | VList l -> l | VVec x -> [x] | _ -> [(0.,0.,0.)] in
  match op, args with
  | "add", [] -> VPart p
  | "cut", (_ :: _ as tools) ->
      (* upstream tools(): every tool argument, lists
         flattened, at every at= offset, one owed step *)
      let tps = List.concat_map tool_parts_of tools in
      let tools = List.fold_left (fun acc q ->
        List.fold_left (fun acc off -> sd_union acc (sd_move off q.sdf))
          acc (ats_of ())) (fun _ -> 1e9) tps in
      step_part Csg.Subtract tps (sd_cut p.sdf tools)
  | "add", [other; VVec off] ->
      VPart { p with sdf = sd_union p.sdf
                             (sd_move off (part_of other).sdf) }
  | "add", (_ :: _ as tools) ->
      let qs = List.concat_map tool_parts_of tools in
      let sdf = List.fold_left (fun acc q ->
        List.fold_left (fun acc off -> sd_union acc (sd_move off q.sdf))
          acc (ats_of ())) p.sdf qs in
      if p.thin || List.exists (fun q -> q.thin) qs then
        (* upstream 1.4: open parts join whole, no boolean *)
        let parts = (match p.mesh with
          | Some m -> [(m, soup_of_part p)] | None -> [])
          @ List.concat_map (fun q ->
              match q.mesh with
              | Some qm -> List.map (fun (dx,dy,dz) ->
                  let tm = Mesh.translate qm (Math.v3 dx dy dz) in
                  (tm, (match soup_of_part q with
                        | Some s0 -> Some (Mesh.uv_soup_xform qm s0 tm)
                        | None -> None))) (ats_of ())
              | None -> []) qs in
        let (r, soup) = join_copies_uv parts in
        VPart { p with mesh = Some r; sdf;
                       thin = p.thin
                              || List.exists (fun q -> q.thin) qs;
                       uv = None;
                       uv_soup = (match soup with
                         | Some s0 -> Some (r, s0) | None -> None) }
      else step_part Csg.Union qs sdf
  | ("inter" | "intersect"), (_ :: _ as tools) ->
      (* upstream intersect: owed steps settle first (part_of
         above), then boolean_in against union_all of every
         tool at every at= placement *)
      let qs = List.concat_map tool_parts_of tools in
      let tools_sdf = List.fold_left (fun acc q ->
        List.fold_left (fun acc off -> sd_union acc (sd_move off q.sdf))
          acc (ats_of ())) (fun _ -> 1e9) qs in
      let sdf = sd_inter p.sdf tools_sdf in
      let p =
        if List.for_all (fun q -> q.mesh <> None) qs then
          match p.mesh with
          | Some m ->
              let tool = union_all_uv (List.concat_map (fun q ->
                match q.mesh with
                | Some qm -> List.map (fun (dx,dy,dz) ->
                    if dx = 0. && dy = 0. && dz = 0.
                    then (qm, soup_of_part q)
                    else
                    let tm = Mesh.translate qm (Math.v3 dx dy dz) in
                    (tm, (match soup_of_part q with
                          | Some s ->
                              Some (Mesh.uv_soup_xform qm s tm)
                          | None -> None))) (ats_of ())
                | None -> []) qs) in
              let (r, soup) = Csg.boolean_uv (m, soup_of_part p)
                                tool Csg.Intersect in
              part_with_mesh_soup p r soup
          | None -> p
        else { p with mesh = None } in
      VPart { p with sdf }
  | "bevel", _ -> bevel_part "bevel" p args kwargs
  | "move", _ ->
      (* upstream part_op move: a.xyz([x, y, z], 0) *)
      let (dx,dy,dz) = xyz_of "move" ("x", "y", "z") 0.
                          args kwargs in
      let (ox,oy,oz) = p.tpos in
      let (px,py,pz) = p.pivot in
      VPart { p with tpos = (ox+.dx, oy+.dy, oz+.dz);
                     pivot = (if p.pivot_mode = "" then p.pivot
                              else (px+.dx, py+.dy, pz+.dz));
                     mesh = mesh_move p (dx,dy,dz);
                     sdf = sd_move (dx,dy,dz) p.sdf }
  | "rot", _ when not (match args with
                   | [VNum _; VNum _; VNum _] ->
                       kw kwargs "rx" VNone = VNone
                       && kw kwargs "ry" VNone = VNone
                       && kw kwargs "rz" VNone = VNone
                   | _ -> false) ->
      (* upstream part_op rot: a.xyz([rx, ry, rz], 0) -- one
         number is rx, a tuple/list is (rx, ry, rz), keywords
         win over their positional slot *)
      let (rx, ry, rz) = xyz_of "rot" ("rx", "ry", "rz") 0.
                           args kwargs in
      let kwargs = List.filter (fun (k, _) ->
        k <> "rx" && k <> "ry" && k <> "rz") kwargs in
      apply_pipe "rot" v ([VNum rx; VNum ry; VNum rz], kwargs)
  | "mat", _ ->
      (match kw kwargs "color" VNone with
       | VStr c when hex_color c = None ->
           failwith (Printf.sprintf
             "mat: color= takes (r, g, b); for a colour by name use mat(\"%s_paint\")"
             c)
       | _ -> ());
      (* upstream apply_material: name sets mat_name and preset,
         look/hue only without color= and not metallic, then
         explicit parameters override *)
      let name = match args with
        | VStr n :: _ -> Some n
        | _ :: _ ->
            failwith (Printf.sprintf
              "%s: mat: argument 'name' must be a preset in quotes (or give color=)"
              (pos_str !call_at))
        | [] -> (match kw kwargs "name" VNone with
                 | VStr n -> Some n
                 | VNone -> (match kw kwargs "tag" VNone with
                             | VStr n -> Some n
                             | VNone -> None
                             | _ -> failwith (Printf.sprintf
                                  "%s: mat: argument 'name' must be a preset in quotes (or give color=)"
                                  (pos_str !call_at)))
                 | _ -> failwith (Printf.sprintf
                      "%s: mat: argument 'name' must be a preset in quotes (or give color=)"
                      (pos_str !call_at))) in
      let has_color = kw kwargs "color" VNone <> VNone in
      (* known = preset() or look() recognised the name (hue
         alone does not count): upstream preset()/look() are the
         only places that set fin=finish_kind, so an unknown
         name (e.g. "skin" with color=, look gated off) leaves
         fin as it was. Threaded out for the fin assignment
         below (round 19 integration). *)
      let (mat_name, color, color2, shader, metal, rough, emissive,
           emit_str, transmission, preset_edge, preset_aniso,
           preset_emit, known, fin_preset) =
        match name with
        | None -> (p.mat_name, p.color, p.color2, p.shader, p.metal,
                   p.rough, p.emissive, p.emit_str, p.transmission,
                   p.edge, p.aniso, false, false, p.fin)
        | Some n ->
            let (known, color, color2, shader, metal, rough, emissive,
                 emit_str, transmission, preset_edge, preset_aniso,
                 preset_sheen) =
              mat_preset n p.color p.color2 p.shader p.metal p.rough
                p.emissive p.emit_str p.transmission p.edge p.aniso
                p.sheen in
            (* upstream preset() ends fin = finish_kind() on the
               state it just made, before look/hue/kwargs *)
            let fin_preset =
              if known then
                finish_kind_of shader transmission emissive p.alpha
                  preset_sheen
              else p.fin in
            let (known, color, color2, shader, rough, fin_preset) =
              if not has_color && metal <= 0. then
                let (lk, color, color2, shader, rough) =
                  mat_look n color color2 shader rough in
                (known || lk, color, color2, shader, rough,
                 if lk then
                   finish_kind_of shader transmission emissive
                     p.alpha preset_sheen
                 else fin_preset)
              else (known, color, color2, shader, rough,
                    fin_preset) in
            let (color, color2, emissive) =
              (* specific procedural presets own their colours:
                 green_marble / enamel_white must not be hue-
                 overridden into flat bright colour words *)
              if not has_color && metal <= 0.
                 && not (List.mem shader
                    ["marble"; "leaf"; "enamel"; "tvimage";
                     "artpaint"; "screen"; "lacquer"; "wallpanel";
                     "fluted"; "glaze"; "fruit"; "petal"; "paper";
                     "acrylic"; "mirror"; "blinds"; "sheer";
                     "linen"; "boucle"; "rattan"; "travertine";
                     "microcement"; "slab"; "herringbone";
                     "plank"; "carpet_pattern"]) then
                match mat_hue n color known with
                | Some c ->
                    (* second colour follows, mortar (brick) aside *)
                    let color2 = if shader = "brick" then color2
                      else
                        let lum (r,g,b) = 0.2126*.r +. 0.7152*.g
                                          +. 0.0722*.b in
                        let k = min (lum color2
                                     /. max (lum color) 0.01) 1. in
                        let (r,g,b) = c in (r*.k, g*.k, b*.k) in
                    let c = if transmission > 0. then
                        let (r,g,b) = c in (sqrt r, sqrt g, sqrt b)
                      else c in
                    let emissive =
                      if emissive <> (0.,0.,0.) then c else emissive in
                    (c, color2, emissive)
                | None -> (color, color2, emissive)
              else (color, color2, emissive) in
            (n, color, color2, shader, metal, rough, emissive, emit_str,
             transmission, preset_edge, preset_aniso,
             emissive <> (0.,0.,0.), known, fin_preset) in
      (* upstream apply_material: shader="alpine"/"windows"
         runs preset() on the material as it stands, before
         color= and the other kwargs; fin = finish_kind() of
         that state (0 for both) *)
      let (color, color2, shader, metal, rough, emissive, emit_str,
           transmission, preset_edge, preset_aniso, fin_preset) =
        match kw kwargs "shader" VNone with
        | VStr ("alpine" | "windows" as sh) ->
            let (_known, color, color2, shader, metal, rough,
                 emissive, emit_str, transmission, preset_edge,
                 preset_aniso, preset_sheen) =
              mat_preset sh color color2 shader metal rough
                emissive emit_str transmission preset_edge
                preset_aniso p.sheen in
            (color, color2, shader, metal, rough, emissive,
             emit_str, transmission, preset_edge, preset_aniso,
             finish_kind_of shader transmission emissive p.alpha
               preset_sheen)
        | _ -> (color, color2, shader, metal, rough, emissive,
                emit_str, transmission, preset_edge, preset_aniso,
                fin_preset) in
      let (color, color2, emissive, color_alpha) =
        (* upstream apply_material: color=(r,g,b,a), the fourth
           number is the alpha (alpha= below overrides it) *)
        let given = match kw kwargs "color" VNone with
          | VVec c -> Some (lin_color c, None)
          | VItems [VNum r; VNum g; VNum b; VNum al] ->
              Some (lin_color (r, g, b), Some al)
          | VStr str ->
              (match hex_color str with
               | Some c -> Some (c, None) | None -> None)
          | VNum x -> Some (lin_color (x,x,x), None)
          | _ -> None in
        match given with
        | None -> (color, color2, emissive, None)
        | Some (c3, color_alpha) ->
            let color2 =
              if (shader = "wood" || shader = "noise"
                  || shader = "marble" || shader = "fabric"
                  || shader = "leather" || shader = "carpet"
                  || shader = "paint" || shader = "brushed")
                 && kw kwargs "color2" VNone = VNone then
                let (or_,og,ob) = color and (r2,g2,b2) = color2 in
                let (r,g,b) = c3 in
                (r2 *. r /. max or_ 1e-3, g2 *. g /. max og 1e-3,
                 b2 *. b /. max ob 1e-3)
              else color2 in
            let emissive = if preset_emit && shader <> "windows"
                           then c3 else emissive in
            (c3, color2, emissive, color_alpha) in
      let color2 = match kw kwargs "color2" VNone with
        | VVec c -> lin_color c
        | VStr str -> (match hex_color str with
                       | Some c -> c | None -> color2)
        | _ -> color2 in
      let shader_kw = match kw kwargs "shader" VNone with
        | VStr sh -> Some sh | _ -> None in
      let shader = match shader_kw with
        | Some sh -> sh | None -> shader in
      let emissive = match kw kwargs "emissive" VNone with
        | VVec c -> lin_color c
        | VStr str -> (match hex_color str with
                       | Some c -> c | None -> emissive)
        | _ -> emissive in
      let (emissive, emit_str) =
        match kw kwargs "emission" VNone with
        | VNum s -> ((if emissive = (0.,0.,0.) then color else emissive), s)
        | _ -> (emissive, kwnum kwargs "emission_strength"
                  (kwnum kwargs "emissive_strength" emit_str)) in
      (* upstream apply_material extras, in upstream order:
         snow/lit, fx=(round,wear,dirt), wear given -> fin none,
         aniso, rough_var, brush, snow=grime else plank, bump=bay,
         vary, edge. preset()/look() set fin=finish_kind. *)
      let transmission_v = kwnum kwargs "transmission" transmission in
      let alpha_v = kwnum kwargs "alpha"
        (kwnum kwargs "opacity"
           (kwnum kwargs "a"
              (match color_alpha with
               | Some al -> al | None -> p.alpha))) in
      (* fin was fixed at preset()/look() time (fin_preset);
         shader="alpine"/"windows" runs preset() again upstream
         and overwrites it with finish_kind()=0, wear= forces
         FN_NONE. Other kwargs never recompute it (round 24:
         mat("plastic", shader="noise") keeps the solid finish
         under the pattern, finish_all). *)
      let fin = match shader_kw with
        | Some ("alpine" | "windows") -> 0
        | _ -> fin_preset in
      let fin = if kw kwargs "wear" VNone <> VNone then 1 else fin in
      (* preset windows (by name or shader=) sets snow 0.3 *)
      let snow_base =
        if shader_kw = Some "windows"
           || (match name with
               | Some n -> str_contains
                     (String.lowercase_ascii n) "windows"
               | None -> false)
        then 0.3 else p.snow in
      let snow = kwnum kwargs "snow" snow_base in
      let snow = kwnum kwargs "grime"
        (kwnum kwargs "plank" snow) in
      let round_fx = kwnum kwargs "round" p.round_fx in
      let round_fx =
        if kw kwargs "round" VNone <> VNone && round_fx <= 0.
        then -1. else round_fx in
      let brush = match kw kwargs "brush" VNone with
        | VStr "spun" -> 1 | VStr "sunburst" -> 2
        | VStr "" -> p.brush (* upstream: empty word = unchanged *)
        | VStr _ -> 0 | _ -> p.brush in
      let edge = kwcolor kwargs "edge" preset_edge in
      (* texture paths only (ti[0..4]); pictures load at render
         time, upstream cli.rt load_images. A photo map in
         ti[0..2] replaces the pattern, untinted unless color=;
         clearcoat/normal maps leave shader and colour intact. *)
      let tex_arg key idx =
        match kw kwargs key VNone with
        | VStr path ->
            if String.trim path = "" then
              failwith (Printf.sprintf
                "%s: mat: expected a non-empty texture path"
                (pos_str !call_at));
            Some path
        | _ -> List.nth_opt p.tex_paths idx |> Option.join in
      let ti012 = [tex_arg "texture" 0; tex_arg "rough_tex" 1;
                   tex_arg "bump_tex" 2] in
      let old012 = List.filteri (fun i _ -> i < 3) p.tex_paths in
      let photo_changed = ti012 <> old012 in
      let shader = if photo_changed then "" else shader in
      let color = if photo_changed && not has_color
                  then (1.,1.,1.) else color in
      let tex_paths = ti012 @ [tex_arg "clearcoat_tex" 3;
                                tex_arg "normal_tex" 4] in
      let tex = List.nth_opt tex_paths 0 |> Option.join in
      let tex_scale = max (kwnum kwargs "tscale" p.tex_scale) 1e-3 in
      let uv_given = kw kwargs "uv" VNone <> VNone in
      let use_uv = match kw kwargs "uv" VNone with
        | VNum x -> x <> 0.
        | VStr "true" -> true | VStr "false" -> false
        | _ -> kw kwargs "tscale" VNone = VNone in
      let uv = if use_uv then p.uv else None in
      let uv_soup = if use_uv then p.uv_soup else None in
      if uv = None
         && (List.nth_opt tex_paths 4 |> Option.join <> None
             || (use_uv && uv_given))
      then ignore (rig_fail
        "mat: normal_tex= and uv=true need a part with UVs: load an OBJ that has vt lines");
      (* preset/look slots upstream preset()/look() set alongside
         colour (ior/clearcoat/sheen/sss/scale/bump/depth); explicit
         kwargs below override them. shader="alpine"/"windows"
         also runs preset() upstream. *)
      let (ior, depth, clearcoat, sheen, sss, sss_radius,
           shader_scale, bump) =
        let base = (p.ior, p.depth, p.clearcoat, p.sheen, p.sss,
                    p.sss_radius, p.shader_scale, p.bump) in
        let nm = String.lowercase_ascii
                   (match name with Some n -> n | None -> shader) in
        let has w = str_contains nm w in
        let (ior, depth, clearcoat, sheen, sss, sss_radius,
             shader_scale, bump) = base in
        let ior = if has "glass" then 1.5
                  else if has "water" then 1.33 else ior in
        let depth = if has "water" then 1. else depth in
        let clearcoat =
          if has "plastic" then 0.3
          else if has "ceramic" || has "porcelain" then 0.8
          else if has "marble" then 0.6 else clearcoat in
        let sheen = if has "fabric" || has "velvet" || has "cloth"
                    then 1. else sheen in
        let (sss, sss_radius) =
          (* skin sss is a look() slot: only when look ran
             (named, no color=, not metallic); ceramic/marble
             below are preset() slots and stay ungated *)
          if has "skin" && name <> None && not has_color
             && metal <= 0.
          then (1., (0.0025,0.0017,0.0014))
          else if has "ceramic" || has "porcelain"
          then (1., (0.0013,0.0013,0.0013))
          else if has "marble" then (0.6, (0.0013,0.0013,0.0013))
          else (sss, sss_radius) in
        let (shader_scale, bump) =
          if has "enamel" || has "appliance" then (-20., 0.12)
          else if has "tvimage" || has "tv_screen" then (-1.1, 0.05)
          else if has "fruit" || has "food" then (-14., 0.35)
          else if has "petal" || has "flower" then (-16., 0.3)
          else if has "coffee" then (-60., 0.3)
          else if has "herringbone" then (-2.2, 0.35)
          else if has "plank" || has "floorboard" then (-1.6, 0.35)
          else if has "rattan" || has "cane" then (-85., 0.7)
          else if has "travertine" then (-3.2, 0.55)
          else if has "microcement" then (-1.4, 0.3)
          else if has "art_paint" || has "artpaint"
                  || has "stucco" then (-2.6, 0.5)
          else if has "slab" || has "polished" then (-0.85, 0.25)
          else if has "linen" then (-330., 0.55)
          else if has "sheer" || has "curtain" then (-180., 0.4)
          else if has "blinds" then (-16., 0.65)
          else if has "boucle" || has "cushion" then (-150., 0.7)
          else if has "mirror" then (-1.2, 0.05)
          else if has "leaf" || has "leaves" then (-9., 0.45)
          else if has "dried" || has "paper" then (-30., 0.4)
          else if has "acrylic" then (-2., 0.15)
          else if has "screen" || has "display" then (-90., 0.2)
          else if has "lacquer" then (-24., 0.22)
          else if has "wall_panel" || has "wallpanel" then (-14., 0.6)
          else if has "shade" || has "strip" then (-60., 0.4)
          else if has "bluewhite" || has "qinghua" || has "dragon" then (6., 0.05)
          else if has "glaze" || has "ceramic"
                  || has "porcelain" then (-18., 0.4)
          else if has "fluted" || has "reeded" then (-42., 0.8)
          else if has "fabric" || has "cloth" || has "velvet"
          then (-420., 0.6)
          else if has "carpet" || has "rug" then (-320., 0.6)
          else if has "tile" then (-2.5, 0.7)
          else if has "paint" || has "plaster" then (-18., 0.35)
          else if has "brushed" then (-60., 0.3)
          else if has "leather" then (-270., 0.5)
          else if has "brick" then (-9., 0.3)
          else if has "wood" || has "oak" || has "walnut"
                  || (String.length nm >= 4
                      && String.sub nm 0 4 = "pine")
          then (-6., bump)
          else if has "concrete" || has "stone" then (shader_scale, 0.3)
          else if has "alpine" then (-0.5, 0.4)
          else if has "windows" then (-0.3, bump)
          else (shader_scale, bump) in
        (* shader="alpine"/"windows" preset() overwrites the
           name preset's scale/bump slots *)
        let (shader_scale, bump) = match shader_kw with
          | Some "alpine" -> (-0.5, 0.4)
          | Some "windows" -> (-0.3, bump)
          | _ -> (shader_scale, bump) in
        (ior, depth, clearcoat, sheen, sss, sss_radius,
         shader_scale, bump) in
      let sss_radius = match kw kwargs "sss_radius" VNone with
        | VNum r -> (r, r, r) | VVec v -> v | _ -> sss_radius in
      let sss_color = match kw kwargs "sss_color" VNone with
        | VVec c -> lin_color c
        | VStr str -> (match hex_color str with
                       | Some c -> c | None -> p.sss_color)
        | _ -> p.sss_color in
      if kw kwargs "faces" VNone <> VNone then
        note_warn
          "mat(faces=) is not supported: the material covers the whole part";
      VPart { p with color; color2; shader; tex; tex_paths;
                     tex_scale; use_uv; uv; uv_soup; mat_name;
                     emissive; emit_str; snow; fin; round_fx; brush;
                     edge;
                     lit = kwnum kwargs "lit" p.lit;
                     wear = kwnum kwargs "wear" p.wear;
                     dirt = kwnum kwargs "dirt" p.dirt;
                     aniso = kwnum kwargs "aniso" preset_aniso;
                     rough_var = kwnum kwargs "rough_var" p.rough_var;
                     vary = kwnum kwargs "vary" p.vary;
                     transmission = transmission_v;
                     alpha = alpha_v;
                     metal = kwnum kwargs "metallic" (kwnum kwargs "m" metal);
                     rough = kwnum kwargs "roughness"
                       (kwnum kwargs "rough" (kwnum kwargs "r" rough));
                     ior = kwnum kwargs "ior" ior;
                     depth = kwnum kwargs "depth" depth;
                     clearcoat = kwnum kwargs "clearcoat" clearcoat;
                     sheen = kwnum kwargs "sheen" sheen;
                     shader_scale = kwnum kwargs "scale" shader_scale;
                     bump = kwnum kwargs "bay" (kwnum kwargs "bump" bump);
                     sss = kwnum kwargs "subsurface" sss;
                     sss_radius; sss_color }
  | "scale", _ when not (match args with
                     | [VVec _] ->
                         kw kwargs "sx" VNone = VNone
                         && kw kwargs "sy" VNone = VNone
                         && kw kwargs "sz" VNone = VNone
                     | _ -> false) ->
      (* upstream part_op scale: one argument by position
         with no keywords is vec3 (a number is for all
         three); else a.xyz([sx, sy, sz], 1).  Factors must
         be finite and non-zero. *)
      let (sx, sy, sz) = match args, kwargs with
        | [v], [] -> (match v with
            | VNum k -> (k, k, k)
            | VVec t -> t
            | VItems items -> to_v3_list "scale" "sx" items
            | _ -> failwith (Printf.sprintf
                "%s: scale: argument 'sx' must be (x, y, z)"
                (pos_str !call_at)))
        | _ -> xyz_of "scale" ("sx", "sy", "sz") 1. args kwargs in
      if not (Float.is_finite sx && Float.is_finite sy
              && Float.is_finite sz)
         || sx = 0. || sy = 0. || sz = 0. then
        failwith (Printf.sprintf
          "%s: scale: factors must be finite and non-zero"
          (pos_str !call_at));
      apply_pipe "scale" v ([VVec (sx,sy,sz)], [])
  | "follow", [VList path; VNum u] ->
      let pts = Array.of_list (List.map v3_of_vec path) in
      (match Anim.path_new pts with
       | None ->
           failwith (Printf.sprintf
             "%s: follow: path points must be apart"
             (pos_str !call_at))
       | Some path ->
           let u = if path.Anim.closed then u else clamp u 0. 1. in
           let place = Anim.path_place path (path.Anim.len *. u)
                         (kwnum kwargs "bank" 0.) false in
           let (q, by) = place in
           let mesh = match p.mesh with
             | Some m ->
                 Some { m with Mesh.verts =
                          Array.map (Anim.placed place) m.Mesh.verts }
             | None -> None in
           let f = p.sdf in
           VPart { p with mesh;
                     sdf = (fun (x, y, z) ->
                       let local = Rig.Quat.turn (Rig.Quat.inv q)
                         (Math.v3 (x -. by.Math.x) (y -. by.Math.y)
                                  (z -. by.Math.z)) in
                       f (local.Math.x, local.Math.y, local.Math.z)) })
  | "bind", (VRig r :: rest) ->
      (* exact Rig.bind_mesh: heat-diffusion weights over the
         parent chain, half bones, linear blend (upstream
         rig.rt bend). The bent mesh is authoritative; the SDF
         is kept only as a coarse sync for mesh-less queries
         (labelled approximation, mesh wins everywhere else). *)
      let only = match rest with
        | VStr n :: _ -> Some [n]
        | VItems l :: _ ->
            Some (List.filter_map
                    (function VStr n -> Some n | _ -> None) l)
        | _ -> None in
      (match p.mesh with
       | None ->
           rig_fail "bind: needs a part that is not empty and a skeleton: part | bind(pose(rig, ...))"
       | Some m ->
           let only_key = match only with
             | None -> "" | Some ns -> String.concat "," ns in
           let template =
             if !fast_bind then
               List.find_map (fun (m0, k0, t) ->
                 if m0 == m && k0 = only_key then Some t else None)
                 !bind_templates
             else None in
           (match template with
            | Some (bent, bind0, skin) ->
                let rig = Rig.clone r in
                ignore (Rig.settle rig);
                Array.iter (fun b -> b.Rig.on <- true)
                  !(rig.Rig.bones);
                VPart { p with mesh = Some bent; skin;
                               skin_bind =
                                 Some { bind0 with Rig.rig } }
            | None ->
           (match Rig.bind_mesh ?only m r with
            | Error msg -> rig_fail msg
            | Ok (bent, bind) ->
                let skin = List.map (fun (n, head, _parent) ->
                  (n, (head.Math.x, head.Math.y, head.Math.z),
                   (0., 0., 0.))) (Rig.joints_of bind.Rig.rig) in
                if List.length !bind_templates < 256
                   && not (List.exists (fun (m0, k0, _) ->
                             m0 == m && k0 = only_key)
                             !bind_templates)
                then bind_templates :=
                       (m, only_key, (bent, bind, skin))
                       :: !bind_templates;
                VPart { p with mesh = Some bent; skin;
                               skin_bind = Some bind })))
  | "bind", _ ->
      rig_fail "bind: needs a part that is not empty and a skeleton: part | bind(pose(rig, ...))"
  | ("sculpt" | "carve" as op), _ -> clay_apply op p args kwargs
  | ("gaussian" | "gaussian_save" | "gaussian_preview"
     | "gaussian_lowpoly" | "gaussian_follow"
     | "gaussian_optimize" as op), _ ->
      gauss_apply op p args kwargs
  | "heightmap", _ -> heightmap_apply p args kwargs
  | ("multiview" | "mv_score" | "mv_align" as op), _ ->
      implicit_apply op p args kwargs
  | "face", _ -> face_apply p kwargs
  | "morph", _ -> morph_apply p kwargs
  | "mpfb_face", _ ->
      mpfb_part p (mpfb_character_of_kwargs kwargs) kwargs
  | "mpfb_validate", _ ->
      (match p.mesh with
       | None -> failwith (pos_str !call_at
                   ^ ": mpfb_validate: needs a mesh part")
       | Some m ->
           print_endline (Mpfb_character.validate_json m);
           VPart p)
  | ("smin" | "smax" as op), _ ->
      (match args with
       | VPart q :: _ ->
           let form = match kw kwargs "form" VNone with
             | VStr "exp" -> `Exp
             | VStr "poly" | VNone -> `Poly
             | _ -> failwith (pos_str !call_at
                      ^ ": smin/smax: form must be poly or exp") in
           let k_rel = kwnum kwargs "k_rel" 0. in
           let k = if k_rel > 0. then begin
               match p.mesh, q.mesh with
               | Some m1, Some m2 ->
                   let (lo1, hi1) = Mesh.bbox m1 in
                   let (lo2, hi2) = Mesh.bbox m2 in
                   let diag = Math.len (Math.sub
                     (Math.vmax hi1 hi2) (Math.vmin lo1 lo2)) in
                   k_rel *. diag
               | _ -> kwnum kwargs "k" 0.02
             end else kwnum kwargs "k" 0.02 in
           (* overlap warning: bbox intersection covering most
              of the smaller part usually means a misplaced
              primitive, and smin will swallow it *)
           (match p.mesh, q.mesh with
            | Some m1, Some m2 ->
                let (lo1, hi1) = Mesh.bbox m1 in
                let (lo2, hi2) = Mesh.bbox m2 in
                let vol lo hi =
                  max 0. (hi.Math.x -. lo.Math.x)
                  *. max 0. (hi.Math.y -. lo.Math.y)
                  *. max 0. (hi.Math.z -. lo.Math.z) in
                let inter = vol (Math.vmax lo1 lo2)
                                (Math.vmin hi1 hi2) in
                let smaller = min (vol lo1 hi1) (vol lo2 hi2) in
                if smaller > 0. && inter /. smaller > 0.5 then
                  scene.log <- scene.log @ [Printf.sprintf
                    "warning: %s parts overlap %.0f%% of the                      smaller bbox; check placement (k=%.4g)"
                    op (100. *. inter /. smaller) k]
            | _ -> ());
           let cell = kwnum kwargs "cell" 0.005 in
           let sdf = match op, form with
             | "smin", `Poly ->
                 (fun pt -> Sculpt.smin k (p.sdf pt) (q.sdf pt))
             | "smin", `Exp ->
                 (fun pt -> Sculpt.smin_exp k (p.sdf pt)
                              (q.sdf pt))
             | _, `Poly ->
                 (fun pt -> Sculpt.smax k (p.sdf pt)
                              (-. q.sdf pt))
             | _, `Exp ->
                 (fun pt -> Sculpt.smax_exp k (p.sdf pt)
                              (-. q.sdf pt)) in
           (match p.mesh, q.mesh with
            | Some m1, Some m2 ->
                let (lo1, hi1) = Mesh.bbox m1 in
                let (lo2, hi2) = Mesh.bbox m2 in
                let lo = Math.vmin lo1 lo2 and hi = Math.vmax hi1 hi2 in
                let pad = cell *. 3. +. k in
                let dims = Array.init 3 (fun a ->
                  let span = [| hi.Math.x -. lo.Math.x;
                                hi.Math.y -. lo.Math.y;
                                hi.Math.z -. lo.Math.z |].(a) in
                  int_of_float (ceil ((span +. 2. *. pad) /. cell)) + 1) in
                if dims.(0) * dims.(1) * dims.(2) > 8_000_000 then
                  failwith (pos_str !call_at
                    ^ ": smin/smax: grid too large, raise cell");
                let f = Sculpt.make ~nx:dims.(0) ~ny:dims.(1)
                    ~nz:dims.(2)
                    ~origin:(lo.Math.x -. pad, lo.Math.y -. pad,
                             lo.Math.z -. pad) ~cell in
                Sculpt.init_sdf f sdf;
                VPart (clay_part_of_field { p with sdf } f)
            | _ -> failwith (pos_str !call_at
                      ^ ": smin/smax: needs nonempty parts"))
       | _ -> failwith (pos_str !call_at
                 ^ ": smin/smax: needs a part argument"))
  | "texture", _ -> texture_apply p args kwargs
  | "clay", _ ->
      (* enter clay mode: voxelise and re-extract, so later
         sculpt/carve steps work on the clay surface *)
      let f = clay_field_of_part "clay" p kwargs in
      VPart (clay_part_of_field p f)
  | "remesh", _ ->
      let voxel = match args with
        | VNum v :: _ -> v
        | _ -> kwnum kwargs "voxel_size" (kwnum kwargs "size" 0.) in
      let max_genus = match kw kwargs "max_genus" VNone with
        | VNum v -> Some (int_of_float v) | _ -> None in
      (match p.mesh with
       | Some m -> VPart { p with mesh =
             Some (remesh_mesh ?max_genus m voxel) }
       | None -> failwith (pos_str !call_at
                           ^ ": remesh: needs a nonempty part"))
  | "decimate", _ | "lod", _ ->
      let faces = match kw kwargs "faces"
                          (kw kwargs "target_faces" VNone) with
        | VNum f -> f | _ -> nan in
      let ratio = match args with
        | [VNum r] -> r
        | _ -> (match kw kwargs "ratio" VNone with
                | VNum r -> r | _ -> nan) in
      if (match args with [VNum r] -> not (Float.is_finite r)
          | _ -> false)
         || (match kw kwargs "ratio" VNone with
             | VNum r -> not (Float.is_finite r) | _ -> false)
      then failwith (pos_str !call_at
                     ^ ": decimate: ratio must be a number");
      if not (Float.is_nan faces) && not (Float.is_finite faces)
      then failwith (pos_str !call_at
                     ^ ": decimate: faces must be a number");
      (match p.mesh with
       | Some m ->
           (* A bound part decimates its rest shape, so every
              frame collapses the same edges and the weights
              carry the result.  When the bind mark matches the
              current verts, rebind from the rest soup (segment
              B); otherwise blend posed verts/weights/uv by the
              collapse map (segment A). *)
           let bound_mark = match p.skin_bind with
             | Some b when b.Rig.mark = Rig.mark m.Mesh.verts 0L ->
                 Some b
             | _ -> None in
           let bound = match p.skin_bind with
             | Some b when Array.length b.Rig.rest
                           = Array.length m.Mesh.verts -> Some b
             | _ -> None in
           let m_in = match bound with
             | Some b -> { m with Mesh.verts =
                             Array.map (fun r -> r.Rig.p) b.Rig.rest }
             | None -> m in
           let (m_rest, stuck, lost, from, src) =
             Decimate.decimate m_in ratio faces in
           if stuck then
             note_warn
               "decimate stopped early: the shape would change";
           if lost then
             note_warn "decimate changed the shape";
           let lod = if Float.is_nan ratio then 0.5
                     else clamp ratio 0.02 1. in
           (match bound_mark with
            | Some b ->
                let posed = { m_rest with Mesh.verts =
                                Array.copy m_rest.Mesh.verts } in
                (* upstream: weights are the nearer end's, copied
                   whole, never blended (decimate from) *)
                let bind = Rig.rebind posed b src in
                let rest_soup = match p.uv with
                  | Some uvs -> Mesh.uv_soup_of_corners m_in
                                  (Array.of_list uvs)
                  | None -> None in
                let uv = match rest_soup with
                  | Some soup ->
                      let corners = Mesh.uv_soup_corners m_rest soup in
                      if Array.length corners
                         = 3 * List.length posed.Mesh.faces
                      then Some (Array.to_list
                           (Array.map (fun q -> (q.Math.x, q.Math.y))
                              corners))
                      else p.uv
                  | None -> p.uv in
                VPart { p with lod; mesh = Some posed;
                               skin_bind = Some bind; uv }
            | None ->
                let m' = match bound with
                  | Some _ ->
                      { m_rest with Mesh.verts =
                          Array.map (fun blend ->
                            List.fold_left (fun acc (i, k) ->
                              Math.add acc
                                (Math.mul m.Mesh.verts.(i) k))
                              Math.zero blend) from }
                  | None -> m_rest in
                let skin_bind = match bound with
                  | Some b ->
                      Some { b with Rig.rest =
                        Array.mapi (fun vi i ->
                          { b.Rig.rest.(i) with
                            Rig.p = m_rest.Mesh.verts.(vi) }) src }
                  | None -> p.skin_bind in
                let uv = match p.uv with
                  | Some l when List.length l
                                = Array.length m.Mesh.verts ->
                      let a = Array.of_list l in
                      Some (Array.to_list
                              (Array.map (fun blend ->
                                 List.fold_left (fun (x, y) (i, k) ->
                                   let (u, v) = a.(i) in
                                   (x +. u *. k, y +. v *. k))
                                   (0., 0.) blend) from))
                  | other -> other in
                VPart { p with lod; mesh = Some m'; skin_bind; uv })
       | None -> v)
  | "subdivide", _ | "subsurf", _ ->
      let levels = match args with
        | [VNum l] -> int_of_float l
        | _ -> int_of_float (kwnum kwargs "levels" 1.) in
      let levels = max 0 (min 4 levels) in
      let crease = kwnum kwargs "crease" 0. in
      let crease = if crease = 1. then 20. else crease in
      (match p.mesh with
       | Some m ->
           VPart { p with mesh = Some (subsurf_mesh m levels crease) }
       | None -> v)
  | "bisect", _ ->
      (* lang.rt bisect on Ops.bisect (csg.rt bisect): keep
         n.p <= offset, cap from the cut edges; None is a cut
         that could not close on a watertight part *)
      let (nx,ny,nz) = match args, kw kwargs "normal" VNone with
        | VVec n :: _, _ -> n
        | _, VVec n -> n
        | _ -> (0.,0.,1.) in
      let off = match args with
        | _ :: VNum o :: _ -> o
        | _ -> kwnum kwargs "offset" 0. in
      let flip = (match args with
        | _ :: _ :: VNum c :: _ -> c
        | _ -> kwnum kwargs "clear_inner" 0.) <> 0. in
      let sign = if flip then -1. else 1. in
      let len = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
      if not (len > 0.) || not (Float.is_finite len) then
        failwith (pos_str !call_at
                  ^ ": bisect: expected a nonzero normal");
      let f = p.sdf in
      let mesh = match p.mesh with
        | Some m ->
            (match Ops.bisect m
                     (Math.v3 (sign*.nx/.len) (sign*.ny/.len)
                        (sign*.nz/.len))
                     (sign*.off) with
             | Some o when o.Mesh.faces = [] ->
                 failwith (pos_str !call_at
                           ^ ": bisect: empty result")
             | Some o -> Some o
             | None ->
                 failwith (pos_str !call_at
                           ^ ": bisect: could not close the cut"))
        | None -> None in
      VPart { p with mesh; sdf = (fun (x,y,z) ->
        max (f (x,y,z))
          (sign*.(nx*.x+.ny*.y+.nz*.z) -. sign*.off)) }
  | "smooth", _ ->
      let a = match args with
        | [VNum a] -> a | _ -> kwnum kwargs "angle" 35. in
      VPart { p with smooth_angle = (if a > 0. then a else -1.) }
  | "flat", _ -> VPart { p with smooth_angle = -1. }
  | "mirror", _ ->
      let axis = match args with
        | [VStr a] -> a
        | _ -> (match kw kwargs "axis" VNone with
                | VStr a -> a | _ -> "x") in
      let f = p.sdf in
      let mirrored = match axis with
        | "x" -> (fun (x,y,z) -> f (-.x,y,z))
        | "y" -> (fun (x,y,z) -> f (x,-.y,z))
        | _ -> (fun (x,y,z) -> f (x,y,-.z)) in
      let p = match p.mesh with
        | Some m ->
          let sgn = match axis with
            | "x" -> (-1.,1.,1.) | "y" -> (1.,-1.,1.)
            | _ -> (1.,1.,-1.) in
          let mm = mesh_flip_faces (mesh_xform m (fun q ->
            Math.v3 (q.Math.x *. (let (a,_,_) = sgn in a))
                    (q.Math.y *. (let (_,b,_) = sgn in b))
                    (q.Math.z *. (let (_,_,c) = sgn in c)))) in
          (match soup_of_part p with
           | Some soup ->
             let (r, soup) = copies_uv p
               [(m, Some soup);
                (mm, Some (Mesh.uv_soup_xform m soup mm))] in
             part_with_mesh_soup p r soup
           | None ->
             let r = match List.find_map (fun (m0, a0, r) ->
                 if m0 == m && a0 = axis then Some r else None)
                 !mirror_cache with
               | Some r -> r
               | None ->
                 let r = if p.thin then
                   let j = fst (join_copies_uv [(m, None); (mm, None)]) in
                   let (lo, hi) = Mesh.bbox j in
                   Mesh.weld_up j (1e-6 *. Math.len (Math.sub hi lo))
                 else union_all [m; mm] in
                 if List.length !mirror_cache < 256 then
                   mirror_cache := (m, axis, r) :: !mirror_cache;
                 r in
             { p with mesh = Some r })
        | None -> p in
      VPart { p with sdf = sd_union f mirrored }
  | "array", _ ->
      let copies = match args with
        | VNum n :: _ -> n
        | _ -> kwnum kwargs "n" (kwnum kwargs "count" 2.) in
      if not (Float.is_finite copies) || copies < 1. then
        failwith "array: count must be at least 1";
      if copies > 256. then failwith "array: count must be at most 256";
      let n = int_of_float copies in
      let off = match args with
        | _ :: o :: _ -> o
        | _ -> kw kwargs "step" (kw kwargs "off" (VVec (1.,0.,0.))) in
      let (dx,dy,dz) = match off with
        | VVec v -> v
        | _ -> failwith
                 "array: offset must be (dx, dy, dz)" in
      let f = p.sdf in
      let p = match p.mesh with
        | Some m ->
          let (r, soup) = copies_uv p (List.init n (fun i ->
            let tm = Mesh.translate m
              (Math.v3 (dx*.float_of_int i) (dy*.float_of_int i)
                 (dz*.float_of_int i)) in
            (tm, (match soup_of_part p with
                  | Some s -> Some (Mesh.uv_soup_xform m s tm)
                  | None -> None)))) in
          part_with_mesh_soup p r soup
        | None -> p in
      VPart { p with sdf =
        List.fold_left (fun acc i ->
          sd_union acc (sd_move (dx*.float_of_int i, dy*.float_of_int i,
                                 dz*.float_of_int i) f))
          (fun _ -> 1e9) (List.init n (fun i -> i)) }
  | "radial", _ ->
      let n = match args with
        | [VNum n] -> n
        | _ -> kwnum kwargs "n" 6. in
      let r = kwnum kwargs "r" 0. in
      let axis = match kw kwargs "axis" VNone with
        | VStr a -> a | _ -> "z" in
      let f = p.sdf in
      let rot = match axis with
        | "y" -> (fun a g (x,y,z) ->
            g (cos a*.x -. sin a*.z, y, sin a*.x +. cos a*.z))
        | "x" -> (fun a g (x,y,z) ->
            g (x, cos a*.y +. sin a*.z, -.sin a*.y +. cos a*.z))
        | _ -> sd_rotz in
      let off = if axis = "x" then (0.,r,0.) else (r,0.,0.) in
      let p = match p.mesh with
        | Some m ->
          let (r, soup) = copies_uv p
            (List.init (int_of_float n) (fun i ->
            let a = 2.*.Float.pi*.float_of_int i/.n in
            let ca = scos a and sa = ssin a in
            let tm = mesh_xform (Mesh.translate m
                          (Math.v3 (let (x,_,_) = off in x)
                                   (let (_,y,_) = off in y)
                                   (let (_,_,z) = off in z)))
              (fun q -> match axis with
                | "x" -> Math.v3 q.Math.x
                           (ca*.q.Math.y -. sa*.q.Math.z)
                           (sa*.q.Math.y +. ca*.q.Math.z)
                | "y" -> Math.v3 (ca*.q.Math.x +. sa*.q.Math.z)
                           q.Math.y
                           (-.sa*.q.Math.x +. ca*.q.Math.z)
                | _ -> Math.v3 (ca*.q.Math.x -. sa*.q.Math.y)
                         (sa*.q.Math.x +. ca*.q.Math.y) q.Math.z) in
            (tm, (match soup_of_part p with
                  | Some s -> Some (Mesh.uv_soup_xform m s tm)
                  | None -> None)))) in
          part_with_mesh_soup p r soup
        | None -> p in
      VPart { p with sdf =
        List.fold_left (fun acc i ->
          sd_union acc (rot (2.*.Float.pi*.float_of_int i/.n)
                          (sd_move off f)))
          (fun _ -> 1e9) (List.init (int_of_float n) (fun i -> i)) }
  | "scale", [VNum k] ->
      let f = p.sdf in
      let (ax,ay,az) = p.tscale in
      let (px,py,pz) = p.pivot in
      VPart { p with tscale = (ax*.k, ay*.k, az*.k);
                     pivot = (if p.pivot_mode = "" then p.pivot
                              else (px*.k, py*.k, pz*.k));
                     mesh = mesh_scale p (k,k,k);
                     sdf = (fun (x,y,z) -> k *. f (x/.k, y/.k, z/.k)) }
  | "scale", [VVec (sx,sy,sz)] ->
      let f = p.sdf in
      let m = min sx (min sy sz) in
      let (ax,ay,az) = p.tscale in
      let (px,py,pz) = p.pivot in
      VPart { p with tscale = (ax*.sx, ay*.sy, az*.sz);
                     pivot = (if p.pivot_mode = "" then p.pivot
                              else (px*.sx, py*.sy, pz*.sz));
                     mesh = mesh_scale p (sx,sy,sz);
                     sdf = (fun (x,y,z) -> m *. f (x/.sx, y/.sy, z/.sz)) }
  | "solidify", _ -> shell_op "solidify" p args kwargs false
  | "color", _ ->
      (* upstream color(r,g,b,a): sets only the colour *)
      let (c, alpha) = match args with
        | [VNum r; VNum g; VNum b] -> (lin_color (r,g,b), p.alpha)
        | [VNum r; VNum g; VNum b; VNum a] ->
            (lin_color (r,g,b), a)
        | [VVec c] -> (lin_color c, p.alpha)
        | [VStr str] -> (match hex_color str with
            | Some c -> (c, p.alpha)
            | None -> fail_bad_args op)
        | _ -> fail_bad_args op in
      VPart { p with color = c; alpha }
  | "pivot", [VVec v] ->
      VPart { p with pivot = v; pivot_mode = "point" }
  | "pivot", [VStr ("base" | "center" | "origin" as mode)] ->
      let pv = match mode, p.mesh with
        | "origin", _ -> (0.,0.,0.)
        | _, Some m ->
            let (lo, hi) = Mesh.bbox m in
            if mode = "base"
            then ((lo.Math.x +. hi.Math.x) /. 2.,
                  (lo.Math.y +. hi.Math.y) /. 2., lo.Math.z)
            else ((lo.Math.x +. hi.Math.x) /. 2.,
                  (lo.Math.y +. hi.Math.y) /. 2.,
                  (lo.Math.z +. hi.Math.z) /. 2.)
        | _, None -> (0.,0.,0.) in
      VPart { p with pivot = pv; pivot_mode = mode }
  | "pivot", [VStr other] ->
      failwith (Printf.sprintf "%s: pivot: unknown pivot '%s'"
                  (pos_str !call_at) other)
  | "pivot", _ -> fail_bad_args op
  | "unwrap", _ ->
      let angle = match args with
        | VNum a :: _ -> a
        | _ -> kwnum kwargs "angle" 45. in
      let margin = match args with
        | _ :: VNum m :: _ -> m
        | _ -> kwnum kwargs "margin" 0.01 in
      (match p.mesh with
       | Some m when angle >= 0. && angle <= 180. && margin >= 0.
                     && m.Mesh.faces <> [] ->
           let out = Unwrap.unwrap m angle margin in
           if out = [] then
             failwith "unwrap: the margin leaves the pieces no room";
           (* out: per triangle 3 corner positions then 3 UVs,
              already the upstream soup shape *)
           let uvs = ref [] in
           List.iteri (fun i q ->
             if i mod 6 >= 3 then
               uvs := (q.Math.x, q.Math.y) :: !uvs) out;
           VPart { p with uv = Some (List.rev !uvs);
                          uv_soup = Some (m, Array.of_list out) }
       | _ -> failwith
           "unwrap: needs a part, an angle from 0 to 180 and a margin from 0 on")
  | "inset", _ when p.mesh <> None ->
      let sel, amt = match args with
        | VStr s :: VNum a :: _ -> (s, a)
        | [VNum a] -> ("all", a)
        | _ -> ("all", kwnum kwargs "amt"
                  (kwnum kwargs "amount" 0.1)) in
      let depth = match args with
        | _ :: _ :: VNum d :: _ -> d
        | _ -> kwnum kwargs "depth" 0. in
      (match p.mesh with
       | Some m ->
           let (m', err) = Inset.inset_faces m sel amt depth in
           (match err with Some e -> failwith e | None -> ());
           VPart { p with mesh = Some m' }
       | None -> v)
  | "inset", _ ->
      (* border frame: shrink in xy by amt, raise by depth *)
      let amt = match args with _ :: VNum a :: _ -> a | _ -> 0.1 in
      let depth = kwnum kwargs "depth" 0. in
      let f = p.sdf in
      VPart { p with sdf = (fun (x,y,z) ->
        let frame = max (f (x,y,z)) (-. (f (x,y,z) +. amt)) in
        if depth > 0. then
          min (f (x,y,z)) (max frame (z -. (0.5 +. depth)))
        else frame) }
  | "wrinkle", _ ->
      let kind = match args with
        | VStr k :: _ -> k
        | _ -> (match kw kwargs "kind" VNone with
                | VStr k -> k | _ -> "fabric") in
      let (damp, dfreq) = match kind with
        | "duvet" | "drape" -> (0.022, 3.2)
        | "curtain" -> (0.045, 7.0)
        | "cushion" -> (0.012, 3.0)
        | "pillow" -> (0.020, 3.0)
        | "leather" | "crease" -> (0.008, 2.5)
        | "fabric" -> (0.010, 4.0)
        | _ -> failwith (pos_str !call_at
                  ^ ": wrinkle kind must be duvet, curtain, cushion, pillow, leather or fabric") in
      let amp = kwnum kwargs "amp" (kwnum kwargs "amount" damp) in
      let freq = kwnum kwargs "freq" dfreq in
      let seed = kwnum kwargs "seed" 1. in
      let subdivs = int_of_float (kwnum kwargs "subdivs" 30.) in
      if not (Float.is_finite (amp +. freq +. seed))
         || amp < 0. || freq <= 0. then
        failwith (pos_str !call_at
                  ^ ": wrinkle needs amp >= 0 and freq > 0");
      (match p.mesh with
       | Some m when m.Mesh.faces <> [] ->
           VPart { p with mesh = Some
                     (wrinkle_mesh m kind amp freq seed subdivs) }
       | _ -> failwith (pos_str !call_at
                  ^ ": wrinkle needs a part"))
  | "deform", _ ->
      let kind = match args with
        | VStr k :: _ -> k
        | _ -> (match kw kwargs "kind" (kw kwargs "mode" VNone) with
                | VStr k -> k | _ -> "") in
      (* upstream deform(kind, axis, angle) positional, and
         deform("lattice", [8 corners]) *)
      let axis = match kw kwargs "axis" VNone with
        | VStr "x" -> 0 | VStr "y" -> 1 | VStr "z" -> 2
        | _ -> (match args with
                | _ :: VStr "x" :: _ -> 0
                | _ :: VStr "y" :: _ -> 1
                | _ -> 2) in
      let angle = match args with
        | _ :: VStr _ :: VNum a :: _ -> a
        | _ -> kwnum kwargs "angle" 45. in
      let factor = match args with
        | _ :: VStr _ :: VNum a :: _ when kind = "taper" -> a
        | _ -> kwnum kwargs "factor" 0.5 in
      let subdivs = int_of_float (kwnum kwargs "subdivs" 0.) in
      (match p.mesh, kind with
       | None, _ -> failwith "deform: needs a part"
       | Some m, ("bend" | "twist" | "taper") ->
           let md = match kind with
             | "bend" -> 0 | "twist" -> 1 | _ -> 2 in
           VPart { p with mesh = Some
                     (deform_mesh m md axis angle factor subdivs [||]) }
       | Some m, "lattice" ->
           let corners = match kw kwargs "corners" VNone with
             | VList pts -> pts
             | _ -> (match args with
                     | _ :: VList pts :: _ -> pts | _ -> []) in
           if List.length corners <> 8 then
             failwith
               "deform: needs a part, and for lattice corners= of 8 points in (x,y,z) bit order";
           let c8 = Array.of_list (List.map
                      (fun (x,y,z) -> Math.v3 x y z) corners) in
           VPart { p with mesh = Some
                     (deform_mesh m 4 2 0. 0. 0 c8) }
       | Some m, "curve" ->
           let path = match kw kwargs "path" VNone with
             | VList pts -> List.map (fun (x,y,z) -> Math.v3 x y z) pts
             | _ -> failwith
                      "deform('curve') path must be [(x, y, z), ...]" in
           VPart { p with mesh = Some
                     (deform_curve_mesh m path axis subdivs) }
       | Some m, "shear" ->
           let dir = match kw kwargs "dir" VNone with
             | VStr d -> d | _ -> if axis = 2 then "x" else "z" in
           let dvec = match dir with
             | "x" -> (1.,0.,0.) | "-x" -> (-1.,0.,0.)
             | "y" -> (0.,1.,0.) | "-y" -> (0.,-1.,0.)
             | "z" -> (0.,0.,1.) | "-z" -> (0.,0.,-1.)
             | _ -> (1.,0.,0.) in
           let k = match kw kwargs "angle" VNone with
             | VNum g when abs_float g < 89. ->
                 tan (g *. Float.pi /. 180.)
             | VNum _ -> nan
             | _ -> factor in
           let dcomp = match axis with
             | 0 -> (let (a,_,_) = dvec in a)
             | 1 -> (let (_,b,_) = dvec in b)
             | _ -> (let (_,_,c) = dvec in c) in
           if abs_float dcomp > 1e-9 || not (Float.is_finite k)
              || (kw kwargs "angle" VNone <> VNone
                  && kw kwargs "factor" VNone <> VNone) then
             failwith
               "deform: shear needs dir= across axis= (x, y, z, -x, -y or -z) and an angle below 89 or a factor, not both";
           let (lo, _) = Mesh.bbox m in
           let l0 = mesh_axis_comp lo axis in
           let (dx,dy,dz) = dvec in
           VPart { p with mesh = Some (mesh_xform m (fun q ->
             let s = k *. (mesh_axis_comp q axis -. l0) in
             Math.v3 (q.Math.x +. dx*.s) (q.Math.y +. dy*.s)
                     (q.Math.z +. dz*.s))) }
       | Some m, "noise" ->
           let amount = kwnum kwargs "amount" 0.2 in
           let scale = kwnum kwargs "scale" 1. in
           let seed = kwnum kwargs "seed" 0. in
           let octaves = max 1 (min 12
                           (int_of_float (kwnum kwargs "octaves" 4.))) in
           if not (Float.is_finite (amount +. scale +. seed))
              || m.Mesh.faces = [] then
             failwith "deform: needs a part and finite numbers";
           VPart { p with mesh = Some
                     (roughen_mesh m amount scale seed octaves subdivs) }
       | Some _, _ ->
           failwith
             "deform: mode must be bend, twist, taper, shear, lattice, curve or noise")
  | ("vcolor" | "tangents" | "decal_anchor") as op, _ ->
      note_warn (op ^ " is left out of this part");
      v
  | "intent", _ -> v
  | "flip", _ ->
      (* upstream 1.4 flip(): Mesh::invert, faces turned over *)
      (match p.mesh with
       | Some m -> VPart { p with uv = None; mesh = Some
                     { m with Mesh.faces =
                         List.map List.rev m.Mesh.faces } }
       | None -> v)
  | "offset", _ ->
      let t = match args with
        | [VNum t] -> t | _ -> kwnum kwargs "t" 0.1 in
      let mesh = match p.mesh with
        | Some m ->
            let (m2, ok) = offset_inward m (-.t) in
            if not ok then
              note_warn
                "offset turned the part inside out; use a smaller offset, or remesh() after it";
            Some m2
        | None -> None in
      VPart { p with mesh; sdf = sd_round t p.sdf }
  | "shell", _ -> shell_op "shell" p args kwargs true
  | ("smooth_add" | "smooth_cut" | "smooth_intersect") as sop, _ ->
      (* upstream blend.rt: smooth_add/cut/intersect(b, r,
         voxel_size=, at=) *)
      let mode = match sop with
        | "smooth_add" -> 0 | "smooth_cut" -> 1 | _ -> 2 in
      let (other, r) = match args with
        | [other; VNum r] -> (other, r)
        | [other] -> (other, kwnum kwargs "r" (kwnum kwargs "k" nan))
        | _ -> failwith (Printf.sprintf
                 "%s: %s: needs another part and a radius"
                 (pos_str !call_at) sop) in
      let voxel = kwnum kwargs "voxel_size" (kwnum kwargs "size" 0.) in
      if not (Float.is_finite r && r > 0.
              && Float.is_finite voxel && voxel >= 0.) then
        failwith (Printf.sprintf
          "%s: %s: needs a radius above 0 and a voxel_size from 0 on"
          (pos_str !call_at) sop);
      let op_part = match other with
        | VPart q -> q
        | _ -> failwith (Printf.sprintf
                 "%s: %s: needs another part"
                 (pos_str !call_at) sop) in
      let at = match kw kwargs "at" VNone with
        | VVec (x, y, z) -> (x, y, z) | _ -> (0., 0., 0.) in
      (match p.mesh, op_part.mesh with
       | Some ma, Some mb0 ->
           let mb = if at = (0., 0., 0.) then mb0
             else { mb0 with Mesh.verts =
                      Array.map (fun q ->
                        Math.add q (let (x,y,z) = at in Math.v3 x y z))
                        mb0.Mesh.verts } in
           if ma.Mesh.faces = [] || mb.Mesh.faces = [] then
             failwith (Printf.sprintf
               "%s: %s: needs two parts" (pos_str !call_at) sop);
           if voxel > 0. then begin
             let (alo, ahi) = Mesh.bbox ma in
             let (lo, hi) =
               if mode = 0 then
                 let (blo, bhi) = Mesh.bbox mb in
                 (Math.vmin alo blo, Math.vmax ahi bhi)
               else (alo, ahi) in
             let long = max (hi.Math.x -. lo.Math.x)
               (max (hi.Math.y -. lo.Math.y) (hi.Math.z -. lo.Math.z)) in
             if voxel < long /. 128. then
               warn_put (Printf.sprintf
                 "line %d: %s: voxel_size is too fine for this part; using %g"
                 (fst !call_at) sop (long /. 128.))
           end;
           (match Blend.blend ma mb mode r voxel with
            | Ok m ->
                if m.Mesh.faces = [] then
                  failwith (Printf.sprintf
                    "%s: %s: nothing is left" (pos_str !call_at) sop)
                else VPart { p with mesh = Some m }
            | Error e -> failwith (Printf.sprintf "%s: %s: %s"
                                     (pos_str !call_at) sop e))
       | _ ->
           (* SDF-only parts: polynomial smooth min/max *)
           let f = p.sdf and g0 = op_part.sdf in
           let g pt = g0 (let (x,y,z) = pt in
                          let (ax,ay,az) = at in
                          (x -. ax, y -. ay, z -. az)) in
           VPart { p with sdf = (fun pt ->
             let a = f pt and b = g pt in
             let (a, b) = match mode with
               | 0 -> (a, b) | 1 -> (-.a, b) | _ -> (-.a, -.b) in
             let h = clamp (0.5 +. 0.5 *. (b -. a) /. r) 0. 1. in
             let d = b *. h +. a *. (1. -. h) -. r *. h *. (1. -. h) in
             if mode = 0 then d else -.d) })
  | "align_z0", _ ->
      let z = match args with
        | [VNum z] -> z | _ -> kwnum kwargs "z" 0. in
      (match p.mesh with
       | Some m ->
           let (lo, _) = Mesh.bbox m in
           let d = z -. lo.Math.z in
           VPart { p with mesh = Some (mesh_align m 2 0 z);
                          sdf = sd_move (0.,0.,d) p.sdf }
       | None -> v)
  | "align", _ ->
      let axis = match args with
        | VStr a :: _ -> a
        | _ -> (match kw kwargs "axis" VNone with
                | VStr a -> a | _ -> "z") in
      let mode = match args with
        | _ :: VStr m :: _ -> m
        | _ -> (match kw kwargs "mode" VNone with
                | VStr m -> m | _ -> "center") in
      let val_ = match args with
        | _ :: _ :: VNum x :: _ -> x
        | _ -> kwnum kwargs "val" 0. in
      let ax = match axis with
        | "x" -> 0 | "y" -> 1 | "z" -> 2
        | _ -> failwith (Printf.sprintf
                 "align: axis must be x, y or z, not '%s'" axis) in
      let md = match mode with
        | "min" -> 0 | "center" -> 1 | "max" -> 2
        | _ -> failwith (Printf.sprintf
                 "align: mode must be min, center, max, not '%s'"
                 mode) in
      (match p.mesh with
       | Some m ->
           let (lo, hi) = Mesh.bbox m in
           let cur = match md with
             | 0 -> mesh_axis_comp lo ax
             | 2 -> mesh_axis_comp hi ax
             | _ -> (mesh_axis_comp lo ax
                     +. mesh_axis_comp hi ax) *. 0.5 in
           let d = val_ -. cur in
           let off = match ax with
             | 0 -> (d,0.,0.) | 1 -> (0.,d,0.) | _ -> (0.,0.,d) in
           VPart { p with mesh = Some (mesh_align m ax md val_);
                          sdf = sd_move off p.sdf }
       | None -> v)
  | "on", [other] ->
      (match p.mesh, (part_of other).mesh with
       | Some m, Some bm ->
           let (_, hi) = Mesh.bbox bm in
           let (lo, _) = Mesh.bbox m in
           let d = hi.Math.z -. lo.Math.z in
           VPart { p with mesh = Some (mesh_align m 2 0 hi.Math.z);
                          sdf = sd_move (0.,0.,d) p.sdf }
       | _ -> v)
  | "fur", _ ->
      (* upstream lang.rt fur(): sets the material coat; the
         mesh is unchanged. num[7] export (1.3.2): about how
         many strands go into files, export=true is 20000.
         Positional slots are length..export in that order. *)
      let names = [| "length"; "density"; "thick"; "lift";
                     "clump"; "curl"; "jitter"; "export" |] in
      let defaults = [| 0.; 1.; 0.; 0.5; 0.5; 0.; 0.4; 0. |] in
      let num = Array.init 8 (fun i ->
        let x = match List.nth_opt args i with
          | Some v -> num v
          | None ->
            if i = 2 then kwnum kwargs "thick"
                            (kwnum kwargs "thickness" 0.)
            else kwnum kwargs names.(i) defaults.(i) in
        let most = if i = 7 then 1e5
                   else if i > 2 then 1.
                   else if i = 1 then 20. else 1e6 in
        if clamp x 0. most <> x then
          failwith (Printf.sprintf
            "%s: fur: argument '%s' must be 0 to %d"
            (pos_str !call_at) names.(i) (int_of_float most));
        x) in
      if num.(7) = 1. then num.(7) <- 20000.;
      (* upstream: lie turned into the part's axes, so strands
         lie as asked in the world the part was made in *)
      let lie = match kw kwargs "lie" VNone with
        | VVec v -> vnorm v | _ -> (0.,0.,-1.) in
      let lie = let (a0, a1, a2) = p.axes in
        (vdot lie a0, vdot lie a1, vdot lie a2) in
      let fcol k = match kw kwargs k VNone with
        | VVec c -> Some (lin_color c)
        | VStr str -> (match hex_color str with
            | Some _ as c -> c
            | None -> failwith (Printf.sprintf
                "%s: fur: argument '%s' must be (r,g,b) or a hex colour"
                (pos_str !call_at) k))
        | VNone -> None
        | _ -> failwith (Printf.sprintf
            "%s: fur: argument '%s' must be (r,g,b) or a hex colour"
            (pos_str !call_at) k) in
      let fur_color = fcol "color" in
      let fur_tip = match fcol "tip" with
        | Some _ as t -> t | None -> fur_color in
      VPart { p with fur = Some { fur_num = num; fur_lie = lie;
                                  fur_color; fur_tip } }
  | "repair", _ ->
      let tol = kwnum kwargs "weld_tol" (kwnum kwargs "tol" 0.) in
      if tol < 0. then
        failwith (pos_str !call_at
                  ^ ": repair: weld_tol must not be below 0");
      let mesh = match p.mesh with
        | Some m -> Some (Mend.repair m tol
                      (kw kwargs "fill" (VNum 1.) <> VNum 0.)
                      (kw kwargs "wind" (VNum 1.) <> VNum 0.))
        | None -> None in
      VPart { p with mesh }
  | "move", [] -> v
  | "move", [VNum x] -> apply_pipe "move" v ([VNum x; VNum 0.; VNum 0.], kwargs)
  | "move", [VNum x; VNum y] ->
      apply_pipe "move" v ([VNum x; VNum y; VNum 0.], kwargs)
  | "move", [VNum x; VNum y; VNum z] ->
      let (ox,oy,oz) = p.tpos in
      let (px,py,pz) = p.pivot in
      VPart { p with tpos = (ox+.x, oy+.y, oz+.z);
                     pivot = (if p.pivot_mode = "" then p.pivot
                              else (px+.x, py+.y, pz+.z));
                     mesh = mesh_move p (x,y,z);
                     sdf = sd_move (x,y,z) p.sdf }
  | "rot", [VNum rx; VNum ry; VNum rz] ->
      (match kw kwargs "origin" VNone with
       | VVec (ox, oy, oz) ->
           let v = apply_pipe "move" v
               ([VNum (-.ox); VNum (-.oy); VNum (-.oz)], []) in
           let v = shape_transform [("rot", VVec (rx,ry,rz))] v in
           apply_pipe "move" v ([VNum ox; VNum oy; VNum oz], [])
       | _ -> shape_transform [("rot", VVec (rx,ry,rz))] v)
  | "fillet", _ -> bevel_part "fillet" p args kwargs
  | _ -> if List.mem op (Lazy.force known_names) then fail_bad_args op
         else fail_unknown op


(* ---------- def-body AST cache ----------
   The fused parse/eval interpreter reparses a def body on every
   call (blade x90k in tree_real). Compile the body once to an
   AST mirroring the fused grammar/semantics exactly (precedence,
   lazy if, comprehension clauses, pipe chains, arg evaluation
   order, scalar-builtin fast path, measurement used-restore);
   evaluation then walks the tree with env lookups only. Any
   construct the compiler does not mirror raises Ast_unsupported
   and the call falls back to the fused path -- never a silent
   semantic change. Cache keyed by token-stream identity +
   body_start, so the lex cache makes GLB frame reruns reuse
   compiled bodies too. *)
type ast =
  | ANum of float | AStr of string | AVar of string
  | ACall of string * (int * int) * string option * ast_arg list
  | APipe of ast * (string * (int * int) * ast_arg list) list
  | ABin of char * ast * ast
  | ACmp of string * ast * ast
  | AAnd of ast * ast | AOr of ast * ast
  | ANeg of ast
  | AIf of ast * ast * ast
  | AIndex of ast * ast
  | ASlice of ast * ast option * ast option
  | ATuple of ast list
  | AList of ast list
  | AComp of ast * ast_clause list
and ast_arg = APos of ast | AKw of string * ast
and ast_clause =
  | AFor of string * string option * ast * bool
  | AIfClause of ast
exception Ast_unsupported
let ast_cache : (tok array * (int, (ast * int) option) Hashtbl.t) option ref =
  ref None
let rec compile_expr ~no_if ~no_pipe : ast =
  let start = !pos in
  let if_pos =
    if no_if then None
    else match Array.unsafe_get !if_scan start with
      | -1 -> None
      | ip when ip >= 0 -> Some ip
      | _ ->
          let depth = ref 0 and i = ref start and found = ref None in
          while !found = None && !toks.(!i) <> Eof
                && not (!depth = 0 && (match !toks.(!i) with
                          | Sym ('\n'|','|')'|']') -> true
                          | Id "for" -> true | _ -> false)) do
            (match !toks.(!i) with
             | Sym ('('|'[') -> incr depth
             | Sym (')'|']') -> decr depth
             | Id "if" when !depth = 0 -> found := Some !i
             | _ -> ());
            incr i
          done;
          Array.unsafe_set !if_scan start
            (match !found with Some ip -> ip | None -> -1);
          !found in
  match if_pos with
  | None -> compile_cmp ~no_pipe
  | Some ip ->
      pos := ip + 1;
      let cond = compile_cmp ~no_pipe in
      (match next () with
       | Id "else" ->
           let alt_start = !pos in
           let depth = ref 0 and i = ref alt_start in
           while !toks.(!i) <> Eof
                 && not (!depth = 0 && (match !toks.(!i) with
                           | Sym ('\n'|','|')'|']') -> true
                           | _ -> false)) do
             (match !toks.(!i) with
              | Sym ('('|'[') -> incr depth
              | Sym (')'|']') -> decr depth
              | _ -> ());
             incr i
           done;
           let end_pos = !i in
           pos := start;
           let then_ = compile_cmp ~no_pipe in
           pos := alt_start;
           let else_ = compile_expr ~no_if:false ~no_pipe in
           pos := end_pos;
           AIf (cond, then_, else_)
       | _ -> raise Ast_unsupported)
and compile_cmp ~no_pipe : ast =
  let v = compile_pipe ~no_pipe in
  match peek () with
  | Id "or" -> ignore (next ());
      AOr (v, compile_cmp ~no_pipe)
  | Id "and" -> ignore (next ());
      AAnd (v, compile_cmp ~no_pipe)
  | _ ->
      let op =
        match peek () with
        | Sym '<' -> ignore (next ());
            if peek () = Sym '=' then (ignore (next ()); Some "<=")
            else Some "<"
        | Sym '>' -> ignore (next ());
            if peek () = Sym '=' then (ignore (next ()); Some ">=")
            else Some ">"
        | Sym '=' -> ignore (next ());
            if peek () = Sym '=' then (ignore (next ()); Some "==")
            else None
        | Sym '!' -> ignore (next ());
            if peek () = Sym '=' then (ignore (next ()); Some "!=")
            else None
        | _ -> None in
      let v = match op with
        | None -> v
        | Some op -> ACmp (op, v, compile_pipe ~no_pipe) in
      (match peek () with
       | Id "or" -> ignore (next ());
           AOr (v, compile_cmp ~no_pipe)
       | Id "and" -> ignore (next ());
           AAnd (v, compile_cmp ~no_pipe)
       | _ -> v)
and compile_pipe ~no_pipe : ast =
  let v = compile_add ~no_pipe in
  if no_pipe then v else
  let rec loop acc =
    match peek () with
    | Sym '|' -> ignore (next ());
        let at = here () in
        (match next () with
         | Id op ->
             let args = if peek () = Sym '(' then compile_args ()
                        else [] in
             loop ((op, at, args) :: acc)
         | _ -> raise Ast_unsupported)
    | _ -> acc in
  (match loop [] with
   | [] -> v
   | ops -> APipe (v, List.rev ops))
and compile_add ~no_pipe : ast =
  let rec loop v =
    match peek () with
    | Sym ('+' as op) | Sym ('-' as op) ->
        ignore (next ()); loop (ABin (op, v, compile_mul ~no_pipe))
    | _ -> v in
  loop (compile_mul ~no_pipe)
and compile_pow ~no_pipe : ast =
  match peek () with
  | Sym '-' -> ignore (next ()); ANeg (compile_pow ~no_pipe)
  | _ ->
      let v = compile_unary ~no_pipe in
      (match peek () with
       | Sym '*' when !pos + 1 < !toks_len
                      && !toks.(!pos + 1) = Sym '*' ->
           ignore (next ()); ignore (next ());
           ABin ('^', v, compile_pow ~no_pipe)
       | _ -> v)
and compile_mul ~no_pipe : ast =
  let rec loop v =
    match peek () with
    | Sym ('*' as op) ->
        ignore (next ()); loop (ABin (op, v, compile_pow ~no_pipe))
    | Sym '/' ->
        ignore (next ());
        (match peek () with
         | Sym '/' -> ignore (next ());
             loop (ABin ('#', v, compile_pow ~no_pipe))
         | _ -> loop (ABin ('/', v, compile_pow ~no_pipe)))
    | Sym ('%' as op) ->
        ignore (next ()); loop (ABin (op, v, compile_pow ~no_pipe))
    | _ -> v in
  loop (compile_pow ~no_pipe)
and compile_unary ~no_pipe : ast =
  match peek () with
  | Sym '-' -> ignore (next ()); ANeg (compile_unary ~no_pipe)
  | _ ->
      let v = compile_primary ~no_pipe in
      let rec loop v =
        match peek () with
        | Sym '[' ->
            ignore (next ());
            (* upstream postfix slice: end defaults 0 / MAX,
               no step *)
            let lo = if peek () = Sym ':' then None
                     else Some (compile_expr ~no_if:false ~no_pipe) in
            (match peek () with
             | Sym ':' ->
                 ignore (next ());
                 let hi = if peek () = Sym ']' then None
                          else Some (compile_expr ~no_if:false
                                       ~no_pipe) in
                 (match peek () with
                  | Sym ']' -> ignore (next ())
                  | _ -> raise Ast_unsupported);
                 loop (ASlice (v, lo, hi))
             | Sym ']' -> ignore (next ());
                 (match lo with
                  | Some idx -> loop (AIndex (v, idx))
                  | None -> raise Ast_unsupported)
             | _ -> raise Ast_unsupported)
        | _ -> v in
      loop v
and compile_args () : ast_arg list =
  (match peek () with
   | Sym '(' -> ignore (next ())
   | _ -> raise Ast_unsupported);
  let acc = ref [] in
  let rec loop () =
    match peek () with
    | Sym ')' -> ignore (next ())
    | Sym ',' -> ignore (next ()); loop ()
    | Id "assert" -> raise Ast_unsupported
    | Id name ->
        let save = !pos in ignore (next ());
        (match peek () with
         | Sym '=' -> ignore (next ());
             acc := AKw (name,
                         compile_expr ~no_if:false ~no_pipe:false)
                    :: !acc
         | _ -> pos := save;
             acc := APos (compile_expr ~no_if:false ~no_pipe:false)
                    :: !acc;
             (match peek () with
              | Sym (',' | ')') -> ()
              | _ -> raise Ast_unsupported));
        loop ()
    | _ -> acc := APos (compile_expr ~no_if:false ~no_pipe:false)
                  :: !acc;
           (match peek () with
            | Sym (',' | ')') -> ()
            | _ -> raise Ast_unsupported);
           loop () in
  loop ();
  List.rev !acc
and compile_primary ~no_pipe : ast =
  match next () with
  | Num x -> ANum x
  | Str s -> AStr s
  | Sym '(' ->
      let a = compile_expr ~no_if:false ~no_pipe:false in
      (match peek () with
       | Sym ',' ->
           let items = ref [a] in
           while peek () = Sym ',' do
             ignore (next ());
             if peek () <> Sym ')' then
               items := compile_expr ~no_if:false ~no_pipe:false
                        :: !items
           done;
           (match peek () with
            | Sym ')' -> ignore (next ())
            | _ -> raise Ast_unsupported);
           ATuple (List.rev !items)
       | Sym ')' -> ignore (next ()); a
       | _ -> raise Ast_unsupported)
  | Sym '[' ->
      if peek () = Sym ']' then (ignore (next ()); AList [])
      else begin
        let expr_start = !pos in
        let for_pos =
          match Array.unsafe_get !comp_scan expr_start with
          | -1 -> None
          | fp when fp >= 0 -> Some fp
          | _ ->
              let depth = ref 0 and i = ref expr_start
              and found = ref (-1) in
              while !found < 0 && !toks.(!i) <> Eof
                    && not (!toks.(!i) = Sym ']' && !depth = 0) do
                (match !toks.(!i) with
                 | Sym ('('|'[') -> incr depth
                 | Sym (')'|']') -> decr depth
                 | Id "for" when !depth = 0 -> found := !i
                 | _ -> ());
                incr i
              done;
              Array.unsafe_set !comp_scan expr_start !found;
              if !found < 0 then None else Some !found in
        match for_pos with
        | Some fp ->
            let expr = compile_expr ~no_if:false ~no_pipe:false in
            if !pos <> fp then raise Ast_unsupported;
            let clauses = ref [] in
            let rec read_clauses () =
              match peek () with
              | Id "for" ->
                  ignore (next ());
                  (match next () with
                   | Id var ->
                       let var2 = match peek () with
                         | Sym ',' -> ignore (next ());
                             (match next () with
                              | Id v -> Some v
                              | _ -> raise Ast_unsupported)
                         | _ -> None in
                       (match next () with
                        | Id "in" ->
                            let iter_start = !pos in
                            let depth = ref 0 in
                            while (match !toks.(!pos) with
                                   | Eof -> false
                                   | Sym ']' when !depth = 0 -> false
                                   | Id ("for"|"if")
                                     when !depth = 0 -> false
                                   | Sym ('('|'[') ->
                                       incr depth; true
                                   | Sym (')'|']') ->
                                       decr depth; true
                                   | _ -> true) do incr pos done;
                            let iter_end = !pos in
                            let pair = !toks.(iter_start) = Sym '(' &&
                              (let depth = ref 0 and commas = ref 0 in
                               for i = iter_start to iter_end - 1 do
                                 match !toks.(i) with
                                 | Sym ('('|'[') -> incr depth
                                 | Sym (')'|']') -> decr depth
                                 | Sym ',' when !depth = 1 ->
                                     incr commas
                                 | _ -> ()
                               done; !commas = 1) in
                            pos := iter_start;
                            let iter =
                              compile_expr ~no_if:true
                                ~no_pipe:false in
                            if !pos <> iter_end then
                              raise Ast_unsupported;
                            clauses := AFor (var, var2, iter, pair)
                                       :: !clauses;
                            read_clauses ()
                        | _ -> raise Ast_unsupported)
                   | _ -> raise Ast_unsupported)
              | Id "if" ->
                  ignore (next ());
                  let cond_start = !pos in
                  let depth = ref 0 in
                  while (match !toks.(!pos) with
                         | Eof -> false
                         | Sym ']' when !depth = 0 -> false
                         | Id ("for"|"if") when !depth = 0 -> false
                         | Sym ('('|'[') -> incr depth; true
                         | Sym (')'|']') -> decr depth; true
                         | _ -> true) do incr pos done;
                  let cond_end = !pos in
                  pos := cond_start;
                  let cond = compile_expr ~no_if:true ~no_pipe:false in
                  if !pos <> cond_end then raise Ast_unsupported;
                  clauses := AIfClause cond :: !clauses;
                  read_clauses ()
              | _ -> () in
            read_clauses ();
            (match peek () with
             | Sym ']' -> ignore (next ())
             | _ -> raise Ast_unsupported);
            AComp (expr, List.rev !clauses)
        | None ->
            let first = compile_expr ~no_if:false ~no_pipe:false in
            let items = ref [first] in
            while peek () = Sym ',' do
              ignore (next ());
              if peek () <> Sym ']' then
                items := compile_expr ~no_if:false ~no_pipe:false
                         :: !items
            done;
            (match peek () with
             | Sym ']' -> ignore (next ())
             | _ -> raise Ast_unsupported);
            AList (List.rev !items)
      end
  | Id name ->
      (match peek () with
       | Sym '(' ->
           let at = !tok_pos.(max 0 (!pos - 1)) in
           let inst_src =
             if (name = "inst" || name = "instance")
                && !pos + 1 < !toks_len then
               (match !toks.(!pos + 1) with
                | Id src ->
                    let i = ref 0 in
                    while !i < String.length src && src.[!i] = '_' do
                      incr i
                    done;
                    if !i < String.length src then
                      Some (String.sub src !i
                              (String.length src - !i))
                    else None
                | _ -> None)
             else None in
           ACall (name, at, inst_src, compile_args ())
       | _ -> AVar name)
  | _ -> raise Ast_unsupported
(* whether an AST's outermost op is an add/cut step: its
   step_part defers when the enclosing op is another step,
   exactly the owed accumulation upstream gets from settling
   only at the outermost call *)
let ast_is_step = function
  | ACall (name, _, _, _) -> is_step_name name
  | APipe (_, ops) ->
      (match List.rev ops with
       | (op, _, _) :: _ -> is_step_name op
       | [] -> false)
  | _ -> false
(* direct-mapped front cache: ast_body runs per user-def call
   (blade/leaf/gust per instance); Hashtbl int hashing was
   measurable. Validated by token-stream identity. *)
let ast_front :
  (tok array * int * (ast * int) option) option array =
  Array.make 256 None
let ast_body body_start : (ast * int) option =
  match Array.unsafe_get ast_front (body_start land 255) with
  | Some (t, bs, a) when t == !toks && bs = body_start -> a
  | _ ->
  let table =
    match !ast_cache with
    | Some (t, table) when t == !toks -> table
    | _ ->
        let table = Hashtbl.create 64 in
        ast_cache := Some (!toks, table);
        table in
  let result =
    match Hashtbl.find_opt table body_start with
    | Some a -> a
    | None ->
        let saved_pos = !pos in
        let compiled =
          try
            pos := body_start;
            let a = compile_expr ~no_if:false ~no_pipe:false in
            (match peek () with
             | Sym '\n' | Eof -> Some (a, !pos)
             | _ -> None)
          with Ast_unsupported -> None in
        pos := saved_pos;
        Hashtbl.replace table body_start compiled;
        compiled in
  Array.unsafe_set ast_front (body_start land 255)
    (Some (!toks, body_start, result));
  result
(* Pure-numeric AST evaluation without value boxing: the
   per-instance arithmetic in comprehensions (blade/leaf/wave
   arguments) allocated a VNum per literal/operator and an
   args list per rand/sin call.  eval_num computes the same
   float operations in the same order for the pure numeric
   subset and raises Not_num for anything else -- before
   evaluating any subexpression that could have a side
   effect beyond note_read (idempotent, order-preserving),
   so the caller's eval_ast fallback re-runs the whole node
   exactly once semantically.  User defs, parts, lists,
   strings and pipe ops are all Not_num. *)
exception Not_num
let spec_of_args spec i op args =
  let slot code a b c =
    spec.(4 * i) <- code; spec.(4 * i + 1) <- a;
    spec.(4 * i + 2) <- b; spec.(4 * i + 3) <- c; true in
  match op, args with
  | "move", ([VNum x; VNum y; VNum z], [])
  | "move", ([VVec (x,y,z)], []) -> slot 0. x y z
  | "scale", ([VNum k], []) -> slot 4. k 0. 0.
  | "scale", ([VVec (a,b,c)], [])
  | "scale", ([VNum a; VNum b; VNum c], []) -> slot 1. a b c
  | "rot", ([VNum deg], []) -> slot 2. deg 0. 0.
  | "rot", ([VNum a; VNum b; VNum c], []) -> slot 3. a b c
  | _ -> false
let args_of_spec spec =
  match spec.(0) with
  | 2. | 4. -> ([VNum spec.(1)], [])
  | _ -> ([VNum spec.(1); VNum spec.(2); VNum spec.(3)], [])
let rec ast_pure_base = function
  | AVar _ -> true
  | AIndex (b, _) -> ast_pure_base b
  | ASlice (b, _, _) -> ast_pure_base b
  | _ -> false
(* Pure-numeric shape: eval_num may run a user def body only
   when its whole shape is pure numeric (no parts, lists,
   strings, pipe ops or side-effecting calls), so a Not_num
   from a runtime value can fall back to eval_ast with no
   duplicated side effect beyond note_read.  Cached per
   body_start, invalidated by any def (funcs_gen). *)
let pure_cache : (tok array * int * int * bool) option array =
  Array.make 256 None
let rec ast_pure_num visiting (a : ast) : bool =
  let pure = ast_pure_num visiting in
  match a with
  | ANum _ | AVar _ -> true
  | ANeg a -> pure a
  | ABin (_, l, r) | ACmp (_, l, r)
  | AAnd (l, r) | AOr (l, r) -> pure l && pure r
  | AIf (c, t, e) -> pure c && pure t && pure e
  | AIndex (base, idx) -> ast_pure_base base && pure idx
  | ASlice (base, lo, hi) -> ast_pure_base base
      && (match lo with Some a -> pure a | None -> true)
      && (match hi with Some a -> pure a | None -> true)
  | ACall (name, _, None, arg_asts) ->
      (match funcs_get name with
       | Some (params, defaults, body_start) ->
           defaults = []
           && List.length params = List.length arg_asts
           && List.for_all (function
                | APos a -> pure a | AKw _ -> false) arg_asts
           && pure_user_body visiting body_start
       | None ->
           (match name, arg_asts with
            | "rand", [APos a] -> pure a
            | "rand", [APos a; AKw ("seed", b)] -> pure a && pure b
            | "rand", [APos a; APos b] -> pure a && pure b
            | ("sin" | "cos" | "tan" | "asin" | "acos" | "atan"
              | "exp" | "log" | "sqrt" | "abs" | "floor" | "ceil"
              | "round" | "radians" | "degrees" | "int"
              | "float"), [APos a] -> pure a
            | ("atan2" | "pow"), [APos a; APos b] ->
                pure a && pure b
            | "clamp", [APos a; APos b; APos c] ->
                pure a && pure b && pure c
            | ("min" | "max"), (_ :: _ as args) ->
                List.for_all (function
                  | APos a -> pure a | AKw _ -> false) args
            | "sum", [APos arg] -> pure_sum_arg visiting arg
            | "len", [APos arg] ->
                (match arg with
                 | AVar _ -> true
                 | AList items | ATuple items ->
                     List.for_all pure items
                 | _ -> false)
            | _ -> false))
  | _ -> false
and pure_sum_arg visiting = function
  | AVar _ -> true
  | AList items -> List.for_all (ast_pure_num visiting) items
  | AComp (expr, clauses) ->
      ast_pure_num visiting expr
      && List.for_all (function
           | AFor (_, None, iter, _) ->
               (match iter with
                | AVar _ -> true
                | ACall ("range", _, None, arg_asts) ->
                    not (funcs_mem "range")
                    && (match arg_asts with
                        | [APos a] -> ast_pure_num visiting a
                        | [APos a; APos b] ->
                            ast_pure_num visiting a
                            && ast_pure_num visiting b
                        | [APos a; APos b; APos c] ->
                            ast_pure_num visiting a
                            && ast_pure_num visiting b
                            && ast_pure_num visiting c
                        | _ -> false)
                | _ -> false)
           | AFor _ -> false
           | AIfClause cond -> ast_pure_num visiting cond)
           clauses
  | _ -> false
and pure_user_body visiting body_start =
  if List.mem body_start visiting then false
  else
    match Array.unsafe_get pure_cache (body_start land 255) with
    | Some (t, bs, g, b)
      when t == !toks && bs = body_start && g = !funcs_gen -> b
    | _ ->
        let b =
          match ast_body body_start with
          | Some (body, _) ->
              ast_pure_num (body_start :: visiting) body
          | None -> false in
        Array.unsafe_set pure_cache (body_start land 255)
          (Some (!toks, body_start, !funcs_gen, b));
        b
let rec eval_num_unary at arg_asts f =
  match arg_asts with
  | [APos a] -> let x = eval_num a in call_at := at; f x
  | _ -> raise Not_num
and eval_num (a : ast) : float =
  match a with
  | ANum x -> x
  | AVar name ->
      note_read name;
      (match env_get name with
       | Some (VNum x) -> x
       | _ -> raise Not_num)
  | ANeg a -> -. eval_num a
  | ABin ('#', l, r) ->
      let x = eval_num l in
      let y = eval_num r in
      if y = 0. then failwith "division by zero"
      else floor (x /. y)
  | ABin (op, l, r) ->
      let x = eval_num l in
      let y = eval_num r in
      (match op with
       | '+' -> x +. y | '-' -> x -. y | '*' -> x *. y
       | '/' -> if y = 0. then failwith "division by zero"
                else x /. y
       | '%' -> if y = 0. then failwith "modulo by zero"
                else mod_float x y
       | '^' -> x ** y
       | _ -> raise Not_num)
  | ACmp (op, l, r) ->
      let x = eval_num l in
      let y = eval_num r in
      if (match op with
          | "<" -> x < y | "<=" -> x <= y | ">" -> x > y
          | ">=" -> x >= y | "==" -> x = y | _ -> x <> y)
      then 1. else 0.
  | AOr (l, r) ->
      (* eval_ast evaluates both sides; so does this *)
      let x = eval_num l in
      let y = eval_num r in
      if x <> 0. || y <> 0. then 1. else 0.
  | AAnd (l, r) ->
      let x = eval_num l in
      let y = eval_num r in
      if x <> 0. && y <> 0. then 1. else 0.
  | AIf (cond, then_, else_) ->
      if eval_num cond <> 0. then eval_num then_
      else eval_num else_
  | AIndex (base, idx) ->
      (* only pure bases (var / index chain): anything else
         is Not_num before it is evaluated *)
      if not (ast_pure_base base) then raise Not_num;
      let v = eval_ast base in
      let i = int_of_float (eval_num idx) in
      let nth l =
        let len = List.length l in
        let j = if i < 0 then len + i else i in
        if j < 0 || j >= len then
          failwith (Printf.sprintf
                      "index %d out of range (length %d)" i len)
        else List.nth l j in
      (match v with
       | VVec (x, y, z) ->
           (match i with
            | 0 -> x | 1 -> y | 2 -> z
            | -3 -> x | -2 -> y | -1 -> z
            | _ -> failwith (Printf.sprintf
                      "index %d out of range (length 3)" i))
       | VList _ -> raise Not_num
       | VItems l ->
           (match nth l with
            | VNum x -> x
            | _ -> raise Not_num)
       | _ -> raise Not_num)
  | ASlice _ -> raise Not_num
  | ACall (name, at, None, arg_asts) ->
      (match funcs_get name with
       | Some (params, defaults, body_start) ->
           (* pure numeric user def (gust/wind/wave): args
              evaluated in order first, then bound, exactly
              as call; Not_num restores the bindings so the
              eval_ast fallback reruns cleanly *)
           if defaults <> []
              || List.length params <> List.length arg_asts
              || List.exists (function AKw _ -> true
                                       | APos _ -> false)
                   arg_asts
           then raise Not_num;
           let body =
             match ast_body body_start with
             | Some (body, _) when pure_user_body [] body_start ->
                 body
             | _ -> raise Not_num in
           (match params, arg_asts with
            | [], [] -> eval_num_user_body body at
            | [p], [APos a] ->
                let x = eval_num a in
                let old = env_get p in
                env_set p (VNum x);
                let r =
                  try eval_num_user_body body at
                  with Not_num ->
                    (match old with
                     | Some v -> env_set p v
                     | None -> env_remove p);
                    raise Not_num in
                (match old with
                 | Some v -> env_set p v
                 | None -> env_remove p);
                r
            | [p1; p2], [APos a; APos b] ->
                let x = eval_num a in
                let y = eval_num b in
                let old1 = env_get p1 in
                env_set p1 (VNum x);
                let old2 = env_get p2 in
                env_set p2 (VNum y);
                let r =
                  try eval_num_user_body body at
                  with Not_num ->
                    (match old2 with
                     | Some v -> env_set p2 v
                     | None -> env_remove p2);
                    (match old1 with
                     | Some v -> env_set p1 v
                     | None -> env_remove p1);
                    raise Not_num in
                (match old2 with
                 | Some v -> env_set p2 v
                 | None -> env_remove p2);
                (match old1 with
                 | Some v -> env_set p1 v
                 | None -> env_remove p1);
                r
            | _ ->
                let vals =
                  Array.make (List.length arg_asts) 0. in
                let vi = ref 0 in
                List.iter (function
                  | APos a ->
                      vals.(!vi) <- eval_num a; incr vi
                  | AKw _ -> raise Not_num) arg_asts;
                let olds = ref [] in
                let rec bind ps i =
                  match ps with
                  | [] -> ()
                  | p :: rest ->
                      olds := (p, env_get p) :: !olds;
                      env_set p (VNum vals.(i));
                      bind rest (i + 1) in
                bind params 0;
                let r =
                  try eval_num_user_body body at
                  with Not_num ->
                    List.iter (fun (p, old) ->
                      match old with
                      | Some v -> env_set p v
                      | None -> env_remove p) !olds;
                    raise Not_num in
                List.iter (fun (p, old) ->
                  match old with
                  | Some v -> env_set p v
                  | None -> env_remove p) !olds;
                r)
       | None ->
      (match name with
       | "rand" ->
           (match arg_asts with
            | [APos a] ->
                let x = eval_num a in
                call_at := at; rand01 x 0.
            | [APos a; AKw ("seed", b)] ->
                let x = eval_num a in
                let seed = eval_num b in
                call_at := at; rand01 x seed
            | [APos a; APos b] ->
                let x = eval_num a in
                let seed = eval_num b in
                call_at := at; rand01 x seed
            | _ -> raise Not_num)
       | "sin" -> eval_num_unary at arg_asts sin
       | "cos" -> eval_num_unary at arg_asts cos
       | "tan" -> eval_num_unary at arg_asts tan
       | "asin" -> eval_num_unary at arg_asts asin
       | "acos" -> eval_num_unary at arg_asts acos
       | "atan" -> eval_num_unary at arg_asts atan
       | "exp" -> eval_num_unary at arg_asts exp
       | "log" -> eval_num_unary at arg_asts log
       | "sqrt" -> eval_num_unary at arg_asts sqrt
       | "abs" -> eval_num_unary at arg_asts abs_float
       | "floor" -> eval_num_unary at arg_asts floor
       | "ceil" -> eval_num_unary at arg_asts ceil
       | "round" -> (match arg_asts with [APos a] -> let x = eval_num a in call_at := at; floor (x +. 0.5) | _ -> raise Not_num)
       | "radians" -> (match arg_asts with [APos a] -> let x = eval_num a in call_at := at; x *. Float.pi /. 180. | _ -> raise Not_num)
       | "degrees" -> (match arg_asts with [APos a] -> let x = eval_num a in call_at := at; x *. 180. /. Float.pi | _ -> raise Not_num)
       | "int" -> (match arg_asts with [APos a] -> let x = eval_num a in call_at := at; float_of_int (int_of_float x) | _ -> raise Not_num)
       | "float" -> (match arg_asts with [APos a] -> let x = eval_num a in call_at := at; x | _ -> raise Not_num)
       | "atan2" | "pow" ->
           (match arg_asts with
            | [APos a; APos b] ->
                let x = eval_num a in
                let y = eval_num b in
                call_at := at;
                if name = "atan2" then atan2 x y else x ** y
            | _ -> raise Not_num)
       | "clamp" ->
           (match arg_asts with
            | [APos a; APos b; APos c] ->
                let x = eval_num a in
                let lo = eval_num b in
                let hi = eval_num c in
                call_at := at; clamp x lo hi
            | _ -> raise Not_num)
       | "min" | "max" ->
           (match arg_asts with
            | [] -> raise Not_num
            | _ ->
                let acc = ref (if name = "min" then infinity
                               else neg_infinity) in
                List.iter (function
                  | APos a ->
                      let x = eval_num a in
                      acc := (if name = "min" then min !acc x
                              else max !acc x)
                  | AKw _ -> raise Not_num) arg_asts;
                call_at := at; !acc)
       | "sum" ->
           (match arg_asts with
            | [APos arg] ->
                let x = eval_sum_arg arg in
                call_at := at; x
            | _ -> raise Not_num)
       | "len" ->
           (match arg_asts with
            | [APos (AVar vname)] ->
                note_read vname;
                let n =
                  match env_get vname with
                  | Some (VItems l) -> List.length l
                  | Some (VList l) -> List.length l
                  | _ -> raise Not_num in
                call_at := at; float_of_int n
            | [APos (AList items)] | [APos (ATuple items)] ->
                List.iter (fun a -> ignore (eval_num a)) items;
                call_at := at;
                float_of_int (List.length items)
            | _ -> raise Not_num)
       | _ -> raise Not_num))
  | _ -> raise Not_num
and eval_num_user_body body at =
  call_at := at;
  incr call_depth;
  let r =
    try eval_num body
    with e -> decr call_depth; raise e in
  decr call_depth;
  r
and eval_sum_arg = function
  | AVar vname ->
      note_read vname;
      (match env_get vname with
       | Some (VItems l) ->
           let acc = ref 0. in
           List.iter (function
             | VNum x -> acc := !acc +. x
             | _ -> raise Not_num) l;
           !acc
       | _ -> raise Not_num)
  | AList items ->
      let acc = ref 0. in
      List.iter (fun a -> acc := !acc +. eval_num a) items;
      !acc
  | AComp (expr, clauses) ->
      let acc = ref 0. in
      eval_sum_clauses acc expr clauses;
      !acc
  | _ -> raise Not_num
and eval_sum_clauses acc expr = function
  | [] -> acc := !acc +. eval_num expr
  | AFor (var, None, iter, pair) :: rest ->
      let old = env_get var in
      let restore () =
        match old with
        | Some v -> env_set var v
        | None -> env_remove var in
      (try
         (match iter with
          | ACall ("range", _, None, arg_asts)
            when not (funcs_mem "range") ->
              (match arg_asts with
               | [APos a] ->
                   let hi = eval_num a in
                   for i = 0 to int_of_float hi - 1 do
                     env_set var (VNum (float_of_int i));
                     eval_sum_clauses acc expr rest
                   done
               | [APos a; APos b] ->
                   let lo = eval_num a in
                   let hi = eval_num b in
                   for i = int_of_float lo
                       to int_of_float hi - 1 do
                     env_set var (VNum (float_of_int i));
                     eval_sum_clauses acc expr rest
                   done
               | [APos a; APos b; APos c] ->
                   let lo = eval_num a in
                   let hi = eval_num b in
                   let step = eval_num c in
                   let x = ref lo in
                   while (step > 0. && !x < hi)
                         || (step < 0. && !x > hi) do
                     env_set var (VNum !x);
                     eval_sum_clauses acc expr rest;
                     x := !x +. step
                   done
               | _ -> raise Not_num)
          | AVar vname ->
              note_read vname;
              (match env_get vname with
               | Some (VItems l) ->
                   List.iter (fun item ->
                     env_set var item;
                     eval_sum_clauses acc expr rest) l
               | Some (VList l) ->
                   List.iter (fun v ->
                     env_set var (VVec v);
                     eval_sum_clauses acc expr rest) l
               | Some (VVec (x, y, _)) when pair ->
                   env_set var (VNum x);
                   eval_sum_clauses acc expr rest;
                   env_set var (VNum y);
                   eval_sum_clauses acc expr rest
               | Some (VVec (x, y, z)) ->
                   env_set var (VNum x);
                   eval_sum_clauses acc expr rest;
                   env_set var (VNum y);
                   eval_sum_clauses acc expr rest;
                   env_set var (VNum z);
                   eval_sum_clauses acc expr rest
               | _ -> raise Not_num)
          | _ -> raise Not_num)
       with Not_num -> restore (); raise Not_num);
      restore ()
  | AFor _ :: _ -> raise Not_num
  | AIfClause cond :: rest ->
      if eval_num cond <> 0.
      then eval_sum_clauses acc expr rest
and eval_spec_op spec i op at arg_asts =
  let slot code a b c =
    spec.(4 * i) <- code; spec.(4 * i + 1) <- a;
    spec.(4 * i + 2) <- b; spec.(4 * i + 3) <- c in
  match op, arg_asts with
  | "move", [APos a; APos b; APos c] ->
      let x = eval_num a in
      let y = eval_num b in
      let z = eval_num c in
      call_at := at; slot 0. x y z
  | "scale", [APos a] ->
      let x = eval_num a in
      call_at := at; slot 4. x 0. 0.
  | "scale", [APos a; APos b; APos c] ->
      let x = eval_num a in
      let y = eval_num b in
      let z = eval_num c in
      call_at := at; slot 1. x y z
  | "rot", [APos a] ->
      let x = eval_num a in
      call_at := at; slot 2. x 0. 0.
  | "rot", [APos a; APos b; APos c] ->
      let x = eval_num a in
      let y = eval_num b in
      let z = eval_num c in
      call_at := at; slot 3. x y z
  | _ -> raise Not_num
and eval_ast_or_num (a : ast) : value =
  try VNum (eval_num a) with Not_num -> eval_ast_slow a
and eval_ast (a : ast) : value =
  match a with
  | ABin _ | ACmp _ | ANeg _ | AAnd _ | AOr _ | AIf _ ->
      eval_ast_or_num a
  | _ -> eval_ast_slow a
and eval_ast_slow (a : ast) : value =
  match a with
  | ANum x -> VNum x
  | AStr s -> VStr s
  | AVar name ->
      note_read name;
      (match env_get name with
       | Some v -> v
       | None -> VStr name)
  | ANeg a ->
      (match eval_ast a with
       | VNum x -> VNum (-.x)
       | VVec (x,y,z) -> VVec (-.x,-.y,-.z)
       | VStr ("x" | "y" | "z" as a) -> VStr ("-" ^ a)
       | _ -> failwith "bad unary -")
  | ABin ('#', l, r) ->
      (match eval_ast l, eval_ast r with
       | VItems li, VPart q ->
           VItems (List.map (fun v -> arith '/' v (VPart q)) li)
       | VPart p, VItems li ->
           VItems (List.map (fun v -> arith '/' (VPart p) v) li)
       | VNum x, VNum y ->
           if y = 0. then failwith "division by zero"
           else VNum (floor (x/.y))
       | _ -> failwith "bad // operands")
  | ABin (op, l, r) ->
      (* numeric fast path: arith's VNum/VNum arm verbatim,
         without the call + wide pattern match per instance *)
      (match eval_ast l, eval_ast r with
       | VNum x, VNum y ->
           VNum (match op with
             | '+' -> x+.y | '-' -> x-.y | '*' -> x*.y
             | '/' -> if y = 0. then failwith "division by zero"
                      else x/.y
             | '%' -> if y = 0. then failwith "modulo by zero"
                      else mod_float x y
             | '^' -> x ** y
             | _ -> failwith "bad operator")
       | a, b -> arith op a b)
  | ACmp (op, l, r) ->
      (match eval_ast l, eval_ast r with
       | VNum a, VNum b ->
           let eq =
             if !assert_approx
             then abs_float (a -. b)
                  <= 1e-9 *. max 1. (max (abs_float a) (abs_float b))
             else a = b in
           VNum (if (match op with
                     | "<" -> a < b | "<=" -> a <= b | ">" -> a > b
                     | ">=" -> a >= b | "==" -> eq | _ -> not eq)
                 then 1. else 0.)
       | VStr a, VStr b ->
           VNum (if (match op with
                     | "==" -> a = b | "!=" -> a <> b | _ -> false)
                 then 1. else 0.)
       | _ -> failwith "bad comparison")
  | AOr (l, r) ->
      let v = eval_ast l in
      let rhs = eval_ast r in
      (match v, rhs with
       | VNum a, VNum b -> VNum (if a <> 0. || b <> 0. then 1. else 0.)
       | _ -> if v <> VNum 0. then v else rhs)
  | AAnd (l, r) ->
      let v = eval_ast l in
      let rhs = eval_ast r in
      (match v, rhs with
       | VNum a, VNum b -> VNum (if a <> 0. && b <> 0. then 1. else 0.)
       | _ -> rhs)
  | AIf (cond, then_, else_) ->
      (match eval_ast cond with
       | VNum x when x <> 0. -> eval_ast then_
       | VNum _ -> eval_ast else_
       | _ -> failwith "if condition not number")
  | AIndex (a, idx) ->
      let v = eval_ast a in
      let i = match eval_ast idx with
        | VNum x -> int_of_float x
        | _ -> failwith "cannot index a list with that" in
      let nth l =
        let len = List.length l in
        let j = if i < 0 then len + i else i in
        if j < 0 || j >= len then
          failwith (Printf.sprintf
                      "index %d out of range (length %d)" i len)
        else List.nth l j in
      (match v with
       | VVec (x,y,z) ->
           VNum (match i with
             | 0 -> x | 1 -> y | 2 -> z
             | -3 -> x | -2 -> y | -1 -> z
             | _ -> failwith (Printf.sprintf
                       "index %d out of range (length 3)" i))
       | VList l -> VVec (nth l)
       | VItems l -> nth l
       | VStr str ->
           let len = String.length str in
           let j = if i < 0 then len + i else i in
           if j < 0 || j >= len then
             failwith (Printf.sprintf
                         "index %d out of range (length %d)" i len)
           else VStr (String.make 1 str.[j])
       | _ -> failwith "cannot index that value")
  | ASlice (a, lo, hi) ->
      let v = eval_ast a in
      let lo_v = match lo with
        | Some e -> num (eval_ast e) | None -> 0. in
      let hi_v = match hi with
        | Some e -> num (eval_ast e) | None -> Float.max_float in
      let slice l =
        let n = float_of_int (List.length l) in
        let clamp_end e =
          let e = if e < 0. then e +. n else e in
          int_of_float (max 0. (min n e)) in
        let i0 = clamp_end lo_v and i1 = clamp_end hi_v in
        List.filteri (fun i _ -> i >= i0 && i < i1) l in
      (match v with
       | VItems l -> VItems (slice l)
       | VList l -> VList (slice l)
       | VVec (x, y, z) ->
           VItems (slice [VNum x; VNum y; VNum z])
       | _ -> failwith "cannot index that value")
  | ATuple [a; b] ->
      (match eval_ast_or_num a, eval_ast_or_num b with
       | VNum x, VNum y -> VVec (x, y, 0.)
       | va, vb -> VItems [va; vb])
  | ATuple [a; b; c] ->
      let va = eval_ast_or_num a in
      let vb = eval_ast_or_num b in
      (match va, vb, eval_ast_or_num c with
       | VNum x, VNum y, VNum z -> VVec (x, y, z)
       | va, vb, vc -> VItems [va; vb; vc])
  | ATuple items ->
      (match List.map eval_ast_or_num items with
       | [VNum x; VNum y] -> VVec (x, y, 0.)
       | [VNum x; VNum y; VNum z] -> VVec (x, y, z)
       | l -> VItems l)
  | AList items ->
      (match List.map eval_ast_or_num items with
       | l when List.for_all
                  (function VVec _ -> true | _ -> false) l ->
           VList (List.map vec_of l)
       | l -> VItems l)
  | AComp (expr, clauses) ->
      let results = ref [] in
      let all_vec = ref true in
      let rec run = function
        | [] ->
            let v = eval_ast_or_num expr in
            (match v with VVec _ -> () | _ -> all_vec := false);
            results := v :: !results
        | AFor (var, var2, iter, pair) :: rest ->
            let old = env_get var in
            let bind item =
              (match var2, item with
               | Some v2, VItems [a;b] ->
                   env_set var a; env_set v2 b
               | Some v2, VVec (x,y,_) ->
                   env_set var (VNum x); env_set v2 (VNum y)
               | _ -> env_set var item);
              run rest in
            (* range(...) iterators loop directly: building the
               VItems list first cost a cons+VNum per instance
               (grass: 90k).  Same bounds/step semantics as
               call "range"; a user def named range shadows. *)
            (match iter with
             | ACall ("range", _, None, arg_asts)
               when var2 = None && not (funcs_mem "range") ->
                 let nums = List.map (function
                   | APos a -> Some (num (eval_ast a))
                   | AKw _ -> None) arg_asts in
                 (match nums with
                  | [Some hi] ->
                      for i = 0 to int_of_float hi - 1 do
                        env_set var (VNum (float_of_int i));
                        run rest
                      done
                  | [Some lo; Some hi] ->
                      for i = int_of_float lo
                          to int_of_float hi - 1 do
                        env_set var (VNum (float_of_int i));
                        run rest
                      done
                  | [Some lo; Some hi; Some step] ->
                      let x = ref lo in
                      while (step > 0. && !x < hi)
                            || (step < 0. && !x > hi) do
                        env_set var (VNum !x);
                        run rest;
                        x := !x +. step
                      done
                  | _ ->
                      let iter_v = eval_ast iter in
                      (match iter_v with
                       | VItems l -> List.iter bind l
                       | _ -> failwith "not iterable"))
             | _ ->
                 let iter_v = eval_ast iter in
                 let items = match iter_v with
                   | VItems l -> l
                   | VList l -> List.map (fun v -> VVec v) l
                   | VVec (x,y,_) when pair -> [VNum x; VNum y]
                   | VVec (x,y,z) -> [VNum x; VNum y; VNum z]
                   | _ -> failwith "not iterable" in
                 List.iter bind items);
            (match old with
             | Some v -> env_set var v
             | None -> env_remove var)
        | AIfClause cond :: rest ->
            (match eval_ast cond with
             | VNum x when x <> 0. -> run rest
             | VNum _ -> ()
             | _ -> failwith "if condition not number") in
      run clauses;
      (match List.rev !results with
       | l when !all_vec -> VList (List.map vec_of l)
       | l -> VItems l)
  | ACall (name, at, inst_src, arg_asts) ->
      let used_before = scene.used in
      if is_step_name name then
        (match arg_asts with
         | APos base :: _ when ast_is_step base ->
             chain_more := true
         | _ -> ());
      (match (try Some (eval_num a) with Not_num -> None) with
       | Some x -> VNum x
       | None ->
      let args = eval_ast_args arg_asts in
      let args = match inst_src, args with
        | Some src, (pos_args, kw_args) ->
            (pos_args, kw_args @ [("_n", VStr src)])
        | None, a -> a in
      if is_measurement name
      then begin scene.used <- used_before; sync_name_sets () end;
      call_at := at;
      if funcs_mem name then
        (* validate_args is identity for user defs; only alias
           names remap first, keep those on the general path *)
        call name (match name with
          | "cube" | "cylinder" | "uvsphere" | "tube_cyl"
          | "lathe" | "prism" | "ngon" | "text" | "translate"
          | "rotate" | "chamfer" | "hollow" | "subdivide"
          | "union" | "subtract" | "difference" | "material"
          | "instance" | "remove" | "unit" | "lamp" | "sky"
          | "settings" -> validate_args ~pipe:false name args
          | _ -> args)
      else (match name, args with
        | "rand", ([VNum a], []) -> VNum (rand01 a 0.)
        | "rand", ([VNum a], [("seed", VNum seed)]) ->
            VNum (rand01 a seed)
        | "rand", ([VNum a; VNum b], []) -> VNum (rand01 a b)
        | "sin", ([VNum a], []) -> VNum (sin a)
        | "cos", ([VNum a], []) -> VNum (cos a)
        | "tan", ([VNum a], []) -> VNum (tan a)
        | "asin", ([VNum a], []) -> VNum (asin a)
        | "acos", ([VNum a], []) -> VNum (acos a)
        | "atan", ([VNum a], []) -> VNum (atan a)
        | "exp", ([VNum a], []) -> VNum (exp a)
        | "log", ([VNum a], []) -> VNum (log a)
        | "sqrt", ([VNum a], []) -> VNum (sqrt a)
        | "abs", ([VNum a], []) -> VNum (abs_float a)
        | "floor", ([VNum a], []) -> VNum (floor a)
        | "ceil", ([VNum a], []) -> VNum (ceil a)
        | "round", ([VNum a], []) -> VNum (floor (a +. 0.5))
        | "radians", ([VNum a], []) -> VNum (a *. Float.pi /. 180.)
        | "degrees", ([VNum a], []) -> VNum (a *. 180. /. Float.pi)
        | "atan2", ([VNum a; VNum b], []) -> VNum (atan2 a b)
        | "pow", ([VNum a; VNum b], []) -> VNum (a ** b)
        | "clamp", ([VNum a; VNum lo; VNum hi], []) ->
            VNum (clamp a lo hi)
        | _ -> call name (validate_args ~pipe:false name args)))
  | APipe (base, ops) ->
      if ast_is_step base
         && (match ops with
             | (op, _, _) :: _ -> is_step_name op | [] -> false)
      then chain_more := true;
      let v = eval_ast base in
      let rec go v = function
        | [] -> v
        | (op, at, arg_asts) :: rest ->
            let validate op args = match op, args with
              | ("move" | "rot"), ([VNum _; VNum _; VNum _], [])
              | "move", ([VVec _], [])
              | "rot", ([VNum _], [])
              | "scale", ([VNum _], [])
              | "scale", ([VVec _], [])
              | "scale", ([VNum _; VNum _; VNum _], []) -> args
              | _ -> validate_args ~pipe:true op args in
            (* numeric transform chain straight into a spec
               array; Not_num on the first op (before any
               side-effecting subexpression) falls back to
               the args-list path below unchanged *)
            let spec_result =
              match v with
              | VPart p0
                when (op = "move" || op = "rot" || op = "scale")
                     && not (funcs_mem op) ->
                  (try
                     let cap = ref 1 in
                     let rec count = function
                       | (op2, _, _) :: rest2
                         when (op2 = "move" || op2 = "rot"
                               || op2 = "scale")
                              && not (funcs_mem op2) ->
                           incr cap; count rest2
                       | _ -> () in
                     count rest;
                     let spec = Array.make (4 * !cap) 0. in
                     eval_spec_op spec 0 op at arg_asts;
                     let n = ref 1 in
                     let rec collect = function
                       | (op2, at2, arg2_asts) :: rest2
                         when (op2 = "move" || op2 = "rot"
                               || op2 = "scale")
                              && not (funcs_mem op2) ->
                           (try
                              eval_spec_op spec !n op2 at2
                                arg2_asts;
                              incr n; collect rest2
                            with Not_num ->
                              let args2 =
                                eval_ast_args arg2_asts in
                              call_at := at2;
                              let args2 = validate op2 args2 in
                              if spec_of_args spec !n op2 args2
                              then (incr n; collect rest2)
                              else (Some (op2, args2), rest2))
                       | rest2 -> (None, rest2) in
                     let (pending, rest') = collect rest in
                     let v' =
                       if !n >= 2
                       then apply_fused_spec p0 spec !n
                       else apply_pipe op v (args_of_spec spec) in
                     Some (v', pending, rest')
                   with Not_num -> None)
              | _ -> None in
            (match spec_result with
             | Some (v', pending, rest') ->
                 (match pending with
                  | Some (op2, args2) ->
                      chain_more :=
                        (match rest' with
                         | (op3, _, _) :: _ -> is_step_name op3
                         | [] -> false);
                      go (apply_pipe op2 v' args2) rest'
                  | None -> go v' rest')
             | None ->
            let args = eval_ast_args arg_asts in
            call_at := at;
            let args = validate op args in
            (match v with
             | VPart p0 when fuseable_args op args
                             && not (funcs_mem op) ->
                 let chain = ref [(op, args)] in
                 let rec collect = function
                   | (op2, at2, arg2_asts) :: rest2
                     when (op2 = "move" || op2 = "rot"
                           || op2 = "scale")
                          && not (funcs_mem op2) ->
                       let args2 = eval_ast_args arg2_asts in
                       call_at := at2;
                       let args2 = validate op2 args2 in
                       if fuseable_args op2 args2 then begin
                         chain := (op2, args2) :: !chain;
                         collect rest2
                       end else (Some (op2, args2), rest2)
                   | rest2 -> (None, rest2) in
                 let (pending, rest) = collect rest in
                 let chain = List.rev !chain in
                 let v = if List.length chain >= 2
                         then apply_fused_transforms p0 chain
                         else apply_pipe op v args in
                 (match pending with
                  | Some (op2, args2) ->
                      chain_more :=
                        (match rest with
                         | (op3, _, _) :: _ -> is_step_name op3
                         | [] -> false);
                      go (apply_pipe op2 v args2) rest
                  | None -> go v rest)
             | _ ->
                 chain_more :=
                   (match rest with
                    | (op2, _, _) :: _ -> is_step_name op2
                    | [] -> false);
                 go (apply_pipe op v args) rest)) in
      go v ops
and eval_ast_args arg_asts =
  match arg_asts with
  | [] -> ([], [])
  | [APos a] -> ([eval_ast_or_num a], [])
  | [APos a; APos b] ->
      let va = eval_ast_or_num a in ([va; eval_ast_or_num b], [])
  | [APos a; APos b; APos c] ->
      let va = eval_ast_or_num a in
      let vb = eval_ast_or_num b in ([va; vb; eval_ast_or_num c], [])
  | [APos a; AKw (k, b)] ->
      let va = eval_ast_or_num a in ([va], [(k, eval_ast_or_num b)])
  | _ ->
      let pos_args = ref [] and kw_args = ref [] in
      List.iter (function
        | APos a -> pos_args := eval_ast_or_num a :: !pos_args
        | AKw (name, a) ->
            kw_args := (name, eval_ast_or_num a) :: !kw_args)
        arg_asts;
      (List.rev !pos_args, List.rev !kw_args)
let () =
  ast_eval_hook := (fun _name body_start ->
    match ast_body body_start with
    | Some (a, _) -> Some (eval_ast a)
    | None -> None)


(* upstream lang.rt kept/eval_kept: on frame reruns an
   assignment whose inputs are unchanged reuses its value
   instead of rebuilding the part. Key = script digest +
   statement position; fingerprint = env values of the
   identifiers the RHS reads (parts/rigs by identity,
   numbers/strings/vectors by value, lists recursively).
   Side-effecting calls and warning/log-producing RHS are
   never cached. *)
let kept_cache :
  (string, value * (string * value) list) Hashtbl.t =
  Hashtbl.create 64
let kept_script = ref ""
(* Assignment stamps the default smooth angle by copying the
   part; on GLB frame reruns the kept-cache value is the same
   record each frame, but the copy broke identity, so every
   downstream fingerprint (both(_boot)) missed and bind()
   templates never hit (heat-diffusion weights per frame).
   Memoise the copy by (part identity, default angle). *)
let smooth_copy_cache : (part * float * part) list ref = ref []
let smooth_copy p =
  if p.smooth_angle <> 0. then p
  else
    let d = scene.default_smooth in
    match List.find_opt (fun (p0, d0, _) -> p0 == p && d0 = d)
            !smooth_copy_cache with
    | Some (_, _, q) -> q
    | None ->
        let q = { p with smooth_angle = d } in
        smooth_copy_cache :=
          (p, d, q) :: (if List.length !smooth_copy_cache >= 256
                        then [] else !smooth_copy_cache);
        q
(* Statement-analysis memo for kept caching: ids / cacheable /
   pipe segments / cumulative ids are pure functions of the
   token stream + statement start, but were rescanned (with
   func_safe body scans) on every GLB frame rerun. *)
let stmt_memo :
  (tok array * (int, string list) Hashtbl.t
   * (int, bool) Hashtbl.t
   * (int, (int * int) list option) Hashtbl.t
   * (int, string list) Hashtbl.t
   * (int, bool) Hashtbl.t
   * (int, string) Hashtbl.t) option ref = ref None
let stmt_tables () =
  match !stmt_memo with
  | Some (t, a, b, c, d, e, f) when t == !toks -> (a, b, c, d, e, f)
  | _ ->
      let tables = (Hashtbl.create 64, Hashtbl.create 64,
                    Hashtbl.create 64, Hashtbl.create 64,
                    Hashtbl.create 64, Hashtbl.create 64) in
      let (a, b, c, d, e, f) = tables in
      stmt_memo := Some (!toks, a, b, c, d, e, f);
      tables
let rec kept_eq a b =
  match a, b with
  | VNum x, VNum y -> x = y
  | VStr x, VStr y -> x = y
  | VVec (x1,y1,z1), VVec (x2,y2,z2) -> x1=x2 && y1=y2 && z1=z2
  | VPart x, VPart y -> x == y
  | VRig x, VRig y -> x == y
  | VList l1, VList l2 -> l1 = l2
  | VItems l1, VItems l2 ->
      List.length l1 = List.length l2
      && List.for_all2 kept_eq l1 l2
  | VNone, VNone -> true
  | _ -> false

(* upstream waits() (lang.rt:2382-2405) on the token stream:
   whether the add/cut giving [name] can wait for more steps.
   The RHS must be a step (pipe chain ending in add/cut, or a
   step call), no user def body may read [name], and the next
   statement touching [name] must be an assignment of a step
   chain on [name] whose tools do not read it; intervening
   assignments that do not read [name] are skipped, any other
   statement stops the scan.  reads() is token-level: a name
   read is an Id of that name (not a keyword-argument name or
   a field), and a string containing it counts, as upstream
   reads() counts Str. *)
let waits_memo :
  (tok array * (int, string * bool) Hashtbl.t) option ref =
  ref None
(* defs executed in this run_script, in order: upstream
   waits() sees only those, not defs left in the table by an
   earlier script or frame *)
let defs_this_run : string list ref = ref []
let stmt_waits name start =
  let memo = match !waits_memo with
    | Some (t, tbl) when t == !toks -> tbl
    | _ -> let tbl = Hashtbl.create 64 in
           waits_memo := Some (!toks, tbl); tbl in
  match Hashtbl.find_opt memo start with
  | Some (n, w) when n = name -> w
  | _ ->
  let len = Array.length !toks in
  let eff i = if i < len then !peek_jump.(i) else i in
  let tok i = if i < len then !toks.(eff i) else Eof in
  let stmt_end s =
    let depth = ref 0 and i = ref s in
    while (match !toks.(!i) with
           | Eof -> false
           | Sym '\n' when !depth = 0 && !peek_jump.(!i) = !i ->
               false
           | Sym ('(' | '[') -> incr depth; true
           | Sym (')' | ']') -> decr depth; true
           | _ -> true) do incr i done;
    !i in
  let reads_range s e =
    let found = ref false and i = ref s in
    while not !found && !i < e do
      (match !toks.(!i) with
       | Id n when n = name ->
           let prev = if !i > s then tok (!i - 1) else Eof in
           let next = tok (!i + 1) in
           let next2 = tok (eff (!i + 1) + 1) in
           if prev <> Sym '.'
              && not (next = Sym '=' && next2 <> Sym '=')
           then found := true
       | Str x when str_contains x name -> found := true
       | _ -> ());
      incr i
    done;
    !found in
  let matching s =
    let depth = ref 0 and i = ref s and r = ref (-1) in
    while !r < 0 && !i < len do
      (match !toks.(!i) with
       | Sym ('(' | '[') -> incr depth
       | Sym (')' | ']') ->
           decr depth; if !depth = 0 then r := !i
       | Eof -> r := !i
       | _ -> ());
      incr i
    done;
    !r in
  (* top-level split points of [s,e) at Sym c *)
  let splits s e c =
    let depth = ref 0 and out = ref [] in
    for i = s to e - 1 do
      match !toks.(i) with
      | Sym ('(' | '[') -> incr depth
      | Sym (')' | ']') -> decr depth
      | Sym c' when c' = c && !depth = 0 -> out := i :: !out
      | _ -> ()
    done;
    List.rev !out in
  (* (base range, tool range) if [s,e) is a step, else None *)
  let rec step_base s e =
    let s = eff s in
    if s < e && !toks.(s) = Sym '(' && matching s = e - 1
    then step_base (s + 1) (e - 1)
    else match splits s e '|' with
    | [] ->
        (match tok s, tok (s + 1) with
         | Id n, Sym '(' when is_step_name n
                              && matching (eff (s + 1)) = e - 1 ->
             let inner_s = eff (s + 1) + 1 in
             (match splits inner_s (e - 1) ',' with
              | [] -> Some ((inner_s, e - 1), (e - 1, e - 1))
              | c :: _ -> Some ((inner_s, c), (c + 1, e - 1)))
         | _ -> None)
    | pipes ->
        let p = List.hd (List.rev pipes) in
        (match tok (p + 1) with
         | Id n when is_step_name n -> Some ((s, p), (p + 1, e))
         | _ -> None) in
  let rhs_end = stmt_end start in
  let w =
    if step_base start rhs_end = None then false
    else if List.exists (fun fname ->
               match funcs_get fname with
               | Some (_, _, body) ->
                   reads_range body (stmt_end body)
               | None -> false) !defs_this_run then false
    else begin
      let rec scan i =
        let i = ref i in
        while !i < len && !toks.(!i) = Sym '\n' do incr i done;
        match tok !i, tok (!i + 1), tok (eff (!i + 1) + 1) with
        | Id n, Sym '=', next when next <> Sym '=' ->
            let s = eff (!i + 1) + 1 in
            let e = stmt_end s in
            if n = name then begin
              let rec chain s e some =
                match step_base s e with
                | Some ((bs, be), (ts, te)) ->
                    if reads_range ts te then false
                    else chain bs be true
                | None ->
                    let rest = ref [] in
                    for i = s to e - 1 do
                      if !toks.(i) <> Sym '\n'
                      then rest := !toks.(i) :: !rest
                    done;
                    some && !rest = [Id name] in
              chain s e false
            end else if reads_range s e then false
            else scan e
        | _ -> false in
      scan rhs_end
    end in
  Hashtbl.replace memo start (name, w);
  w

(* Token-stream (AST) cache: GLB/animation sampling reruns the
   same script per frame; lexing and the scan memo tables are
   pure functions of the script text, so keep the last stream
   and restore it instead of re-lexing. *)
let lex_cache :
  (string * tok array * (int * int) array * int array
   * int array * int array) option ref = ref None
let run_script s =
  let digest = Digest.string s in
  kept_script := digest;
  (* a fresh script has no current line yet: the depth scan
     below can fail before the statement loop sets cur_line,
     and eval_script prefixes failures with it -- left over
     from the previous batch script it prefixed 54/55's
     "expression too deep" with that script's last line *)
  cur_line := 0; call_at := (0, 0);
  (match !lex_cache with
   | Some (d, t, tp, pj, isc, csc) when d = digest ->
       toks := t; tok_pos := tp; peek_jump := pj;
       if_scan := isc; comp_scan := csc;
       toks_len := Array.length t
   | _ ->
       toks := lex s;
       lex_cache := Some (digest, !toks, !tok_pos, !peek_jump,
                          !if_scan, !comp_scan));
  (* upstream: an expression nested or chained too deep is
     an error, not a stack overflow *)
  let depth = ref 0 and chain = ref 0 in
  Array.iter (function
    | Sym ('(' | '[') ->
        incr depth;
        if !depth > 200 then
          failwith "expression too deep: brackets nested over 200"
    | Sym (')' | ']') -> decr depth
    | Sym '\n' when !depth = 0 -> chain := 0
    | Sym ('+' | '-') when !depth = 0 ->
        incr chain;
        if !chain > 500 then
          failwith "expression too deep: over 500 terms chained"
    | _ -> ()) !toks;
  pos := 0; done_stmts := []; defs_this_run := [];
  let guard = ref 0 in
  let trailing () =
    match peek () with
    | Sym '\n' | Eof -> ()
    | t -> failwith (Printf.sprintf "%s: unexpected %s%s%s"
                       (pos_str (here ())) (tok_text t)
                       (explain_suffix ()) (dot_hint t)) in
  while (while !toks.(!pos) = Sym '\n' do incr pos done; peek ()) <> Eof do
    incr guard;
    if !guard > 100000 then failwith "statement loop";
    cur_line := fst (here ());
    match peek () with
    | Id ("for" | "if" | "while" | "import" | "from" | "return") ->
        ignore (next ());
        let t = peek () in
        failwith (Printf.sprintf "%s: unexpected %s%s"
                    (pos_str (here ())) (tok_text t) (explain_suffix ()))
    | Id "def" ->
        let def_line = !cur_line in
        ignore (next ());
        (match next () with
         | Id fname ->
             expect_sym '(';
             let params = ref [] and defaults = ref [] in
             let rec read_params () =
               match peek () with
               | Sym ')' -> ignore (next ())
               | Sym ',' -> ignore (next ()); read_params ()
               | Id p -> ignore (next ()); params := p :: !params;
                   (match peek () with
                    | Sym '=' -> ignore (next ());
                        let st = !pos in
                        let depth = ref 0 in
                        while (match !toks.(!pos) with
                               | Eof -> false
                               | Sym ',' when !depth = 0 -> false
                               | Sym ')' when !depth = 0 -> false
                               | Sym ('('|'[') -> incr depth; true
                               | Sym (')'|']') -> decr depth; true
                               | _ -> true) do incr pos done;
                        defaults := (p, st, !pos) :: !defaults
                    | _ -> ());
                   (match peek () with
                    | Sym (',' | ')') -> read_params ()
                    | t -> failwith (Printf.sprintf
                              "line %d: bad parameter %s%s"
                              def_line (tok_text t) (explain_suffix ())))
               | t -> failwith (Printf.sprintf
                          "line %d: bad parameter %s%s"
                          def_line (tok_text t) (explain_suffix ()))
             in
             read_params ();
             (match peek () with
              | Sym ':' ->
                  failwith (Printf.sprintf
                    "line %d: unexpected ':'; there are no blocks or imports: use [f(i) for i in range(n)], a if c else b, def f(x) = expr"
                    def_line)
              | _ -> expect_sym '=');
             let body_start = !pos in
             let depth = ref 0 in
             while (match !toks.(!pos) with
                    | Eof -> false
                    | Sym '\n' when !depth = 0 -> false
                    | Sym ('('|'[') -> incr depth; true
                    | Sym (')'|']') -> decr depth; true
                    | _ -> true) do incr pos done;
             defs_this_run := fname :: !defs_this_run;
             funcs_set fname
               (List.rev !params, !defaults, body_start)
         | t -> failwith (Printf.sprintf
                    "line %d: expected a name after def, found %s%s"
                    def_line (tok_text t) (explain_suffix ())))
    | Id "assert" ->
        let at = here () in
        ignore (next ());
        let start = !pos in
        assert_approx := true;
        let cond = (try parse_expr ()
                    with e -> assert_approx := false; raise e) in
        assert_approx := false;
        let slice = Array.sub !toks start (!pos - start) in
        let slice =
          if Array.length slice >= 2 && slice.(0) = Sym '('
             && slice.(Array.length slice - 1) = Sym ')' then
            Array.sub slice 1 (Array.length slice - 2)
          else slice in
        let render_toks a =
          let b = Buffer.create 32 in
          let prev = ref "" in
          Array.iter (fun t ->
            let txt = match t with
              | Num _ -> tok_text t
              | Str x -> "\"" ^ x ^ "\""
              | Id x -> x
              | Sym c -> String.make 1 c
              | Eof -> "" in
            let tight = txt = "(" || txt = ")" || txt = ","
                        || txt = "]" || txt = "."
                        || !prev = "(" || !prev = "[" || !prev = "."
                        || (!prev = "=" && txt = "=")
                        || (!prev = "!" && txt = "=")
                        || (!prev = "<" && txt = "=")
                        || (!prev = ">" && txt = "=")
                        || Buffer.length b = 0 in
            if not tight then Buffer.add_char b ' ';
            Buffer.add_string b txt;
            prev := txt) a;
          Buffer.contents b in
        let has_cmp =
          let found = ref false in
          Array.iteri (fun i t ->
            match t with
            | Sym ('<' | '>') -> found := true
            | Sym ('=' | '!') when i + 1 < Array.length slice
                                   && slice.(i + 1) = Sym '=' ->
                found := true
            | _ -> ()) slice;
          !found in
        let claim = render_toks slice in
        let claim = if has_cmp then claim else claim ^ " != 0" in
        let claim =
          (* upstream prints the values that were compared:
             assert volume(a) > 2 says (1 > 2 is false) *)
          let n = Array.length slice in
          let depth = ref 0 and at_cmp = ref (-1) in
          let op_len = ref 1 in
          for i = 0 to n - 1 do
            match slice.(i) with
            | Sym ('(' | '[') -> incr depth
            | Sym (')' | ']') -> decr depth
            | Sym ('<' | '>') when !depth = 0 && !at_cmp < 0 ->
                at_cmp := i;
                if i + 1 < n && slice.(i+1) = Sym '=' then
                  op_len := 2
            | Sym ('=' | '!') when !depth = 0 && !at_cmp < 0
                                   && i + 1 < n
                                   && slice.(i+1) = Sym '=' ->
                at_cmp := i; op_len := 2
            | _ -> ()
          done;
          if !at_cmp <= 0 then claim
          else begin
            let base =
              if Array.length (Array.sub !toks start
                                 (!pos - start)) > n
              then start + 1 else start in
            let saved = !pos in
            let eval_range lo hi =
              pos := lo;
              let v = parse_pipe_expr () in
              if !pos <> hi then failwith "assert claim";
              v in
            let fmt = function
              | VNum x -> Num.f64_to_string x
              | VStr x -> "\"" ^ x ^ "\""
              | _ -> failwith "assert claim" in
            (try
               let lv = eval_range base (base + !at_cmp) in
               let rv = eval_range (base + !at_cmp + !op_len)
                          (base + n) in
               pos := saved;
               fmt lv ^ " "
               ^ render_toks (Array.sub slice !at_cmp !op_len)
               ^ " " ^ fmt rv
             with _ -> pos := saved; claim)
          end in
        let msg = match peek () with
          | Sym ',' -> ignore (next ());
              (match parse_expr () with VStr m -> m | _ -> "it does not hold")
          | _ -> "it does not hold" in
        (match cond with
         | VNum x when x <> 0. -> ()
         | VNum _ ->
             failwith (Printf.sprintf "%s: assert: %s (%s is false)"
                         (pos_str at) msg claim)
         | v ->
             let tn = match v with
               | VStr _ -> "string" | VVec _ | VList _ | VItems _ -> "list"
               | VPart _ -> "mesh" | VNum _ -> "number"
               | VNone -> "none" in
             failwith (Printf.sprintf
                         "cannot apply '!=' to a %s and a number" tn));
        trailing ()
    | Id name ->
        let save = !pos in ignore (next ());
        (match peek () with
         | Sym ',' ->
             failwith (Printf.sprintf
               "%s: unexpected ','; write them as two lines, one name per line"
               (pos_str (here ())))
         | Sym '=' -> ignore (next ());
             (* lang.rt run(): an assignment is in done for
                jiggle() to rerun, unless it made a part *)
             done_stmts := !done_stmts @ [(name, !pos)];
             let waits_flag = ref false in
             let rhs_single = ref None in
             let v =
               let start = !pos in
               let depth = ref 0 and e = ref start in
               while (match !toks.(!e) with
                      | Eof -> false
                      | Sym '\n' when !depth = 0 -> false
                      | Sym ('('|'[') -> incr depth; true
                      | Sym (')'|']') -> decr depth; true
                      | _ -> true) do incr e done;
               (* upstream waits(): a lone step whose next
                  touching statement is another step on this
                  part carries its owed steps over *)
               (if !e - start = 1 then
                  match !toks.(start) with
                  | Id w -> rhs_single := Some w | _ -> ());
               waits_flag := stmt_waits name start;
               stmt_more := !waits_flag;
               let (ids_tbl, cacheable_tbl, segments_tbl,
                    cum_ids_tbl, seg_cacheable_tbl,
                    seg_key_tbl) = stmt_tables () in
               let ids = ref (match Hashtbl.find_opt ids_tbl start with
                 | Some ids -> ids
                 | None ->
                     let ids = ref [] in
                     for i = start to !e - 1 do
                       match !toks.(i) with
                       | Id n when not (List.mem n !ids) ->
                           ids := n :: !ids
                       | _ -> ()
                     done;
                     Hashtbl.replace ids_tbl start !ids;
                     !ids) in
               let side = ["light";"camera";"render";"world";"skybox";
                 "ground";"sun";"photo";"fog";"snow";"rain";
                 "wind";"inst";"instance";"group";"del";
                 "remove";"clips";"jiggle";"print";"assert";
                 "load";"import";"texture";"hdri";
                 "rand";"time";"frame";"fps";"clip";"cycle";
                 "pose";"reach";"drop"] in
               let rec func_safe depth name idl =
                 match funcs_get name with
                 | None -> true
                 | Some (params, defaults, body_start) ->
                     if depth > 4 then false
                     else begin
                       let e = ref body_start and dep = ref 0 in
                       while (match !toks.(!e) with
                              | Eof -> false
                              | Sym '\n' when !dep = 0 -> false
                              | Sym ('('|'[') -> incr dep; true
                              | Sym (')'|']') -> decr dep; true
                              | _ -> true) do incr e done;
                       let body_ids = ref [] in
                       let loop_vars = ref [] in
                       let kw_names = ref [] in
                       for i = body_start to !e - 1 do
                         match !toks.(i) with
                         | Id n ->
                             if not (List.mem n !body_ids)
                             then body_ids := n :: !body_ids;
                             if i > body_start
                                && !toks.(i - 1) = Id "for"
                             then loop_vars := n :: !loop_vars;
                             if i + 1 < !e && !toks.(i + 1) = Sym '='
                                && !toks.(i + 2) <> Sym '='
                             then kw_names := n :: !kw_names
                         | _ -> ()
                       done;
                       List.iter (fun (_, st, en) ->
                         for i = st to en - 1 do
                           match !toks.(i) with
                           | Id n when not (List.mem n !body_ids) ->
                               body_ids := n :: !body_ids
                           | _ -> ()
                         done) defaults;
                       List.for_all (fun n ->
                         not (List.mem n side)
                         && (List.mem n params
                             || List.mem n idl
                             || List.mem n (Lazy.force known_names)
                             || List.mem n !loop_vars
                             || List.mem n !kw_names
                             || List.mem n ["pi";"x";"y";"z";
                                  "vertical";"horizontal";"all";
                                  "for";"in";"if";"else";"and";"or"]
                             || (funcs_mem n
                                 && func_safe (depth + 1) n idl)))
                         !body_ids
                     end in
               let cacheable_ids idl =
                 not (List.exists (fun n -> List.mem n side) idl)
                 && List.for_all (fun n ->
                      not (funcs_mem n)
                      || func_safe 0 n idl) idl in
               let cacheable =
                 match Hashtbl.find_opt cacheable_tbl start with
                 | Some c -> c
                 | None ->
                     let c = cacheable_ids !ids in
                     Hashtbl.replace cacheable_tbl start c; c in
               let key = !kept_script ^ ":" ^ string_of_int start in
               let fingerprint =
                 List.filter_map (fun n ->
                   match env_get n with
                   | Some v -> Some (n, v) | None -> None) !ids in
               let fp_eq fp fingerprint =
                 List.length fp = List.length fingerprint
                 && List.for_all2 (fun (n1,v1) (n2,v2) ->
                      n1 = n2 && kept_eq v1 v2) fp fingerprint in
               (* upstream eval_kept caches every call/binop
                  subexpression that cannot differ frame to
                  frame; here the assignment RHS pipe chain is
                  cached prefix by prefix, so geometry before
                  bind(p,...) is built once while the pose-
                  dependent tail reruns each frame. *)
               let segments =
                 match Hashtbl.find_opt segments_tbl start with
                 | Some segs -> segs
                 | None ->
                 let segs =
                 let depth = ref 0 and cuts = ref [] in
                 for i = start to !e - 1 do
                   match !toks.(i) with
                   | Sym ('('|'[') -> incr depth
                   | Sym (')'|']') -> decr depth
                   | Sym '|' when !depth = 0 -> cuts := i :: !cuts
                   | _ -> ()
                 done;
                 match List.rev !cuts with
                 | [] -> None
                 | cuts ->
                     if List.exists (fun i ->
                          match !toks.(i) with
                          | Id ("if"|"for") -> true | _ -> false)
                          (List.init (!e - start) (fun k -> start + k))
                     then None
                     else
                       let bounds = start :: List.map (fun c -> c + 1) cuts in
                       let ends = cuts @ [!e] in
                       Some (List.combine bounds ends) in
                 Hashtbl.replace segments_tbl start segs;
                 segs in
               match segments with
               | Some segs ->
                   let w0 = List.length scene.warn in
                   let l0 = List.length scene.log in
                   let fp_all = fingerprint in
                   let cum_ids_of seg_end =
                     match Hashtbl.find_opt cum_ids_tbl seg_end with
                     | Some ids -> ids
                     | None ->
                         let ids = ref [] in
                         for i = start to seg_end - 1 do
                           match !toks.(i) with
                           | Id n when not (List.mem n !ids) ->
                               ids := n :: !ids
                           | _ -> ()
                         done;
                         Hashtbl.replace cum_ids_tbl seg_end !ids;
                         !ids in
                   let seg_info seg_start seg_end =
                     let cum_ids = cum_ids_of seg_end in
                     let cum_fp =
                       List.filter (fun (n, _) ->
                         List.mem n cum_ids) fp_all in
                     let seg_cacheable =
                       match Hashtbl.find_opt seg_cacheable_tbl
                               seg_end with
                       | Some c -> c
                       | None ->
                           let seg_op =
                             if seg_start = start then ""
                             else match !toks.(seg_start) with
                                  | Id op -> op | _ -> "?" in
                           let c =
                             cacheable_ids cum_ids
                             && not (List.mem seg_op
                                       ["add";"cut";"union";
                                        "subtract";"difference";
                                        "intersect"]) in
                           Hashtbl.replace seg_cacheable_tbl
                             seg_end c; c in
                     let seg_key =
                       (match Hashtbl.find_opt seg_key_tbl seg_end with
                        | Some k -> k
                        | None ->
                            let k = !kept_script ^ ":"
                              ^ string_of_int start ^ ":"
                              ^ string_of_int seg_end ^ ":" in
                            Hashtbl.replace seg_key_tbl seg_end k;
                            k)
                       ^ scene.unit ^ ":"
                       ^ string_of_int scene.seed in
                     (cum_ids, cum_fp, seg_cacheable, seg_key) in
                   let rec run_seg idx v = function
                     | [] -> if !waits_flag then v
                             else settle_value v
                     | (seg_start, seg_end) :: rest ->
                         let (cum_ids, cum_fp, seg_cacheable,
                              seg_key) = seg_info seg_start seg_end in
                         match (if seg_cacheable
                                then Hashtbl.find_opt kept_cache seg_key
                                else None) with
                         | Some (cv, fp) when fp_eq fp cum_fp ->
                             List.iter note_read cum_ids;
                             pos := seg_end;
                             run_seg (idx + 1) cv rest
                         | _ ->
                             pos := seg_start;
                             let v =
                               if idx = 0 then begin
                                 no_pipe := true;
                                 let v = parse_expr () in
                                 no_pipe := false; v
                               end else begin
                                 let at = here () in
                                 match next () with
                                 | Id op ->
                                     let args =
                                       if peek () = Sym '('
                                       then parse_args ()
                                       else ([], []) in
                                     call_at := at;
                                     let args = match op, args with
                                       | ("move"|"rot"),
                                         ([VNum _;VNum _;VNum _], [])
                                       | "scale", ([VNum _], [])
                                       | "scale", ([VVec _], [])
                                       | "scale",
                                         ([VNum _;VNum _;VNum _], []) ->
                                           args
                                       | _ -> validate_args ~pipe:true
                                                op args in
                                     apply_pipe op v args
                                 | t -> failwith (Printf.sprintf
                                          "%s: expected an operation after '|', found %s"
                                          (pos_str (here ()))
                                          (tok_text t))
                               end in
                             if seg_cacheable
                                && List.length scene.warn = w0
                                && List.length scene.log = l0
                                && (match v with
                                    | VPart _ | VItems _ | VList _ ->
                                        true
                                    | _ -> false)
                             then Hashtbl.replace kept_cache seg_key
                                    (v, cum_fp);
                             run_seg (idx + 1) v rest in
                   (* longest cached prefix first: an uncacheable
                      middle segment (cut/add) must not force
                      rerunning it when a later prefix value is
                      already cached under the same fingerprint *)
                   let rec find_prefix idx = function
                     | [] -> None
                     | (seg_start, seg_end) :: rest ->
                         (match find_prefix (idx + 1) rest with
                          | Some _ as hit -> hit
                          | None ->
                              let (cum_ids, cum_fp, seg_cacheable,
                                   seg_key) =
                                seg_info seg_start seg_end in
                              match (if seg_cacheable
                                     then Hashtbl.find_opt kept_cache
                                            seg_key
                                     else None) with
                              | Some (cv, fp)
                                when fp_eq fp cum_fp ->
                                  Some (idx, seg_end, cum_ids, cv,
                                        rest)
                              | _ -> None) in
                   (match find_prefix 0 segs with
                    | Some (idx, seg_end, cum_ids, cv, rest) ->
                        List.iter note_read cum_ids;
                        pos := seg_end;
                        run_seg (idx + 1) cv rest
                    | None -> run_seg 0 VNone segs)
               | None ->
               match (if cacheable && not !waits_flag
                      then Hashtbl.find_opt kept_cache key
                      else None) with
               | Some (v, fp) when fp_eq fp fingerprint ->
                   List.iter note_read !ids;
                   pos := !e; v
               | _ ->
                   let w0 = List.length scene.warn in
                   let l0 = List.length scene.log in
                   let raw =
                     (match ast_body start with
                      | Some (a, endp) -> pos := endp; eval_ast a
                      | None -> parse_expr ()) in
                   let v = if !waits_flag then raw
                           else settle_value raw in
                   if cacheable && not !waits_flag
                      && List.length scene.warn = w0
                      && List.length scene.log = l0
                      && (match v with
                          | VPart _ | VItems _ | VList _ -> true
                          | _ -> false)
                   then Hashtbl.replace kept_cache key
                          (v, fingerprint);
                   v in
             stmt_more := false;
             (match v with
              | VStr w when !rhs_single = Some w
                            && env_get w = None ->
                  let best = ref None in
                  Hashtbl.iter (fun nm _ ->
                    let d = edits w nm in
                    match !best with
                    | Some (_, bd) when bd <= d -> ()
                    | _ -> best := Some (nm, d)) env;
                  (match !best with
                   | Some (nm, d) when d <= 2 ->
                       failwith (Printf.sprintf
                         "line %d: unknown name '%s'; did you mean '%s'?"
                         !cur_line w nm)
                   | _ -> ())
              | _ -> ());
             env_set name v;
             let drop_done () =
               done_stmts := (match List.rev !done_stmts with
                 | _ :: rest -> List.rev rest | [] -> []) in
             let pieces_warn mesh =
               let pending = !loose in
               loose := [];
               List.iter (fun ((cx, cy, cz), line, n0) ->
                 let n = if n0 > 0 then n0
                         else match mesh with
                           | Some m -> (Mesh.report m).Mesh.shells
                           | None -> 0 in
                 if n > 1
                    && not (String.length name > 0
                            && name.[0] = '_')
                 then begin
                   let save = !call_at in
                   call_at := ((if line > 0 then line
                                else !cur_line), 1);
                   note_warn (Printf.sprintf
                     "%s is %d separate pieces: what was added near (%.3f, %.3f, %.3f) does not touch the rest"
                     name n cx cy cz);
                   call_at := save
                 end) pending in
             (match v with
              | VPart p ->
                  drop_done ();
                  (* a waiting part is shown as it is, only to
                     hold its place; the pieces note belongs to
                     the statement that finally settles it *)
                  if not !waits_flag then pieces_warn p.mesh;
                  let p = smooth_copy p in
                  env_set name (VPart p);
                  if not (String.length name > 0 && name.[0] = '_')
                     && not (!waits_flag
                             && Hashtbl.mem parts_name_set name)
                  then set_part name p
              | VItems (_ :: _ as l)
                when List.for_all (function VPart _ -> true
                                            | _ -> false) l ->
                  (* upstream is_meshes/to_mesh: a list of parts
                     assigned is their union_all, one part *)
                  drop_done ();
                  if not (String.length name > 0 && name.[0] = '_')
                  then begin
                    let parts = List.map part_of l in
                    let p = List.hd parts in
                    let (mesh, soup) =
                      if List.for_all (fun q -> q.mesh <> None) parts
                      then let (r, soup) = union_all_uv
                             (List.filter_map (fun q ->
                                match q.mesh with
                                | Some m -> Some (m, soup_of_part q)
                                | None -> None) parts) in
                           (Some r, soup)
                      else (None, None) in
                    let sdf = List.fold_left
                        (fun acc q -> sd_union acc q.sdf)
                        (fun _ -> 1e9) parts in
                    pieces_warn mesh;
                    set_part name
                      { (match mesh with
                         | Some r -> part_with_mesh_soup p r soup
                         | None -> { p with mesh = None })
                        with sdf;
                      smooth_angle = (if p.smooth_angle = 0.
                                      then scene.default_smooth
                                      else p.smooth_angle) }
                  end
              | _ -> ())
         | _ -> pos := save;
             (match (match ast_body save with
                     | Some (a, endp) -> pos := endp; eval_ast a
                     | None -> parse_expr ()) with
              | VPart part ->
                  if scene.parts <> []
                     && not (List.exists (fun (_, q) ->
                           q.mesh == part.mesh && part.mesh <> None)
                           scene.parts) then
                    failwith (Printf.sprintf
                      "line %d: a part made on a line of its own is thrown away; give it a name (part = ...)"
                      !cur_line)
                  else if scene.parts = [] then begin
                    let part = settle_part part in
                    let part =
                      if part.smooth_angle = 0.
                      then { part with smooth_angle =
                                         scene.default_smooth }
                      else part in
                    set_part "result" part;
                    env_set "result" (VPart part)
                  end
              | _ -> ()));
        trailing ()
    | _ -> (match (match ast_body !pos with
                   | Some (a, endp) -> pos := endp; eval_ast a
                   | None -> parse_expr ()) with
            | VPart part ->
                if scene.parts <> []
                   && not (List.exists (fun (_, q) ->
                         q.mesh == part.mesh && part.mesh <> None)
                         scene.parts) then
                  failwith (Printf.sprintf
                    "line %d: a part made on a line of its own is thrown away; give it a name (part = ...)"
                    !cur_line)
                else if scene.parts = [] then begin
                  let part = settle_part part in
                  let part =
                    if part.smooth_angle = 0.
                    then { part with smooth_angle =
                                       scene.default_smooth }
                    else part in
                  set_part "result" part;
                  env_set "result" (VPart part)
                end
            | _ -> ());
        trailing ()
  done;
  fall_at_end digest

(* ---------- raymarch render ---------- *)
let scene_sdf p =
  List.fold_left (fun acc (_,part) -> min acc (part.sdf p)) 1e9 (render_parts ())
let scene_part p =
  List.fold_left (fun (bd,bp) (_,part) ->
    let d = part.sdf p in if d < bd then (d,part) else (bd,bp))
    (1e9, snd (List.hd (render_parts ()))) (render_parts ()) |> snd
let normal p =
  let e = 0.001 in
  let (x,y,z) = p in
  vnorm (scene_sdf (x+.e,y,z) -. scene_sdf (x-.e,y,z),
         scene_sdf (x,y+.e,z) -. scene_sdf (x,y-.e,z),
         scene_sdf (x,y,z+.e) -. scene_sdf (x,y,z-.e))
(* mesh raycast with AABB BVH — upstream render is mesh
   path tracing; SDF march remains only for parts that do
   not have a mesh yet *)
type tri = { ta : vec; tb : vec; tc : vec; tpart : part }
let scene_tris_cache : tri array ref = ref [||]
let build_scene_tris () =
  let tris = ref [] in
  List.iter (fun (_, part) ->
    match part.mesh with
    | None -> ()
    | Some m ->
      List.iter (fun f ->
        let vs = List.map (fun i ->
          let v = m.Mesh.verts.(i) in (v.Math.x, v.Math.y, v.Math.z)) f in
        let rec fan = function
          | a :: b :: (c :: _ as tl) ->
            tris := { ta=a; tb=b; tc=c; tpart=part } :: !tris; fan (a::tl)
          | _ -> () in
        fan vs) m.Mesh.faces) (render_parts ());
  scene_tris_cache := Array.of_list !tris

let ray_tri ro rd t =
  let e1 = vsub t.tb t.ta and e2 = vsub t.tc t.ta in
  let pv = vcross rd e2 in
  let det = vdot e1 pv in
  if abs_float det < 1e-12 then None
  else begin
    let inv = 1. /. det in
    let tv = vsub ro t.ta in
    let u = vdot tv pv *. inv in
    if u < 0. || u > 1. then None
    else begin
      let qv = vcross tv e1 in
      let v = vdot rd qv *. inv in
      if v < 0. || u +. v > 1. then None
      else begin
        let dist = vdot e2 qv *. inv in
        if dist > 1e-6 then
          Some (dist, vnorm (vcross e1 e2), t.tpart)
        else None
      end
    end
  end

(* AABB BVH over scene tris *)
type bvh = { blo : vec; bhi : vec; bleft : int; bright : int;
             bstart : int; bcount : int }
let bvh_nodes : bvh array ref = ref [||]
let build_bvh () =
  let tris = !scene_tris_cache in
  let n = Array.length tris in
  if n = 0 then bvh_nodes := [||]
  else begin
    let nodes = ref [] in
    let rec build start count =
      let lo = ref (1e30,1e30,1e30) and hi = ref (-1e30,-1e30,-1e30) in
      for i = start to start + count - 1 do
        let t = tris.(i) in
        List.iter (fun (x,y,z) ->
          let (a,b,c) = !lo and (d,e,f) = !hi in
          lo := (min a x, min b y, min c z);
          hi := (max d x, max e y, max f z)) [t.ta; t.tb; t.tc]
      done;
      let idx = List.length !nodes in
      nodes := { blo = !lo; bhi = !hi; bleft = -1; bright = -1;
                 bstart = start; bcount = count } :: !nodes;
      if count > 8 then begin
        let (lx,ly,lz) = !lo and (hx,hy,hz) = !hi in
        let axis = if hx-.lx >= hy-.ly && hx-.lx >= hz-.lz then 0
                   else if hy-.ly >= hz-.lz then 1 else 2 in
        let cent t =
          let (ax,ay,az) = t.ta and (bx,by,bz) = t.tb
          and (cx,cy,cz) = t.tc in
          match axis with
          | 0 -> ax+.bx+.cx | 1 -> ay+.by+.cy | _ -> az+.bz+.cz in
        let sub = Array.sub tris start count in
        Array.sort (fun a b -> compare (cent a) (cent b)) sub;
        Array.blit sub 0 tris start count;
        let half = count / 2 in
        let left = build start half in
        let right = build (start + half) (count - half) in
        nodes := List.mapi (fun i nd ->
          if i = List.length !nodes - 1 - idx then
            { nd with bleft = left; bright = right; bcount = 0 }
          else nd) !nodes
      end;
      idx
    in
    ignore (build 0 n);
    bvh_nodes := Array.of_list (List.rev !nodes)
  end

let ray_box ro rd lo hi tmax =
  let (ox,oy,oz) = ro and (dx,dy,dz) = rd in
  let (lx,ly,lz) = lo and (hx,hy,hz) = hi in
  let slab o d l h =
    if abs_float d < 1e-12 then
      if o < l || o > h then (1., -1.) else (-1e30, 1e30)
    else begin
      let t1 = (l -. o) /. d and t2 = (h -. o) /. d in
      (min t1 t2, max t1 t2)
    end in
  let (a1,b1) = slab ox dx lx hx in
  let (a2,b2) = slab oy dy ly hy in
  let (a3,b3) = slab oz dz lz hz in
  let tmin = max a1 (max a2 a3) and tmax' = min b1 (min b2 b3) in
  tmax' >= max tmin 0. && tmin < tmax

let ray_mesh ro rd =
  let best = ref None in
  let best_t = ref 1e30 in
  let stack = ref [0] in
  while !stack <> [] do
    let ni = List.hd !stack in stack := List.tl !stack;
    if ni >= 0 && ni < Array.length !bvh_nodes then begin
      let nd = !bvh_nodes.(ni) in
      if ray_box ro rd nd.blo nd.bhi !best_t then begin
        if nd.bcount > 0 then begin
          for i = nd.bstart to nd.bstart + nd.bcount - 1 do
            match ray_tri ro rd !scene_tris_cache.(i) with
            | Some (d, n, part) when d < !best_t ->
              best_t := d;
              best := Some (d, vadd ro (vscale d rd), part, n)
            | _ -> ()
          done
        end else begin
          stack := nd.bleft :: nd.bright :: !stack
        end
      end
    end
  done;
  !best

let march ro rd =
  let mesh_hit = ray_mesh ro rd in
  let has_sdf_only =
    List.exists (fun (_, p) -> p.mesh = None) (render_parts ()) in
  let sdf_hit =
    if not has_sdf_only then None
    else begin
      let rec go t =
        if t > 60. then None
        else let p = vadd ro (vscale t rd) in
             let d = List.fold_left (fun acc (_, part) ->
               if part.mesh = None then min acc (part.sdf p) else acc)
               1e9 (render_parts ()) in
             if d < 0.0008 *. max 1. t then
               Some (t, p, scene_part p, normal p)
             else go (t +. max d 0.002)
      in go 0.01
    end in
  match mesh_hit, sdf_hit with
  | Some (a,_,_,_), Some (b,_,_,_) -> if a <= b then mesh_hit else sdf_hit
  | Some _, None -> mesh_hit
  | None, x -> x
let shadow p ldir =
  if Array.length !scene_tris_cache > 0
     && not (List.exists (fun (_, pt) -> pt.mesh = None) (render_parts ()))
  then (match ray_mesh p ldir with Some _ -> 0. | None -> 1.)
  else
  let rec go t acc =
    if t > 30. then acc
    else let d = scene_sdf (vadd p (vscale t ldir)) in
         if d < 0.001 then 0.
         else go (t +. clamp d 0.02 0.5) (min acc (8. *. d /. t))
  in clamp (go 0.05 1.) 0. 1.

let render_legacy () =
  build_scene_tris (); build_bvh ();
  let (w,h) = scene.render_size in
  (* transparent: RGBA straight alpha, as the mesh path (round
     22); a camera miss is alpha 0, a hit carries its coverage *)
  let ch = if scene.transparent then 4 else 3 in
  let img = Bytes.make (w*h*ch) '\000' in
  (* mesh bbox for the ortho frame / view direction (upstream
     frame_camera: ortho_h = radius*1.1 before the close-in
     refit, view dirs iso/front/back/left/right/top) *)
  let (blo, bhi) =
    List.fold_left (fun (lo, hi) (_, p) ->
      match p.mesh with
      | Some m when m.Mesh.faces <> [] ->
          let (plo, phi) = Mesh.bbox m in
          (Math.vmin lo plo, Math.vmax hi phi)
      | _ -> (lo, hi))
      (Math.v3 1e30 1e30 1e30, Math.v3 (-1e30) (-1e30) (-1e30))
      (render_parts ()) in
  let have_box = blo.Math.x < 1e29 in
  let center =
    if have_box then
      let c = Math.mul (Math.add blo bhi) 0.5 in
      (c.Math.x, c.Math.y, c.Math.z)
    else scene.cam_look in
  let radius =
    if have_box then max (Math.len (Math.sub bhi blo) *. 0.5) 1e-3
    else 1. in
  let tanf = tan (scene.fov *. Float.pi /. 360.) in
  let aspect = float_of_int w /. float_of_int h in
  let (eye, look) =
    if not scene.cam_set && scene.view <> 0 then begin
      let dir = vnorm (match scene.view with
        | 1 -> (0., -1., 0.) | 2 -> (0., 1., 0.)
        | 3 -> (-1., 0., 0.) | 4 -> (1., 0., 0.)
        | 5 -> (0., -0.001, 1.) | _ -> (1., -1.35, 0.95)) in
      let half = scene.fov *. 0.5 *. Float.pi /. 180. in
      let fit = if aspect < 1. then atan (tan half *. aspect)
                else half in
      let dist = radius /. sin fit *. 1.08 in
      (vadd center (vscale dist dir), center)
    end else (scene.cam_at, scene.cam_look) in
  let fwd = vnorm (vsub look eye) in
  let right0 = vcross fwd (0.,0.,1.) in
  let right =
    if vdot right0 right0 < 1e-12 then (1.,0.,0.)
    else vnorm right0 in
  let up = vcross right fwd in
  let ortho_h =
    if scene.cam_ortho then (if scene.cam_ortho_h > 0. then scene.cam_ortho_h else radius *. 1.1) else 0. in
  let spp = max 1 scene.spp in
  (* deterministic per-pixel RNG *)
  let rng_state = ref 0 in
  let randf () =
    rng_state := (!rng_state * 1103515245 + 12345) land 0x7FFFFFFF;
    float_of_int !rng_state /. 2147483648. in
  (* pictures load at render time; errors raise (upstream) *)
  let hdri_bytes =
    if scene.hdri_path = "" then None
    else Some (picture_bytes scene.hdri_path) in
  let tex_bytes = List.map (fun (_, pt) ->
    match pt.tex with
    | Some path -> Some (picture_bytes path) | None -> None)
    (render_parts ()) in
  let sky rd =
    let grad =
      let t = clamp ((let (_,_,z)=rd in z) *. 0.5 +. 0.5) 0. 1. in
      (0.75+.0.2*.t, 0.80+.0.15*.t, 0.88+.0.10*.t) in
    match hdri_bytes with
    | Some tex ->
        let (x,y,z) = rd in
        let u = (atan2 y x /. (2.*.Float.pi)) +. 0.5
                +. scene.hdri_rot /. 360. in
        let v = acos (clamp z (-1.) 1.) /. Float.pi in
        let (r,g,b) = sample_tex tex u v in
        let k = scene.skybox_strength in
        let (gr,gg,gb) = grad in
        (gr +. (r-.gr)*.k, gg +. (g-.gg)*.k, gb +. (b-.gb)*.k)
    | None -> grad in
  let shade p part n rd depth =
    (* soft shadow: jitter light position when spp > 1 *)
    let lp = if spp > 1 then
        vadd scene.light_at
          ((randf()-.0.5)*.0.6, (randf()-.0.5)*.0.6, (randf()-.0.5)*.0.6)
      else scene.light_at in
    let ldir = vnorm (vsub lp p) in
    let diff = max 0. (vdot n ldir) in
    let sh = shadow (vadd p (vscale 0.01 n)) ldir in
    let hv = vnorm (vadd ldir (vscale (-1.) rd)) in
    let spec = (max 0. (vdot n hv)) ** (8. +. 120.*.(1.-.part.rough))
               *. (0.15 +. 0.85*.part.metal) in
    let (cr,cg,cb) = match List.find_opt (fun (_, pt) -> pt == part)
                             (render_parts ()) with
      | Some (name, _) ->
          (match List.assoc_opt name
                   (List.combine (List.map fst (render_parts ())) tex_bytes)
                 |> Option.join with
           | Some tex ->
          let (px,py,pz) = p and (nx,ny,nz) = n in
          let (u,v) =
            if abs_float nz >= abs_float nx && abs_float nz >= abs_float ny
            then (px, py)
            else if abs_float nx >= abs_float ny then (py, pz)
            else (px, pz) in
          sample_tex tex u v
           | None -> srgb_color part.color)
      | None -> srgb_color part.color in
    (* one diffuse bounce (path tracing) when spp > 1 *)
    let (br,bg,bb) =
      if spp > 1 && depth < 1 then begin
        let u1 = randf () and u2 = randf () in
        let r = sqrt u1 and phi = 2.*.Float.pi*.u2 in
        let lx = r*.cos phi and ly = r*.sin phi in
        let lz = sqrt (max 0. (1.-.u1)) in
        let t1 = vnorm (if abs_float (let (_,_,z)=n in z) < 0.9
                        then vcross n (0.,0.,1.) else vcross n (1.,0.,0.)) in
        let t2 = vcross n t1 in
        let dir = vnorm (vadd (vscale lx t1)
                    (vadd (vscale ly t2) (vscale lz n))) in
        match march (vadd p (vscale 0.01 n)) dir with
        | None -> sky dir
        | Some (_,q,qp,qn) ->
            let ql = vnorm (vsub scene.light_at q) in
            let qd = max 0. (vdot qn ql) in
            let qsh = shadow (vadd q (vscale 0.01 qn)) ql in
            let (qr,qg,qb) = srgb_color qp.color in
            let k = 0.5 *. (qd*.qsh +. 0.22) in
            (qr*.k, qg*.k, qb*.k)
      end else (0.22,0.22,0.22) in
    let lit c b = clamp (c*.(diff*.sh +. b) +. spec*.sh) 0. 1. in
    (lit cr br, lit cg bg, lit cb bb) in
  for j=0 to h-1 do
    for i=0 to w-1 do
      rng_state := (i * 374761393 + j * 668265263) land 0x7FFFFFFF;
      let acc = ref (0.,0.,0.) and alpha = ref 0. in
      for _s = 1 to spp do
        let (jx,jy) = if spp > 1 then (randf(), randf()) else (0.5,0.5) in
        let px = 2.*.(float_of_int i+.jx)/.float_of_int w -. 1. in
        let py = 1.-.2.*.(float_of_int j+.jy)/.float_of_int h in
        (* upstream Cam::ray: ortho origins across the frame,
           direction the frame forward, no lens disc *)
        let (ro, rd) =
          if ortho_h > 0. then
            (vadd eye (vadd (vscale (px *. ortho_h *. aspect) right)
                            (vscale (py *. ortho_h) up)), fwd)
          else
            (eye, vnorm (vadd fwd
                     (vadd (vscale (px *. aspect *. tanf) right)
                           (vscale (py *. tanf) up)))) in
        let (r,g,b) = match march ro rd with
          | None ->
              if scene.transparent then (0.,0.,0.) else sky rd
          | Some (_,p,part,n) ->
              alpha := !alpha +. 1.;
              shade p part n rd 0 in
        let (ar,ag,ab) = !acc in
        acc := (ar+.r, ag+.g, ab+.b)
      done;
      let (ar,ag,ab) = !acc in
      (* straight alpha: unpremultiply by the coverage *)
      let m =
        if scene.transparent then
          (if !alpha > 0. then 1. /. !alpha else 0.)
        else 1. /. float_of_int spp in
      let (r,g,b) = (ar*.m, ag*.m, ab*.m) in
      let o = (j*w+i)*ch in
      Bytes.set img o (Char.chr (int_of_float (255.*. (r ** 0.85))));
      Bytes.set img (o+1) (Char.chr (int_of_float (255.*. (g ** 0.85))));
      Bytes.set img (o+2) (Char.chr (int_of_float (255.*. (b ** 0.85))));
      if ch = 4 then
        Bytes.set img (o+3)
          (Char.chr (int_of_float
             (255. *. !alpha /. float_of_int spp +. 0.5)))
    done
  done;
  (w,h,img)


(* ---------- path-traced render (src/render.ml) ----------
   GGX/VNDF BSDF, sun/area/point/spot NEE+MIS, gradient/physical
   sky, height fog (murk), ACES/AgX, spp honoured exactly with no
   cap. Scene/light/camera semantics preserved: script lights and
   sun() accumulate, world() sets sky/fog/sun, ground under the
   lowest part, studio rig when nothing lights the scene (upstream
   render.rt studio_rig + auto-studio rules). Mesh-less parts,
   HDRI backdrop and textured parts keep the legacy marcher above
   Mesh-less parts keep the legacy marcher above (no mesh to
   trace) — labelled fallback, not silent. Procedural patterns/
   bump, HDRI importance sampling, hair strands, SSS, photo
   textures and the denoiser go through render.ml's setters. *)
let shader_kind = function
  | "checker" -> Render.sh_checker | "noise" -> Render.sh_noise
  | "marble" -> Render.sh_marble | "wood" -> Render.sh_wood
  | "gradient" -> Render.sh_gradient | "brick" -> Render.sh_brick
  | "voronoi" -> Render.sh_voronoi | "wave" -> Render.sh_wave
  | "stripes" -> Render.sh_stripes | "alpine" -> Render.sh_alpine
  | "windows" -> Render.sh_windows | "ripple" -> Render.sh_ripple
  | "fabric" | "cloth" | "weave" -> Render.sh_fabric
  | "brushed" | "brushed_metal" -> Render.sh_brushed
  | "tile" | "tiles" -> Render.sh_tile
  | "leather" -> Render.sh_leather
  | "carpet" | "rug" -> Render.sh_carpet
  | "paint" | "plaster" -> Render.sh_paint
  | "herringbone" -> Render.sh_herringbone
  | "plank" | "floorboard" -> Render.sh_plank
  | "rattan" | "cane" -> Render.sh_rattan
  | "travertine" -> Render.sh_travertine
  | "microcement" -> Render.sh_microcement
  | "artpaint" | "art_paint" | "stucco" -> Render.sh_artpaint
  | "slab" -> Render.sh_slab
  | "linen" -> Render.sh_linen
  | "sheer" -> Render.sh_sheer
  | "blinds" -> Render.sh_blinds
  | "carpet_pattern" -> Render.sh_carpet_pattern
  | "fluted" | "reeded" -> Render.sh_fluted
  | "mirror" -> Render.sh_mirror
  | "glaze" | "crackle" -> Render.sh_glaze
  | "leaf" -> Render.sh_leaf
  | "paper" -> Render.sh_paper
  | "acrylic" -> Render.sh_acrylic
  | "screen" -> Render.sh_screen
  | "lacquer" -> Render.sh_lacquer
  | "wallpanel" | "wall_panel" -> Render.sh_wallpanel
  | "boucle" -> Render.sh_boucle
  | "tvimage" -> Render.sh_tvimage
  | "fruit" -> Render.sh_fruit
  | "petal" -> Render.sh_petal
  | "enamel" -> Render.sh_enamel
  | "bluewhite" -> Render.sh_bluewhite
  | "dragon" -> Render.sh_dragon
  | _ -> 0
(* upstream Material::fit: negative shader_scale = preset's own,
   fitted to the part; bump rescales with it; SSS too fine for
   the part switches off. Returns (scale, bump, sss). *)
let fit_shader kind scale bump sss sss_radius size =
  (* upstream mesh.rt Material::fit: negative shader_scale is the
     preset's own, fitted to the part; fin_k lumps; SSS too fine
     for the part switches off. Returns (scale, bump, sss, fin_k). *)
  let unit = Export.unit_mm scene.unit /. 1000. in
  let sz = max (size *. unit) 1e-9 in
  let (scale, bump) =
    if scale >= 0. then (scale, bump)
    else begin
      let real = List.mem kind
        [Render.sh_noise; Render.sh_brick; Render.sh_alpine;
         Render.sh_windows; Render.sh_ripple] in
      let f = unit *. max (0.6 /. sz) 1.
              *. (if real then 1. else min (4. /. sz) 1.) in
      (-.scale *. f, bump /. f)
    end in
  let fin_k = unit *. clamp (5. /. sz) 3. 50. *. min (4. /. sz) 1. in
  let (rx, ry, rz) = sss_radius in
  let sss = if max rx (max ry rz) < size *. 1e-4 then 0. else sss in
  (scale, bump, sss, fin_k)

(* upstream render.rt pieces(): grain axes for wood/marble/cloth:
   grain_x = longest face edge, grain_up = thinnest bbox axis
   across it. Per part here (upstream per shell piece; labelled
   approximation for multi-shell parts). Also the wide-wood
   glued-planks snow. *)
let grain_of (p : part) (plo : Math.v3) (phi : Math.v3) =
  let grain = p.shader = "wood" || p.shader = "marble" || p.fin = 3 in
  if not grain then (Math.v3 1. 0. 0., Math.v3 0. 0. 1., p.snow)
  else begin
    let best = ref Math.zero in
    (match p.mesh with
     | None -> ()
     | Some m ->
         List.iter (fun f ->
           let idx = Array.of_list f in
           let n = Array.length idx in
           for i = 0 to n - 1 do
             let a = m.Mesh.verts.(idx.(i))
             and b = m.Mesh.verts.(idx.((i+1) mod n)) in
             let e = Math.sub b a in
             if Math.len2 e > Math.len2 !best *. 1.001 then best := e
           done) m.Mesh.faces);
    let x = Math.norm !best in
    let d = Math.sub phi plo in
    let thin = ref 1e300 and wide = ref 0. and up = ref (Math.v3 0. 0. 1.) in
    List.iter (fun (axis, w, c) ->
      if abs_float c < 0.7 then begin
        wide := max !wide w;
        if w < !thin *. 0.999 then (up := axis; thin := w)
      end)
      [(Math.v3 1. 0. 0., d.Math.x, x.Math.x);
       (Math.v3 0. 1. 0., d.Math.y, x.Math.y);
       (Math.v3 0. 0. 1., d.Math.z, x.Math.z)];
    let unit = Export.unit_mm scene.unit /. 1000. in
    let snow =
      if p.shader = "wood" && p.snow = 0. && p.shader_scale < 0.
         && !wide *. unit > 0.3
      then -0.11 /. unit else p.snow in
    (x, !up, snow)
  end
(* --fast drawing mode (upstream src/render/draw.rt): rasterized
   in src/fast_kernel.c, no rays.  8 subsamples depth/id, shadow
   maps with PCF, hemisphere environment, screen-space glass.
   No true GI / motion blur / depth of field / snow / rain --
   warned loudly once, as upstream.  Hair strands are not drawn
   as segments yet (fur parts draw as their skin; labelled). *)
external fast_render_c : float array -> float array -> float array ->
  float array -> Bytes.t -> float array -> float array -> unit
  = "caml_fast_render_bc" "caml_fast_render"
(* skybox picture cache across frames: (path, size, mtime) ->
   (w, h, linear rgb floats).  Reloading + converting a
   1774x887 panorama per frame would dwarf the raster. *)
let sky_cache : (string * int * float * int * int * float array)
    option ref = ref None
let sky_pixels () =
  if scene.hdri_path = "" || scene.skybox_strength <= 0.
  then (0, 0, [||])
  else begin
    let st = try Unix.stat scene.hdri_path
      with Unix.Unix_error _ ->
        failwith (Printf.sprintf
          "can't read the picture %s: No such file or directory (os error 2)"
          scene.hdri_path) in
    match !sky_cache with
    | Some (p, sz, mt, w, h, px)
      when p = scene.hdri_path && sz = st.Unix.st_size
           && mt = st.Unix.st_mtime -> (w, h, px)
    | _ ->
        let (w, h, px) = load_picture ~srgb:true scene.hdri_path in
        let arr = Array.make (w * h * 3) 0. in
        Array.iteri (fun i c ->
          arr.(i*3) <- c.Math.x; arr.(i*3+1) <- c.Math.y;
          arr.(i*3+2) <- c.Math.z) px;
        sky_cache := Some (scene.hdri_path, st.Unix.st_size,
                           st.Unix.st_mtime, w, h, arr);
        (w, h, arr)
  end
let render_fast () =
  let t0 = Unix.gettimeofday () in
  if (scene.shutter > 0. || scene.air_much > 0.
      || scene.cam_aperture > 0.)
     && not (List.mem "--fast draws no motion blur, lens blur, snow or rain"
               scene.warn)
  then scene.warn <- scene.warn
    @ ["--fast draws no motion blur, lens blur, snow or rain"];
  let (w, h) =
    let (w0, h0) = scene.render_size in
    let tier = if scene.res_tier > 0 then scene.res_tier
               else if scene.size_set then 0 else 360 in
    if tier <= 0 then (w0, h0)
    else if tier = 1280 then
      (1280, max 1 (int_of_float
        (Float.round (1280. *. float_of_int h0
                      /. float_of_int w0))))
    else
      (max 1 (int_of_float
        (Float.round (float_of_int tier *. float_of_int w0
                      /. float_of_int h0))), tier) in
  scene.render_size <- (w, h);
  let parts = render_parts () in
  let prep_t0 = Unix.gettimeofday () in
  let shade_t = ref 0. in
  let mats = ref [] and mats_n = ref 0 in
  let lo = ref (Math.v3 1e30 1e30 1e30)
  and hi = ref (Math.v3 (-1e30) (-1e30) (-1e30)) in
  (* baked-frame shade cache: same posed mesh (identity)
     shaded once across frames and inst copies *)
  let shade_cache = ref [] in
  let shade_of (p : part) (m : Mesh.mesh) =
    match List.find_opt (fun ((m0 : Mesh.mesh), a0, _) ->
            (m0.Mesh.verts == m.Mesh.verts)
            && a0 = p.smooth_angle) !shade_cache with
    | Some (_, _, sh) -> sh
    | None ->
        let st0 = Unix.gettimeofday () in
        let sh = Export.shade
          ~even:(p.skin_bind = None && p.uv = None)
          ~crease:(if p.smooth_angle = 0. then 35.
                   else max p.smooth_angle 0.)
          ~smooth:p.smooth_angle m in
        shade_t := !shade_t +. (Unix.gettimeofday () -. st0);
        shade_cache := (m, p.smooth_angle, sh)
          :: (if List.length !shade_cache >= 128 then []
              else !shade_cache);
        sh in
  let no_bake = Sys.getenv_opt "BOB_NO_BAKE" <> None in
  (* animation bake + instancing: each unique source part's
     posed tris are extracted once; every copy is one instance
     record (range + material + 3x4) transformed in C.
     Frustum culling is per instance bbox in C. *)
  let src_ranges = ref [] in
  (* P0: one growable contiguous tri array (19 floats/tri),
     chunks written in place, no Array.concat copy *)
  let tri_cap = ref 65536 in
  let tri_arr = ref (Array.make (!tri_cap * 19) 0.) in
  let tri_total = ref 0 in
  let tri_ensure n =
    if !tri_total + n > !tri_cap then begin
      let cap = ref !tri_cap in
      while !tri_total + n > !cap do cap := !cap * 2 done;
      let a = Array.make (!cap * 19) 0. in
      Array.blit !tri_arr 0 a 0 (!tri_total * 19);
      tri_arr := a; tri_cap := !cap
    end in
  let inst_list = ref [] in
  let total_tris = ref 0 in
  List.iter (fun (_, p) ->
    let (src_p, xform) = match p.inst_src with
      | Some (sp, mat) when not no_bake -> (sp, mat)
      | _ -> (p, [|1.;0.;0.;0.; 0.;1.;0.;0.; 0.;0.;1.;0.|]) in
    match src_p.mesh with
    | None -> ()
    | Some m ->
        let mi = !mats_n in
        let (cr, cg, cb) = p.color in
        let (er, eg, eb) = p.emissive in
        let (c2r, c2g, c2b) = p.color2 in
        (* procedural material slots for the fast kernel:
           kind, scale (world 1/m), bump, rough_var.  Negative
           shader_scale is the preset fit form; |scale| is the
           large-part value (see fit_shader). *)
        let kind = shader_kind p.shader in
        let pscale =
          if kind = 44 || kind = 45 then p.shader_scale
          else if p.shader_scale < 0. then -. p.shader_scale
          else if p.shader_scale > 0. then p.shader_scale
          else 4. in
        let pbump =
          if p.bump > 0. then p.bump
          else if kind >= 13 then 0.45
          else if kind > 0 then 0.3 else 0. in
        let ((a0x,a0y,a0z),(a1x,a1y,a1z),(a2x,a2y,a2z)) = p.axes in
        let (ox,oy,oz) =
          (* part-frame origin for soft triplanar UV: bbox centre *)
          if List.mem kind [13;16;17;21;26;27;39;44;45] then
            (match src_p.mesh with
             | Some mm ->
                 let (lo,hi) = Mesh.bbox mm in
                 let c = Math.mul (Math.add lo hi) 0.5 in
                 (c.Math.x, c.Math.y, c.Math.z)
             | None -> (0.,0.,0.))
          else (0.,0.,0.) in
        mats := [| cr; cg; cb; p.metal; p.rough;
                   er; eg; eb; p.emit_str;
                   p.transmission; p.alpha;
                   c2r; c2g; c2b;
                   float_of_int kind; pscale; pbump;
                   (if kind = 44 || kind = 45 then
                      (match src_p.mesh with
                       | Some mm -> let (lo,hi) = Mesh.bbox mm in
                                    hi.Math.z -. lo.Math.z
                       | None -> 0.2)
                    else p.rough_var);
                   a0x;a0y;a0z; a1x;a1y;a1z; a2x;a2y;a2z;
                   ox;oy;oz;
                   p.clearcoat; p.sheen; p.ior; p.depth;
                   (let (ex,ey,ez) = p.edge in ex);
                   (let (_,ey,_) = p.edge in ey);
                   (let (_,_,ez) = p.edge in ez);
                   p.dirt |] :: !mats;
        incr mats_n;
        let (tstart, tcount) =
          match List.find_opt (fun (sp, _, _) -> sp == src_p)
                  !src_ranges with
          | Some (_, a, b) -> (a, b)
          | None ->
              let sh = shade_of src_p m in
              let nt = Array.length sh.Export.pos / 3 in
              tri_ensure nt;
              let chunk = !tri_arr in
              let coff = !tri_total * 19 in
              for i = 0 to nt - 1 do
                for k = 0 to 2 do
                  let q = sh.Export.pos.(i * 3 + k) in
                  let n = sh.Export.nrm.(i * 3 + k) in
                  let o = coff + i * 19 in
                  chunk.(o + k * 3) <- q.Math.x;
                  chunk.(o + k * 3 + 1) <- q.Math.y;
                  chunk.(o + k * 3 + 2) <- q.Math.z;
                  chunk.(o + 9 + k * 3) <- n.Math.x;
                  chunk.(o + 9 + k * 3 + 1) <- n.Math.y;
                  chunk.(o + 9 + k * 3 + 2) <- n.Math.z
                done;
                chunk.(coff + i * 19 + 18) <- float_of_int mi
              done;
              let a = !tri_total in
              tri_total := a + nt;
              src_ranges := (src_p, a, nt) :: !src_ranges;
              (a, nt) in
        total_tris := !total_tris + tcount;
        (* world bbox of this instance for framing/ground *)
        let (plo, phi) = Mesh.bbox m in
        List.iter (fun q0 ->
          let q = Math.v3
            (xform.(0)*.q0.Math.x +. xform.(1)*.q0.Math.y
             +. xform.(2)*.q0.Math.z +. xform.(3))
            (xform.(4)*.q0.Math.x +. xform.(5)*.q0.Math.y
             +. xform.(6)*.q0.Math.z +. xform.(7))
            (xform.(8)*.q0.Math.x +. xform.(9)*.q0.Math.y
             +. xform.(10)*.q0.Math.z +. xform.(11)) in
          lo := Math.vmin !lo q; hi := Math.vmax !hi q)
          [plo; phi;
           Math.v3 plo.Math.x plo.Math.y phi.Math.z;
           Math.v3 plo.Math.x phi.Math.y plo.Math.z;
           Math.v3 phi.Math.x plo.Math.y plo.Math.z;
           Math.v3 plo.Math.x phi.Math.y phi.Math.z;
           Math.v3 phi.Math.x plo.Math.y phi.Math.z;
           Math.v3 phi.Math.x phi.Math.y plo.Math.z];
        let ilo = ref (Math.v3 1e30 1e30 1e30)
        and ihi = ref (Math.v3 (-1e30) (-1e30) (-1e30)) in
        List.iter (fun q0 ->
          let q = Math.v3
            (xform.(0)*.q0.Math.x +. xform.(1)*.q0.Math.y
             +. xform.(2)*.q0.Math.z +. xform.(3))
            (xform.(4)*.q0.Math.x +. xform.(5)*.q0.Math.y
             +. xform.(6)*.q0.Math.z +. xform.(7))
            (xform.(8)*.q0.Math.x +. xform.(9)*.q0.Math.y
             +. xform.(10)*.q0.Math.z +. xform.(11)) in
          ilo := Math.vmin !ilo q; ihi := Math.vmax !ihi q)
          [plo; phi;
           Math.v3 plo.Math.x plo.Math.y phi.Math.z;
           Math.v3 plo.Math.x phi.Math.y plo.Math.z;
           Math.v3 phi.Math.x plo.Math.y plo.Math.z;
           Math.v3 plo.Math.x phi.Math.y phi.Math.z;
           Math.v3 phi.Math.x plo.Math.y phi.Math.z;
           Math.v3 phi.Math.x phi.Math.y plo.Math.z];
        inst_list := Array.concat
          [[| float_of_int tstart; float_of_int tcount;
              float_of_int mi |]; xform;
           [| !ilo.Math.x; !ilo.Math.y; !ilo.Math.z;
              !ihi.Math.x; !ihi.Math.y; !ihi.Math.z |]]
          :: !inst_list;
        (* fast hair: fur strands as ribbon tris (2/strand),
           deterministic area sampling of the source shade tris,
           capped; direction = normal*lift + lie, jitter hashed.
           Labelled approximation of the path strand BSDF. *)
        (match p.fur with
         | None -> ()
         | Some f ->
           let sh = shade_of src_p m in
           let nt = Array.length sh.Export.pos / 3 in
           let size = Math.len (Math.sub phi plo) in
           let flen = if f.fur_num.(0) > 0. then f.fur_num.(0)
                      else size *. 0.05 in
           let thick = if f.fur_num.(2) > 0. then f.fur_num.(2)
                       else flen /. 60. in
           let lift = f.fur_num.(3) in
           let lie = v3_of_vec f.fur_lie in
           let areas = Array.make nt 0. in
           let total_area = ref 0. in
           for i = 0 to nt - 1 do
             let a = sh.Export.pos.(i * 3)
             and b = sh.Export.pos.(i * 3 + 1)
             and c = sh.Export.pos.(i * 3 + 2) in
             let ar = 0.5 *. Math.len
               (Math.cross (Math.sub b a) (Math.sub c a)) in
             areas.(i) <- ar; total_area := !total_area +. ar
           done;
           let want = int_of_float
             (min 40000. (f.fur_num.(1) *. !total_area
                          /. max (flen *. thick) 1e-12 *. 0.6)) in
           if want > 0 && !total_area > 0. then begin
             let hmi = !mats_n in
             let (hr, hg, hb) = match f.fur_color with
               | Some c -> c | None -> p.color in
             mats := [| hr; hg; hb; 0.; 0.65;
                        0.; 0.; 0.; 0.; 0.; 1.;
                        hr; hg; hb; 0.; 4.; 0.; 0.;
                        1.;0.;0.; 0.;1.;0.; 0.;0.;1.; 0.;0.;0.;
                        0.; 0.; 1.45; 0.; 0.;0.;0.; 0. |] :: !mats;
             incr mats_n;
             tri_ensure (want * 2);
             let chunk = !tri_arr in
             let coff = !tri_total * 19 in
             let hash01 n =
               let x = sin (float_of_int n *. 127.1) *. 43758.5453 in
               x -. floor x in
             let cum = ref 0. and ti = ref 0 in
             for s = 0 to want - 1 do
               let target = (float_of_int s +. hash01 (s * 3 + 1))
                            /. float_of_int want *. !total_area in
               while !ti < nt - 1
                     && !cum +. areas.(!ti) < target do
                 cum := !cum +. areas.(!ti); incr ti
               done;
               let i = !ti in
               let a = sh.Export.pos.(i * 3)
               and b = sh.Export.pos.(i * 3 + 1)
               and c = sh.Export.pos.(i * 3 + 2) in
               let u = hash01 (s * 3 + 2) and v = hash01 (s * 3 + 3) in
               let (u, v) = if u +. v > 1. then (1. -. u, 1. -. v)
                            else (u, v) in
               let root = Math.add a
                 (Math.add (Math.mul (Math.sub b a) u)
                           (Math.mul (Math.sub c a) v)) in
               let n = Math.norm
                 (Math.add sh.Export.nrm.(i * 3)
                    (Math.add sh.Export.nrm.(i * 3 + 1)
                              sh.Export.nrm.(i * 3 + 2))) in
               let lift = 0.5 +. 0.5 *. lift in
               let dir = Math.norm
                 (Math.add (Math.mul n lift)
                           (Math.mul lie (1. -. lift))) in
               let tip = Math.add root (Math.mul dir flen) in
               let side0 = Math.cross dir (Math.v3 0. 0. 1.) in
               let side = Math.mul
                 (Math.norm (if Math.len side0 < 1e-6
                             then Math.v3 1. 0. 0. else side0))
                 (thick *. 0.5) in
               let rn = Math.norm (Math.cross side dir) in
               let pts = [| Math.sub root side; Math.add root side;
                            Math.sub tip side; Math.add tip side |] in
               List.iteri (fun t (i0, i1, i2) ->
                 let o = coff + (s * 2 + t) * 19 in
                 List.iteri (fun k q ->
                   chunk.(o + k * 3) <- q.Math.x;
                   chunk.(o + k * 3 + 1) <- q.Math.y;
                   chunk.(o + k * 3 + 2) <- q.Math.z;
                   chunk.(o + 9 + k * 3) <- rn.Math.x;
                   chunk.(o + 9 + k * 3 + 1) <- rn.Math.y;
                   chunk.(o + 9 + k * 3 + 2) <- rn.Math.z)
                   [ pts.(i0); pts.(i1); pts.(i2) ];
                 chunk.(o + 18) <- float_of_int hmi)
                 [ (0, 1, 2); (1, 3, 2) ]
             done;
             let a = !tri_total in
             tri_total := a + want * 2;
             total_tris := !total_tris + want * 2;
             inst_list := Array.concat
               [[| float_of_int a; float_of_int (want * 2);
                   float_of_int hmi |]; xform;
                [| !ilo.Math.x -. flen; !ilo.Math.y -. flen;
                   !ilo.Math.z -. flen;
                   !ihi.Math.x +. flen; !ihi.Math.y +. flen;
                   !ihi.Math.z +. flen |]]
               :: !inst_list
           end)) parts;
  let tris = Array.sub !tri_arr 0 (!tri_total * 19) in
  let insts = Array.concat (List.rev !inst_list) in
  let mats = Array.concat (List.rev !mats) in
  let have_parts = Array.length tris > 0 in
  if not have_parts then begin
    lo := Math.v3 (-1.) (-1.) 0.; hi := Math.v3 1. 1. 1.
  end;
  (match scene.held_bbox with
   | Some (hlo, hhi) -> lo := hlo; hi := hhi
   | None -> scene.held_bbox <- Some (!lo, !hi));
  let center = Math.mul (Math.add !lo !hi) 0.5 in
  let radius = max (Math.len (Math.sub !hi !lo) *. 0.5) 1e-3 in
  let aspect = float_of_int w /. float_of_int h in
  let (pos, target) =
    if scene.cam_set then
      (v3_of_vec scene.cam_at, v3_of_vec scene.cam_look)
    else begin
      let dir = Math.norm (match scene.view with
        | 1 -> Math.v3 0. (-1.) 0.
        | 2 -> Math.v3 0. 1. 0.
        | 3 -> Math.v3 (-1.) 0. 0.
        | 4 -> Math.v3 1. 0. 0.
        | 5 -> Math.v3 0. (-0.001) 1.
        | _ -> Math.v3 1. (-1.35) 0.95) in
      let half = scene.fov *. 0.5 *. Float.pi /. 180. in
      let fit = if aspect < 1.
                then atan (tan half *. aspect) else half in
      let dist = radius /. sin fit *. 1.08 in
      (Math.add center (Math.mul dir dist), center)
    end in
  let fwd = Math.norm (Math.sub target pos) in
  let right0 = Math.cross fwd (Math.v3 0. 0. 1.) in
  let right = if Math.len right0 < 1e-6 then Math.v3 1. 0. 0.
              else Math.norm right0 in
  let up = Math.norm (Math.cross right fwd) in
  (* upstream frame_camera close-in (was missing on the fast
     path: objects sat far smaller than in the traced picture) *)
  let pos = ref pos in
  let fast_ortho_h = ref (radius *. 1.1) in
  if not scene.cam_set && Array.length tris > 0
     && scene.frames <= 1 && scene.shutter <= 0. then begin
    let ty = tan (scene.fov *. 0.5 *. Float.pi /. 180.) *. 0.8 in
    let tx = ty *. aspect in
    let z = if scene.cam_ortho then Math.zero else fwd in
    let reach axis =
      let best = ref (-1e300) in
      let ninst = Array.length insts / 21 in
      for ii = 0 to ninst - 1 do
        let ib = ii * 21 in
        let tstart = int_of_float insts.(ib)
        and tcount = int_of_float insts.(ib + 1) in
        let xf k = insts.(ib + 3 + k) in
        for ti = tstart to tstart + tcount - 1 do
          let b = ti * 19 in
          for k = 0 to 2 do
            let qx = tris.(b + k * 3) and qy = tris.(b + k * 3 + 1)
            and qz = tris.(b + k * 3 + 2) in
            let q = Math.v3
              (xf 0 *. qx +. xf 1 *. qy +. xf 2 *. qz +. xf 3)
              (xf 4 *. qx +. xf 5 *. qy +. xf 6 *. qz +. xf 7)
              (xf 8 *. qx +. xf 9 *. qy +. xf 10 *. qz +. xf 11) in
            let v = Math.dot (Math.sub q center) axis in
            if v > !best then best := v
          done
        done
      done;
      !best in
    let r = reach (Math.sub right (Math.mul z tx)) in
    let l = reach (Math.sub (Math.neg right) (Math.mul z tx)) in
    let t = reach (Math.sub up (Math.mul z ty)) in
    let bb = reach (Math.sub (Math.neg up) (Math.mul z ty)) in
    fast_ortho_h := max ((r +. l) /. aspect) (t +. bb) /. 1.6;
    let dist =
      if scene.cam_ortho then Math.len (Math.sub target !pos)
      else max (max ((r +. l) /. tx) ((t +. bb) /. ty) *. 0.5)
               (radius *. 0.01) in
    pos := Math.sub
      (Math.add center
         (Math.add (Math.mul right ((r -. l) *. 0.5))
                   (Math.mul up ((t -. bb) *. 0.5))))
      (Math.mul fwd dist)
  end;
  let pos = !pos in
  (match scene.held_view with
   | Some _ -> ()
   | None -> scene.held_view <- Some
       (Math.norm (Math.v3 fwd.Math.x (fwd.Math.y +. 1e-9) 0.)));
  let own = scene.rlights <> [] in
  let has_sun = scene.rworld.Render.sun_strength > 0.
    || List.exists (fun l -> l.Render.kind = Render.Sun)
         scene.rlights in
  let sky_default = not scene.world_set in
  let studio = scene.studio || (sky_default && not has_sun) in
  let rig =
    if scene.studio || (studio && not own) then begin
      let r = max radius 0.1 in
      let mk (ax, ay, az) power size color =
        let off = Math.v3 ax ay az in
        let lpos = Math.add center (Math.mul off r) in
        { (Render.mk_light Render.Area lpos
             (Math.norm (Math.sub center lpos)) color
             (power *. r *. r))
          with Render.size = size *. r; angle = 60.; blend = 0.2;
               soft = 1 } in
      if scene.photo then
        [mk (-2.3, 0.3, 1.6) 110. 1.7 (Math.v3 1. 0.88 0.74);
         mk (1.8, 2.6, 1.6) 14. 1.4 (Math.v3 0.8 0.9 1.)]
      else
        [mk (-2.6, -2.0, 2.6) 120. 2.0 (Math.v3 1. 0.97 0.92);
         mk (3.0, -1.6, 1.2) 3. 2.0 (Math.v3 0.88 0.93 1.);
         mk (0.6, 3.0, 2.4) 40. 1.6 (Math.v3 1. 1. 1.)]
    end else [] in
  let lights = scene.rlights @ rig in
  let lights =
    if scene.rworld.Render.sun_strength > 0.
       && not (List.exists (fun l -> l.Render.kind = Render.Sun)
                 scene.rlights)
    then lights @ [{ (Render.mk_light Render.Sun Math.zero
                        (Math.neg scene.rworld.Render.sun_dir)
                        (v3_of_vec scene.sun_color)
                        scene.rworld.Render.sun_strength)
                     with Render.radius = scene.sun_size;
                          camera = true }]
    else lights in
  scene.lights_count <- List.length lights;
  let lights_arr = Array.concat (List.map (fun l ->
    [| (match l.Render.kind with
        | Render.Sun -> 0. | Render.Area -> 1.
        | Render.Point -> 2. | Render.Spot -> 3.);
       l.Render.pos.Math.x; l.Render.pos.Math.y; l.Render.pos.Math.z;
       l.Render.dir.Math.x; l.Render.dir.Math.y; l.Render.dir.Math.z;
       l.Render.color.Math.x; l.Render.color.Math.y;
       l.Render.color.Math.z;
       l.Render.power; l.Render.size; l.Render.size2;
       l.Render.angle; l.Render.radius;
       float_of_int l.Render.soft; l.Render.blend |]) lights) in
  let world =
    if studio && sky_default then
      let top = if own then 0.25 else 0.03 in
      let hor = if own then 0.55 else 0.38 in
      let (top, hor) = if scene.photo then (0.15, 0.35)
                       else (top, hor) in
      let (gx, _, _) = scene.ground_color in
      let sweep =
        if shader_kind scene.ground_shader = 0 && gx = 0.6
           && List.for_all (fun p -> p = None)
                scene.ground_tex_paths
        then let c = Math.mul (Math.add !lo !hi) 0.5 in
             { c with Math.z = Math.len (Math.sub !hi !lo) *. 0.5 }
        else Math.zero in
      { scene.rworld with Render.top = Math.v3 top top top;
        horizon = Math.v3 hor hor hor;
        bottom = Math.v3 hor hor hor; sweep; room = Math.zero }
    else scene.rworld in
  let ground_on = scene.ground_on && not scene.transparent in
  let gz = match scene.ground_z with
    | Some z -> z | None -> !lo.Math.z in
  let gcol = if studio && sky_default
                && scene.ground_color = (0.6, 0.6, 0.62)
                && (scene.studio || not own)
             then (if scene.photo then (0.27, 0.24, 0.21)
                   else (0.42, 0.42, 0.42))
             else scene.ground_color in
  let (gcr, gcg, gcb) = gcol in
  (* upstream meter(): fast pictures are metered from the drawn
     rows themselves; gain held across frames *)
  let (meter_low, meter_top) =
    if scene.exposure_set
       || List.mem scene.tonemap ["none"; "linear"; "standard"]
    then (scene.gain <- 1.; (-1., -1.))
    else if scene.gain > 0. then (-1., -1.)
    else if not studio then (0., 0.4)
    else if own then (0.2, 0.4)
    else if scene.photo then (0.27, 0.27)
    else (0.45, 0.45) in
  let exposure = (2. ** scene.exposure)
    *. (if meter_top >= 0. then 1.
        else if scene.gain > 0. then scene.gain else 1.) in
  let nthreads = if !Render.threads_want > 0
                 then min !Render.threads_want 16
                 else min (Render.core_count ()) 16 in
  let (sky_w, sky_h, sky_px) = sky_pixels () in
  let params = [|
    float_of_int w; float_of_int h;
    pos.Math.x; pos.Math.y; pos.Math.z;
    right.Math.x; right.Math.y; right.Math.z;
    up.Math.x; up.Math.y; up.Math.z;
    fwd.Math.x; fwd.Math.y; fwd.Math.z;
    tan (scene.fov *. Float.pi /. 360.); aspect;
    (if scene.cam_ortho then (if scene.cam_ortho_h > 0. then scene.cam_ortho_h else !fast_ortho_h) else 0.);
    gz; (if ground_on then 1. else 0.); gcr; gcg; gcb;
    scene.ground_rough;
    world.Render.top.Math.x; world.Render.top.Math.y;
    world.Render.top.Math.z;
    world.Render.horizon.Math.x; world.Render.horizon.Math.y;
    world.Render.horizon.Math.z;
    world.Render.bottom.Math.x; world.Render.bottom.Math.y;
    world.Render.bottom.Math.z;
    world.Render.strength;
    world.Render.sun_dir.Math.x; world.Render.sun_dir.Math.y;
    world.Render.sun_dir.Math.z;
    world.Render.sun_strength;
    (let (r, g, b) = scene.sun_color in r);
    (let (_, g, _) = scene.sun_color in g);
    (let (_, _, b) = scene.sun_color in b);
    exposure; (if scene.transparent then 1. else 0.);
    float_of_int nthreads; 1.0;
    float_of_int sky_w; float_of_int sky_h;
    scene.hdri_rot /. 360.; scene.skybox_strength;
    scene.cam_shift_y;
    world.Render.sweep.Math.x; world.Render.sweep.Math.y;
    world.Render.sweep.Math.z;
    meter_low; meter_top; 0. |] in
  let ch = if scene.transparent then 4 else 3 in
  let img = Bytes.create (w * h * ch) in
  if Sys.getenv_opt "BOB_PREP_TIMING" <> None then
    Printf.eprintf "prep total=%.0fms shade=%.0fms parts=%d tris=%d\n%!"
      ((Unix.gettimeofday () -. prep_t0) *. 1000.)
      (!shade_t *. 1000.) (List.length parts) !total_tris;
  fast_render_c tris mats lights_arr params img insts sky_px;
  if params.(54) > 0. then scene.gain <- params.(54);
  scene.render_stats <- Printf.sprintf
    "render %dx%d drawn (--fast) spp=%d bounces=%d tris=%d lights=%d threads=%d bvh=0.0ms trace=%.1fms denoise=0.0ms"
    w h (max 1 scene.spp * scene.stats_spp_mul) scene.bounces
    !total_tris scene.lights_count nthreads
    ((Unix.gettimeofday () -. t0) *. 1000.);
  (w, h, img)
(* shape-first mesh view (src/wireframe.ml): flat clay fill +
   polygon edges + silhouette, no material/light/AO cost.
   render(wire="wire"|"overlay"|"solid", hidden=true,
   wire_step=1) or CLI --wire/--overlay/--xray. *)
let render_wire () =
  let t0 = Unix.gettimeofday () in
  let (w, h) = scene.render_size in
  let parts = List.filter_map (fun (_, p) ->
    match p.mesh with
    | Some m when m.Mesh.faces <> [] -> Some (m, p.color)
    | _ -> None) (render_parts ()) in
  if parts = [] then
    failwith "wire view: no part has a mesh to draw";
  let (blo, bhi) =
    List.fold_left (fun (lo, hi) (m, _) ->
      let (a, b) = Mesh.bbox m in
      (Math.vmin lo a, Math.vmax hi b))
      (Math.v3 1e30 1e30 1e30, Math.v3 (-1e30) (-1e30) (-1e30))
      parts in
  let center = Math.mul (Math.add blo bhi) 0.5 in
  let radius = max (Math.len (Math.sub bhi blo) *. 0.5) 1e-3 in
  let (eye, look) =
    if scene.cam_set then
      (let (x,y,z) = scene.cam_at in Math.v3 x y z),
      (let (x,y,z) = scene.cam_look in Math.v3 x y z)
    else begin
      let dir = Math.norm (match scene.view with
        | 1 -> Math.v3 0. (-1.) 0. | 2 -> Math.v3 0. 1. 0.
        | 3 -> Math.v3 (-1.) 0. 0. | 4 -> Math.v3 1. 0. 0.
        | 5 -> Math.v3 0. (-0.001) 1.
        | _ -> Math.v3 1. (-1.35) 0.95) in
      let half = scene.fov *. 0.5 *. Float.pi /. 180. in
      let aspect = float_of_int w /. float_of_int h in
      let fit = if aspect < 1. then atan (tan half *. aspect)
                else half in
      let dist = radius /. sin fit *. 1.08 in
      (Math.add center (Math.mul dir dist), center)
    end in
  let ortho_h =
    if scene.cam_ortho
    then (if scene.cam_ortho_h > 0. then scene.cam_ortho_h
          else radius *. 1.1)
    else 0. in
  let mode = match Wireframe.mode_of_string scene.wire with
    | Some m -> m | None -> Wireframe.Overlay in
  let (w, h, img, tris, edges) = Wireframe.render ~w ~h
    ~cam_at:(eye.Math.x, eye.Math.y, eye.Math.z)
    ~cam_look:(look.Math.x, look.Math.y, look.Math.z)
    ~fov:scene.fov ~ortho_h ~shift_y:scene.cam_shift_y ~parts
    { Wireframe.mode; hidden = scene.wire_hidden;
      step = scene.wire_step; silhouette = true } in
  scene.render_stats <- Printf.sprintf
    "render %dx%d wire=%s hidden=%b tris=%d edges=%d trace=%.1fms"
    w h (Wireframe.string_of_mode mode) scene.wire_hidden
    tris edges ((Unix.gettimeofday () -. t0) *. 1000.);
  (w, h, img)
(* gated pipeline (src/gate.ml): camera/layout/sketch>=95/
   coarse>=95/detail/material.  gate(spec=,ref=,stage=) in a
   script enforces it after eval, before any render. *)
let read_file_text path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in close_in ic; s
let gate_run ~spec_path ~ref_path ~stage =
  let spec = Gate.parse_spec_text (read_file_text spec_path) in
  let img = if ref_path = "" then None
    else Some (Gate.read_ppm_text (read_file_text ref_path)) in
  let model = List.filter_map (fun (name, p) ->
    match p.mesh with
    | Some m when m.Mesh.faces <> [] ->
        let (lo, hi) = Mesh.bbox m in
        Some { Gate.name;
               bbox = { Gate.lo = (lo.Math.x, lo.Math.y, lo.Math.z);
                        hi = (hi.Math.x, hi.Math.y, hi.Math.z) };
               tris = List.concat_map (fun f -> let vs = List.map (fun i -> let v = m.Mesh.verts.(i) in (v.Math.x, v.Math.y, v.Math.z)) f in let rec fan = function a :: b :: (c :: _ as tl) -> (a,b,c) :: fan (a::tl) | _ -> [] in fan vs) m.Mesh.faces }
    | _ -> None) scene.parts in
  Gate.run ~stage ~spec ~model ~img
let render () =
  scene.lights_count <- List.length scene.rlights;
  if scene.wire <> "" then render_wire ()
  else if scene.fast then render_fast ()
  else
  let legacy = List.exists (fun (_, p) -> p.mesh = None) (render_parts ()) in
  if legacy then begin
    let t0 = Unix.gettimeofday () in
    let img = render_legacy () in
    let (w, h) = scene.render_size in
    scene.render_stats <- Printf.sprintf
      "render %dx%d spp=%d bounces=%d tris=%d lights=%d threads=%d bvh=0.0ms trace=%.1fms denoise=0.0ms"
      w h (max 1 scene.spp * scene.stats_spp_mul) scene.bounces
      (Array.length !scene_tris_cache) scene.lights_count 1
      ((Unix.gettimeofday () -. t0) *. 1000.);
    img
  end else begin
    let (w, h) = scene.render_size in
    (* P0 contiguous scene prep: mats/extras/images/like_info
       accumulate reversed with O(1) cons + incremental counts
       (no quadratic @ append, no List.length per part); tris/
       uvs/rest/edges fill preallocated growable arrays in
       final order (no per-tri Array.sub, no List.rev/concat). *)
    let mats = ref [] in
    let mats_n = ref 0 in
    let extras = ref [] in
    let images = ref [] in
    let images_n = ref 0 in
    let image_cache = ref [] in
    (* upstream load_images: pictures load here, errors raise;
       ti slots are 1-based into the image list, deduped by path *)
    let image_index srgb path =
      match List.find_opt (fun (p0, s0, _) -> p0 = path && s0 = srgb)
              !image_cache with
      | Some (_, _, i) -> i
      | None ->
          let (iw, ih, px) = load_picture ~srgb path in
          images := Render.with_mips { Render.iw; ih; ipx = px } :: !images;
          incr images_n;
          let i = !images_n in
          image_cache := (path, srgb, i) :: !image_cache; i in
    let ti_of_paths paths =
      let ti = [|0;0;0;0;0;0|] in
      List.iteri (fun k path ->
        match path with
        | Some path when k < 6 -> ti.(k) <- image_index (k = 0) path
        | None -> ()) paths;
      ti in
      let dummy_tri = { Render.p0 = Math.zero; e1 = Math.zero;
                        e2 = Math.zero; n0 = Math.zero;
                        n1 = Math.zero; n2 = Math.zero; mat = 0 } in
    let dummy3 = (Math.zero, Math.zero, Math.zero) in
    let tri_cap = ref 65536 in
    let tri_n = ref 0 in
    let tris_arr = ref (Array.make !tri_cap dummy_tri) in
    let tri_uvs_arr = ref (Array.make !tri_cap dummy3) in
    let tri_rest_arr = ref (Array.make !tri_cap dummy3) in
    let tri_edges_arr = ref (Array.make (!tri_cap * 9) 0.) in
    let tri_ensure n =
      if !tri_n + n > !tri_cap then begin
        let cap = ref !tri_cap in
        while !tri_n + n > !cap do cap := !cap * 2 done;
        let grow arr dummy =
          let a = Array.make !cap dummy in
          Array.blit arr 0 a 0 !tri_n; a in
        tris_arr := grow !tris_arr dummy_tri;
        tri_uvs_arr := grow !tri_uvs_arr dummy3;
        tri_rest_arr := grow !tri_rest_arr dummy3;
        let e = Array.make (!cap * 9) 0. in
        Array.blit !tri_edges_arr 0 e 0 (!tri_n * 9);
        tri_edges_arr := e;
        tri_cap := !cap
      end in
    (* differ() inputs per material, in mat order:
       (like key, vary, transmission, emissive max, kind, metallic) *)
    let like_info = ref [] in
    let first_tri = ref 0 in
    (* instancing at prep level: parts sharing one mesh object
       (inst copies, repeated dots/hair cards) shade once;
       topology work is not repeated per copy *)
    let shade_cache = ref [] in
    let prep_t = Array.make 6 0. in
    let prep_wall0 = Unix.gettimeofday () in
    let prep_stage name =
      if Sys.getenv_opt "BOB_PREP_TIMING" <> None then
        Printf.printf "prepstage %s %.3fs\n%!" name
          (Unix.gettimeofday () -. prep_wall0) in
    let prep_mark i t0 =
      prep_t.(i) <- prep_t.(i) +. (Unix.gettimeofday () -. t0) in
    let lo = ref (Math.v3 1e30 1e30 1e30)
    and hi = ref (Math.v3 (-1e30) (-1e30) (-1e30)) in
    let unit = Export.unit_mm scene.unit /. 1000. in
    List.iter (fun (_, p) ->
      let kind = shader_kind p.shader in
      (* upstream render.rt render() per part: shade, at_rest,
         extent of the rest verts, edges, uv records, rest
         records, tris, comb, pieces (per-shell materials with
         their own fit/grain), differ after all parts *)
      let turns =
        p.fur <> None
        || (List.for_all (fun t -> t = None) p.tex_paths
            && (if kind = 0 then
                  p.fin > 1 || p.brush > 0 || p.wear > 0.
                  || p.rough_var > 0.
                else if kind = Render.sh_brick
                        || kind = Render.sh_windows then
                  (let (_, _, (_, _, azz)) = p.axes in azz = 1.)
                else if kind = Render.sh_gradient
                        || kind = Render.sh_alpine
                        || kind = Render.sh_ripple then false
                else true)) in
      let pt0 = Unix.gettimeofday () in
      let sh = match p.mesh with
        | Some m ->
          (match List.find_opt (fun (m0, a0, _) ->
                   m0 == m && a0 = p.smooth_angle) !shade_cache with
           | Some (_, _, sh) -> Some sh
           | None ->
             let sh = Export.shade
               ~even:(p.skin_bind = None && p.uv = None)
               ~crease:(if p.smooth_angle = 0. then 35.
                        else max p.smooth_angle 0.)
               ~smooth:p.smooth_angle m in
             shade_cache := (m, p.smooth_angle, sh) :: !shade_cache;
             Some sh)
        | None -> None in
      (* upstream at_rest (render.rt:3599): rest verts projected
         into the turned axes, face middles after the verts;
         empty (None here) when neither bind nor turn *)
      let rest_verts = match p.mesh, sh with
        | Some m, Some sh ->
          let nverts = Array.length m.Mesh.verts in
          let bind =
            match p.skin_bind with
            | Some b when b.Rig.mark = Rig.mark m.Mesh.verts 0L ->
                Some (b, false)
            | Some b when p.fur <> None
                          && Array.length b.Rig.rest = nverts ->
                Some (b, true)
            | _ -> None in
          let ax =
            if turns && (match bind with
                         | Some (_, furry) -> not furry
                         | None -> true)
            then p.axes
            else ((1.,0.,0.),(0.,1.,0.),(0.,0.,1.)) in
          if bind = None
             && ax = ((1.,0.,0.),(0.,1.,0.),(0.,0.,1.))
          then None
          else begin
            let (a0, a1, a2) = ax in
            let proj q =
              let d (ux, uy, uz) =
                q.Math.x *. ux +. q.Math.y *. uy
                +. q.Math.z *. uz in
              Math.v3 (d a0) (d a1) (d a2) in
            let maxk = Array.fold_left max (nverts - 1)
                         sh.Export.idx in
            let x = Array.make (maxk + 1) Math.zero in
            for i = 0 to nverts - 1 do
              x.(i) <- proj
                (match bind with
                 | Some (b, _) when i < Array.length b.Rig.rest ->
                     b.Rig.rest.(i).Rig.p
                 | _ -> m.Mesh.verts.(i))
            done;
            Array.iteri (fun j k ->
              if k >= nverts then x.(k) <- proj sh.Export.pos.(j))
              sh.Export.idx;
            Some x
          end
        | _ -> None in
      let bent = rest_verts <> None in
      let (plo, phi) = match rest_verts, p.mesh with
        | Some vs, _ ->
          Array.fold_left (fun (l, h) q ->
            (Math.vmin l q, Math.vmax h q))
            (Math.v3 1e30 1e30 1e30,
             Math.v3 (-1e30) (-1e30) (-1e30)) vs
        | None, Some m -> Mesh.bbox m
        | None, None -> (Math.zero, Math.zero) in
      let size = Math.len (Math.sub phi plo) in
      let ti = ti_of_paths p.tex_paths in
      let fin =
        if scene.photo && p.fin = 0 then
          let (er,eg,eb) = p.emissive in
          if p.transmission > 0. || max er (max eg eb) > 0.
             || p.alpha < 1.
             || not (p.shader = "" || p.shader = "marble") then 0
          else if p.sheen >= 1. then 3 else 2
        else p.fin in
      (* per-corner UVs from the soup (upstream uvs(): the
         picture looked up on the current triangles, z=0 where
         there was none); tscale<0 selects the sheet lookup *)
      let part_uvs = match p.mesh with
        | Some m when p.use_uv ->
          (match soup_of_part p with
           | Some soup ->
             let corners = Mesh.uv_soup_corners m soup in
             if Array.length corners
                = 3 * List.length (snd (Mesh.tri_mesh m))
             then Some corners else None
           | None -> None)
        | _ -> None in
      let extra_tscale =
        if part_uvs <> None then -1. else p.tex_scale in
      let fur = match p.fur with
        | None -> None
        | Some f ->
            let fc = match f.fur_color with
              | Some c -> v3_of_vec c | None -> Math.v3 (-1.) (-1.) (-1.) in
            let ft = match f.fur_tip with
              | Some c -> v3_of_vec c | None -> Math.v3 (-1.) (-1.) (-1.) in
            Some (Render.comb_fur
              { Render.num = Array.copy f.fur_num;
                lie = v3_of_vec f.fur_lie; fcolor = fc; ftip = ft;
                mid = Math.zero; first = 0 } plo phi !first_tri) in
      (* upstream fx.x: mat round, else render round, else auto
         min(size*0.008, 0.005/unit + size*0.002) for smooth
         non-transmissive parts under 150k indices *)
      let round_fx =
        if p.round_fx <> 0. then p.round_fx
        else if scene.render_round <> 0. then scene.render_round
        else if p.smooth_angle >= 0. && p.transmission <= 0.
                && (match sh with
                    | Some sh -> Array.length sh.Export.pos < 150000
                    | None -> false)
        then min (size *. 0.008)
               (0.005 /. unit +. size *. 0.002)
        else 0. in
      prep_mark 0 pt0;
      let pt1 = Unix.gettimeofday () in
      (* upstream pieces() (render.rt:3462): one material per
         shell piece (cap 4096, later pieces share the last),
         piece box from the rest tris when bent, grain from the
         longest face edge in rest space, fit per piece size *)
      let base_mi = !mats_n in
      let ntris = match sh with
        | Some sh -> Array.length sh.Export.pos / 3 | None -> 0 in
      let piece_mat = Array.make ntris base_mi in
      let piece_count = ref [] in (* reversed, per piece *)
      let piece_lo = ref [] and piece_hi = ref [] in
      let piece_grain = ref [] in
      (match p.mesh, sh with
       | Some m, Some sh when ntris > 0 ->
         let nids = Array.fold_left max 0 sh.Export.idx + 1 in
         let root = Array.init nids Fun.id in
         let rec find i =
           if root.(i) = i then i
           else (root.(i) <- find root.(i); root.(i)) in
         for i = 0 to ntris - 1 do
           let a = find sh.Export.idx.(i*3)
           and b = find sh.Export.idx.(i*3+1)
           and c = find sh.Export.idx.(i*3+2) in
           root.(b) <- a; root.(c) <- a
         done;
         let slot = Array.make nids 0 in
         let npieces = ref 0 in
         let counts = Array.make 4096 0 in
         let los = Array.make 4096 (Math.v3 1e300 1e300 1e300) in
         let his = Array.make 4096
                     (Math.v3 (-1e300) (-1e300) (-1e300)) in
         let grains = Array.make 4096 Math.zero in
         for i = 0 to ntris - 1 do
           let r = find sh.Export.idx.(i*3) in
           if slot.(r) = 0 then begin
             if !npieces < 4096 then incr npieces;
             slot.(r) <- base_mi + !npieces
           end;
           let k = slot.(r) - 1 - base_mi in
           piece_mat.(i) <- base_mi + k;
           counts.(k) <- counts.(k) + 1;
           let corner j = match rest_verts with
             | Some vs -> vs.(sh.Export.idx.(i*3+j))
             | None -> sh.Export.pos.(i*3+j) in
           let a = corner 0 and b = corner 1 and c = corner 2 in
           los.(k) <- Math.vmin los.(k)
                        (Math.vmin a (Math.vmin b c));
           his.(k) <- Math.vmax his.(k)
                        (Math.vmax a (Math.vmax b c))
         done;
         let grain = kind = Render.sh_wood
                     || kind = Render.sh_marble
                     || fin = 3 in
         if grain then begin
           let vs = match rest_verts with
             | Some vs -> vs | None -> m.Mesh.verts in
           List.iter (fun f ->
             match List.rev f with
             | a0 :: _ when a0 < nids ->
               let s = slot.(find a0) in
               if s <> 0 then begin
                 let k = s - 1 - base_mi in
                 let a = ref a0 in
                 List.iter (fun b ->
                   if b < Array.length vs && !a < Array.length vs
                   then begin
                     let e = Math.sub vs.(b) vs.(!a) in
                     if Math.dot e e
                        > Math.dot grains.(k) grains.(k) *. 1.001
                     then grains.(k) <- e
                   end;
                   a := b) f
               end
             | _ -> ()) m.Mesh.faces
         end;
         for k = !npieces - 1 downto 0 do
           piece_count := counts.(k) :: !piece_count;
           piece_lo := los.(k) :: !piece_lo;
           piece_hi := his.(k) :: !piece_hi;
           piece_grain := grains.(k) :: !piece_grain
         done
       | _ ->
         piece_count := [0];
         piece_lo := [plo]; piece_hi := [phi];
         piece_grain := [Math.zero]);
      let grain = kind = Render.sh_wood
                  || kind = Render.sh_marble
                  || fin = 3 in
      let at_center = Math.mul (Math.add plo phi) 0.5 in
      let at_half = (phi.Math.z -. plo.Math.z) *. 0.5 in
      List.iteri (fun k count ->
        let plo_k = List.nth !piece_lo k
        and phi_k = List.nth !piece_hi k in
        let d = Math.sub phi_k plo_k in
        let x = Math.norm (List.nth !piece_grain k) in
        let (fscale, fbump, fsss, fin_k) =
          fit_shader kind p.shader_scale p.bump p.sss
            p.sss_radius (Math.len d) in
        let (er, eg, eb) = p.emissive in
        mats := { Render.base = v3_of_vec p.color;
          metallic = p.metal; rough = p.rough;
          transmission = p.transmission; ior = p.ior;
          clearcoat = p.clearcoat; sheen = p.sheen;
          emit = Math.v3 (er *. p.emit_str) (eg *. p.emit_str)
                   (eb *. p.emit_str);
          alpha = p.alpha; depth = p.depth; cc_a = 0.0025; sss_w = 1. }
          :: !mats;
        incr mats_n;
        let like =
          if count < 8 then 0L
          else Int64.logxor
                 (Int64.shift_left (Int64.of_int count) 32)
                 (Int64.of_float
                    (let (cr, cg, cb) = p.color in
                     cr *. 1e6 +. cg *. 1e8 +. cb *. 1e9)) in
        like_info := (like, p.vary, p.transmission,
              max er (max eg eb), kind, p.metal) :: !like_info;
        let center = Math.mul (Math.add plo_k phi_k) 0.5 in
        let (center, grain_x, grain_up, snow) =
          if not grain then
            (at_center, Math.v3 1. 0. 0., Math.v3 0. 0. 1.,
             p.snow)
          else begin
            let thin = ref 1e300 and wide = ref 0. in
            let up = ref (Math.v3 0. 0. 1.) in
            List.iter (fun (axis, w, c) ->
              if abs_float c < 0.7 then begin
                wide := max !wide w;
                if w < !thin *. 0.999 then
                  (up := axis; thin := w)
              end)
              [(Math.v3 1. 0. 0., d.Math.x, x.Math.x);
               (Math.v3 0. 1. 0., d.Math.y, x.Math.y);
               (Math.v3 0. 0. 1., d.Math.z, x.Math.z)];
            let snow =
              if kind = Render.sh_wood && p.snow = 0.
                 && p.shader_scale < 0. && !wide *. unit > 0.3
              then -0.11 /. unit else p.snow in
            (center, x, !up, snow)
          end in
        extras := { Render.default_extra with
          Render.shader = kind; color2 = v3_of_vec p.color2;
          shader_scale = fscale; bump = fbump;
          center; half_height = at_half;
          sss = fsss; sss_color = v3_of_vec p.sss_color;
          sss_radius = v3_of_vec p.sss_radius;
          snow; lit = p.lit; fin; fin_k; wear = p.wear;
          rough_var = p.rough_var; round_fx; grain_x; grain_up;
          emissive = v3_of_vec p.emissive;
          emission_strength = p.emit_str; ti;
          tscale = extra_tscale; fur;
          dirt = p.dirt; rest = bent;
          edge = v3_of_vec p.edge;
          aniso = p.aniso; brush = p.brush;
          uv_axes = (let ((a,b,c),(d,e,f),(g,h,i)) = p.axes in
                     (Math.v3 a b c, Math.v3 d e f,
                      Math.v3 g h i)) } :: !extras)
        !piece_count;
      prep_mark 1 pt1;
      let pt2 = Unix.gettimeofday () in
      match p.mesh, sh with
      | Some m, Some sh ->
        let n = ntris in
        (* upstream edges: neighbour face normal across a hard
           edge (dot < cos(max(crease,1)deg)), per tri opposite
           corner; only when round_fx>0 or fur *)
        let part_edges = Array.make (n * 9) 0. in
        if round_fx > 0. || p.fur <> None then begin
          let fnr i =
            Math.norm (Math.cross
              (Math.sub sh.Export.pos.(i*3+1) sh.Export.pos.(i*3))
              (Math.sub sh.Export.pos.(i*3+2) sh.Export.pos.(i*3))) in
          let crease = if p.smooth_angle = 0. then 35.
                       else max p.smooth_angle 0. in
          let cs = cos (max crease 1. *. Float.pi /. 180.) in
          let keys = Array.init (n * 3) (fun e ->
            let a = sh.Export.idx.(e/3*3 + (e mod 3 + 1) mod 3)
            and b = sh.Export.idx.(e/3*3 + (e mod 3 + 2) mod 3) in
            Int64.(logor (shift_left (of_int (Stdlib.min a b)) 32)
                     (of_int (Stdlib.max a b)))) in
          let ord = Array.init (n * 3) Fun.id in
          (* stable LSD radix sort by key (8x8-bit counting
             passes): same order as Array.stable_sort on keys,
             no comparison-closure cost over 3n edges *)
          let ord2 = Array.make (n * 3) 0 in
          let counts = Array.make 256 0 in
          let src = ref ord and dst = ref ord2 in
          for pass = 0 to 7 do
            Array.fill counts 0 256 0;
            let shift = pass * 8 in
            for j = 0 to n * 3 - 1 do
              let k = Int64.to_int
                (Int64.logand
                   (Int64.shift_right_logical
                      keys.(!src.(j)) shift) 0xffL) in
              counts.(k) <- counts.(k) + 1
            done;
            let sum = ref 0 in
            for k = 0 to 255 do
              let c = counts.(k) in
              counts.(k) <- !sum; sum := !sum + c
            done;
            for j = 0 to n * 3 - 1 do
              let e = !src.(j) in
              let k = Int64.to_int
                (Int64.logand
                   (Int64.shift_right_logical keys.(e) shift)
                   0xffL) in
              !dst.(counts.(k)) <- e;
              counts.(k) <- counts.(k) + 1
            done;
            let tmp = !src in src := !dst; dst := tmp
          done;
          let ord = !src in
          let put e nv =
            part_edges.(e/3*9 + e mod 3*3) <- nv.Math.x;
            part_edges.(e/3*9 + e mod 3*3 + 1) <- nv.Math.y;
            part_edges.(e/3*9 + e mod 3*3 + 2) <- nv.Math.z in
          for j = 0 to n * 3 - 2 do
            let e1 = ord.(j) and e2 = ord.(j + 1) in
            if keys.(e1) = keys.(e2) then begin
              let n1 = fnr (e1 / 3) and n2 = fnr (e2 / 3) in
              if Math.dot n1 n2 < cs then (put e1 n2; put e2 n1)
            end
          done
        end;
        prep_mark 2 pt2;
        let pt3 = Unix.gettimeofday () in
        tri_ensure n;
        let base = !tri_n in
        Array.blit part_edges 0 !tri_edges_arr (base * 9) (n * 9);
        (* inline bbox accumulation in floats: no v3 allocs/tri *)
        let lox = ref !lo.Math.x and loy = ref !lo.Math.y
        and loz = ref !lo.Math.z and hix = ref !hi.Math.x
        and hiy = ref !hi.Math.y and hiz = ref !hi.Math.z in
        let pos = sh.Export.pos and nrm = sh.Export.nrm in
        let idx = sh.Export.idx in
        for i = 0 to n - 1 do
          let a = pos.(i*3) and b = pos.(i*3+1)
          and c = pos.(i*3+2) in
          if a.Math.x < !lox then lox := a.Math.x;
          if b.Math.x < !lox then lox := b.Math.x;
          if c.Math.x < !lox then lox := c.Math.x;
          if a.Math.y < !loy then loy := a.Math.y;
          if b.Math.y < !loy then loy := b.Math.y;
          if c.Math.y < !loy then loy := c.Math.y;
          if a.Math.z < !loz then loz := a.Math.z;
          if b.Math.z < !loz then loz := b.Math.z;
          if c.Math.z < !loz then loz := c.Math.z;
          if a.Math.x > !hix then hix := a.Math.x;
          if b.Math.x > !hix then hix := b.Math.x;
          if c.Math.x > !hix then hix := c.Math.x;
          if a.Math.y > !hiy then hiy := a.Math.y;
          if b.Math.y > !hiy then hiy := b.Math.y;
          if c.Math.y > !hiy then hiy := c.Math.y;
          if a.Math.z > !hiz then hiz := a.Math.z;
          if b.Math.z > !hiz then hiz := b.Math.z;
          if c.Math.z > !hiz then hiz := c.Math.z;
          let e1 = Math.sub b a and e2 = Math.sub c a in
          !tris_arr.(base + i) <- { Render.p0 = a; e1; e2;
                    n0 = nrm.(i*3);
                    n1 = nrm.(i*3+1);
                    n2 = nrm.(i*3+2);
                    mat = piece_mat.(i) };
          (match part_uvs with
           | Some uvs ->
             let corner k =
               if i*3+k < Array.length uvs then uvs.(i*3+k)
               else Math.zero in
             !tri_uvs_arr.(base + i) <-
               (corner 0, corner 1, corner 2)
           | None -> !tri_uvs_arr.(base + i) <- dummy3);
          !tri_rest_arr.(base + i) <- (match rest_verts with
            | Some vs ->
              (vs.(idx.(i*3)), vs.(idx.(i*3+1)), vs.(idx.(i*3+2)))
            | None -> dummy3)
        done;
        lo := Math.v3 !lox !loy !loz;
        hi := Math.v3 !hix !hiy !hiz;
        tri_n := base + n;
        first_tri := !tri_n;
        prep_mark 3 pt3
      | _ -> ()) (render_parts ());
    (* upstream differ() (render.rt:3541): groups of 3+ alike
       pieces each get a slightly different colour and gloss *)
    (let mats_arr = Array.of_list (List.rev !mats) in
     let extras_arr = Array.of_list (List.rev !extras) in
     let info = Array.of_list (List.rev !like_info) in
     let ord = Array.init (Array.length info) Fun.id in
     Array.stable_sort (fun a b ->
       Int64.compare (let (k,_,_,_,_,_) = info.(a) in k)
                     (let (k,_,_,_,_,_) = info.(b) in k)) ord;
     let i = ref 0 in
     while !i < Array.length ord do
       let key = let (k,_,_,_,_,_) = info.(ord.(!i)) in k in
       let from = !i in
       while !i < Array.length ord
             && (let (k,_,_,_,_,_) = info.(ord.(!i)) in k) = key do
         incr i
       done;
       if key <> 0L && !i - from > 2 then
         for j = from to !i - 1 do
           let k = ord.(j) in
           let (_, vary, transmission, emissive_max, kind,
                metallic) = info.(k) in
           let v =
             if vary >= 0. then vary
             else if transmission > 0. || emissive_max > 0.
                     || kind = Render.sh_checker then 0.
             else 0.6 *. (1. -. 0.8 *. clamp metallic 0. 1.) in
           let h jj = hash3 (Int64.of_int k) (Int64.of_int jj) 17L
                      -. 0.5 in
           let warm = 1. +. v *. h 2 *. 0.3 in
           let c = Math.mul
                     (Math.v3 warm 1. (2. -. warm))
                     (1. +. v *. h 1) in
           let m = mats_arr.(k) in
           let cap = max (max m.Render.base.Math.x
                            (max m.Render.base.Math.y
                               m.Render.base.Math.z)) 0.97 in
           mats_arr.(k) <- { m with
             Render.base = Math.vmin
               (Math.v3 (m.Render.base.Math.x *. c.Math.x)
                        (m.Render.base.Math.y *. c.Math.y)
                        (m.Render.base.Math.z *. c.Math.z))
               (Math.v3 cap cap cap);
             rough = clamp (m.Render.rough *. (1. +. v *. h 3))
                       0. 1. };
           let ex = extras_arr.(k) in
           extras_arr.(k) <- { ex with
             Render.color2 = Math.v3
               (ex.Render.color2.Math.x *. c.Math.x)
               (ex.Render.color2.Math.y *. c.Math.y)
               (ex.Render.color2.Math.z *. c.Math.z) }
         done
     done;
     mats := List.rev (Array.to_list mats_arr);
     extras := List.rev (Array.to_list extras_arr));
    if Sys.getenv_opt "BOB_PREP_TIMING" <> None then begin
      Printf.printf
        "prep shade/rest/uv=%.3fs pieces/mats=%.3fs edges=%.3fs trifill=%.3fs\n%!"
        prep_t.(0) prep_t.(1) prep_t.(2) prep_t.(3)
    end;
    prep_stage "parts+differ";
    let have_parts = !tri_n > 0 in
    if not have_parts then begin
      lo := Math.v3 (-1.) (-1.) 0.; hi := Math.v3 1. 1. 1.
    end;
    (* upstream held film bbox: first render sets it, frames/
       moments keep it (ground, rig, sweep, framing all use
       the held box, not this frame's) *)
    (match scene.held_bbox with
     | Some (hlo, hhi) -> lo := hlo; hi := hhi
     | None -> scene.held_bbox <- Some (!lo, !hi));
    (* upstream frame_camera: explicit camera as given, else
       auto-frame the held box from the view direction, with
       the close-in reach fit for a lone still; ortho_h =
       radius*1.1 (close-in may refit it) *)
    let (cam_pos, cam_fwd, cam_right, cam_up, ortho_h, cam_focus0) =
      let center = Math.mul (Math.add !lo !hi) 0.5 in
      let radius = max (Math.len (Math.sub !hi !lo) *. 0.5) 1e-3 in
      let aspect = float_of_int w /. float_of_int h in
      let (pos, target) =
        if scene.cam_set then
          (v3_of_vec scene.cam_at, v3_of_vec scene.cam_look)
        else begin
          let dir = Math.norm (match scene.view with
            | 1 -> Math.v3 0. (-1.) 0.
            | 2 -> Math.v3 0. 1. 0.
            | 3 -> Math.v3 (-1.) 0. 0.
            | 4 -> Math.v3 1. 0. 0.
            | 5 -> Math.v3 0. (-0.001) 1.
            | _ -> Math.v3 1. (-1.35) 0.95) in
          let half = scene.fov *. 0.5 *. Float.pi /. 180. in
          let fit = if aspect < 1.
                    then atan (tan half *. aspect) else half in
          let dist = radius /. sin fit *. 1.08 in
          (Math.add center (Math.mul dir dist), center)
        end in
      let fwd = Math.norm (Math.sub target pos) in
      let right0 = Math.cross fwd (Math.v3 0. 0. 1.) in
      let right = if Math.len right0 < 1e-6 then Math.v3 1. 0. 0.
                  else Math.norm right0 in
      let up = Math.norm (Math.cross right fwd) in
      let focus0 = Math.len (Math.sub target pos) in
      let ortho_h = ref (if scene.cam_ortho_h > 0. then scene.cam_ortho_h else radius *. 1.1) and pos = ref pos in
      if not scene.cam_set && have_parts && scene.frames <= 1
         && scene.shutter <= 0. then begin
        let ty = tan (scene.fov *. 0.5 *. Float.pi /. 180.) *. 0.8 in
        let tx = ty *. aspect in
        let z = if scene.cam_ortho then Math.zero else fwd in
        let reach axis =
          let acc = ref (-1e30) in
          for i = 0 to !tri_n - 1 do
            let t = !tris_arr.(i) in
            let corner p =
              Math.dot (Math.sub p center) axis in
            acc := max !acc (max (corner t.Render.p0)
              (max (corner (Math.add t.Render.p0 t.Render.e1))
                   (corner (Math.add t.Render.p0 t.Render.e2))))
          done;
          !acc in
        let r = reach (Math.sub right (Math.mul z tx)) in
        let l = reach (Math.sub (Math.neg right) (Math.mul z tx)) in
        let t = reach (Math.sub up (Math.mul z ty)) in
        let b = reach (Math.sub (Math.neg up) (Math.mul z ty)) in
        ortho_h := max ((r +. l) /. aspect) (t +. b) /. 1.6;
        let dist =
          if scene.cam_ortho then Math.len (Math.sub target !pos)
          else max (max ((r +. l) /. tx) ((t +. b) /. ty) *. 0.5)
                   (radius *. 0.01) in
        pos := Math.sub
          (Math.add center
             (Math.add (Math.mul right ((r -. l) *. 0.5))
                       (Math.mul up ((t -. b) *. 0.5))))
          (Math.mul fwd dist)
      end;
      (* upstream held view: framed fwd in plan, set once *)
      (match scene.held_view with
       | Some _ -> ()
       | None -> scene.held_view <- Some
           (Math.norm (Math.v3 fwd.Math.x (fwd.Math.y +. 1e-9) 0.)));
      (!pos, fwd, right, up,
       (if scene.cam_ortho then !ortho_h else 0.),
       focus0) in
    (* ground plane under the lowest part (upstream ground_mat) *)
    let own = scene.rlights <> [] in
    let has_sun = scene.rworld.Render.sun_strength > 0.
      || List.exists (fun l -> l.Render.kind = Render.Sun) scene.rlights in
    let sky_default = not scene.world_set in
    let studio = scene.studio || (sky_default && not has_sun) in
    let ground =
      if scene.ground_on && not scene.transparent then begin
        let gz = match scene.ground_z with
          | Some z -> z | None -> !lo.Math.z in
        let gcol = if studio && sky_default
                      && scene.ground_color = (0.6, 0.6, 0.62)
                      && (scene.studio || not own)
                   then (if scene.photo then (0.27, 0.24, 0.21)
                         else (0.42, 0.42, 0.42))
                   else scene.ground_color in
        let gp = scene.ground_part in
        let mi = !mats_n in
        let (ger, geg, geb) = gp.emissive in
        mats := { Render.base = v3_of_vec gcol;
          metallic = gp.metal; rough = gp.rough;
          transmission = gp.transmission; ior = gp.ior;
          clearcoat = gp.clearcoat; sheen = gp.sheen;
          emit = Math.v3 (ger *. gp.emit_str) (geg *. gp.emit_str)
                   (geb *. gp.emit_str);
          alpha = gp.alpha; depth = gp.depth; cc_a = 0.0025; sss_w = 1. }
          :: !mats;
        incr mats_n;
        let gkind = shader_kind gp.shader in
        let gsize = Math.len (Math.sub !hi !lo) in
        (* upstream ground fit(1/unit, unit): size 1/unit *)
        let (gscale, gbump, gsss, gfin_k) =
          fit_shader gkind gp.shader_scale
            gp.bump gp.sss gp.sss_radius (1. /. unit) in
        extras := { Render.default_extra with
          Render.shader = gkind; color2 = v3_of_vec gp.color2;
          shader_scale = gscale; bump = gbump;
          (* upstream ground Place: centre origin, half 1 *)
          center = Math.zero; half_height = 1.;
          sss = gsss; sss_color = v3_of_vec gp.sss_color;
          sss_radius = v3_of_vec gp.sss_radius;
          snow = gp.snow; lit = gp.lit; fin = gp.fin;
          wear = gp.wear; dirt = gp.dirt;
          rough_var = gp.rough_var; round_fx = gp.round_fx;
          fin_k = gfin_k;
          emissive = v3_of_vec gp.emissive;
          emission_strength = gp.emit_str;
          ti = ti_of_paths gp.tex_paths;
          tscale = gp.tex_scale;
          edge = v3_of_vec gp.edge;
          aniso = gp.aniso;
          brush = gp.brush } :: !extras;
        Some (gz, mi)
      end else None in
    (* world: dim grey studio sky when auto-studio (upstream),
       plus the sweep backdrop when the ground material is the
       untouched default (upstream: sk=0, color.x=0.6, no tex) *)
    let world =
      if studio && sky_default then
        let top = if own then 0.25 else 0.03 in
        let hor = if own then 0.55 else 0.38 in
        let (top, hor) = if scene.photo then (0.15, 0.35)
                         else (top, hor) in
        let (gx, _, _) = scene.ground_color in
        let sweep =
          if shader_kind scene.ground_shader = 0 && gx = 0.6
             && List.for_all (fun p -> p = None)
                  scene.ground_tex_paths
          then let c = Math.mul (Math.add !lo !hi) 0.5 in
               { c with Math.z = Math.len (Math.sub !hi !lo) *. 0.5 }
          else Math.zero in
        { scene.rworld with Render.top = Math.v3 top top top;
          horizon = Math.v3 hor hor hor; bottom = Math.v3 hor hor hor;
          sweep; room = Math.zero }
      else scene.rworld in
    (* studio rig, upstream studio_rig scaled to scene bbox *)
    let rig =
      if scene.studio || (studio && not own) then begin
        let c = Math.mul (Math.add !lo !hi) 0.5 in
        let r = max (Math.len (Math.sub !hi !lo) *. 0.5) 0.1 in
        (* upstream studio_rig: photo lights stand by the camera,
           rotated by the view direction in plan *)
        let view =
          if scene.photo then
            (match scene.held_view with
             | Some v -> v | None -> Math.v3 0. 1. 0.)
          else Math.v3 0. 1. 0. in
        let mk (ax, ay, az) power size color =
          let off = Math.v3 (view.Math.y *. ax +. view.Math.x *. ay)
                            (view.Math.y *. ay -. view.Math.x *. ax)
                            az in
          let pos = Math.add c (Math.mul off r) in
          { (Render.mk_light Render.Area pos
               (Math.norm (Math.sub c pos)) color (power *. r *. r))
            with Render.size = size *. r; angle = 60.; blend = 0.2;
                 soft = 1 } in
        if scene.photo then
          [mk (-2.3, 0.3, 1.6) 110. 1.7 (Math.v3 1. 0.88 0.74);
           mk (1.8, 2.6, 1.6) 14. 1.4 (Math.v3 0.8 0.9 1.)]
        else
          [mk (-2.6, -2.0, 2.6) 120. 2.0 (Math.v3 1. 0.97 0.92);
           mk (3.0, -1.6, 1.2) 3. 2.0 (Math.v3 0.88 0.93 1.);
           mk (0.6, 3.0, 2.4) 40. 1.6 (Math.v3 1. 1. 1.)]
      end else [] in
    (* upstream: the photo studio is a room, its window where
       the first light (rig, else own) stands *)
    let world =
      if scene.photo && studio && sky_default then
        match (match rig with l :: _ -> Some l
               | [] -> (match scene.rlights with
                        | l :: _ -> Some l | [] -> None)) with
        | Some l ->
          let c = Math.mul (Math.add !lo !hi) 0.5 in
          let d = Math.sub l.Render.pos c in
          { world with Render.room =
              Math.norm (Math.v3 d.Math.x (d.Math.y +. 1e-9) 0.) }
        | None -> world
      else world in
    let lights = scene.rlights @ rig in
    scene.lights_count <- List.length lights;
    let lights =
      if scene.rworld.Render.sun_strength > 0. then
        let ws = { (Render.mk_light Render.Sun Math.zero
                      (Math.neg scene.rworld.Render.sun_dir)
                      (v3_of_vec scene.sun_color)
                      scene.rworld.Render.sun_strength)
                   with Render.radius = scene.sun_size; camera = true } in
        lights @ [ws]
      else lights in
    let bounces =
      if not !bounces_set
         && List.exists (fun (_, p) -> p.transmission > 0.5) (render_parts ())
      then max scene.bounces 12 else scene.bounces in
    prep_stage "camera+ground+world+rig";
    let t_bvh0 = Unix.gettimeofday () in
    let tris_final = Array.sub !tris_arr 0 !tri_n in
    let bvh = Render.build_bvh tris_final in
    let t_bvh = (Unix.gettimeofday () -. t_bvh0) *. 1000. in
    let mats_arr = Array.of_list (List.rev !mats) in
    Render.set_material_extras (Array.of_list (List.rev !extras));
    Render.set_images (Array.of_list (List.rev !images));
    Render.set_tri_uvs (Array.sub !tri_uvs_arr 0 !tri_n);
    Render.set_tri_rest (Array.sub !tri_rest_arr 0 !tri_n);
    Render.set_tri_edges (Array.sub !tri_edges_arr 0 (!tri_n * 9));
    prep_stage "bvh+sets";
    Render.set_denoise scene.denoise;
    (* air: wind/gust/time drive hair blow/swirl in render.ml.
       Snow/rain particles (upstream drift/fall) are not copied
       in render.ml yet: much/size/lit/low/wet are recorded and
       fog is applied, falling flakes are the labelled residual. *)
    Render.set_air { Render.wind = v3_of_vec scene.air_wind;
                     gust = scene.air_gust; atime = scene.air_t;
                     aunit = Export.unit_mm scene.unit /. 1000. };
    Render.set_air_particles
      { Render.much = scene.air_much; size = scene.air_size;
        rain = scene.air_rain; lit = scene.air_lit;
        low = scene.air_low; wet = scene.air_wet;
        fps = scene.air_fps; shutter = scene.shutter };
    (if scene.hdri_path <> "" then begin
       (* full dynamic range: .hdr float pixels as decoded *)
       let (ew, eh, px) = load_picture ~srgb:false scene.hdri_path in
       scene.hdri <- Some (ew, eh, px);
       Render.set_env (Some (Render.make_env ew eh px
         (scene.rworld.Render.strength *. scene.skybox_strength)
         scene.hdri_rot))
     end else Render.set_env None);
    let rscene : Render.scene =
      { Render.bvh;
        mats = mats_arr;
        lights = Array.of_list (List.map (fun l ->
          Render.prep_light
            (if scene.photo then { l with Render.soft = 2 } else l))
          lights);
        world; bounces; clamp_indirect = scene.clamp_indirect; ground } in
    Render.set_lens { Render.aperture = scene.cam_aperture;
                      focus = scene.cam_focus;
                      photo = scene.photo;
                      frames = float_of_int scene.frames };
    let cam : Render.camera =
      { Render.eye = cam_pos;
        look = Math.add cam_pos cam_fwd; up = cam_up;
        fov_deg = scene.fov; ortho_h; right = cam_right;
        transparent = scene.transparent; focus0 = cam_focus0 } in
    (* hair strands for the camera (upstream grow before meter);
       pix_angle first, as Render.render would set it *)
    Render.set_pix_angle
      (tan (cam.Render.fov_deg *. Float.pi /. 360.) *. 2.
       /. float_of_int h);
    let tan_half = tan (scene.fov *. Float.pi /. 360.) in
    let _grown = Render.grow_hair bvh mats_arr cam.Render.eye
        (if ortho_h > 0. then Some (ortho_h, tan_half) else None)
        None in
    (* exposure metering, upstream render.rt meter(): mean over
       pixels of min(pixel luminance, 4) -- the clamp is on the
       spp=4 pixel mean, not per sample -- of a 30-row quick
       render, w = clamp(30*aspect, 8, 80); gain held across
       frames.  No metering with exposure= given or tonemap
       none/linear/standard (upstream tonemap 3..5). *)
    prep_stage "grow_hair";
    let gain =
      if scene.exposure_set
         || List.mem scene.tonemap ["none"; "linear"; "standard"]
      then (scene.gain <- 1.; 1.)
      else if scene.gain > 0. then scene.gain
      else begin
        let aspect = float_of_int w /. float_of_int h in
        let lev = Render.meter_level rscene cam aspect scene.seed in
        let (low, top) =
          if not studio then (0., 0.4)
          else if own then (0.2, 0.4)
          else if scene.photo then (0.27, 0.27)
          else (0.45, 0.45) in
        let g = clamp ((clamp lev low top /. max lev 1e-9) ** 0.75)
                  0.01 2.5 in
        scene.gain <- g; g
      end in
    prep_stage "meter";
    let exposure = (2. ** scene.exposure) *. gain in
    let tonemap = match scene.tonemap with
      | "agx" -> Render.Agx
      | "filmic" -> Render.Filmic
      | "film" -> Render.Film
      | "none" | "linear" | "standard" -> Render.Linear
      | _ -> Render.Aces in
    Render.set_film_effects scene.lens_k scene.bloom_k;
    Render.reset_denoise_ms ();
    let t_trace0 = Unix.gettimeofday () in
    let img = Render.render rscene cam w h (max 1 scene.spp)
                exposure tonemap scene.seed in
    let t_all = (Unix.gettimeofday () -. t_trace0) *. 1000. in
    let t_denoise = Render.last_denoise_ms () in
    scene.render_stats <- Printf.sprintf
      "render %dx%d spp=%d bounces=%d tris=%d lights=%d threads=%d bvh=%.1fms trace=%.1fms denoise=%.1fms"
      w h (max 1 scene.spp * scene.stats_spp_mul) bounces
      !tri_n
      scene.lights_count (Render.last_thread_count ()) t_bvh
      (max 0. (t_all -. t_denoise)) t_denoise;
    (w, h, img)
  end


(* upstream render.rt visibility(): visible pixels and screen
   bounds per scene part at the render camera and size, one ray
   through every pixel centre; the first mesh hit counts, glass
   included, no lens/shading/transmission.  Shown parts only,
   all when none are shown; an enabled ground plane can hide a
   part but is not a part.  Camera, meet() and the coplanar
   tie rule (cell = bits(far)>>19, later part on top) are
   upstream verbatim; the BVH here only prunes boxes that
   cannot hold a nearer hit. *)
let visibility () =
  let (rw, rh) = scene.render_size in
  let w = if rw < 8 then 8 else rw in
  let h = if rh < 8 then 8 else rh in
  let parts = Array.of_list scene.parts in
  let n = Array.length parts in
  let show = Array.init n (fun i -> shown (fst parts.(i))) in
  if not (Array.exists (fun x -> x) show) then
    Array.fill show 0 n true;
  (* tris: p0/e1/e2 flat, part index, original index *)
  let flat = ref [] and pidx = ref [] and ntris = ref 0 in
  let lo = ref (Math.v3 1e300 1e300 1e300) in
  let hi = ref (Math.v3 (-1e300) (-1e300) (-1e300)) in
  Array.iteri (fun i (_, p) ->
    if show.(i) then
      match p.mesh with
      | Some m ->
          let (vs, tidx) = Mesh.tri_idx m in
          let nt = Array.length tidx / 3 in
          for k = 0 to nt - 1 do
            let a = vs.(tidx.(3 * k)) and b = vs.(tidx.(3 * k + 1))
            and c = vs.(tidx.(3 * k + 2)) in
            lo := Math.vmin !lo (Math.vmin a (Math.vmin b c));
            hi := Math.vmax !hi (Math.vmax a (Math.vmax b c));
            let e1 = Math.sub b a and e2 = Math.sub c a in
            flat := e2.Math.z :: e2.Math.y :: e2.Math.x
                    :: e1.Math.z :: e1.Math.y :: e1.Math.x
                    :: a.Math.z :: a.Math.y :: a.Math.x :: !flat;
            (* flat is built reversed per tri; fixed below *)
            pidx := i :: !pidx;
            incr ntris
          done
      | None -> ()) parts;
  let ntris = !ntris in
  let tf = Array.make (ntris * 9) 0. in
  let part_of = Array.make ntris 0 in
  (* !flat holds each tri's 9 values reversed, tris reversed:
     walk it once, writing tris forward *)
  let () =
    let src = Array.of_list !flat in
    let total = Array.length src in
    for k = 0 to ntris - 1 do
      let sbase = total - (k + 1) * 9 in
      for j = 0 to 8 do
        tf.(k * 9 + j) <- src.(sbase + (8 - j))
      done
    done;
    List.iteri (fun k i -> part_of.(ntris - 1 - k) <- i) !pidx in
  let (lo, hi) =
    if ntris = 0 then (Math.v3 (-1.) (-1.) (-1.),
                       Math.v3 1. 1. 1.)
    else (!lo, !hi) in
  (* frame_camera, upstream verbatim *)
  let aspect = float_of_int w /. float_of_int h in
  let deg a = a *. Float.pi /. 180. in
  let center = Math.mul (Math.add lo hi) 0.5 in
  let radius = max (Math.len (Math.sub hi lo) *. 0.5) 1e-3 in
  let (pos, target) =
    if scene.cam_set then
      (v3_of_vec scene.cam_at, v3_of_vec scene.cam_look)
    else begin
      let dir = Math.norm (match scene.view with
        | 1 -> Math.v3 0. (-1.) 0.
        | 2 -> Math.v3 0. 1. 0.
        | 4 -> Math.v3 1. 0. 0.
        | 3 -> Math.v3 (-1.) 0. 0.
        | 5 -> Math.v3 0. (-0.001) 1.
        | _ -> Math.v3 1. (-1.35) 0.95) in
      let half = deg (scene.fov *. 0.5) in
      let fit = if aspect < 1. then atan (tan half *. aspect)
                else half in
      let dist = radius /. sin fit *. 1.08 in
      (Math.add center (Math.mul dir dist), center)
    end in
  let fwd = Math.norm (Math.sub target pos) in
  let right0 = Math.cross fwd (Math.v3 0. 0. 1.) in
  let right =
    Math.norm (if Math.len right0 < 1e-6 then Math.v3 1. 0. 0.
               else right0) in
  let up = Math.norm (Math.cross right fwd) in
  let ortho_h = ref (if scene.cam_ortho_h > 0. then scene.cam_ortho_h else radius *. 1.1) and pos = ref pos in
  if not scene.cam_set && ntris > 0 && scene.frames <= 1
     && scene.shutter <= 0. then begin
    let ty = tan (deg (scene.fov *. 0.5)) *. 0.8 in
    let tx = ty *. aspect in
    let z = if scene.cam_ortho then Math.zero else fwd in
    let reach axis =
      let best = ref (-1e300) in
      for k = 0 to ntris - 1 do
        let b = k * 9 in
        let p0 = Math.v3 tf.(b) tf.(b + 1) tf.(b + 2) in
        let e1 = Math.v3 tf.(b + 3) tf.(b + 4) tf.(b + 5) in
        let e2 = Math.v3 tf.(b + 6) tf.(b + 7) tf.(b + 8) in
        let v = Math.dot (Math.sub p0 center) axis
                +. max (max (Math.dot e1 axis)
                            (Math.dot e2 axis)) 0. in
        if v > !best then best := v
      done;
      !best in
    let r = reach (Math.sub right (Math.mul z tx)) in
    let l = reach (Math.sub (Math.neg right) (Math.mul z tx)) in
    let t = reach (Math.sub up (Math.mul z ty)) in
    let bb = reach (Math.sub (Math.neg up) (Math.mul z ty)) in
    ortho_h := max ((r +. l) /. aspect) (t +. bb) /. 1.6;
    let dist =
      if scene.cam_ortho then Math.len (Math.sub target !pos)
      else max (max ((r +. l) /. tx) ((t +. bb) /. ty) *. 0.5)
               (radius *. 0.01) in
    pos := Math.sub
      (Math.add center
         (Math.add (Math.mul right ((r -. l) *. 0.5))
                   (Math.mul up ((t -. bb) *. 0.5))))
      (Math.mul fwd dist)
  end;
  let tan_half = tan (deg (scene.fov *. 0.5)) in
  let ground_z =
    if scene.ground_on && not scene.transparent
    then Some lo.Math.z else None in
  (* BVH over tri boxes, median-centroid split *)
  let order = Array.init ntris (fun i -> i) in
  let cent = Array.make (ntris * 3) 0. in
  for k = 0 to ntris - 1 do
    let b = k * 9 in
    for a = 0 to 2 do
      cent.(k * 3 + a) <- tf.(b + a)
        +. (tf.(b + 3 + a) +. tf.(b + 6 + a)) /. 3.
    done
  done;
  (* nodes: lo3 hi3 left right start count, count>0 = leaf *)
  let nodes = ref [] in
  let rec build start count =
    let nlo = [|1e300; 1e300; 1e300|]
    and nhi = [|-1e300; -1e300; -1e300|] in
    for s = start to start + count - 1 do
      let k = order.(s) and b = order.(s) * 9 in
      ignore k;
      for a = 0 to 2 do
        let v0 = tf.(b + a) in
        let v1 = v0 +. tf.(b + 3 + a) in
        let v2 = v0 +. tf.(b + 6 + a) in
        nlo.(a) <- min nlo.(a) (min v0 (min v1 v2));
        nhi.(a) <- max nhi.(a) (max v0 (max v1 v2))
      done
    done;
    let idx = List.length !nodes in
    nodes := (nlo, nhi, -1, -1, start, count) :: !nodes;
    if count > 8 then begin
      let axis =
        let dx = nhi.(0) -. nlo.(0) and dy = nhi.(1) -. nlo.(1)
        and dz = nhi.(2) -. nlo.(2) in
        if dx >= dy && dx >= dz then 0
        else if dy >= dz then 1 else 2 in
      let sub = Array.sub order start count in
      Array.sort (fun x y ->
        compare cent.(x * 3 + axis) cent.(y * 3 + axis)) sub;
      Array.blit sub 0 order start count;
      let half = count / 2 in
      let left = build start half in
      let right = build (start + half) (count - half) in
      nodes := List.mapi (fun i nd ->
        if i = List.length !nodes - 1 - idx then
          let (a, b, _, _, st, _) = nd in
          (a, b, left, right, st, 0)
        else nd) !nodes
    end;
    idx in
  let root = if ntris = 0 then -1 else build 0 ntris in
  let nodes = Array.of_list (List.rev !nodes) in
  let counts = Array.make n 0 in
  let bbox = Array.init n (fun _ -> [|max_int; max_int; 0; 0|]) in
  for y = 0 to h - 1 do
    let py = 1. -. (float_of_int y +. 0.5) /. float_of_int h *. 2. in
    for x = 0 to w - 1 do
      let px = (float_of_int x +. 0.5) /. float_of_int w *. 2. -. 1. in
      let (o, d) =
        let across k = Math.mul right (px *. k *. aspect) in
        if scene.cam_ortho then
          (Math.add (Math.add !pos (across !ortho_h))
             (Math.mul up (py *. !ortho_h)), fwd)
        else
          (!pos,
           Math.norm (Math.add
                        (Math.add fwd (across tan_half))
                        (Math.mul up (py *. tan_half)))) in
      (* traverse: upstream meet + tie rule *)
      let tbest = ref 1e30 in
      let best = ref None in
      let nearest_cell = ref Int64.max_int in
      let nearest_was = ref max_int in
      let stack = ref (if root >= 0 then [root] else []) in
      while !stack <> [] do
        let ni = List.hd !stack in
        stack := List.tl !stack;
        let (nlo, nhi, left, right, start, count) = nodes.(ni) in
        (* conservative box test: prune only boxes wholly
           behind the ray or beyond the best hit *)
        let tn = ref (-1e300) and tfar = ref 1e300 in
        let ov = [|o.Math.x; o.Math.y; o.Math.z|] in
        let dv = [|d.Math.x; d.Math.y; d.Math.z|] in
        for a = 0 to 2 do
          if dv.(a) = 0. then begin
            if ov.(a) < nlo.(a) || ov.(a) > nhi.(a) then
              tfar := -1e300
          end else begin
            let inv = 1. /. dv.(a) in
            let t1 = (nlo.(a) -. ov.(a)) *. inv in
            let t2 = (nhi.(a) -. ov.(a)) *. inv in
            tn := max !tn (min t1 t2);
            tfar := min !tfar (max t1 t2)
          end
        done;
        if !tfar >= max !tn 0.
           && !tn <= !tbest *. 1.000001 +. 1e-9 then begin
          if count > 0 then begin
            for s = start to start + count - 1 do
              let k = order.(s) and b = order.(s) * 9 in
              let e1x = tf.(b + 3) and e1y = tf.(b + 4)
              and e1z = tf.(b + 5) in
              let e2x = tf.(b + 6) and e2y = tf.(b + 7)
              and e2z = tf.(b + 8) in
              let pvx = d.Math.y *. e2z -. d.Math.z *. e2y in
              let pvy = d.Math.z *. e2x -. d.Math.x *. e2z in
              let pvz = d.Math.x *. e2y -. d.Math.y *. e2x in
              let det = e1x *. pvx +. e1y *. pvy +. e1z *. pvz in
              if abs_float det > 1e-14 then begin
                let id = 1. /. det in
                let txv = o.Math.x -. tf.(b) in
                let tyv = o.Math.y -. tf.(b + 1) in
                let tzv = o.Math.z -. tf.(b + 2) in
                let u = (txv *. pvx +. tyv *. pvy +. tzv *. pvz)
                        *. id in
                if u >= 0. then begin
                  let qx = tyv *. e1z -. tzv *. e1y in
                  let qy = tzv *. e1x -. txv *. e1z in
                  let qz = txv *. e1y -. tyv *. e1x in
                  let v = (d.Math.x *. qx +. d.Math.y *. qy
                           +. d.Math.z *. qz) *. id in
                  if v >= 0. && u +. v <= 1. then begin
                    let tt = (e2x *. qx +. e2y *. qy +. e2z *. qz)
                             *. id in
                    if tt > 1e-7 && tt < !tbest then begin
                      let cx = e1y *. e2z -. e1z *. e2y in
                      let cy = e1z *. e2x -. e1x *. e2z in
                      let cz = e1x *. e2y -. e1y *. e2x in
                      let far = tt *.
                        (if cx *. d.Math.x +. cy *. d.Math.y
                            +. cz *. d.Math.z < 0.
                         then 1. -. 1e-9 else 1. +. 1e-9) in
                      let cell = Int64.shift_right_logical
                          (Int64.bits_of_float far) 19 in
                      let accept =
                        cell < !nearest_cell
                        || (cell = !nearest_cell
                            && (match !best with
                                | Some (_, bp) ->
                                    let a = part_of.(k) in
                                    a > bp
                                    || (a = bp && k < !nearest_was)
                                | None -> false)) in
                      if accept then begin
                        nearest_cell := cell;
                        nearest_was := k;
                        tbest := min 1e30 (far *. (1. +. 2e-9));
                        best := Some (tt, part_of.(k))
                      end
                    end
                  end
                end
              end
            done
          end else
            stack := left :: right :: !stack
        end
      done;
      match !best with
      | None -> ()
      | Some (tt, si) ->
          let seen = ref true in
          (match ground_z with
           | Some gz when abs_float d.Math.z > 1e-12 ->
               let tg = (gz -. o.Math.z) /. d.Math.z in
               if tg > 1e-7 && tg < tt *. (1. +. 1e-7) then
                 seen := false
           | _ -> ());
          if !seen && si < n then begin
            counts.(si) <- counts.(si) + 1;
            let bb = bbox.(si) in
            bb.(0) <- min bb.(0) x;
            bb.(1) <- min bb.(1) y;
            bb.(2) <- max bb.(2) (x + 1);
            bb.(3) <- max bb.(3) (y + 1)
          end
    done
  done;
  (w, h,
   List.init n (fun i ->
     (fst parts.(i), counts.(i),
      if counts.(i) > 0 then
        let bb = bbox.(i) in Some (bb.(0), bb.(1), bb.(2), bb.(3))
      else None)))

(* ---------- PNG (stored zlib blocks, no deps) ---------- *)
let crc_table = lazy (Array.init 256 (fun n ->
  let c = ref n in
  for _=1 to 8 do c := if !c land 1 <> 0 then 0xEDB88320 lxor (!c lsr 1) else !c lsr 1 done;
  !c))
let crc32 bytes =
  let crc_table = Lazy.force crc_table in
  let c = ref 0xFFFFFFFF in
  Bytes.iter (fun ch ->
    c := crc_table.((!c lxor Char.code ch) land 0xFF) lxor (!c lsr 8)) bytes;
  !c lxor 0xFFFFFFFF
let be32 buf n =
  Buffer.add_char buf (Char.chr ((n lsr 24) land 0xFF));
  Buffer.add_char buf (Char.chr ((n lsr 16) land 0xFF));
  Buffer.add_char buf (Char.chr ((n lsr 8) land 0xFF));
  Buffer.add_char buf (Char.chr (n land 0xFF))
let chunk buf typ data =
  be32 buf (Bytes.length data); Buffer.add_string buf typ;
  Buffer.add_bytes buf data;
  let crc_in = Bytes.cat (Bytes.of_string typ) data in
  be32 buf (crc32 crc_in)
let png_bytes (w,h,img) =
  (* upstream export.rt png(): Sub filter + deflate; RGBA when
     transparent (straight alpha bytes interleaved) *)
  let ch = if w * h > 0 && Bytes.length img = w * h * 4 then 4
           else 3 in
  Bytes.of_string (Export.png w h ch (Bytes.to_string img))
let write_png path img =
  let oc = open_out_bin path in
  output_bytes oc (png_bytes img); close_out oc

let reset () =
  incr parts_gen;
  scene.parts <- []; scene.placements <- []; scene.glb_groups <- 0;
  scene.ground_part <- default_ground_part;
  scene.light_at <- (-3.,-4.,5.);
  scene.light_power <- 900.; scene.cam_at <- (4.,-6.,4.);
  scene.cam_look <- (0.,0.,0.); scene.fov <- 40.; scene.cam_set <- false;
  scene.cam_ortho <- false; scene.cam_ortho_h <- 0.; scene.cam_shift_y <- 0.;
  scene.transparent <- false;
  scene.view <- 0; scene.stats_spp_mul <- 1;
  (* held_bbox/held_view survive reset: film frames/moments
     re-run the script; eval_script clears them per call *)
  scene.cam_aperture <- 0.; scene.cam_focus <- 0.;
  scene.render_size <- (640,480); scene.spp <- 32; scene.frames <- 1; scene.fps <- 30.;
  scene.shutter <- 0.; scene.ground_aniso <- 0.; scene.ground_brush <- 0;
  scene.clips <- []; scene.speed <- 0.; scene.warn <- [];
  clip_index := 0; done_stmts := []; jiggle_again := 0;
  drop_names := []; drop_ways := [];
  jiggle_asked := None; call_depth := 0;
  scene.hdri <- None; scene.hdri_path <- "";
  scene.hdri_rot <- 0.; scene.skybox_strength <- 1.; scene.gain <- 0.;
  scene.air_much <- 0.; scene.air_size <- 1.; scene.air_rain <- false;
  scene.air_wind <- (0.,0.,0.); scene.air_gust <- 0.4;
  scene.air_lit <- false; scene.air_low <- 0.; scene.air_wet <- 0.;
  scene.air_t <- 0.; scene.air_fps <- 30.;
  scene.denoise <- true; scene.ground_shader <- "";
  scene.ground_color2 <- (0.1,0.1,0.1); scene.ground_scale <- (-4.);
  scene.ground_bump <- 0.; scene.ground_clearcoat <- 0.;
  scene.ground_snow <- 0.; scene.ground_lit <- 0.; scene.ground_wear <- 0.;
  scene.ground_rough_var <- 0.;
  scene.ground_tex_paths <- [None;None;None;None;None];
  scene.ground_tex_scale <- 1.;
  scene.lights_count <- 0; scene.render_stats <- ""; scene.fast <- false;
  scene.wire <- ""; scene.wire_hidden <- true; scene.wire_step <- 1; scene.gate_spec <- ""; scene.gate_ref <- ""; scene.gate_stage <- "all"; scene.res_tier <- 0; scene.size_set <- false;
  scene.groups <- []; scene.scene_pivot <- ""; scene.unit <- "m"; scene.log <- [];
  (* upstream Interp::reset is a fresh Interp (assets/binds/
     swings/kept/texts/defs/pick/posing/held kept), so the
     smooth()/flat() scene default starts at 0 again; leaving
     it set made every later batch script export with the
     earlier script's smooth angle (test_batch: 43's smooth(35)
     poisoned 48/52/53 GLB normals) *)
  scene.default_smooth <- 0.;
  scene.used <- []; scene.last <- None; loose := []; owed := [];
  sync_name_sets ();
  stmt_more := false; chain_more := false;
  scene.rlights <- []; scene.rworld <- default_rworld; scene.world_set <- false;
  scene.sun_color <- (1.,0.95,0.88); scene.sun_size <- 2.;
  scene.ground_on <- true; scene.ground_color <- (0.6,0.6,0.62);
  scene.ground_rough <- 0.6; scene.ground_z <- None; scene.bounces <- 6;
  bounces_set := false;
  scene.exposure <- 0.; scene.exposure_set <- false; scene.tonemap <- "aces";
  scene.clamp_indirect <- 10.; scene.seed <- 1; scene.render_round <- 0.; scene.studio <- false;
  scene.photo <- false; scene.lens_k <- 0.; scene.bloom_k <- (-1.);
  env_clear ();
  env_set "pi" (VNum Float.pi);
  env_set "t" (VNum 0.);
  env_set "frame" (VNum 0.);
  env_set "frames" (VNum 1.);
  env_set "fps" (VNum 30.);
  env_set "clip" (VStr "");
  env_set "true" (VNum 1.);
  env_set "false" (VNum 0.)

(* Eval a Bob-Pipe script. Returns (checks, png_path option).
   Reference semantics: Bndrwe/bob spec (see spec-all.txt in the
  探路 tree); this is the SDF subset, full 1:1 surface is the
   programme in README.md — unimplemented ops fail loudly. *)
(* marching tetrahedra over the union SDF: STL/OBJ export *)
let mesh_tris ?(n=96) f =
  let lo = -3. and hi = 3. in
  let step = (hi-.lo) /. float_of_int n in
  let grid = Array.init (n+1) (fun i ->
    Array.init (n+1) (fun j ->
      Array.init (n+1) (fun k ->
        f (lo+.step*.float_of_int i, lo+.step*.float_of_int j,
           lo+.step*.float_of_int k)))) in
  (* naive surface nets: one vertex per sign-changing cell,
     quads across sign-changing edges — watertight by construction *)
  let cell_vertex = Array.init n (fun _ ->
    Array.init n (fun _ -> Array.make n None)) in
  let pos_of i j k =
    (lo+.step*.float_of_int i, lo+.step*.float_of_int j,
     lo+.step*.float_of_int k) in
  let corners = [(0,0,0);(1,0,0);(0,1,0);(1,1,0);(0,0,1);(1,0,1);(0,1,1);(1,1,1)] in
  let edges = [(0,1);(0,2);(1,3);(2,3);(4,5);(4,6);(5,7);(6,7);
               (0,4);(1,5);(2,6);(3,7)] in
  for i = 0 to n-1 do for j = 0 to n-1 do for k = 0 to n-1 do
    let ds = List.map (fun (dx,dy,dz) -> grid.(i+dx).(j+dy).(k+dz)) corners in
    if List.exists (fun d -> d < 0.) ds && List.exists (fun d -> d >= 0.) ds then begin
      let pts = List.filter_map (fun (a,b) ->
        let da = List.nth ds a and db = List.nth ds b in
        if (da < 0.) <> (db < 0.) then begin
          let (ax,ay,az) = corners |> (fun l -> List.nth l a)
            |> (fun (dx,dy,dz) -> pos_of (i+dx) (j+dy) (k+dz)) in
          let (bx,by,bz) = corners |> (fun l -> List.nth l b)
            |> (fun (dx,dy,dz) -> pos_of (i+dx) (j+dy) (k+dz)) in
          let t = da /. (da-.db) in
          Some (ax+.(bx-.ax)*.t, ay+.(by-.ay)*.t, az+.(bz-.az)*.t)
        end else None) edges in
      let m = float_of_int (List.length pts) in
      let (sx,sy,sz) = List.fold_left
        (fun (sx,sy,sz) (x,y,z) -> (sx+.x,sy+.y,sz+.z)) (0.,0.,0.) pts in
      cell_vertex.(i).(j).(k) <- Some (sx/.m, sy/.m, sz/.m)
    end
  done done done;
  let tris = ref [] in
  let quad a b c d =
    match a,b,c,d with
    | Some a, Some b, Some c, Some d ->
        tris := (a,b,c) :: (a,c,d) :: !tris
    | _ -> () in
  (* quads across each sign-changing grid edge, connecting the
     4 cells sharing it; winding by edge direction sign *)
  for i = 0 to n do for j = 0 to n do for k = 0 to n do
    (* x edge (i,j,k)-(i+1,j,k) *)
    if i < n && j > 0 && j < n && k > 0 && k < n
       && (grid.(i).(j).(k) < 0.) <> (grid.(i+1).(j).(k) < 0.) then begin
      let a = cell_vertex.(i).(j-1).(k-1) and b = cell_vertex.(i).(j).(k-1) in
      let c = cell_vertex.(i).(j).(k) and d = cell_vertex.(i).(j-1).(k) in
      if grid.(i).(j).(k) < 0. then quad a b c d else quad a d c b
    end;
    if j < n && i > 0 && i < n && k > 0 && k < n
       && (grid.(i).(j).(k) < 0.) <> (grid.(i).(j+1).(k) < 0.) then begin
      let a = cell_vertex.(i-1).(j).(k-1) and b = cell_vertex.(i).(j).(k-1) in
      let c = cell_vertex.(i).(j).(k) and d = cell_vertex.(i-1).(j).(k) in
      if grid.(i).(j).(k) < 0. then quad a d c b else quad a b c d
    end;
    if k < n && i > 0 && i < n && j > 0 && j < n
       && (grid.(i).(j).(k) < 0.) <> (grid.(i).(j).(k+1) < 0.) then begin
      let a = cell_vertex.(i-1).(j-1).(k) and b = cell_vertex.(i).(j-1).(k) in
      let c = cell_vertex.(i).(j).(k) and d = cell_vertex.(i-1).(j).(k) in
      if grid.(i).(j).(k) < 0. then quad a b c d else quad a d c b
    end
  done done done;
  !tris

let zip_store path entries =
  let crc_table = Array.init 256 (fun n ->
    let c = ref n in
    for _ = 1 to 8 do
      c := if !c land 1 <> 0 then 0xEDB88320 lxor (!c lsr 1)
           else !c lsr 1
    done; !c) in
  let crc32 s =
    let c = ref 0xFFFFFFFF in
    String.iter (fun ch ->
      c := crc_table.((!c lxor Char.code ch) land 0xFF)
           lxor (!c lsr 8)) s;
    !c lxor 0xFFFFFFFF in
  let oc = open_out_bin path in
  let w16 x = output_byte oc (x land 0xFF);
              output_byte oc ((x lsr 8) land 0xFF) in
  let w32 x = w16 (x land 0xFFFF); w16 ((x lsr 16) land 0xFFFF) in
  let central = ref [] in
  List.iter (fun (name, data) ->
    let off = pos_out oc in
    let crc = crc32 data in
    w32 0x04034b50; w16 20; w16 0; w16 0; w16 0; w16 0x21;
    w32 crc; w32 (String.length data); w32 (String.length data);
    w16 (String.length name); w16 0;
    output_string oc name; output_string oc data;
    central := (name, crc, String.length data, off) :: !central) entries;
  let cd_start = pos_out oc in
  List.iter (fun (name, crc, len, off) ->
    w32 0x02014b50; w16 20; w16 20; w16 0; w16 0; w16 0; w16 0x21;
    w32 crc; w32 len; w32 len;
    w16 (String.length name); w16 0; w16 0; w16 0; w16 0;
    w32 0; w32 off; output_string oc name) (List.rev !central);
  let cd_len = pos_out oc - cd_start in
  w32 0x06054b50; w16 0; w16 0;
  w16 (List.length entries); w16 (List.length entries);
  w32 cd_len; w32 cd_start; w16 0;
  close_out oc

(* Fast iterative equivalent of Mesh.report for large meshes:
   Mesh.splits is quadratic on warped quads (List.mem over the
   fan/diagonal lists) and its List.map over faces overflows
   the stack past a few hundred thousand faces, which join()
   of tens of thousands of parts now legitimately produces.
   Fan triangulation volume; exact Mesh.report is kept for
   small meshes in checks below. *)
(* flat face index/offset arrays: the eval-kernel input shape *)
let faces_flat (m : Mesh.mesh) = Mesh.flat_faces m
let fast_report ?nf (m : Mesh.mesh) =
  (* Mesh.report's numbers (faces, watertight, genus, volume)
     for the big joined meshes checks() meets: edge pairing,
     fan volume (same face/fan accumulation order, so the
     float result is identical) and shells in the eval kernel. *)
  let nf = match nf with Some n -> n | None -> Mesh.face_count m in
  let (out_f, out_i) = Mesh.stats m in
  let tris = out_i.(0) and boundary = out_i.(1)
  and nonman = out_i.(2) and unique = out_i.(3)
  and shells = out_i.(4) and nused = out_i.(5) in
  let chi = nused - unique + tris in
  (nf, boundary = 0 && nonman = 0 && tris > 0,
   (2 * shells - chi) / 2,
   if out_i.(7) <> 0 then out_f.(7) else out_f.(0))

(* upstream lang.rt warnings(): empty/doubled shown parts, then
   almost-touching shown pairs (at most 8 shown). Appended to
   scene.warn by the CLI after --out selection warnings, in
   oracle order: scene warnings, then these. *)
let twice_faces (m : Mesh.mesh) =
  (* upstream lang.rt twice(): vertex mix hashes, face hash is
     the sum of directed-edge mixes, open-addressed set;
     exact hash semantics in the eval kernel *)
  let (_, out_i) = Mesh.stats m in
  out_i.(6) <> 0

let any_inside (p : Mesh.mesh) (q : Mesh.mesh) =
  let (lo, hi) = Mesh.bbox q in
  let g = Csg.ray_grid_new q lo hi in
  Array.exists (fun v ->
    v.Math.x >= lo.Math.x && v.Math.x <= hi.Math.x
    && v.Math.y >= lo.Math.y && v.Math.y <= hi.Math.y
    && v.Math.z >= lo.Math.z && v.Math.z <= hi.Math.z
    && Csg.ray_inside g v) p.Mesh.verts
let post_warnings () =
  let out = ref [] in
  List.iter (fun (name, p) ->
    match p.mesh with
    | Some m when shown name ->
        if m.Mesh.faces = [] then
          out := !out @ [Printf.sprintf
            "part \"%s\" is empty: its cut or intersect left nothing"
            name]
        else if twice_faces m then
          out := !out @ [Printf.sprintf
            "part \"%s\" is partly doubled, with some faces there twice (mirror() keeps the original)"
            name]
    | _ -> ()) scene.parts;
  let shown_parts =
    List.filter (fun (name, p) -> shown name && p.mesh <> None)
      scene.parts in
  if List.length (List.filter (fun (name, _) -> shown name)
                    scene.parts) <= 8 then begin
    let near = ref "" and pairs = ref 0 in
    let arr = Array.of_list shown_parts in
    for i = 0 to Array.length arr - 1 do
      for j = i + 1 to Array.length arr - 1 do
        let (na, pa) = arr.(i) and (nb, pb) = arr.(j) in
        match pa.mesh, pb.mesh with
        | Some a, Some b ->
            let (al, ah) = Mesh.bbox a and (bl, bh) = Mesh.bbox b in
            let diag l h =
              let dx = h.Math.x -. l.Math.x
              and dy = h.Math.y -. l.Math.y
              and dz = h.Math.z -. l.Math.z in
              sqrt (dx*.dx +. dy*.dy +. dz*.dz) in
            let t = min (diag al ah) (diag bl bh) *. 0.02 in
            if boxes_overlap (al, ah) (bl, bh) t
               && Array.length a.Mesh.verts
                  * Array.length b.Mesh.verts < 1000000 then begin
              let d = Gauge.clearance (Mesh.tri_mesh a)
                        (Mesh.tri_mesh b) t (t *. 1e-4) in
              if d > t *. 1e-4 && d < t
                 && not (any_inside a b) && not (any_inside b a)
              then begin
                incr pairs;
                if !pairs < 4 then
                  near := !near ^ Printf.sprintf
                    "%s%s\" and \"%s\" almost touch (gap %.4f)"
                    (if !pairs > 1 then ", \"" else "parts \"")
                    na nb d
                else if !pairs = 4 then
                  near := !near ^ " and more pairs"
              end
            end
        | _ -> ()
      done
    done;
    if !pairs > 0 then
      out := !out @ [!near ^ "; join them with add() or move one"]
  end;
  !out
(* upstream mesh.rt report open_at: midpoint of the first
   boundary/non-manifold edge found *)
let open_at_of (m : Mesh.mesh) =
  let (fidx, foff) = Mesh.flat_faces m in
  let out = Array.make 3 0. in
  if Eval_kernel.open_at m.Mesh.verts fidx foff out
  then Some (out.(0), out.(1), out.(2)) else None

(* ---------- checks: sampled volume + bbox ---------- *)
let checks () =
  (* octree volume/bbox: exact-ish SDF integration, thin parts
     are not missed the way a fixed grid misses them *)
  let buf = Buffer.create 256 in
  let part_budget =
    if List.length scene.parts > 50 then 2000
    else if List.length scene.parts > 20 then 5000
    else 20000 in
  List.iter (fun (name,p) ->
    if String.length name > 0 && name.[0] = '_' then ()
    else match p.mesh with
    | Some m ->
      (* exact mesh report, upstream report(): tri_volume,
         edge pairing, Euler genus, vertex bbox *)
      let nf = Mesh.face_count m in
      let (faces, wt, genus, volume) =
        if nf > 20000 then fast_report ~nf m
        else
          let r = Mesh.report m in
          (* upstream report(): an empty mesh is watertight
             (no boundary/non-manifold edges); the empty-part
             warning is post_warnings' job *)
          (r.Mesh.faces, r.Mesh.watertight || r.Mesh.faces = 0,
           r.Mesh.genus,
           r.Mesh.volume) in
      let lo, hi = Mesh.bbox m in
      Buffer.add_string buf
        (Printf.sprintf
           "- %s: F=%d WT=%s%s vol=%.4f bbox=[%.3f,%.3f,%.3f]..[%.3f,%.3f,%.3f]\n"
           name faces (if wt then "ok" else "no")
           (if genus = 0 then ""
            else Printf.sprintf " g=%d" genus)
           volume
           lo.Math.x lo.Math.y lo.Math.z hi.Math.x hi.Math.y hi.Math.z)
    | None -> begin
      let vol = ref 0. in
      let calls = ref 0 in
      let mn = ref (1e9,1e9,1e9) and mx = ref (-1e9,-1e9,-1e9) in
      let rec cell cx cy cz half depth =
        incr calls;
        let depth = if !calls > part_budget && half < 0.5 then 0 else depth in
        let d = p.sdf (cx,cy,cz) in
        let diag = half *. 1.7320508 in
        if d > diag then ()
        else if d < -.diag || depth = 0 then begin
          if d < diag then begin
            let frac = if d < -.diag then 1. else clamp (0.5 -. d /. (4.*.half)) 0. 1. in
            vol := !vol +. frac *. (2.*.half) ** 3.;
            let (a,b,c) = !mn and (e,f,g) = !mx in
            mn := (min a (cx-.half), min b (cy-.half), min c (cz-.half));
            mx := (max e (cx+.half), max f (cy+.half), max g (cz+.half))
          end
        end else begin
          let h = half /. 2. in
          for dx = -1 to 1 do
            if dx <> 0 then
            for dy = -1 to 1 do
              if dy <> 0 then
              for dz = -1 to 1 do
                if dz <> 0 then
                  cell (cx+.float_of_int dx*.h) (cy+.float_of_int dy*.h)
                       (cz+.float_of_int dz*.h) h (depth-1)
              done
            done
          done
        end
      in
      cell 0. 0. 0. 4. 7;
      let (a,b,c) = !mn and (d,e,f) = !mx in
      let tris = if List.length scene.parts > 20 then [] else try mesh_tris ~n:32 p.sdf with _ -> [] in
      let fcount = List.length tris in
      let edges = Hashtbl.create 1024 in
      let verts = Hashtbl.create 1024 in
      let key (x,y,z) = (int_of_float (x*.10000.), int_of_float (y*.10000.),
                         int_of_float (z*.10000.)) in
      List.iter (fun (p1,p2,p3) ->
        List.iter (fun (u,v) ->
          let ku = key u and kv = key v in
          Hashtbl.replace verts ku ();
          let ek = if ku < kv then (ku,kv) else (kv,ku) in
          Hashtbl.replace edges ek
            (1 + (try Hashtbl.find edges ek with Not_found -> 0)))
          [(p1,p2);(p2,p3);(p3,p1)]) tris;
      let wt = Hashtbl.fold (fun _ c acc -> acc && c = 2) edges true in
      let chi = Hashtbl.length verts - Hashtbl.length edges + fcount in
      let genus = max 0 ((2 - chi) / 2) in
      Buffer.add_string buf
        (Printf.sprintf
           "- %s: F=%d WT=%s g=%d vol=%.4f bbox=[%.3f,%.3f,%.3f]..[%.3f,%.3f,%.3f]\n"
           name fcount (if wt then "ok" else "no") genus !vol a b c d e f)
    end) scene.parts;
  Buffer.contents buf


let part_tris ?(n=96) p =
  match p.mesh with
  | Some m ->
    List.concat_map (fun f ->
      let vs = List.map (fun i ->
        let v = m.Mesh.verts.(i) in (v.Math.x, v.Math.y, v.Math.z)) f in
      let rec fan = function
        | a :: b :: (c :: _ as tl) -> (a,b,c) :: fan (a::tl)
        | _ -> [] in
      fan vs) m.Mesh.faces
  | None -> mesh_tris ~n p.sdf

(* ---- strands in a file (upstream 1.3.2 cli.rt coats() +
   coat.rt): chosen parts with fur(export=N>0) gain tube parts
   <part>.fur<k> right after them, at most eight colour looks,
   about N strands each and 100000 over all chosen parts.
   Bound parts grow at rest and rebind. Returns the expanded
   chosen list and the log lines, in part order. ---- *)
let coat_tubes name p rest_mesh hair looks bind =
  let ts = Array.of_list (snd (Mesh.tri_mesh rest_mesh)) in
  let total = ref 0 in
  let parts = Array.to_list (Array.mapi (fun k look ->
    let verts = ref [] and from = ref [] and faces = ref [] in
    let roots = ref [] in
    let nverts = ref 0 and nfrom = ref 0 in
    let ring (s : Render.section) n =
      let at = !nverts in
      for i = 0 to n - 1 do
        verts := (if i = 0 then Math.add s.Render.sp s.Render.slow
                  else if i = 1 then Math.sub s.Render.sp s.Render.sside
                  else Math.add s.Render.sp s.Render.sside) :: !verts;
        incr nverts
      done;
      at in
    let weave a c code =
      let code = ref code in
      while !code > 0 do
        let at k =
          let d = (!code lsr k) land 7 in
          if d < 4 then a + d - 1 else c + d - 4 in
        faces := [at 0; at 3; at 6] :: !faces;
        code := !code lsr 9
      done in
    let a = ref (-1) in
    for i = 0 to Array.length hair - 1 do
      let s = hair.(i) in
      let on = not s.Render.sroot
               && fst (Render.coat_nearest looks s.Render.sdark) = k in
      if on && !a < 0 then begin
        (* upstream tools/fbx build.py coat::tubes patch: a
           run of tube vertices starts here, on this section's
           triangle at its barycentric place *)
        roots := (!nverts, s.Render.snear / 3,
                  fst s.Render.suv, snd s.Render.suv) :: !roots;
        a := ring hair.(i - 1) 3;
        weave !a !a 0o231
      end;
      let last = i + 1 >= Array.length hair
                 || hair.(i + 1).Render.sroot in
      let c = ring s (if not on then 0 else if last then 1 else 3) in
      if !a >= 0 && not s.Render.sroot then
        weave !a c (if not on then 0o321
                    else if last then 0o413432421
                    else 0o643413562632451521);
      a := if on && not last then c else -1;
      while !nfrom < !nverts do
        let near = s.Render.snear in
        from := (if near / 3 < Array.length ts then
                   let (x, y, z) = ts.(near / 3) in
                   if near mod 3 = 0 then x
                   else if near mod 3 = 1 then y else z
                 else 0) :: !from;
        incr nfrom
      done
    done;
    let mesh = { Mesh.verts = Array.of_list (List.rev !verts);
                 faces = List.rev !faces } in
    total := !total + List.length mesh.Mesh.faces;
    let skin_bind = match bind with
      | Some b ->
        Some (Rig.rebind mesh b
                (Array.of_list (List.rev !from)))
      | None -> None in
    let tone = Render.coat_tone look in
    let fur_name = Printf.sprintf "%s.fur%d" name (k + 1) in
    (fur_name,
     { p with mesh = Some mesh; fur = None; coat = true;
              coat_roots = List.rev !roots;
              mat_name = fur_name;
              color = (tone.Math.x, tone.Math.y, tone.Math.z);
              metal = 0.; alpha = 1.; emissive = (0., 0., 0.);
              emit_str = 1.; transmission = 0.; shader = "";
              tex = None;
              tex_paths = [None; None; None; None; None];
              skin = []; skin_bind; smooth_angle = 180.;
              inst_src = None; uv = None; uv_soup = None; gauss = None; thin = false }))
    looks) in
  (parts, !total)
let coats chosen =
  let export_of p = match p.fur with
    | Some f when Array.length f.fur_num > 7 -> f.fur_num.(7)
    | _ -> 0. in
  let all = List.fold_left (fun a (_, p) -> a +. export_of p)
              0. chosen in
  if all <= 0. then (chosen, [])
  else begin
    (* upstream coats(): pictures load first, then each chosen
       part grows its strands at rest in a discarded render *)
    let images = ref [] and cache = ref [] in
    let image_index srgb path =
      match List.find_opt (fun (p0, s0, _) -> p0 = path && s0 = srgb)
              !cache with
      | Some (_, _, i) -> i
      | None ->
        let (iw, ih, px) = load_picture ~srgb path in
        images := Render.with_mips { Render.iw; ih; ipx = px }
                  :: !images;
        let i = List.length !images in
        cache := (path, srgb, i) :: !cache; i in
    List.iter (fun (_, p) ->
      if export_of p > 0. then
        List.iteri (fun k path -> match path with
          | Some path -> ignore (image_index (k = 0) path)
          | None -> ()) p.tex_paths) chosen;
    Render.set_images (Array.of_list (List.rev !images));
    Render.set_air { Render.wind = v3_of_vec scene.air_wind;
                     gust = scene.air_gust; atime = scene.air_t;
                     aunit = Export.unit_mm scene.unit /. 1000. };
    let logs = ref [] in
    let expanded = List.concat_map (fun (name, p) ->
      let much_want = export_of p in
      if much_want <= 0. then [(name, p)]
      else match p.fur with
      | None -> [(name, p)]
      | Some f ->
        let (rest_mesh, bind) = match p.mesh, p.skin_bind with
          | Some m, Some b
            when b.Rig.mark = Rig.mark m.Mesh.verts 0L ->
            ({ m with Mesh.verts =
                Array.map (fun r -> r.Rig.p) b.Rig.rest }, Some b)
          | Some m, _ -> (m, None)
          | None, _ ->
            let tris = part_tris p in
            let verts = Hashtbl.create 8192 in
            let vlist = ref [] in
            let vid ((x, y, z) as key) =
              match Hashtbl.find_opt verts key with
              | Some i -> i
              | None ->
                let i = List.length !vlist in
                Hashtbl.add verts key i;
                vlist := Math.v3 x y z :: !vlist; i in
            let faces = List.map (fun (a, b, c) ->
              [vid a; vid b; vid c]) tris in
            ({ Mesh.verts = Array.of_list (List.rev !vlist);
               faces }, None) in
        let sh = Export.shade
          ~even:(p.skin_bind = None && p.uv = None)
          ~crease:(if p.smooth_angle = 0. then 35.
                   else max p.smooth_angle 0.)
          ~smooth:p.smooth_angle rest_mesh in
        let nverts = Array.length rest_mesh.Mesh.verts in
        (* upstream at_rest: rest verts projected into the
           part's axes (fur always turns), face middles after *)
        let (a0, a1, a2) = p.axes in
        let proj q =
          let d (ux, uy, uz) =
            q.Math.x *. ux +. q.Math.y *. uy +. q.Math.z *. uz in
          Math.v3 (d a0) (d a1) (d a2) in
        let maxk = Array.fold_left max (nverts - 1) sh.Export.idx in
        let rest_verts = Array.make (maxk + 1) Math.zero in
        for i = 0 to nverts - 1 do
          rest_verts.(i) <- proj rest_mesh.Mesh.verts.(i)
        done;
        Array.iteri (fun j k ->
          if k >= nverts then rest_verts.(k) <- proj sh.Export.pos.(j))
          sh.Export.idx;
        let (plo, phi) = Array.fold_left (fun (l, h) q ->
          (Math.vmin l q, Math.vmax h q))
          (Math.v3 1e30 1e30 1e30,
           Math.v3 (-1e30) (-1e30) (-1e30)) rest_verts in
        let ntris = Array.length sh.Export.pos / 3 in
        let tris = Array.init ntris (fun i ->
          let a = sh.Export.pos.(i * 3)
          and b = sh.Export.pos.(i * 3 + 1)
          and c = sh.Export.pos.(i * 3 + 2) in
          { Render.p0 = a; e1 = Math.sub b a; e2 = Math.sub c a;
            n0 = sh.Export.nrm.(i * 3);
            n1 = sh.Export.nrm.(i * 3 + 1);
            n2 = sh.Export.nrm.(i * 3 + 2); mat = 0 }) in
        let rest_tris = Array.init ntris (fun i ->
          [| rest_verts.(sh.Export.idx.(i * 3));
             rest_verts.(sh.Export.idx.(i * 3 + 1));
             rest_verts.(sh.Export.idx.(i * 3 + 2)) |]) in
        (* one material for the part, as render prep builds it
           (pieces/differ over shells is the labelled residual) *)
        let kind = shader_kind p.shader in
        let unit = Export.unit_mm scene.unit /. 1000. in
        let grain = kind = Render.sh_wood
                    || kind = Render.sh_marble || p.fin = 3 in
        let d = Math.sub phi plo in
        let (fscale, fbump, fsss, fin_k) =
          fit_shader kind p.shader_scale p.bump p.sss
            p.sss_radius (Math.len d) in
        let (er, eg, eb) = p.emissive in
        let mat = { Render.base = v3_of_vec p.color;
          metallic = p.metal; rough = p.rough;
          transmission = p.transmission; ior = p.ior;
          clearcoat = p.clearcoat; sheen = p.sheen;
          emit = Math.v3 (er *. p.emit_str) (eg *. p.emit_str)
                   (eb *. p.emit_str);
          alpha = p.alpha; depth = p.depth; cc_a = 0.0025;
          sss_w = 1. } in
        let ti = [|0; 0; 0; 0; 0; 0|] in
        List.iteri (fun k path -> match path with
          | Some path when k < 6 ->
            ti.(k) <- image_index (k = 0) path
          | _ -> ()) p.tex_paths;
        let part_uvs = match p.mesh with
          | Some m when p.use_uv ->
            (match soup_of_part p with
             | Some soup ->
               let corners = Mesh.uv_soup_corners m soup in
               if Array.length corners
                  = 3 * List.length (snd (Mesh.tri_mesh m))
               then Some corners else None
             | None -> None)
          | _ -> None in
        let fur = Render.comb_fur
          { Render.num = Array.copy f.fur_num;
            lie = v3_of_vec f.fur_lie;
            fcolor = (match f.fur_color with
              | Some c -> v3_of_vec c
              | None -> Math.v3 (-1.) (-1.) (-1.));
            ftip = (match f.fur_tip with
              | Some c -> v3_of_vec c
              | None -> Math.v3 (-1.) (-1.) (-1.));
            mid = Math.zero; first = 0 } plo phi 0 in
        let (center, grain_x, grain_up, snow) =
          if not grain then
            (Math.mul (Math.add plo phi) 0.5,
             Math.v3 1. 0. 0., Math.v3 0. 0. 1., p.snow)
          else begin
            let x = ref Math.zero in
            List.iter (fun face ->
              match List.rev face with
              | a0 :: _ ->
                let a = ref a0 in
                List.iter (fun b ->
                  if b < Array.length rest_verts
                     && !a < Array.length rest_verts then begin
                    let e = Math.sub rest_verts.(b)
                              rest_verts.(!a) in
                    if Math.dot e e
                       > Math.dot !x !x *. 1.001 then x := e
                  end;
                  a := b) face
              | [] -> ()) rest_mesh.Mesh.faces;
            let x = Math.norm !x in
            let thin = ref 1e300 and wide = ref 0. in
            let up = ref (Math.v3 0. 0. 1.) in
            List.iter (fun (axis, w, c) ->
              if abs_float c < 0.7 then begin
                wide := max !wide w;
                if w < !thin *. 0.999 then
                  (up := axis; thin := w)
              end)
              [(Math.v3 1. 0. 0., d.Math.x, x.Math.x);
               (Math.v3 0. 1. 0., d.Math.y, x.Math.y);
               (Math.v3 0. 0. 1., d.Math.z, x.Math.z)];
            let snow =
              if kind = Render.sh_wood && p.snow = 0.
                 && p.shader_scale < 0. && !wide *. unit > 0.3
              then -0.11 /. unit else p.snow in
            (Math.mul (Math.add plo phi) 0.5, x, !up, snow)
          end in
        let extra = { Render.default_extra with
          Render.shader = kind; color2 = v3_of_vec p.color2;
          shader_scale = fscale; bump = fbump;
          center; half_height = (phi.Math.z -. plo.Math.z) *. 0.5;
          sss = fsss; sss_color = v3_of_vec p.sss_color;
          sss_radius = v3_of_vec p.sss_radius;
          snow; lit = p.lit; fin = p.fin; fin_k;
          wear = p.wear; rough_var = p.rough_var;
          round_fx = 0.; grain_x; grain_up;
          emissive = v3_of_vec p.emissive;
          emission_strength = p.emit_str; ti;
          tscale = (if part_uvs <> None then -1.
                    else p.tex_scale);
          fur = Some fur; dirt = p.dirt; rest = true;
          edge = v3_of_vec p.edge;
          aniso = p.aniso; brush = p.brush;
          uv_axes = (let ((a,b,c),(dd,e,f2),(g,h,i)) = p.axes in
                     (Math.v3 a b c, Math.v3 dd e f2,
                      Math.v3 g h i)) } in
        Render.set_material_extras [| extra |];
        Render.set_tri_rest
          (Array.map (fun t -> (t.(0), t.(1), t.(2))) rest_tris);
        Render.set_tri_uvs
          (Array.make ntris (Math.zero, Math.zero, Math.zero));
        Render.set_tri_edges [||];
        let area = Mesh.area rest_mesh in
        let much = if area > 0.
          then much_want /. max (all *. 1e-5) 1. /. area
          else 0. in
        let hair = Render.grow_sections much tris rest_tris
                     (Render.bvh_order tris) [| mat |] in
        let looks = Render.coat_looks hair in
        let (tube_parts, tube_tris) =
          coat_tubes name p rest_mesh hair looks bind in
        let strands = if Array.length hair = 0 then 0
          else hair.(Array.length hair - 1).Render.sstrand in
        logs := Printf.sprintf
          "%s: %d strands of its fur go into the file, %d triangles"
          name strands tube_tris :: !logs;
        (name, p) :: tube_parts) chosen in
    (expanded, List.rev !logs)
  end

(* Export via the copied upstream writers: Export (stl/obj/glb)
   and Files (3mf/step/ply/off/amf/dae/x3d/wrl/usda/usdz/svg,
   with unit scaling and closed-solid checks). Mesh parts go out
   as their mesh; mesh-less parts fall back to surface nets. *)
let export_mesh path fmt =
  let mesh_of_part p =
    match p.mesh with
    | Some m -> m
    | None ->
        let tris = part_tris p in
        let verts = Hashtbl.create 8192 in
        let vlist = ref [] in
        let vid (x,y,z) =
          match Hashtbl.find_opt verts (x,y,z) with
          | Some i -> i
          | None ->
              let i = Hashtbl.length verts in
              Hashtbl.replace verts (x,y,z) i;
              vlist := Math.v3 x y z :: !vlist; i in
        let faces = List.map (fun (a,b,c) -> [vid a; vid b; vid c]) tris in
        { Mesh.verts = Array.of_list (List.rev !vlist); faces } in
  let named =
    let live = List.filter (fun (name, _) ->
      not (String.length name > 0 && name.[0] = '_')) scene.parts in
    if live = [] then scene.parts else live in
  let parts = List.map (fun (name, p) -> (name, p, mesh_of_part p)) named in
  let tri_count = List.fold_left (fun acc (_, _, m) ->
    acc + List.length (snd (Mesh.tri_mesh m))) 0 parts in
  (* part.color is linear (script sRGB converted once in mat(),
     presets/load factors already linear): pass through as-is *)
  (* upstream uvs(): soup looked up on the exported triangles *)
  let valid_uv p m = match soup_of_part p with
    | Some soup ->
      let corners = Mesh.uv_soup_corners m soup in
      if Array.length corners
         = 3 * List.length (snd (Mesh.tri_mesh m))
      then Some (Array.to_list
                   (Array.map (fun q -> (q.Math.x, q.Math.y))
                      corners))
      else None
    | None -> None in
  let data =
    match fmt with
    | "obj" ->
        Export.obj_with_uv (List.map (fun (n, p, m) ->
          match valid_uv p m with
          | Some corners ->
              let (tverts, tris) = Mesh.tri_mesh m in
              let rec group = function
                | a :: b :: c :: rest -> [ a; b; c ] :: group rest
                | _ -> [] in
              (n, { Mesh.verts = tverts;
                    faces = List.map (fun (a, b, c) -> [ a; b; c ])
                              tris },
               Some (group corners))
          | None -> (n, m, None)) parts)
    | "glb" ->
        (* Export.glb_with_uv welds per-corner UVs (box: 24 verts,
           u16 indices) and means the pattern colour itself:
           pass the original colour and the real shader scale *)
        Export.glb_with_uv (List.map (fun (n, p, m) ->
          let (r,g,b) = p.color in
          let (er,eg,eb) = p.emissive in
          (n, m, { Export.name = p.mat_name; color = Math.v3 r g b;
                   alpha = p.alpha;
                   metallic = p.metal; roughness = p.rough;
                   emissive = Math.v3 er eg eb;
                   emission_strength = p.emit_str;
                   transmission = p.transmission; ior = p.ior;
                   clearcoat = p.clearcoat; sheen = p.sheen;
                   shader = p.shader;
                   color2 = (let (r2,g2,b2) = p.color2 in
                             Math.v3 r2 g2 b2);
                   shader_scale = p.shader_scale },
           valid_uv p m)) parts)
    | "3mf" | "step" | "stp" | "ply" | "off" | "amf" | "dae"
    | "x3d" | "wrl" | "usda" | "usdz" | "svg" ->
        let code = match fmt with
          | "3mf" -> 3 | "step" -> 4 | "stp" -> 5 | "ply" -> 6
          | "off" -> 7 | "amf" -> 8 | "dae" -> 9 | "x3d" -> 10
          | "wrl" -> 11 | "usda" -> 12 | "usdz" -> 13 | _ -> 14 in
        let fparts = List.map (fun (n, p, m) ->
          let (r,g,b) = p.color in
          let (er,eg,eb) = p.emissive in
          { Files.pname = n; mesh = m;
            mat = { Files.mname = p.mat_name; color = Math.v3 r g b;
                    color2 = (let (r2,g2,b2) = p.color2 in
                              Math.v3 r2 g2 b2);
                    shader = p.shader;
                    metallic = p.metal; roughness = p.rough;
                    alpha = p.alpha; transmission = p.transmission;
                    emissive = Math.v3 er eg eb;
                    emission_strength = p.emit_str } })
          parts in
        (match Files.write code fparts scene.unit with
         | Ok data -> data
         | Error why -> failwith why)
    | _ -> Export.stl (List.map (fun (_, _, m) -> m) parts)
  in
  let oc = open_out_bin path in
  output_string oc data; close_out oc;
  tri_count

(* GLB with animation clips: per-part mesh at frame 0, node
   translation keyframes from part centroid motion sampled by
   rerunning the script (clip name in env, t from 0). Parts
   whose shape changes stay stills in shape, moving by centroid. *)
let part_centroid p =
  if p.tpos <> (0.,0.,0.) || p.skin <> [] then p.tpos
  else match p.mesh with
  | Some m when m.Mesh.faces <> [] ->
      let (lo, hi) = Mesh.bbox m in
      let c = Math.lerp lo hi 0.5 in
      (c.Math.x, c.Math.y, c.Math.z)
  | _ ->
  let n = 24 and lo = -3. and hi = 3. in
  let step = (hi -. lo) /. float_of_int n in
  let sx = ref 0. and sy = ref 0. and sz = ref 0. and c = ref 0 in
  for i = 0 to n do for j = 0 to n do for k = 0 to n do
    let x = lo +. step *. float_of_int i in
    let y = lo +. step *. float_of_int j in
    let z = lo +. step *. float_of_int k in
    if p.sdf (x,y,z) < 0. then begin
      sx := !sx +. x; sy := !sy +. y; sz := !sz +. z; incr c
    end
  done done done;
  if !c = 0 then (0.,0.,0.)
  else let m = float_of_int !c in (!sx/.m, !sy/.m, !sz/.m)

let export_glb_anim ?(merge=false) ?(merge_warn=ref "") path script =
  (* P2-8: BOB_FAST_EXPORT=1 skips the animated/scene writer
     (shade/weld/render prep) for plain geometry *)
  if not merge && Export.fast_export ()
     && scene.clips = [] && scene.frames <= 1
     && scene.groups = []
     && List.for_all (fun (_, p) -> p.skin = []
                       && p.skin_bind = None) scene.parts
  then export_mesh path "glb"
  else begin
  (* Animated/skinned GLB. Base meshes go through the same weld
     as Export.glb_with_uv (Export.shade + Export.weld: pos+normal
     +UV corner sharing, Y-up, TEXCOORD_0 v flipped, u16 indices
     when they fit, mean pattern colour). Skinned parts export
     the rest shape with exact Rig.bind shares (JOINTS_0/
     WEIGHTS_0, half bones after the bones), a skeleton node
     with the bone hierarchy, inverse bind translations, and
     per-bone rotation (plus root translation) channels sampled
     from the exact rig. Texture pictures are not embedded:
     upstream writes extras bob_texture/bob_tscale. *)
  (* cli.rt film(): a named clip is sampled frame 0..last
     inclusive, last = round(secs*fps), so a repeating clip's
     last key is its first pose again; speed is the last
     frame's cycle() speed. Frame reruns are quiet: the first
     eval already warned. *)
  (* cli.rt film() samples the chosen parts only: the parts in
     the scene on entry are the selection (--out/--scene) *)
  (* upstream Jf: shortest round-trip float, not %g *)
  let jf x =
    if Float.is_finite x then Num.f64_to_string x else "0" in
  let jstr s =
    let buf = Buffer.create (String.length s + 2) in
    Buffer.add_char buf '"';
    String.iter (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 ->
        Printf.bprintf buf "\\u%04x" (Char.code c)
      | c -> Buffer.add_char buf c) s;
    Buffer.add_char buf '"';
    Buffer.contents buf in
  (* fur(export=) tube parts (coat) ride on the part before
     them: no node of their own, more primitives of its mesh,
     moving with it (upstream export.rt rest > 0) *)
  let entry_coats =
    let acc = ref [] and parent = ref "" in
    List.iter (fun (n, p) ->
      if p.coat then acc := (!parent, (n, p)) :: !acc
      else parent := n) scene.parts;
    List.rev !acc in
  let chosen = List.filter_map (fun (n, p) ->
    if p.coat then None else Some n) scene.parts in
  (* upstream export.rt glb(): lights/camera/groups of the scene
     as evaluated, before film() reruns it per frame *)
  let entry_lights = scene.rlights in
  let entry_world = scene.rworld in
  let entry_sun_color = scene.sun_color in
  let entry_sun_size = scene.sun_size in
  let entry_cam_set = scene.cam_set in
  let entry_cam_at = scene.cam_at in
  let entry_cam_look = scene.cam_look in
  let entry_fov = scene.fov in
  let entry_render_size = scene.render_size in
  let entry_groups = scene.groups in
  let entry_unit = scene.unit in
  (* inst placements of the entry scene, by part name *)
  let entry_placements =
    List.map2 (fun (n, _) pl -> (n, pl))
      scene.parts scene.placements in
  let entry_glb_groups = scene.glb_groups in
  let named = scene.clips <> [] in
  let clips = if named then scene.clips
    else [("clip", float_of_int scene.frames /. scene.fps,
           false)] in
  let fps = scene.fps in
  let saved_quiet = !quiet_warn in
  (* convert: no script to rerun, the entry scene is the film *)
  let sampled = if script = "" then
      [("clip", 0., false, 0.,
        [(List.filter_map (fun (n,p) ->
            if p.coat then None
            else Some (n, p, part_centroid p)) scene.parts,
          scene.cam_at, scene.cam_look, scene.fov)])]
    else List.mapi (fun ci (name, dur, loops) ->
    let count, last =
      if named then
        let n = max 1 (int_of_float (Float.round (dur *. fps))) in
        (n, n)
      else
        (* upstream film(): unnamed last = n (samples 0..n
           inclusive), or 0 when n < 2 *)
        let n = scene.frames in
        (n, if n < 2 then 0 else n) in
    let speed = ref 0. in
    quiet_warn := true;
    if named then clip_pick := ci + 1;
    let frames = List.init (last + 1) (fun fr ->
      fast_bind := not (ci = 0 && fr = 0);
      reset ();
      env_set "clip" (VStr name);
      env_set "t" (VNum (float_of_int fr /. fps));
      env_set "frame" (VNum (float_of_int fr));
      env_set "fps" (VNum fps);
      env_set "frames" (VNum (float_of_int count));
      run_script script;
      speed := scene.speed;
      (List.map (fun (n,p) -> (n, p, part_centroid p))
         (if chosen = [] then scene.parts
          else List.filter (fun (n,_) -> List.mem n chosen)
                 scene.parts),
       scene.cam_at, scene.cam_look, scene.fov)) in
    clip_pick := 0;
    fast_bind := false;
    quiet_warn := saved_quiet;
    (name, dur, loops, !speed, frames)) clips in
  (* export.rt curve(): how far a repeating clip's last key is
     from its first, over the channels that are not free (root
     translation is free); under 0.002 the last key is replaced
     by the first, else cli.rt animated() warns once. *)
  let apart3 (a,b,c) (d,e,f) =
    max (abs_float (a-.d)) (max (abs_float (b-.e)) (abs_float (c-.f))) in
  let clip_open frames =
    match frames, List.rev frames with
    | (ps0, at0, look0, _) :: _, (ps1, at1, look1, _) :: _ ->
        let open_ = ref (max (apart3 at0 at1) (apart3 look0 look1)) in
        let bump d = if d > !open_ then open_ := d in
        List.iter (fun (n, p0, c0) ->
          match List.find_opt (fun (m,_,_) -> m = n) ps1 with
          | None -> ()
          | Some (_, p1, c1) ->
              (match p0.skin_bind, p1.skin_bind with
               | Some b0, Some b1 ->
                   let n0 = Rig.bone_count b0.Rig.rig in
                   for i = 0 to min n0 (Rig.bone_count b1.Rig.rig) - 1 do
                     if (Rig.get b0.Rig.rig i).Rig.up < n0 then begin
                       let q0 = (Rig.get b0.Rig.rig i).Rig.q
                       and q1 = (Rig.get b1.Rig.rig i).Rig.q in
                       bump (max (abs_float (q0.Rig.v.Math.x -. q1.Rig.v.Math.x))
                             (max (abs_float (q0.Rig.v.Math.y -. q1.Rig.v.Math.y))
                              (max (abs_float (q0.Rig.v.Math.z -. q1.Rig.v.Math.z))
                                   (abs_float (q0.Rig.w -. q1.Rig.w)))))
                     end
                   done
               | _ ->
                   bump (apart3 p0.tpos p1.tpos);
                   bump (apart3 c0 c1);
                   bump (apart3 p0.tscale p1.tscale);
                   let (ax,ay,az) = p0.trot and (bx,by,bz) = p1.trot in
                   let q0 = Rig.Quat.euler (Math.v3 ax ay az)
                   and q1 = Rig.Quat.euler (Math.v3 bx by bz) in
                   bump (max (abs_float (q0.Rig.v.Math.x -. q1.Rig.v.Math.x))
                         (max (abs_float (q0.Rig.v.Math.y -. q1.Rig.v.Math.y))
                          (max (abs_float (q0.Rig.v.Math.z -. q1.Rig.v.Math.z))
                               (abs_float (q0.Rig.w -. q1.Rig.w))))))) ps0;
        !open_
    | _ -> 0. in
  ignore clip_open;
  let sampled = List.map (fun (name, dur, loops, speed, frames) ->
    (name, dur, loops, speed, 0., frames)) sampled in
  let base_parts = match sampled with
    | (_,_,_,_,_,frames) :: _ ->
        (match frames with (f,_,_,_) :: _ -> f | [] -> [])
    | [] -> [] in
  let mesh_of_part_early p =
    match p.skin_bind, p.mesh with
    | Some b, Some m ->
        { Mesh.verts = Array.map (fun r -> r.Rig.p) b.Rig.rest;
          faces = m.Mesh.faces }
    | _, Some m -> m
    | _, None ->
        let tris = part_tris p in
        let verts = Hashtbl.create 8192 in
        let vlist = ref [] in
        let vid (x,y,z) =
          match Hashtbl.find_opt verts (x,y,z) with
          | Some i -> i
          | None ->
              let i = Hashtbl.length verts in
              Hashtbl.replace verts (x,y,z) i;
              vlist := Math.v3 x y z :: !vlist; i in
        let faces = List.map (fun (a,b,c) -> [vid a; vid b; vid c]) tris in
        { Mesh.verts = Array.of_list (List.rev !vlist); faces } in
  (* --merge: plain still parts become one synthetic merged
     part in base_parts; the rest keep their own nodes,
     animation, groups and units through this same writer *)
  let merged_shade = ref None in
  let merged_looks = ref [] in
  let base_parts =
    if not merge then base_parts
    else begin
      let coat_parents = List.map fst entry_coats in
      let varies vals = match vals with
        | [] -> false
        | h :: _ -> List.exists (fun v ->
            let (a,b,c) = h and (d,e,f) = v in
            abs_float (a-.d) > 1e-4 || abs_float (b-.e) > 1e-4
            || abs_float (c-.f) > 1e-4) vals in
      let moving name =
        let entries = List.concat_map (fun (_,_,_,_,_,frames) ->
          List.filter_map (fun (ps,_,_,_) ->
            List.find_opt (fun (n,_,_) -> n = name) ps) frames)
          sampled in
        varies (List.map (fun (_,_,c) -> c) entries)
        || varies (List.map (fun (_,p,_) -> p.tpos) entries)
        || varies (List.map (fun (_,p,_) -> p.trot) entries)
        || varies (List.map (fun (_,p,_) -> p.tscale) entries) in
      let why name p =
        if p.fur <> None || List.mem name coat_parents then "fur"
        else if p.skin <> [] || p.skin_bind <> None || moving name
        then "moving"
        else if p.alpha < 1. || p.transmission > 0. then "see-through"
        else if p.sheen > 0. then "sheen"
        else if List.exists (fun t -> t <> None) p.tex_paths
        then "textured"
        else "" in
      let judged = List.map (fun ((name,p,_) as e) ->
        (e, why name p)) base_parts in
      let left = List.filter_map (fun ((name,_,_), w) ->
        if w = "" then None else Some (name, w)) judged in
      merge_warn := (if left = [] then ""
        else "--merge left these parts on their own: "
             ^ String.concat ", "
                 (List.map (fun (n,w) -> n ^ " (" ^ w ^ ")") left));
      let eligible = List.filter_map (fun (e,w) ->
        if w = "" then Some e else None) judged in
      match eligible with
      | [] -> base_parts
      | (_, first_p, _) :: _ ->
          let looks = ref [] in
          let look_i p =
            let (r,g,b) = p.color and (er,eg,eb) = p.emissive in
            let key = (r,g,b,p.clearcoat,p.rough,p.metal,
                       er *. p.emit_str, eg *. p.emit_str,
                       eb *. p.emit_str) in
            let rec go i = function
              | [] -> looks := !looks @ [key]; i
              | k :: _ when k = key -> i
              | _ :: rest -> go (i+1) rest in
            go 0 !looks in
          let pos = ref [] and nrm = ref [] and uvs = ref [] in
          List.iter (fun (name, p, _) ->
            let copy = match List.assoc_opt name entry_placements with
              | Some pl -> pl | None -> None in
            let sp = match copy with
              | Some c -> c.g_source | None -> p in
            let m = mesh_of_part_early sp in
            let sh = Export.shade
              ~even:(sp.skin_bind = None && sp.uv = None)
              ~crease:(if sp.smooth_angle = 0. then 35.
                       else max sp.smooth_angle 0.)
              ~smooth:sp.smooth_angle m in
            let li = look_i p in
            Array.iteri (fun ci _ ->
              let q = sh.Export.pos.(ci) in
              let n = sh.Export.nrm.(ci) in
              let (q, n) = match copy with
                | None -> (q, n)
                | Some c ->
                    let a = c.g_mat in
                    let q' = Math.v3
                      (a.(0)*.q.Math.x +. a.(1)*.q.Math.y
                       +. a.(2)*.q.Math.z +. a.(3))
                      (a.(4)*.q.Math.x +. a.(5)*.q.Math.y
                       +. a.(6)*.q.Math.z +. a.(7))
                      (a.(8)*.q.Math.x +. a.(9)*.q.Math.y
                       +. a.(10)*.q.Math.z +. a.(11)) in
                    (* inverse-transpose via cofactors *)
                    let c00 = a.(5)*.a.(10) -. a.(6)*.a.(9)
                    and c01 = a.(6)*.a.(8) -. a.(4)*.a.(10)
                    and c02 = a.(4)*.a.(9) -. a.(5)*.a.(8)
                    and c10 = a.(2)*.a.(9) -. a.(1)*.a.(10)
                    and c11 = a.(0)*.a.(10) -. a.(2)*.a.(8)
                    and c12 = a.(1)*.a.(8) -. a.(0)*.a.(9)
                    and c20 = a.(1)*.a.(6) -. a.(2)*.a.(5)
                    and c21 = a.(2)*.a.(4) -. a.(0)*.a.(6)
                    and c22 = a.(0)*.a.(5) -. a.(1)*.a.(4) in
                    let n' = Math.v3
                      (c00*.n.Math.x +. c01*.n.Math.y +. c02*.n.Math.z)
                      (c10*.n.Math.x +. c11*.n.Math.y +. c12*.n.Math.z)
                      (c20*.n.Math.x +. c21*.n.Math.y +. c22*.n.Math.z) in
                    (q', Math.norm n') in
              pos := q :: !pos; nrm := n :: !nrm;
              uvs := li :: !uvs) sh.Export.idx) eligible;
          merged_looks := !looks;
          let nlooks = List.length !looks in
          let side = let rec go s =
              if s * s >= nlooks then s else go (s * 2) in go 1 in
          let pos = Array.of_list (List.rev !pos) in
          let nrm = Array.of_list (List.rev !nrm) in
          let uv_list = List.map (fun li ->
            let x = li mod side and y = li / side in
            ((float_of_int x +. 0.5) /. float_of_int side,
             1. -. (float_of_int y +. 0.5) /. float_of_int side))
            (List.rev !uvs) in
          let faces = List.init (Array.length pos / 3)
            (fun i -> [3*i; 3*i+1; 3*i+2]) in
          merged_shade := Some
            { Export.pos; nrm;
              idx = Array.init (Array.length pos) Fun.id;
              uv = Array.of_list
                (List.map (fun (u,v) -> Math.v3 u v 1.) uv_list);
              fan = [||] };
          let max_light = List.fold_left (fun acc
              (_,_,_,_,_,_,er,eg,eb) ->
            max acc (max er (max eg eb))) 0. !looks in
          let synthetic =
            { first_p with mat_name = "merged";
              color = (1.,1.,1.); metal = 1.; rough = 1.;
              emissive = (if max_light > 0. then (1.,1.,1.)
                          else (0.,0.,0.));
              emit_str = (if max_light > 0. then max_light else 1.);
              transmission = 0.; alpha = 1.; shader = "";
              clearcoat = (if List.exists
                    (fun (_,_,_,cc,_,_,_,_,_) -> cc > 0.) !looks
                  then 1. else 0.);
              sheen = 0.; fur = None; coat = false;
              skin = []; skin_bind = None; tex = None;
              tex_paths = [None;None;None;None;None];
              use_uv = true; pivot = (0.,0.,0.); pivot_mode = "";
              uv = Some uv_list; uv_soup = None;
              smooth_angle = 0.; inst_src = None;
              mesh = Some { Mesh.verts = pos; faces };
              thin = List.exists (fun (_, q, _) -> q.thin) eligible } in
          let placed = ref false in
          List.filter_map (fun ((name,_,_) as e) ->
            if List.exists (fun (n,_,_) -> n = name) eligible then
              if !placed then None
              else begin placed := true;
                Some ("merged", synthetic, (0.,0.,0.)) end
            else Some e) base_parts
    end in
  let bin = Buffer.create 65536 in
  let views = ref [] and accessors = ref [] in
  let add_view ?target data =
    let off = Buffer.length bin in
    Buffer.add_bytes bin data;
    while Buffer.length bin mod 4 <> 0 do Buffer.add_char bin '\x00' done;
    views := (off, Bytes.length data, target) :: !views;
    List.length !views - 1 in
  let f32s vals =
    let b = Bytes.create (4 * List.length vals) in
    List.iteri (fun i x ->
      Bytes.set_int32_le b (4*i) (Int32.bits_of_float x)) vals; b in
  let u32s vals =
    let b = Bytes.create (4 * List.length vals) in
    List.iteri (fun i x ->
      Bytes.set_int32_le b (4*i) (Int32.of_int x)) vals; b in
  let u16s vals =
    let b = Bytes.create (2 * List.length vals) in
    List.iteri (fun i x -> Bytes.set_uint16_le b (2*i) x) vals; b in
  let add_accessor view comp count typ extra =
    accessors := Printf.sprintf
      "{\"bufferView\":%d,\"componentType\":%d,\"count\":%d,\"type\":\"%s\"%s}"
      view comp count typ extra :: !accessors;
    List.length !accessors - 1 in
  (* upstream shares/inverse-bind/animation accessors put
     type before count (mesh pos/normal/index the reverse) *)
  let add_accessor_t view comp count typ extra =
    accessors := Printf.sprintf
      "{\"bufferView\":%d,\"componentType\":%d,\"type\":\"%s\",\"count\":%d%s}"
      view comp typ count extra :: !accessors;
    List.length !accessors - 1 in
  let yup (x,y,z) = (x, z, -.y) in
  let yupv (p : Math.v3) = (p.Math.x, p.Math.z, -.p.Math.y) in
  let skin_parts = List.filter (fun (_,p,_) ->
    match p.skin_bind, p.mesh with
    | Some b, Some m ->
      if b.Rig.mark = Rig.mark m.Mesh.verts 0L then true
      else false
    | _ -> false) base_parts in
  let nbones p = match p.skin_bind with
    | Some b -> Rig.bone_count b.Rig.rig | None -> 0 in
  (* node layout (upstream export.rt): parts, lights, camera,
     group nodes, then per skinned part a skeleton node +
     bones + half bones *)
  let cam_varies =
    let cams = List.concat_map (fun (_,_,_,_,_,frames) ->
      List.map (fun (_,at,look,_) -> (at,look)) frames) sampled in
    match cams with
    | [] -> false
    | h :: _ -> List.exists (fun c -> c <> h) cams in
  let cam_nodes = if entry_cam_set || cam_varies then 1 else 0 in
  let glb_lights =
    entry_lights
    @ (if entry_world.Render.sun_strength > 0. then
         [ { Render.kind = Render.Sun; Render.pos = Math.zero;
             Render.dir = Math.neg entry_world.Render.sun_dir;
             Render.color = v3_of_vec entry_sun_color;
             Render.power = entry_world.Render.sun_strength;
             Render.radius = entry_sun_size; Render.size = 1.;
             Render.size2 = 0.; Render.angle = 60.;
             Render.blend = 0.; Render.camera = false;
             Render.soft = 0 } ]
       else []) in
  let group_paths =
    let paths = ref [] in
    List.iter (fun (path, _, _) ->
      let segs = String.split_on_char '/' path in
      let rec prefixes acc = function
        | [] -> []
        | s :: rest ->
            let p = if acc = "" then s else acc ^ "/" ^ s in
            p :: prefixes p rest in
      List.iter (fun p ->
        if not (List.mem p !paths) then paths := !paths @ [p])
        (prefixes "" segs)) entry_groups;
    if merge then
      List.filter (fun path ->
        List.exists (fun (name,_,_) ->
          List.exists (fun (g, ns, _) ->
            (g = path || (String.length g > String.length path
                          && String.sub g 0 (String.length path) = path
                          && g.[String.length path] = '/'))
            && List.exists (fun w -> group_named w name) ns)
            entry_groups) base_parts) !paths
    else !paths in
  let light_base = List.length base_parts in
  let cam_node_idx = light_base + List.length glb_lights in
  let group_base = cam_node_idx + cam_nodes in
  let joint_base = group_base + List.length group_paths in
  (* upstream export.rt quat_look/quat_of: Export's copy *)
  let quat_look (dx, dy, dz) =
    let q = Export.quat_look (Math.v3 dx dy dz) in
    (q.(0), q.(1), q.(2), q.(3)) in
  let light_nodes = List.mapi (fun li l ->
    let (px,py,pz) = yupv l.Render.pos in
    let (qx,qy,qz,qw) = quat_look (yupv l.Render.dir) in
    Printf.sprintf
      "{\"name\":\"light_%d\",\"translation\":[%s,%s,%s],\"rotation\":[%s,%s,%s,%s],\"extensions\":{\"KHR_lights_punctual\":{\"light\":%d}}}"
      li (jf px) (jf py) (jf pz) (jf qx) (jf qy) (jf qz) (jf qw) li) glb_lights in
  let lights_json = String.concat "," (List.mapi (fun li l ->
    let kind_name, ty = match l.Render.kind with
      | Render.Sun -> ("sun", "directional")
      | Render.Area -> ("area", "spot")
      | Render.Spot -> ("spot", "spot")
      | Render.Point -> ("point", "point") in
    let area = l.Render.kind = Render.Area in
    let metres = Export.unit_mm entry_unit /. 1000. in
    let intensity = (match l.Render.kind with
      | Render.Sun -> l.Render.power
      | Render.Area -> l.Render.power /. (2. *. Float.pi)
      | _ -> l.Render.power /. (4. *. Float.pi))
      *. (if l.Render.kind = Render.Sun then 1.
          else metres *. metres) in
    let deg d = d *. Float.pi /. 180. in
    let spot =
      if l.Render.kind = Render.Spot || area then begin
        let inner, outer =
          if area then (0., 1.5707)
          else (deg (l.Render.angle *. 0.5) *. (1. -. l.Render.blend),
                min (deg (l.Render.angle *. 0.5)) 1.5707) in
        Printf.sprintf
          ",\"spot\":{\"innerConeAngle\":%s,\"outerConeAngle\":%s}"
          (jf inner) (jf outer)
      end else "" in
    Printf.sprintf
      "{\"name\":\"%s_%d\",\"type\":\"%s\",\"color\":[%s,%s,%s],\"intensity\":%s%s}"
      kind_name li ty (jf l.Render.color.Math.x) (jf l.Render.color.Math.y)
      (jf l.Render.color.Math.z) (jf intensity) spot) glb_lights) in
  let camera_node =
    if cam_nodes = 0 then []
    else begin
      let (px,py,pz) = yup entry_cam_at in
      let (qx,qy,qz,qw) =
        quat_look (yup (vnorm (vsub entry_cam_look entry_cam_at))) in
      [Printf.sprintf
         "{\"name\":\"camera\",\"camera\":0,\"translation\":[%s,%s,%s],\"rotation\":[%s,%s,%s,%s]}"
         (jf px) (jf py) (jf pz) (jf qx) (jf qy) (jf qz) (jf qw)]
    end in
  (* upstream: parts bound to alike skeletons share one
     skeleton/skin and one set of bone channels *)
  let skin_groups =
    List.fold_left (fun acc ((_,p,_) as sp) ->
      match p.skin_bind with
      | None -> acc
      | Some b ->
          if List.exists (fun (_,q,_) ->
               match q.skin_bind with
               | Some b2 -> Rig.alike b.Rig.rig b2.Rig.rig && Rig.key_of b.Rig.rig 0L true = Rig.key_of b2.Rig.rig 0L true
               | None -> false) acc
          then acc else acc @ [sp]) [] skin_parts in
  let group_index_of p =
    match p.skin_bind with
    | None -> None
    | Some b ->
        let rec go k = function
          | [] -> None
          | (_,q,_) :: rest ->
              (match q.skin_bind with
               | Some b2 when Rig.alike b.Rig.rig b2.Rig.rig && Rig.key_of b.Rig.rig 0L true = Rig.key_of b2.Rig.rig 0L true ->
                   Some k
               | _ -> go (k+1) rest) in
        go 0 skin_groups in
  let skin_bases =
    let acc = ref joint_base in
    List.map (fun (_,p,_) ->
      let b = !acc + 1 in
      acc := b + 2 * nbones p; b) skin_groups in
  let mesh_of_part p =
    match p.skin_bind, p.mesh with
    | Some b, Some m ->
        (* rest shape: bind rest verts, bent faces *)
        { Mesh.verts = Array.map (fun r -> r.Rig.p) b.Rig.rest;
          faces = m.Mesh.faces }
    | _, Some m -> m
    | _, None ->
        let tris = part_tris p in
        let verts = Hashtbl.create 8192 in
        let vlist = ref [] in
        let vid (x,y,z) =
          match Hashtbl.find_opt verts (x,y,z) with
          | Some i -> i
          | None ->
              let i = Hashtbl.length verts in
              Hashtbl.replace verts (x,y,z) i;
              vlist := Math.v3 x y z :: !vlist; i in
        let faces = List.map (fun (a,b,c) -> [vid a; vid b; vid c]) tris in
        { Mesh.verts = Array.of_list (List.rev !vlist); faces } in
  let total_tris = ref 0 in
  let glb_images = ref [] in
  let glb_textures = ref [] in
  let texture_index path =
    match List.find_opt (fun (p, _) -> p = path) !glb_images with
    | Some (_, i) -> i
    | None ->
        let i = List.length !glb_images in
        let data =
          let ic = open_in_bin path in
          let len = in_channel_length ic in
          let b = Bytes.create len in
          really_input ic b 0 len; close_in ic; b in
        let view = add_view data in
        glb_images := !glb_images @ [(path, i)];
        glb_textures := !glb_textures
          @ [Printf.sprintf
               "{\"mimeType\":\"image/png\",\"bufferView\":%d}"
               view];
        i in
  let ext_used = ref [] in
  let uses e =
    if not (List.mem e !ext_used) then ext_used := !ext_used @ [e] in
  let skin_index_of name =
    match List.find_opt (fun (n,_,_) -> n = name) skin_parts with
    | Some (_,p,_) -> group_index_of p
    | None -> None in
  (* GLB pictures: embedded PNGs, deduped by content *)
  let images_rev = ref [] and textures_rev = ref [] in
  let pic_cache = ref [] in
  let add_texture_png png =
    match List.assoc_opt png !pic_cache with
    | Some i -> i
    | None ->
        let view = add_view (Bytes.of_string png) in
        let image_i = List.length !images_rev in
        images_rev := Printf.sprintf
          "{\"bufferView\":%d,\"mimeType\":\"image/png\"}" view
          :: !images_rev;
        let tex_i = List.length !textures_rev in
        textures_rev := Printf.sprintf "{\"source\":%d}" image_i
          :: !textures_rev;
        pic_cache := (png, tex_i) :: !pic_cache; tex_i in
  let texture_of_rgb w h bytes =
    add_texture_png (Export.png_ref w h 3 (Bytes.to_string bytes)) in
  let rgb_of_path path srgb =
    let data =
      try
        let ic = open_in_bin path in
        let len = in_channel_length ic in
        let data = Bytes.create len in
        really_input ic data 0 len; close_in ic; data
      with Sys_error _ ->
        failwith (Printf.sprintf
          "can't read the picture %s: No such file or directory (os error 2)"
          path) in
    if Bytes.length data >= 4
       && Bytes.sub_string data 0 4 = "\x89PNG" then
      match load_png data with
      | Some (w, h, bytes) -> (w, h, bytes)
      | None -> failwith (Printf.sprintf
          "can't read the picture %s: not a whole Radiance .hdr or PNG of 8 or 16 bits (tools/totex.py converts others)"
          path)
    else match decode_hdr data with
      | None -> failwith (Printf.sprintf
          "can't read the picture %s: not a whole Radiance .hdr or PNG of 8 or 16 bits (tools/totex.py converts others)"
          path)
      | Some (w, h, px) ->
          let bytes = Bytes.create (w * h * 3) in
          Array.iteri (fun i c ->
            let enc x =
              let x = clamp x 0. 1. in
              let y = if srgb then
                  if x <= 0.0031308 then 12.92 *. x
                  else 1.055 *. (x ** (1. /. 2.4)) -. 0.055
                else x in
              int_of_float (y *. 255. +. 0.5) in
            Bytes.set_uint8 bytes (i*3) (enc c.Math.x);
            Bytes.set_uint8 bytes (i*3+1) (enc c.Math.y);
            Bytes.set_uint8 bytes (i*3+2) (enc c.Math.z)) px;
          (w, h, bytes) in
  (* upstream export.rt glb() material JSON for one part *)
  let material_json p =
    let (r,g,b) = p.color in
    let (cr,cg,cb) = p.color in
    let (er,eg,eb) = p.emissive in
    let nf x =
      if not (Float.is_finite x) || x < 0. then 0.
      else if x > 1. then 1. else x in
    let tex_path i =
      match List.nth_opt p.tex_paths i with
      | Some (Some path) -> path | _ -> "" in
    let tp0 = match p.tex with Some path -> path | None -> tex_path 0 in
    let tp1 = tex_path 1 and tp2 = tex_path 2 in
    let tp3 = tex_path 3 and tp4 = tex_path 4 in
    let has_uv = p.use_uv && soup_of_part p <> None in
    let pictured = has_uv in
    (* merged synthetic: atlas pictures from the looks *)
    let merged_pics =
      if p.mat_name = "merged" && !merged_looks <> [] then begin
        let looks = !merged_looks in
        let nlooks = List.length looks in
        let side = let rec go s =
            if s * s >= nlooks then s else go (s * 2) in go 1 in
        let w = side * 4 in
        let max_light = List.fold_left (fun acc
            (_,_,_,_,_,_,er,eg,eb) ->
          max acc (max er (max eg eb))) 0. looks in
        let sheet kind =
          let bytes = Bytes.create (w * w * 3) in
          List.iteri (fun li (lr,lg,lb,cc,rough,metal,er,eg,eb) ->
            let bx = (li mod side) * 4 and by = (li / side) * 4 in
            let srgb x =
              let x = clamp x 0. 1. in
              int_of_float ((if x <= 0.0031308 then 12.92 *. x
                else 1.055 *. (x ** (1. /. 2.4)) -. 0.055)
                *. 255. +. 0.5) in
            let lin x = int_of_float (clamp x 0. 1. *. 255. +. 0.5) in
            let (pr,pg,pb) = match kind with
              | 0 -> (srgb lr, srgb lg, srgb lb)
              | 1 -> (lin cc, lin rough, lin metal)
              | _ -> if max_light > 0. then
                       (srgb (er /. max_light),
                        srgb (eg /. max_light),
                        srgb (eb /. max_light))
                     else (0,0,0) in
            for y = by to by + 3 do
              for x = bx to bx + 3 do
                let o = (y * w + x) * 3 in
                Bytes.set_uint8 bytes o pr;
                Bytes.set_uint8 bytes (o+1) pg;
                Bytes.set_uint8 bytes (o+2) pb
              done
            done) looks;
          texture_of_rgb w w bytes in
        Some (sheet 0, sheet 1,
              if max_light > 0. then Some (sheet 2) else None)
      end else None in
    let base_pic =
      if pictured && tp0 <> "" then Some (rgb_of_path tp0 true)
      else None in
    let base_tex = match merged_pics, base_pic with
      | Some (t,_,_), _ -> Some t
      | None, Some (w,h,bytes) -> Some (texture_of_rgb w h bytes)
      | None, None -> None in
    let finish_tex = match merged_pics with
      | Some (_,t,_) -> Some t
      | None ->
        if pictured && (tp1 <> "" || tp3 <> "") then begin
          let rough_pic = if tp1 <> ""
            then Some (rgb_of_path tp1 false) else None in
          let coat_pic = if tp3 <> ""
            then Some (rgb_of_path tp3 false) else None in
          let (w,h) = match base_pic, rough_pic, coat_pic with
            | Some (w,h,_), _, _ -> (w,h)
            | None, Some (w,h,_), _ -> (w,h)
            | None, None, Some (w,h,_) -> (w,h)
            | None, None, None -> (1,1) in
          let lum pic x y =
            match pic with
            | None -> None
            | Some (pw,ph,bytes) ->
                let sx = min (pw-1) (x * pw / w)
                and sy = min (ph-1) (y * ph / h) in
                let o = (sy * pw + sx) * 3 in
                Some ((Bytes.get_uint8 bytes o
                       + Bytes.get_uint8 bytes (o+1)
                       + Bytes.get_uint8 bytes (o+2) + 1) / 3) in
          let bytes = Bytes.create (w * h * 3) in
          for y = 0 to h - 1 do
            for x = 0 to w - 1 do
              let o = (y * w + x) * 3 in
              Bytes.set_uint8 bytes o
                (match lum coat_pic x y with
                 | Some v -> v | None -> 255);
              Bytes.set_uint8 bytes (o+1)
                (match lum rough_pic x y with
                 | Some v -> v
                 | None -> int_of_float (nf p.rough *. 255. +. 0.5));
              Bytes.set_uint8 bytes (o+2)
                (int_of_float (nf p.metal *. 255. +. 0.5))
            done
          done;
          Some (texture_of_rgb w h bytes)
        end else None in
    let normal_tex =
      if pictured && tp4 <> "" then
        let (w,h,bytes) = rgb_of_path tp4 false in
        Some (texture_of_rgb w h bytes)
      else None in
    let emissive_tex = match merged_pics with
      | Some (_,_,t) -> t
      | None -> if max er (max eg eb) > 0. then base_tex else None in
    let ext = ref [] in
    let add_ext s = ext := !ext @ [s] in
    if p.emit_str <> 1. && max er (max eg eb) > 0. then begin
      add_ext (Printf.sprintf
        "\"KHR_materials_emissive_strength\":{\"emissiveStrength\":%s}"
        (jf p.emit_str));
      uses "KHR_materials_emissive_strength"
    end;
    if p.transmission > 0. then begin
      add_ext (Printf.sprintf
        "\"KHR_materials_transmission\":{\"transmissionFactor\":%s},\"KHR_materials_ior\":{\"ior\":%s}"
        (jf p.transmission) (jf p.ior));
      uses "KHR_materials_transmission"; uses "KHR_materials_ior"
    end;
    if pictured && tp3 <> "" && finish_tex <> None then begin
      add_ext (Printf.sprintf
        "\"KHR_materials_clearcoat\":{\"clearcoatFactor\":1,\"clearcoatRoughnessFactor\":0.05,\"clearcoatTexture\":{\"index\":%d}}"
        (match finish_tex with Some t -> t | None -> 0));
      uses "KHR_materials_clearcoat"
    end else if p.clearcoat > 0. then begin
      add_ext (Printf.sprintf
        "\"KHR_materials_clearcoat\":{\"clearcoatFactor\":%s,\"clearcoatRoughnessFactor\":0.05%s}"
        (jf p.clearcoat)
        (match merged_pics, finish_tex with
         | Some _, Some t ->
             Printf.sprintf ",\"clearcoatTexture\":{\"index\":%d}" t
         | _ -> ""));
      uses "KHR_materials_clearcoat"
    end;
    if p.sheen > 0. then begin
      add_ext (Printf.sprintf
        "\"KHR_materials_sheen\":{\"sheenColorFactor\":[%s,%s,%s],\"sheenRoughnessFactor\":0.5}"
        (jf (cr *. p.sheen)) (jf (cg *. p.sheen)) (jf (cb *. p.sheen)));
      uses "KHR_materials_sheen"
    end;
    let extensions =
      if !ext = [] then ""
      else ",\"extensions\":{" ^ String.concat "," !ext ^ "}" in
    let extras =
      let fields = ref [] in
      if p.shader <> "" then begin
        let (r2,g2,b2) = p.color2 in
        fields := !fields @ [Printf.sprintf
          "\"bob_shader\":%s,\"bob_color\":[%s,%s,%s],\"bob_color2\":[%s,%s,%s],\"bob_scale\":%s"
          (jstr p.shader) (jf cr) (jf cg) (jf cb)
          (jf r2) (jf g2) (jf b2) (jf (abs_float p.shader_scale))]
      end;
      if not pictured
         && (tp0 <> "" || tp1 <> "" || tp2 <> "") then begin
        fields := !fields @ [Printf.sprintf "\"bob_tscale\":%s"
                               (jf p.tex_scale)];
        if tp0 <> "" then
          fields := !fields @ [Printf.sprintf
            "\"bob_texture\":%s" (jstr tp0)];
        if tp1 <> "" then
          fields := !fields @ [Printf.sprintf
            "\"bob_rough_tex\":%s" (jstr tp1)];
        if tp2 <> "" then
          fields := !fields @ [Printf.sprintf
            "\"bob_bump_tex\":%s" (jstr tp2)]
      end;
      if !fields = [] then ""
      else ",\"extras\":{" ^ String.concat "," !fields ^ "}" in
    let tex_ref key = function
      | None -> ""
      | Some t -> Printf.sprintf ",\"%s\":{\"index\":%d}" key t in
    Printf.sprintf
      "{\"name\":%s,\"pbrMetallicRoughness\":{\"baseColorFactor\":[%s,%s,%s,%s]%s,\"metallicFactor\":%s,\"roughnessFactor\":%s%s},\"emissiveFactor\":[%s,%s,%s]%s%s%s%s%s}"
      (jstr p.mat_name) (jf (nf r)) (jf (nf g)) (jf (nf b)) (jf (nf p.alpha))
      (tex_ref "baseColorTexture" base_tex)
      (jf (if finish_tex <> None then 1. else nf p.metal))
      (jf (if finish_tex <> None then 1. else nf p.rough))
      (tex_ref "metallicRoughnessTexture" finish_tex)
      (jf (clamp er 0. 1.)) (jf (clamp eg 0. 1.)) (jf (clamp eb 0. 1.))
      (tex_ref "emissiveTexture" emissive_tex)
      (match normal_tex with
       | None -> ""
       | Some t -> Printf.sprintf
           ",\"normalTexture\":{\"index\":%d,\"scale\":%s}" t
           (jf (if p.bump <> 0. then p.bump else 1.)))
      ((if nf p.alpha < 1. then ",\"alphaMode\":\"BLEND\"" else "")
      ^ (if p.thin && (match p.mesh with
            | Some m -> (Mesh.report m).Mesh.boundary > 0
            | None -> false)
         then ",\"doubleSided\":true" else ""))
      extensions extras in
  (* upstream export.rt glb() part loop: one mesh per inst()
     group (later copies are matrix nodes on the first mesh),
     equal material JSON shares one glTF material, and a still
     part that is a translated copy of an earlier one (twin)
     shares its NORMAL and indices accessors, keeping only its
     own POSITION.  Empty parts are bare named nodes. *)
  let emitted = Array.make entry_glb_groups None in
  let emitted_tris = Array.make entry_glb_groups 0 in
  let mat_keys = ref [] in
  let materials_rev = ref [] in
  let known : (Mesh.mesh * float * int list * int * int) list ref
    = ref [] in
  let meshes_rev = ref [] in
  let part_nodes_rev = ref [] in
  let mi = ref 0 in
  (* upstream origin(tags, g): the last pivot= given to group
     [g] or, failing that, to the nearest group above it; a
     stored zero pivot reads as none given *)
  let origin_of_path g =
    if g = "" then (0.,0.,0.)
    else begin
      let best = ref (0, (0.,0.,0.)) in
      List.iter (fun (path, _ns, pv) ->
        let n = String.length path in
        if pv <> (0.,0.,0.) && n >= fst !best
           && (g = path
               || (String.length g > n
                   && String.sub g 0 n = path
                   && g.[n] = '/'))
        then best := (n, pv)) entry_groups;
      snd !best
    end in
  let group_origin name =
    origin_of_path
      (List.fold_left (fun acc (path, ns, _) ->
         if List.exists (fun w -> group_named w name) ns
         then path else acc) "" entry_groups) in
  (* one fur tube part as a primitive of its parent's mesh:
     same shade/weld/accessor order as a part, parent pivot *)
  let coat_prim cp (pvx, pvy, pvz) =
    let m = mesh_of_part cp in
    total_tris := !total_tris
      + Array.length (snd (Mesh.tri_idx m)) / 3;
    let sh0 = Export.shade
      ~even:(cp.skin_bind = None && cp.uv = None)
      ~crease:(if cp.smooth_angle = 0. then 35.
               else max cp.smooth_angle 0.)
      ~smooth:cp.smooth_angle m in
    let sh = Export.weld sh0 in
    let nv = Array.length sh.Export.pos in
    let pos = ref [] in
    let lo = ref (1e30,1e30,1e30) and hi = ref (-1e30,-1e30,-1e30) in
    Array.iter (fun q ->
      let (x,y,z) = (q.Math.x -. pvx, q.Math.z -. pvz,
                     -. (q.Math.y -. pvy)) in
      let (lx,ly,lz) = !lo and (hx,hy,hz) = !hi in
      lo := (min lx x, min ly y, min lz z);
      hi := (max hx x, max hy y, max hz z);
      pos := z :: y :: x :: !pos) sh.Export.pos;
    let pos_acc = add_accessor
      (add_view ~target:34962 (f32s (List.rev !pos)))
      5126 nv "VEC3"
      (let (lx,ly,lz) = !lo and (hx,hy,hz) = !hi in
       let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
       Printf.sprintf ",\"min\":[%s,%s,%s],\"max\":[%s,%s,%s]"
         (jf (f32 lx)) (jf (f32 ly)) (jf (f32 lz))
         (jf (f32 hx)) (jf (f32 hy)) (jf (f32 hz))) in
    let nrm = ref [] in
    Array.iter (fun q ->
      let (x,y,z) = yupv q in nrm := z :: y :: x :: !nrm)
      sh.Export.nrm;
    let nrm_acc = add_accessor
      (add_view ~target:34962 (f32s (List.rev !nrm)))
      5126 nv "VEC3" "" in
    let idx = Array.to_list sh.Export.idx in
    let short = nv <= 65535 in
    let idx_acc = add_accessor
      (add_view ~target:34963 (if short then u16s idx else u32s idx))
      (if short then 5123 else 5125) (List.length idx) "SCALAR" "" in
    let skin_attrs = match cp.skin_bind with
      | None -> ""
      | Some b ->
        let src = Array.make nv (-1) in
        Array.iteri (fun corner w ->
          if src.(w) < 0 && corner < Array.length sh0.Export.idx
          then src.(w) <- sh0.Export.idx.(corner)) sh.Export.idx;
        let jb = Bytes.create (4 * nv) in
        let wvals = ref [] in
        for vi = 0 to nv - 1 do
          let si = if src.(vi) >= 0 then src.(vi) else 0 in
          let share =
            if si < Array.length b.Rig.rest
            then b.Rig.rest.(si).Rig.s else Rig.share_none () in
          for k = 0 to 3 do
            Bytes.set jb (4*vi+k)
              (Char.chr (min 255 share.Rig.b.(k)))
          done;
          wvals := share.Rig.w.(3) :: share.Rig.w.(2)
                   :: share.Rig.w.(1) :: share.Rig.w.(0) :: !wvals
        done;
        let jacc = add_accessor_t (add_view ~target:34962 jb)
                     5121 nv "VEC4" "" in
        let wacc = add_accessor_t
          (add_view ~target:34962 (f32s (List.rev !wvals)))
          5126 nv "VEC4" "" in
        Printf.sprintf ",\"JOINTS_0\":%d,\"WEIGHTS_0\":%d"
          jacc wacc in
    let mat = material_json cp in
    let mat_i = match List.assoc_opt mat !mat_keys with
      | Some i -> i
      | None ->
        let i = List.length !materials_rev in
        mat_keys := (mat, i) :: !mat_keys;
        materials_rev := mat :: !materials_rev; i in
    Printf.sprintf
      "{\"attributes\":{\"POSITION\":%d,\"NORMAL\":%d%s},\"indices\":%d,\"material\":%d}"
      pos_acc nrm_acc skin_attrs idx_acc mat_i in
  List.iter (fun (name, p, _) ->
    let copy = match p.skin_bind with
      | Some _ -> None
      | None -> (match List.assoc_opt name entry_placements with
                 | Some pl -> pl | None -> None) in
    let sp = match copy with
      | Some c -> c.g_source | None -> p in
    (* upstream pivot: part pivot wins, else the scene
       pivot() default over the part's bbox; origin is 0 *)
    let has_pivot = sp.pivot_mode <> "" || scene.scene_pivot <> "" in
    let eff_pivot =
      if sp.pivot_mode <> "" then sp.pivot
      else if scene.scene_pivot = "" then (0.,0.,0.)
      else if scene.scene_pivot = "origin" then (0.,0.,0.)
      else begin
        let (lo, hi) = Mesh.bbox (mesh_of_part sp) in
        if scene.scene_pivot = "base"
        then ((lo.Math.x +. hi.Math.x) /. 2.,
              (lo.Math.y +. hi.Math.y) /. 2., lo.Math.z)
        else ((lo.Math.x +. hi.Math.x) /. 2.,
              (lo.Math.y +. hi.Math.y) /. 2.,
              (lo.Math.z +. hi.Math.z) /. 2.)
      end in
    let node_head = Printf.sprintf "{\"name\":%s" (jstr name) in
    let matrix = match copy with
      | None -> ""
      | Some c ->
          let a = c.g_mat in
          let (pvx,pvy,pvz) = eff_pivot in
          let (bx,by,bz) = group_origin name in
          let wx = a.(0)*.pvx +. a.(1)*.pvy +. a.(2)*.pvz
                   +. a.(3) -. bx
          and wy = a.(4)*.pvx +. a.(5)*.pvy +. a.(6)*.pvz
                   +. a.(7) -. by
          and wz = a.(8)*.pvx +. a.(9)*.pvy +. a.(10)*.pvz
                   +. a.(11) -. bz in
          let (tx,ty,tz) = yup (wx,wy,wz) in
          Printf.sprintf
            ",\"matrix\":[%s,%s,%s,0,%s,%s,%s,0,%s,%s,%s,0,%s,%s,%s,1]"
            (jf a.(0)) (jf a.(8)) (jf (-. a.(4)))
            (jf a.(2)) (jf a.(10)) (jf (-. a.(6)))
            (jf (-. a.(1))) (jf (-. a.(9))) (jf a.(5))
            (jf tx) (jf ty) (jf tz) in
    let translation = match copy with
      | Some _ -> ""
      | None ->
          if not has_pivot then ""
          else begin
            let (ox,oy,oz) = group_origin name in
            let (px,py,pz) = eff_pivot in
            let (tx,ty,tz) = yup (px -. ox, py -. oy, pz -. oz) in
            Printf.sprintf ",\"translation\":[%s,%s,%s]"
              (jf tx) (jf ty) (jf tz)
          end in
    match copy with
    | Some c when emitted.(c.g_group) <> None ->
        total_tris := !total_tris + emitted_tris.(c.g_group);
        part_nodes_rev := Printf.sprintf "%s%s,\"mesh\":%d}"
          node_head matrix
          (match emitted.(c.g_group) with
           | Some i -> i | None -> 0) :: !part_nodes_rev
    | _ ->
    let m = mesh_of_part sp in
    let ntris = Array.length (snd (Mesh.tri_idx m)) / 3 in
    total_tris := !total_tris + ntris;
    let uv = match sp.skin_bind, sp.uv with
      | _, Some uvs when sp.use_uv
          && List.length uvs = 3 * ntris -> uvs
      | _ -> (match (if sp.use_uv then soup_of_part sp else None) with
        | Some soup ->
          let corners = Mesh.uv_soup_corners m soup in
          if Array.length corners = 3 * ntris
          then Array.to_list
                 (Array.map (fun q -> (q.Math.x, q.Math.y)) corners)
          else []
        | None -> []) in
    let still = p.skin_bind = None && uv = [] in
    (* upstream mesh.rt twin(): same faces, points translated
       within 1e10 of the part size, last 256 known, smooth
       equal (checked by the caller there) *)
    let twin = if not still || Array.length m.Mesh.verts = 0
               then None
      else begin
        let p0 = m.Mesh.verts.(0) in
        let last = m.Mesh.verts.(Array.length m.Mesh.verts - 1) in
        let size = Math.len (Math.sub last p0) *. 1e-10 in
        let rec go k = function
          | [] -> None
          | _ when k >= 256 -> None
          | ((om : Mesh.mesh), osmooth, from, nrm_acc, idx_acc)
            :: rest ->
              if Array.length om.Mesh.verts
                   <> Array.length m.Mesh.verts
                 || List.length om.Mesh.faces
                      <> List.length m.Mesh.faces
                 || osmooth <> sp.smooth_angle
              then go (k+1) rest
              else begin
                let by = Math.sub p0 om.Mesh.verts.(0) in
                let far = ref false in
                Array.iteri (fun j v ->
                  if Math.len (Math.sub
                                 (Math.sub v om.Mesh.verts.(j)) by)
                     > size then far := true) m.Mesh.verts;
                if !far || om.Mesh.faces <> m.Mesh.faces
                then go (k+1) rest
                else Some (from, nrm_acc, idx_acc)
              end in
        go 0 !known
      end in
    let sh0 = match twin, !merged_shade with
      | Some _, _ -> { Export.pos = [||]; nrm = [||]; idx = [||];
                    uv = [||]; fan = [||] }
      | None, Some ms when name = "merged" -> ms
      | None, _ -> Export.shade ~uv
          ~even:(sp.skin_bind = None && sp.uv = None)
          ~crease:(if sp.smooth_angle = 0. then 35.
                   else max sp.smooth_angle 0.)
          ~smooth:sp.smooth_angle m in
    let sh = Export.weld sh0 in
    if twin = None && Array.length sh.Export.idx = 0 then
      part_nodes_rev := (node_head ^ translation ^ matrix ^ "}")
        :: !part_nodes_rev
    else begin
      (match copy with
       | Some c -> emitted.(c.g_group) <- Some !mi;
           emitted_tris.(c.g_group) <- ntris
       | None -> ());
      part_nodes_rev := Printf.sprintf "%s%s%s,\"mesh\":%d%s}"
        node_head translation matrix !mi
        (match skin_index_of name with
         | Some si -> Printf.sprintf ",\"skin\":%d" si
         | None -> "") :: !part_nodes_rev;
      incr mi;
      (* upstream: a part in a group has its points shifted
         by the group origin (the group node carries it); an
         inst copy's shared mesh is unshifted, its matrix
         carries the shift instead *)
      let (pvx,pvy,pvz) =
        if copy <> None || has_pivot then eff_pivot
        else group_origin name in
      let pos_verts = match twin with
        | Some (from, _, _) ->
            Array.of_list (List.map (fun v ->
              Export.canon m.Mesh.verts.(v)) from)
        | None -> sh.Export.pos in
      let nv = Array.length pos_verts in
      let pos = ref [] in
      let lo = ref (1e30,1e30,1e30) and hi = ref (-1e30,-1e30,-1e30) in
      Array.iter (fun q ->
        (* upstream: yup(p - pivot), preserving -0 *)
        let (x,y,z) = (q.Math.x -. pvx, q.Math.z -. pvz,
                       -. (q.Math.y -. pvy)) in
        let (lx,ly,lz) = !lo and (hx,hy,hz) = !hi in
        lo := (min lx x, min ly y, min lz z);
        hi := (max hx x, max hy y, max hz z);
        pos := z :: y :: x :: !pos) pos_verts;
      let pos_acc = add_accessor (add_view ~target:34962 (f32s (List.rev !pos)))
        5126 nv "VEC3"
        (let (lx,ly,lz) = !lo and (hx,hy,hz) = !hi in
         let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
         Printf.sprintf ",\"min\":[%s,%s,%s],\"max\":[%s,%s,%s]"
           (jf (f32 lx)) (jf (f32 ly)) (jf (f32 lz))
           (jf (f32 hx)) (jf (f32 hy)) (jf (f32 hz))) in
      let (nrm_acc, idx_acc, uv_attr, skin_attrs) =
        match twin with
        | Some (_, nrm_acc, idx_acc) -> (nrm_acc, idx_acc, "", "")
        | None ->
      let nrm = ref [] in
      Array.iter (fun q ->
        let (x,y,z) = yupv q in nrm := z :: y :: x :: !nrm)
        sh.Export.nrm;
      let nrm_acc = add_accessor (add_view ~target:34962 (f32s (List.rev !nrm)))
        5126 nv "VEC3" "" in
      let idx = Array.to_list sh.Export.idx in
      let short = nv <= 65535 in
      let idx_acc = add_accessor
        (add_view ~target:34963 (if short then u16s idx else u32s idx))
        (if short then 5123 else 5125) (List.length idx) "SCALAR" "" in
      (* upstream kept: welded vertices in first-corner order,
         the source vertex each one is; not one with points
         that only its triangles have *)
      if still then begin
        let from = ref [] in
        Array.iteri (fun corner c ->
          if c = List.length !from
             && corner < Array.length sh0.Export.idx
          then from := sh0.Export.idx.(corner) :: !from)
          sh.Export.idx;
        let from = List.rev !from in
        if not (List.exists (fun v ->
                  v >= Array.length m.Mesh.verts) from)
        then known := (m, sp.smooth_angle, from, nrm_acc, idx_acc)
                      :: !known
      end;
      let uv_attr =
        if Array.length sh.Export.uv = 0 then ""
        else begin
          let vals = ref [] in
          Array.iter (fun t ->
            vals := (1. -. t.Math.y) :: t.Math.x :: !vals) sh.Export.uv;
          let acc = add_accessor_t (add_view ~target:34962 (f32s (List.rev !vals)))
            5126 (Array.length sh.Export.uv) "VEC2" "" in
          Printf.sprintf ",\"TEXCOORD_0\":%d" acc
        end in
      let skin_attrs = match p.skin_bind with
        | None -> ""
        | Some b ->
            (* welded vertex -> source mesh vertex (first corner) *)
            let src = Array.make nv (-1) in
            Array.iteri (fun corner w ->
              if src.(w) < 0 && corner < Array.length sh0.Export.idx
              then src.(w) <- sh0.Export.idx.(corner)) sh.Export.idx;
            let jb = Bytes.create (4 * nv) in
            let wvals = ref [] in
            for vi = 0 to nv - 1 do
              let si = if src.(vi) >= 0 then src.(vi) else 0 in
              let share =
                if si < Array.length b.Rig.rest
                then b.Rig.rest.(si).Rig.s else Rig.share_none () in
              for k = 0 to 3 do
                Bytes.set jb (4*vi+k)
                  (Char.chr (min 255 share.Rig.b.(k)))
              done;
              wvals := share.Rig.w.(3) :: share.Rig.w.(2)
                       :: share.Rig.w.(1) :: share.Rig.w.(0) :: !wvals
            done;
            let jacc = add_accessor_t (add_view ~target:34962 jb) 5121 nv "VEC4" "" in
            let wacc = add_accessor_t
              (add_view ~target:34962 (f32s (List.rev !wvals))) 5126 nv "VEC4" "" in
            Printf.sprintf ",\"JOINTS_0\":%d,\"WEIGHTS_0\":%d" jacc wacc in
      (nrm_acc, idx_acc, uv_attr, skin_attrs) in
      (* upstream: parts share one glTF material when its name
         and all its values (the whole JSON) are equal *)
      let mat = material_json sp in
      let mat_i = match List.assoc_opt mat !mat_keys with
        | Some i -> i
        | None ->
            let i = List.length !materials_rev in
            mat_keys := (mat, i) :: !mat_keys;
            materials_rev := mat :: !materials_rev; i in
      let coat_prims = List.filter_map (fun (parent, (_, cp)) ->
        if parent = name then Some (coat_prim cp (pvx, pvy, pvz))
        else None) entry_coats in
      meshes_rev := Printf.sprintf
        "{\"name\":%s,\"primitives\":[{\"attributes\":{\"POSITION\":%d,\"NORMAL\":%d%s%s},\"indices\":%d,\"material\":%d}%s]}"
        (jstr name) pos_acc nrm_acc uv_attr skin_attrs idx_acc mat_i
        (String.concat "" (List.map (fun pr -> "," ^ pr) coat_prims))
        :: !meshes_rev
    end) base_parts;
  let meshes = List.rev !meshes_rev in
  let materials = List.rev !materials_rev in
  let part_nodes = List.rev !part_nodes_rev in
  let joint_nodes =
    List.concat (List.mapi (fun spi (_,p,_) ->
      match p.skin_bind with
      | None -> []
      | Some b ->
          let rig = b.Rig.rig in
          let n = Rig.bone_count rig in
          let base = List.nth skin_bases spi in
          (* upstream skeletons(): children in k=0..2n order,
             full bones first then their half bones *)
          let children_of i =
            let cs = ref [] in
            for k = 0 to 2 * n - 1 do
              if (Rig.get rig (k mod n)).Rig.up = i then
                cs := !cs @ [base + k]
            done;
            !cs in
          let roots =
            let cs = ref [] in
            for k = 0 to 2 * n - 1 do
              if (Rig.get rig (k mod n)).Rig.up >= n then
                cs := !cs @ [base + k]
            done;
            !cs in
          let local i =
            let bone = Rig.get rig i in
            let parent_head =
              if bone.Rig.up < n then (Rig.get rig bone.Rig.up).Rig.head
              else Math.zero in
            yupv (Math.sub bone.Rig.head parent_head) in
          let node name i =
            let half = String.ends_with ~suffix:"_half" name in
            let bone = Rig.get rig i in
            let parent_head =
              if bone.Rig.up < n then (Rig.get rig bone.Rig.up).Rig.head
              else Math.zero in
            (* named clips rest at identity, as the channel
               home below; unnamed rest is the first pose *)
            let (x,y,z) = yupv (Math.sub
              (if named then bone.Rig.head
               else Math.add bone.Rig.head bone.Rig.mv)
              parent_head) in
            let q0 = if named then Rig.Quat.one else bone.Rig.q in
            let q = if half then Rig.Quat.half q0 else q0 in
            let cs = if half then [] else children_of i in
            Printf.sprintf
              "{\"name\":%s,\"translation\":[%s,%s,%s],\"rotation\":[%s,%s,%s,%s]%s}"
              (jstr name) (jf x) (jf y) (jf z)
              (jf q.Rig.v.Math.x) (jf q.Rig.v.Math.z)
              (jf (-. q.Rig.v.Math.y)) (jf q.Rig.w)
              (if cs = [] then ""
               else Printf.sprintf ",\"children\":[%s]"
                      (String.concat "," (List.map string_of_int cs))) in
          Printf.sprintf "{\"name\":\"skeleton\",\"children\":[%s]}"
            (String.concat "," (List.map string_of_int roots))
          :: List.init n (fun i -> node (Rig.alias rig i) i)
          @ List.init n (fun i -> node (Rig.alias rig i ^ "_half") i))
      skin_groups) in
  let nodes = part_nodes
    @ light_nodes
    @ camera_node
    @ begin
        let base_idx = group_base in
        List.mapi (fun gi path ->
          let _direct = List.find_opt (fun (p,_,_) -> p = path)
            entry_groups in
          let part_children =
            List.filter_map (fun (i, (n, _, _)) ->
              let g = List.fold_left (fun acc (p, ns, _) ->
                if List.exists (fun w -> group_named w n) ns
                then p else acc) "" entry_groups in
              if g = path then Some i else None)
              (List.mapi (fun i p -> (i, p)) base_parts) in
          let sub_children = List.filter_map (fun (gj, p) ->
            let parent = match String.rindex_opt p '/' with
              | Some i -> String.sub p 0 i | None -> "" in
            if parent = path then Some (base_idx + gj) else None)
            (List.mapi (fun i p -> (i,p)) group_paths) in
          (* upstream: translation = origin(g) - origin(parent) *)
          let parent = match String.rindex_opt path '/' with
            | Some i -> String.sub path 0 i | None -> "" in
          let (ox,oy,oz) = origin_of_path path in
          let (ux,uy,uz) = origin_of_path parent in
          let (tx,ty,tz) = yup (ox -. ux, oy -. uy, oz -. uz) in
          let leaf = match String.rindex_opt path '/' with
            | Some i -> String.sub path (i+1)
                          (String.length path - i - 1)
            | None -> path in
          Printf.sprintf
            "{\"name\":%s,\"translation\":[%s,%s,%s],\"children\":[%s]}"
            (jstr leaf)
            (jf tx) (jf ty) (jf tz)
            (String.concat ","
               (List.map string_of_int (part_children @ sub_children))))
            group_paths
      end
    @ joint_nodes in
  let skins_json =
    if skin_parts = [] then "[]"
    else
      "[" ^ String.concat "," (List.mapi (fun spi (_,p,_) ->
        match p.skin_bind with
        | None -> "{}"
        | Some b ->
            let rig = b.Rig.rig in
            let n = Rig.bone_count rig in
            let mats = List.concat (List.init (2 * n) (fun j ->
              let bone = Rig.get rig (j mod n) in
              let (x,y,z) = yupv bone.Rig.head in
              [1.;0.;0.;0.; 0.;1.;0.;0.; 0.;0.;1.;0.;
               -.x;-.y;-.z;1.])) in
            let macc = add_accessor_t (add_view (f32s mats))
              5126 (2 * n) "MAT4" "" in
            Printf.sprintf
              "{\"skeleton\":%d,\"inverseBindMatrices\":%d,\"joints\":[%s]}"
              (List.nth skin_bases spi - 1) macc
              (String.concat ","
                 (List.init (2 * n) (fun j ->
                    string_of_int (List.nth skin_bases spi + j)))))
        skin_groups) ^ "]" in
  let film = Export.anim_film_create ~fps in
  let clip_opens = ref [] in
  let animations = List.map (fun (name, _dur, loops, speed, _open, frames) ->
    let count = List.length frames in
    let span = Export.anim_span ~loops count in
    (* upstream export.rt curve() key reduction via Export:
       home is frame 0 for the relative part/camera values
       below and for bones (rest pose 0); still channels drop,
       collinear keys reduce at 1e-4, looping last key closes
       under 0.002 and span.anim_open feeds the warning. *)
    let add_channel ?home ?(free=false) node path vals typ =
      let comps = if typ = "VEC4" then 4 else 3 in
      let arr = Array.of_list vals in
      let at f = Array.init comps (fun i -> arr.(f * comps + i)) in
      let apath = match path with
        | "rotation" -> Export.Anim_rotation
        | "scale" -> Export.Anim_scale
        | _ -> Export.Anim_translation in
      ignore (Export.anim_curve film ~span ~free ~node
                ~path:apath
                ~home:(match home with
                  | Some h -> Array.of_list h | None -> at 0) ~at
                ~add_accessor:(fun data ~count ~typ ~extra ->
                  add_accessor_t (add_view (Bytes.of_string data))
                    5126 count typ extra)) in
    let sub3 (a,b,c) (d,e,f) = (a-.d, b-.e, c-.f) in
    let varies l =
      match l with
      | [] -> false
      | h :: _ -> List.exists (fun v ->
          let (x,y,z) = sub3 v h in
          abs_float x > 1e-4 || abs_float y > 1e-4
          || abs_float z > 1e-4) l in
    (* joint channels from the exact sampled rigs *)
    List.iteri (fun spi (spname, sp, _) ->
      match sp.skin_bind with
      | None -> ()
      | Some sb ->
          let n = Rig.bone_count sb.Rig.rig in
          let base = List.nth skin_bases spi in
          let rigs = List.map (fun fr ->
            let (ps,_,_,_) = fr in
            match List.find_opt (fun (nm,_,_) -> nm = spname) ps with
            | Some (_,p,_) ->
                (match p.skin_bind with
                 | Some b -> Some b.Rig.rig | None -> None)
            | None -> None) frames in
          (* upstream export.rt: for k in 0..2n, rotation then
             translation, home = rest track, free = base bone;
             curve() itself drops constant-at-home channels and
             keeps constant off-home as one key *)
          for k = 0 to 2 * n - 1 do
            let i = k mod n and half = k >= n in
            let bone0 = Rig.get sb.Rig.rig i in
            let qs = List.map (function
              | Some rig when i < Rig.bone_count rig ->
                  (Rig.get rig i).Rig.q
              | _ -> Rig.Quat.one) rigs in
            let quat_vals =
              List.concat_map (fun q ->
                let q = if half then Rig.Quat.half q else q in
                [q.Rig.v.Math.x; q.Rig.v.Math.z; -.q.Rig.v.Math.y;
                 q.Rig.w]) qs in
            (* named clips rest at identity; unnamed rest is
               the first pose (upstream rest(t, named)) *)
            let rest_q0 = if named then Rig.Quat.one else bone0.Rig.q in
            let rest_q = if half then Rig.Quat.half rest_q0
              else rest_q0 in
            add_channel
              ~home:[rest_q.Rig.v.Math.x; rest_q.Rig.v.Math.z;
                     -.rest_q.Rig.v.Math.y; rest_q.Rig.w]
              ~free:(i = Rig.base sb.Rig.rig)
              (base + k) "rotation" quat_vals "VEC4";
            let from = if bone0.Rig.up >= n then Math.zero
              else (Rig.get sb.Rig.rig bone0.Rig.up).Rig.head in
            let tvals = List.concat_map (function
              | Some rig when i < Rig.bone_count rig ->
                  let b = Rig.get rig i in
                  let (x,y,z) = yupv (Math.sub
                    (Math.add b.Rig.head b.Rig.mv) from) in
                  [x;y;z]
              | _ ->
                  let (x,y,z) = yupv (Math.sub bone0.Rig.head from) in
                  [x;y;z]) rigs in
            let (hx,hy,hz) = yupv (Math.sub
              (if named then bone0.Rig.head
               else Math.add bone0.Rig.head bone0.Rig.mv) from) in
            add_channel ~home:[hx;hy;hz]
              ~free:(i = Rig.base sb.Rig.rig)
              (base + k) "translation" tvals "VEC3"
          done) skin_groups;
    List.iteri (fun pi (pname, bp, _) ->
      if bp.skin_bind = None then begin
        let entries = List.map (fun fr ->
          List.find_opt (fun (n,_,_) -> n = pname)
            (let (ps,_,_,_) = fr in ps)) frames in
        let cents = List.map (function
          | Some (_,_,c) -> c | None -> (0.,0.,0.)) entries in
        let tposs = List.map (function
          | Some (_,p,_) -> p.tpos | None -> (0.,0.,0.)) entries in
        let trots = List.map (function
          | Some (_,p,_) -> p.trot | None -> (0.,0.,0.)) entries in
        let tscales = List.map (function
          | Some (_,p,_) -> p.tscale | None -> (1.,1.,1.)) entries in
        let vols = List.map (function
          | Some (_,p,_) -> (match p.mesh with
              | Some m -> Mesh.volume m | None -> 0.)
          | None -> 0.) entries in
        let faces_n = List.map (function
          | Some (_,p,_) -> (match p.mesh with
              | Some m -> Mesh.face_count m | None -> 0)
          | None -> 0) entries in
        if not (varies tscales)
           && (List.exists (fun f -> f <> List.hd faces_n) faces_n
               || (match vols with
                   | v0 :: _ when v0 <> 0. ->
                       List.exists (fun v ->
                         abs_float (v -. v0) > 0.01 *. abs_float v0)
                         vols
                   | _ -> false))
        then warn_put
          ("part \"" ^ pname
           ^ "\" changes shape: the GLB has it as one of the stills, moving only");
        (* upstream pivot (drop() sets mode 1, the middle):
           the node turns about its pivot, mesh verts are
           relative to it, so the channels are the pivot
           itself and the turn from the first frame's axes *)
        let pivots = List.map (function
          | Some (_,p,_) -> p.pivot | None -> (0.,0.,0.)) entries in
        let axes_l = List.map (function
          | Some (_,p,_) -> p.axes
          | None -> ((1.,0.,0.),(0.,1.,0.),(0.,0.,1.))) entries in
        let axes_vary =
          match axes_l with
          | [] -> false
          | (a0,a1,a2) :: _ ->
              List.exists (fun (b0,b1,b2) ->
                varies [a0;b0] || varies [a1;b1]
                || varies [a2;b2]) axes_l in
        if bp.pivot_mode <> "" then begin
          (* upstream movers: rotation and translation are
             always offered; curve() drops the still ones *)
          ignore axes_vary;
          let (ox,oy,oz) = group_origin pname in
          begin
            let vals = List.concat_map (fun v ->
              let (x,y,z) = yup (sub3 v (ox,oy,oz)) in
              [x;y;z]) pivots in
            add_channel pi "translation" vals "VEC3"
          end;
          begin
            let comp (x,y,z) = function
              | 0 -> x | 1 -> y | _ -> z in
            let (b0,b1,b2) = match axes_l with
              | a :: _ -> a
              | [] -> ((1.,0.,0.),(0.,1.,0.),(0.,0.,1.)) in
            let bs = [| b0; b1; b2 |] in
            let prev = ref (0.,0.,0.,1.) in
            let vals = List.concat_map (fun (a0,a1,a2) ->
              let as_ = [| a0; a1; a2 |] in
              let r i j =
                comp as_.(0) i *. comp bs.(0) j
                +. comp as_.(1) i *. comp bs.(1) j
                +. comp as_.(2) i *. comp bs.(2) j in
              let (m00,m01,m02) = (r 0 0, r 0 1, r 0 2) in
              let (m10,m11,m12) = (r 1 0, r 1 1, r 1 2) in
              let (m20,m21,m22) = (r 2 0, r 2 1, r 2 2) in
              let tr = m00 +. m11 +. m22 in
              let (qx,qy,qz,qw) =
                if tr > 0. then
                  let s = sqrt (tr +. 1.) *. 2. in
                  ((m21 -. m12) /. s, (m02 -. m20) /. s,
                   (m10 -. m01) /. s, 0.25 *. s)
                else if m00 > m11 && m00 > m22 then
                  let s = sqrt (1. +. m00 -. m11 -. m22) *. 2. in
                  (0.25 *. s, (m01 +. m10) /. s,
                   (m02 +. m20) /. s, (m21 -. m12) /. s)
                else if m11 > m22 then
                  let s = sqrt (1. +. m11 -. m00 -. m22) *. 2. in
                  ((m01 +. m10) /. s, 0.25 *. s,
                   (m12 +. m21) /. s, (m02 -. m20) /. s)
                else
                  let s = sqrt (1. +. m22 -. m00 -. m11) *. 2. in
                  ((m02 +. m20) /. s, (m12 +. m21) /. s,
                   0.25 *. s, (m10 -. m01) /. s) in
              let (px,py,pz,pw) = !prev in
              let (qx,qy,qz,qw) =
                if qx *. px +. qy *. py +. qz *. pz
                   +. qw *. pw < 0.
                then (-.qx, -.qy, -.qz, -.qw)
                else (qx,qy,qz,qw) in
              prev := (qx,qy,qz,qw);
              [qx; qz; -.qy; qw]) axes_l in
            add_channel pi "rotation" vals "VEC4"
          end
        end else begin
        let src_pos = if varies tposs then tposs else cents in
        if varies src_pos then begin
          let h = match src_pos with v :: _ -> v | [] -> (0.,0.,0.) in
          let vals = List.concat_map (fun v ->
            let (x,y,z) = yup (sub3 v h) in [x;y;z]) src_pos in
          add_channel pi "translation" vals "VEC3"
        end;
        if varies trots then begin
          let (hx,hy,hz) = match trots with
            | v :: _ -> v | [] -> (0.,0.,0.) in
          let quat (rx,ry,rz) =
            let q = Rig.Quat.euler (Math.v3 rx ry rz) in
            [q.Rig.v.Math.x; q.Rig.v.Math.z; -.q.Rig.v.Math.y;
             q.Rig.w] in
          let vals = List.concat_map (fun (rx,ry,rz) ->
            quat (rx-.hx, ry-.hy, rz-.hz)) trots in
          add_channel pi "rotation" vals "VEC4"
        end
        end;
        if varies tscales then begin
          let (hx,hy,hz) = match tscales with
            | v :: _ -> v | [] -> (1.,1.,1.) in
          let vals = List.concat_map (fun (x,y,z) ->
            [x/.hx; z/.hz; y/.hy]) tscales in
          add_channel pi "scale" vals "VEC3"
        end
      end) base_parts;
    (* camera node channels *)
    let cam_node = if cam_nodes > 0 then cam_node_idx else -1 in
    let cams = List.map (fun (_, at, look, _) -> (at, look)) frames in
    let ats = List.map fst cams in
    if cam_node >= 0
       && (varies ats || varies (List.map snd cams)) then begin
      let vals = List.concat_map (fun ((x,y,z),_) ->
        let (x,y,z) = yup (x,y,z) in [x;y;z]) cams in
      add_channel cam_node "translation" vals "VEC3";
      let quat_of (at, look) =
        let (qx,qy,qz,qw) =
          quat_look (yup (vnorm (vsub look at))) in
        [qx; qy; qz; qw] in
      let vals = List.concat_map quat_of cams in
      add_channel cam_node "rotation" vals "VEC4"
    end;
    clip_opens := span.Export.anim_open :: !clip_opens;
    let (channels, samplers) = Export.anim_film_take film in
    (* upstream skeletons(): a clip with no samplers is not
       written at all *)
    if samplers = "" then None
    else Some (Printf.sprintf
      "{\"name\":\"%s\"%s,\"channels\":[%s],\"samplers\":[%s]}"
      name
      (if named then
         Printf.sprintf
           ",\"extras\":{\"loop\":%s,\"speed\":%s}"
           (if loops then "true" else "false")
           (Num.f64_to_string speed)
       else "")
      channels samplers)) sampled in
  let animations = List.filter_map (fun a -> a) animations in
  let sampled =
    List.map2 (fun (name, dur, loops, speed, _, frames) open_ ->
      (name, dur, loops, speed, open_, frames))
      sampled (List.rev !clip_opens) in
  let bin = Buffer.to_bytes bin in
  let views = List.rev !views and accessors = List.rev !accessors in
  (* upstream glb() assembly: empty sections are omitted --
     no nodes, no meshes/materials/accessors/bufferViews/
     buffers when bin is empty, no skins/animations when
     none were written *)
  (* upstream glb(): metres wrapper node above all roots
     when units() is not metres; points/pivots/bones/clips
     stay in script units *)
  let metres = Export.unit_mm entry_unit /. 1000. in
  let units_wrap = metres <> 1. && nodes <> [] in
  let nodes = if units_wrap then nodes @ [Printf.sprintf
      "{\"name\":\"units\",\"scale\":[%s,%s,%s],\"children\":[%s]}"
      (jf metres) (jf metres) (jf metres)
      (String.concat "," (
         let grouped = List.concat_map (fun (_,ns,_) -> ns)
           entry_groups in
         let part_roots = List.filter_map (fun (i,(n,_,_)) ->
           if List.exists (fun w -> group_named w n) grouped
           then None else Some i)
           (List.mapi (fun i p -> (i,p)) base_parts) in
         let top_groups = List.filter_map (fun (gi,p) ->
           if String.contains p '/' then None
           else Some (group_base + gi))
           (List.mapi (fun i p -> (i,p)) group_paths) in
         let skeleton_roots = List.map (fun b -> b - 1) skin_bases in
         List.map string_of_int
           (part_roots
            @ List.init (List.length glb_lights)
                (fun i -> light_base + i)
            @ (if cam_nodes > 0 then [cam_node_idx] else [])
            @ top_groups @ skeleton_roots)))] else nodes in
  let roots_str =
    if units_wrap then string_of_int (List.length nodes - 1)
    else (String.concat "," (
       let grouped = List.concat_map (fun (_,ns,_) -> ns)
         entry_groups in
       let part_roots = List.filter_map (fun (i,(n,_,_)) ->
         if List.exists (fun w -> group_named w n) grouped
           then None else Some i)
         (List.mapi (fun i p -> (i,p)) base_parts) in
       let top_groups = List.filter_map (fun (gi,p) ->
         if String.contains p '/' then None
         else Some (group_base + gi))
         (List.mapi (fun i p -> (i,p)) group_paths) in
       let skeleton_roots = List.map (fun b -> b - 1) skin_bases in
       List.map string_of_int
         (part_roots
          @ List.init (List.length glb_lights)
              (fun i -> light_base + i)
          @ (if cam_nodes > 0 then [cam_node_idx] else [])
          @ top_groups @ skeleton_roots))) in
  let json = String.concat "" [
    "{\"asset\":{\"version\":\"2.0\",\"generator\":\"bob\"}";
    (let all_ext = !ext_used
       @ (if glb_lights = [] then [] else ["KHR_lights_punctual"]) in
     if all_ext = [] then ""
     else Printf.sprintf ",\"extensionsUsed\":[%s]"
       (String.concat ","
          (List.map (fun e -> "\"" ^ e ^ "\"") all_ext)));
    (if cam_nodes > 0 then
       Printf.sprintf
         ",\"cameras\":[{\"type\":\"perspective\",\"perspective\":{\"yfov\":%s,\"znear\":0.01,\"aspectRatio\":%s}}]"
         (jf (entry_fov *. Float.pi /. 180.))
         (let (w,h) = entry_render_size in
          jf (float_of_int w /. float_of_int h))
     else "")    ;
    ",\"scene\":0,\"scenes\":[{";
    (if roots_str = "" then ""
     else "\"nodes\":[" ^ roots_str ^ "]");
    "}]";
    (if nodes = [] then ""
     else ",\"nodes\":[" ^ String.concat "," nodes ^ "]");
    (if Bytes.length bin = 0 then ""
     else Printf.sprintf
       ",\"meshes\":[%s],\"materials\":[%s]%s%s,\"accessors\":[%s],\"bufferViews\":[%s],\"buffers\":[{\"byteLength\":%d}]"
       (String.concat "," meshes)
       (String.concat "," materials)
       (if !images_rev = [] then ""
        else ",\"images\":[" ^ String.concat ","
               (List.rev !images_rev) ^ "]")
       (if !textures_rev = [] then ""
        else ",\"textures\":[" ^ String.concat ","
               (List.rev !textures_rev) ^ "]")
       (String.concat "," accessors)
       (String.concat "," (List.map (fun (o,l,target) ->
          Printf.sprintf
            "{\"buffer\":0,\"byteOffset\":%d,\"byteLength\":%d%s}"
            o l (match target with
                 | Some t -> Printf.sprintf ",\"target\":%d" t
                 | None -> ""))
          views))
       (Bytes.length bin));
    (if !glb_textures = [] then ""
     else Printf.sprintf ",\"images\":[%s],\"textures\":[%s]"
       (String.concat "," !glb_textures)
       (String.concat ","
          (List.mapi (fun i _ ->
             Printf.sprintf "{\"source\":%d}" i) !glb_textures)));
    (if skins_json = "[]" then ""
     else ",\"skins\":" ^ skins_json);
    (if animations = [] then ""
     else ",\"animations\":[" ^ String.concat "," animations ^ "]");
    (if glb_lights = [] then ""
     else Printf.sprintf
       ",\"extensions\":{\"KHR_lights_punctual\":{\"lights\":[%s]}}"
       lights_json)    ;
    "}"] in
  let pad4 n = (4 - n mod 4) mod 4 in
  let oc = open_out_bin path in
  let w32 x = let b = Bytes.create 4 in
    Bytes.set_int32_le b 0 (Int32.of_int x); output_bytes oc b in
  output_string oc "glTF"; w32 2;
  (* upstream glb(): no geometry, no BIN chunk at all *)
  w32 (12 + 8 + String.length json + pad4 (String.length json)
       + (if Bytes.length bin = 0 then 0
          else 8 + Bytes.length bin + pad4 (Bytes.length bin)));
  w32 (String.length json + pad4 (String.length json));
  output_string oc "JSON"; output_string oc json;
  for _ = 1 to pad4 (String.length json) do output_char oc ' ' done;
  if Bytes.length bin > 0 then begin
    w32 (Bytes.length bin + pad4 (Bytes.length bin));
    output_string oc "BIN\x00"; output_bytes oc bin;
    for _ = 1 to pad4 (Bytes.length bin) do output_char oc '\x00' done
  end;
  close_out oc;
  (* cli.rt animated(): one log line per named clip, and the
     not-closing warning. scene.log carries it into
     eval_script's report; the bare line also goes to stderr,
     the only channel bob_cli leaves an export (its JSON log
     is captured from the first eval only). *)
  if named then begin
    let g4 x =
      let a = abs_float x in
      if a < 1e-9 then "0"
      else begin
        let y = ref a and d = ref 3 in
        while !y >= 10. && !d > 0 do y := !y /. 10.; decr d done;
        while !y < 1. && !d < 15 do y := !y *. 10.; incr d done;
        let s = Printf.sprintf "%.*f" !d x in
        let n = ref (String.length s) in
        while !d > 0 && !n > 0 && s.[!n-1] = '0' do decr n done;
        let n = if !n > 0 && s.[!n-1] = '.' then !n - 1 else !n in
        String.sub s 0 n
      end in
    List.iter (fun (name, _dur, loops, speed, open_, frames) ->
      let line = Printf.sprintf "clip %s: %s s,%s %.2f m/s" name
          (g4 (float_of_int (List.length frames - 1) /. fps))
          (if loops then " repeats," else "") speed in
      scene.log <- scene.log @ [line];
      if loops && open_ >= 0.002 then
        warn_put (Printf.sprintf
          "clip %s does not end as it starts: end it on its first pose, or tell clips(once=[\"%s\"])"
          name name)) sampled
  end;
  !total_tris
  end



(* upstream 1.3.3 --merge: the animated writer with plain
   still parts merged into one mesh/material; returns the
   warning naming parts left on their own *)
let export_glb_merged path =
  let w = ref "" in
  ignore (export_glb_anim ~merge:true ~merge_warn:w path "");
  !w

(* FBX with rigs/clips/blend shapes (upstream tools/fbx): the
   film is sampled once here — cli.rt film() poses/paths plus
   fbx_film() shape tracks, lamp and lens recording — then
   Fbx.write lays out the file. Nothing is written until every
   variant, picture and the whole file have succeeded, so an
   error leaves an existing file intact. [shapes] are the
   --shape settings, [apply_shape] applies one to the script
   (bob_cli apply_sets), [glb_also] suppresses the clip log
   lines a GLB of the same run tells itself. *)
let export_fbx_anim path script shapes apply_shape glb_also =
  let chosen = scene.parts in
  (* frame reruns reset the scene; keep the entry log/warnings
     (a GLB written before this FBX told its clips there) *)
  let entry_log = scene.log in
  let entry_warn = scene.warn in
  let export_warn = ref [] in
  let warn_put w =
    if not (List.mem w !export_warn) then
      export_warn := !export_warn @ [w] in
  let entry_placements =
    if List.length scene.placements = List.length chosen
    then scene.placements
    else List.map (fun _ -> None) chosen in
  let entry_groups = scene.groups in
  let entry_unit = scene.unit in
  let entry_glb_groups = scene.glb_groups in
  let entry_frames = scene.frames in
  let named = scene.clips <> [] in
  let fps = scene.fps in
  let fps_i = max 1 (int_of_float (Float.round fps)) in
  let spans =
    let at = ref 0 in
    let mk name n loops =
      let s = { Fbx.cname = name; cn = n; cat = !at;
                cloops = loops; cspeed = 0.; copen = 0. } in
      at := !at + n; s in
    if named then
      List.map (fun (name, dur, loops) ->
        mk name
          (max 1 (int_of_float (Float.round (dur *. fps))) + 1)
          loops) scene.clips
    else
      [mk "" (if scene.frames < 2 then 1 else scene.frames + 1)
         false] in
  let total_frames =
    List.fold_left (fun acc s -> acc + s.Fbx.cn) 0 spans in
  let mesh_of_part p =
    match p.skin_bind, p.mesh with
    | Some b, Some m
      when b.Rig.mark = Rig.mark m.Mesh.verts 0L ->
        { Mesh.verts = Array.map (fun r -> r.Rig.p) b.Rig.rest;
          faces = m.Mesh.faces }
    | _, Some m -> m
    | _, None ->
        let tris = part_tris p in
        let verts = Hashtbl.create 8192 in
        let vlist = ref [] in
        let vid (x, y, z) =
          match Hashtbl.find_opt verts (x, y, z) with
          | Some i -> i
          | None ->
              let i = Hashtbl.length verts in
              Hashtbl.replace verts (x, y, z) i;
              vlist := Math.v3 x y z :: !vlist; i in
        let faces =
          List.map (fun (a, b, c) -> [vid a; vid b; vid c]) tris in
        { Mesh.verts = Array.of_list (List.rev !vlist); faces } in
  let bind_of p =
    match p.skin_bind, p.mesh with
    | Some b, Some m
      when b.Rig.mark = Rig.mark m.Mesh.verts 0L -> Some b
    | _ -> None in
  let cam_of () : Fbx.camera option =
    if scene.cam_set then
      Some { Fbx.cpos = v3_of_vec scene.cam_at;
             ctarget = v3_of_vec scene.cam_look;
             cfov = scene.fov; caperture = scene.cam_aperture;
             cfocus = scene.cam_focus; cortho = scene.cam_ortho }
    else None in
  let light_of (l : Render.light) : Fbx.light =
    let (kind, ty) = match l.Render.kind with
      | Render.Sun -> ("sun", 3) | Render.Area -> ("area", 1)
      | Render.Spot -> ("spot", 2) | Render.Point -> ("point", 0) in
    { Fbx.lkind = kind; lty = ty; lpos = l.Render.pos;
      ldir = l.Render.dir; lcolor = l.Render.color;
      lpower = l.Render.power; langle = l.Render.angle;
      lblend = l.Render.blend; lsize = l.Render.size;
      lsize2 = l.Render.size2 } in
  let sun_of () : Fbx.light =
    { Fbx.lkind = "sun"; lty = 3; lpos = Math.zero;
      ldir = Math.neg scene.rworld.Render.sun_dir;
      lcolor = v3_of_vec scene.sun_color;
      lpower = scene.rworld.Render.sun_strength;
      langle = 0.; lblend = 0.; lsize = 0.; lsize2 = 0. } in
  let snap_of () : Fbx.snap =
    { Fbx.scam = cam_of ();
      slights = List.map light_of scene.rlights;
      ssun = sun_of ();
      ssun_strength = scene.rworld.Render.sun_strength;
      sunit = scene.unit;
      srw = fst scene.render_size; srh = snd scene.render_size } in
  let entry_snap = snap_of () in
  let entry_cam = cam_of () in
  let entry_lights = List.map light_of scene.rlights in
  let entry_sun =
    if scene.rworld.Render.sun_strength > 0.
    then Some (sun_of ()) else None in
  let entry_render_size = scene.render_size in
  (* fur tube parts follow the chosen part before them: their
     owner index (upstream fbx_file owner / fbx.rt whose) *)
  let owner_of =
    let owner = ref 0 in
    Array.of_list (List.mapi (fun i (_, p) ->
      if not p.coat then owner := i;
      !owner) chosen) in
  let is_coat i =
    i < List.length chosen && (snd (List.nth chosen i)).coat in
  (* takes: bound parts keep rest mesh + bind; the camera take
     rides after the parts, as upstream *)
  let takes = Array.of_list
      (List.map (fun (name, p) ->
         let bind = bind_of p in
         if p.skin_bind <> None && bind = None then
           warn_put (name ^ ": changed after bind(), so the GLB \
                             has it as a still; bind last");
         { Fbx.tname = name;
           rest = (match bind with
                   | Some _ -> Some (mesh_of_part p) | None -> None);
           bind; poses = []; path = [] }) chosen
       @ [{ Fbx.tname = ""; rest = None; bind = None;
            poses = []; path = [] }]) in
  let base_meshes =
    Array.of_list (List.map (fun (_, p) -> mesh_of_part p) chosen) in
  let rec_ = Fbx.recording_new (List.length chosen) in
  let keys = Array.make (Array.length takes) 0 in
  let still = ref [] in
  let saved_quiet = !quiet_warn in
  let prev_frame = ref None in
  let k = ref 0 in
  (try
     List.iteri (fun ci span ->
       let last = span.Fbx.cn - 1 in
       let count =
         if named then last else scene.frames in
       for fr = 0 to last do
         let frame_parts, frame_snap =
           if script = "" || (!k = 0 && not named) then
             (chosen, entry_snap)
           else begin
             quiet_warn := true;
             if named then clip_pick := ci + 1;
             fast_bind := not (ci = 0 && fr = 0);
             let err = ref None in
             (try
                reset ();
                env_set "clip" (VStr span.Fbx.cname);
                env_set "t" (VNum (float_of_int fr /. fps));
                env_set "frame" (VNum (float_of_int fr));
                env_set "fps" (VNum fps);
                env_set "frames" (VNum (float_of_int count));
                run_script script
              with e -> err := Some e);
             clip_pick := 0;
             fast_bind := false;
             quiet_warn := saved_quiet;
             match !err with
             | None ->
                 span.Fbx.cspeed <- scene.speed;
                 let parts = scene.parts in
                 let snap = snap_of () in
                 prev_frame := Some (parts, snap);
                 (parts, snap)
             | Some e ->
                 (* the frame after the last may be past the end
                    of the script's motion; earlier errors tell *)
                 if fr < last then
                   raise (Failure
                     (Printf.sprintf "frame %d: %s" fr
                        (match e with
                         | Failure m -> m
                         | _ -> Printexc.to_string e)));
                 (match !prev_frame with
                  | Some x -> x
                  | None -> (chosen, entry_snap))
           end in
         if !k = 0 && not named then
           span.Fbx.cspeed <- scene.speed;
         let end_ = fr = last && fr > 0 in
         Fbx.rec_sample rec_ entry_snap frame_snap !k;
         Array.iteri (fun i take ->
           (* fur inherits the finished path and track of its
              owner, including any switch to shapes (upstream
              fbx_film): only bound strands take poses here,
              by their owner's name (cli.rt film) *)
           let lookup =
             if is_coat i then fst (List.nth chosen owner_of.(i))
             else take.Fbx.tname in
           let part =
             if i < List.length chosen then
               List.find_opt
                 (fun (n, _) -> n = lookup) frame_parts
             else None in
           if is_coat i && take.Fbx.rest = None then ()
           else if take.Fbx.rest <> None then begin
             let rig =
               match part with
               | Some (_, p) ->
                   (match bind_of p with
                    | Some b
                      when !k = 0
                           || (match List.rev take.Fbx.poses with
                               | r0 :: _ ->
                                   Rig.alike b.Rig.rig r0
                               | [] -> true) -> b.Rig.rig
                    | _ ->
                        (match take.Fbx.poses with
                         | r :: _ -> r
                         | [] -> (match take.Fbx.bind with
                                  | Some b -> b.Rig.rig
                                  | None -> Rig.make "" 0)))
               | None ->
                   (match take.Fbx.poses with
                    | r :: _ -> r
                    | [] -> (match take.Fbx.bind with
                             | Some b -> b.Rig.rig
                             | None -> Rig.make "" 0)) in
             take.Fbx.poses <- Rig.clone rig :: take.Fbx.poses;
             if not (is_coat i) then begin
               let now =
                 match part with
                 | Some (_, p) ->
                     Some (mesh_of_part p, bind_of p)
                 | None -> None in
               Fbx.track_skin_sample rec_.Fbx.shapes.(i)
                 base_meshes.(i) take.Fbx.bind now end_
                 rec_.Fbx.limit
             end
           end else if List.length take.Fbx.path = !k
                       && (named || span.Fbx.cn > 1) then begin
             let m =
               if i < List.length chosen then
                 Fbx.track_sample rec_.Fbx.shapes.(i)
                   base_meshes.(i)
                   (match part with
                    | Some (_, p) -> Some (mesh_of_part p)
                    | None -> None)
                   take.Fbx.path end_ rec_.Fbx.limit
               else
                 match frame_snap.Fbx.scam with
                 | Some c -> Some (Fbx.seen c)
                 | None -> None in
             match m with
             | Some m ->
                 (* upstream film key: whether it moves at all,
                    against its first sample *)
                 (match take.Fbx.path with
                  | first :: _ ->
                      if not (Anim.moved_same first m)
                      then keys.(i) <- 1
                  | [] -> ());
                 take.Fbx.path <- take.Fbx.path @ [m]
             | None when end_ ->
                 (match List.rev take.Fbx.path with
                  | m :: _ -> take.Fbx.path <- take.Fbx.path @ [m]
                  | [] -> ())
             | None ->
                 if i < List.length chosen
                 then still := (take.Fbx.tname
                   ^ (if is_coat (i + 1)
                      then " (including its fur)" else ""))
                   :: !still
           end) takes;
         incr k
       done) spans
   with e ->
     quiet_warn := saved_quiet;
     clip_pick := 0;
     fast_bind := false;
     raise e);
  Array.iteri (fun i take ->
    if i < List.length chosen then begin
      let track = rec_.Fbx.shapes.(i) in
      if track.Fbx.changed_skin then
        warn_put (take.Fbx.tname
          ^ ": the FBX keeps the first mesh topology and skin \
             weights across all frames");
      if track.Fbx.held then
        warn_put (take.Fbx.tname
          ^ ": its faces change in the last frame, where the FBX \
             repeats the one before");
      if track.Fbx.turned then
        warn_put (take.Fbx.tname
          ^ ": mirrored in some frames while its shape changes, \
             so its faces point inward there in the FBX")
    end;
    if List.length take.Fbx.path < total_frames || keys.(i) = 0
       || (i < List.length chosen
           && Fbx.track_active rec_.Fbx.shapes.(i))
    then take.Fbx.path <- []) takes;
  if rec_.Fbx.changed_lights then
    warn_put "the FBX keeps the number and types of lights in \
              the first frame";
  if !still <> [] && total_frames > 1 then
    warn_put ("the FBX has these as stills, for their topology \
               or presence changes over the frames:"
              ^ String.concat ""
                  (List.map (fun n -> " " ^ n)
                     (List.rev !still)));
  (* --shape variants: a separate neutral run per setting *)
  let shape_names = ref [] in
  List.iter (fun setting ->
    let name =
      match String.index_opt setting '=' with
      | Some i ->
          let n = String.trim (String.sub setting 0 i) in
          if n = "" || String.contains setting ';'
             || String.contains n ' '
          then failwith "--shape expects name=value";
          n
      | None -> failwith "--shape expects name=value" in
    if List.mem name !shape_names then
      failwith "--shape expects one distinct name=value per option";
    shape_names := name :: !shape_names;
    let variant_src =
      match apply_shape script setting with
      | Ok s -> s
      | Error m -> failwith m in
    quiet_warn := true;
    fast_bind := false;
    (try
       reset ();
       env_set "clip" (VStr "");
       env_set "t" (VNum 0.);
       env_set "frame" (VNum 0.);
       env_set "fps" (VNum fps);
       env_set "frames"
         (VNum (float_of_int (max 1 entry_frames)));
       run_script variant_src
     with e ->
       quiet_warn := saved_quiet;
       raise e);
    quiet_warn := saved_quiet;
    if Export.unit_mm scene.unit <> Export.unit_mm entry_unit then
      failwith ("--shape " ^ name ^ ": different units");
    let before = !(rec_.Fbx.limit) in
    List.iteri (fun i (pname, cp) ->
      (* transfer the completed track to the strands once,
         below (upstream fbx_variants) *)
      if cp.coat then ()
      else begin
      let take = takes.(i) in
      let base = base_meshes.(i) in
      match List.find_opt (fun (n, _) -> n = pname) scene.parts with
      | None ->
          failwith ("--shape " ^ name ^ ": missing part " ^ pname)
      | Some (_, p) ->
          let now_bind = bind_of p in
          let bind_ok =
            match take.Fbx.bind, now_bind with
            | None, None -> true
            | Some a, Some b ->
                Rig.alike a.Rig.rig b.Rig.rig
                && (match p.mesh with
                    | Some m ->
                        Array.length b.Rig.rest
                        = Array.length m.Mesh.verts
                    | None -> false)
            | _ -> false in
          let now = mesh_of_part p in
          if not (Fbx.matches_mesh base now) || not bind_ok then
            failwith ("--shape " ^ name
                      ^ ": incompatible topology or bind on "
                      ^ pname);
          Fbx.track_capture rec_.Fbx.shapes.(i) base
            (take.Fbx.bind <> None) now now_bind name false
            rec_.Fbx.limit
      end) chosen;
    if !(rec_.Fbx.limit) = before then
      failwith ("--shape " ^ name ^ ": no selected vertex moved"))
    shapes;
  (* fur follows its owner (upstream fbx_file): the finished
     path, and a coat track derived from the owner's shapes on
     the shaded surface the strands grew on (coats shade).
     Before any picture or file work, so a collapsed shape
     leaves an existing file intact. *)
  let surface = ref None in
  List.iteri (fun i (_, p) ->
    if not p.coat then surface := None
    else begin
      let o = owner_of.(i) in
      takes.(i).Fbx.path <- takes.(o).Fbx.path;
      let track = rec_.Fbx.shapes.(o) in
      if Fbx.track_has_shapes track then begin
        let op = snd (List.nth chosen o) in
        let base = base_meshes.(o) in
        let sh = match !surface with
          | Some sh -> sh
          | None ->
              let sh = Export.shade
                ~crease:(if op.smooth_angle = 0. then 35.
                         else max op.smooth_angle 0.)
                ~smooth:op.smooth_angle base in
              surface := Some sh; sh in
        rec_.Fbx.shapes.(i) <-
          Fbx.track_coat track sh
            (Array.length base.Mesh.verts) p.coat_roots
            base_meshes.(i) rec_.Fbx.limit
      end
    end) chosen;
  (* pictures: only the selected parts' maps, colour and data
     uses of one file decoded apart *)
  let ti_ids = ref [] in
  let ti_of_path path =
    match List.assoc_opt path !ti_ids with
    | Some id -> id
    | None ->
        let id = List.length !ti_ids + 1 in
        ti_ids := !ti_ids @ [(path, id)];
        id in
  let ti_array p =
    Array.init 5 (fun i ->
      match List.nth_opt p.tex_paths i with
      | Some (Some path) -> ti_of_path path
      | _ -> 0) in
  let part_tis = List.map (fun (_, p) -> ti_array p) chosen in
  let images = ref [] in
  List.iter2 (fun (_, p) ti ->
    Array.iteri (fun i id ->
      if id <> 0 then begin
        let color = i = 0 in
        if not (List.exists (fun im ->
                  im.Fbx.iid = id && im.Fbx.icolor = color)
                  !images)
        then begin
          let path = match List.nth_opt p.tex_paths i with
            | Some (Some path) -> path | _ -> "" in
          let data =
            try
              let ic = open_in_bin path in
              let len = in_channel_length ic in
              let data = Bytes.create len in
              really_input ic data 0 len;
              close_in ic; data
            with Sys_error _ ->
              failwith ("can't read the picture " ^ path
                        ^ ": No such file or directory (os error 2)")
          in
          let is_png = Bytes.length data >= 4
                       && Bytes.sub_string data 0 4 = "\x89PNG" in
          let got =
            if is_png then
              match load_png data with
              | None -> None
              | Some (w, h, bytes) ->
                  Some (w, h, Array.init (w * h) (fun j ->
                    let o = j * 3 in
                    let c kk =
                      float_of_int (Bytes.get_uint8 bytes (o + kk))
                      /. 255. in
                    if color then
                      Math.v3 (lin_chan_early (c 0))
                        (lin_chan_early (c 1)) (lin_chan_early (c 2))
                    else Math.v3 (c 0) (c 1) (c 2)))
            else decode_hdr data in
          match got with
          | Some (w, h, px) ->
              images := !images
                @ [{ Fbx.iid = id; icolor = color; iw = w; ih = h;
                     ipx = px }]
          | None ->
              failwith ("FBX: expected a PNG or Radiance HDR \
                         image: " ^ path)
        end
      end) ti) chosen part_tis;
  let valid_uv p m =
    match soup_of_part p with
    | Some soup ->
        let corners = Mesh.uv_soup_corners m soup in
        if Array.length corners
           = 3 * List.length (snd (Mesh.tri_mesh m))
        then Array.to_list
               (Array.map (fun q -> (q.Math.x, q.Math.y)) corners)
        else []
    | None -> [] in
  let group_of name =
    List.fold_left (fun acc (path, ns, _) ->
      if List.exists (fun w -> group_named w name) ns
      then path else acc) "" entry_groups in
  let rec part_in_of name owner_name p ti placement =
    let (r, g, b) = p.color in
    let (r2, g2, b2) = p.color2 in
    let (er, eg, eb) = p.emissive in
    let m = mesh_of_part p in
    { Fbx.pname = name; mesh = m;
      uv = (if p.use_uv then valid_uv p m else []);
      smooth = p.smooth_angle;
      pivot = v3_of_vec p.pivot;
      has_pivot = p.pivot <> (0., 0., 0.);
      (* strands sit in their owner's group (fbx.rt whose) *)
      group = group_of owner_name;
      mat = { Fbx.mname = p.mat_name;
              color = Math.v3 r g b;
              color2 = Math.v3 r2 g2 b2;
              shader = p.shader; roughness = p.rough;
              metallic = p.metal; alpha = p.alpha;
              emissive = Math.v3 er eg eb;
              emission_strength = p.emit_str; bump = p.bump;
              clearcoat = p.clearcoat;
              transmission = p.transmission; ior = p.ior; ti };
      tscale = p.tex_scale;
      bound = bind_of p <> None;
      coat = p.coat;
      copy = (match placement with
              | Some pl ->
                  Some (pl.g_group,
                        part_in_of name name pl.g_source
                          (ti_array pl.g_source) None,
                        pl.g_mat)
              | None -> None) } in
  let parts =
    List.mapi (fun i ((name, p), ti) ->
      let placement = List.nth entry_placements i in
      part_in_of name (fst (List.nth chosen owner_of.(i)))
        p ti placement)
      (List.combine chosen part_tis) in
  let sc_in : Fbx.scene_in =
    { Fbx.unit = entry_unit;
      groups = List.map (fun (path, ns, pv) ->
        (path, ns, v3_of_vec pv)) entry_groups;
      cam = entry_cam; lights = entry_lights; sun = entry_sun;
      rw = fst entry_render_size; rh = snd entry_render_size } in
  let data =
    match Fbx.write parts sc_in (Array.to_list takes) spans rec_
            fps_i !images entry_glb_groups with
    | Ok data -> data
    | Error m -> failwith m in
  let oc = open_out_bin path in
  output_string oc data;
  close_out oc;
  scene.log <- entry_log;
  scene.warn <- entry_warn
    @ List.filter (fun w -> not (List.mem w entry_warn))
        !export_warn;
  let warn_put w =
    if not (List.mem w scene.warn) then
      scene.warn <- scene.warn @ [w] in
  (* clip log lines and the not-closing warning, as animated() *)
  List.iter (fun span ->
    if span.Fbx.cname <> "" && not glb_also then begin
      let line = Printf.sprintf "clip %s: %s s,%s %.2f m/s"
          span.Fbx.cname
          (Cli.g (float_of_int (span.Fbx.cn - 1) /. fps) false)
          (if span.Fbx.cloops then " repeats," else "")
          span.Fbx.cspeed in
      if not (List.mem line scene.log) then
        scene.log <- scene.log @ [line]
    end;
    if span.Fbx.copen >= 0.002 then
      warn_put (Printf.sprintf
        "clip %s does not end as it starts: end it on its first \
         pose, or tell clips(once=[\"%s\"])"
        span.Fbx.cname span.Fbx.cname)) spans;
  String.length data


external raise_stack : unit -> bool = "caml_blender_raise_stack"
let stack_raised = ref false
let ensure_stack () =
  (* Mesh.report/splits recurse over face lists (List.map);
     join() of tens of thousands of parts legitimately makes
     meshes whose face count overflows the default 8MB stack.
     Raise the stack rlimit in-process once; only if that
     fails fall back to the old sh re-exec. *)
  if not !stack_raised then begin
    stack_raised := true;
    if not (raise_stack ())
       && Sys.getenv_opt "BLENDER_STACK_RAISED" = None then
      (try
         Unix.putenv "BLENDER_STACK_RAISED" "1";
         Unix.execv "/bin/sh"
           (Array.concat
              [ [| "sh"; "-c";
                   "ulimit -s 262144 2>/dev/null; exec \"$@\"";
                   "sh" |];
                Sys.argv ])
       with _ -> ())
  end

let eval_script ?render_to ?(render_tos = []) ?export_to
    ?(cli_frames = 0) ?(cli_fps = 0) ?(scene_all = false)
    ?(cli_preview = false) ?(cli_size = (0, 0)) ?(cli_spp = 0)
    ?(strict = true) ?on_frame script =
  ensure_stack ();
  render_all := scene_all;
  (* upstream cli.rt eval_at: inst placements are collected
     only for a --scene eval *)
  scene.collect_inst <- scene_all;
  scene.held_bbox <- None; scene.held_view <- None;
  (* scoped flags a failed job may have left set (animated-GLB
     sampling sets quiet_warn/fast_bind/clip_pick around frame
     reruns without a guard; the parser's no_if/no_pipe likewise):
     a fresh eval starts clean, as upstream's fresh Interp does.
     Not in reset(): film reruns set them before calling reset. *)
  quiet_warn := false; fast_bind := false; clip_pick := 0;
  assert_approx := false; no_if := false; no_pipe := false;
  reset ();
  scene.strict <- strict;
  (* upstream eval_with: the first eval is frame 0 with the
     command line's frames/fps in the environment (30 fps when
     the command line gives none), whatever render() later
     sets; the report, warnings and log are that eval's *)
  if cli_frames > 0 then
    env_set "frames" (VNum (float_of_int cli_frames));
  if cli_fps > 0 then
    env_set "fps" (VNum (float_of_int cli_fps));
  (* upstream cli.rt eval_at, after the script runs: the
     command line size wins; else --preview scales the
     script size to 400 wide at its aspect, spp capped at
     8 unless --spp was given *)
  let apply_cli_render () =
    if fst cli_size > 0 then scene.render_size <- cli_size
    else if cli_preview && fst scene.render_size > 400 then begin
      let (w, h) = scene.render_size in
      scene.render_size <- (400, max 1 (h * 400 / w))
    end;
    if cli_spp > 0 then scene.spp <- cli_spp
    else if cli_preview then scene.spp <- min scene.spp 8 in
  let t0 = Unix.gettimeofday () in
  (try run_script script
   with Failure msg ->
     if String.length msg >= 5 && String.sub msg 0 5 = "line " then
       failwith msg
     else if !cur_line > 0 then
       failwith (Printf.sprintf "line %d: %s" !cur_line msg)
     else failwith msg);
  (* upstream eval_with + allowed(): the film length is the
     command line's frames, else the clips' frames summed at
     the fps (each clip max(round(secs*fps),1)), else
     render(frames=); fps truncates to whole frames a second.
     Out of range is an error before anything is written. *)
  let fps_i =
    if cli_fps > 0 then cli_fps else int_of_float scene.fps in
  let n =
    if cli_frames > 0 then cli_frames
    else if scene.clips <> [] then
      List.fold_left (fun acc (_, secs, _) ->
        acc + max (int_of_float
                     (Float.round (secs *. float_of_int fps_i))) 1)
        0 scene.clips
    else scene.frames in
  if n < 1 || n > 10000 || fps_i < 1 || fps_i > 1000 then
    failwith "frames must be 1 to 10000 and fps 1 to 1000";
  let fps = float_of_int fps_i in
  let report = checks () in
  (if scene.gate_spec <> "" then begin
     let stage = match Gate.stage_of_string scene.gate_stage with
       | Some s -> s | None -> Gate.All in
     let r = gate_run ~spec_path:scene.gate_spec
               ~ref_path:scene.gate_ref ~stage in
     scene.log <- scene.log @ [r.Gate.report];
     if not r.Gate.passed then
       failwith ("gate FAIL (<95): redo this stage, detail/render blocked\n"
                 ^ r.Gate.report)
   end);

  (* frame-0 scene, restored after the film: the report lines,
     warnings, log, used/last and the export selection are
     frame 0's, only the render statistics are the last
     frame's (upstream eval_with) *)
  apply_cli_render ();
  let snap = (scene.parts, scene.warn, scene.log, scene.used,
              scene.last, scene.clips, scene.frames, scene.fps,
              scene.groups, scene.unit, scene.rlights,
              scene.render_size, scene.spp, scene.transparent,
              scene.shutter, scene.placements, scene.glb_groups,
              scene.default_smooth) in
  let restore () =
    let (parts, warn, log, used, last, clips, frames, fps0,
         groups, unit, rlights, size, spp, transparent,
         shutter, placements, glb_groups, default_smooth) = snap in
    scene.default_smooth <- default_smooth;
    scene.parts <- parts; scene.placements <- placements;
    scene.glb_groups <- glb_groups;
    (* warnings the render itself raised (--fast draws no...)
       belong to the report too *)
    scene.warn <- warn
      @ List.filter (fun w -> not (List.mem w warn)) scene.warn;
    scene.log <- log;
    scene.used <- used; scene.last <- last; sync_name_sets ();
    scene.clips <- clips; scene.frames <- frames;
    scene.fps <- fps0; scene.groups <- groups;
    scene.unit <- unit; scene.rlights <- rlights;
    scene.render_size <- size; scene.spp <- spp;
    scene.transparent <- transparent; scene.shutter <- shutter;
    incr parts_gen in
  let paths = match render_to with
    | Some p -> p :: render_tos | None -> render_tos in
  let png =
    match paths with
    | [] -> None
    | first :: _ ->
        (* upstream cli.rt prepare_frame: refuse a picture too
           big to hold, with upstream's words *)
        let (rw, rh) = scene.render_size in
        if Int64.mul (Int64.of_int rw) (Int64.of_int rh)
             > 33554432L then
          failwith
            "render: size is at most 8192x4096 pixels in all";
        if scene.spp > 65536 then
          failwith "render: spp is at most 65536";
        (* upstream cli.rt eval_with + render_frame/write_frame:
           n frames, held film bbox sampled over the film,
           shutter moments per frame (script re-run per moment,
           look frozen, gain/view held), numbered PNG files,
           GIF/Y4M grown a frame at a time, frame progress and
           the written list reported through on_frame *)
        let rerun at =
          let gain = scene.gain in
          reset ();
          env_set "t" (VNum (at /. fps));
          env_set "frame" (VNum at);
          env_set "frames" (VNum (float_of_int n));
          env_set "fps" (VNum fps);
          (try run_script script
           with Failure msg ->
             let msg =
               if String.length msg >= 5
                  && String.sub msg 0 5 = "line " then msg
               else if !cur_line > 0 then
                 Printf.sprintf "line %d: %s" !cur_line msg
               else msg in
             failwith (Printf.sprintf "frame %d: %s"
                         (int_of_float at) msg));
          apply_cli_render ();
          let (rw, rh) = scene.render_size in
          if Int64.mul (Int64.of_int rw) (Int64.of_int rh)
               > 33554432L then
            failwith
              "render: size is at most 8192x4096 pixels in all";
          scene.gain <- gain in
        (* upstream Held: filled by the prescan or the first
           rendered frame; a film may then have empty frames,
           but a picture of nothing is an error *)
        let held_filled = ref false in
        if n > 1 then begin
          let lo = ref (Math.v3 1e30 1e30 1e30)
          and hi = ref (Math.v3 (-1e30) (-1e30) (-1e30))
          and top = ref (-1e30) in
          let m = min n 9 - 1 in
          for j = 0 to m do
            let k = (n - 1) * j / max m 1 in
            (try rerun (float_of_int k) with _ -> ());
            let low = ref 1e30 in
            List.iter (fun (name, p) ->
              match p.mesh with
              | Some mesh when (!render_all || shown name)
                               && mesh.Mesh.faces <> [] ->
                let (plo, phi) = Mesh.bbox mesh in
                lo := Math.vmin !lo plo; hi := Math.vmax !hi phi;
                low := min !low plo.Math.z
              | _ -> ()) scene.parts;
            top := max !top !low
          done;
          if !lo.Math.x < 1e29 then begin
            let hgt = !hi.Math.z -. !lo.Math.z in
            let lo = if !lo.Math.z > -0.1 *. hgt
                        && !top > -1e-3 *. hgt
                     then { !lo with Math.z =
                              max !lo.Math.z (min !top 0.) }
                     else !lo in
            scene.held_bbox <- Some (lo, !hi);
            held_filled := true
          end;
          scene.held_view <- None; scene.gain <- 0.
        end;
        if n = 1 && scene.shutter > 0. then begin
          (* a part may enter while the shutter is open: look
             near the end of the exposure before deciding the
             picture is of nothing *)
          let lo = ref (Math.v3 1e30 1e30 1e30)
          and hi = ref (Math.v3 (-1e30) (-1e30) (-1e30)) in
          (try rerun (min scene.shutter 1. *. 0.999)
           with _ -> ());
          List.iter (fun (name, p) ->
            match p.mesh with
            | Some mesh when (!render_all || shown name)
                             && mesh.Mesh.faces <> [] ->
              let (plo, phi) = Mesh.bbox mesh in
              lo := Math.vmin !lo plo; hi := Math.vmax !hi phi
            | _ -> ()) scene.parts;
          if !lo.Math.x < 1e29 then begin
            scene.held_bbox <- Some (!lo, !hi);
            held_filled := true
          end;
          (try rerun 0. with _ -> ());
          scene.held_view <- None; scene.gain <- 0.
        end;
        let numbered path k =
          let dot = try
              let d = String.rindex path '.' in
              let slash = try String.rindex path '/'
                          with Not_found -> -1 in
              if d > slash then d else String.length path
            with Not_found -> String.length path in
          Printf.sprintf "%s_%04d%s"
            (String.sub path 0 dot) k
            (String.sub path dot (String.length path - dot)) in
        let ends_ci path suffix =
          let lp = String.length path
          and ls = String.length suffix in
          lp >= ls
          && String.lowercase_ascii (String.sub path (lp - ls) ls)
             = suffix in
        (* upstream put_file/io_failed: writing PATH: ERROR *)
        let put_file path data append =
          let errno = function
            | Unix.ENOENT -> 2 | Unix.EACCES -> 13
            | Unix.EISDIR -> 21 | Unix.ENOSPC -> 28
            | Unix.ENOTDIR -> 20 | Unix.EPERM -> 1
            | _ -> 5 in
          try
            let fd = Unix.openfile path
                [Unix.O_WRONLY; Unix.O_CREAT;
                 if append then Unix.O_APPEND else Unix.O_TRUNC]
                0o666 in
            (try
               let bytes = Bytes.of_string data in
               let rec go off =
                 if off < Bytes.length bytes then
                   go (off + Unix.write fd bytes off
                         (Bytes.length bytes - off)) in
               go 0; Unix.close fd
             with e -> (try Unix.close fd with _ -> ()); raise e)
          with Unix.Unix_error (err, _, _) ->
            failwith (Printf.sprintf "writing %s: %s (os error %d)"
                        path (Unix.error_message err) (errno err)) in
        let write_frame k (w, h, img) =
          let written = ref [] in
          List.iter (fun path ->
            (* GIF/Y4M take the RGB picture; alpha is the PNG's *)
            let rgb =
              if w * h > 0 && Bytes.length img = w * h * 4 then begin
                let out = Bytes.create (w * h * 3) in
                for i = 0 to w * h - 1 do
                  Bytes.blit img (i * 4) out (i * 3) 3
                done;
                Bytes.to_string out
              end else Bytes.to_string img in
            let (f, data, append) =
              if ends_ci path ".y4m" then
                (path, Export.y4m w h fps_i rgb (k = 0), k > 0)
              else if ends_ci path ".gif" then
                (path,
                 Export.gif w h fps_i rgb k
                 ^ (if k + 1 = n then "\x3b" else ""), k > 0)
              else
                ((if n > 1 then numbered path k else path),
                 Bytes.to_string (png_bytes (w, h, img)), false) in
            put_file f data append;
            (* upstream write_frame: a video is written once, a
               numbered picture every frame *)
            if k = 0 || f <> path then
              written := !written @ [f]) paths;
          (match on_frame with
           | Some f -> f k n !written | None -> ()) in
        let nothing_to_render () =
          not !held_filled
          && (let cand = render_parts () in
              List.for_all (fun (_, p) ->
                match p.mesh with
                | Some m -> m.Mesh.faces = []
                | None -> false) cand) in
        (* upstream 1.3.2 render::travel + cli picture(): as many
           shutter moments as what moves needs (1.5 px between
           them, 2 if few samples), all of them where a colour, a
           lamp, the sky, a pattern/picture/UV or the air changes
           at once. Snapshot of the scene at the frame time; the
           script is rerun at now+0.4*open and now+open and the
           projected travel of every vertex (and the ground
           corners) is measured. *)
        let mix64 h x =
          let h = Int64.mul (Int64.logxor h x)
                    0x9E3779B97F4A7C15L in
          Int64.logxor h (Int64.shift_right_logical h 29) in
        let tells () =
          let h = ref 0L in
          let tally (lx, ly, lz) ofs =
            let q v = Int64.bits_of_float
                        (floor (v *. 8. +. 0.5) /. 8.) in
            h := mix64 !h (q lx); h := mix64 !h (q ly);
            h := mix64 !h (q lz);
            List.iter (fun (x, y, z) ->
              h := mix64 !h (Int64.bits_of_float x);
              h := mix64 !h (Int64.bits_of_float y);
              h := mix64 !h (Int64.bits_of_float z)) ofs in
          let w = scene.rworld in
          let sun = Math.mul (v3_of_vec scene.sun_color)
                      w.Render.sun_strength in
          tally (w.Render.top.Math.x *. w.Render.strength
                 +. w.Render.horizon.Math.x *. w.Render.strength
                 +. sun.Math.x,
                 w.Render.top.Math.y *. w.Render.strength
                 +. w.Render.horizon.Math.y *. w.Render.strength
                 +. sun.Math.y,
                 w.Render.top.Math.z *. w.Render.strength
                 +. w.Render.horizon.Math.z *. w.Render.strength
                 +. sun.Math.z)
            [(w.Render.sun_dir.Math.x +. scene.hdri_rot,
              w.Render.sun_dir.Math.y +. scene.hdri_rot,
              w.Render.sun_dir.Math.z +. scene.hdri_rot)];
          List.iter (fun l ->
            tally (l.Render.color.Math.x *. l.Render.power,
                   l.Render.color.Math.y *. l.Render.power,
                   l.Render.color.Math.z *. l.Render.power)
              [(l.Render.pos.Math.x, l.Render.pos.Math.y,
                l.Render.pos.Math.z);
               (l.Render.dir.Math.x, l.Render.dir.Math.y,
                l.Render.dir.Math.z)]) scene.rlights;
          List.iter (fun (_, p) ->
            List.iter (function
              | Some s -> String.iter (fun c ->
                  h := mix64 !h
                         (Int64.of_int (Char.code c))) s
              | None -> ()) p.tex_paths) scene.parts;
          List.iter (fun (_, p) ->
            let (cx, cy, cz) = p.color
            and (dx, dy, dz) = p.color2
            and (ex, ey, ez) = p.emissive in
            tally (cx +. dx +. p.alpha +. ex *. p.emit_str,
                   cy +. dy +. p.alpha +. ey *. p.emit_str,
                   cz +. dz +. p.alpha +. ez *. p.emit_str)
              [(p.shader_scale, p.snow +. p.lit,
                p.tex_scale
                +. float_of_int
                     (match p.mesh with
                      | Some m -> Array.length m.Mesh.verts
                      | None -> 0))];
            (match p.uv with
             | Some uv -> List.iter (fun (u, v) ->
                 tally (0., 0., 0.) [(u, v, 0.)]) uv
             | None -> ())) scene.parts;
          !h in
        let cam_basis () =
          let (w, h) = scene.render_size in
          let aspect = float_of_int w /. float_of_int h in
          let (pos, target) =
            if scene.cam_set then
              (v3_of_vec scene.cam_at, v3_of_vec scene.cam_look)
            else begin
              let (lo, hi) = match scene.held_bbox with
                | Some b -> b
                | None -> (Math.v3 (-1.) (-1.) 0.,
                           Math.v3 1. 1. 1.) in
              let center = Math.mul (Math.add lo hi) 0.5 in
              let radius = max (Math.len (Math.sub hi lo) *. 0.5)
                             1e-3 in
              let dir = Math.norm (match scene.view with
                | 1 -> Math.v3 0. (-1.) 0.
                | 2 -> Math.v3 0. 1. 0.
                | 3 -> Math.v3 (-1.) 0. 0.
                | 4 -> Math.v3 1. 0. 0.
                | 5 -> Math.v3 0. (-0.001) 1.
                | _ -> Math.v3 1. (-1.35) 0.95) in
              let half = scene.fov *. 0.5 *. Float.pi /. 180. in
              let fit = if aspect < 1.
                        then atan (tan half *. aspect) else half in
              let dist = radius /. sin fit *. 1.08 in
              (Math.add center (Math.mul dir dist), center)
            end in
          let fwd = Math.norm (Math.sub target pos) in
          let r0 = Math.cross fwd (Math.v3 0. 0. 1.) in
          let right = if Math.len r0 < 1e-6 then Math.v3 1. 0. 0.
                      else Math.norm r0 in
          let up = Math.norm (Math.cross right fwd) in
          let radius = match scene.held_bbox with
            | Some (lo, hi) ->
              max (Math.len (Math.sub hi lo) *. 0.5) 1e-3
            | None -> 1. in
          (pos, fwd, right, up,
           tan (scene.fov *. Float.pi /. 360.),
           (if scene.cam_ortho
            then (if scene.cam_ortho_h > 0. then scene.cam_ortho_h
                  else radius *. 1.1)
            else 0.)) in
        let travel snap =
          let (snap_tells, snap_cam, snap_parts, snap_air,
               snap_set, snap_lo_z) = snap in
          let (much, (wx, wy, wz)) = snap_air in
          if (scene.held_bbox = None && not snap_set)
             || much +. (wx *. wx +. wy *. wy +. wz *. wz) > 0.
             || snap_tells <> tells ()
          then 1e9
          else begin
            let (w, h) = scene.render_size in
            let aspect = float_of_int w /. float_of_int h in
            let see (pos, fwd, right, up, tan_half, ortho_h) p =
              let rel = Math.sub p pos in
              let k = if ortho_h > 0. then 1. /. ortho_h
                      else 1. /. (max (Math.dot rel fwd) 1e-4
                                  *. tan_half) in
              (Math.dot rel right *. k, Math.dot rel up *. k) in
            let cur_cam = cam_basis () in
            let between p q =
              let (vx, vy) = see snap_cam p in
              let (ux, uy) = see cur_cam q in
              let (dx, dy) = (vx -. ux, vy -. uy) in
              if p <> q
                 || (abs_float vx < 1.2 *. aspect
                     && abs_float vy < 1.2)
              then dx *. dx +. dy *. dy else 0. in
            let most = ref 0. in
            let t = ref 1e6 in
            let (pos, fwd, right, up, tan_half, ortho_h) =
              snap_cam in
            for i = 0 to 3 do
              let px = if i land 1 = 0 then -1. else 1.
              and py = if i < 2 then -1. else 1. in
              let d = if ortho_h > 0. then fwd
                      else Math.norm
                             (Math.add fwd
                                (Math.add
                                   (Math.mul right
                                      (px *. tan_half *. aspect))
                                   (Math.mul up (py *. tan_half)))) in
              let o = if ortho_h > 0.
                      then Math.add pos
                             (Math.add
                                (Math.mul right
                                   (px *. ortho_h *. aspect))
                                (Math.mul up (py *. ortho_h)))
                      else pos in
              let to_ = (snap_lo_z -. o.Math.z) /. d.Math.z in
              if to_ > 0. then t := min !t to_;
              let p = Math.add o (Math.mul d !t) in
              most := max !most (between p p)
            done;
            let rec zip_parts a b = match a, b with
              | va :: ra, (_, p) :: rb ->
                (match p.mesh with
                 | Some m ->
                   let n = min (Array.length va)
                             (Array.length m.Mesh.verts) in
                   for i = 0 to n - 1 do
                     most := max !most
                               (between va.(i) m.Mesh.verts.(i))
                   done
                 | None -> ());
                zip_parts ra rb
              | _ -> () in
            zip_parts snap_parts scene.parts;
            sqrt !most *. float_of_int h *. 0.5
          end in
        let snapshot () =
          (tells (), cam_basis (),
           List.map (fun (_, p) ->
             match p.mesh with
             | Some m -> m.Mesh.verts | None -> [||]) scene.parts,
           (scene.air_much, scene.air_wind),
           scene.cam_set,
           (match scene.held_bbox with
            | Some (lo, _) -> lo.Math.z
            | None -> 1e300)) in
        (try
           for k = 0 to n - 1 do
             if n > 1 then rerun (float_of_int k);
             let open_ = min scene.shutter 1. in
             let most = if open_ > 0. && not scene.fast
                        then max 1 (min 32 (scene.spp / 2))
                        else 1 in
             let look_size = scene.render_size in
             let look_transparent = scene.transparent in
             let base_spp = scene.spp in
             let air0 = (scene.air_much, scene.air_size,
                         scene.air_rain, scene.air_wind,
                         scene.air_gust, scene.air_lit,
                         scene.air_low, scene.air_wet,
                         scene.air_t, scene.air_fps) in
             let moments = ref most in
             if most > 1 then begin
               let snap = snapshot () in
               let far = ref 0. in
               let at = ref (open_ *. 0.4) in
               while !at < open_ *. 1.1 do
                 rerun (float_of_int k +. !at);
                 scene.render_size <- look_size;
                 scene.transparent <- look_transparent;
                 scene.spp <- base_spp;
                 far := max !far
                          (travel snap *. open_ /. !at);
                 at := !at +. open_ *. 0.6
               done;
               let far = min !far 99. in
               moments :=
                 min (int_of_float (far /. 1.5))
                     (max (int_of_float (far /. 2.))
                          (base_spp / 7))
                 |> min (most - 1) |> ( + ) 1
             end;
             let moments = !moments in
             let look_spp = (base_spp + moments - 1) / moments in
             let img = ref (0, 0, Bytes.empty) in
             for j = 0 to moments - 1 do
               if most > 1 then begin
                 let at = float_of_int k
                          +. open_ *. (float_of_int j +. 0.5)
                             /. float_of_int moments in
                 rerun at;
                 scene.shutter <- open_ /. float_of_int moments;
                 scene.render_size <- look_size;
                 scene.transparent <- look_transparent;
                 scene.spp <- look_spp;
                 let (much0, _, _, _, _, _, _, _, _, _) = air0 in
                 if (scene.air_much > 0.) <> (much0 > 0.) then begin
                   let (much, size, rain, wind, gust, lit, low,
                        wet, _, afps) = air0 in
                   scene.air_much <- much; scene.air_size <- size;
                   scene.air_rain <- rain; scene.air_wind <- wind;
                   scene.air_gust <- gust; scene.air_lit <- lit;
                   scene.air_low <- low; scene.air_wet <- wet;
                   scene.air_t <- at /. fps;
                   scene.air_fps <- afps
                 end
               end;
               if nothing_to_render () then
                 failwith
                   "nothing to render: the script makes no part, \
                    or only empty ones (names that start with _ \
                    are not parts)";
               Render.set_moment j (j = moments - 1) moments;
               Render.set_film (n > 1);
               scene.stats_spp_mul <- moments;
               img := render ();
               held_filled := true
             done;
             Render.set_moment 0 true 1;
             Render.set_film false;
             scene.stats_spp_mul <- 1;
             write_frame k !img
           done
         with e ->
           Render.set_moment 0 true 1;
           Render.set_film false;
           scene.stats_spp_mul <- 1;
           restore (); raise e);
        restore ();
        Some first
  in
  let export_note =
    match export_to with
    | None -> ""
    | Some (path, fmt) ->
        let tris =
          if fmt = "glb" && (scene.clips <> [] || scene.frames > 1
                             || scene.groups <> []
                             || List.exists (fun (_, p) ->
                                  p.tex <> None || p.skin <> [])
                                  scene.parts)
          then export_glb_anim path script
          else export_mesh path fmt in
        Printf.sprintf "exported %s (%s, %d tris)\n" path fmt tris
  in
  let log_text = String.concat "" (List.map (fun l -> l ^ "\n") scene.log) in
  (Printf.sprintf "OK [%.2fms] parts=%d\n%s%s%s"
     ((Unix.gettimeofday () -. t0) *. 1000.)
     (List.length scene.parts) report log_text export_note, png)
