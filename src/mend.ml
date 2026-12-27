(* mend.ml — counterpart of upstream bob src/mend.rt (210 lines).
   Copied: repair (weld, duplicate-face drop, fin drop,
   winding unification, hole fill) with beside/face_sides/runs/
   hash32/drop_unused/boundary_loops helpers.
   Not yet copied: roughen, noise, scatter. *)

open Math

(* upstream math.rt hash32 *)
let hash32 x =
  let open Int32 in
  let x = logxor x (shift_right_logical x 16) in
  let x = mul x 0x7feb352dl in
  let x = logxor x (shift_right_logical x 15) in
  let x = mul x 0x846ca68bl in
  logxor x (shift_right_logical x 16)

(* upstream ops.rt runs: does face f run a -> b? *)
let runs f a b =
  let arr = Array.of_list f and k = List.length f in
  let rec go i =
    i < k && ((arr.(i) = a && arr.((i + 1) mod k) = b) || go (i + 1)) in
  k > 0 && go 0

(* upstream ops.rt face_sides: (lower, higher, face), sorted *)
let face_sides (m : Mesh.mesh) =
  let sides = ref [] in
  List.iteri (fun fi f ->
    match f with
    | [] -> ()
    | a0 :: _ ->
      let rec go a = function
        | b :: tl -> sides := (min a b, max a b, fi) :: !sides; go b tl
        | [] -> sides := (min a a0, max a a0, fi) :: !sides in
      go a0 (List.tl f)) m.Mesh.faces;
  List.sort compare !sides

(* upstream beside: per face kind bits (1 open edge, 2 shared
   with one other, 4 shared with more) and near neighbours
   encoded 2*face + (1 if same direction along shared edge) *)
let beside (m : Mesh.mesh) =
  let nf = List.length m.Mesh.faces in
  let faces = Array.of_list m.Mesh.faces in
  let kind = Array.make nf 0 in
  let near = Array.make nf [] in
  let rec groups = function
    | [] -> ()
    | ((a, b, _) :: _) as l ->
      let rec take acc = function
        | (a', b', f) :: tl when a' = a && b' = b -> take (f :: acc) tl
        | rest -> (List.rev acc, rest) in
      let fs, rest = take [] l in
      let k = min (List.length fs) 3 in
      List.iter (fun f -> kind.(f) <- kind.(f) lor (1 lsl (k - 1))) fs;
      (match fs with
       | [f; g] ->
         let same = if runs faces.(f) a b = runs faces.(g) a b then 1 else 0 in
         near.(f) <- (g * 2 + same) :: near.(f);
         near.(g) <- (f * 2 + same) :: near.(g)
       | _ -> ());
      groups rest in
  groups (face_sides m);
  (kind, near)

(* upstream csg.rt drop_unused *)
let drop_unused (m : Mesh.mesh) =
  let used = Array.make (Array.length m.Mesh.verts) (-1) in
  List.iter (List.iter (fun v -> used.(v) <- 0)) m.Mesh.faces;
  let verts = ref [] and n = ref 0 in
  Array.iteri (fun i v ->
    if v = 0 then begin
      used.(i) <- !n; incr n; verts := m.Mesh.verts.(i) :: !verts
    end) used;
  { Mesh.verts = Array.of_list (List.rev !verts);
    faces = List.map (List.map (fun v -> used.(v))) m.Mesh.faces }

(* upstream csg.rt boundary_loops, index form: cancel
   forward/backward edge pairs, walk the unpaired edges *)
let boundary_loops (m : Mesh.mesh) =
  let edges = Hashtbl.create 64 in
  let bump e =
    Hashtbl.replace edges e
      (1 + (try Hashtbl.find edges e with Not_found -> 0)) in
  List.iter (fun f ->
    let a = Array.of_list f and k = List.length f in
    for i = 0 to k - 1 do bump (a.(i), a.((i + 1) mod k)) done)
    m.Mesh.faces;
  let next = Hashtbl.create 64 and ok = ref true in
  Hashtbl.iter (fun (a, b) n ->
    let rev = try Hashtbl.find edges (b, a) with Not_found -> 0 in
    for _ = 1 to n - rev do
      if Hashtbl.mem next a then ok := false;
      Hashtbl.replace next a b
    done) edges;
  if not !ok then None
  else begin
    let loops = ref [] and seen = Hashtbl.create 64 in
    Hashtbl.iter (fun a _ ->
      if not (Hashtbl.mem seen a) then begin
        let loop = ref [] and cur = ref a and guard = ref 0 in
        while not (Hashtbl.mem seen !cur) && !guard < 100000 do
          Hashtbl.replace seen !cur ();
          loop := !cur :: !loop;
          incr guard;
          match Hashtbl.find_opt next !cur with
          | Some b -> cur := b
          | None -> guard := 100000
        done;
        if !cur = a && List.length !loop >= 3 then
          loops := List.rev !loop :: !loops
      end) next;
    Some !loops
  end

(* upstream repair: joins points within tol (at least 1e-9 of
   size), drops duplicate faces and fins sticking out of a
   closed surface, unifies winding (wind), closes holes (fill) *)
let repair (m0 : Mesh.mesh) tol fill wind =
  let lo, hi = Mesh.bbox m0 in
  let tol = max tol (len (sub hi lo) *. 1e-9) in
  let m = Mesh.weld m0 tol in
  (* two faces of the same points have the same key sum *)
  let key f =
    List.fold_left (fun k v ->
      Int64.add k (Int64.mul
        (Int64.of_int32 (hash32 (Int32.of_int v)))
        (Int64.logxor 0x9E3779B97F4A7C15L (Int64.of_int v))))
      0L f in
  let keyed = List.mapi (fun i f -> (key f, i, f)) m.Mesh.faces in
  let sorted = List.sort (fun (a, _, _) (b, _, _) -> Int64.compare a b) keyed in
  let dup = Hashtbl.create 16 in
  let rec mark last = function
    | (k, i, _) :: tl ->
      if k = last then Hashtbl.replace dup i ();
      mark k tl
    | [] -> () in
  mark Int64.max_int sorted;
  let faces = List.filteri (fun i _ -> not (Hashtbl.mem dup i)) m.Mesh.faces in
  let m = Mesh.fix_tjunctions { m with Mesh.faces } tol in
  (* drop fins until none: open edge plus a >2-shared edge,
     or only open edges *)
  let rec strip m =
    let m = Mesh.weld m tol in
    let kind, near = beside m in
    let fins = ref false in
    let faces = List.filteri (fun i _ ->
      let k = kind.(i) in
      if k land 5 = 5 || k = 1 then (fins := true; false) else true)
      m.Mesh.faces in
    let m = { m with Mesh.faces } in
    if !fins then strip m else (m, near) in
  let m, near = strip m in
  (* winding: 1 as-is, 2 turned over; majority way of each
     connected piece stays *)
  let m =
    if not wind then m
    else begin
      let faces = Array.of_list m.Mesh.faces in
      let nf = Array.length faces in
      let way = Array.make nf 0 in
      for f = 0 to nf - 1 do
        if way.(f) = 0 then begin
          way.(f) <- 1;
          let piece = ref [f] and over = ref 0 in
          let rec walk = function
            | [] -> ()
            | a :: rest ->
              if way.(a) = 2 then incr over;
              let rest = List.fold_left (fun acc b ->
                let turned = (b land 1 = 1) = (way.(a) = 1) in
                let g = b / 2 in
                if way.(g) = 0 then begin
                  way.(g) <- if turned then 2 else 1;
                  g :: acc
                end else acc) rest near.(a) in
              piece := a :: !piece;
              walk rest in
          walk [f];
          let piece = List.tl (List.rev !piece) in
          let turn = if !over * 2 > List.length piece then 1 else 2 in
          List.iter (fun b ->
            if way.(b) = turn then faces.(b) <- List.rev faces.(b)) piece
        end
      done;
      { m with Mesh.faces = Array.to_list faces }
    end in
  let m =
    if not fill then m
    else begin
      let loops = match boundary_loops m with Some l -> l | None -> [] in
      (* fill face runs the other way round than its neighbours *)
      let faces = m.Mesh.faces @ List.map List.rev loops in
      Mesh.fix_tjunctions (Mesh.weld { m with Mesh.faces } tol) tol
    end in
  let m = drop_unused m in
  if wind then Mesh.orient m else m
