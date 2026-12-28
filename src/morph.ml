(* morph.ml -- MPFB/MakeHuman morph target evaluation engine.

   A .target file is sparse per-vertex offsets from the base mesh:
   one "vertex_index dx dy dz" per line, '#' comments, blank
   lines ignored.  Evaluation is the MPFB shape-key rule

     out[v] = base[v] + sum_t weight[t] * delta_t[v]

   with weights nominally in [0,1] (0 = base, 1 = full target);
   several targets stack additively.  Raw [apply] accepts any
   finite weight (extrapolation); [clamp01] / spec evaluation
   clamp to the MPFB range.  MakeHuman base mesh + targets are
   CC0; this engine is our own implementation.

   Speed shape: targets compile once into a vertex-major CSR
   [plan] (entries of one vertex contiguous, ordered by target
   slot).  [apply] runs the C kernel (src/morph_kernel.c,
   vertices split across threads); [apply_ocaml] is the pure
   reference.  Both accumulate per vertex in target-slot order,
   so they are bit-exact under -ffp-contract=off.  Weights are
   supplied per evaluation, so slider/AI re-evaluation never
   recompiles the plan.

   Flat vertex arrays are xyz-interleaved float arrays
   (length 3*nv).  CSR index arrays are float arrays holding
   exact integers (< 2^53) so the C side reads them unboxed. *)

exception Morph_error of string

let error fmt = Printf.ksprintf (fun s -> raise (Morph_error s)) fmt

type target = {
  name : string;
  idx : int array;        (* vertex indices, strictly increasing *)
  delta : float array;    (* 3 * Array.length idx, xyz per entry *)
}

let target_entries t = Array.length t.idx
let target_max_index t =
  if Array.length t.idx = 0 then -1 else t.idx.(Array.length t.idx - 1)

let finite f = f = f && f <> infinity && f <> neg_infinity

(* ---------- .target parsing ---------- *)

let parse_target_string ?(name = "<target>") text =
  let idxs = ref [] and deltas = ref [] in
  let prev = ref (-1) in
  let lines = String.split_on_char '\n' text in
  List.iteri (fun ln raw ->
    let line =
      match String.index_opt raw '#' with
      | Some i -> String.sub raw 0 i
      | None -> raw in
    let fields =
      String.split_on_char ' ' line
      |> List.concat_map (String.split_on_char '\t')
      |> List.filter (fun s -> s <> "" && s <> "\r") in
    match fields with
    | [] -> ()
    | [ i; dx; dy; dz ] ->
        let vi =
          match int_of_string_opt i with
          | Some v when v >= 0 -> v
          | _ -> error "%s:%d: bad vertex index %S" name (ln + 1) i in
        let f s =
          match float_of_string_opt s with
          | Some v when finite v -> v
          | _ -> error "%s:%d: bad offset %S" name (ln + 1) s in
        if vi = !prev then
          error "%s:%d: duplicate vertex index %d" name (ln + 1) vi;
        (* MPFB files are index-sorted; accept any order by
           sorting at the end, duplicates still rejected there *)
        prev := vi;
        idxs := vi :: !idxs;
        deltas := f dz :: f dy :: f dx :: !deltas
    | _ ->
        error "%s:%d: expected 'index dx dy dz', got %d fields"
          name (ln + 1) (List.length fields))
    lines;
  let entries =
    List.combine (List.rev !idxs)
      (let d = Array.of_list (List.rev !deltas) in
       List.init (Array.length d / 3)
         (fun k -> (d.(3 * k), d.(3 * k + 1), d.(3 * k + 2))))
    |> List.sort (fun (a, _) (b, _) -> compare a b) in
  (match entries with
   | [] -> ()
   | (i0, _) :: rest ->
       ignore (List.fold_left (fun p (i, _) ->
         if i = p then error "%s: duplicate vertex index %d" name i;
         i) i0 rest));
  let n = List.length entries in
  let idx = Array.make n 0 and delta = Array.make (3 * n) 0. in
  List.iteri (fun k (i, (x, y, z)) ->
    idx.(k) <- i;
    delta.(3 * k) <- x; delta.(3 * k + 1) <- y; delta.(3 * k + 2) <- z)
    entries;
  { name; idx; delta }

let read_file path =
  let ic =
    try open_in_bin path
    with Sys_error e -> error "cannot open %s: %s" path e in
  let buf = Buffer.create 65536 in
  (try
     let chunk = Bytes.create 65536 in
     let rec loop () =
       let n = input ic chunk 0 (Bytes.length chunk) in
       if n > 0 then (Buffer.add_subbytes buf chunk 0 n; loop ()) in
     loop ()
   with e -> close_in_noerr ic; raise e);
  close_in ic;
  Buffer.contents buf

let parse_target_file ?name path =
  let name = match name with Some n -> n | None -> path in
  parse_target_string ~name (read_file path)

(* ---------- registry: a directory tree of .target files ---------- *)

type registry = (string, target) Hashtbl.t

let has_suffix s suf =
  let n = String.length s and m = String.length suf in
  n >= m && String.sub s (n - m) m = suf

(* Load every *.target under [dir] recursively.  Registered name
   is the path relative to [dir] without extension, '/'-joined
   (e.g. "nose/nose-width-incr"); the bare basename is also
   registered when it is unambiguous. *)
let load_dir dir =
  let reg : registry = Hashtbl.create 256 in
  let basenames = Hashtbl.create 256 in
  let rec walk rel path =
    let entries =
      try Sys.readdir path
      with Sys_error e -> error "cannot list %s: %s" path e in
    Array.sort compare entries;
    Array.iter (fun e ->
      let p = Filename.concat path e in
      let r = if rel = "" then e else rel ^ "/" ^ e in
      if Sys.is_directory p then walk r p
      else if has_suffix e ".target" then begin
        let name = String.sub r 0 (String.length r - 7) in
        let t = parse_target_file ~name p in
        if Hashtbl.mem reg name then
          error "duplicate target name %S" name;
        Hashtbl.replace reg name t;
        let base = Filename.remove_extension e in
        (match Hashtbl.find_opt basenames base with
         | None -> Hashtbl.replace basenames base (Some name)
         | Some _ -> Hashtbl.replace basenames base None)
      end) entries in
  walk "" dir;
  Hashtbl.iter (fun base full ->
    match full with
    | Some name when not (Hashtbl.mem reg base) ->
        Hashtbl.replace reg base (Hashtbl.find reg name)
    | _ -> ()) basenames;
  reg

let registry_names reg =
  Hashtbl.fold (fun k _ acc -> k :: acc) reg [] |> List.sort compare

let registry_find reg name =
  match Hashtbl.find_opt reg name with
  | Some t -> t
  | None ->
      error "unknown morph target %S (%d registered)" name
        (Hashtbl.length reg)

(* ---------- compiled plan (vertex-major CSR) ---------- *)

type plan = {
  nv : int;
  names : string array;        (* per target slot *)
  vtx_start : float array;     (* nv+1 CSR offsets, exact ints *)
  ent_tid : float array;       (* target slot per entry *)
  ent_delta : float array;     (* 3 per entry *)
}

let plan_nv p = p.nv
let plan_targets p = Array.length p.names
let plan_entries p = Array.length p.ent_tid
let plan_names p = p.names

let compile ~nv targets =
  if nv < 0 then error "compile: negative vertex count %d" nv;
  let targets = Array.of_list targets in
  let nt = Array.length targets in
  let counts = Array.make nv 0 in
  Array.iter (fun t ->
    Array.iter (fun v ->
      if v >= nv then
        error "target %S: vertex index %d out of range (nv=%d)"
          t.name v nv;
      counts.(v) <- counts.(v) + 1) t.idx) targets;
  let vtx_start = Array.make (nv + 1) 0. in
  let total = ref 0 in
  for v = 0 to nv - 1 do
    vtx_start.(v) <- float_of_int !total;
    total := !total + counts.(v)
  done;
  vtx_start.(nv) <- float_of_int !total;
  let ent_tid = Array.make !total 0. in
  let ent_delta = Array.make (3 * !total) 0. in
  let cursor = Array.init nv (fun v -> int_of_float vtx_start.(v)) in
  (* fill in target-slot order so each vertex's entries are
     ordered by slot: the accumulation order both backends use *)
  for slot = 0 to nt - 1 do
    let t = targets.(slot) in
    Array.iteri (fun k v ->
      let e = cursor.(v) in
      cursor.(v) <- e + 1;
      ent_tid.(e) <- float_of_int slot;
      ent_delta.(3 * e) <- t.delta.(3 * k);
      ent_delta.(3 * e + 1) <- t.delta.(3 * k + 1);
      ent_delta.(3 * e + 2) <- t.delta.(3 * k + 2)) t.idx
  done;
  { nv; names = Array.map (fun t -> t.name) targets;
    vtx_start; ent_tid; ent_delta }

let check_weights p weights =
  if Array.length weights <> Array.length p.names then
    error "weights: got %d, plan has %d targets"
      (Array.length weights) (Array.length p.names);
  Array.iteri (fun i w ->
    if not (finite w) then
      error "weight for %S is not finite" p.names.(i)) weights

let check_base p base =
  if Array.length base <> 3 * p.nv then
    error "base: got %d floats, plan nv=%d needs %d"
      (Array.length base) p.nv (3 * p.nv)

(* pure OCaml reference; same accumulation order as the C kernel *)
let apply_ocaml_into p ~base ~weights ~out =
  check_base p base; check_weights p weights;
  if Array.length out <> 3 * p.nv then
    error "out: got %d floats, need %d" (Array.length out) (3 * p.nv);
  for v = 0 to p.nv - 1 do
    let x = ref base.(3 * v) and y = ref base.(3 * v + 1)
    and z = ref base.(3 * v + 2) in
    let e0 = int_of_float p.vtx_start.(v)
    and e1 = int_of_float p.vtx_start.(v + 1) in
    for e = e0 to e1 - 1 do
      let w = weights.(int_of_float p.ent_tid.(e)) in
      if w <> 0. then begin
        x := !x +. w *. p.ent_delta.(3 * e);
        y := !y +. w *. p.ent_delta.(3 * e + 1);
        z := !z +. w *. p.ent_delta.(3 * e + 2)
      end
    done;
    out.(3 * v) <- !x; out.(3 * v + 1) <- !y; out.(3 * v + 2) <- !z
  done

external morph_apply_c :
  float array -> float array -> float array -> float array ->
  float array -> float array -> unit
  = "caml_morph_apply_bc" "caml_morph_apply"

let apply_into p ~base ~weights ~out =
  check_base p base; check_weights p weights;
  if Array.length out <> 3 * p.nv then
    error "out: got %d floats, need %d" (Array.length out) (3 * p.nv);
  morph_apply_c base out p.vtx_start p.ent_tid p.ent_delta weights

let apply p ~base ~weights =
  let out = Array.make (3 * p.nv) 0. in
  apply_into p ~base ~weights ~out;
  out

let apply_ocaml p ~base ~weights =
  let out = Array.make (3 * p.nv) 0. in
  apply_ocaml_into p ~base ~weights ~out;
  out

(* one-shot convenience: compile + apply a (target, weight) list *)
let eval ~base weighted =
  let nv = Array.length base / 3 in
  if Array.length base <> 3 * nv then
    error "base length %d is not a multiple of 3" (Array.length base);
  let p = compile ~nv (List.map fst weighted) in
  apply p ~base ~weights:(Array.of_list (List.map snd weighted))

(* ---------- weights by name (AI-facing spec) ---------- *)

let clamp01 w = if w < 0. then 0. else if w > 1. then 1. else w

(* "nose/nose-width-incr=0.5, chin/chin-protrude-incr=1" *)
let parse_spec spec =
  String.split_on_char ',' spec
  |> List.map (fun part ->
       let part = String.trim part in
       if part = "" then error "empty item in morph spec %S" spec;
       match String.index_opt part '=' with
       | None -> error "morph spec item %S: expected name=weight" part
       | Some i ->
           let name = String.trim (String.sub part 0 i) in
           let ws = String.trim
               (String.sub part (i + 1) (String.length part - i - 1)) in
           (match float_of_string_opt ws with
            | Some w when finite w -> (name, w)
            | _ -> error "morph spec item %S: bad weight %S" part ws))

(* Resolve a spec against a registry, compile, evaluate with
   MPFB-range weights (clamped to [0,1]).  Returns the plan too
   so callers can re-evaluate with new weights. *)
let eval_spec reg ~base spec =
  let items = parse_spec spec in
  let nv = Array.length base / 3 in
  if Array.length base <> 3 * nv then
    error "base length %d is not a multiple of 3" (Array.length base);
  let p = compile ~nv (List.map (fun (n, _) -> registry_find reg n) items) in
  let weights = Array.of_list (List.map (fun (_, w) -> clamp01 w) items) in
  (p, apply p ~base ~weights)

(* ---------- v3 array bridges (Mesh.verts shape) ---------- *)

let base_of_v3 (verts : Math.v3 array) =
  let a = Array.make (3 * Array.length verts) 0. in
  Array.iteri (fun i (v : Math.v3) ->
    a.(3 * i) <- v.x; a.(3 * i + 1) <- v.y; a.(3 * i + 2) <- v.z) verts;
  a

let to_v3 a =
  if Array.length a mod 3 <> 0 then
    error "flat array length %d is not a multiple of 3" (Array.length a);
  Array.init (Array.length a / 3) (fun i ->
    Math.v3 a.(3 * i) a.(3 * i + 1) a.(3 * i + 2))

let apply_v3 p ~verts ~weights =
  to_v3 (apply p ~base:(base_of_v3 verts) ~weights)
