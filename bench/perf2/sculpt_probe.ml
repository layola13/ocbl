let t0 = Unix.gettimeofday ()
let lap s = Printf.printf "%s %.2fs\n%!" s (Unix.gettimeofday () -. t0)
let tris_of (m : Mesh.mesh) =
  let tris = Array.make ((List.length m.Mesh.faces) * 9) 0. in
  List.iteri (fun i f -> match f with a::b::c::_ ->
    List.iteri (fun j idx -> let q = m.Mesh.verts.(idx) in
      tris.(i*9+j*3) <- q.Math.x; tris.(i*9+j*3+1) <- q.Math.y;
      tris.(i*9+j*3+2) <- q.Math.z) [a;b;c] | _ -> ()) m.Mesh.faces;
  tris
let weld_extract f cell =
  let (verts, fidx) = Sculpt.sparse_extract_indexed f in
  let nv = Array.length verts / 3 in
  let vs = Array.init nv (fun i ->
    Math.v3 verts.(i*3) verts.(i*3+1) verts.(i*3+2)) in
  let nf = Array.length fidx / 3 in
  let faces = List.init nf (fun i ->
    [fidx.(i*3); fidx.(i*3+1); fidx.(i*3+2)]) in
  { Mesh.verts = vs; faces }
let () =
  let loaded = Read.load_file Sys.argv.(1) in
  let m = Mesh.cleanup (Mesh.append_many
    (List.map (fun (rp:Read.part) -> rp.Read.mesh) loaded.Read.parts)) in
  lap "load+cleanup";
  let r0 = Mesh.report m in
  Printf.printf "orig genus %d wt %b vol %.6f faces %d\n%!"
    r0.Mesh.genus r0.Mesh.watertight r0.Mesh.volume
    (List.length m.Mesh.faces);
  let cell = float_of_string Sys.argv.(2) in
  let f = Sculpt.sparse_of_tris (tris_of m) ~cell in
  lap "sparse_of_tris";
  Sculpt.sparse_brush f (Sculpt.Add 0.08)
    ~centre:(0.0345,-0.095,0.282) ~radius:0.006 ~strength:0.5;
  lap "dab1";
  let m1 = weld_extract f cell in
  lap "extract+weld";
  let r1 = Mesh.report m1 in
  Printf.printf "dab1 genus %d wt %b vol %.6f faces %d boundary %d nonman %d shells %d\n%!"
    r1.Mesh.genus r1.Mesh.watertight r1.Mesh.volume
    (List.length m1.Mesh.faces) r1.Mesh.boundary
    r1.Mesh.nonmanifold r1.Mesh.shells;
  (* 19 more dabs incremental on copies like cache path *)
  let cur = ref f in
  for i = 1 to 19 do
    let f' = Sculpt.sparse_copy !cur in
    let x = 0.03 +. 0.002 *. float_of_int i in
    Sculpt.sparse_brush f' (Sculpt.Add 0.08)
      ~centre:(x,-0.095,0.282) ~radius:0.006 ~strength:0.5;
    let mm = weld_extract f' cell in
    ignore mm;
    cur := f'
  done;
  lap "20 dabs total"
