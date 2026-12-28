let t0 = Unix.gettimeofday ()
let lap s = Printf.printf "%s %.2fs\n%!" s (Unix.gettimeofday () -. t0)
let () =
  let path = Sys.argv.(1) in
  let loaded = Read.load_file path in
  lap "read";
  let m = Mesh.append_many (List.map (fun (rp:Read.part) -> rp.Read.mesh) loaded.Read.parts) in
  lap "append";
  Printf.printf "verts %d faces %d\n%!" (Array.length m.Mesh.verts) (List.length m.Mesh.faces);
  let m2 = Mesh.cleanup m in
  lap "cleanup";
  Printf.printf "verts %d faces %d\n%!" (Array.length m2.Mesh.verts) (List.length m2.Mesh.faces);
  let r = Mesh.report m2 in
  lap "report";
  Printf.printf "genus %d wt %b vol %.6f\n%!" r.Mesh.genus r.Mesh.watertight r.Mesh.volume;
  if Array.length Sys.argv > 2 then begin
    let views = Implicit.load_views Sys.argv.(2) in
    lap "views";
    let tris = Array.make (List.length m2.Mesh.faces * 9) 0. in
    List.iteri (fun i f -> match f with a::b::c::_ ->
      List.iteri (fun j idx -> let q = m2.Mesh.verts.(idx) in
        tris.(i*9+j*3) <- q.Math.x; tris.(i*9+j*3+1) <- q.Math.y; tris.(i*9+j*3+2) <- q.Math.z) [a;b;c] | _ -> ()) m2.Mesh.faces;
    lap "tris";
    let (tr, ho) = Implicit.score_tris views tris () in
    lap "score";
    Printf.printf "train %.4f holdout %.4f\n%!" tr ho;
    let lm = Implicit.load_landmarks "/tmp/ocbl_test/ocbl_test/feat_pts2.json" in
    Printf.printf "lm points %d regions %s\n%!" (List.length lm.Implicit.lm_points)
      (String.concat "," (List.map fst lm.Implicit.lm_regions));
    let met = Implicit.shade_score ~landmarks:lm
        ~heatmap:"/tmp/heat.png" ~overlay:"/tmp/overlay.png" views m2 in
    lap "shade";
    List.iter print_endline (Implicit.shade_report met);
    List.iter print_endline (Implicit.landmark_report views lm)
  end
