(* Standalone CLI mirroring bob: eval/render/spec/version/inspect/
   convert. Option parsing, batch planning and JSON shape come
   from Cli (src/cli.ml, copied from upstream cli.rt); inspect and
   convert read through Read and write through Export. *)

let usage_text =
  "bob: 3D modeling and path tracing from a script; `bob spec` gives the language.\n\
   bob eval [--json|--full] [--strict|--no-strict] [--out f.TYPE]... [--draw f.svg] [--format TYPE] [--render f.png|.gif|.y4m] [--fast] [--wire[=wire|overlay|solid]|--overlay|--xray] [--wire-step N] [--res 140|240|360|480|640|720|1080|1280] [--preview] [--scene] [--merge] [--spp N] [--size WxH] [--frames N] [--fps F] [--set name=value]... [script|-]\n\
   bob eval [options] [--out-dir DIR] [--ext TYPE|png]... [--variant \"a=1;b=2\"]... a.pipe b.pipe ...   bob render --out f.png|.gif|.y4m [options] script   bob inspect [--json] FILE   bob convert IN OUT... [--from U] [--to U]   bob spec [topic]   bob version   TYPE: glb|stl|obj|3mf|step|usdz|usda|ply|off|amf|dae|x3d|wrl|svg\n"

let stdin_cache = ref None

let read_all path =
  if path = "-" then begin
    match !stdin_cache with
    | Some s -> s
    | None ->
        let buf = Buffer.create 4096 in
        (try while true do Buffer.add_string buf (read_line ());
             Buffer.add_char buf '\n' done with End_of_file -> ());
        let s = Buffer.contents buf in
        stdin_cache := Some s;
        s
  end else begin
    let ic = open_in_bin path in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic; s
  end

let write_all path data =
  let oc = open_out_bin path in
  output_string oc data;
  close_out oc

let ext_of path =
  try
    let d = String.rindex path '.' in
    String.lowercase_ascii
      (String.sub path (d + 1) (String.length path - d - 1))
  with Not_found -> ""

let now_ms () = Unix.gettimeofday () *. 1000.

(* upstream tools/fbx fbx_cli.rt: --shape settings are stripped
   before Cli parses, --format fbx becomes --format glb there
   and every output of the run is FBX instead *)
let fbx_shapes = ref []
let fbx_format = ref false

let ends_with_ci s suffix =
  let n = String.length suffix in
  String.length s >= n
  && String.lowercase_ascii (String.sub s (String.length s - n) n)
     = suffix

(* Reading a missing script/file, upstream wording. *)
let reading_error path e =
  let msg =
    match e with
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
        "No such file or directory (os error 2)"
    | Unix.Unix_error (err, _, _) -> Unix.error_message err
    | Sys_error m ->
        if String.length m >= 18
           && (let i = ref 0 in
               while !i + 18 <= String.length m
                     && String.sub m !i 18
                        <> "No such file or di" do incr i done;
               !i + 18 <= String.length m)
        then "No such file or directory (os error 2)" else m
    | _ -> Printexc.to_string e in
  "reading " ^ path ^ ": " ^ msg

(* --set name=value (several, ';' separated): replace the first
   top-level assignment; an unknown name is an error, upstream
   wording. *)
let apply_sets src sets =
  let split_sets s =
    let parts = ref [] and cur = Buffer.create 32 in
    let quote = ref '\000' in
    String.iter (fun c ->
      if !quote <> '\000' then begin
        Buffer.add_char cur c;
        if c = !quote then quote := '\000'
      end else if c = '"' || c = '\'' then begin
        quote := c; Buffer.add_char cur c
      end else if c = ';' then begin
        parts := Buffer.contents cur :: !parts;
        Buffer.clear cur
      end else Buffer.add_char cur c) s;
    parts := Buffer.contents cur :: !parts;
    List.rev !parts
    |> List.map String.trim
    |> List.filter (fun s -> s <> "") in
  let one src kv =
    match String.index_opt kv '=' with
    | None -> Error ("--set " ^ kv ^ ": expected name=value")
    | Some i ->
        let name = String.trim (String.sub kv 0 i) in
        let value =
          String.sub kv (i + 1) (String.length kv - i - 1) in
        let balanced =
          let depth = ref 0 and quote = ref '\000' in
          String.iter (fun c ->
            if !quote <> '\000' then begin
              if c = !quote then quote := '\000'
            end else if c = '"' || c = '\'' then quote := c
            else if c = '(' || c = '[' || c = '{' then incr depth
            else if c = ')' || c = ']' || c = '}' then decr depth)
            value;
          !depth = 0 && !quote = '\000'
          && String.trim value <> "" in
        if not balanced then
          Error ("--set " ^ kv ^ ": bad value")
        else
        let lines = String.split_on_char '\n' src in
        let done_ = ref false in
        let lines = List.map (fun l ->
          let t = String.trim l in
          if not !done_ && String.length t > String.length name
             && String.sub t 0 (String.length name) = name
             && (let rest = String.trim (String.sub t
                   (String.length name)
                   (String.length t - String.length name)) in
                 String.length rest > 0 && rest.[0] = '='
                 && (String.length rest < 2 || rest.[1] <> '='))
          then (done_ := true; name ^ " = " ^ value)
          else l) lines in
        if !done_ then Ok (String.concat "\n" lines)
        else Error ("--set " ^ name
                    ^ ": the script has no top-level `" ^ name
                    ^ " = ...`") in
  List.fold_left (fun acc kv ->
    match acc with
    | Error _ as e -> e
    | Ok src ->
        List.fold_left (fun acc kv ->
          match acc with
          | Error _ as e -> e
          | Ok src -> one src kv)
          (Ok src) (split_sets kv))
    (Ok src) sets

(* Capture what print(...) writes to stderr during an eval, so it
   can land in the JSON "log" (and be replayed in text mode). *)
let capture_stderr f =
  flush stderr;
  let (rd, wr) = Unix.pipe () in
  let saved = Unix.dup Unix.stderr in
  Unix.dup2 wr Unix.stderr;
  Unix.close wr;
  let result =
    try Ok (f ()) with e -> Error e in
  flush stderr;
  Unix.dup2 saved Unix.stderr;
  Unix.close saved;
  Unix.set_nonblock rd;
  let buf = Buffer.create 256 in
  let chunk = Bytes.create 4096 in
  (try
     while true do
       let n = Unix.read rd chunk 0 4096 in
       if n = 0 then raise Exit;
       Buffer.add_subbytes buf chunk 0 n
     done
   with Exit | Unix.Unix_error (Unix.EAGAIN, _, _) -> ());
  Unix.close rd;
  (result, Buffer.contents buf)

let log_lines captured =
  match String.split_on_char '\n' captured with
  | [] -> []
  | lines ->
      let lines =
        if List.hd (List.rev lines) = ""
        then List.rev (List.tl (List.rev lines)) else lines in
      lines

(* Structured parts from the scene after an eval: exact mesh
   report where a mesh exists, report-line numbers otherwise. *)
let scene_parts report =
  let from_report = Cli.parts_of_report report in
  let report_by_name = Hashtbl.create 64 in
  let () = List.iter (fun (q : Cli.part) ->
    if not (Hashtbl.mem report_by_name q.Cli.name) then
      Hashtbl.replace report_by_name q.Cli.name q) from_report in
  Blender_common.scene.Blender_common.parts
  |> List.filter (fun (name, _) ->
       not (String.length name > 0 && name.[0] = '_'))
  |> List.map (fun (name, (p : Blender_common.part)) ->
       match p.Blender_common.mesh with
       | Some m ->
           let r = Mesh.report m in
           let (lo, hi) = Mesh.bbox m in
           { Cli.name;
             faces = r.Mesh.faces;
             (* upstream report(): an empty mesh is watertight *)
             watertight = r.Mesh.watertight || r.Mesh.faces = 0;
             components = r.Mesh.shells;
             genus = r.Mesh.genus;
             volume = r.Mesh.volume;
             bbox_min = (lo.Math.x, lo.Math.y, lo.Math.z);
             bbox_max = (hi.Math.x, hi.Math.y, hi.Math.z);
             verts = r.Mesh.verts;
             tris = r.Mesh.tris;
             surface_area = r.Mesh.area;
             material = p.Blender_common.mat_name;
             boundary_edges = r.Mesh.boundary;
             non_manifold_edges = r.Mesh.nonmanifold;
             open_at = (if r.Mesh.watertight then None
                        else Blender_common.open_at_of m) }
       | None ->
           match Hashtbl.find_opt report_by_name name with
           | Some q -> q
           | None ->
               { Cli.name; faces = 0; watertight = false;
                 components = 1; genus = 0; volume = 0.;
                 bbox_min = (0., 0., 0.); bbox_max = (0., 0., 0.);
                 verts = 0; tris = 0; surface_area = 0.;
                 material = "default"; boundary_edges = 0;
                 non_manifold_edges = 0; open_at = None })

let visible_scene_parts () =
  Blender_common.scene.Blender_common.parts
  |> List.filter (fun (name, _) ->
       not (String.length name > 0 && name.[0] = '_'))

(* Write named meshes through Export, by format. *)
let export_data fmt named =
  let meshes = List.map snd named in
  match fmt with
  | "stl" -> Export.stl meshes
  | "obj" -> Export.obj named
  | "ply" -> Export.ply named
  | "off" -> Export.off named
  | "amf" -> Export.amf named
  | "dae" -> Export.dae named
  | "x3d" -> Export.x3d named
  | "wrl" -> Export.wrl named
  | "usda" -> Export.usda named
  | "usdz" -> Export.usdz named
  | "svg" -> Export.svg named
  | "step" | "stp" -> Export.step named
  | "3mf" -> Export.mf3 named
  | "glb" | "gltf" -> Export.glb_simple named
  | _ -> raise (Failure ("unsupported output format: " ^ fmt))

let fmt_num x = Cli.g x false

let part_checks (p : Cli.part) =
  Printf.sprintf ": F=%d WT=%s%s%s%s vol=%s bbox="
    p.Cli.faces
    (if p.Cli.watertight then "ok" else "NO")
    (if p.Cli.components <> 1
     then Printf.sprintf " pieces=%d" p.Cli.components else "")
    (if p.Cli.genus <> 0
     then Printf.sprintf " g=%d" p.Cli.genus else "")
    (if not p.Cli.watertight then
       let (ox, oy, oz) = match p.Cli.open_at with
         | Some v -> v | None -> (0., 0., 0.) in
       Printf.sprintf " NM=%d B=%d open_at=[%s,%s,%s]"
         p.Cli.non_manifold_edges p.Cli.boundary_edges
         (fmt_num ox) (fmt_num oy) (fmt_num oz)
     else "")
    (fmt_num p.Cli.volume)
let bbox_str (x0, y0, z0) (x1, y1, z1) =
  Printf.sprintf "[%s,%s,%s]..[%s,%s,%s]"
    (fmt_num x0) (fmt_num y0) (fmt_num z0)
    (fmt_num x1) (fmt_num y1) (fmt_num z1)
let part_line (p : Cli.part) =
  Printf.sprintf "- %s%s%s\n" p.Cli.name (part_checks p)
    (bbox_str p.Cli.bbox_min p.Cli.bbox_max)
(* upstream say_parts: a run of 3+ numbered parts with the same
   checks is one line, name_0..N, union bbox, sizes vary noted *)
let say_parts parts =
  let num_of name =
    let n = String.length name in
    let k = ref n in
    while !k > 0 && name.[!k - 1] >= '0' && name.[!k - 1] <= '9' do
      decr k
    done;
    if !k > 1 && !k < n && name.[!k - 1] = '_' then
      (try Some (!k, int_of_string (String.sub name !k (n - !k)))
       with _ -> None)
    else None in
  let arr = Array.of_list parts in
  (* part_checks is a Printf.sprintf per part; the grouping
     scan below re-asked it for every following part
     (O(n^2) sprintf on inst-heavy scenes).  Compute once. *)
  let checks_arr = Array.map part_checks arr in
  let out = Buffer.create 256 in
  let i = ref 0 in
  while !i < Array.length arr do
    let a = arr.(!i) in
    let grouped = ref false in
    (match num_of a.Cli.name with
     | Some (k, first) ->
         let checks = checks_arr.(!i) in
         let n = ref 1 and vary = ref "" in
         let (ax0, ay0, az0) = a.Cli.bbox_min
         and (ax1, ay1, az1) = a.Cli.bbox_max in
         let lo = ref a.Cli.bbox_min and hi = ref a.Cli.bbox_max in
         while !i + !n < Array.length arr
               && (let b = arr.(!i + !n) in
                   num_of b.Cli.name = Some (k, first + !n)
                   && String.sub b.Cli.name 0 k
                      = String.sub a.Cli.name 0 k
                   && checks_arr.(!i + !n) = checks) do
           let b = arr.(!i + !n) in
           let (bx0, by0, bz0) = b.Cli.bbox_min
           and (bx1, by1, bz1) = b.Cli.bbox_max in
           let dx = (bx1 -. bx0) -. (ax1 -. ax0)
           and dy = (by1 -. by0) -. (ay1 -. ay0)
           and dz = (bz1 -. bz0) -. (az1 -. az0) in
           let len (x, y, z) = sqrt (x*.x +. y*.y +. z*.z) in
           if sqrt (dx*.dx +. dy*.dy +. dz*.dz)
              > 1e-6 *. (len b.Cli.bbox_min +. len b.Cli.bbox_max)
           then vary := " sizes vary";
           let (lx, ly, lz) = !lo and (hx, hy, hz) = !hi in
           lo := (min lx bx0, min ly by0, min lz bz0);
           hi := (max hx bx1, max hy by1, max hz bz1);
           incr n
         done;
         if !n >= 3 then begin
           Buffer.add_string out
             (Printf.sprintf "- %s..%d%s%s%s\n" a.Cli.name
                (first + !n - 1) checks (bbox_str !lo !hi) !vary);
           i := !i + !n;
           grouped := true
         end
     | None -> ());
    if not !grouped then begin
      Buffer.add_string out
        (Printf.sprintf "- %s%s%s\n" a.Cli.name checks_arr.(!i)
           (bbox_str a.Cli.bbox_min a.Cli.bbox_max));
      incr i
    end
  done;
  Buffer.contents out

let fail_line o tag t0 msg =
  if o.Cli.json then
    print_string (Cli.error_json ~tag ~full:o.Cli.full
                    ~elapsed_ms:(now_ms () -. t0) msg)
  else begin
    (* stderr channel is unreliable after capture_stderr dup2 *)
    let line = "error: " ^ msg ^ "\n" in
    ignore (Unix.write Unix.stderr
              (Bytes.of_string line) 0 (String.length line))
  end;
  false


(* render_stats threads truth: blender_common still prints
   threads=1; Render.render forks row workers and records the
   real count. Rewrite only that token, only when >1 (legacy
   serial path leaves the count reset to 1). *)
let fix_threads stats =
  let n = Render.last_thread_count () in
  if n <= 1 then stats
  else
    let needle = "threads=1 " in
    let ln = String.length needle and ls = String.length stats in
    let rec find i =
      if i + ln > ls then None
      else if String.sub stats i ln = needle then Some i
      else find (i + 1) in
    match find 0 with
    | None -> stats
    | Some i ->
      String.sub stats 0 i
      ^ Printf.sprintf "threads=%d " n
      ^ String.sub stats (i + ln) (ls - i - ln)

(* Files earlier batch jobs wrote: a later job may not
   overwrite them, by any name (hard links included). *)
let batch_written : (string * (int * int) option) list ref = ref []
let file_id path =
  try let st = Unix.stat path in
      Some (st.Unix.st_dev, st.Unix.st_ino)
  with _ -> None
let register_written files =
  List.iter (fun f ->
    batch_written := (f, file_id f) :: !batch_written) files
let batch_collision planned =
  List.find_opt (fun f ->
    let id = file_id f in
    List.exists (fun (g, gid) ->
      g = f || (id <> None && id = gid)) !batch_written) planned

(* One eval job (single or one batch line). *)
let run_job (o : Cli.opts) (job : Cli.job) =
  let t0 = now_ms () in
  let tag = job.Cli.tag in
  match (try Ok (read_all job.Cli.script)
         with e -> Error (reading_error job.Cli.script e)) with
  | Error msg -> fail_line o tag t0 msg
  | Ok src0 ->
  let sets = o.Cli.sets
    @ (match job.Cli.variant with Some v -> [v] | None -> []) in
  match apply_sets src0 sets with
  | Error msg -> fail_line o tag t0 msg
  | Ok src ->
  (* CLI render settings win over the script's own render(). *)
  let render_args = ref [] in
  (* --preview is applied after eval (upstream cli.rt
     eval_at), not as an appended render(): --size wins,
     else the script size scales to 400 wide at its aspect
     and spp is capped at 8. *)
  if o.Cli.fast then
    render_args := "fast=true" :: !render_args;
  if o.Cli.wire <> "" then
    render_args := Printf.sprintf "wire=\"%s\",hidden=%s,wire_step=%d"
      o.Cli.wire (if o.Cli.wire_hidden then "true" else "false")
      o.Cli.wire_step :: !render_args;
  if o.Cli.res > 0 then
    render_args := Printf.sprintf "res=%d" o.Cli.res :: !render_args;
  if o.Cli.spp > 0 then
    render_args := Printf.sprintf "spp=%d" o.Cli.spp :: !render_args;
  if o.Cli.size <> (0, 0) then
    render_args := Printf.sprintf "size=(%d,%d)"
                     (fst o.Cli.size) (snd o.Cli.size) :: !render_args;
  if o.Cli.frames > 0 then
    render_args := Printf.sprintf "frames=%d" o.Cli.frames
                   :: !render_args;
  if o.Cli.fps > 0 then
    render_args := Printf.sprintf "fps=%d" o.Cli.fps :: !render_args;
  let src =
    if !render_args = [] then src
    else src ^ "\nrender("
         ^ String.concat "," (List.rev !render_args) ^ ")\n" in
  (* upstream eval_with order: eval, --out files, then the
     film. With no --out the film rides the first eval; with
     --out it runs after the exports, so an export error
     writes no picture and a render error (empty scene) still
     leaves the exported file. Frame progress (write_frame:
     n>1, not quiet, not JSON) prints as frames land, and the
     written list grows in upstream order. *)
  let written = ref [] in
  (* A batch job that would overwrite an earlier job's file
     fails before writing anything. Frame files need the
     frame count, learned from a dry eval when a PNG is
     among the outputs. *)
  let collision =
    if job.Cli.tag = "" then None
    else begin
      let frames =
        if List.exists (fun r -> ends_with_ci r ".png")
             job.Cli.renders then begin
          let (res, _) = capture_stderr (fun () ->
            Blender_common.eval_script
              ~cli_preview:o.Cli.preview ~cli_size:o.Cli.size
              ~cli_spp:o.Cli.spp
              ~cli_frames:o.Cli.frames ~cli_fps:o.Cli.fps
              ~scene_all:o.Cli.scene ~strict:o.Cli.strict src) in
          match res with
          | Ok _ -> Blender_common.scene.Blender_common.frames
          | Error _ -> 1
        end else 1 in
      let planned = job.Cli.outs @ List.concat_map (fun r ->
        if ends_with_ci r ".png" && frames > 1 then
          List.init frames (fun k ->
            let dot = String.rindex r '.' in
            Printf.sprintf "%s_%04d%s"
              (String.sub r 0 dot) k
              (String.sub r dot (String.length r - dot)))
        else [r]) job.Cli.renders in
      batch_collision planned
    end in
  match collision with
  | Some f ->
      fail_line o tag t0
        ("batch already wrote " ^ f
         ^ ": a later script cannot overwrite it")
  | None ->
  let on_frame k n files =
    written := !written @ files;
    if n > 1 && not o.Cli.quiet && not o.Cli.json then
      Printf.printf "frame %d/%d\n%!" (k + 1) n in
  let first_renders =
    if job.Cli.outs = [] then job.Cli.renders else [] in
  Render.reset_thread_count ();
  let (result, captured) = capture_stderr (fun () ->
    Blender_common.eval_script ~render_tos:first_renders
      ~cli_preview:o.Cli.preview ~cli_size:o.Cli.size
      ~cli_spp:o.Cli.spp
      ~cli_frames:o.Cli.frames ~cli_fps:o.Cli.fps
      ~scene_all:o.Cli.scene ~strict:o.Cli.strict ~on_frame src) in
  match result with
  | Error e ->
      let msg = match e with
        | Failure m -> m | _ -> Printexc.to_string e in
      if captured <> "" && not o.Cli.json then
        output_string stderr captured;
      register_written !written;
      fail_line o tag t0 msg
  | Ok (report, _) ->
  (* BOB_TIMING diagnostics from the C kernels land in the
     captured stderr; replay them in text mode when asked *)
  if captured <> "" && Sys.getenv_opt "BOB_TIMING" <> None
     && not o.Cli.json then begin
    output_string stderr captured; flush stderr
  end;
  (* scene_parts runs Mesh.report/bbox/open_at per part; in
     quiet non-JSON mode nothing below reads [parts] (no part
     lines, no count), so skip the report pass entirely --
     this is the -q --out f.glb path.  No observable change:
     report only fills caches the export recomputes. *)
  let parts =
    if o.Cli.json || not o.Cli.quiet then scene_parts report
    else [] in
  let visible = visible_scene_parts () in
  let sc0 = Blender_common.scene in
  let scene_warn0 = sc0.Blender_common.warn in
  let scene_log0 = sc0.Blender_common.log in
  let used0 = sc0.Blender_common.used in
  let last0 = sc0.Blender_common.last in
  let used_set = Hashtbl.create 64 in
  List.iter (fun u -> Hashtbl.replace used_set u ()) used0;
  let shown0 name = not (Hashtbl.mem used_set name) in
  let warnings = ref [] in
  (* truth captured from the first eval, before exports or the
     film rerun the script and mutate the scene: script lights
     only (studio rig not counted), and the render_stats line
     the renderer itself produced *)
  let script_lights =
    List.length Blender_common.scene.Blender_common.rlights in
  let render_note = ref
    (if first_renders <> [] then fix_threads
       Blender_common.scene.Blender_common.render_stats
     else "") in
  let ok = ref true in
  (* upstream chosen: --scene all; else shown bound parts
     together; else the last part set. left_out warns of shown
     parts not chosen (first 3, then ...). *)
  let bound =
    List.exists (fun (name, (p : Blender_common.part)) ->
      p.Blender_common.skin <> [] && shown0 name) visible in
  let export_named =
    if job.Cli.outs = [] then []
    else if o.Cli.scene || o.Cli.merge then visible
    else if bound then
      List.filter (fun (name, (p : Blender_common.part)) ->
        p.Blender_common.skin <> [] && shown0 name) visible
    else match last0 with
      | Some ln ->
          (match List.find_opt (fun (name, _) -> name = ln) visible with
           | Some x -> [x] | None -> [])
      | None -> [] in
  if not o.Cli.scene && not o.Cli.merge && job.Cli.outs <> [] then begin
    let export_set = Hashtbl.create 64 in
    List.iter (fun (name, _) ->
      Hashtbl.replace export_set name ()) export_named;
    let left = List.filter (fun (name, _) ->
      shown0 name
      && not (Hashtbl.mem export_set name)) visible in
    if left <> [] then begin
      let names = List.map fst left in
      let shown_names =
        if List.length names <= 3 then names
        else [List.nth names 0; List.nth names 1; List.nth names 2;
              "..."] in
      warnings := [Printf.sprintf
        "--out left out %s: add --scene to write all parts"
        (String.concat " " shown_names)]
    end
  end;
  (* upstream cli.rt coats(): fur(export=N>0) chosen parts
     gain strand tube parts after them, once, for every
     output; the log lines join the scene log *)
  let export_chosen = export_named in
  let (export_named, coat_logs) =
    if job.Cli.outs = [] then (export_named, [])
    else Blender_common.coats export_named in
  (* --out goes through the same writers as blender_common:
     Export (stl/obj/glb, material colour and UVs kept) and
     Files.write (3mf/step/ply/off/amf/dae/x3d/wrl/usda/usdz/
     svg templates with unit scaling and solid checks).
     export_mesh reads scene.parts, so narrow it to the parts
     --out/--scene selected, then restore the scene whole:
     the animated-GLB writer reruns the script and resets it. *)
  let scene0 = Blender_common.scene in
  let saved_parts = scene0.Blender_common.parts in
  let saved_unit = scene0.Blender_common.unit in
  let saved_clips = scene0.Blender_common.clips in
  let saved_frames = scene0.Blender_common.frames in
  let saved_fps = scene0.Blender_common.fps in
  let saved_groups = scene0.Blender_common.groups in
  let saved_placements = scene0.Blender_common.placements in
  let saved_glb_groups = scene0.Blender_common.glb_groups in
  let restore_scene () =
    scene0.Blender_common.parts <- saved_parts;
    scene0.Blender_common.placements <- saved_placements;
    scene0.Blender_common.glb_groups <- saved_glb_groups;
    scene0.Blender_common.unit <- saved_unit;
    scene0.Blender_common.clips <- saved_clips;
    scene0.Blender_common.frames <- saved_frames;
    scene0.Blender_common.fps <- saved_fps;
    scene0.Blender_common.groups <- saved_groups in
  let export_one out fmt =
    if fmt <> "fbx"
       && not (List.mem fmt (String.split_on_char ' ' Cli.writes))
    then failwith ("unsupported output format: " ^ out);
    restore_scene ();
    scene0.Blender_common.parts <- export_named;
    (* placements follow their part into the narrowed scene *)
    scene0.Blender_common.placements <- List.map (fun (n, _) ->
      let rec find i = function
        | [] -> None
        | (m, _) :: _ when m = n ->
            (match List.nth_opt saved_placements i with
             | Some pl -> pl | None -> None)
        | _ :: rest -> find (i + 1) rest in
      find 0 saved_parts) export_named;
    (try
       (* upstream cli.rt: every GLB goes through animated(),
          so camera/light/group nodes and empty-scene shape
          come from the one writer *)
       if fmt = "fbx"
       then ignore (Blender_common.export_fbx_anim out src
                      !fbx_shapes
                      (fun src setting -> apply_sets src [setting])
                      (List.exists
                         (fun o -> ends_with_ci o ".glb")
                         job.Cli.outs))
       else if fmt = "glb" && o.Cli.merge
       then begin
         let w = ref "" in
         ignore (Blender_common.export_glb_anim ~merge:true
                   ~merge_warn:w out src);
         if !w <> "" then warnings := !warnings @ [!w]
       end
       else if fmt = "glb"
       then ignore (Blender_common.export_glb_anim out src)
       else ignore (Blender_common.export_mesh out fmt)
     with e -> restore_scene (); raise e);
    restore_scene () in
  (* upstream io_failed: writing PATH: ERROR (os error N) *)
  let writing_msg out m =
    let pre = out ^ ": " in
    let lp = String.length pre in
    if String.length m > lp && String.sub m 0 lp = pre then
      let rest = String.sub m lp (String.length m - lp) in
      "writing " ^ out ^ ": " ^ rest
      ^ (match rest with
         | "No such file or directory" -> " (os error 2)"
         | "Permission denied" -> " (os error 13)"
         | "Is a directory" -> " (os error 21)"
         | "Not a directory" -> " (os error 20)"
         | "No space left on device" -> " (os error 28)"
         | _ -> "")
    else m in
  List.iter (fun out ->
    if !ok then begin
      let fmt = if !fbx_format then "fbx"
                else if o.Cli.format <> "" then o.Cli.format
                else ext_of out in
      try
        export_one out fmt;
        written := !written @ [out]
      with e ->
        let msg = match e with
          | Failure m -> writing_msg out m
          | Sys_error m -> writing_msg out m
          | _ -> Printexc.to_string e in
        ok := fail_line o tag t0 msg
    end) job.Cli.outs;
  if !ok && job.Cli.outs <> [] && job.Cli.renders <> [] then begin
    Render.reset_thread_count ();
    let (res, captured2) = capture_stderr (fun () ->
      Blender_common.eval_script ~render_tos:job.Cli.renders
        ~cli_preview:o.Cli.preview ~cli_size:o.Cli.size
        ~cli_spp:o.Cli.spp
        ~cli_frames:o.Cli.frames ~cli_fps:o.Cli.fps
        ~scene_all:o.Cli.scene ~strict:o.Cli.strict ~on_frame src) in
    match res with
    | Ok _ ->
        if captured2 <> "" && Sys.getenv_opt "BOB_TIMING" <> None
           && not o.Cli.json then begin
          output_string stderr captured2; flush stderr
        end;
        render_note := fix_threads
          Blender_common.scene.Blender_common.render_stats
    | Error e ->
        let msg = match e with
          | Failure m -> m | _ -> Printexc.to_string e in
        ok := fail_line o tag t0 msg
  end;
  register_written !written;
  if not !ok then false
  else begin
    let elapsed = now_ms () -. t0 in
    (* upstream order: scene warnings (incl. left_out appended
       after export), post warnings unless quiet, clearcoat/fur;
       log on stdout after the part lines; quiet = warnings
       only. Exports/renders above rerun the script and reset
       the scene, so post_warnings reads the restored scene
       with frame-0 used/last put back. *)
    restore_scene ();
    sc0.Blender_common.used <- used0;
    sc0.Blender_common.last <- last0;
    let warn_set = Hashtbl.create 64 in
    List.iter (fun w -> Hashtbl.replace warn_set w ()) scene_warn0;
    let extra_warn =
      List.filter (fun w -> not (Hashtbl.mem warn_set w))
        sc0.Blender_common.warn in
    let log_set = Hashtbl.create 64 in
    List.iter (fun l -> Hashtbl.replace log_set l ()) scene_log0;
    let scene_log0 = scene_log0
      @ List.filter (fun l -> not (Hashtbl.mem log_set l))
          sc0.Blender_common.log
      @ coat_logs in
    let warns =
      let base = scene_warn0 @ extra_warn @ !warnings in
      let base = if o.Cli.quiet then base
                 else base @ Blender_common.post_warnings () in
      let base =
        if List.exists (fun out ->
             let lo = String.lowercase_ascii out in
             String.length lo >= 4
             && String.sub lo (String.length lo - 4) 4 = ".glb")
             job.Cli.outs
           && (List.exists (fun (_, (p : Blender_common.part)) ->
                List.nth_opt p.Blender_common.tex_paths 3
                |> (function Some (Some _) -> true | _ -> false))
                visible
               || (List.nth_opt sc0.Blender_common.ground_tex_paths 3
                   |> (function Some (Some _) -> true
                                | _ -> false))
               || (List.nth_opt
                     sc0.Blender_common.ground_part
                       .Blender_common.tex_paths 3
                   |> (function Some (Some _) -> true
                                | _ -> false)))
        then base @ ["GLB export omits clearcoat_tex"] else base in
      if job.Cli.outs <> []
         && List.exists (fun (_, (p : Blender_common.part)) ->
              match p.Blender_common.fur with
              | Some f -> f.Blender_common.fur_num.(7) <= 0.
              | None -> false) export_chosen
      then base @ ["fur() shows in renders only: the file has the part without its strands. fur(export=true) puts them in"]
      else base in
    if o.Cli.json && not o.Cli.quiet then begin
      let json = Cli.ok_json ~tag ~full:o.Cli.full
        ~elapsed_ms:elapsed ~eval_ms:elapsed ~parts ~lights:script_lights
        ~warnings:warns ~log:scene_log0
        ~written:!written ~render:!render_note in
      (* upstream cli.rt: --visibility adds its object after
         warnings/log/written, before render; quiet returns
         before the JSON altogether *)
      let json =
        if not o.Cli.visibility then json
        else begin
          let (vw, vh, vparts) = Blender_common.visibility () in
          let vis = Printf.sprintf
            ",\"visibility\":{\"width\":%d,\"height\":%d,\"parts\":{%s}}"
            vw vh
            (String.concat ","
               (List.map (fun (name, pixels, bbox) ->
                  Printf.sprintf
                    "%s:{\"visible_pixels\":%d,\"visible_bbox_px\":%s}"
                    (Cli.quoted name) pixels
                    (match bbox with
                     | Some (l, t, r, b) ->
                         Printf.sprintf "[%d,%d,%d,%d]" l t r b
                     | None -> "null")) vparts)) in
          let needle = ",\"render\":\"" in
          let ln = String.length needle
          and ls = String.length json in
          let rec find i =
            if i + ln > ls then None
            else if String.sub json i ln = needle then Some i
            else find (i + 1) in
          match find 0 with
          | Some i ->
              String.sub json 0 i ^ vis
              ^ String.sub json i (ls - i)
          | None ->
              (* json ends "}\n" *)
              String.sub json 0 (ls - 2) ^ vis ^ "}\n"
        end in
      print_string json
    end
    else if not o.Cli.quiet then begin
      List.iter (fun w -> Printf.eprintf "warning: %s\n%!" w) warns;
      Printf.printf "OK [%.2fms] parts=%d\n" elapsed
        (List.length parts);
      print_string (say_parts parts);
      List.iter print_endline scene_log0;
      if !render_note <> "" then print_endline !render_note;
      List.iter (fun f -> Printf.printf "wrote %s\n" f) !written
    end else
      List.iter (fun w -> Printf.eprintf "warning: %s\n%!" w) warns;
    flush stdout;
    true
  end

let run_eval rest =
  (* fbx_args: strip --shape, --format fbx reads as glb here *)
  let shapes = ref [] and fbx = ref false in
  let rec strip = function
    | "--shape" :: v :: r -> shapes := !shapes @ [v]; strip r
    | "--format" :: "fbx" :: r ->
        fbx := true; "--format" :: "glb" :: strip r
    | a :: r -> a :: strip r
    | [] -> [] in
  let rest = strip rest in
  fbx_shapes := !shapes;
  fbx_format := !fbx;
  (* upstream: --help/-h anywhere in eval/render prints usage
     and does not evaluate the script *)
  if List.exists (fun a -> a = "--help" || a = "-h") rest then begin
    print_string usage_text; exit 0
  end;
  let json_err =
    List.exists (fun a -> a = "--json" || a = "--full") rest in
  let cli_fail msg =
    if json_err then
      print_string (Cli.error_json ~tag:""
                      ~full:(List.mem "--full" rest)
                      ~elapsed_ms:0. msg)
    else Printf.eprintf "error: %s\n%!" msg;
    exit 1 in
  if !shapes <> [] && not !fbx
     && not (List.exists (fun a -> ends_with_ci a "fbx") rest)
  then cli_fail "--shape needs an FBX output";
  match Cli.parse_opts rest with
  | Error msg -> cli_fail msg
  | Ok o ->
      (match Cli.plan o with
       | Error msg -> cli_fail msg
       | Ok jobs ->
           let all_ok = ref true in
           List.iter (fun job ->
             if not (run_job o job) then all_ok := false) jobs;
           if not !all_ok then exit 1)

(* inspect/convert share the Read surface. *)
let loaded_parts path =
  if not (List.mem (ext_of path)
            ["stl"; "obj"; "glb"; "gltf"; "3mf"; "ply"; "off"])
  then Error (path ^ ": unsupported mesh format")
  else match (try Ok (Read.load_file path)
         with Sys_error _ as e -> Error (reading_error path e)
            | _ -> Error (path
                     ^ ": the file is empty, broken or cut short"))
       with
  | Error _ as e -> e
  | Ok loaded ->
      if loaded.Read.bad then
        Error (path ^ ": "
               ^ (if loaded.Read.why <> "" then loaded.Read.why
                  else "the file is empty, broken or cut short"))
      else if loaded.Read.parts = [] then
        if ext_of path = "obj" then
          Ok { loaded with Read.parts =
                 [ { Read.name = "part"; mesh = Mesh.empty;
                     uv = []; color = Math.v3 0.8 0.8 0.8;
                     shades = []; alpha = 1.; mat_name = "";
                     metallic = 0.; roughness = 0.5;
                     emissive = Math.zero } ] }
        else Error (path ^ ": "
               ^ (if ext_of path = "stl"
                  then "the STL file is cut short"
                  else "no parts in it"))
      else if List.mem (ext_of path) ["obj"; "stl"; "ply"; "off"]
              && List.length loaded.Read.parts > 1 then
        (* single-mesh formats inspect/convert as one part *)
        let mesh = List.fold_left (fun acc (p : Read.part) ->
          Mesh.append acc p.Read.mesh) Mesh.empty loaded.Read.parts in
        Ok { loaded with Read.parts =
               [ { (List.hd loaded.Read.parts) with
                   Read.name = "part"; mesh } ] }
      else Ok loaded

(* Loaded meshes are triangle soup; weld exact-duplicate
   vertices (and drop unused ones) before reporting, as
   upstream inspect does. *)
let weld_mesh (m : Mesh.mesh) =
  let ids = Hashtbl.create 1024 in
  let verts = ref [] in
  let remap = Array.make (Array.length m.Mesh.verts) (-1) in
  let vid i =
    if remap.(i) >= 0 then remap.(i)
    else begin
      let p = m.Mesh.verts.(i) in
      let key = (p.Math.x, p.Math.y, p.Math.z) in
      let id = match Hashtbl.find_opt ids key with
        | Some id -> id
        | None ->
            let id = Hashtbl.length ids in
            Hashtbl.replace ids key id;
            verts := p :: !verts; id in
      remap.(i) <- id; id
    end in
  let faces = List.map (List.map vid) m.Mesh.faces in
  { Mesh.verts = Array.of_list (List.rev !verts); faces }

let cli_part_of_mesh name (m0 : Mesh.mesh) =
  let m = weld_mesh m0 in
  let r = Mesh.report m in
  let (lo, hi) = Mesh.bbox m in
  { Cli.name; faces = r.Mesh.faces;
    watertight = r.Mesh.watertight;
    components = r.Mesh.shells; genus = r.Mesh.genus;
    volume = r.Mesh.volume;
    bbox_min = (lo.Math.x, lo.Math.y, lo.Math.z);
    bbox_max = (hi.Math.x, hi.Math.y, hi.Math.z);
    verts = r.Mesh.verts; tris = r.Mesh.tris;
    surface_area = r.Mesh.area; material = "default";
    boundary_edges = r.Mesh.boundary;
    non_manifold_edges = r.Mesh.nonmanifold; open_at = None }

let run_inspect rest =
  let json = ref false and paths = ref [] in
  List.iter (fun a ->
    if a = "--json" || a = "--full" then json := true
    else paths := !paths @ [a]) rest;
  let path = ref (match !paths with [p] -> p | _ -> "") in
  if List.length !paths <> 1 then begin
    if !json then
      print_string (Cli.error_json ~tag:"" ~full:false
                      ~elapsed_ms:0. "inspect needs one file")
    else Printf.eprintf "error: inspect needs one file\n%!";
    exit 1
  end;
  (* gaussian splat PLY: report the layer, never as a mesh *)
  let gauss =
    if ext_of !path = "ply" then
      match (try
               let ic = open_in_bin !path in
               let d = really_input_string ic (in_channel_length ic) in
               close_in ic; Some d
             with _ -> None) with
      | Some d when Gaussian.classify d = `Gaussian ->
          Some (Gaussian.of_ply_bytes d)
      | _ -> None
    else None in
  match gauss with
  | Some (Error msg) ->
      if !json then
        print_string (Cli.error_json ~tag:"" ~full:false
                        ~elapsed_ms:0. (!path ^ ": " ^ msg))
      else Printf.eprintf "error: %s: %s\n%!" !path msg;
      exit 1
  | Some (Ok g) ->
      let (lo, hi) = Gaussian.bbox g in
      if !json then
        Printf.printf
          "{\"ok\":true,\"gaussian\":{\"count\":%d,\"sh_degree\":%d,\
           \"bbox_min\":[%.6g,%.6g,%.6g],\"bbox_max\":[%.6g,%.6g,%.6g]}}\n"
          g.Gaussian.n g.Gaussian.sh_degree
          lo.Math.x lo.Math.y lo.Math.z hi.Math.x hi.Math.y hi.Math.z
      else
        Printf.printf "- %s: %s\n" !path (Gaussian.report g)
  | None ->
  match loaded_parts !path with
  | Error msg ->
      if !json then
        print_string (Cli.error_json ~tag:"" ~full:false
                        ~elapsed_ms:0. msg)
      else Printf.eprintf "error: %s\n%!" msg;
      exit 1
  | Ok loaded ->
      let parts = try List.map (fun (p : Read.part) ->
        let name =
          if List.length loaded.Read.parts = 1
             && List.mem (ext_of !path)
                  ["stl"; "obj"; "ply"; "off"]
          then !path else p.Read.name in
        let cp = cli_part_of_mesh name p.Read.mesh in
        if p.Read.mat_name <> ""
        then { cp with Cli.material = p.Read.mat_name }
        else cp) loaded.Read.parts
        with _ ->
          if !json then
            print_string (Cli.error_json ~tag:"" ~full:false
                            ~elapsed_ms:0.
                            (!path
                             ^ ": the file is empty, broken or cut short"))
          else Printf.eprintf
                 "error: %s: the file is empty, broken or cut short\n%!"
                 !path;
          exit 1 in
      if !json then
        print_string
          ("{\"ok\":true,\"parts\":{"
           ^ String.concat ","
               (List.map (fun p -> Cli.part_json p true) parts)
           ^ "}}\n")
      else
        List.iter (fun (p : Cli.part) ->
          let (x0, y0, z0) = p.Cli.bbox_min
          and (x1, y1, z1) = p.Cli.bbox_max in
          Printf.printf
            "- %s: V=%d F=%d WT=%s NM=%d B=%d g=%d vol=%s \
             bbox=[%.2f,%.2f,%.2f]..[%.2f,%.2f,%.2f]\n"
            p.Cli.name p.Cli.verts p.Cli.faces
            (if p.Cli.watertight then "ok" else "NO")
            p.Cli.non_manifold_edges p.Cli.boundary_edges
            p.Cli.genus (fmt_num p.Cli.volume)
            x0 y0 z0 x1 y1 z1) parts

let scale_mesh (m : Mesh.mesh) s =
  if s = 1. then m
  else { m with Mesh.verts =
           Array.map (fun p ->
             Math.v3 (p.Math.x *. s) (p.Math.y *. s)
               (p.Math.z *. s)) m.Mesh.verts }

let run_convert rest =
  (* convert IN OUT... [--from U] [--to U], plus eval options. *)
  let from = ref "" and to_ = ref "" and merge = ref false in
  let positional = ref [] in
  let rec go = function
    | [] -> ()
    | "--from" :: v :: r -> from := v; go r
    | "--to" :: v :: r -> to_ := v; go r
    | "--json" :: r -> go r
    | "--merge" :: r -> merge := true; go r
    | "--scene" :: r -> go r
    | a :: r -> positional := !positional @ [a]; go r in
  go rest;
  match !positional with
  | inp :: (_ :: _ as outs) ->
      let t0 = now_ms () in
      (match loaded_parts inp with
       | Error msg ->
           (* upstream convert prefixes the script line *)
           Printf.eprintf "error: line 1: %s\n%!" msg; exit 1
       | Ok loaded ->
           let default_from =
             if loaded.Read.unit <> "" then loaded.Read.unit
             else if ext_of inp = "glb" || ext_of inp = "gltf"
             then "m" else "mm" in
           let from_u = if !from <> "" then !from else default_from in
           let to_u =
             if !to_ <> "" then !to_
             else if !from <> "" then "m" else from_u in
           let scale =
             Export.unit_mm from_u /. Export.unit_mm to_u in
           let named_full = List.map (fun (p : Read.part) ->
             let name =
               if p.Read.name = "part"
                  && List.length loaded.Read.parts = 1
               then Cli.stem inp else p.Read.name in
             (name, scale_mesh (weld_mesh p.Read.mesh) scale, p))
             loaded.Read.parts in
           let named = List.map (fun (n, m, _) -> (n, m))
                         named_full in
           let ok = ref true in
           List.iter (fun out ->
             if !ok then begin
               let fmt = ext_of out in
               if fmt <> "fbx"
                  && not (List.mem fmt
                            (String.split_on_char ' ' Cli.writes))
               then begin
                 Printf.eprintf
                   "error: unsupported output format: %s\n%!" out;
                 ok := false
               end else
                 try
                   (* upstream convert is eval --scene of the
                      loaded file: GLB goes through the one
                      writer (twin/material dedupe included) *)
                   if fmt = "glb" || fmt = "gltf"
                      || fmt = "fbx" then begin
                     let sc = Blender_common.scene in
                     sc.Blender_common.parts <- List.map
                       (fun (name, m, (lp : Read.part)) ->
                         (name, Blender_common.{
                           default_ground_part with
                           color = (lp.Read.color.Math.x,
                                    lp.Read.color.Math.y,
                                    lp.Read.color.Math.z);
                           mat_name = (if lp.Read.mat_name <> ""
                                  then lp.Read.mat_name
                                  else "default");
                           metal = lp.Read.metallic;
                           rough = lp.Read.roughness;
                           alpha = lp.Read.alpha;
                           emissive = (lp.Read.emissive.Math.x,
                                       lp.Read.emissive.Math.y,
                                       lp.Read.emissive.Math.z);
                           mesh = Some m }))
                       named_full;
                     sc.Blender_common.unit <- to_u;
                     sc.Blender_common.placements <-
                       List.map (fun _ -> None) named_full;
                     sc.Blender_common.glb_groups <- 0;
                     sc.Blender_common.groups <- [];
                     sc.Blender_common.clips <- [];
                     sc.Blender_common.rlights <- [];
                     sc.Blender_common.cam_set <- false;
                     if fmt = "fbx" then
                       ignore (Blender_common.export_fbx_anim
                                 out "" []
                                 (fun _ _ -> Error "--shape")
                                 false)
                     else if !merge then begin
                       let w = Blender_common.export_glb_merged out in
                       if w <> "" then
                         Printf.eprintf "warning: %s\n%!" w
                     end else
                       ignore (Blender_common.export_glb_anim
                                 out "")
                   end else if fmt = "svg" then begin
                     (* upstream convert to SVG is the drawing,
                        labelled in the unit the numbers came in *)
                     let fparts = List.map (fun (name, m, (lp : Read.part)) ->
                       { Files.pname = name;
                         mesh = weld_mesh lp.Read.mesh;
                         mat = { Files.default_material with
                                 Files.mname = "default";
                                 color = lp.Read.color } })
                       named_full in
                     ignore named;
                     (match Files.write 14 fparts from_u with
                      | Ok data -> write_all out data
                      | Error why -> failwith why)
                   end else
                     let fscale =
                       if List.mem fmt ["3mf"; "step"; "stp"; "amf"]
                       then Export.unit_mm to_u
                       else if List.mem fmt
                                 ["dae"; "x3d"; "wrl"; "usda"; "usdz"]
                       then Export.unit_mm to_u /. 1000.
                       else 1. in
                     write_all out (export_data fmt
                       (List.map (fun (n, m) ->
                          (n, scale_mesh m fscale)) named))
                 with e ->
                   Printf.eprintf "error: %s\n%!"
                     (Printexc.to_string e);
                   ok := false
             end) outs;
           if not !ok then exit 1;
           let parts = List.map (fun (name, m) ->
             cli_part_of_mesh name m) named in
           Printf.printf "OK [%.2fms] parts=%d\n"
             (now_ms () -. t0) (List.length parts);
           List.iter (fun p -> print_string (part_line p)) parts;
           List.iter (fun f -> Printf.printf "wrote %s\n" f) outs)
  | _ ->
      Printf.eprintf "error: convert needs a file to read\n%!"; exit 1

(* upstream lang.rt spec_text: core for no topic, @TOPIC
   section for a topic, everything for all, else the lines
   that have it as a word of its own (or at all), with
   indented followers of a defining line after the core. *)
let spec_of_topic t =
  let s = Spec_text.text in
  if t = "all" then s
  else begin
    let find_from pat from =
      let lp = String.length pat and ls = String.length s in
      let rec go i =
        if i + lp > ls then None
        else if String.sub s i lp = pat then Some i
        else go (i + 1) in
      go (max 0 from) in
    let topic =
      if t = "" then Some 0
      else match find_from ("\n@" ^ t ^ "\n") 0 with
        | Some i -> Some (i + 1) | None -> None in
    match topic with
    | Some i ->
        let e = match find_from "\n@" (i + 1) with
          | Some j -> j | None -> String.length s in
        String.sub s i (e - i)
    | None ->
        let core = match find_from "\n@" 0 with
          | Some j -> j | None -> 0 in
        let has l pat =
          let lp = String.length pat and ll = String.length l in
          let rec go i =
            i + lp <= ll
            && (String.sub l i lp = pat || go (i + 1)) in
          lp = 0 || go 0 in
        let has_word l =
          let ll = String.length l and lt = String.length t in
          let part i =
            i >= 0 && i < ll
            && (let c = l.[i] in
                (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
                || c = '_' || (c >= '0' && c <= '9')) in
          let rec go i =
            if i + lt > ll then false
            else if String.sub l i lt <> t then go (i + 1)
            else begin
              let e = i + lt in
              let many = e < ll && l.[e] = 's'
                         && not (e + 1 < ll && l.[e+1] = '=') in
              if not (part (i - 1))
                 && not (part (e + (if many then 1 else 0)))
              then true else go (i + 1)
            end in
          lt > 0 && go 0 in
        let starts l pat =
          String.length l >= String.length pat
          && String.sub l 0 (String.length pat) = pat in
        let rec attempt = function
          | [] -> ""
          | own :: rest ->
              let buf = Buffer.create 1024 in
              let on = ref 9 and i = ref 0 in
              while !i < String.length s do
                let j = match find_from "\n" !i with
                  | Some j -> j | None -> String.length s in
                let l = String.sub s !i (j - !i) in
                let hit = not (starts l " More")
                          && (if own then has_word l
                              else has l t) in
                let pad =
                  (if String.length l > 0 && l.[0] = ' '
                   then 1 else 0)
                  + (if String.length l > 1 && l.[1] = ' '
                     then 1 else 0) in
                if pad <= !on then
                  on := (if hit && !i > core
                            && (has l (t ^ "(")
                                || starts
                                     (String.sub l pad
                                        (String.length l - pad))
                                     t)
                         then pad else 9);
                if hit || pad > !on then begin
                  Buffer.add_string buf l;
                  Buffer.add_char buf '\n'
                end;
                i := j + 1
              done;
              let out = Buffer.contents buf in
              if out <> "" then out else attempt rest in
        attempt [true; false]
  end

(* bob gate --spec ref.txt [--ref ref.ppm] [--stage S]
   [--overlay out.ppm] model.pipe
   Gated pipeline: camera/layout/sketch>=95/coarse>=95/
   detail/material.  Exit 0 pass, 2 gate fail, 1 error. *)
let run_gate args =
  let spec = ref "" and refp = ref "" and stage = ref "all"
  and overlay = ref "" and script = ref "" in
  let rec go = function
    | [] -> ()
    | "--spec" :: v :: r -> spec := v; go r
    | "--ref" :: v :: r -> refp := v; go r
    | "--stage" :: v :: r -> stage := v; go r
    | "--overlay" :: v :: r -> overlay := v; go r
    | v :: r when v <> "" && v.[0] <> '-' -> script := v; go r
    | v :: _ ->
        Printf.eprintf "error: gate: bad argument '%s'\n" v; exit 1 in
  go args;
  if !spec = "" || !script = "" then begin
    Printf.eprintf
      "usage: bob gate --spec ref.txt [--ref ref.ppm] \
       [--stage sketch|coarse|detail|material|all] \
       [--overlay out.ppm] model.pipe\n";
    exit 1
  end;
  let stage = match Gate.stage_of_string !stage with
    | Some s -> s
    | None -> Printf.eprintf "error: gate: bad --stage '%s'\n" !stage;
              exit 1 in
  let src = Blender_common.read_file_text !script in
  (try ignore (Blender_common.eval_script src)
   with Failure m ->
     Printf.eprintf "error: %s\n" m; exit 1);
  let r = Blender_common.gate_run ~spec_path:!spec
            ~ref_path:!refp ~stage in
  print_string r.Gate.report;
  (match !overlay, r.Gate.overlay with
   | "", _ -> ()
   | path, Some img ->
       let oc = open_out_bin path in
       Printf.fprintf oc "P6\n%d %d\n255\n" img.Gate.w img.Gate.h;
       output_bytes oc img.Gate.px; close_out oc;
       Printf.printf "overlay: %s (green=reference, red=model, yellow=missing)\n" path
   | _, None ->
       Printf.eprintf "gate: --overlay needs --ref\n");
  exit (if r.Gate.passed then 0 else 2)

let () =
  (* Short-lived CLI: eval is allocation-dense (per-instance
     parts, joined face lists), and the default major-GC
     space_overhead=120 spends ~15% of tree_real/GLB wall in
     collection.  600 measured tree 1.33->1.14s, GLB
     1.14->1.03s at +6MB peak RSS (323->329MB); 2400 with
     max_overhead lifted (no compaction pacing) measured a
     further tree 1.119->1.041s median, GLB neutral, RSS
     +2MB -- the live set dominates, pacing was pure cost.
     The plugin
     server keeps the default (long-running, RSS priority). *)
  let args = Array.to_list Sys.argv |> List.tl in
  (* version/help/spec pay no GC/stack setup (module init
     lazy tables likewise); eval/convert/inspect set up *)
  (match args with
   | "version" :: _ | "--version" :: _ | "-V" :: _
   | "--help" :: _ | "help" :: _ | "spec" :: _ -> ()
   | _ ->
     Gc.set { (Gc.get ()) with Gc.space_overhead = 2400;
                                Gc.max_overhead = 100000 };
     Blender_common.ensure_stack ());
  match args with
  | "version" :: _ | "--version" :: _ | "-V" :: _ ->
      print_endline "bob 1.3.3";
      print_endline "https://github.com/Bndrwe/bob"
  | "--help" :: _ | "help" :: _ | [] ->
      print_string usage_text
  | "spec" :: rest ->
      let topic = match rest with t :: _ -> t | [] -> "" in
      let out = spec_of_topic topic in
      if out = "" then begin
        Printf.eprintf "error: no spec topic '%s' (see `bob spec`)\n"
          topic;
        exit 1
      end;
      print_string out;
      if topic <> "all" then print_newline ()
  | "vector2d" :: rest ->
      let name = match rest with
        | n :: _ when String.length n > 0 && n.[0] <> '-' -> n
        | _ -> "sa_sla_intro" in
      let rec opt key = function
        | k :: v :: _ when k = key -> v
        | _ :: tl -> opt key tl
        | [] -> "" in
      let out = let v = opt "--out-dir" rest in
                if v = "" then "bench/shots" else v in
      let prefix = let v = opt "--prefix" rest in
                   if v = "" then name else v in
      let sym = match name with
        | "sa_sla_intro" | "intro" -> Vector2d.intro_scene ()
        | _ -> Printf.eprintf "error: vector2d unknown scene '%s'\n" name;
               exit 1 in
      let paths = Blender_common.vector2d_export sym
                    ~out_dir:out ~prefix in
      List.iter (fun p ->
        let size = try (Unix.stat p).Unix.st_size with _ -> 0 in
        Printf.printf "%s %d\n" p size) paths
  | "gate" :: rest -> run_gate rest
  | "eval" :: rest | "render" :: rest -> run_eval rest
  | "convert" :: rest -> run_convert rest
  | "inspect" :: rest -> run_inspect rest
  | cmd :: _ ->
      Printf.eprintf
        "error: unknown command '%s' (eval render convert inspect spec version vector2d; --help)\n" cmd;
      exit 1
