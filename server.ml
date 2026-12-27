(* Blender plugin server part: registers the direct tool
   [blender] — Bob-Pipe 3D modelling + render inside ococ,
   semantics referenced to Bndrwe/bob (spec in README.md).
   Actions: eval (checks report), render (eval + PNG),
   spec (language summary), help. Unimplemented Bob surface
   fails loudly, never silently simplified. *)
open Plugin_sdk

let string_prop description =
  Json.Object
    [ ("type", Json.String "string"); ("description", Json.String description) ]

let spec_text =
  "Bob-Pipe: Z up, metres, degrees, # comments.\n\
   name = shape(...) | op(...) | ...  (_name: not exported)\n\
   Shapes centred on origin: box(sx,sy,sz) cyl(r,h) sphere(r) \
   torus(R,r); all take at=(x,y,z)|[points], rot=(rx,ry,rz)\n\
   Ops: add(b,at=) cut(b,at=) intersect(b) bevel(sel,w,segs=) \
   move(x,y,z) rot(rx,ry,rz) mat(\"preset\",metallic=,roughness=)\n\
   Scene: light(\"area\",at=,look=,power=,size=) \
   camera(at,look,fov=) render(size=(w,h),spp=)\n\
   Example:\n\
   plate = box(4.0,2.0,0.4) | bevel(vertical,0.3,segs=6) \
   | cut(cyl(0.5,0.6)) | mat(\"steel\",metallic=1,roughness=0.3)\n\
   Full reference: bob spec all (170 lines); programme to \
   complete 1:1 surface in plugins/blender/README.md."

let get_string input key =
  match Json.find key input with Some (Json.String s) -> Some s | _ -> None

let read_file path =
  let ic = open_in path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic; s

let run_blender ~input ~context:_ =
  let action = Option.value (get_string input "action") ~default:"eval" in
  try
    match action with
    | "help" | "spec" -> Ok (Json.Object [ ("output", Json.String spec_text) ])
    | "eval" | "render" | "export" ->
        let script =
          match get_string input "script", get_string input "path" with
          | Some s, _ -> s
          | None, Some p -> read_file p
          | None, None -> failwith "blender: script or path required"
        in
        let render_to =
          if action = "render" then
            Some (Option.value (get_string input "out") ~default:"blender.png")
          else None
        in
        let export_to =
          if action = "export" then
            let out = Option.value (get_string input "out") ~default:"blender.stl" in
            let fmt =
              if Filename.check_suffix out ".obj" then "obj"
              else if Filename.check_suffix out ".glb" then "glb"
              else if Filename.check_suffix out ".ply" then "ply"
              else if Filename.check_suffix out ".off" then "off"
              else if Filename.check_suffix out ".amf" then "amf"
              else if Filename.check_suffix out ".dae" then "dae"
              else if Filename.check_suffix out ".x3d" then "x3d"
              else if Filename.check_suffix out ".wrl" then "wrl"
              else if Filename.check_suffix out ".usda" then "usda"
              else if Filename.check_suffix out ".svg" then "svg"
              else if Filename.check_suffix out ".3mf" then "3mf"
              else if Filename.check_suffix out ".step" then "step"
              else if Filename.check_suffix out ".stp" then "step"
              else if Filename.check_suffix out ".usdz" then "usdz"
              else "stl" in
            Some (out, fmt)
          else None
        in
        let report, png = Blender_common.eval_script ?render_to ?export_to script in
        let fields = [ ("output", Json.String report) ] in
        let fields =
          match png with
          | Some p -> ("png", Json.String p) :: fields
          | None -> fields
        in
        Ok (Json.Object fields)
    | other -> Error ("blender: unknown action " ^ other)
  with Failure msg -> Error msg
     | Sys_error msg -> Error msg

let blender_tool =
  { name = "blender";
    description =
      "3D modelling and rendering from a Bob-Pipe script (Blender-style, \
       reference semantics Bndrwe/bob). Actions: eval (per-part checks: \
       volume, bbox), render (eval + PNG file), spec, help. Input: script \
       (inline .pipe text) or path, out (PNG path for render). Shapes \
       box/cyl/sphere/torus, ops cut/add/intersect/bevel/move/rot/mat, \
       light/camera/render scene lines. Unimplemented surface errors loudly.";
    input =
      Some
        (Json.Object
           [ ("type", Json.String "object");
             ("properties",
              Json.Object
                [ ("action", string_prop "eval | render | export | spec | help");
                  ("script", string_prop "Inline Bob-Pipe script text");
                  ("path", string_prop "Path to a .pipe script file");
                  ("out", string_prop "PNG output path (render)") ]) ]);
    codemode = Some false; permission = None; run = run_blender }

let () =
  serve_server
    { (default_server ~id:"ococ.blender") with tools = [ blender_tool ] }
