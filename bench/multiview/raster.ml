(* Same screen triangle at depths 2,4,4. At (2.5,2.5) screen weights
   are .5,.25,.25. Correct forward depth is 8/3, not 3. *)
open Math
let () =
  let cam = Gaussian.camera_of ~pos:zero ~look:(v3 0. 1. 0.)
      ~fov_deg:90. ~ortho_h:0. ~h:8 in
  let verts = Gaussian.raster_vertices
      [| v3 (-1.5) 2. 1.5; v3 3. 4. 3.; v3 (-3.) 4. (-3.);
         v3 (-6.) 8. 6.; v3 6. 8. 6.; v3 (-6.) 8. (-6.) |] in
  let faces = Gaussian.raster_faces [|3,4,5; 0,1,2|] in
  let ids,z = Gaussian.raster_buffers verts faces [||] cam ~w:8 ~h:8 ~bg:zero in
  let pixel = 2 * 8 + 2 in
  assert (Bytes.get_int32_ne ids (4*pixel) = 2l);
  assert (abs_float (z.(pixel) -. 8. /. 3.) < 1e-10);
  assert (Bytes.get_int32_ne ids 0 = 0l && z.(0) = 1e30);
  let rgba,_ = Gaussian.raster_buffers verts faces [|1.;0.;0.;0.;1.;0.|]
      cam ~w:8 ~h:8 ~bg:zero in
  assert (Bytes.get_uint8 rgba (4*pixel) = 0);
  assert (Bytes.get_uint8 rgba (4*pixel+1) > 0);
  assert (Bytes.get_uint8 rgba (4*pixel+3) = 255);
  print_endline "PASS visibility, perspective-correct Z, RGBA preview"

let () =
  let open Multiview in
  let cam = Gaussian.camera_of ~pos:(v3 0. (-2.) 0.) ~look:zero
      ~fov_deg:60. ~ortho_h:4. ~h:8 in
  let vs = [|v3 (-1.) 0. (-1.); v3 1. 0. (-1.);
             v3 1. 0. 1.; v3 (-1.) 0. 1.|] in
  let tris = [|0,1,2; 0,2,3|] in
  let mask = C.mask_make 6 6 in
  let d = Bytes.make 72 '\000' and normals = Bytes.make 108 '\128' in
  for y=1 to 4 do for x=1 to 4 do
    let p = y*6+x in
    C.mask_set mask x y true;
    if p <> 7 then Bytes.set_uint16_be d (2*p) 2250;
    Bytes.set_uint8 normals (3*p) 255
  done done;
  let v = {name="front"; holdout=false; align_px=0; cam; width=8; height=8; x0=1; y0=1;
           mask; edge=C.contour mask; depth=Some (d,0.001);
           normal=Some normals; landmarks=[0,5.,2.]} in
  let m = measure vs tris (Gaussian.raster_vertices vs)
      (Gaussian.raster_faces tris) v in
  assert (m.contour.iou=1. && m.contour.hausdorff_px=0.);
  assert (m.depth_n=15 && abs_float (m.depth_rmse -. 0.25) < 1e-10);
  assert (m.normal_n=16 && abs_float (m.normal_deg -. 90.) < 0.3);
  assert (m.landmark_n=1 && m.landmark_rmse=5.);
  print_endline "PASS cropped projection, depth/invalid pixels, normal angle, landmarks"
