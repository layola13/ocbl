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
