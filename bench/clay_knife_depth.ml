open Sculpt
let () =
 List.iter (fun (w,d) ->
 let f=make ~nx:3 ~ny:3 ~nz:2501 ~origin:(-.0.0001,-.0.0001,-.0.20) ~cell:0.0001 in
 init_sdf f (fun (_,_,z)-> z);
 carve_knife f ~a:(-.0.5,0.,0.) ~b:(0.5,0.,0.) ~normal:(0.,0.,1.) ~width:w ~depth:d ();
 let k=ref 0 in while !k < 2499 && get f 1 1 !k < 0. do incr k done;
 let _,_,z=world f 1 1 !k in assert(abs_float(z+.d) < 0.00011);
 Printf.printf "knife width=%g requested=%g observed=%g\n" w d (-.z)) [0.02,0.025;0.018,0.02;0.1,0.1;0.05,0.1;0.1,0.05]
