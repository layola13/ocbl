(* Whiteout blend of two tangent-space normal maps (PPM P6):
   n = normalize(a.xy + b.xy, a.z * b.z). *)
let read_ppm path =
  let ic = open_in_bin path in
  let tok () =
    let rec skip () = match input_char ic with
      | '#' -> ignore (input_line ic); skip ()
      | ' '|'\n'|'\r'|'\t' -> skip () | c -> c in
    let b = Buffer.create 16 in
    let rec go c = if c=' '||c='\n'||c='\r'||c='\t' then ()
      else (Buffer.add_char b c; go (input_char ic)) in
    go (skip ()); Buffer.contents b in
  ignore (tok ());
  let w = int_of_string (tok ()) and h = int_of_string (tok ()) in
  ignore (tok ());
  let px = Bytes.create (w*h*3) in
  really_input ic px 0 (w*h*3); close_in ic; (w,h,px)
let () =
  let (w,h,a) = read_ppm Sys.argv.(1) in
  let (_,_,b) = read_ppm Sys.argv.(2) in
  let out = Bytes.create (w*h*3) in
  for i = 0 to w*h-1 do
    let g px k =
      float_of_int (Char.code (Bytes.get px (i*3+k))) /. 127.5 -. 1. in
    let nx = g a 0 +. g b 0 and ny = g a 1 +. g b 1
    and nz = g a 2 *. g b 2 in
    let l = sqrt (nx*.nx +. ny*.ny +. nz*.nz) in
    let put k v = Bytes.set out (i*3+k)
      (Char.chr (max 0 (min 255
        (int_of_float ((v/.l*.0.5+.0.5)*.255.))))) in
    put 0 nx; put 1 ny; put 2 nz
  done;
  let oc = open_out_bin Sys.argv.(3) in
  Printf.fprintf oc "P6\n%d %d\n255\n" w h;
  output_bytes oc out; close_out oc
