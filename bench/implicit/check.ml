open Math
open Implicit

(* Independent tree walk, deliberately without flattening or bounds. *)
let rec reference q = function
  | Prim p -> prim_sdf p q
  | Union ts -> List.fold_left (fun d t -> min d (reference q t)) 1e30 ts
  | Inter ts -> List.fold_left (fun d t -> max d (reference q t)) (-1e30) ts
  | Sub (a,b) -> max (reference q a) (-. reference q b)
  | Smin (_,[]) -> 1e30
  | Smin (k,t::ts) ->
      List.fold_left (fun d u -> Sculpt.smin k d (reference q u)) (reference q t) ts
  | Smax (k,a,b) -> Sculpt.smax k (reference q a) (-. reference q b)

let check t qs =
  let c = compile t in
  List.iter (fun q ->
    let got = eval_c c q and want = reference q t in
    if not (abs_float (got -. want) < 1e-12) then
      failwith (Printf.sprintf "SDF at (%g,%g,%g): %.17g vs %.17g"
                  q.x q.y q.z got want)) qs

let () =
  let ball x r = Prim (Sphere (v3 x 0. 0., r)) in
  let a = ball 0. 0.1 and b = ball 0. 0.03 and c = ball 1. 0.1 in
  let rest = List.init 27 (fun i -> ball (0.007 *. float (i mod 7)) (0.002 *. float (i+1))) in
  let mixed = Prim (Ellipsoid (zero, v3 0.3 0.02 0.01)) ::
              Prim (Box (zero, v3 0.03 0.04 0.07)) ::
              Prim (Capsule (zero, v3 0.12 0.12 0.12, 0.03)) :: rest in
  let qs = zero :: v3 0.055 0. 0. :: v3 0.6 0.02 0. ::
    List.init 401 (fun i -> let t = float i in
      v3 (0.12 *. sin t) (0.05 *. cos (t *. 2.)) (0.02 *. sin (t *. 3.))) in
  List.iter (fun t -> check t qs)
    [ Union [a;b]; Union [b;a]; Union [c; Union [Sub (a,b)]];
      Union [c; Union [b; Inter [a;b]; Smax (0.01,a,b)]];
      Smin (0.04,[Union [a;b]; c]); Smin (0.04,[c; Union [Sub (a,b)]]);
      Union rest; Smin (0.05,rest); Union mixed; Smin (0.06,mixed);
      Union (List.rev mixed); Smin (0.02, List.rev mixed) ];
  print_endline "PASS nested booleans, signed BVH bounds and ordered smooth minima"
