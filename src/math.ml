(* math.ml — counterpart of upstream bob src/math.rt (653 lines).
   Copied so far: V3 vector arithmetic used by mesh/csg. *)

type v3 = { x : float; y : float; z : float }

let v3 x y z = { x; y; z }
let zero = { x = 0.; y = 0.; z = 0. }
let add a b = { x = a.x +. b.x; y = a.y +. b.y; z = a.z +. b.z }
let sub a b = { x = a.x -. b.x; y = a.y -. b.y; z = a.z -. b.z }
let mul a s = { x = a.x *. s; y = a.y *. s; z = a.z *. s }
let neg a = { x = -.a.x; y = -.a.y; z = -.a.z }
let dot a b = a.x *. b.x +. a.y *. b.y +. a.z *. b.z
let cross a b =
  { x = a.y *. b.z -. a.z *. b.y;
    y = a.z *. b.x -. a.x *. b.z;
    z = a.x *. b.y -. a.y *. b.x }
let len2 a = dot a a
let len a = sqrt (len2 a)
(* upstream norm/norm_in: too short to have a direction -> +z *)
let norm a =
  let l = len a in
  if l > 1e-300 then mul a (1. /. l) else { x = 0.; y = 0.; z = 1. }
let lerp a b t = add a (mul (sub b a) t)
let vmin a b = { x = min a.x b.x; y = min a.y b.y; z = min a.z b.z }
let vmax a b = { x = max a.x b.x; y = max a.y b.y; z = max a.z b.z }
let pi = 4. *. atan 1.
