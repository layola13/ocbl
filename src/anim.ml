(* anim.ml — counterpart of upstream bob src/anim.rt (356 lines).
   Animation: easing, paths, ready-made cycles for skeletons, and
   the motion of a mesh between frames.
   Adaptations: mesh.rt's spline and export.rt's quat_of are copied
   locally. The ready-made motions of upstream anim.txt and the
   lang.rt cycle()/keys() driver are transcribed at the end:
   [motion] gives [pose, turn, foot, ...], [cycle] applies it. *)

open Math
open Rig

let clamp x lo hi = max lo (min hi x)

(* How far a change has come after the part [x] (0..1) of its time,
   by the name of its easing. *)
let shape name x =
  let x = clamp x 0. 1. in
  let y = 1. -. x in
  match name with
  | "smooth" -> Some (x *. x *. (3. -. x *. 2.))
  | "linear" -> Some x
  | "hold" -> Some (floor x)
  | "in" -> Some (x *. x)
  | "out" -> Some (1. -. y *. y)
  (* Swings past the end twice. *)
  | "spring" -> Some (1. -. y *. y *. y *. cos (x *. 14.))
  (* Falls, then three lower hops: the least of four parabolas
     (Penner's bounce). *)
  | "bounce" ->
    let b = ref 1. in
    List.iter (fun (c, h) ->
      let d = x *. 2.75 -. c in
      b := min !b (d *. d +. h))
      [ (0., 0.); (1.5, 0.75); (2.25, 0.9375); (2.625, 0.984375) ];
    Some !b
  | _ -> None

(* A turn and the shift after it: where something that rests at the
   origin and faces -y is. *)
type place = quat * v3

(* [p], which moves with something at [f]. *)
let placed (q, by) p = add (Quat.turn q p) by

(* mesh.rt spline, copied: centripetal Catmull-Rom through points,
   [n] points per span; [closed] runs back to the first point. *)
let span_at p0 p1 p2 p3 j n =
  let t1 = max (sqrt (len (sub p1 p0))) 1e-9 in
  let t2 = t1 +. max (sqrt (len (sub p2 p1))) 1e-9 in
  let t3 = t2 +. max (sqrt (len (sub p3 p2))) 1e-9 in
  let t = t1 +. (t2 -. t1) *. j /. n in
  let a1 = lerp p0 p1 (t /. t1) in
  let a2 = lerp p1 p2 ((t -. t1) /. (t2 -. t1)) in
  let a3 = lerp p2 p3 ((t -. t2) /. (t3 -. t2)) in
  let b1 = lerp a1 a2 (t /. t2) in
  let b2 = lerp a2 a3 ((t -. t1) /. (t3 -. t1)) in
  lerp b1 b2 ((t -. t1) /. (t2 -. t1))

let spline p n closed =
  let m = Array.length p in
  if m < 3 || n < 2 then Array.copy p
  else begin
    let spans = if closed then m else m - 1 in
    let out = ref [] in
    for i = 0 to spans - 1 do
      let p1 = p.(i) and p2 = p.((i + 1) mod m) in
      let p0 = if closed || i > 0 then p.((i + m - 1) mod m)
               else sub (mul p1 2.) p2 in
      let p3 = if closed || i + 2 < m then p.((i + 2) mod m)
               else sub (mul p2 2.) p1 in
      for j = 0 to n - 1 do
        out := span_at p0 p1 p2 p3 (float_of_int j) (float_of_int n) :: !out
      done
    done;
    if not closed then out := p.(m - 1) :: !out;
    Array.of_list (List.rev !out)
  end

(* A curve through points, and how far along it each point is. One
   that ends where it starts goes round. *)
type path = { p : (v3 * float) array; len : float; closed : bool }

(* None if the points are not two apart. Without points the way
   goes straight to the front. *)
let path_new points =
  if Array.length points = 0 then
    Some { p = [||]; len = 0.; closed = false }
  else begin
    let closed = Array.length points > 3
      && len (sub points.(0) points.(Array.length points - 1)) < 1e-6 in
    let c0 = if closed then Array.sub points 0 (Array.length points - 1)
             else points in
    let c = spline c0 16 closed in
    let c = if closed then Array.append c [| points.(0) |] else c in
    let p = ref [] and total = ref 0. in
    Array.iter (fun q ->
      let d = match !p with
        | [] -> 1.
        | (l, _) :: _ -> len (sub q l) in
      if d > 0. then begin
        total := (if !p = [] then 0. else !total +. d);
        p := (q, !total) :: !p
      end) c;
    let p = Array.of_list (List.rev !p) in
    if Array.length p > 1 && Float.is_finite !total
    then Some { p; len = !total; closed } else None
  end

(* The point [d] along. Past an open end the path runs straight on. *)
let path_point path d =
  let d = if path.closed then d -. floor (d /. path.len) *. path.len else d in
  let lo = ref 0 and hi = ref (Array.length path.p - 1) in
  while !hi - !lo > 1 do
    let mid = (!lo + !hi) / 2 in
    if snd path.p.(mid) <= d then lo := mid else hi := mid
  done;
  let (p, a) = path.p.(!lo) and (q, b) = path.p.(!hi) in
  lerp p q ((d -. a) /. (b -. a))

(* The direction at [d], over a hundredth of the path: degrees up
   and degrees around, from -y. *)
let path_heading path d =
  let h = path.len *. 0.005 in
  let v = norm (sub (path_point path (d +. h)) (path_point path (d -. h))) in
  (asin (clamp v.z (-1.) 1.) *. 180. /. pi,
   atan2 v.x (-.v.y) *. 180. /. pi)

(* An angle in degrees, brought to -180..180. *)
let wrapped a = a -. Float.round (a /. 360.) *. 360.

(* The place at [d], facing along the path and leaning into its
   turns as at [bank] metres a second. What stands on the path
   ([level]) does not tilt with it. *)
let path_place path d bank level =
  if Array.length path.p = 0 then (Quat.one, v3 0. (-.d) 0.)
  else begin
    let (up, turn) = path_heading path d in
    let h = path.len *. 0.02 in
    let bend = wrapped (snd (path_heading path (d +. h))
                        -. snd (path_heading path (d -. h)))
               *. pi /. 180. /. (h *. 2.) in
    let lean = atan (bank *. bank *. bend /. 9.81) *. 180. /. pi in
    let q = Quat.mul
        (Quat.euler (v3 (if level then 0. else -.up) 0. turn))
        (Quat.euler (v3 0. lean 0.)) in
    (q, path_point path d)
  end

(* The ready-made motions: how long each takes in seconds, and the
   ground it covers by the length of a leg, or the wingspan.
   Those from [once] on do not repeat. *)
let moves = [|
  ("walk", 1.1, 1.25); ("run", 0.7, 2.4); ("idle", 4.0, 0.0);
  ("flap", 0.5, 2.5); ("glide", 2.0, 5.0); ("jump", 1.3, 0.0);
  ("turn", 1.0, 0.0); ("wave", 2.0, 0.0); ("attack", 1.0, 0.0);
|]
let once = 5

(* Which motion a name like [walk] or [walk_loop] is. *)
let kind_of w =
  let found = ref None in
  Array.iteri (fun i (n, _, _) ->
    if !found = None && String.length w >= String.length n
       && String.sub w 0 (String.length n) = n
    then found := Some i) moves;
  !found

(* Moves the whole skeleton to [f]. *)
let moved r f =
  Array.iter (fun b ->
    if b.up = root then begin
      b.mv <- sub (placed f (add b.head b.mv)) b.head;
      b.q <- Quat.mul (fst f) b.q
    end) !(r.bones);
  ignore (settle r)

(* Puts foot [k] of a skeleton with 2 or 4 down at the place [f],
   as _ft in anim.txt gives it: [up] height, [tip] heel up, [yaw]
   turn, lengths by [size]. *)
let stand r k four up tip yaw size f =
  let names = [| "foot_l"; "foot_r"; "hand_l"; "hand_r" |] in
  match find r names.(k mod 4) false with
  | None -> ()
  | Some i ->
    (* The foot rolls over the heel as it lands and over the ball
       as it leaves. *)
    let b = get r i in
    let back = if tip < 0. then (b.tail.y -. b.head.y) *. 0.4
               else b.head.y -. b.tail.y in
    let s = sin (deg tip) and c = cos (deg tip) in
    let to_ = v3 b.head.x
        (b.head.y +. back *. c -. b.head.z *. s -. back)
        (back *. s +. b.head.z *. c +. up *. size) in
    let q = Quat.mul (fst f) (Quat.euler (v3 0. 0. yaw)) in
    let d = Quat.turn q (v3 0. (-1.) 0.) in
    let pole = if four then v3 infinity infinity infinity
               else Quat.turn q (v3 (b.head.x *. 0.9 /. size) (-1.) 0.) in
    ignore (reach r i (add (Quat.turn q to_) (snd f)) pole
              (v3 tip 0. (atan2 d.x (-.d.y) *. 180. /. pi)));
    (* The toes stay on the ground while the heel is up. *)
    (match find r [| "toes_l"; "toes_r"; ""; "" |].(k mod 4) false with
     | Some ti ->
       let tb = get r ti in
       tb.q <- Quat.mul tb.q (Quat.euler
         (v3 (max tip 0. *. (if up > 0. then -0.5 else -1.)) 0. 0.))
     | None -> ());
    (* reach turned the two bones above i (and toes below it) *)
    let a = (get r i).up in
    let a = if a < bone_count r then (get r a).up else i in
    ignore (settle_from r (if a < bone_count r then a else i))

(* How bones swing after the body: [hz] times a second, losing the
   part [damp] of what would just stop them, with [sag] the place
   where they come to rest. Bones to avoid are [radius] thick.
   [bend]: the bones bend less than this angle, in radians.
   [slide]: whether the bones shift rather than turn. *)
type spring = {
  hz : float; damp : float; sag : v3; radius : float;
  bend : float; slide : bool;
}

(* The end of a bone: whether it swings (1) or is one to avoid (2),
   where the pose had it, how far off that it is, its speed, and
   that of the pose. *)
type tip = {
  mutable does : int;
  mutable was : v3;
  mutable off : v3;
  mutable v : v3;
  mutable pace : v3;
}

(* The swing that the statement at [line] gives the bones of a
   skeleton in a clip, after [step] steps. *)
type swing = {
  line : int;
  clip : int;
  mutable step : int;
  b : tip array;
}

(* Moves the ends of the chosen bones and of all after them on by
   [h] seconds, to the pose [r]. With [jump] the pose is the one a
   loop starts over with, and goes on as fast as before. *)
let spring_swing sp r s h jump last =
  (* Exact for a spring whose rest moves evenly, so no stiffness
     makes it blow up. *)
  let w = sp.hz *. 2. *. pi in
  let a = sp.damp *. w in
  let wd = w *. sqrt (1. -. sp.damp *. sp.damp) in
  let e = exp (-.a *. h) and c = cos (wd *. h) and n = sin (wd *. h) in
  let avoid = ref [] in
  Array.iteri (fun o b -> if b.does = 2 then avoid := o :: !avoid) s.b;
  let avoid = List.rev !avoid in
  for i = 0 to bone_count r - 1 do
    let tip = s.b.(i) in
    let up = (get r i).up in
    let go =
      if tip.does = 1 then true
      else if up = root || s.b.(up).does <> 1 then false
      else begin tip.does <- 1; true end in
    if go then begin
      let head = posed r i 0. and to_ = posed r i 1. in
      if s.step > 0 && not jump && h > 0. then
        tip.pace <- mul (sub to_ tip.was) (1. /. h);
      (* The first step starts in the motion that is under way. *)
      let v = if s.step = 1 then zero else sub tip.v tip.pace in
      let y = sub tip.off sp.sag in
      let q = mul (add v (mul y a)) (1. /. wd) in
      let y1 = mul (add (mul y c) (mul q n)) e in
      tip.v <- add (sub (mul (sub (mul q c) (mul y n)) (e *. wd))
                      (mul y1 a)) tip.pace;
      let x = ref (add (add to_ y1) sp.sag) in
      List.iter (fun o ->
        begin
          (* Out of a capsule around the bone. *)
          let p = posed r o 0. in
          let l = sub (posed r o 1.) p in
          let near = add p (mul l (clamp (dot (sub !x p) l /. len2 l) 0. 1.)) in
          let d = sub !x near in
          if len d < sp.radius then
            x := add near (mul (norm d) sp.radius)
        end) avoid;
      if not sp.slide then
        x := add head (mul (norm (sub !x head)) (len (sub to_ head)));
      tip.was <- to_;
      tip.off <- sub !x to_;
      if not sp.slide then begin
        (* The spring goes on freely; what shows of it nears the
           limit softly. *)
        let nn = norm (sub to_ head) and d = norm (sub !x head) in
        let side = sub d (mul nn (dot d nn)) in
        let f = atan2 (len side) (dot d nn) in
        let f1 = f /. sqrt (1. +. (f /. sp.bend) *. (f /. sp.bend)) in
        x := add head (mul (add (mul nn (cos f1)) (mul (norm side) (sin f1)))
                         (len (sub to_ head)))
      end;
      aim r i !x sp.slide;
      ignore (settle_from r i)
    end
  done;
  if not last then s.step <- s.step + 1

(* How something is moved from where it rests: scaled along its
   axes, turned, then shifted. *)
type moved_rec = { mq : quat; s : v3; by : v3 }
let moved_of m p = add (Quat.turn m.mq
  (v3 (p.x *. m.s.x) (p.y *. m.s.y) (p.z *. m.s.z))) m.by
let moved_same a b = a = b

(* The place in [rest] of the point farthest from [a] ([k] 0), from
   the line through it along [e] (1) or from the plane through it
   across [e] (2), and how far that is. *)
let farthest rest a k e =
  let most = ref (0, 0.) in
  Array.iteri (fun i p ->
    let d = sub p a in
    let w = if k = 0 then len d
            else if k = 1 then len (cross d e)
            else abs_float (dot d e) in
    if w > snd !most *. 1.000001 then most := (i, w)) rest;
  !most

(* x f0 + y f1 + z f2, for the numbers of f by columns. *)
let mixed f x y z = add (add (mul f.(0) x) (mul f.(1) y)) (mul f.(2) z)

(* export.rt quat_of, copied: the turn that takes the axes to
   x, y and z, as a glTF quaternion [i;j;k;w]. *)
let quat_of x y z =
  let (m00, m01, m02) = (x.x, y.x, z.x) in
  let (m10, m11, m12) = (x.y, y.y, z.y) in
  let (m20, m21, m22) = (x.z, y.z, z.z) in
  let tr = m00 +. m11 +. m22 in
  let q =
    if tr > 0. then
      let s = sqrt (tr +. 1.) *. 2. in
      [| (m21 -. m12) /. s; (m02 -. m20) /. s; (m10 -. m01) /. s; 0.25 *. s |]
    else if m00 > m11 && m00 > m22 then
      let s = sqrt (1. +. m00 -. m11 -. m22) *. 2. in
      [| 0.25 *. s; (m01 +. m10) /. s; (m02 +. m20) /. s; (m21 -. m12) /. s |]
    else if m11 > m22 then
      let s = sqrt (1. +. m11 -. m00 -. m22) *. 2. in
      [| (m01 +. m10) /. s; 0.25 *. s; (m12 +. m21) /. s; (m02 -. m20) /. s |]
    else
      let s = sqrt (1. +. m22 -. m00 -. m11) *. 2. in
      [| (m02 +. m20) /. s; (m12 +. m21) /. s; 0.25 *. s; (m10 -. m01) /. s |]
  in
  let l = sqrt (q.(0)*.q.(0) +. q.(1)*.q.(1) +. q.(2)*.q.(2) +. q.(3)*.q.(3)) in
  Array.map (fun v -> v /. l) q

(* How [now] is [rest] moved without a change of shape, if it is. *)
let motion rest now =
  if Array.length rest = 0 || Array.length rest <> Array.length now then None
  else begin
    let a = rest.(0) and fa = now.(0) in
    (* Three points as far from the first, from the line and from
       the plane of those before as can be. *)
    let (i, size) = farthest rest a 0 a in
    let c = sub rest.(i) a in
    let (j, far) = farthest rest a 1 (norm c) in
    let e1 = sub rest.(j) a in
    let normal = cross c e1 in
    let (k, deep) = farthest rest a 2 (norm normal) in
    let f0 = sub now.(i) fa and f1 = sub now.(j) fa in
    let f2 = ref (sub now.(k) fa) and e2 = ref (sub rest.(k) a) in
    if not (far > size *. 1e-6) then None
    else begin
      if not (deep > size *. 1e-6) then begin
        (* A flat part: its normal, as long as it grew, stands in
           for the fourth point. *)
        e2 := normal;
        f2 := mul (cross f0 f1) (size /. len f0)
      end;
      (* The matrix that takes each point to where it is now, by
         columns. *)
      let vol = 1. /. dot !e2 normal in
      let g0 = mul (cross e1 !e2) vol in
      let g1 = mul (cross !e2 c) vol in
      let g2 = mul normal vol in
      let f = [| f0; f1; !f2 |] in
      let x = mixed f g0.x g1.x g2.x in
      let y = mixed f g0.y g1.y g2.y in
      let z = mixed f g0.z g1.z g2.z in
      let s = ref (v3 (len x) (len y) (len z)) in
      if dot (cross x y) z < 0. then s := { !s with z = -. !s.z };
      let q = quat_of (mul x (1. /. !s.x)) (mul y (1. /. !s.y))
                (mul z (1. /. !s.z)) in
      let quat = { w = q.(3); v = v3 q.(0) q.(1) q.(2) } in
      let m = { mq = quat; s = !s;
                by = sub fa (Quat.turn quat
                  (v3 (a.x *. !s.x) (a.y *. !s.y) (a.z *. !s.z))) } in
      let ok = ref true in
      Array.iteri (fun idx p ->
        if not (len (sub (moved_of m p) now.(idx)) <= len f0 *. 1e-5)
        then ok := false) rest;
      if !ok then Some m else None
    end
  end

(* ---- lang.rt keys/ease and the anim.txt ready-made motions ---- *)

(* lang.rt keys(): value at t from (time, value, easing) keys.
   [between] blends two values; [how] is the default easing. *)
let keys_gen between t ks how =
  match ks with
  | [] -> None
  | _ ->
    let ks = Array.of_list ks in
    let at i = let (x, _, _) = ks.(i) in x in
    let last = Array.length ks - 1 in
    let i = ref 0 in
    while !i + 1 < last && at (!i + 1) <= t do incr i done;
    let j = min (!i + 1) last in
    let (_, from, _) = ks.(!i) and (_, to_, easing) = ks.(j) in
    let how = match easing with Some s -> s | None -> how in
    (match shape how ((t -. at !i) /. max (at j -. at !i) 1e-12) with
     | None -> None
     | Some 1. -> Some to_
     | Some k -> Some (between from to_ k))

let keys_f t ks =
  match keys_gen (fun a b k -> a +. (b -. a) *. k) t ks "smooth" with
  | Some v -> v | None -> 0.

let keys_v t ks =
  match keys_gen lerp t ks "smooth" with
  | Some v -> v | None -> zero

let ease_f x = match shape "smooth" x with Some v -> v | None -> x

(* A ready-made motion in flight: _r, _n, _s, _L of anim.txt. *)
type motion_ctx = { r : rig; n : float; s : float; l : float }

(* What a motion gives: [pose, turn, foot, ...]. *)
type motion_out = { pose : rig; turn : float; feet : float list list }

let rad d = d *. pi /. 180.

(* pose() inside a motion: missing bones are left out. *)
let mpose ctx ?(move = zero) turns =
  match pose_turns ~moving:true ~move ctx.r turns with
  | Ok r -> r
  | Error _ -> clone ctx.r

let mpose_on base ?(move = zero) turns =
  match pose_turns ~moving:true ~move base turns with
  | Ok r -> r
  | Error _ -> clone base

let mbone r w = match bone_pos r w with Some p -> p | None -> zero

let e x y z = Euler (v3 x y z)

(* anim.txt _ft: one foot. *)
let ft ctx n g =
  let u = n -. floor n in
  let q = max (u -. g.(0)) 0. /. max (1. -. g.(0)) 1e-9 in
  [ g.(4) *. sin (rad (180. *. q));
    keys_f u [ (0., -.g.(2), None); (0.1, 0., None);
               (0.55 *. g.(0), 0., None); (g.(0), g.(3), None);
               (0.05 *. g.(0) +. 0.95, -.g.(2), None) ];
    0.;
    g.(1) *. (g.(0) /. 2. -. u +. ease_f q) ]

(* anim.txt _go: walk/run/idle, biped or quadruped by hand height. *)
let go ctx g =
  let w = 2. *. rad 180. *. ctx.n in
  let v = w -. rad 180. *. g.(0) in
  let k = ctx.s *. g.(8) in
  let c = k *. cos w and m = k *. cos v and b = ctx.s *. cos (2. *. v) in
  let l = g.(11) in
  let a = ctx.s *. g.(9) *. cos w in
  let p = mbone ctx.r "arm_l" and q = mbone ctx.r "forearm_l" in
  let h = atan2 (q.x -. p.x) (p.z -. q.z) *. 180. /. pi -. 13. in
  let mv = v3 (m *. g.(7) *. ctx.l) 0. ((b *. g.(6) -. g.(5)) *. ctx.l) in
  if (mbone ctx.r "hand_l").z < ctx.l then
    { pose = mpose ctx ~move:mv
        [ ("hips", e 0. (-.m) (-2. *. c));
          ("spine", e 0. m (1.5 *. c));
          ("chest", e 0. 0. (2. *. c));
          ("neck", e (-.b /. 2.) 0. (-.c));
          ("tail", e 0. 0. (6. *. m)) ];
      turn = 0.;
      feet = [ ft ctx ctx.n g; ft ctx (ctx.n +. 0.5) g;
               ft ctx (ctx.n -. g.(12)) g;
               ft ctx (ctx.n +. 0.5 -. g.(12)) g ] }
  else begin
    let sides = List.concat_map (fun (d, z) ->
      [ ("shoulder" ^ d, e 0. (4. *. z) 0.);
        ("arm" ^ d, e (a *. z) 0. 0.);
        ("arm" ^ d, e 0. (h *. z) 0.);
        ("forearm" ^ d, e (a *. z /. 2. -. g.(10)) 0. 0.);
        ("hand" ^ d, e (-8.) 0. 0.);
        ("fingers" ^ d, e 0. (22. *. z) 0.) ])
      [ ("_l", 1.); ("_r", -1.) ] in
    { pose = mpose ctx ~move:mv (sides @
        [ ("hips", e (3. *. l) (-3.5 *. m) (-6. *. c));
          ("spine", e l (3. *. m) (5. *. c));
          ("chest", e (2. *. l +. b /. 2.) (2. *. m) (8. *. c));
          ("neck", e (-3. *. l -. b /. 2.) (-.m) (-4. *. c));
          ("head", e (-2. *. l) 0. (-4. *. c)) ]);
      turn = 0.;
      feet = [ ft ctx ctx.n g; ft ctx (ctx.n +. 0.5) g ] }
  end

let idle_at ctx n s =
  (go { ctx with n; s }
     [| 1.; 0.; 0.; 0.; 0.; 0.016; 0.008; 0.05; 0.5; 4.; 12.; 0.; 0. |]).pose

(* anim.txt _b, _flap, _glide. *)
let b_ ctx d k = k *. sin (rad (360. *. ctx.n -. d))

let flap ctx k =
  let sides = List.concat_map (fun (d, z) ->
    [ ("wing" ^ d, e (b_ ctx 0. (9. *. k))
         (-.z *. (36. *. k *. cos (rad (360. *. ctx.n)) +. 6.))
         (z *. 4. *. (b_ ctx 10. k -. k)));
      ("forewing" ^ d, e (b_ ctx 20. (4. *. k))
         (z *. (9. -. b_ ctx 25. (17. *. k)))
         (z *. 5. *. (k -. b_ ctx 20. k)));
      ("wingtip" ^ d, e (b_ ctx 50. (7. *. k))
         (z *. (8. -. b_ ctx 50. (24. *. k)))
         (z *. 11. *. (k -. b_ ctx 40. k)));
      ("thigh" ^ d, e (-60.) 0. 0.) ])
    [ ("_l", 1.); ("_r", -1.) ] in
  { pose = mpose ctx ~move:(v3 0. 0. (b_ ctx 15. (-0.016 *. k *. ctx.l)))
      (sides @
       [ ("body", e (b_ ctx 30. (2. *. k)) 0. 0.);
         ("neck", e (b_ ctx 30. (-1.5 *. k)) 0. 0.);
         ("tail", e (b_ ctx 100. (7. *. k)) 0. 0.) ]);
    turn = 0.; feet = [] }

(* anim.txt _cut: the arm reaches along the cut. *)
let cut ctx (o : motion_out) =
  let p = o.pose in
  let s = mbone p "arm_r" and h = mbone p "hand_r" in
  let e0 = mbone ctx.r "arm_r" and f = mbone ctx.r "forearm_r"
  and k = mbone ctx.r "hand_r" in
  let l = len (sub f e0) +. len (sub f k) in
  if l = 0. then o
  else begin
    let z = max l 1e-9 in
    let r = mul (sub h s) (1. /. z) in
    let d = lerp r (keys_v ctx.n
      [ (0., r, None); (0.12, v3 (-0.55) (-0.35) (-0.1), None);
        (0.28, v3 (-0.85) 0. 0.4, None);
        (0.36, v3 (-0.86) 0.06 0.45, None);
        (0.44, v3 (-0.5) (-0.85) 0.15, Some "in");
        (0.54, v3 0.5 (-0.72) (-0.38), Some "linear");
        (0.66, v3 0.58 (-0.62) (-0.5), Some "out");
        (0.84, v3 (-0.05) (-0.62) (-0.6), None);
        (1., r, None) ]) ctx.s in
    let dest = v3 (s.x +. z *. d.x) (s.y +. z *. d.y) (s.z +. z *. d.z) in
    let reached = match reach_to p "hand_r" dest
        (v3 (-0.6) 0.5 (-0.7)) (v3 infinity infinity infinity) with
      | Ok (r, _) -> r
      | Error _ -> p in
    { o with pose = mpose_on reached
        [ ("hand_r", e
            (ctx.s *. keys_f ctx.n
               [ (0.1, 0., None); (0.3, 50., None); (0.36, 40., None);
                 (0.52, 100., Some "in"); (0.66, 115., Some "out");
                 (1., 0., None) ])
            0.
            (ctx.s *. keys_f ctx.n
               [ (0., 0., None); (0.1, -50., None); (0.4, -55., None);
                 (0.52, -25., None); (0.8, -25., None);
                 (1., 0., None) ])) ] }
  end

(* All of anim.txt: _walk _run _idle _flap _glide _jump _turn
   _wave _attack. *)
let motion ctx name =
  let n = ctx.n and s = ctx.s in
  match name with
  | "walk" -> go ctx [| 0.6; 1.25; 20.; 48.; 0.045; 0.05; 0.02;
                         0.027; 1.; 27.; 24.; 1.; 0.75 |]
  | "run" -> go ctx [| 0.36; 2.4; 6.; 52.; 0.26; 0.06; -0.04;
                        0.01; 1.5; 38.; 88.; 4.; 0.5 |]
  | "idle" -> go ctx [| 1.; 0.; 0.; 0.; 0.; 0.016; 0.008; 0.05;
                         0.5; 4.; 12.; 0.; 0. |]
  | "flap" -> flap ctx s
  | "glide" -> flap ctx (0.08 *. s)
  | "jump" ->
    let c = s *. keys_f n [ (0., 0., None); (0.22, 1., None);
                            (0.36, 0., None); (0.62, 0.15, None);
                            (0.76, 0.7, None); (1., 0., None) ] in
    let e1 = s *. keys_f n [ (0., 0., None); (0.22, -45., None);
                             (0.42, 125., None); (0.64, 60., None);
                             (0.78, -10., None); (1., 0., None) ] in
    let f = [ s *. keys_f n [ (0.34, 0., None);
                              (0.5, 0.46, Some "out");
                              (0.66, 0., Some "in") ];
              s *. keys_f n [ (0.24, 0., None); (0.35, 50., None);
                              (0.5, 30., None); (0.64, -6., None);
                              (0.7, 0., None) ];
              0.; 0. ] in
    { pose = mpose_on (idle_at ctx 0. 1.)
        ~move:(v3 0. (0.12 *. ctx.l *. c)
                 (s *. ctx.l *. keys_f n
                    [ (0., 0., None); (0.22, -0.3, None);
                      (0.34, 0.04, Some "in"); (0.5, 0.4, Some "out");
                      (0.66, 0.02, Some "in"); (0.76, -0.2, Some "out");
                      (1., 0., None) ]))
        [ ("hips", Deg (28. *. c)); ("spine", Deg (12. *. c));
          ("chest", Deg (8. *. c)); ("neck", Deg (-24. *. c));
          ("arm_l", Deg e1); ("arm_r", Deg e1);
          ("forearm_l", Deg (25. *. c));
          ("forearm_r", Deg (25. *. c)) ];
      turn = 0.; feet = [ f; f ] }
  | "turn" ->
    let b = s *. keys_f n [ (0.05, 0., None); (0.35, 1., None);
                            (0.9, 0., None) ] in
    { pose = mpose_on (idle_at ctx 0. 1.)
        ~move:(v3 0. 0. (-0.03 *. ctx.l *. b))
        [ ("chest", e 0. 0. (10. *. b));
          ("head", e 0. 0. (22. *. b)) ];
      turn = 90. *. s *. keys_f n [ (0.08, 0., None); (0.85, 1., None) ];
      feet = List.map (fun a ->
        [ keys_f n [ (a, 0., None); (a +. 0.2, 0.09, None);
                     (a +. 0.4, 0., None) ];
          0.;
          90. *. s *. keys_f n [ (a, 0., None); (a +. 0.4, 1., None) ];
          0. ]) [ 0.1; 0.45 ] }
  | "wave" ->
    let a = s *. keys_f n [ (0., 0., None); (0.22, 1., None);
                            (0.8, 1., None); (1., 0., None) ] in
    let w = a *. sin (rad (1080. *. n)) in
    { pose = mpose_on (idle_at ctx 0. 1.)
        [ ("chest", e 0. (-3. *. a) 0.);
          ("head", e 0. (-6. *. a) (-6. *. a));
          ("arm_r", e 0. (72. *. a) 0.);
          ("forearm_r", e 0. (78. *. a +. 20. *. w) 0.);
          ("hand_r", e 0. (10. *. w) 0.) ];
      turn = 0.; feet = [ [0.; 0.; 0.; 0.]; [0.; 0.; 0.; 0.] ] }
  | "attack" ->
    let a = s *. keys_f n [ (0., 0., None); (0.28, -1., None);
                            (0.36, -1.1, None); (0.52, 1., Some "in");
                            (0.64, 1.15, Some "out"); (1., 0., None) ] in
    let g = s *. keys_f n [ (0.32, 0., None); (0.48, 1., None);
                            (0.68, 1., None); (0.95, 0., None) ] in
    cut ctx
      { pose = mpose_on (idle_at ctx 0. 1.)
          ~move:(v3 0. (-0.17 *. ctx.l *. g)
                   (-0.05 *. ctx.l *. max g (-.a /. 2.)))
          [ ("hips", e (5. *. g) 0. (14. *. a));
            ("spine", e (6. *. g) 0. (9. *. a));
            ("chest", e (5. *. g -. 3. *. a) 0. (20. *. a));
            ("head", e (-10. *. g) 0. (-34. *. a));
            ("shoulder_r", e 0. (12. *. max 0. (-.a)) 0.);
            ("arm_l", Deg (-25. *. g +. 12. *. a));
            ("forearm_l", e (35. *. abs_float a) 0. 0.) ];
        turn = 0.;
        feet = [ [ keys_f n [ (0.3, 0., None); (0.38, 0.08, None);
                              (0.47, 0., None); (0.7, 0., None);
                              (0.82, 0.07, None); (0.95, 0., None) ];
                   0.; 0.; 0.42 *. g ];
                 [ 0.; 24. *. g; 0.; 0. ] ] }
  | _ -> { pose = clone ctx.r; turn = 0.; feet = [] }

(* lang.rt cycle(): one of MOVES on skeleton [r]. [time] is
   (frame, frames, fps); [clips] whether clips() named any.
   Gives (posed rig, ground speed). *)
let cycle ?n ?(style = 1.) ?(stride = 0.) ?(path_pts = [||])
    ?(bank = 0.) ?(travel = false) ?(clips = false)
    ~time r kind_name =
  let kind = kind_of kind_name in
  let k = match kind with Some k -> k | None -> 0 in
  let (name, life, far) = moves.(k) in
  let bird = k = 3 || k = 4 in
  let size = match find r (if bird then "wingtip_l" else "foot_l") false with
    | Some i when kind <> None
                  && (k < once || find r "hips" false <> None) ->
      Some (if bird then (get r i).tail.x *. 2. else limb r i)
    | _ -> None in
  match size with
  | None -> Error "cycle: takes a skeleton and \"walk\", \"run\" or \"idle\" (biped, quadruped), \"jump\", \"turn\", \"wave\" or \"attack\" (biped), or \"flap\" or \"glide\" (bird)"
  | Some size ->
    let (f, len_frames, fps) = time in
    let secs = len_frames /. fps in
    let rate = if not clips then 1. /. life
               else max (Float.round (secs /. life)) 1. /. secs in
    let n = match n with Some n -> n | None -> f /. fps *. rate in
    let own = size *. far in
    let stride = if stride > 0. then stride else own in
    (match path_new path_pts with
     | None -> Error "cycle: argument 'path' must be two or more points"
     | Some path ->
       let stride = if path.closed && stride > 0.
         then path.len /. max (Float.round (path.len /. stride)) 1.
         else stride in
       let out = motion { r; n; s = style; l = size } name in
       (* motion's pose is a fresh clone in every branch *)
       let r = out.pose in
       let here = stride *. n in
       let there = if path.len > 0. || travel then here else 0. in
       let four = List.length out.feet > 2 in
       let f0 = path_place path there bank (not bird) in
       moved r (Quat.mul (fst f0) (Quat.euler (v3 0. 0. out.turn)), snd f0);
       List.iteri (fun idx foot ->
         match foot with
         | [ up; tip; yaw; on ] ->
           let on = on *. (if own > 0. then stride /. far else size) in
           stand r idx four up tip yaw size
             (path_place path (there +. on) bank true)
         | _ -> ()) out.feet;
       Ok (r, stride *. rate))
