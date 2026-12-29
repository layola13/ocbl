(* rig.ml — counterpart of upstream bob src/rig.rt (765 lines),
   plus the skeleton/pose/bind driver of lang.rt (grow, set_bone,
   skeleton, rig_do pose/reach/bone, bend/bind) at the end, for
   blender_common to call: exact heat-diffusion weights and the
   bone parent chain, no approximation.
   Skeletons: named bones, their poses, and meshes that bend with
   them. Every bone rests with the axes of the world, so a pose is
   one turn a bone, about its head. A mesh is bound with weights
   that spread over its surface, not through the air, and is bent
   by linear blending, as glTF viewers do it. Between a bone and
   its parent sits a half bone that turns half as far.
   Adaptation: upstream Value::Rig is this module's [rig] directly
   (lang.ml is not yet copied); Mesh has no drape slot yet, so
   [bend] returns the Bind record instead of storing it on the mesh. *)

open Math

let clamp x lo hi = max lo (min hi x)
let deg a = a *. pi /. 180.
let perp a =
  let b = if abs_float a.x < 0.9 then v3 1. 0. 0. else v3 0. 1. 0. in
  norm (cross a b)

(* A unit quaternion. *)
type quat = { w : float; v : v3 }

module Quat = struct
  let one = { w = 1.; v = zero }
  (* [o], then [self]. *)
  let mul a o =
    { w = a.w *. o.w -. dot a.v o.v;
      v = add (add (Math.mul o.v a.w) (Math.mul a.v o.w)) (cross a.v o.v) }
  let inv q = { w = q.w; v = neg q.v }
  let turn q p =
    let c = Math.mul (cross q.v p) 2. in
    add (add p (Math.mul c q.w)) (cross q.v c)
  let unit q =
    let l = 1. /. sqrt (q.w *. q.w +. len2 q.v) in
    { w = q.w *. l; v = Math.mul q.v l }
  (* The turn by [a] degrees about the unit vector [axis]. *)
  let about axis a =
    let h = deg a *. 0.5 in
    { w = cos h; v = Math.mul axis (sin h) }
  (* Degrees about x, then y, then z, as rot() takes them. *)
  let euler r =
    (* upstream rig.rt: about(z).mul(about(y)).mul(about(x)),
       left-assoc; right-assoc differed by 1 ulp and surfaced
       as the GLB 38B clip-start quaternion diff *)
    mul (mul (about (v3 0. 0. 1.) r.z) (about (v3 0. 1. 0.) r.y))
      (about (v3 1. 0. 0.) r.x)
  (* The shortest turn that takes the direction of [a] to that of [b]. *)
  let between a b =
    let a = norm a and b = norm b in
    let w = dot a b +. 1. in
    if w < 1e-9 then { w = 0.; v = perp a }
    else unit { w; v = cross a b }
  (* The turn a part [k] of the way from this one to [o], short way. *)
  let toward q o k =
    let k = if q.w *. o.w +. dot q.v o.v < 0. then -.k else k in
    let j = 1. -. abs_float k in
    unit { w = q.w *. j +. o.w *. k; v = add (Math.mul q.v j) (Math.mul o.v k) }
  (* The same turn, half as far. *)
  let half q =
    let s = if q.w < 0. then -1. else 1. in
    unit { w = q.w *. s +. 1.; v = Math.mul q.v s }
end

(* A turn about the origin and then a shift. *)
type motion = { mq : quat; by : v3 }
let motion_none = { mq = Quat.one; by = zero }
let motion_moved m p = add (Quat.turn m.mq p) m.by
let taking q p dest = { mq = q; by = sub dest (Quat.turn q p) }

(* No parent. *)
let root = max_int

(* A bone from [head], the joint it turns about, to [tail]. Its
   parent [up] comes before it. A pose moves the joint by [mv] and
   turns the bone by [q], both in the parent's frame. [motion] and
   [half] are worked out by [settle]. *)
type bone = {
  mutable head : v3;
  mutable tail : v3;
  up : int;
  mutable q : quat;
  mutable mv : v3;
  mutable on : bool;
  mutable motion : motion;
  mutable half : motion;
}

(* A skeleton: its bones and their names, one word each.
   [like]: whose names a GLB has: 0 Bob's, 1 humanoid, 2 mixamo,
   3 unreal. *)
type rig = {
  mutable names : string;
  mutable like : int;
  bones : bone array ref;
}

let make names like = { names; like; bones = ref [||] }
let bone_count r = Array.length !(r.bones)
let clone r =
  { names = r.names; like = r.like;
    bones = ref (Array.map (fun b -> { b with head = b.head }) !(r.bones)) }

(* The most bones of one skeleton: with their half bones, their
   numbers fit a byte. *)
let most = 120

let words s =
  String.split_on_char ' ' s |> List.filter (fun w -> w <> "")
(* find/name ran per pose turn / jiggle step and re-split the
   whole bone-name string each time; cache the last split. *)
let words_cache : (string * string array) ref = ref ("", [||])
let words_arr s =
  let (s0, a) = !words_cache in
  if s0 == s || s0 = s then a
  else begin
    let a = Array.of_list (words s) in
    words_cache := (s, a); a
  end
let which w s =
  let a = words_arr s in
  let i = ref 0 in
  while !i < Array.length a && a.(!i) <> w do incr i done;
  if !i < Array.length a then !i else max_int
let nth s i =
  let a = words_arr s in
  if i >= 0 && i < Array.length a then a.(i) else ""

(* The number of the bone called [w] (or of its other side). *)
let find r w other =
  let k =
    if other && String.length w >= 2
       && String.sub w (String.length w - 2) 2 = "_l"
    then which (String.sub w 0 (String.length w - 1) ^ "r") r.names
    else which w r.names in
  if k < max_int then Some k else None

let name r i = nth r.names i
let get r i = !(r.bones).(i)

(* Adds a bone, or changes bone [i]. *)
let set r i head tail up =
  let b = { head; tail; up; q = Quat.one; mv = zero; on = true;
            motion = motion_none; half = motion_none } in
  if i < bone_count r then !(r.bones).(i) <- b
  else r.bones := Array.append !(r.bones) [| b |]

(* The parent of the bones that a pose shifts: ROOT, or the bone
   [root] that rests at the origin. *)
let base r =
  if bone_count r > 0 && name r 0 = "root" && len (get r 0).head = 0.
  then 0 else root

(* Goes a part [k] of the way to the pose [o]. *)
let rec toward r o k =
  Array.iteri (fun i b ->
    if i < bone_count o then begin
      let y = get o i in
      b.q <- Quat.toward b.q y.q k;
      b.mv <- lerp b.mv y.mv k
    end) !(r.bones);
  ignore (settle r)

(* Shifts the pose by [p]. *)
and shift r p =
  let up = base r in
  Array.iter (fun b -> if b.up = up then b.mv <- add b.mv p) !(r.bones)

(* Names of bones: Bob's, Unity humanoid (also Godot's and VRM's),
   Mixamo's and Unreal's. *)
and aliases = [|
  "hips spine chest neck head shoulder arm forearm hand thigh shin foot toes";
  "Hips Spine Chest Neck Head Shoulder UpperArm LowerArm Hand UpperLeg LowerLeg Foot Toes";
  "Hips Spine Spine1 Neck Head Shoulder Arm ForeArm Hand UpLeg Leg Foot ToeBase";
  "pelvis spine_01 spine_02 neck_01 head clavicle upperarm lowerarm hand thigh calf foot ball";
|]

(* The name of bone [i] in a GLB. *)
and alias r i =
  let n = name r i in
  let ln = String.length n in
  let side =
    if ln >= 2 then which (String.sub n (ln - 2) 2) "_l _r" else max_int in
  let stem = if side < 2 then String.sub n 0 (ln - 2) else n in
  let k = which stem aliases.(0) in
  if k = max_int || r.like = 0 then n
  else begin
    let w = nth aliases.(r.like mod 4) k in
    let side = min side 2 in
    let (l, rr) =
      if r.like = 3 then ("", [| "_l"; "_r"; "" |].(side))
      else ([| "Left"; "Right"; "" |].(side), "") in
    (if r.like = 2 then "mixamorig:" else "") ^ l ^ w ^ rr
  end

(* Works out where the pose takes every bone. Gives the first bone
   without a length. *)
and settle r = settle_from r 0
(* settle, but only bones from [start] on whose parent chain
   was recomputed (aim/stand change one bone; descendants are
   the only motions that move).  Scalar form of the record
   formulas above: same float ops/order, but only the final
   motion/half records allocate (settle runs ~10x per jiggle
   step over every bone). *)
and settle_from r start =
  let bad = ref None in
  let n = bone_count r in
  let dirty = Bytes.make n '\000' in
  for i = 0 to n - 1 do
    let b = get r i in
    if i >= start
       && (i = start
           || (b.up < n && Bytes.get dirty b.up <> '\000')) then begin
      Bytes.set dirty i '\001';
      let m = if b.up = root then motion_none else (get r b.up).motion in
      (* j = motion_moved m (head + mv) *)
      let px = b.head.x +. b.mv.x and py = b.head.y +. b.mv.y
      and pz = b.head.z +. b.mv.z in
      let qw = m.mq.w and qx = m.mq.v.x and qy = m.mq.v.y
      and qz = m.mq.v.z in
      let cx = (qy *. pz -. qz *. py) *. 2.
      and cy = (qz *. px -. qx *. pz) *. 2.
      and cz = (qx *. py -. qy *. px) *. 2. in
      let jx = px +. cx *. qw +. (qy *. cz -. qz *. cy) +. m.by.x
      and jy = py +. cy *. qw +. (qz *. cx -. qx *. cz) +. m.by.y
      and jz = pz +. cz *. qw +. (qx *. cy -. qy *. cx) +. m.by.z in
      (* taking (mul m.mq q) head j, for q = b.q and half b.q *)
      let taking_mul hw hx hy hz =
        let w = qw *. hw -. (qx *. hx +. qy *. hy +. qz *. hz) in
        let vx = hx *. qw +. qx *. hw +. (qy *. hz -. qz *. hy)
        and vy = hy *. qw +. qy *. hw +. (qz *. hx -. qx *. hz)
        and vz = hz *. qw +. qz *. hw +. (qx *. hy -. qy *. hx) in
        let cx = (vy *. b.head.z -. vz *. b.head.y) *. 2.
        and cy = (vz *. b.head.x -. vx *. b.head.z) *. 2.
        and cz = (vx *. b.head.y -. vy *. b.head.x) *. 2. in
        { mq = { w; v = { x = vx; y = vy; z = vz } };
          by = { x = jx -. (b.head.x +. cx *. w
                            +. (vy *. cz -. vz *. cy));
                 y = jy -. (b.head.y +. cy *. w
                            +. (vz *. cx -. vx *. cz));
                 z = jz -. (b.head.z +. cz *. w
                            +. (vx *. cy -. vy *. cx)) } } in
      b.motion <- taking_mul b.q.w b.q.v.x b.q.v.y b.q.v.z;
      let s = if b.q.w < 0. then -1. else 1. in
      let hw = b.q.w *. s +. 1. in
      let hx = b.q.v.x *. s and hy = b.q.v.y *. s
      and hz = b.q.v.z *. s in
      let l = 1. /. sqrt (hw *. hw +. (hx *. hx +. hy *. hy +. hz *. hz)) in
      b.half <- taking_mul (hw *. l) (hx *. l) (hy *. l) (hz *. l)
    end;
    let dx = b.tail.x -. b.head.x and dy = b.tail.y -. b.head.y
    and dz = b.tail.z -. b.head.z in
    let l = sqrt (dx *. dx +. dy *. dy +. dz *. dz) in
    if not (l > 1e-12 && Float.is_finite l) && !bad = None
    then bad := Some i
  done;
  !bad

(* Where the pose takes the point of bone [i] a part [along] it. *)
let posed r i along =
  let b = get r i in
  motion_moved b.motion (lerp b.head b.tail along)

(* Puts the joint of bone [i] at [p]. The end of its parent, if it
   was there, comes along, and so does its own end unless a child
   starts there. *)
let put r i p =
  let old = get r i in
  let old_head = old.head and old_tail = old.tail and old_up = old.up in
  let last = ref true in
  Array.iteri (fun j b ->
    if j = old_up && b.tail = old_head then b.tail <- p;
    last := !last && not (b.up = i && b.head = old_tail)) !(r.bones);
  let b = get r i in
  b.head <- p;
  if !last then b.tail <- add old_tail (sub p old_head)

(* The length of the two bones above bone [i], or 0 without them. *)
let limb r i =
  let b = get r i in
  if b.up < bone_count r then begin
    let k = get r b.up in
    if k.up < bone_count r then
      len (sub b.head k.head) +. len (sub k.head (get r k.up).head)
    else 0.
  end else 0.

(* Moves the end of bone [i] to [to]: by a turn that way or, with
   [slide], by a shift. *)
let aim r i dest slide =
  let h = posed r i 0. and t = posed r i 1. in
  let up = (get r i).up in
  let q = Quat.inv (if up = root then Quat.one else (get r up).motion.mq) in
  let b = get r i in
  if slide then b.mv <- add b.mv (Quat.turn q (sub dest t))
  else b.q <- Quat.mul q (Quat.mul (Quat.between (sub t h) (sub dest h)) b.motion.mq)

(* The part of [p] across the unit vector [u]. *)
let across p u = sub p (mul u (dot p u))

(* Turns the two bones above bone [i] so that its head goes to [to],
   the joint between them on the side of [pole], and bone [i] to
   [turn] from rest. A pole that is not finite is the side the
   joint is on, and such a turn leaves the bone as it is on the one
   above. Gives how far out of reach the point was, or None if
   there are no two bones. *)
let reach r i dest pole turn =
  let b = (get r i).up in
  if b >= bone_count r then None
  else begin
    let a = (get r b).up in
    if a >= bone_count r then None
    else begin
      let up = (get r a).up in
      let pa = posed r a 0. in
      let ab = sub (posed r b 0.) pa in
      let ac = sub (posed r i 0.) pa in
      let bc = sub ac ab in
      let l1 = len ab and l2 = len bc and v = sub dest pa in
      let d = clamp (len v)
          (abs_float (l1 -. l2) *. 1.0001 +. 1e-9) ((l1 +. l2) *. 0.9999) in
      let u = norm v in
      let s = ref (across
        (if Float.is_finite pole.x then pole else across ab (norm ac)) u) in
      if len !s < l1 *. 0.001 then s := across (v3 0. (-1.) 1e-9) u;
      let x = (l1 *. l1 -. l2 *. l2 +. d *. d) /. (2. *. d) in
      let mid = add (mul u x)
          (mul (norm !s) (sqrt (max (l1 *. l1 -. x *. x) 0.))) in
      let qa = Quat.mul (Quat.between ab mid) (get r a).motion.mq in
      let qb = Quat.mul (Quat.between bc (sub (mul u d) mid)) (get r b).motion.mq in
      (get r a).q <-
        (if up = root then qa else Quat.mul (Quat.inv (get r up).motion.mq) qa);
      (get r b).q <- Quat.mul (Quat.inv qa) qb;
      if Float.is_finite turn.x then
        (get r i).q <- Quat.mul (Quat.inv qb) (Quat.euler turn);
      Some (len v -. (l1 +. l2))
    end
  end

(* The axis that a single number of degrees turns the bone about:
   more is toward the front (-y), or up for a bone that points to
   the front or the back. *)
let hinge b =
  let d = norm (sub b.tail b.head) in
  let a = cross d (v3 0. (-1.) 0.) in
  if len a > 0.2 then norm a else norm (cross d (v3 0. 0. 1.))

(* The bones and shares that move a vertex: the shares add to 1.
   Numbers from the bone count up are half bones. *)
type share = { b : int array; w : float array }
let share_none () = { b = Array.make 4 0; w = Array.make 4 0. }

(* A vertex at rest: its place, its normal while the weights are
   worked out, the bone it is nearest to with the heat that feeds
   in, and its shares. *)
type rest = {
  mutable p : v3;
  mutable n : v3;
  mutable own_b : int;
  mutable own_w : float;
  mutable hot : bool;
  mutable s : share;
}

(* How a mesh was bent: its rest shape and weights and a number
   that tells what they are for, its skeleton in the pose, and a
   mark of the result. *)
type bind = { key : int64; rest : rest array; rig : rig; mark : int64 }

(* [h] with the bits of [p] mixed in. *)
let mix h p =
  let h = ref h in
  List.iter (fun x ->
    h := Int64.mul (Int64.logxor !h (Int64.bits_of_float x))
           0x9E3779B97F4A7C15L;
    h := Int64.logxor !h (Int64.shift_right_logical !h 29))
    [ p.x; p.y; p.z ];
  !h

(* A number that tells [verts] (and [h]) from others. *)
let mark verts h = Array.fold_left mix h verts

(* [h] with a skeleton mixed in: its shape and which bones are on,
   or with [posed] also its pose. *)
let key_of rig h posed =
  let h = ref h in
  Array.iter (fun b ->
    let pts =
      [ b.head; b.tail;
        (let u = float_of_int (min b.up 255)
                 +. (if b.on && not posed then 0.5 else 0.) in
         v3 u u u);
        b.q.v; v3 b.q.w b.q.w b.q.w; b.mv ] in
    let take = if posed then 6 else 3 in
    List.iteri (fun i p -> if i < take then h := mix !h p) pts) !(rig.bones);
  !h

(* Whether two skeletons have the same bones. *)
let alike a b = a.names = b.names

(* Where the pose takes the vertex: the sum of the moves rather
   than of the places, so a rest pose moves nothing. *)
let bent (r : rest) rig =
  let n = bone_count rig in
  let o = ref r.p in
  for k = 0 to 3 do
    let w = r.s.w.(k) in
    if w > 0. then begin
      let b = r.s.b.(k) in
      let t = if b < n then (get rig b).motion else (get rig (b - n)).half in
      o := add !o (mul (sub (motion_moved t r.p) r.p) w)
    end
  done;
  !o

(* Bends [m], whose rest shape and weights are [rest], to the pose
   of [rig]. *)
let bend (m : Mesh.mesh) key rest pose =
  Array.iteri (fun i r -> if i < Array.length m.verts then
    m.verts.(i) <- bent r pose) rest;
  Array.iter (fun b -> b.on <- true) !(pose.bones);
  { key; rest; rig = pose; mark = mark m.verts 0L }

(* Bends [m], a coarser form of the rest shape that [b] is for, as
   [b] was. Each vertex takes the weights of the one in [from]. *)
let rebind (m : Mesh.mesh) (b : bind) from =
  let rest = Array.mapi (fun j p ->
    let i = from.(j) in
    let r = b.rest.(min i (Array.length b.rest - 1)) in
    { r with p }) m.verts in
  bend m b.key rest b.rig

(* The change of a share that its neighbours need not hear of. *)
let calm = 0.001

(* Takes bone [b] in, if its [w] is among the four largest; they
   stay in order. *)
let share_take (s : share) b w =
  let k = ref 3 in
  while !k > 0 && w > s.w.(!k - 1) do
    s.b.(!k) <- s.b.(!k - 1);
    s.w.(!k) <- s.w.(!k - 1);
    decr k
  done;
  if w > s.w.(!k) || !k < 3 then begin
    s.b.(!k) <- b;
    s.w.(!k) <- w
  end

(* Makes the shares add to 1, each less [cut] before. *)
let share_even (s : share) cut =
  let sum = ref 0. in
  for i = 0 to 3 do
    s.w.(i) <- max (s.w.(i) -. cut) 0.;
    sum := !sum +. s.w.(i)
  done;
  for i = 0 to 3 do s.w.(i) <- s.w.(i) /. !sum done

(* The place of bone [b] with a share, 4 if there is none. *)
let share_slot (s : share) b =
  let z = ref 0 in
  while !z < 4 && not (s.b.(!z) = b && s.w.(!z) > 0.) do incr z done;
  !z

(* What a bone and its parent share goes to the half bone between
   them, parents first. *)
let share_halve (s : share) rig =
  let n = bone_count rig in
  for i = 0 to n - 1 do
    let j = share_slot s i and k = share_slot s (get rig i).up in
    if j < 4 && k < 4 then begin
      let (lo, hi) = if s.w.(j) <= s.w.(k) then (j, k) else (k, j) in
      let w = s.w.(lo) in
      s.w.(hi) <- s.w.(hi) -. w;
      s.w.(lo) <- w *. 2.;
      s.b.(lo) <- min (i + n) 255
    end
  done;
  let old_b = Array.copy s.b and old_w = Array.copy s.w in
  Array.fill s.b 0 4 0;
  Array.fill s.w 0 4 0.;
  for z = 0 to 3 do share_take s old_b.(z) old_w.(z) done

(* The point of the segment from [a] along [d], which is [l] long,
   nearest to [p], and how far past its ends [p] is. *)
let nearest p a d l =
  let t = dot (sub p a) d /. max (len2 d) 1e-30 in
  let u = clamp t 0. 1. in
  (add a (mul d u), abs_float ((t -. u) *. l))

(* Gives the vertex to the bone it is nearest to. *)
let owned (r : rest) segs =
  let best_b = ref 0 and best_cost = ref 1e300 and best_d2 = ref 1. in
  List.iter (fun (n, a, d, l) ->
    let (q, past) = nearest r.p a d l in
    let e = sub q r.p in
    (* Where two bones meet, the one that points more toward the
       vertex has it. *)
    let cost = len e +. max (dot r.n e) 0. +. past *. 0.01 in
    if cost < !best_cost then begin
      best_b := min n 255;
      best_cost := cost;
      best_d2 := len2 e
    end) segs;
  r.own_b <- !best_b;
  r.own_w <- !best_d2;
  r.s.b.(0) <- !best_b;
  r.s.w.(0) <- 1.

(* What a vertex can be near to: the bone, where it starts, the way
   to its end and how long that is. [face] is the head. *)
let segments rig face =
  let out = ref [] in
  let all = bone_count rig * 2 in
  let i = ref 0 in
  while !i < all || (!i = all && face <> root) do
    let j = if !i < all then !i / 2 else face in
    let b = get rig j in
    let n = ref j and a = ref b.head and d = ref (sub b.tail b.head) in
    if !i = all then
      (* An upright head has a jaw in front of the neck. *)
      d := v3 0. (!d.z *. -0.7) (!d.z *. -0.3)
    else if !i mod 2 = 1 then begin
      (* What joins a bone to a child that starts away from it: a
         hip, a shoulder. *)
      n := b.up;
      if !n <> root then begin
        let u = get rig !n in
        let k = sub u.tail u.head in
        d := sub !a (fst (nearest !a u.head k (len k)));
        a := sub !a !d
      end
    end;
    if !n <> root && (get rig !n).on && b.on then
      out := (!n, !a, !d, len !d) :: !out;
    incr i
  done;
  List.rev !out

(* Turns the squared distance of each vertex to its bone into the
   heat that it gets from it. In a fold every bone near is in front
   of the surface, so one far off has it, as a patch cut off from
   the rest: there the skin around it counts instead. *)
let islands v near bones =
  let best = Array.make bones 1e300 in
  Array.iter (fun r ->
    if r.own_b < bones then
      best.(r.own_b) <- min best.(r.own_b) r.own_w) v;
  (* BFS queue in a preallocated array, same discovery order
     as the old patch list: patch @ [j] + List.nth/List.length
     per step was O(patch^2) per bind (coat/boot/head) *)
  let queue = Array.make (Array.length v) 0 in
  for i = 0 to Array.length v - 1 do
    if not v.(i).hot then begin
      let own = v.(i).own_b in
      queue.(0) <- i;
      v.(i).hot <- true;
      let d = ref v.(i).own_w in
      let head = ref 0 and tail = ref 1 in
      while !head < !tail do
        let cur = queue.(!head) in
        incr head;
        List.iter (fun j ->
          let r = v.(j) in
          if not r.hot && r.own_b = own then begin
            r.hot <- true;
            d := min !d r.own_w;
            queue.(!tail) <- j;
            incr tail
          end) near.(cur)
      done;
      let far = own < bones && !d > best.(own) *. 2. in
      let heat = if far then 0.0005 else 0.5 in
      for k = 0 to !tail - 1 do
        let j = queue.(k) in
        let r = v.(j) in
        r.own_w <- float_of_int (List.length near.(j)) *. heat
                   /. (r.own_w +. 1e-18);
        if far then r.s <- share_none ()
      done
    end
  done

(* One step of the heat at vertex [i] with its neighbours [near],
   which look again if it changed. [heat] has a zero for each
   bone, before and after. *)
let spread v i near heat =
  let own_b = v.(i).own_b and own_w = v.(i).own_w in
  heat.(own_b mod 128) <- own_w;
  let some = ref (Int64.shift_left 1L (min own_b 63)) in
  List.iter (fun (j, a) ->
    let o = v.(j).s in
    for z = 0 to 3 do
      let b = o.b.(z) in
      heat.(b mod 128) <- heat.(b mod 128) +. o.w.(z) *. a;
      some := Int64.logor !some (Int64.shift_left 1L (min b 63))
    done) near;
  let s = share_none () in
  while !some <> 0L do
    (* trailing zeros *)
    let b0 = ref 0 in
    while Int64.logand !some (Int64.shift_left 1L !b0) = 0L do incr b0 done;
    some := Int64.logand !some (Int64.sub !some 1L);
    let b = ref !b0 in
    let last = if !b < 63 then !b else most in
    while !b <= last do
      let h = heat.(!b mod 128) in
      if h > 0. then begin
        share_take s (min !b 255) h;
        heat.(!b mod 128) <- 0.
      end;
      incr b
    done
  done;
  share_even s 0.;
  let r = v.(i) in
  let moved = abs_float (s.w.(0) -. r.s.w.(0)) > calm || s.b.(0) <> r.s.b.(0) in
  r.s <- s;
  r.hot <- false;
  if moved then List.iter (fun (j, _) -> v.(j).hot <- true) near

(* Weights of the vertices of [m] for the bones that [on] allows.
   Every vertex starts with the bone it is nearest to, bones in
   front of the surface counting as far. The weights then are the
   steady state of heat that each vertex's bone feeds in, the more
   the nearer it is, and that spreads along the surface (Baran and
   Popovic 2007). *)
let weights (m : Mesh.mesh) rig =
  let nv = Array.length m.verts in
  let v = Array.init nv (fun _ ->
    { p = zero; n = zero; own_b = 0; own_w = 0.; hot = false;
      s = share_none () }) in
  let near = Array.make nv [] in
  let vol = ref 0. in
  List.iter (fun f ->
    match f with
    | [] -> ()
    | f0 :: _ ->
      let p0 = m.verts.(f0) in
      let a = ref zero and e = ref zero in
      List.iter (fun i ->
        let d = sub m.verts.(i) p0 in
        a := add !a (cross !e d);
        e := d) f;
      vol := !vol +. dot p0 !a;
      let last = ref (List.fold_left (fun _ i -> i) f0 f) in
      List.iter (fun i ->
        v.(i).n <- add v.(i).n !a;
        (* cons + one rev below: @ [i] copied the neighbour
           list per edge; final order identical *)
        near.(!last) <- i :: near.(!last);
        last := i) f) m.faces;
  for i = 0 to nv - 1 do near.(i) <- List.rev near.(i) done;
  let segs = segments rig
      (match find rig "head" false with Some i -> i | None -> root) in
  let flip = if !vol < 0. then -4. else 4. in
  for i = 0 to nv - 1 do
    let r = v.(i) in
    r.p <- m.verts.(i);
    r.n <- mul (norm r.n) flip;
    owned r segs
  done;
  islands v near (bone_count rig);
  (* diffusion rounds via KERNEL (C landed, OCaml reference,
     SA loud): spread allocated a share + boxed Int64 bitmask
     per hot vertex per round (bind coat/legs/boots) *)
  let loff = Array.make (nv + 1) 0 in
  for i = 0 to nv - 1 do
    loff.(i + 1) <- loff.(i) + List.length near.(i)
  done;
  let lidx = Array.make loff.(nv) 0 in
  let lw = Array.make loff.(nv) 0. in
  Array.iteri (fun i js ->
    let at = ref loff.(i) in
    List.iter (fun j ->
      lidx.(!at) <- j;
      lw.(!at) <- 1. /. (len2 (sub v.(i).p v.(j).p) +. 1e-18);
      incr at) js) near;
  let own_b = Array.init nv (fun i -> v.(i).own_b) in
  let own_w = Array.init nv (fun i -> v.(i).own_w) in
  let sb = Array.make (4 * nv) 0 in
  let sw = Array.make (4 * nv) 0. in
  let hot = Array.init nv (fun i -> if v.(i).hot then 1 else 0) in
  for i = 0 to nv - 1 do
    for z = 0 to 3 do
      sb.(4 * i + z) <- v.(i).s.b.(z);
      sw.(4 * i + z) <- v.(i).s.w.(z)
    done
  done;
  Eval_kernel.heat_spread lidx loff lw own_b own_w sb sw hot;
  for i = 0 to nv - 1 do
    v.(i).hot <- hot.(i) <> 0;
    for z = 0 to 3 do
      v.(i).s.b.(z) <- sb.(4 * i + z);
      v.(i).s.w.(z) <- sw.(4 * i + z)
    done
  done;
  Array.iter (fun r ->
    (* The last hundredth of a share goes, which keeps far bones
       out without a step. *)
    share_even r.s 0.01;
    share_halve r.s rig) v;
  v

(* ---- driver: lang.rt skeleton/pose/reach/bone/bind ---- *)

(* One bone as skeleton() takes it: (name, head, tail, parent,
   socket). A head of None is the parent's tail; a parent of None
   is ROOT; a socket (a fifth item upstream) moves no vertex. *)
type bone_spec = string * v3 option * v3 option * string option * bool

let spec n h t p = (n, h, t, p, false)
let pt x y z = Some (v3 x y z)

(* The skeletons that come with Bob (packed texts 0, 1, 2,
   transcribed; size scales them). *)
let biped_bones = [
  spec "hips" (pt 0. 0. 0.5) (pt 0. 0. 0.575) None;
  spec "spine" None (pt 0. 0. 0.67) (Some "hips");
  spec "chest" None (pt 0. 0. 0.8) (Some "spine");
  spec "neck" (pt 0. 0.012 0.815) (pt 0. 0. 0.872) (Some "chest");
  spec "head" None (pt 0. (-0.012) 1.) (Some "neck");
  spec "shoulder_l" (pt 0.02 0. 0.805) (pt 0.105 0. 0.818) (Some "chest");
  spec "arm_l" None (pt 0.225 0.004 0.676) (Some "shoulder_l");
  spec "forearm_l" None (pt 0.313 (-0.01) 0.559) (Some "arm_l");
  spec "hand_l" None (pt 0.34 (-0.018) 0.514) (Some "forearm_l");
  spec "fingers_l" None (pt 0.366 (-0.024) 0.468) (Some "hand_l");
  spec "thigh_l" (pt 0.05 0. 0.525) (pt 0.052 (-0.004) 0.285) (Some "hips");
  spec "shin_l" None (pt 0.054 0.006 0.045) (Some "thigh_l");
  spec "foot_l" None (pt 0.056 (-0.075) 0.014) (Some "shin_l");
  spec "toes_l" None (pt 0.057 (-0.11) 0.012) (Some "foot_l");
]

let bird_bones = [
  spec "body" (pt 0. 0.08 0.) (pt 0. (-0.08) 0.01) None;
  spec "neck" None (pt 0. (-0.13) 0.035) (Some "body");
  spec "head" None (pt 0. (-0.2) 0.04) (Some "neck");
  spec "tail" (pt 0. 0.08 0.) (pt 0. 0.24 0.) (Some "body");
  spec "wing_l" (pt 0.03 (-0.05) 0.02) (pt 0.16 (-0.07) 0.022) (Some "body");
  spec "forewing_l" None (pt 0.32 (-0.05) 0.022) (Some "wing_l");
  spec "wingtip_l" None (pt 0.5 0.01 0.02) (Some "forewing_l");
  spec "thigh_l" (pt 0.025 0.03 (-0.02)) (pt 0.028 0.02 (-0.065)) (Some "body");
  spec "shin_l" None (pt 0.028 0.045 (-0.105)) (Some "thigh_l");
  spec "foot_l" None (pt 0.028 0. (-0.125)) (Some "shin_l");
]

let quadruped_bones = [
  spec "hips" (pt 0. 0.46 0.82) (pt 0. 0.26 0.84) None;
  spec "spine" None (pt 0. (-0.1) 0.82) (Some "hips");
  spec "chest" None (pt 0. (-0.44) 0.84) (Some "spine");
  spec "neck" None (pt 0. (-0.68) 1.1) (Some "chest");
  spec "head" None (pt 0. (-0.98) 1.04) (Some "neck");
  spec "tail" (pt 0. 0.47 0.84) (pt 0. 0.68 0.76) (Some "hips");
  spec "tail2" None (pt 0. 0.82 0.56) (Some "tail");
  spec "arm_l" (pt 0.1 (-0.42) 0.68) (pt 0.1 (-0.34) 0.46) (Some "chest");
  spec "forearm_l" None (pt 0.1 (-0.37) 0.2) (Some "arm_l");
  spec "hand_l" None (pt 0.1 (-0.38) 0.05) (Some "forearm_l");
  spec "thigh_l" (pt 0.1 0.4 0.74) (pt 0.1 0.3 0.46) (Some "hips");
  spec "shin_l" None (pt 0.1 0.48 0.24) (Some "thigh_l");
  spec "foot_l" None (pt 0.1 0.45 0.05) (Some "shin_l");
]

let builtin_bones = function
  | "biped" -> Some biped_bones
  | "bird" -> Some bird_bones
  | "quadruped" -> Some quadruped_bones
  | _ -> None

let ends_with s suf =
  let n = String.length s and m = String.length suf in
  n >= m && String.sub s (n - m) m = suf

let bone_error fname r w =
  let edits a b =
    let la = String.length a and lb = String.length b in
    let d = Array.make_matrix (la + 1) (lb + 1) 0 in
    for i = 0 to la do d.(i).(0) <- i done;
    for j = 0 to lb do d.(0).(j) <- j done;
    for i = 1 to la do
      for j = 1 to lb do
        d.(i).(j) <- min (min (d.(i-1).(j) + 1) (d.(i).(j-1) + 1))
          (d.(i-1).(j-1) + (if a.[i-1] = b.[j-1] then 0 else 1))
      done
    done;
    d.(la).(lb) in
  let best = List.fold_left (fun (bd, bw) name ->
    let d = edits w name in
    if d < bd then (d, name) else (bd, bw)) (max_int, "") (words r.names) in
  let hint =
    if fst best <= max (String.length w / 3) 1
    then Printf.sprintf "; did you mean '%s'?" (snd best)
    else "" in
  Printf.sprintf "%s: no bone '%s'%s (bones:%s)" fname w hint
    (if r.names = "" then "" else " " ^ r.names)

(* lang.rt grow: adds the bone, or with [other] the x_r across
   from an x_l, which a bone listed later may replace. *)
let grow r (n, head, tail, parent, socket) size other =
  if other && not (ends_with n "_l") then Ok ()
  else begin
    let at = Option.map (fun p ->
      mul (if other then v3 (-.p.x) p.y p.z else p) size) in
    let up = match parent with
      | None | Some "" -> Some root
      | Some u ->
        (match find r u other with
         | Some _ as x -> x
         | None -> find r u false) in
    let old = find r n other in
    let bad_name =
      n = "" || String.contains n ' ' || n = "move"
      || (old <> None && not (ends_with n "_r")) in
    match up, at tail with
    | Some up, Some tail when not bad_name ->
      let head = match at head with
        | Some _ as h -> h
        | None -> if up < bone_count r then Some (get r up).tail else None in
      (match head with
       | Some head ->
         if old = None then begin
           let nm = if other
             then String.sub n 0 (String.length n - 1) ^ "r" else n in
           r.names <- (if r.names = "" then nm else r.names ^ " " ^ nm)
         end;
         set r (match old with Some i -> i | None -> root) head tail up;
         let i = match old with Some i -> i | None -> bone_count r - 1 in
         (get r i).on <- not socket;
         Ok ()
       | None -> Error (Printf.sprintf
           "skeleton: bone '%s' is not (name, head, tail, parent) with a name of its own, two points and a parent listed before it" n))
    | _ -> Error (Printf.sprintf
        "skeleton: bone '%s' is not (name, head, tail, parent) with a name of its own, two points and a parent listed before it" n)
  end

let settle_or_error r =
  match settle r with
  | Some i -> Error (Printf.sprintf
      "skeleton: bone '%s' has no length: its head and tail must differ"
      (name r i))
  | None -> Ok r

(* lang.rt skeleton(): [bones] scaled by [size], [add] unscaled,
   [joints] NAME=(x,y,z) joint places (an _l joint mirrors),
   [root] adds the root bone, [like] 0 bob 1 humanoid 2 mixamo
   3 unreal. *)
let skeleton_of ?(size = 1.) ?(root_bone = false) ?(add = [])
    ?(joints = []) ?(like = 0) bones =
  let r = make "" 0 in
  if root_bone then begin
    r.names <- "root";
    set r root zero (v3 0. (-0.1) 0.) root
  end;
  let size = max size 0. in
  let rec grow_all size = function
    | [] -> Ok ()
    | x :: rest ->
      (match grow r x size false with
       | Error _ as e -> e
       | Ok () ->
         (match grow r x size true with
          | Error _ as e -> e
          | Ok () -> grow_all size rest))
  in
  match grow_all size bones with
  | Error _ as e -> e
  | Ok () ->
  match grow_all 1. add with
  | Error _ as e -> e
  | Ok () ->
  let rec fit = function
    | [] -> Ok ()
    | (w, p) :: rest ->
      if not (Float.is_finite (len p)) then
        Error (Printf.sprintf "skeleton: argument '%s' must be the place of the joint (x, y, z)" w)
      else (match find r w false with
        | None -> Error (bone_error "skeleton" r w)
        | Some i ->
          (match find r w true with
           | Some j -> put r j (v3 (-.p.x) p.y p.z)
           | None -> ());
          put r i p;
          fit rest)
  in
  match fit joints with
  | Error _ as e -> e
  | Ok () ->
    if root_bone then begin
      for i = 1 to bone_count r - 1 do
        let b = get r i in
        if b.up = root then
          !(r.bones).(i) <- { b with up = 0 }
      done;
      (get r 0).on <- false
    end;
    r.like <- like;
    if bone_count r = 0 || bone_count r > most then
      Error (Printf.sprintf
        "skeleton: takes biped, bird, quadruped or 1 to %d bones [(name, head, tail, parent), ...]" most)
    else settle_or_error r

let skeleton_named ?size ?root_bone ?add ?joints ?like kind =
  match builtin_bones kind with
  | Some bones -> skeleton_of ?size ?root_bone ?add ?joints ?like bones
  | None -> Error (Printf.sprintf
      "skeleton: takes biped, bird, quadruped or 1 to %d bones [(name, head, tail, parent), ...]" most)

(* A pose turn: degrees about the hinge, or (rx, ry, rz). *)
type turn = Deg of float | Euler of v3

(* lang.rt pose(): turns applied in order on a clone; [move]
   shifts the skeleton. With [moving] (ready-made motions) a
   bone the skeleton does not have is left out. *)
let pose_turns ?(moving = false) ?(move = zero) r turns =
  let r = clone r in
  let rec go = function
    | [] -> Ok ()
    | (w, t) :: rest ->
      (match find r w false with
       | None -> if moving then go rest
                 else Error (bone_error "pose" r w)
       | Some i ->
         let b = get r i in
         b.q <- Quat.mul b.q (match t with
           | Deg d -> Quat.about (hinge b) d
           | Euler p -> Quat.euler p);
         go rest)
  in
  match go turns with
  | Error _ as e -> e
  | Ok () ->
    if move <> zero then shift r move;
    settle_or_error r

(* lang.rt bone(): where the pose puts the point [along] it. *)
let bone_pos ?(along = 0.) r w =
  match find r w false with
  | Some i -> Some (posed r i along)
  | None -> None

(* lang.rt reach(): clone, two-bone IK, gives (rig, shortfall). *)
let reach_to r w dest bend turn =
  match find r w false with
  | None -> Error (bone_error "reach" r w)
  | Some i ->
    let r = clone r in
    ignore (settle r);
    (match reach r i dest bend turn with
     | None -> Error (Printf.sprintf
         "reach: takes a pose, a bone with two above it (foot_l has shin_l and thigh_l) and a point, not '%s'" (name r i))
     | Some d ->
       (match settle_or_error r with
        | Ok r -> Ok (r, d)
        | Error _ as e -> e))

(* The parent chain of bone [i], itself first, root last. *)
let ancestors r i =
  let rec go i acc =
    if i >= bone_count r then acc
    else go (get r i).up (i :: acc) in
  List.rev (go i [])

(* (name, posed head, parent name) for every bone. *)
let joints_of r =
  List.init (bone_count r) (fun i ->
    let b = get r i in
    (name r i, posed r i 0.,
     if b.up = root then None else Some (name r b.up)))

(* lang.rt rest_of key: rest shape with the skeleton. *)
let rest_key (m : Mesh.mesh) r =
  let key = ref (key_of r (mark m.verts 0L) false) in
  List.iter (fun f ->
    List.iter (fun i ->
      key := Int64.mul (Int64.logxor !key (Int64.of_int i))
               0x9E3779B97F4A7C15L) f;
    key := Int64.logxor !key (Int64.shift_right_logical !key 29)) m.faces;
  !key

(* lang.rt bind(): the part bent with the skeleton, or with
   [only] those bones. Exact heat-diffusion weights (weights
   above) over the parent chain, half bones between parent and
   child. Gives the bent mesh and the Bind record (rest shape,
   shares, pose) for rebind/decimate. The input mesh and rig
   are not mutated. *)
let weights_cache : (int64, rest array) Hashtbl.t =
  Hashtbl.create 64

let bind_mesh ?only (m : Mesh.mesh) r =
  if m.faces = [] then
    Error "bind: needs a part that is not empty and a skeleton: part | bind(pose(rig, ...))"
  else begin
    let r = clone r in
    ignore (settle r);
    let only_err = match only with
      | None -> None
      | Some names ->
        Array.iter (fun b -> b.on <- false) !(r.bones);
        List.fold_left (fun err w ->
          match err, find r w false with
          | Some _, _ -> err
          | None, Some i -> (get r i).on <- true; None
          | None, None -> Some (bone_error "bind" r w)) None names in
    match only_err with
    | Some e -> Error e
    | None ->
      let (verts, faces) =
        let (vs, ts) = Mesh.tri_mesh m in
        if Array.length vs > Array.length m.verts then
          (vs, List.map (fun (a, b, c) -> [a; b; c]) ts)
        else (Array.copy m.verts, m.faces) in
      let m' : Mesh.mesh = { verts; faces } in
      let key = rest_key m' r in
      (* upstream binds retained across frames: weights depend
         on rest shape + skeleton shape/on, not pose (key) *)
      let rest =
        match Hashtbl.find_opt weights_cache key with
        | Some rest -> rest
        | None ->
            let rest = weights m' r in
            if Hashtbl.length weights_cache < 256 then
              Hashtbl.replace weights_cache key rest;
            rest in
      let b = bend m' key rest r in
      Ok (m', b)
  end
