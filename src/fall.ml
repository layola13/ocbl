(* fall.ml — counterpart of upstream bob src/fall.rt (v1.4,
   59e8bde1): what drop() lets fall, rigid bodies under gravity.

   Copied whole, function by function, constants included: a part
   that falls is the convex hull of its corners, a ball one point
   with a thick skin; what stands still is all its triangles, each
   a body with three points that nothing moves. Two touch along
   the way in which they are farthest apart, or least in each
   other: tried are the one of the last step, those that lead to
   their nearest points (Gilbert 1966), and across their faces.
   The outlines of what looks that way are clipped to the patch
   that they share. Time goes in steps of equal length, each in
   six parts of five passes; the path of every body is kept, so
   what a frame shows does not depend on the frames before it.

   Representation only differs: upstream lanes are f32x4 and
   points are packed eight to a row; here a lane is a float array
   of four and points are lanes, in f64. The grid of still
   triangles is the ascending box-overlap scan its query returns
   (csg.rt Grid::query sorts and dedups), same order. *)

(* The most corners a body has. *)
let many_max = 200

(* When it has taken too long: how many looks at pairs, touches
   and points in the path there may be. *)
let most_work = 2_000_000

(* A lane: x, y, z, and 1 for a point, 0 for a way. *)
type lane = float array

(* The columns of a matrix: what turns, and the place. *)
type four = lane array

let lane x y z w : lane = [| x; y; z; w |]
let zero_lane () : lane = lane 0. 0. 0. 0.
let wide (p : Math.v3) : lane = lane p.Math.x p.Math.y p.Math.z 1.
let thin (p : lane) : Math.v3 = Math.v3 p.(0) p.(1) p.(2)

let low a b = if a < b then a else b
let high a b = if a > b then a else b

let ladd (a : lane) (b : lane) : lane =
  lane (a.(0) +. b.(0)) (a.(1) +. b.(1)) (a.(2) +. b.(2))
    (a.(3) +. b.(3))
let lsub (a : lane) (b : lane) : lane =
  lane (a.(0) -. b.(0)) (a.(1) -. b.(1)) (a.(2) -. b.(2))
    (a.(3) -. b.(3))
let lneg (a : lane) : lane =
  lane (-.a.(0)) (-.a.(1)) (-.a.(2)) (-.a.(3))
let lmul (a : lane) k : lane =
  lane (a.(0) *. k) (a.(1) *. k) (a.(2) *. k) (a.(3) *. k)

(* upstream dot: the three ways, not the last lane *)
let dot (a : lane) (b : lane) =
  a.(0) *. b.(0) +. a.(1) *. b.(1) +. a.(2) *. b.(2)

let cross (a : lane) (b : lane) : lane =
  lane (a.(1) *. b.(2) -. a.(2) *. b.(1))
    (a.(2) *. b.(0) -. a.(0) *. b.(2))
    (a.(0) *. b.(1) -. a.(1) *. b.(0)) 0.

(* a and k of b; a without k of b *)
let mad (a : lane) (b : lane) k : lane = ladd a (lmul b k)
let less (a : lane) (b : lane) k : lane = lsub a (lmul b k)

let some (v : lane) =
  v.(0) <> 0. || v.(1) <> 0. || v.(2) <> 0. || v.(3) <> 0.

let llen (v : lane) = sqrt (dot v v)

(* Makes v long as 1; the last lane stays 0. *)
let unit (v : lane) : lane =
  let k = 1. /. high (llen v) 1e-30 in
  lane (v.(0) *. k) (v.(1) *. k) (v.(2) *. k) 0.

(* Makes of v what m makes of it; the same for a way. *)
let turn (m : four) (v : lane) : lane =
  ladd (ladd (lmul m.(0) v.(0)) (lmul m.(1) v.(1)))
    (ladd (lmul m.(2) v.(2)) (lmul m.(3) v.(3)))
let bend (m : four) (v : lane) : lane =
  ladd (ladd (lmul m.(0) v.(0)) (lmul m.(1) v.(1)))
    (lmul m.(2) v.(2))

(* The same the other way. The last lane is left over. *)
let unturn (m : four) (v : lane) : lane =
  lane (dot m.(0) v) (dot m.(1) v) (dot m.(2) v)
    (3. *. m.(2).(3) *. v.(3))

(* Makes the columns long as 1 and square to each other again. *)
let square (m : four) =
  m.(0) <- unit m.(0);
  m.(2) <- unit (cross m.(0) m.(1));
  m.(1) <- cross m.(2) m.(0)

(* The inverse of m. *)
let inverse (m : four) : four =
  let a = cross m.(1) m.(2) and b = cross m.(2) m.(0)
  and c = cross m.(0) m.(1) in
  let k = 1. /. dot m.(0) a in
  [| lmul a k; lmul b k; lmul c k; zero_lane () |]

(* A way across n. *)
let across (n : lane) : lane =
  unit (cross n (lane 0.36 0.48 0.8 0.))

(* Turns c by a small turn w. *)
let roll (c : lane) (w : lane) : lane =
  ladd c (cross w (mad c (cross w c) 0.5))

(* Turns e by a twelfth round n, across which it is. *)
let spin (e : lane) (n : lane) : lane =
  mad (lmul e 0.8660254) (cross n e) 0.5

(* The first of the n points of ps farthest along d. *)
let top (ps : lane array) n (d : lane) : lane =
  let far = ref (-1e30) and best = ref (zero_lane ()) in
  for i = 0 to n - 1 do
    let p = ps.(i) in
    let w = d.(0) *. p.(0) +. d.(1) *. p.(1) +. d.(2) *. p.(2) in
    if w > !far then begin
      far := w;
      best := lane p.(0) p.(1) p.(2) 1.
    end
  done;
  !best

(* Adds p to the columns of c, times the lanes of q. *)
let gather (c : four) (p : lane) (q : lane) =
  for j = 0 to 3 do c.(j) <- ladd c.(j) (lmul p q.(j)) done

(* Takes away from ps what is not on the side of p that d points
   to (Sutherland-Hodgman). *)
let cut (ps : lane list) (p : lane) (d : lane) : lane list =
  match ps with
  | [] -> []
  | _ ->
      let a0 = List.fold_left (fun _ x -> x) p ps in
      let x0 = dot (lsub a0 p) d in
      let (_, _, out) =
        List.fold_left (fun (a, x, out) b ->
          let y = dot (lsub b p) d in
          let out =
            if x *. y < 0. then
              mad a (lsub b a) (x /. (x -. y)) :: out
            else out in
          let out = if y >= 0. then b :: out else out in
          (b, y, out)) (a0, x0, []) ps in
      List.rev out

type body = {
  mutable many : int;
  mutable skin : float;
  (* 1 / its mass *)
  mutable light : float;
  (* distances from the middle of the mass to the farthest
     point and to the nearest face *)
  mutable size : float;
  mutable thin : float;
  mutable bounce : float;
  mutable rub : float;
  (* gravity *)
  mutable g : float;
  (* how far it may get in this step *)
  mutable reach : float;
  (* where it was when it last got somewhere, and for how
     long it has not *)
  mutable spot : lane;
  mutable calm : float;
  (* where its touches start *)
  mutable touch_at : int;
  mutable slept : bool;
  mutable idle : bool;
  mutable held : bool;
  mutable deep : bool;
  (* how fast the middle moves and turns, how far it did both
     in this step, and the momentum of the turning *)
  go : lane array;
  (* how it is turned and where it is, and where it was *)
  out : four;
  mutable from : lane;
  (* the inverse of its inertia, now and as it was at first *)
  easy : four;
  mutable free : four;
  (* the corners about the middle of the mass *)
  pts : lane array;
}

(* A point where two bodies touch. The last body is what stands
   still. *)
type touch = {
  mutable n : lane;
  mutable j : lane;
  mutable arm : lane array;
  who : int array;
  (* which triangle it is, or after those which body *)
  id : int;
  mutable most : float array;
  mutable gap : float;
  mutable now : float;
  mutable mass : float;
  mutable back : float;
}

let copy_touch (t : touch) : touch =
  { t with arm = Array.copy t.arm; who = Array.copy t.who;
           most = Array.copy t.most }

(* growable touch buffer, upstream Vec<Touch> *)
type touches = { mutable buf : touch array; mutable len : int }

let touches_new () =
  { buf = Array.make 16
      { n = zero_lane (); j = zero_lane ();
        arm = [| zero_lane (); zero_lane () |]; who = [| 0; 0 |];
        id = 0; most = [| 0.; 0. |]; gap = 0.; now = 0.;
        mass = 0.; back = 0. };
    len = 0 }

let touches_put ts t =
  if ts.len = Array.length ts.buf then begin
    let buf = Array.make (2 * ts.len) t in
    Array.blit ts.buf 0 buf 0 ts.len;
    ts.buf <- buf
  end;
  ts.buf.(ts.len) <- t;
  ts.len <- ts.len + 1

(* All that falls and what it falls on. *)
type tumble = {
  mutable who : string list;
  bodies : body array;
  (* the triangles that stand still; the last is the ground,
     which is not in the grid *)
  mutable walls_rev : four list;
  mutable boxes_rev : (Math.v3 * Math.v3) list;
  mutable walls : four array;
  mutable boxes : (Math.v3 * Math.v3) array;
  mutable touches : touches;
  (* for each body at the start and after each step: where it
     is and the first two columns of how it is turned *)
  mutable path_rev : four list;
  mutable path_len : int;
  mutable path : four array option;
  mutable steps : int;
  mutable work : int;
  (* the length of a step and that of a unit in metres *)
  mutable h : float;
  unit_m : float;
  mutable floor : float;
  ways : four array;
  mutable rest : bool;
  mutable clip : int;
}

(* One that nothing moves. *)
let body_new () : body =
  let i = [| lane 1. 0. 0. 0.; lane 0. 1. 0. 0.;
             lane 0. 0. 1. 0.; lane 0. 0. 0. 1. |] in
  { many = 3; skin = 0.; light = 0.; size = 0.; thin = 0.;
    bounce = 0.; rub = 1e30; g = 0.; reach = 0.;
    spot = zero_lane (); calm = 0.; touch_at = 0;
    slept = true; idle = false; held = false; deep = false;
    go = Array.init 5 (fun _ -> zero_lane ());
    out = i; from = i.(3);
    easy = Array.init 4 (fun _ -> zero_lane ());
    free = Array.init 4 (fun _ -> zero_lane ());
    pts = Array.init many_max (fun _ -> zero_lane ()) }

(* Its point farthest along d, without the skin. *)
let far (b : body) (d : lane) : lane =
  turn b.out (top b.pts b.many (unturn b.out d))

(* The outline of the face that looks against n or leans from
   it by up to tilt, clockwise as seen along n. Puts in sum a
   way across that face, into the body, and gives how far it
   leans from n. *)
let face (b : body) (n : lane) tilt (sum : lane ref)
    : lane list * float =
  let m = lneg n in
  let e = ref (across n) in
  let last = ref (zero_lane ()) in
  let lean = ref 0. in
  let out = ref [] in
  for _ = 1 to 12 do
    let p = far b (less m !e tilt) in
    let first = match !out with [] -> p | _ -> List.hd (List.rev !out) in
    let d = lsub p first in
    out := p :: !out;
    let x = dot d m in
    lean := high !lean (x *. x);
    sum := ladd !sum (cross !last d);
    last := d;
    e := spin !e m
  done;
  sum := unit !sum;
  (List.rev !out, !lean)

(* How far it is from b along n, which points from there to
   here, but for the skins, and the way between the points
   that say so. *)
let apart (x : body) (y : body) (n : lane) : float * lane =
  let p = far y n in
  let way = lsub (far x (lneg n)) p in
  (dot way n, way)

(* Makes it what the mesh m falls as: its hull, or a ball if
   it has nearly the volume of one. For way see [create]. *)
let fill (b : body) (m : Mesh.mesh) (way : four) unit_m : float =
  let (lo, hi) = Mesh.bbox m in
  let thick = Math.len (Math.sub hi lo) *. 0.01 in
  let (vs, ts) = Mesh.tri_mesh m in
  let one = lane 0. 0. 0. 1. in
  let lo = lsub (wide lo) one in
  let ps = Array.map (fun p -> lsub (wide p) lo) vs in
  (* The sums of x x, x y, ... over the volume. With the 1 in
     the last lane of each point they have the middle and the
     volume too. *)
  let c = Array.init 4 (fun _ -> zero_lane ()) in
  List.iter (fun (ia, ib, id) ->
    let a = ps.(ia) and bb = ps.(ib) and d = ps.(id) in
    (* The solid up to the middle of the box, and a little of
       the skin for what is flat. *)
    let k = llen (lmul (cross (lsub bb a) (lsub d a)) thick)
              *. 0.001
            +. dot (cross a bb) d in
    List.iter (fun p -> gather c p (lmul p k))
      [a; bb; d; one; ladd (ladd (ladd a bb) d) one]) ts;
  let k = c.(3).(3) in
  let mid = lmul c.(3) (1. /. k) in
  gather c mid (lmul mid (-.k));
  b.from <- ladd lo mid;
  b.out.(3) <- b.from;
  let vol = high k (-.k) /. 120. in
  let dense = way.(3).(0) and mass = way.(3).(1) in
  b.light <- 1. /. (if mass > 0. then mass
                    else dense *. unit_m *. unit_m *. unit_m *. vol);
  (* Its inertia. *)
  let sum = c.(0).(0) +. c.(1).(1) +. c.(2).(2) in
  for j = 0 to 2 do
    c.(j) <- lmul (lsub (lmul b.out.(j) sum) c.(j)) (1. /. k)
  done;
  b.free <- inverse c;
  b.go.(1) <- lmul (lsub way.(1) one) 0.017453293;
  b.go.(4) <- turn c b.go.(1);
  b.go.(4) <- lmul b.go.(4) (1. /. b.light);
  b.go.(0) <- lmul (lsub way.(0) one) (1. /. unit_m);
  b.bounce <- way.(2).(0);
  b.rub <- way.(2).(1);
  b.g <- way.(2).(2) /. unit_m;
  (* As many of its corners as show it to a few thousandths,
     tried in ways all round. *)
  b.many <- 0;
  b.thin <- 1e30;
  let e = ref (across b.out.(2)) in
  let x = ref 0. in
  for _ = 1 to 1000 do
    e := mad (lmul !e 0.9055) (cross b.out.(2) !e) 0.42434;
    x := !x +. 1.50976;
    if !x > 1. then x := !x -. 2.;
    let d = mad (lmul !e (sqrt (1. -. !x *. !x))) b.out.(2) !x in
    let p = lsub (ladd (top ps (Array.length ps) d) one) mid in
    let far_d = dot p d in
    b.size <- high b.size (llen p);
    b.thin <- low b.thin far_d;
    let q = top b.pts b.many d in
    if b.many < many_max && far_d -. dot q d > far_d *. 0.004
    then begin
      b.pts.(b.many) <- p;
      b.many <- b.many + 1
    end
  done;
  if vol > b.size *. b.size *. b.size *. 3.9 then begin
    (* A ball. *)
    b.pts.(0) <- one;
    b.many <- 1;
    b.skin <- b.size
  end;
  (* Small things are quick: how long a step may be. *)
  let h = high (sqrt (sqrt (b.size *. b.thin) /. b.g) *. 0.15)
            1e-3 in
  h

(* Leaves it k of its spin. *)
let slow (b : body) k =
  b.go.(1) <- lmul b.go.(1) k;
  b.go.(4) <- lmul b.go.(4) k

(* Lets it fall for the time h. *)
let fall (b : body) h =
  b.go.(0) <- ladd b.go.(0) (lane 0. 0. (-.b.g *. h) 0.);
  for j = 0 to 3 do b.easy.(j) <- zero_lane () done;
  for i = 0 to 2 do
    let c = turn b.out b.free.(i) in
    gather b.easy (lmul c b.light) b.out.(i)
  done;
  b.go.(1) <- turn b.easy b.go.(4);
  let w = 1. /. high (llen b.go.(1)) 1e-30 in
  (* More than a third of a radian would look like less. What
     rolls or rocks is slowed a little. *)
  let k = if b.held then b.g *. h *. b.rub *. 0.2 /. b.size
          else 0. in
  slow b (high (low (1. -. k *. w) (w /. (h *. 3.))) 0.)

(* Moves it for the time h. *)
let go (b : body) h =
  let v = lmul b.go.(0) h and w = lmul b.go.(1) h in
  b.go.(2) <- ladd b.go.(2) v;
  b.go.(3) <- ladd b.go.(3) w;
  if not b.idle then begin
    b.out.(3) <- ladd b.out.(3) v;
    b.out.(0) <- roll b.out.(0) w;
    b.out.(1) <- roll b.out.(1) w;
    square b.out
  end

(* The first and the fourth pass over the touches begin with
   this. *)
let part (b : body) h pass =
  if pass = 0 then fall b h
  else if pass = 3 then go b h

(* How fast it moves at arm; how far it has moved there in
   this step. *)
let pace (b : body) (arm : lane) : lane =
  ladd b.go.(0) (cross b.go.(1) arm)
let way_at (b : body) (arm : lane) : lane =
  ladd b.go.(2) (cross b.go.(3) arm)

(* Pushes it by d at arm, where it may be deep in another. *)
let push (b : body) (arm : lane) (d : lane) deep =
  b.deep <- b.deep || deep;
  b.held <- true;
  if some d then begin
    let c0 = cross arm d in
    b.go.(0) <- mad b.go.(0) d b.light;
    b.go.(4) <- ladd b.go.(4) c0;
    b.go.(1) <- ladd b.go.(1) (bend b.easy c0)
  end

(* 1 / the mass that a push at arm along d moves. *)
let ease (b : body) (arm : lane) (d : lane) : float =
  let l = cross arm d in
  b.light +. dot l (bend b.easy l)

(* Ends a step of h. Gives whether it lies. *)
let end_step (b : body) h : bool =
  let e = llen b.go.(0) +. llen b.go.(1) *. b.size in
  let fast = e *. e > b.g *. b.size *. 0.1 in
  (* It lies when it got nowhere for a while; that takes
     longer for what trembles, turns or is in another. A push
     wakes it, or when nothing holds it any more. *)
  if llen (lsub b.out.(3) b.spot) > b.size *. 0.05
     || (b.idle && fast) || not b.held then begin
    b.spot <- b.out.(3);
    b.calm <- 0.
  end;
  b.calm <- b.calm +. (if b.deep || fast then h *. 0.1 else h);
  let calm = b.calm *. b.calm *. b.g /. b.size in
  let lies = calm > 25. in
  b.slept <- b.idle;
  b.idle <- lies;
  (* It comes to rest little by little. Asleep it does not
     even creep. *)
  let k = if b.idle then 0. else if calm > 4. then 0.96 else 1. in
  b.go.(0) <- lmul b.go.(0) k;
  slow b k;
  (* And ready for the next one. *)
  b.go.(2) <- zero_lane ();
  b.go.(3) <- zero_lane ();
  b.reach <- (e +. b.g *. h) *. h +. b.size *. 0.002;
  b.held <- false;
  b.deep <- false;
  lies

(* The touch in ts, from i on as long as the first body is that
   of o, that has the same bodies as o, is at most far from
   that, the nearest first, and has the same way to within what
   least says. *)
let find (ts : touches) i (o : touch) far least : touch option =
  let best = ref None and far = ref far in
  let i = ref i in
  while !i < ts.len && ts.buf.(!i).who.(0) = o.who.(0) do
    let t = ts.buf.(!i) in
    let x = llen (lsub t.arm.(0) o.arm.(0)) in
    if t.id = o.id && x < !far && dot t.n o.n > least then begin
      best := Some t;
      far := x
    end;
    incr i
  done;
  !best

(* A world for n parts, where a unit is unit_m metres long.
   ways has four vectors for each line with drop(): the speed
   in m/s, the spin in degrees per second, (bounce, friction,
   gravity in m/s2) and (density in kg/m3, mass in kg, where
   the ground is). *)
let create ~unit_m ~n ~ways : tumble =
  { who = [];
    bodies = Array.init (n + 1) (fun _ -> body_new ());
    walls_rev = []; boxes_rev = [];
    walls = [||]; boxes = [||];
    touches = touches_new ();
    path_rev = []; path_len = 0; path = None;
    steps = 0; work = 0; h = 1. /. 60.; unit_m;
    floor = 0.; ways = Array.of_list ways;
    rest = false; clip = 0 }

(* Adds the part m, which falls if there is a line for it. *)
let add (t : tumble) name (m : Mesh.mesh) line =
  let (lo, _) = Mesh.bbox m in
  t.floor <- low t.floor lo.Math.z;
  match line with
  | None ->
      let (vs, ts) = Mesh.tri_mesh m in
      List.iter (fun (ia, ib, ic) ->
        let a = vs.(ia) and b = vs.(ib) and c = vs.(ic) in
        t.boxes_rev <-
          (Math.vmin (Math.vmin a b) c,
           Math.vmax (Math.vmax a b) c) :: t.boxes_rev;
        t.walls_rev <-
          [| wide a; wide b; wide c; zero_lane () |]
          :: t.walls_rev) ts
  | Some k ->
      let way = t.ways.(k) in
      t.floor <- low t.floor way.(3).(2);
      let b = t.bodies.(List.length t.who) in
      let h = fill b m way t.unit_m in
      t.h <- low t.h h;
      fall b 0.;
      ignore (end_step b (1. /. 60.));
      t.who <- t.who @ [name]

let time (t : tumble) : float = t.h *. float_of_int t.steps

(* Notes where all are. *)
let keep (t : tumble) =
  List.iteri (fun i _ ->
    t.path_rev <- Array.copy t.bodies.(i).out :: t.path_rev;
    t.path_len <- t.path_len + 1)
    t.who

(* Where the middle of body i was at first. *)
let middle (t : tumble) i : Math.v3 = thin t.bodies.(i).from

(* How body i has moved after tsec, as a row-major 3x4. *)
let moved (t : tumble) i tsec : float array =
  let path = match t.path with
    | Some p -> p
    | None ->
        let p = Array.of_list (List.rev t.path_rev) in
        t.path <- Some p; p in
  let nwho = List.length t.who in
  let f = min tsec (time t) /. t.h in
  let k = min (int_of_float (floor f)) t.steps in
  let x = f -. float_of_int k in
  let k = k * nwho + i in
  let a = path.(k) in
  let b = if k + nwho < Array.length path then path.(k + nwho)
          else a in
  let fr = [| mad a.(0) (lsub b.(0) a.(0)) x;
              mad a.(1) (lsub b.(1) a.(1)) x;
              zero_lane (); zero_lane () |] in
  square fr;
  let o = turn fr t.bodies.(i).from in
  fr.(3) <- lsub (mad a.(3) (lsub b.(3) a.(3)) x) o;
  let cols = Array.map thin fr in
  let a = cols.(0) and b = cols.(1) and c = cols.(2)
  and d = cols.(3) in
  [| a.Math.x; b.Math.x; c.Math.x; d.Math.x;
     a.Math.y; b.Math.y; c.Math.y; d.Math.y;
     a.Math.z; b.Math.z; c.Math.z; d.Math.z |]

(* Finds where the bodies of t touch or may within reach and
   adds that to got. The way in t from the second to the first
   is where the search starts. *)
let meet (tm : tumble) (t : touch) reach (got : touches) =
  let x = tm.bodies.(t.who.(0)) and y = tm.bodies.(t.who.(1)) in
  let size = (x.size +. y.size) *. 0.002 in
  let skin = x.skin +. y.skin in
  let from = t.n in
  (* What is more on the edge of a triangle than on it is for
     the next one. *)
  let least = dot t.j t.j *. 0.5 in
  let best = ref (-1e30) in
  (* Both a little smaller, so that they are apart also when
     they lie on each other. *)
  let n = ref from in
  let v = ref (zero_lane ()) and e = ref (zero_lane ()) in
  let k = ref 1. in
  let apart_far = ref false in
  let iter = ref 0 in
  while !iter < 8 && not !apart_far do
    incr iter;
    let (gap, way) = apart x y !n in
    e := way;
    if gap -. skin > reach then apart_far := true
    else begin
      t.most.(0) <- high t.most.(0) (gap -. skin);
      if gap > !best && dot !n from > least then begin
        best := gap;
        t.n <- !n
      end;
      if llen !v -. gap < size && !k < 1. then iter := 8
      else begin
        (* The nearest point on the way from v to the new one. *)
        e := lsub (mad !e !n size) !v;
        if !k < 1. then
          k := low (high (-.dot !v !e
                          /. high (dot !e !e) 1e-30) 0.) 0.9999;
        v := mad !v !e !k;
        k := 0.;
        n := unit !v
      end
    end
  done;
  if not !apart_far then begin
    let a = ref (zero_lane ()) and b = ref (zero_lane ()) in
    (* More of it the deeper they are in each other, for then
       the way is far from right. *)
    let tilt = -.low ((!best -. skin) /. x.size) 0. +. 0.05 in
    let (ps0, lean) = face x t.n tilt a in
    let (base0, deep) = face y (lneg t.n) tilt b in
    (* A face is better than an edge if they are as good. *)
    best := !best -. size;
    List.iter (fun c ->
      let (gap, _) = apart x y c in
      if gap > !best && dot c from > least then begin
        best := gap;
        t.n <- c
      end) [lneg !a; !b];
    (* What lies better across n carries the other. *)
    let (m, on, by, ps, base) =
      if lean < deep then
        (lneg t.n, x, y, base0, ps0)
      else (t.n, y, x, ps0, base0) in
    let e = far on m in
    let most = skin +. dot e m in
    (* Its outline a little wider, for edges and corners, and
       more so while they are apart, for then the way is not
       exact. *)
    let ew = ref (lmul (across m)
                    (size +. high (!best -. skin) 0. *. 0.3)) in
    let ps = ref ps in
    let base_arr = Array.of_list base in
    for i = 0 to 11 do
      let p = base_arr.(i) and to_ = !ew in
      ew := spin !ew m;
      ps := cut !ps (ladd p to_)
              (cross (ladd (lsub p base_arr.((i + 1) mod 12))
                        (lsub to_ !ew)) m)
    done;
    let ps =
      if !ps = [] && dot t.j t.j = 0. then
        (* Two that are round, seen from a little aside. *)
        [far by (lneg m)]
      else !ps in
    List.iter (fun p ->
      let gap = dot p m -. most in
      t.gap <- gap;
      if gap < reach then begin
        t.most.(0) <- high t.most.(0) gap;
        let p = less p m (by.skin +. gap *. 0.5) in
        t.arm <- [| lsub p x.out.(3); lsub p y.out.(3) |];
        touches_put got (copy_touch t)
      end else
        t.most.(1) <- low t.most.(1) gap) ps
  end

(* Adds to new_ts where body a touches what has the number id,
   or may within the step. *)
let pair (tm : tumble) a id (new_ts : touches) =
  let last = Array.length tm.bodies - 1 in
  let b = if id < Array.length tm.walls then last
          else id - Array.length tm.walls in
  let ba = tm.bodies.(a) in
  let at = ba.out.(3) and reach_a = ba.reach
  and slept_a = ba.slept and touch_a = ba.touch_at
  and size_a = ba.size and thin_a = ba.thin in
  let up = ref (zero_lane ()) in
  let y = tm.bodies.(b) in
  (* Straight up if the two are in the same place. *)
  let t = { n = ladd (lsub at y.out.(3)) (lane 0. 0. 1e-12 0.);
            j = !up; arm = [| !up; !up |]; who = [| a; b |];
            id; most = [| -1e30; 1e30 |]; gap = 0.; now = 0.;
            mass = 0.; back = 0. } in
  let reach = reach_a +. y.reach in
  let got = touches_new () in
  if slept_a && y.slept then begin
    let i = ref touch_a in
    while !i < tm.touches.len
          && tm.touches.buf.(!i).who.(0) = a do
      let o = tm.touches.buf.(!i) in
      if o.id = id && o.most.(0) < reach && reach < o.most.(1)
      then begin
        t.most <- Array.copy o.most;
        touches_put got (copy_touch o)
      end;
      incr i
    done
  end;
  if got.len = 0 then begin
    if b = last then begin
      let w = tm.walls.(id) in
      for i = 0 to 2 do y.pts.(i) <- w.(i) done;
      up := unit (cross (lsub w.(1) w.(0)) (lsub w.(2) w.(0)));
      (* The side on which it is, and always above the ground. *)
      if dot (lsub at w.(0)) !up < 0.
         && id + 1 < Array.length tm.walls then
        up := lneg !up;
      t.n <- !up
    end;
    t.n <- unit t.n;
    t.j <- !up;
    meet tm t reach got
  end;
  let first = new_ts.len in
  for gi = 0 to got.len - 1 do
    let o = got.buf.(gi) in
    (* Each once. *)
    if find new_ts first o (thin_a *. 0.02) 0.9 = None then begin
      (* The last one that was near and pushed the same way. *)
      o.j <- (match find tm.touches touch_a o (size_a *. 0.2) 0.9
              with Some old -> old.j | None -> zero_lane ());
      o.most <- Array.copy t.most;
      o.back <- 0.;
      touches_put new_ts o
    end
  done

(* Finds all touches for the next step. What they pushed in the
   last one is where they start. *)
let touch_all (tm : tumble) =
  let new_ts = touches_new () in
  let last = List.length tm.who in
  for a = 0 to last - 1 do
    let ba = tm.bodies.(a) in
    let at = ba.out.(3) and size = ba.size and reach = ba.reach in
    let far_d = size +. reach in
    (* The triangles and the ground, then the bodies after
       this one. Grid::query: the boxes that meet the query
       box, in order, once each. *)
    let lo = Math.v3 (at.(0) -. far_d) (at.(1) -. far_d)
               (at.(2) -. far_d)
    and hi = Math.v3 (at.(0) +. far_d) (at.(1) +. far_d)
               (at.(2) +. far_d) in
    let near = ref [] in
    Array.iteri (fun i (blo, bhi) ->
      if not (hi.Math.x < blo.Math.x || bhi.Math.x < lo.Math.x
              || hi.Math.y < blo.Math.y || bhi.Math.y < lo.Math.y
              || hi.Math.z < blo.Math.z || bhi.Math.z < lo.Math.z)
      then near := i :: !near) tm.boxes;
    let near = Array.of_list
        (List.rev (Array.length tm.walls - 1 :: !near)) in
    let first = new_ts.len in
    (* Some of them, all over, if there are very many. *)
    let stride = Array.length near / 256 + 1 in
    let k = ref (Array.length near) in
    while !k > 0 do
      pair tm a near.(!k - 1) new_ts;
      k := !k - stride
    done;
    let near_bodies = ref 0 in
    for b = a + 1 to last - 1 do
      let y = tm.bodies.(b) in
      if llen (lsub at y.out.(3)) < far_d +. y.size +. y.reach
      then begin
        incr near_bodies;
        pair tm a (Array.length tm.walls + b) new_ts
      end
    done;
    tm.work <- tm.work + Array.length near + !near_bodies;
    ba.touch_at <- first
  done;
  tm.touches <- new_ts

(* The touch t pushes: with pass 0 as it did before, else to
   take away the speeds at which its bodies slide (1 and 3) and
   come nearer (2 and 4); with 2, those that are in each other
   also go apart. *)
let press (tm : tumble) (t : touch) h pass =
  let last = List.length tm.who in
  let x = tm.bodies.(t.who.(0)) and y = tm.bodies.(t.who.(1)) in
  (* They move only between the third pass and the fourth,
     which does not ask. *)
  if pass mod 4 = 0 then
    t.now <- t.gap
             +. dot (lsub (way_at x t.arm.(0))
                       (way_at y t.arm.(1))) t.n;
  let gap = t.now in
  let was = ref t.j and d = ref (zero_lane ()) in
  (* Without a push there is no friction. *)
  if pass mod 2 = 0 || some !was then begin
    let u = lsub (pace x t.arm.(0)) (pace y t.arm.(1)) in
    let v = dot u t.n and old = dot t.j t.n in
    (* Which way it pushes, across for the friction, and the
       mass that this moves. *)
    d := t.n;
    if pass mod 2 > 0 then d := unit (less u !d v);
    let k = ref t.mass in
    if pass mod 2 > 0 || pass = 0 then begin
      k := ease x t.arm.(0) !d;
      if t.who.(1) < last then k := !k +. ease y t.arm.(1) !d;
      k := 1. /. !k;
      if pass = 0 then t.mass <- !k
    end;
    if pass = 0 then begin
      was := zero_lane ();
      if t.back > 0. then begin
        t.back <- 0.;
        t.j <- !was
      end else if old = 0. && v < 0.
                  && v *. v > x.g *. x.size *. 0.1
                  && gap +. v *. h <= 0. then
        (* Without what it gained in this part, as it turns
           back a little early. *)
        t.back <- -. (v +. x.g *. h) *. high x.bounce y.bounce
    end else if pass mod 2 > 0 then begin
      (* Sliding, up to what the friction can hold. *)
      let c = less !was !d (dot u !d *. !k) in
      let c = less c t.n (dot c t.n) in
      t.j <- mad (lmul t.n old) c
               (low (old *. low x.rub y.rub
                     /. high (llen c) 1e-30) 1.)
    end else begin
      let to_ = ref (t.back -. v) in
      if t.back = 0. && gap > 0. then
        (* Later it may come as near as it is. *)
        to_ := if pass > 2 && old = 0. then 0.
               else -.gap /. h -. v
      else if t.back = 0. && pass = 2 then
        (* As a stiff spring that does not swing. *)
        to_ := -.high gap (-.x.size *. 0.1) *. 0.07 /. h -. v
               -. old *. 0.03 /. !k;
      t.j <- mad !was t.n (high (!to_ *. !k) (-.old))
    end;
    d := lsub t.j !was
  end;
  (* What is in another gets out before it lies. *)
  let deep = gap < -.x.size *. 0.02 in
  push x t.arm.(0) !d deep;
  if t.who.(1) <> last then
    push y t.arm.(1) (lneg !d) deep

(* One step. *)
let step (tm : tumble) =
  let last = List.length tm.who in
  (* Six parts of five passes. *)
  let h = tm.h /. 6. in
  touch_all tm;
  for k = 0 to 29 do
    let pass = k mod 5 in
    for i = 0 to last - 1 do part tm.bodies.(i) h pass done;
    for i = 0 to tm.touches.len - 1 do
      press tm tm.touches.buf.(i) h pass
    done
  done;
  tm.rest <- true;
  let bad = ref false in
  for i = 0 to last - 1 do
    if not !bad then begin
      let b = tm.bodies.(i) in
      tm.rest <- end_step b tm.h && tm.rest;
      if not (b.reach < 1e12) then begin
        (* Off to where numbers end: this step does not count. *)
        tm.rest <- false;
        tm.work <- most_work;
        bad := true
      end
    end
  done;
  if not !bad then begin
    tm.steps <- tm.steps + 1;
    keep tm
  end

(* Works it out up to the time tsec, or until all is at rest,
   or until it has taken too long. *)
let run (tm : tumble) tsec =
  let z = tm.floor in
  tm.walls <- Array.of_list (List.rev
    ([| lane (-1e6) (-1e6) z 1.; lane 4e6 (-1e6) z 1.;
        lane (-1e6) 4e6 z 1.; zero_lane () |]
     :: tm.walls_rev));
  tm.boxes <- Array.of_list (List.rev tm.boxes_rev);
  keep tm;
  (* The step that tsec is in must have an end. *)
  while not tm.rest && time tm < tsec +. tm.h
        && tm.path_len + tm.work < most_work do
    step tm
  done
